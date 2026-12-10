//! The MARMOT web server: the app in a browser.
//!
//! Two programs start it. marmot-web (src/bin/marmot-web.rs) is the shared
//! server other people use (private beta); it reads its settings from the
//! environment variables below. The desktop app (src/lib.rs) starts the same
//! server inside itself, on 127.0.0.1 only, and shows it in its window: that
//! is "local mode" (`Config::local`), where the files are the user's own.
//! Everything marked "local" below happens in local mode only; with `local`
//! off the server behaves exactly as marmot-web always has.
//!
//! Serves the app's screens (the built Svelte front end) and answers the same
//! commands the desktop app's Tauri backend answers, at POST /api/<command>,
//! with the same arguments (camelCase, as the screens send them). Events (the
//! pipeline log, progress, done) stream to the page at GET /api/events.
//!
//! marmot-web's settings (environment variables):
//!   MARMOT_WEB_PORT    port to listen on (default 3838, ShinyProxy's usual)
//!   MARMOT_WEB_STATIC  folder with the built screens (default ./dist)
//!   MARMOT_WEB_RSCRIPT Rscript to use (default "Rscript" on the PATH)
//!   MARMOT_WEB_WORK    where uploads and results live (default <tmp>/marmot-web)
//!   MARMOT_WEB_MAX_UPLOAD_MB  most data in one upload folder, in MB (default 2048)
//!
//! Uploads go into a new folder under MARMOT_WEB_WORK; downloads are served
//! only from inside it.
//!
//! The Explorer (Shiny) runs as a child process on a private local port, and
//! is reached through this server at /explorer/ (websocket included), so the
//! whole app needs one port, as ShinyProxy gives it.

use std::convert::Infallible;
use std::sync::{Arc, Mutex};

use std::path::PathBuf;

use axum::{
    body::Body,
    extract::{ws::WebSocketUpgrade, DefaultBodyLimit, Multipart, Path, Query, Request, State},
    http::header,
    http::StatusCode,
    response::sse::{Event, KeepAlive, Sse},
    response::{IntoResponse, Response},
    routing::{get, post},
    Json, Router,
};
use serde_json::{json, Value};
use tokio::sync::broadcast;
use tokio_stream::{wrappers::BroadcastStream, Stream, StreamExt};
use tower_http::services::ServeDir;

use crate::commands::{excel, extension, fcs_data, filesystem, install, preflight, rscript};
use crate::process::runner::{self, EventSink, PipelineProcess, SharedProcess};

/// How the server is started.
#[derive(Clone)]
pub struct Config {
    /// Local mode: the desktop app's own server, for one user on their own
    /// computer. Listens on 127.0.0.1 only, never deletes anything by itself,
    /// has no upload limit, finds R as the desktop app does, and can install
    /// MARMOT and open files and links on the computer.
    pub local: bool,
    /// Port to listen on; 0 picks a free one (see `Server::port`).
    pub port: u16,
    /// Folder with the built screens.
    pub static_dir: PathBuf,
    /// Where uploads and results live. Made if it is not there.
    pub work: PathBuf,
    /// The Rscript to use, or None to look for it as the desktop app does.
    pub rscript: Option<String>,
    /// Most data in one upload folder, in MB. Not used in local mode.
    pub max_upload_mb: usize,
    /// The blank metadata sheet, for local mode's "save the blank sheet".
    pub template: Option<PathBuf>,
}

/// Events go to every open page through a broadcast channel.
#[derive(Clone)]
struct WebSink(broadcast::Sender<String>, Arc<Mutex<RunMemory>>);

/// What the server remembers about the latest run, so a page that was
/// refreshed (or opened again) can pick it up where it is.
#[derive(Default)]
struct RunMemory {
    started_ms: Option<u64>,
    run_name: String,
    metadata_path: String,
    log: std::collections::VecDeque<String>,
    progress: Option<Value>,
    done: Option<Value>,
    finished_ms: Option<u64>,
    /// The user stopped this run (so its end is shown as stopped, not as an error)
    cancelled: bool,
}
const RUN_LOG_KEEP: usize = 3000;

impl EventSink for WebSink {
    fn send(&self, event: &str, payload: Value) {
        if let Ok(mut m) = self.1.lock() {
            match event {
                "pipeline-log" => {
                    if let Some(line) = payload.as_str() { m.log.push_back(line.to_string()); }
                    while m.log.len() > RUN_LOG_KEEP { m.log.pop_front(); }
                }
                "pipeline-progress" => m.progress = Some(payload.clone()),
                "pipeline-done" => {
                    m.done = Some(payload.clone());
                    m.finished_ms = std::time::SystemTime::now().duration_since(std::time::UNIX_EPOCH).ok().map(|d| d.as_millis() as u64);
                }
                _ => {}
            }
        }
        let _ = self.0.send(json!({ "event": event, "payload": payload }).to_string());
    }
}

/// The running Explorer: its local port and process.
type SharedExplorer = Arc<Mutex<Option<(u16, std::process::Child)>>>;

#[derive(Clone)]
struct AppState {
    /// Most bytes one upload folder may hold (big data belongs on the user's own computer)
    max_upload_bytes: u64,
    events: WebSink,
    pipeline: SharedProcess,
    /// The Rscript to use; None (local mode) means look for it when needed,
    /// as it may be installed while the app is open
    rscript: Option<String>,
    work: PathBuf,
    local: bool,
    /// The port the server listens on (local mode checks requests against it)
    port: u16,
    template: Option<PathBuf>,
    static_dir: PathBuf,
    explorer: SharedExplorer,
    client: hyper_util::client::legacy::Client<hyper_util::client::legacy::connect::HttpConnector, Body>,
}

/// The Rscript to run: the one the server was given, or (local mode) the one
/// found on this computer, as the desktop app has always found it.
async fn rscript_for(state: &AppState) -> Result<String, CmdError> {
    match &state.rscript {
        Some(r) => Ok(r.clone()),
        None => rscript::find_rscript_cached().await.map_err(CmdError),
    }
}

// ── The Explorer ────────────────────────────────────────────────────────

/// Start the Explorer on a run's R_files (stopping any earlier one) and wait
/// until it answers. The page then opens explorer/.
async fn start_explorer(state: &AppState, r_files: &str) -> Result<Value, CmdError> {
    let dir = inside_work(state, r_files)?;
    if let Ok(mut g) = state.explorer.lock() {
        if let Some((_, mut child)) = g.take() { let _ = child.kill(); let _ = child.wait(); }
    }
    let port = std::net::TcpListener::bind("127.0.0.1:0").and_then(|l| l.local_addr()).map(|a| a.port())
        .map_err(|e| CmdError(format!("No free port for the Explorer: {}", e)))?;
    // The folder reaches R as data (an environment variable), not as R code
    let expr = format!(
        "marmot_output <<- Sys.getenv('MARMOT_SHINY_OUTPUT'); shiny::runApp(system.file('app', package = 'MARMOT'), host = '127.0.0.1', port = {}, launch.browser = FALSE)",
        port);
    let mut cmd = crate::process::new_command(rscript_for(state).await?);
    // Local: an app started from the Finder has a bare PATH, as for the pipeline
    if state.local { cmd.env("PATH", runner::enrich_path()); }
    let child = cmd
        .args(["-e", &expr])
        .env("MARMOT_SHINY_OUTPUT", dir.to_string_lossy().replace('\\', "/"))
        .stdout(std::process::Stdio::null())
        .stderr(std::process::Stdio::null())
        .spawn()
        .map_err(|e| CmdError(format!("Could not start the Explorer: {}", e)))?;
    if let Ok(mut g) = state.explorer.lock() { *g = Some((port, child)); }
    // Wait (up to two minutes) until Shiny answers
    for _ in 0..240 {
        tokio::time::sleep(std::time::Duration::from_millis(500)).await;
        if tokio::net::TcpStream::connect(("127.0.0.1", port)).await.is_ok() {
            return Ok(json!({ "url": "explorer/" }));
        }
    }
    Err(CmdError("The Explorer did not start in time.".into()))
}

/// Everything under /explorer goes to the running Explorer, websocket too.
async fn explorer_proxy(State(state): State<AppState>, ws: Option<WebSocketUpgrade>, mut req: Request) -> Response {
    let Some(port) = state.explorer.lock().ok().and_then(|g| g.as_ref().map(|(p, _)| *p)) else {
        return (StatusCode::SERVICE_UNAVAILABLE, "Open the Explorer from the app first.").into_response();
    };
    let pq = req.uri().path_and_query().map(|x| x.as_str()).unwrap_or("/");
    let rest = pq.strip_prefix("/explorer").unwrap_or(pq);
    let rest = if rest.is_empty() || rest.starts_with('?') { format!("/{}", rest) } else { rest.to_string() };
    if let Some(ws) = ws {
        let url = format!("ws://127.0.0.1:{}{}", port, rest);
        return ws.on_upgrade(move |socket| bridge_websocket(socket, url));
    }
    let uri = format!("http://127.0.0.1:{}{}", port, rest);
    match uri.parse() {
        Ok(u) => *req.uri_mut() = u,
        Err(_) => return StatusCode::BAD_REQUEST.into_response(),
    }
    req.headers_mut().remove(header::HOST);
    match state.client.request(req).await {
        Ok(res) => res.map(Body::new).into_response(),
        Err(e) => (StatusCode::BAD_GATEWAY, format!("The Explorer is not answering: {}", e)).into_response(),
    }
}

/// Pass websocket messages between the page and the Explorer, both ways.
async fn bridge_websocket(page: axum::extract::ws::WebSocket, url: String) {
    use axum::extract::ws::Message as P;
    use futures_util::SinkExt;
    use tokio_tungstenite::tungstenite::Message as S;
    let Ok((shiny, _)) = tokio_tungstenite::connect_async(&url).await else { return };
    let (mut page_tx, mut page_rx) = futures_util::StreamExt::split(page);
    let (mut shiny_tx, mut shiny_rx) = futures_util::StreamExt::split(shiny);
    let up = async {
        while let Some(Ok(m)) = futures_util::StreamExt::next(&mut page_rx).await {
            let m = match m {
                P::Text(t) => S::Text(t), P::Binary(b) => S::Binary(b),
                P::Ping(b) => S::Ping(b), P::Pong(b) => S::Pong(b), P::Close(_) => break,
            };
            if shiny_tx.send(m).await.is_err() { break; }
        }
    };
    let down = async {
        while let Some(Ok(m)) = futures_util::StreamExt::next(&mut shiny_rx).await {
            let m = match m {
                S::Text(t) => P::Text(t), S::Binary(b) => P::Binary(b),
                S::Ping(b) => P::Ping(b), S::Pong(b) => P::Pong(b), S::Close(_) => break, S::Frame(_) => continue,
            };
            if page_tx.send(m).await.is_err() { break; }
        }
    };
    tokio::select! { _ = up => {}, _ = down => {} }
}

// ── Uploads and downloads ───────────────────────────────────────────────

/// A path inside the work area, or an error (nothing outside it is served).
fn inside_work(state: &AppState, path: &str) -> Result<PathBuf, CmdError> {
    let p = std::fs::canonicalize(path).map_err(|_| CmdError(format!("Not found: {}", path)))?;
    if p.starts_with(&state.work) { Ok(p) } else { Err(CmdError("That file is outside your work area.".into())) }
}

/// The same for a path the server hands on to a command, as text.
fn work_path(state: &AppState, path: &str) -> Result<String, CmdError> {
    inside_work(state, path).map(|p| p.to_string_lossy().to_string())
}

/// A file about to be written inside the work area: its folder must exist
/// there already, and only its name is taken from the path.
fn new_file_inside_work(state: &AppState, path: &str) -> Result<String, CmdError> {
    let p = std::path::Path::new(path);
    let (Some(dir), Some(name)) = (p.parent().and_then(|d| d.to_str()), p.file_name().and_then(|n| n.to_str())) else {
        return Err(CmdError("That file is outside your work area.".into()));
    };
    Ok(inside_work(state, dir)?.join(safe_name(name)).to_string_lossy().to_string())
}

/// A file name safe to write: no folders, no leading dots
fn safe_name(name: &str) -> String {
    let base = name.rsplit(['/', '\\']).next().unwrap_or("file");
    let cleaned: String = base.chars().map(|c| if c.is_control() { '_' } else { c }).collect();
    let cleaned = cleaned.trim_start_matches('.').trim().to_string();
    if cleaned.is_empty() { "file".into() } else { cleaned }
}

/// POST /api/upload (multipart): files, and optionally "folder" (an existing
/// upload folder to add to). Returns {"folder": ..., "files": [...]}.
async fn upload(State(state): State<AppState>, mut form: Multipart) -> Result<Json<Value>, CmdError> {
    use tokio::io::AsyncWriteExt;
    let mut folder: Option<PathBuf> = None;
    let mut saved = Vec::new();
    while let Some(mut field) = form.next_field().await.map_err(|e| CmdError(format!("Upload failed: {}", e)))? {
        if field.name() == Some("folder") {
            let f = field.text().await.map_err(|e| CmdError(e.to_string()))?;
            if !f.is_empty() { folder = Some(inside_work(&state, &f)?); }
            continue;
        }
        let Some(fname) = field.file_name().map(safe_name) else { continue };
        let dir = match &folder {
            Some(d) => d.clone(),
            None => {
                let stamp = std::time::SystemTime::now().duration_since(std::time::UNIX_EPOCH).map(|d| d.as_secs()).unwrap_or(0);
                let d = state.work.join(format!("upload_{}", stamp));
                std::fs::create_dir_all(&d).map_err(|e| CmdError(e.to_string()))?;
                folder = Some(d.clone());
                d
            }
        };
        // Written under a temporary name and renamed when complete, so a
        // cancelled or broken upload never leaves half a file that looks real
        let part = dir.join(format!(".{}.part", fname));
        // What the folder already holds (a file of the same name is replaced, so not counted)
        let mut used: u64 = std::fs::read_dir(&dir).map(|rd| rd.flatten()
            .filter(|e| e.file_name().to_string_lossy() != fname.as_str())
            .filter_map(|e| e.metadata().ok()).filter(|m| m.is_file()).map(|m| m.len()).sum()).unwrap_or(0);
        let limit = state.max_upload_bytes;
        let written: Result<(), CmdError> = async {
            let mut out = tokio::fs::File::create(&part).await.map_err(|e| CmdError(e.to_string()))?;
            while let Some(chunk) = field.chunk().await.map_err(|e| CmdError(format!("Upload failed: {}", e)))? {
                used += chunk.len() as u64;
                if used > limit {
                    return Err(CmdError(format!(
                        "That's more than this server takes ({} MB in all). For data this size, please run MARMOT on your own computer: https://github.com/peterleary/marmot",
                        limit / 1024 / 1024)));
                }
                out.write_all(&chunk).await.map_err(|e| CmdError(e.to_string()))?;
            }
            out.flush().await.map_err(|e| CmdError(e.to_string()))?;
            Ok(())
        }.await;
        if let Err(e) = written {
            let _ = tokio::fs::remove_file(&part).await;
            return Err(e);
        }
        tokio::fs::rename(&part, dir.join(&fname)).await.map_err(|e| CmdError(e.to_string()))?;
        saved.push(fname);
    }
    let folder = folder.ok_or_else(|| CmdError("No files were sent.".into()))?;
    Ok(Json(json!({ "folder": folder.to_string_lossy(), "files": saved })))
}

#[derive(serde::Deserialize)]
struct PathQuery { path: String }

/// GET /api/file?path=...: a file from the work area. Reports open in the
/// browser; anything else downloads.
async fn file(State(state): State<AppState>, Query(q): Query<PathQuery>) -> Result<Response, CmdError> {
    let p = inside_work(&state, &q.path)?;
    if !p.is_file() { return Err(CmdError("Not a file.".into())); }
    let name = p.file_name().map(|n| n.to_string_lossy().to_string()).unwrap_or_default();
    let is_html = name.to_lowercase().ends_with(".html");
    let f = tokio::fs::File::open(&p).await.map_err(|e| CmdError(e.to_string()))?;
    let body = Body::from_stream(tokio_util::io::ReaderStream::new(f));
    let ctype = if is_html { "text/html; charset=utf-8" } else { "application/octet-stream" };
    let disp = if is_html { "inline".to_string() } else { format!("attachment; filename=\"{}\"", name.replace('"', "")) };
    Ok(([(header::CONTENT_TYPE, ctype.to_string()), (header::CONTENT_DISPOSITION, disp)], body).into_response())
}

/// GET /api/zip?path=...: a results folder from the work area, as one zip.
/// Zip a results folder into the work area's .zips folder, unless a zip newer
/// than everything in the folder is there already. Returns the zip's path.
async fn build_zip(state: &AppState, path: &str) -> Result<(PathBuf, String), CmdError> {
    let dir = inside_work(state, path)?;
    if !dir.is_dir() { return Err(CmdError("Not a folder.".into())); }
    // Not the work area itself, nor the folder the zips are written to: the
    // zip would be packing itself
    if dir == state.work || dir.starts_with(state.work.join(".zips")) {
        return Err(CmdError("Only a results folder can be downloaded as a zip.".into()));
    }
    let name = dir.file_name().map(|n| n.to_string_lossy().to_string()).unwrap_or_else(|| "results".into());
    let target = state.work.join(".zips").join(format!("{}.zip", name));
    let fresh = match (std::fs::metadata(&target).and_then(|m| m.modified()).ok(), newest_change(&dir)) {
        (Some(z), Some(d)) => z >= d,
        _ => false,
    };
    if fresh { return Ok((target, name)); }
    let dir2 = dir.clone(); let target2 = target.clone();
    tokio::task::spawn_blocking(move || -> Result<(), String> {
        std::fs::create_dir_all(target2.parent().unwrap()).map_err(|e| e.to_string())?;
        // Written under a temporary name, so a half-made zip is never served
        let part = target2.with_extension("zip.part");
        let f = std::fs::File::create(&part).map_err(|e| e.to_string())?;
        let mut z = zip::ZipWriter::new(f);
        let opts = zip::write::SimpleFileOptions::default().compression_method(zip::CompressionMethod::Deflated);
        let root = dir2.parent().unwrap_or(&dir2).to_path_buf();
        let mut stack = vec![dir2.clone()];
        while let Some(d) = stack.pop() {
            for entry in std::fs::read_dir(&d).map_err(|e| e.to_string())? {
                let path = entry.map_err(|e| e.to_string())?.path();
                let rel = path.strip_prefix(&root).unwrap_or(&path).to_string_lossy().replace('\\', "/");
                if path.is_dir() { stack.push(path); continue; }
                z.start_file(rel, opts).map_err(|e| e.to_string())?;
                let mut src = std::fs::File::open(&path).map_err(|e| e.to_string())?;
                std::io::copy(&mut src, &mut z).map_err(|e| e.to_string())?;
            }
        }
        z.finish().map_err(|e| e.to_string())?;
        std::fs::rename(&part, &target2).map_err(|e| e.to_string())?;
        Ok(())
    }).await.map_err(|e| CmdError(e.to_string()))?.map_err(CmdError)?;
    Ok((target, name))
}

/// GET /api/zip?path=...: a results folder from the work area, as one zip
/// (made first if need be; the page asks for prepare_zip beforehand, so this
/// usually just sends the finished file).
async fn zip_folder(State(state): State<AppState>, Query(q): Query<PathQuery>) -> Result<Response, CmdError> {
    let (target, name) = build_zip(&state, &q.path).await?;
    let f = tokio::fs::File::open(&target).await.map_err(|e| CmdError(e.to_string()))?;
    let len = f.metadata().await.map(|m| m.len()).unwrap_or(0);
    let body = Body::from_stream(tokio_util::io::ReaderStream::new(f));
    let disp = format!("attachment; filename=\"{}.zip\"", name.replace('"', ""));
    Ok(([(header::CONTENT_TYPE, "application/zip".to_string()), (header::CONTENT_DISPOSITION, disp),
         (header::CONTENT_LENGTH, len.to_string())], body).into_response())
}

/// A command's error, sent as {"error": "..."} so the page can show it.
struct CmdError(String);

impl IntoResponse for CmdError {
    fn into_response(self) -> Response {
        (StatusCode::BAD_REQUEST, Json(json!({ "error": self.0 }))).into_response()
    }
}

fn arg<T: serde::de::DeserializeOwned>(args: &Value, name: &str) -> Result<T, CmdError> {
    let v = args.get(name).cloned().unwrap_or(Value::Null);
    serde_json::from_value(v).map_err(|e| CmdError(format!("argument '{}': {}", name, e)))
}

fn ok<T: serde::Serialize>(v: T) -> Result<Json<Value>, CmdError> {
    serde_json::to_value(v).map(Json).map_err(|e| CmdError(e.to_string()))
}

/// Every results folder in the work area, newest first (the web app's
/// stand-in for picking a folder).
fn list_results(state: &AppState) -> Vec<String> {
    let mut found: Vec<(std::time::SystemTime, String)> = Vec::new();
    if let Ok(uploads) = std::fs::read_dir(&state.work) {
        for up in uploads.flatten() {
            if let Ok(entries) = std::fs::read_dir(up.path()) {
                for e in entries.flatten() {
                    let p = e.path();
                    if p.is_dir() && e.file_name().to_string_lossy().starts_with("Results_Files_") && p.join("R_files").is_dir() {
                        let t = e.metadata().and_then(|m| m.modified()).unwrap_or(std::time::UNIX_EPOCH);
                        found.push((t, p.to_string_lossy().to_string()));
                    }
                }
            }
        }
    }
    found.sort_by(|a, b| b.0.cmp(&a.0));
    found.into_iter().map(|(_, p)| p).collect()
}

/// CPU seconds used so far by the run: its own process and every process
/// under it (Rscript, then Quarto, then the R that knits; Quarto starts R in
/// a process group of its own, so the tree is followed by parent links).
/// Linux: /proc, as the container may have no ps; elsewhere: ps.
fn group_cpu_seconds(root: u32) -> Option<f64> {
    // (pid, parent, cpu seconds) for every process we can see
    let mut procs: Vec<(u32, u32, f64)> = vec![];
    if let Ok(dir) = std::fs::read_dir("/proc") {
        // (/proc is Linux only, so this never runs on Windows; it must still build there)
        #[cfg(unix)]
        let tick = unsafe { libc::sysconf(libc::_SC_CLK_TCK) } as f64;
        #[cfg(not(unix))]
        let tick = 100.0;
        let tick = if tick > 0.0 { tick } else { 100.0 };
        for e in dir.flatten() {
            let Ok(pid) = e.file_name().to_string_lossy().parse::<u32>() else { continue };
            let Ok(stat) = std::fs::read_to_string(e.path().join("stat")) else { continue };
            // the name in brackets may hold spaces: split after the last ')'
            let Some(close) = stat.rfind(')') else { continue };
            let f: Vec<&str> = stat[close + 1..].split_whitespace().collect();
            // after ')': state (0) ppid (1) ... utime (11) stime (12)
            if f.len() > 12 {
                let ppid = f[1].parse().unwrap_or(0);
                let cpu = (f[11].parse::<f64>().unwrap_or(0.0) + f[12].parse::<f64>().unwrap_or(0.0)) / tick;
                procs.push((pid, ppid, cpu));
            }
        }
    } else {
        let out = std::process::Command::new("ps").args(["-A", "-o", "pid=,ppid=,time="]).output().ok()?;
        for line in String::from_utf8_lossy(&out.stdout).lines() {
            let f: Vec<&str> = line.split_whitespace().collect();
            if f.len() < 3 { continue; }
            let (Ok(pid), Ok(ppid)) = (f[0].parse::<u32>(), f[1].parse::<u32>()) else { continue };
            // [dd-]hh:mm:ss(.cc) or mm:ss.cc
            let (days, rest) = match f[2].split_once('-') { Some((d, r)) => (d.parse::<f64>().unwrap_or(0.0), r), None => (0.0, f[2]) };
            let secs = rest.split(':').fold(0.0, |acc, p| acc * 60.0 + p.parse::<f64>().unwrap_or(0.0));
            procs.push((pid, ppid, days * 86400.0 + secs));
        }
    }
    let mut family = std::collections::HashSet::from([root]);
    loop {
        let before = family.len();
        for (pid, ppid, _) in &procs { if family.contains(ppid) { family.insert(*pid); } }
        if family.len() == before { break; }
    }
    let mine: Vec<f64> = procs.iter().filter(|(pid, _, _)| family.contains(pid)).map(|p| p.2).collect();
    if mine.is_empty() { None } else { Some(mine.iter().sum()) }
}

/// Stop the run and the Explorer (on the way out).
fn stop_children(state: &AppState) {
    let _ = runner::kill_pipeline(&state.pipeline);
    if let Ok(mut g) = state.explorer.lock() {
        if let Some((_, mut child)) = g.take() { let _ = child.kill(); let _ = child.wait(); }
    }
}

// ── Local mode only ─────────────────────────────────────────────────────

/// Show a file in the Finder (or the system's file manager), or open a folder.
fn reveal(path: &std::path::Path) -> Result<(), String> {
    if path.is_dir() { return filesystem::open_path(path.to_string_lossy().to_string()); }
    #[cfg(target_os = "macos")]
    {
        crate::process::new_command("open").arg("-R").arg(path).spawn()
            .map_err(|e| format!("Failed to show '{}': {}", path.display(), e))?;
        Ok(())
    }
    #[cfg(not(target_os = "macos"))]
    {
        let dir = path.parent().unwrap_or(path);
        filesystem::open_path(dir.to_string_lossy().to_string())
    }
}

/// Open a web address in the user's default browser. Only http and https,
/// and nothing a command line could read as more than an address.
pub fn open_in_browser(url: &str) -> Result<(), String> {
    let plain = (url.starts_with("http://") || url.starts_with("https://"))
        && !url.chars().any(|c| c.is_whitespace() || c.is_control());
    // Windows opens addresses through cmd, which reads these as commands
    let plain = plain && !(cfg!(windows) && url.contains(['&', '|', '^', '<', '>', '"']));
    if !plain { return Err(format!("Not a web address MARMOT can open: {}", url)); }
    filesystem::open_path(url.to_string())
}

/// A name in `dir` that is not taken yet: name.ext, then "name 2.ext", ...
/// (nothing of the user's is ever overwritten).
fn free_name(dir: &std::path::Path, name: &str) -> PathBuf {
    let name = safe_name(name);
    let first = dir.join(&name);
    if !first.exists() { return first; }
    let (stem, ext) = match name.rsplit_once('.') {
        Some((s, e)) if !s.is_empty() => (s.to_string(), format!(".{}", e)),
        _ => (name.clone(), String::new()),
    };
    (2..).map(|i| dir.join(format!("{} {}{}", stem, i, ext))).find(|p| !p.exists()).unwrap()
}

/// Local mode: only this computer's own MARMOT page may talk to the server.
/// The Host must be ours (so no other site's name can be pointed at it), and
/// a request that says where it comes from (browsers do, for anything a page
/// on another site sends) must come from our own page.
async fn local_only(State(state): State<AppState>, req: Request, next: axum::middleware::Next) -> Response {
    let me = format!("127.0.0.1:{}", state.port);
    let host_ok = req.headers().get(header::HOST).and_then(|h| h.to_str().ok()) == Some(me.as_str());
    let origin_ok = match req.headers().get(header::ORIGIN).and_then(|h| h.to_str().ok()) {
        None => !req.headers().contains_key(header::ORIGIN),
        Some(o) => o == format!("http://{}", me),
    };
    // For looking into a problem: MARMOT_LOCAL_LOG=1 prints every request
    if std::env::var_os("MARMOT_LOCAL_LOG").is_some() {
        println!("MARMOT: {} {}{}", req.method(), req.uri().path(), if host_ok && origin_ok { "" } else { " (refused)" });
    }
    if host_ok && origin_ok { next.run(req).await }
    else { (StatusCode::FORBIDDEN, "This is MARMOT's own page, for the MARMOT app on this computer.").into_response() }
}

/// Local mode: the page itself, marked so the screens know they are running
/// in the app on the user's own computer (platform.js reads the mark).
async fn local_index(State(state): State<AppState>) -> Response {
    match tokio::fs::read_to_string(state.static_dir.join("index.html")).await {
        Ok(html) => {
            let mark = "<meta name=\"marmot-mode\" content=\"local\">";
            let html = match html.find("<head>") {
                Some(i) => format!("{}{}{}", &html[..i + 6], mark, &html[i + 6..]),
                None => format!("{}{}", mark, html),
            };
            ([(header::CONTENT_TYPE, "text/html; charset=utf-8"), (header::CACHE_CONTROL, "no-store")], html).into_response()
        }
        Err(e) => (StatusCode::INTERNAL_SERVER_ERROR, format!("MARMOT's screens are missing from the app: {}", e)).into_response(),
    }
}

fn not_on_web(what: &str) -> Result<Json<Value>, CmdError> {
    Err(CmdError(format!("{} is not available in the web app: everything is installed on the server.", what)))
}

async fn command(
    State(state): State<AppState>,
    Path(cmd): Path<String>,
    body: Option<Json<Value>>,
) -> Result<Json<Value>, CmdError> {
    let args = body.map(|Json(v)| v).unwrap_or(Value::Null);
    match cmd.as_str() {
        // The sheet
        "create_new_metadata" => ok(excel::create_new_metadata()),
        "load_default_metadata" => ok(excel::create_new_metadata()),
        // (every path a page sends is kept inside the work area)
        "read_excel" => ok(excel::read_excel(work_path(&state, &arg::<String>(&args, "path")?)?).map_err(CmdError)?),
        "write_excel" => ok(excel::write_excel(arg(&args, "metadata")?, new_file_inside_work(&state, &arg::<String>(&args, "path")?)?).map_err(CmdError)?),
        // Files
        "scan_fcs_folder" => ok(filesystem::scan_fcs_folder(work_path(&state, &arg::<String>(&args, "path")?)?).map_err(CmdError)?),
        "peek_fcs_markers" => ok(filesystem::peek_fcs_markers(work_path(&state, &arg::<String>(&args, "path")?)?).map_err(CmdError)?),
        // A sample of cells for the live cofactor picker: up to about 12,000
        // cells in all, shared between the files, the same cells every time
        "fcs_cofactor_sample" => {
            let folder = inside_work(&state, &arg::<String>(&args, "folder")?)?;
            let files: Vec<(String, String)> = arg(&args, "files")?;      // (file, condition)
            let markers: Vec<(String, String)> = arg(&args, "markers")?;  // (marker, channel)
            let per_file = (12_000 / files.len().max(1)).clamp(300, 2_000);
            let out = tokio::task::spawn_blocking(move || {
                let mut conds: Vec<String> = vec![];
                let mut cell_cond: Vec<usize> = vec![];
                let mut values: Vec<Vec<f64>> = markers.iter().map(|_| vec![]).collect();
                let mut skipped: Vec<String> = vec![];
                for (file, cond) in &files {
                    let p = folder.join(safe_name(file));
                    let seed = file.bytes().fold(1469598103934665603u64, |h, b| (h ^ b as u64).wrapping_mul(1099511628211));
                    match fcs_data::read_fcs_sample(&p.to_string_lossy(), &markers, per_file, seed) {
                        Ok(s) => {
                            let n = s.values.iter().flatten().map(|v| v.len()).next().unwrap_or(0);
                            // a file missing a marker can't line up with the others: leave it out
                            if s.values.iter().any(|v| v.is_none()) { skipped.push(file.clone()); continue; }
                            let ci = conds.iter().position(|c| c == cond).unwrap_or_else(|| { conds.push(cond.clone()); conds.len() - 1 });
                            cell_cond.extend(std::iter::repeat(ci).take(n));
                            for (dst, src) in values.iter_mut().zip(s.values) {
                                // two decimals is plenty for a histogram and keeps the page light
                                dst.extend(src.unwrap().into_iter().map(|x| (x * 100.0).round() / 100.0));
                            }
                        }
                        Err(_) => skipped.push(file.clone()),
                    }
                }
                json!({ "conditions": conds, "cell_condition": cell_cond, "values": values, "skipped": skipped })
            }).await.map_err(|e| CmdError(e.to_string()))?;
            Ok(Json(out))
        }
        // Cells in each file, from its header ($TOT), for the maps' cell picker
        "fcs_cell_counts" => {
            let folder = inside_work(&state, &arg::<String>(&args, "folder")?)?;
            let files: Vec<String> = arg(&args, "files")?;
            let counts: serde_json::Map<String, Value> = files.iter().map(|f| {
                let p = folder.join(safe_name(f));
                let n = filesystem::read_fcs_summary(&p.to_string_lossy()).ok().map(|s| s.n_cells);
                (f.clone(), serde_json::json!(n))
            }).collect();
            ok(counts)
        }
        "find_latest_results_dir" => ok(filesystem::find_latest_results_dir(work_path(&state, &arg::<String>(&args, "fcsFolder")?)?).map_err(CmdError)?),
        "read_reload_settings" => ok(filesystem::read_reload_settings(work_path(&state, &arg::<String>(&args, "path")?)?).map_err(CmdError)?),
        "read_extension_summary" => ok(extension::read_extension_summary(work_path(&state, &arg::<String>(&args, "resultsDir")?)?).map_err(CmdError)?),
        // Checks before a run (no folder yet is for the check itself to say)
        "check_metadata" => {
            let folder: String = arg(&args, "fcsFolder")?;
            let folder = if folder.trim().is_empty() { folder } else { work_path(&state, &folder)? };
            ok(preflight::check_metadata(arg(&args, "metadata")?, folder).map_err(CmdError)?)
        }
        // R and Quarto on the server
        // (local: found on this computer, as the desktop app finds them)
        "find_rscript" if state.local => ok(rscript::find_rscript().await.map_err(CmdError)?),
        "find_rscript" | "find_rscript_cached" => ok(rscript_for(&state).await?),
        "get_r_status" => ok(rscript::get_r_status(rscript_for(&state).await?).await.map_err(CmdError)?),
        "get_r_info" => ok(rscript::get_r_info(rscript_for(&state).await?).await.map_err(CmdError)?),
        "find_quarto_cached" => ok(rscript::find_quarto_cached().await.map_err(CmdError)?),
        // The server's own Quarto, wherever the page says it is: the path is run as a program
        "get_quarto_info" => ok(rscript::get_quarto_info(rscript::find_quarto_cached().await.map_err(CmdError)?).await.map_err(CmdError)?),
        // The run
        "run_pipeline" => {
            let busy = state.pipeline.lock().map(|p| p.running).unwrap_or(false);
            if busy {
                return Err(CmdError("Pipeline is already running".into()));
            }
            let metadata_path = work_path(&state, &arg::<String>(&args, "metadataPath")?)?;
            let run_name: String = arg(&args, "runName")?;
            if let Some(problem) = runner::run_name_problem(&run_name) {
                return Err(CmdError(problem));
            }
            let (metadata_path_for_run, run_name_for_run) = (metadata_path.clone(), run_name.clone());
            if let Ok(mut m) = state.events.1.lock() {
                *m = RunMemory {
                    started_ms: std::time::SystemTime::now().duration_since(std::time::UNIX_EPOCH).ok().map(|d| d.as_millis() as u64),
                    run_name: run_name.clone(), metadata_path: metadata_path.clone(),
                    ..Default::default()
                };
            }
            let rscript = rscript_for(&state).await?;
            runner::spawn_pipeline(
                state.events.clone(),
                rscript,
                metadata_path_for_run,
                run_name_for_run,
                state.pipeline.clone(),
            );
            ok(Value::Null)
        }
        "cancel_pipeline" => {
            runner::kill_pipeline(&state.pipeline).map_err(CmdError)?;
            if let Ok(mut m) = state.events.1.lock() { m.cancelled = true; }
            ok(Value::Null)
        }
        // Local: installing, on the user's own computer. The log goes to the
        // page through the event stream, as the pipeline's does
        "run_install_marmot" if state.local => ok(install::run_install_marmot(state.events.clone(), rscript_for(&state).await?).map_err(CmdError)?),
        "run_install_extras" if state.local => ok(install::run_install_extras(
            state.events.clone(), rscript_for(&state).await?,
            arg(&args, "includeSuggests")?, arg(&args, "includePython")?).map_err(CmdError)?),
        "run_check_setup" if state.local => ok(install::run_check_setup(state.events.clone(), rscript_for(&state).await?).map_err(CmdError)?),
        "install_quarto" if state.local => ok(install::install_quarto(state.events.clone()).map_err(CmdError)?),
        "query_installed_packages" if state.local => {
            let rscript = rscript_for(&state).await?;
            ok(tokio::task::spawn_blocking(move || install::query_installed_packages(rscript)).await.map_err(|e| CmdError(e.to_string()))?)
        }
        // Local: open a file or folder of the work area with the computer's
        // own program for it, or show it in the Finder
        "open_path" if state.local => ok(filesystem::open_path(work_path(&state, &arg::<String>(&args, "path")?)?).map_err(CmdError)?),
        "reveal_path" if state.local => ok(reveal(&inside_work(&state, &arg::<String>(&args, "path")?)?).map_err(CmdError)?),
        // Local: a link, in the user's own browser (the app's window has no tabs)
        "open_external" if state.local => ok(open_in_browser(&arg::<String>(&args, "url")?).map_err(CmdError)?),
        // Local: there are no downloads in the app's window, so what the web
        // app downloads is saved into the work area and shown in the Finder.
        // The blank metadata sheet:
        "save_template" if state.local => {
            let from = state.template.clone().filter(|t| t.is_file())
                .ok_or_else(|| CmdError("The blank sheet is missing from the app.".into()))?;
            let to = free_name(&state.work, "MARMOT_Metadata.xlsx");
            std::fs::copy(&from, &to).map_err(|e| CmdError(format!("Couldn't save the sheet: {}", e)))?;
            reveal(&to).map_err(CmdError)?;
            ok(json!({ "path": to.to_string_lossy() }))
        }
        // ...and a small text file (the record of the gates from Gate first)
        "save_text" if state.local => {
            let dir = state.work.join("Gate records");
            std::fs::create_dir_all(&dir).map_err(|e| CmdError(e.to_string()))?;
            let to = free_name(&dir, &arg::<String>(&args, "name")?);
            std::fs::write(&to, arg::<String>(&args, "text")?).map_err(|e| CmdError(format!("Couldn't save it: {}", e)))?;
            reveal(&to).map_err(CmdError)?;
            ok(json!({ "path": to.to_string_lossy() }))
        }
        // Desktop-only
        "run_install_marmot" | "run_install_extras" | "run_check_setup" | "install_quarto" => not_on_web("Installing"),
        "query_installed_packages" => ok(json!({})),
        "open_path" => Err(CmdError("Opening files on the server is not possible; download them instead.".into())),
        "save_template_to" => Err(CmdError("Download the template instead.".into())),
        "launch_shiny_app" => start_explorer(&state, &arg::<String>(&args, "rFilesPath")?).await.map(Json),
        "list_results" => ok(list_results(&state)),
        "web_limits" => {
            // How much an upload folder already holds, if one is named
            let folder: String = arg(&args, "folder").unwrap_or_default();
            let used: u64 = if folder.is_empty() { 0 } else {
                let dir = inside_work(&state, &folder)?;
                std::fs::read_dir(&dir).map(|rd| rd.flatten().filter_map(|e| e.metadata().ok())
                    .filter(|m| m.is_file()).map(|m| m.len()).sum()).unwrap_or(0)
            };
            // Local: no limit (null), and the flag the smoke tests look for
            if state.local {
                return ok(json!({ "max_upload_bytes": null, "used_bytes": used, "local": true, "work": state.work.to_string_lossy() }));
            }
            ok(json!({ "max_upload_bytes": state.max_upload_bytes, "used_bytes": used }))
        }
        // Delete one uploaded FCS file (not while the marmots are using it)
        "delete_upload_file" => {
            if state.pipeline.lock().map(|p| p.running).unwrap_or(false) {
                return Err(CmdError("Files can't be removed while a run is going.".into()));
            }
            let path = inside_work(&state, &arg::<String>(&args, "path")?)?;
            let in_upload = path.parent().map(|d| d.parent() == Some(state.work.as_path())
                && d.file_name().map(|n| n.to_string_lossy().starts_with("upload_")).unwrap_or(false)).unwrap_or(false);
            if !path.is_file() || !in_upload {
                return Err(CmdError("Only uploaded files can be removed.".into()));
            }
            std::fs::remove_file(&path).map_err(|e| CmdError(format!("Couldn't remove it: {}", e)))?;
            ok(Value::Null)
        }
        // Start again: stop any run, delete every upload and result now
        "start_again" => {
            if state.pipeline.lock().map(|p| p.running).unwrap_or(false) {
                runner::kill_pipeline(&state.pipeline).map_err(CmdError)?;
                for _ in 0..50 {
                    if !state.pipeline.lock().map(|p| p.running).unwrap_or(false) { break; }
                    tokio::time::sleep(std::time::Duration::from_millis(200)).await;
                }
            }
            // Local: the files are the user's own, so nothing is deleted; the
            // run is stopped and forgotten, and the page starts from nothing
            if state.local {
                if let Ok(mut m) = state.events.1.lock() { *m = RunMemory::default(); }
                return ok(json!({ "deleted": 0 }));
            }
            let n = sweep_work(&state, None, None);
            if let Ok(mut m) = state.events.1.lock() { *m = RunMemory::default(); }
            println!("marmot-web: start again, {} item(s) deleted", n);
            ok(json!({ "deleted": n }))
        }
        // Make the results zip, so the page can say "Preparing…" until it's ready
        "prepare_zip" => {
            let (target, _) = build_zip(&state, &arg::<String>(&args, "path")?).await?;
            ok(json!({ "bytes": std::fs::metadata(&target).map(|m| m.len()).unwrap_or(0) }))
        }
        // A sign of life for long steps: how many cores the run's processes
        // are using right now (CPU time over two seconds), whatever it prints
        "pipeline_pulse" => {
            let pid = state.pipeline.lock().ok().and_then(|p| if p.running { p.pid } else { None });
            let Some(pid) = pid else { return ok(json!({ "running": false })) };
            let a = group_cpu_seconds(pid);
            tokio::time::sleep(std::time::Duration::from_secs(2)).await;
            let b = group_cpu_seconds(pid);
            let cores = match (a, b) { (Some(a), Some(b)) => Some(((b - a) / 2.0).max(0.0)), _ => None };
            ok(json!({ "running": true, "cores": cores }))
        }
        "pipeline_status" => {
            let running = state.pipeline.lock().map(|p| p.running).unwrap_or(false);
            let m = state.events.1.lock().map_err(|_| CmdError("status unavailable".into()))?;
            let fcs_folder = std::path::Path::new(&m.metadata_path).parent().map(|p| p.to_string_lossy().to_string()).unwrap_or_default();
            ok(json!({
                "running": running,
                "started_ms": m.started_ms,
                "run_name": m.run_name,
                "metadata_path": m.metadata_path,
                "fcs_folder": fcs_folder,
                "log": m.log.iter().cloned().collect::<Vec<_>>(),
                "progress": m.progress,
                "done": m.done,
                "finished_ms": m.finished_ms,
                "cancelled": m.cancelled,
            }))
        }
        other => Err(CmdError(format!("Unknown command: {}", other))),
    }
}

async fn events(State(state): State<AppState>) -> Sse<impl Stream<Item = Result<Event, Infallible>>> {
    let rx = state.events.0.subscribe();
    let stream = BroadcastStream::new(rx).filter_map(|m| m.ok().map(|data| Ok(Event::default().data(data))));
    Sse::new(stream).keep_alive(KeepAlive::default())
}

// ── The nightly clear-out ───────────────────────────────────────────────
// Uploads and results are kept for the day only: at local midnight (TZ is
// Europe/Zurich in the image) everything in the work area is deleted, and on
// start-up anything from before the last midnight goes too. A run going at
// midnight keeps its own folder (its files, and the results it is about to
// write) until the following midnight; everything else goes as usual.

/// Seconds since local midnight, by the system clock and TZ.
fn seconds_since_midnight() -> u64 {
    #[cfg(unix)]
    unsafe {
        let now = libc::time(std::ptr::null_mut());
        let mut tm: libc::tm = std::mem::zeroed();
        libc::localtime_r(&now, &mut tm);
        (tm.tm_hour as u64) * 3600 + (tm.tm_min as u64) * 60 + (tm.tm_sec as u64)
    }
    #[cfg(not(unix))]
    {
        std::time::SystemTime::now().duration_since(std::time::UNIX_EPOCH).map(|d| d.as_secs() % 86400).unwrap_or(0)
    }
}

/// Delete everything in the work area last changed before `cutoff` (or
/// everything, if None), except the folder `keep`. Stops the Explorer first,
/// since it reads these files.
fn sweep_work(state: &AppState, cutoff: Option<std::time::SystemTime>, keep: Option<&std::path::Path>) -> usize {
    if let Ok(mut g) = state.explorer.lock() {
        if let Some((_, mut child)) = g.take() { let _ = child.kill(); let _ = child.wait(); }
    }
    let mut n = 0;
    if let Ok(entries) = std::fs::read_dir(&state.work) {
        for e in entries.flatten() {
            let path = e.path();
            if keep.is_some_and(|k| k.starts_with(&path)) { continue; }
            let old = match cutoff {
                None => true,
                Some(c) => newest_change(&path).map(|t| t < c).unwrap_or(true),
            };
            if !old { continue; }
            let gone = if path.is_dir() { std::fs::remove_dir_all(&path) } else { std::fs::remove_file(&path) };
            if gone.is_ok() { n += 1; }
        }
    }
    n
}

/// The latest modification time anywhere under a path (a folder written to
/// today counts as today's, even if it was made yesterday).
fn newest_change(path: &std::path::Path) -> Option<std::time::SystemTime> {
    let mut newest = std::fs::metadata(path).and_then(|m| m.modified()).ok()?;
    if path.is_dir() {
        if let Ok(entries) = std::fs::read_dir(path) {
            for e in entries.flatten() {
                if let Some(t) = newest_change(&e.path()) { if t > newest { newest = t; } }
            }
        }
    }
    Some(newest)
}

async fn nightly_clear_out(state: AppState) {
    // Start-up: yesterday's leftovers
    let since = seconds_since_midnight();
    let last_midnight = std::time::SystemTime::now() - std::time::Duration::from_secs(since);
    let busy = state.pipeline.lock().map(|p| p.running).unwrap_or(false);
    if !busy {
        let n = sweep_work(&state, Some(last_midnight), None);
        if n > 0 { println!("marmot-web: cleared {} item(s) left from before midnight", n); }
    }
    loop {
        let wait = 86400 - seconds_since_midnight();
        tokio::time::sleep(std::time::Duration::from_secs(wait.max(1) + 1)).await;
        // A run going right now keeps its folder, so its results are not
        // deleted the moment it finishes; that folder goes tomorrow night
        let running = state.pipeline.lock().map(|p| p.running).unwrap_or(false);
        let run_folder = state.events.1.lock().ok()
            .and_then(|m| std::path::Path::new(&m.metadata_path).parent().map(|p| p.to_path_buf()))
            .filter(|p| !p.as_os_str().is_empty());
        let keep = if running { run_folder.clone() } else { None };
        let n = sweep_work(&state, None, keep.as_deref());
        // A finished run whose folder has just gone is no longer there to show
        if !running {
            if let Ok(mut m) = state.events.1.lock() {
                if run_folder.is_some_and(|p| !p.exists()) { *m = RunMemory::default(); }
            }
        }
        match &keep {
            Some(k) => println!("marmot-web: midnight clear-out, {} item(s) deleted; {} is kept until tomorrow, as its run is still going", n, k.display()),
            None => println!("marmot-web: midnight clear-out, {} item(s) deleted", n),
        }
    }
}

// ── Starting and stopping ───────────────────────────────────────────────

/// A server that is listening but not yet answering: call `serve`.
pub struct Server {
    listener: tokio::net::TcpListener,
    app: Router,
    state: AppState,
    static_dir: PathBuf,
}

/// What is left in the starter's hands once the server is answering (local
/// mode): the way to stop the run and the Explorer when the app quits.
#[derive(Clone)]
pub struct Stopper(AppState);

impl Stopper {
    /// Stop any running pipeline and the Explorer.
    pub fn stop(&self) { stop_children(&self.0); }
    /// Is a pipeline run going right now?
    pub fn running(&self) -> bool { self.0.pipeline.lock().map(|p| p.running).unwrap_or(false) }
}

/// Make the work folder, set everything up and start listening.
pub async fn bind(cfg: Config) -> Result<Server, String> {
    std::fs::create_dir_all(&cfg.work).map_err(|e| format!("cannot make the work folder: {}", e))?;
    let work = std::fs::canonicalize(&cfg.work).map_err(|e| format!("cannot find the work folder: {}", e))?;

    // Local: this computer only. Otherwise IPv6 and IPv4 where the system
    // allows it (so "localhost" works either way), IPv4 alone where it does
    // not (some containers have no IPv6)
    let listener = if cfg.local {
        tokio::net::TcpListener::bind(("127.0.0.1", cfg.port)).await
    } else {
        match tokio::net::TcpListener::bind(("::", cfg.port)).await {
            Ok(l) => Ok(l),
            Err(_) => tokio::net::TcpListener::bind(("0.0.0.0", cfg.port)).await,
        }
    }.map_err(|e| format!("cannot listen on the port: {}", e))?;
    let port = listener.local_addr().map(|a| a.port()).map_err(|e| e.to_string())?;

    let (tx, _) = broadcast::channel::<String>(4096);
    let state = AppState {
        // Local: the user's own disk is the only limit
        max_upload_bytes: if cfg.local { u64::MAX } else { (cfg.max_upload_mb as u64) * 1024 * 1024 },
        events: WebSink(tx, Arc::new(Mutex::new(RunMemory::default()))),
        pipeline: Arc::new(Mutex::new(PipelineProcess::new())),
        rscript: cfg.rscript,
        work,
        local: cfg.local,
        port,
        template: cfg.template,
        static_dir: cfg.static_dir.clone(),
        explorer: Arc::new(Mutex::new(None)),
        client: hyper_util::client::legacy::Client::builder(hyper_util::rt::TokioExecutor::new()).build_http(),
    };

    let upload_limit = if cfg.local { DefaultBodyLimit::disable() }
        else { DefaultBodyLimit::max(cfg.max_upload_mb * 1024 * 1024 + 1024 * 1024) };
    let mut app = Router::new()
        .route("/api/events", get(events))
        .route("/api/upload", post(upload).layer(upload_limit))
        .route("/api/file", get(file))
        .route("/api/zip", get(zip_folder))
        // The Explorer's pages use relative links, so it lives at /explorer/
        .route("/explorer", get(|| async { axum::response::Redirect::permanent("explorer/") }))
        .route("/explorer/", axum::routing::any(explorer_proxy))
        .route("/explorer/*rest", axum::routing::any(explorer_proxy))
        .route("/api/:cmd", post(command));
    if cfg.local {
        app = app.route("/", get(local_index)).route("/index.html", get(local_index));
    }
    let mut app = app.fallback_service(ServeDir::new(&cfg.static_dir).append_index_html_on_directories(true));
    if cfg.local {
        app = app.layer(axum::middleware::from_fn_with_state(state.clone(), local_only));
    }
    let app = app.with_state(state.clone());

    Ok(Server { listener, app, state, static_dir: cfg.static_dir })
}

impl Server {
    /// The port the server listens on (the one picked, if the config said 0).
    pub fn port(&self) -> u16 { self.state.port }
    /// The work folder, as the server knows it.
    pub fn work(&self) -> &std::path::Path { &self.state.work }
    /// The way to stop the run and the Explorer from outside.
    pub fn stopper(&self) -> Stopper { Stopper(self.state.clone()) }

    /// Answer requests until `shutdown` completes; then stop the run and the
    /// Explorer. marmot-web also keeps the work area tidy (the nightly
    /// clear-out); in local mode nothing is ever cleared.
    pub async fn serve(self, shutdown: impl std::future::Future<Output = ()> + Send + 'static) -> Result<(), String> {
        let Server { listener, app, state, static_dir } = self;
        if state.local {
            println!("MARMOT: serving {} at http://127.0.0.1:{}/; work area {}", static_dir.display(), state.port, state.work.display());
        } else {
            tokio::spawn(nightly_clear_out(state.clone()));
            println!("marmot-web: serving {} on port {}; work area {}", static_dir.display(), state.port, state.work.display());
        }
        let local = state.local;
        axum::serve(listener, app)
            .with_graceful_shutdown(async move {
                shutdown.await;
                if !local { println!("marmot-web: stopping"); }
                stop_children(&state);
            })
            .await
            .map_err(|e| e.to_string())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn only_plain_web_addresses_open_in_the_browser() {
        for bad in ["file:///etc/passwd", "/Applications/Calculator.app", "javascript:alert(1)", "http://a b", "http://a\nb", "-R", ""] {
            assert!(open_in_browser(bad).is_err(), "{:?}", bad);
        }
    }

    #[test]
    fn saved_files_never_replace_one_already_there() {
        let dir = std::env::temp_dir().join(format!("marmot-free-name-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let first = free_name(&dir, "gates.json");
        assert_eq!(first, dir.join("gates.json"));
        std::fs::write(&first, "").unwrap();
        let second = free_name(&dir, "../gates.json");
        assert_eq!(second, dir.join("gates 2.json"));
        std::fs::write(&second, "").unwrap();
        assert_eq!(free_name(&dir, "gates.json"), dir.join("gates 3.json"));
        std::fs::remove_dir_all(&dir).unwrap();
    }
}
