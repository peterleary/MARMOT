//! marmot-web: the MARMOT app in a browser (private beta), for a shared
//! server. The server itself lives in the library (src/server.rs), where the
//! desktop app uses it too; this program reads the settings and starts it.
//!
//! Settings (environment variables):
//!   MARMOT_WEB_PORT    port to listen on (default 3838, ShinyProxy's usual)
//!   MARMOT_WEB_STATIC  folder with the built screens (default ./dist)
//!   MARMOT_WEB_RSCRIPT Rscript to use (default "Rscript" on the PATH)
//!   MARMOT_WEB_WORK    where uploads and results live (default <tmp>/marmot-web)
//!   MARMOT_WEB_MAX_UPLOAD_MB  most data in one upload folder, in MB (default 2048)

use std::path::PathBuf;

use marmot_gui_lib::server::{self, Config};

#[tokio::main]
async fn main() {
    let port: u16 = std::env::var("MARMOT_WEB_PORT").ok().and_then(|p| p.parse().ok()).unwrap_or(3838);
    let static_dir = std::env::var("MARMOT_WEB_STATIC").unwrap_or_else(|_| "dist".into());
    let rscript = std::env::var("MARMOT_WEB_RSCRIPT").unwrap_or_else(|_| "Rscript".into());
    let work = std::env::var("MARMOT_WEB_WORK").map(PathBuf::from).unwrap_or_else(|_| std::env::temp_dir().join("marmot-web"));
    let max_upload_mb: usize = std::env::var("MARMOT_WEB_MAX_UPLOAD_MB").ok().and_then(|v| v.parse().ok()).unwrap_or(2048);

    let server = server::bind(Config {
        local: false,
        port,
        static_dir: PathBuf::from(static_dir),
        work,
        rscript: Some(rscript),
        max_upload_mb,
        template: None,
    }).await.unwrap_or_else(|e| panic!("{}", e));

    // Stop on Ctrl-C and on SIGTERM (docker stop, ShinyProxy). In a container
    // this program is process 1, which Linux does not stop by default, so it
    // must listen itself; on the way out it stops the run and the Explorer.
    let shutdown = async {
        let ctrl_c = async { let _ = tokio::signal::ctrl_c().await; };
        #[cfg(unix)]
        let term = async {
            if let Ok(mut s) = tokio::signal::unix::signal(tokio::signal::unix::SignalKind::terminate()) { s.recv().await; }
        };
        #[cfg(not(unix))]
        let term = std::future::pending::<()>();
        tokio::select! { _ = ctrl_c => {}, _ = term => {} }
    };
    server.serve(shutdown).await.expect("server stopped");
}
