pub mod commands;
pub mod excel;
pub mod process;
#[cfg(feature = "web")]
pub mod server;

// The desktop app shows the same screens as the web app: it starts the web
// server (src/server.rs) inside itself, in local mode, on 127.0.0.1 and a
// free port, and its window simply shows that address. So there is one set
// of screens, and everything the browser version can do works on the user's
// own computer. The window's page talks to the server over HTTP, as a
// browser would, and never to Tauri's own commands.

/// The app's own address is http://127.0.0.1:<this port>/. It is the same
/// every time, because what the page keeps between sessions (the saved
/// settings sets) is kept per address. If another program has the port, the
/// next ones are tried, and then any free port (the saved sets are then not
/// seen until the usual port is free again).
#[cfg(feature = "local")]
const LOCAL_PORTS: [u16; 4] = [47813, 47814, 47815, 0];

/// Set once the user has agreed to quit while a run is going.
#[cfg(feature = "local")]
static QUITTING: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);
#[cfg(feature = "local")]
static ASKING: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);

/// A run is going and the user is closing the app: ask first, as quitting
/// stops the run. (In a browser the page asks; the app's window cannot.)
#[cfg(feature = "local")]
fn ask_before_quitting(app: &tauri::AppHandle) {
    use std::sync::atomic::Ordering;
    use tauri_plugin_dialog::{DialogExt, MessageDialogButtons};
    if ASKING.swap(true, Ordering::SeqCst) { return; }
    let handle = app.clone();
    use tauri::Manager;
    let mut question = app.dialog()
        .message("The marmots are still digging. Quitting MARMOT stops the run, and it would have to start again from the beginning.")
        .title("Quit MARMOT?")
        .buttons(MessageDialogButtons::OkCancelCustom("Stop the run and quit".into(), "Keep going".into()));
    // Hung on the window as a sheet, so it is seen wherever the window is
    if let Some(window) = app.get_webview_window("main") {
        let _ = window.unminimize();
        let _ = window.set_focus();
        question = question.parent(&window);
    }
    question
        .show(move |quit| {
            ASKING.store(false, Ordering::SeqCst);
            if quit {
                QUITTING.store(true, Ordering::SeqCst);
                handle.exit(0);
            }
        });
}

/// Should closing wait for the user's answer?
#[cfg(feature = "local")]
fn run_in_the_way(app: &tauri::AppHandle) -> bool {
    use tauri::Manager;
    !QUITTING.load(std::sync::atomic::Ordering::SeqCst)
        && app.try_state::<server::Stopper>().is_some_and(|s| s.running())
}

#[cfg(feature = "local")]
#[cfg_attr(mobile, tauri::mobile_entry_point)]
pub fn run() {
    use tauri::Manager;

    let app = tauri::Builder::default()
        // Only for the question asked before quitting mid-run (Rust side).
        // The page never uses Tauri's dialogs: it brings its own (dialogs.js)
        .plugin(tauri_plugin_dialog::init())
        .on_window_event(|window, event| {
            if let tauri::WindowEvent::CloseRequested { api, .. } = event {
                let app = window.app_handle();
                if run_in_the_way(app) {
                    api.prevent_close();
                    ask_before_quitting(app);
                }
            }
        })
        // The Mac's own Quit (the menu, Cmd+Q) ends the app without asking
        // anyone, so MARMOT brings its own, which asks first mid-run
        .menu(|app| {
            use tauri::menu::{MenuBuilder, MenuItemBuilder, SubmenuBuilder};
            let quit = MenuItemBuilder::with_id("marmot-quit", "Quit MARMOT").accelerator("CmdOrCtrl+Q").build(app)?;
            let marmot = SubmenuBuilder::new(app, "MARMOT")
                .about(None).separator().hide().hide_others().show_all().separator().item(&quit).build()?;
            let edit = SubmenuBuilder::new(app, "Edit")
                .undo().redo().separator().cut().copy().paste().select_all().build()?;
            let window = SubmenuBuilder::new(app, "Window").minimize().close_window().build()?;
            MenuBuilder::new(app).items(&[&marmot, &edit, &window]).build()
        })
        .on_menu_event(|app, event| {
            if event.id().as_ref() == "marmot-quit" {
                if run_in_the_way(app) { ask_before_quitting(app); } else { app.exit(0); }
            }
        })
        .setup(|app| {
            let resources = app.path().resource_dir()?;
            let env_path = |name: &str| std::env::var_os(name).filter(|v| !v.is_empty()).map(std::path::PathBuf::from);
            // The work folder is ~/MARMOT: the user's own files, never cleared
            // by the app. (The overrides are for testing and development.)
            let work = env_path("MARMOT_LOCAL_WORK")
                .unwrap_or_else(|| std::path::Path::new(&process::runner::home_dir()).join("MARMOT"));
            let config = server::Config {
                local: true,
                port: 0,   // set below
                static_dir: env_path("MARMOT_LOCAL_STATIC").unwrap_or_else(|| resources.join("dist")),
                work,
                rscript: None,
                max_upload_mb: 0,
                template: Some(resources.join("MARMOT_Metadata.xlsx")),
            };
            let wanted: Vec<u16> = match std::env::var("MARMOT_LOCAL_PORT").ok().and_then(|p| p.parse().ok()) {
                Some(p) => vec![p],
                None => LOCAL_PORTS.to_vec(),
            };
            let mut bound = Err("no port to try".to_string());
            for port in wanted {
                bound = tauri::async_runtime::block_on(server::bind(server::Config { port, ..config.clone() }));
                match &bound {
                    Ok(_) => break,
                    Err(e) => println!("MARMOT: port {} is not free ({}); trying the next", port, e),
                }
            }
            let server = bound?;
            let port = server.port();
            if port != LOCAL_PORTS[0] {
                println!("MARMOT: using port {} this time, not the usual {}. Saved settings sets are kept per port, so they may seem to be missing.", port, LOCAL_PORTS[0]);
            }
            let address = format!("http://127.0.0.1:{}/", port);
            // Where to find the app's page from outside (for a look in a
            // browser when something is wrong); beside the other MARMOT notes
            let note = std::path::Path::new(&process::runner::home_dir()).join(".config").join("marmot");
            let _ = std::fs::create_dir_all(&note);
            let _ = std::fs::write(note.join("local_server.txt"), &address);
            app.manage(server.stopper());
            tauri::async_runtime::spawn(async move {
                if let Err(e) = server.serve(std::future::pending::<()>()).await {
                    eprintln!("MARMOT: the local server stopped: {}", e);
                }
            });

            // A link to anywhere else opens in the user's own browser; the
            // window itself only ever shows the app's own page
            let ours = move |url: &tauri::Url| {
                !matches!(url.scheme(), "http" | "https")
                    || (url.host_str() == Some("127.0.0.1") && url.port() == Some(port))
            };
            tauri::WebviewWindowBuilder::new(app, "main", tauri::WebviewUrl::External(address.parse()?))
                .title("MARMOT")
                .inner_size(1280.0, 800.0)
                .min_inner_size(900.0, 600.0)
                .resizable(true)
                // Files dropped on the window go to the page, as in a browser
                .disable_drag_drop_handler()
                // A long run must keep its log and progress going while the
                // window is hidden or behind others
                .background_throttling(tauri::utils::config::BackgroundThrottlingPolicy::Disabled)
                // The screens save files through the server and show them in
                // the Finder. Should the page still start a download, let it
                // through (it lands in the Downloads folder) rather than
                // have it vanish
                .on_download(|_, _| true)
                .on_navigation(move |url| {
                    if ours(url) { return true; }
                    let _ = server::open_in_browser(url.as_str());
                    false
                })
                // The window has no tabs: what a browser would open in a new
                // tab (a link, the report, the Explorer) goes to the browser
                .on_new_window(|url, _| {
                    let _ = server::open_in_browser(url.as_str());
                    tauri::webview::NewWindowResponse::Deny
                })
                .build()?;
            Ok(())
        })
        .build(tauri::generate_context!())
        .expect("error while running tauri application");

    // On the way out, stop the run and the Explorer
    app.run(|app, event| match event {
        tauri::RunEvent::ExitRequested { code: None, api, .. } if run_in_the_way(app) => {
            api.prevent_exit();
            ask_before_quitting(app);
        }
        tauri::RunEvent::Exit => {
            if let Some(stopper) = app.try_state::<server::Stopper>() { stopper.stop(); }
        }
        _ => {}
    });
}
