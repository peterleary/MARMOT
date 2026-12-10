fn main() {
    // The Tauri build step is only for the desktop app; the web server has none
    if std::env::var("CARGO_FEATURE_DESKTOP").is_ok() {
        tauri_build::build()
    }
}
