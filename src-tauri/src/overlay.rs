use tauri::{AppHandle, Manager, WebviewUrl, WebviewWindowBuilder};

pub fn show_overlay(app: &AppHandle) -> Result<(), String> {
    // Try to get existing overlay window
    if let Some(window) = app.get_webview_window("overlay") {
        window.show().map_err(|e| e.to_string())?;
        let _ = window.set_focus();
        return Ok(());
    }

    // Create new overlay window if it doesn't exist
    let window = WebviewWindowBuilder::new(app, "overlay", WebviewUrl::App("index.html".into()))
        .title("Repose - Pausa")
        .fullscreen(true)
        .decorations(false)
        .always_on_top(true)
        .skip_taskbar(true)
        .build()
        .map_err(|e| e.to_string())?;

    let _ = window.set_focus();

    Ok(())
}

pub fn hide_overlay(app: &AppHandle) -> Result<(), String> {
    if let Some(window) = app.get_webview_window("overlay") {
        window.destroy().map_err(|e| e.to_string())?;
    }
    Ok(())
}
