use tauri::{
    menu::{Menu, MenuItem},
    tray::{TrayIcon, TrayIconBuilder},
    AppHandle, Emitter, Manager, Wry,
};

#[derive(PartialEq)]
pub struct Status {
    pub minutes: u64,
    pub focus: Option<u32>,
    pub dnd: bool,
    pub uses_left: u32,
    pub paused: bool,
}

pub struct Controls {
    next: MenuItem<Wry>,
    dnd: MenuItem<Wry>,
    quit: MenuItem<Wry>,
    pause: MenuItem<Wry>,
    plan: MenuItem<Wry>,
    settings: MenuItem<Wry>,
}

impl Controls {
    pub fn update(&self, status: &Status) {
        let text = if status.paused {
            "Pausa em andamento".to_string()
        } else if status.dnd {
            "Não perturbe ativo".to_string()
        } else if let Some(end) = status.focus {
            format!("Foco até {:02}:{:02}", end / 60, end % 60)
        } else {
            format!("Próxima pausa em {} min", status.minutes)
        };
        let _ = self.next.set_text(text);
        let _ = self.plan.set_enabled(!status.paused);
        let _ = self.settings.set_enabled(!status.paused);
        let _ = self.quit.set_enabled(!status.paused);
        let _ = self.pause.set_enabled(!status.paused);
        let _ = self
            .dnd
            .set_enabled(!status.paused && (status.dnd || status.uses_left > 0));
        let _ = self.dnd.set_text(if status.dnd {
            "Encerrar não perturbe".into()
        } else {
            format!("Não perturbe ({} restantes)", status.uses_left)
        });
    }
}

pub fn open_main(app: &AppHandle, event: Option<&str>) {
    if let Some(window) = app.get_webview_window("main") {
        let _ = window.show();
        let _ = window.set_focus();
        if let Some(event) = event {
            let _ = window.emit(event, ());
        }
    }
}

fn open_from_tray(app: &AppHandle, event: Option<&'static str>) {
    let app = app.clone();
    tauri::async_runtime::spawn(async move {
        let state = app.state::<std::sync::Arc<crate::AppState>>();
        let timer = state.timer.lock().await;
        if timer.pause_remaining().is_none() {
            open_main(&app, event);
        }
    });
}

pub fn create_tray(app: &AppHandle) -> tauri::Result<TrayIcon> {
    let item =
        |id: &str, label: &str, enabled| MenuItem::with_id(app, id, label, enabled, None::<&str>);
    let controls = Controls {
        next: item("next", "Próxima pausa", false)?,
        quit: item("quit", "Sair", true)?,
        pause: item("pause_now", "Pausar agora", true)?,
        dnd: item("dnd", "Não perturbe", true)?,
        plan: item("plan", "Plano de hoje", true)?,
        settings: item("settings", "Configurações", true)?,
    };
    let menu = Menu::with_items(
        app,
        &[
            &controls.next,
            &controls.pause,
            &controls.dnd,
            &controls.plan,
            &controls.settings,
            &controls.quit,
        ],
    )?;
    app.manage(controls);
    TrayIconBuilder::new()
        .icon(app.default_window_icon().unwrap().clone())
        .menu(&menu)
        .tooltip("Repose")
        .on_menu_event(|app, event| match event.id.as_ref() {
            "quit" => {
                let app = app.clone();
                tauri::async_runtime::spawn(async move {
                    let _ = crate::quit_app(app.clone(), app.state()).await;
                });
            }
            "pause_now" => {
                let app = app.clone();
                tauri::async_runtime::spawn(async move {
                    let _ = crate::start_pause(app.clone(), app.state()).await;
                });
            }
            "dnd" => {
                let _ = app.emit_to("main", "toggle-dnd", ());
            }
            "settings" => open_from_tray(app, Some("show-settings")),
            "plan" => open_from_tray(app, Some("open-plan")),
            _ => {}
        })
        .on_tray_icon_event(|tray, event| {
            if let tauri::tray::TrayIconEvent::Click {
                button: tauri::tray::MouseButton::Left,
                button_state: tauri::tray::MouseButtonState::Up,
                ..
            } = event
            {
                open_from_tray(tray.app_handle(), None);
            }
        })
        .build(app)
}
