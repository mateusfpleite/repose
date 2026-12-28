mod daily_plan;
mod overlay;
mod storage;
mod timer;
mod tray;

use chrono::Local;
use daily_plan::{DailyPlanView, FocusWindow};
use std::sync::Arc;
use storage::{AppData, Config};
use tauri::{Emitter, Manager};
use timer::TimerState;
use tokio::sync::Mutex;

pub struct AppState {
    pub timer: Mutex<TimerState>,
    pub data: Mutex<AppData>,
}

#[tauri::command]
async fn get_config(state: tauri::State<'_, Arc<AppState>>) -> Result<(u64, u64, u32), String> {
    let data = state.data.lock().await;
    Ok((
        data.config.interval_minutes,
        data.config.pause_duration_seconds,
        data.settings_lock.changes_today,
    ))
}

#[tauri::command]
async fn set_config(
    app: AppHandle,
    state: tauri::State<'_, Arc<AppState>>,
    interval_minutes: u64,
    pause_duration_seconds: u64,
) -> Result<(), String> {
    let mut data = state.data.lock().await;
    let refreshed = data.save_changes(
        &Local::now(),
        |updated| updated.apply_config(interval_minutes, pause_duration_seconds),
        |updated| storage::save_data(&app, updated),
    )?;
    notify_refresh(&app, refreshed);
    Ok(())
}

// DND Commands
#[tauri::command]
async fn get_dnd_status(state: tauri::State<'_, Arc<AppState>>) -> Result<(bool, u32), String> {
    let data = state.data.lock().await;
    let is_active = data.dnd.is_active(storage::now_secs());
    let remaining_uses = storage::MAX_DND_USES_PER_DAY.saturating_sub(data.dnd.uses_today);
    Ok((is_active, remaining_uses))
}

#[tauri::command]
async fn activate_dnd(
    app: AppHandle,
    state: tauri::State<'_, Arc<AppState>>,
) -> Result<bool, String> {
    let mut data = state.data.lock().await;

    if state.timer.lock().await.pause_remaining().is_some()
        || data.dnd.is_active(storage::now_secs())
        || data.dnd.uses_today >= storage::MAX_DND_USES_PER_DAY
    {
        return Ok(false); // No uses remaining
    }

    let mut updated = data.clone();
    updated.dnd.uses_today += 1;
    updated.dnd.active_until = Some(storage::now_secs() + 3600); // 1 hour

    storage::save_data(&app, &updated)?;
    *data = updated;
    Ok(true)
}

#[tauri::command]
async fn deactivate_dnd(
    app: AppHandle,
    state: tauri::State<'_, Arc<AppState>>,
) -> Result<(), String> {
    let mut data = state.data.lock().await;
    let mut timer = state.timer.lock().await;
    if timer.pause_remaining().is_some() || data.dnd.active_until.is_none() {
        return Ok(());
    }
    let mut updated = data.clone();
    updated.dnd.active_until = None;
    storage::save_data(&app, &updated)?;
    *data = updated;
    timer.reset();
    Ok(())
}

// Daily Plan Commands
#[tauri::command]
async fn get_daily_plan(state: tauri::State<'_, Arc<AppState>>) -> Result<DailyPlanView, String> {
    let data = state.data.lock().await;
    let now = Local::now();
    let mut snapshot = data.clone();
    snapshot.refresh(now.timestamp() as u64, &now.date_naive().to_string());
    Ok(snapshot.plan_view(&now))
}

#[tauri::command]
async fn save_daily_plan(
    app: AppHandle,
    state: tauri::State<'_, Arc<AppState>>,
    expected_day: String,
    windows: Vec<FocusWindow>,
    personal: Option<Config>,
) -> Result<DailyPlanView, String> {
    let mut data = state.data.lock().await;
    let now = Local::now();
    let refreshed = data.save_changes(
        &now,
        |updated| updated.confirm_plan(&now, &expected_day, windows, personal),
        |updated| storage::save_data(&app, updated),
    )?;
    notify_refresh(&app, refreshed);
    Ok(data.plan_view(&now))
}

fn notify_refresh(app: &AppHandle, refreshed: bool) {
    if refreshed {
        let _ = app.emit("daily-plan-changed", ());
        let _ = app.emit("dnd-status-changed", ());
    }
}

// Overlay Commands
#[tauri::command]
async fn start_pause(app: AppHandle, state: tauri::State<'_, Arc<AppState>>) -> Result<(), String> {
    let data = state.data.lock().await;
    state
        .timer
        .lock()
        .await
        .start_pause(&app, data.config.pause_duration_seconds)
}

#[tauri::command]
async fn hide_pause_overlay(
    app: AppHandle,
    state: tauri::State<'_, Arc<AppState>>,
) -> Result<(), String> {
    state.timer.lock().await.finish_pause(&app)
}

#[tauri::command]
async fn quit_app(app: AppHandle, state: tauri::State<'_, Arc<AppState>>) -> Result<(), String> {
    if state.timer.lock().await.pause_remaining().is_some() {
        return Err("Finish the break before quitting".into());
    }
    app.exit(0);
    Ok(())
}

use tauri::AppHandle;

#[cfg_attr(mobile, tauri::mobile_entry_point)]
pub fn run() {
    tauri::Builder::default()
        .enable_macos_default_menu(false)
        .plugin(tauri_plugin_opener::init())
        .setup(move |app| {
            let profile = app.path().app_data_dir()?;
            let Some(lock) = storage::lock_profile(&profile)? else {
                app.handle().exit(0);
                return Ok(());
            };
            app.manage(lock);

            let data = storage::load_data(app.handle());

            let app_state = Arc::new(AppState {
                timer: Mutex::new(TimerState::new()),
                data: Mutex::new(data),
            });

            app.manage(app_state.clone());

            // Create system tray (keep reference to prevent drop)
            let _tray = tray::create_tray(app.handle())?;
            app.manage(_tray);

            let app_handle = app.handle().clone();

            // Start timer loop in background
            tauri::async_runtime::spawn(async move {
                timer::start_timer_loop(app_handle, app_state).await;
            });

            Ok(())
        })
        .invoke_handler(tauri::generate_handler![
            get_config,
            set_config,
            get_dnd_status,
            activate_dnd,
            deactivate_dnd,
            get_daily_plan,
            save_daily_plan,
            start_pause,
            hide_pause_overlay,
            quit_app,
        ])
        .on_window_event(|window, event| {
            // Block close on overlay window (Alt+F4)
            if let tauri::WindowEvent::CloseRequested { api, .. } = event {
                match window.label() {
                    "overlay" => {
                        api.prevent_close();
                    }
                    "main" => {
                        // Keep app running in tray; hide main window instead of quitting
                        api.prevent_close();
                        let _ = window.hide();
                    }
                    _ => {}
                }
            }
        })
        .run(tauri::generate_context!())
        .expect("error while running tauri application");
}
