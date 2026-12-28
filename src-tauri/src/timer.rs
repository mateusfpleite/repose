use std::sync::Arc;
use std::time::{Duration, Instant};

use chrono::Local;
use tauri::{AppHandle, Emitter, Manager};

use crate::daily_plan::{self, PlanEvent};
use crate::{overlay, storage, AppState};

pub struct TimerState {
    last_reset: Instant,
    pause: Option<(Instant, u64)>,
}

impl TimerState {
    pub fn new() -> Self {
        Self {
            last_reset: Instant::now(),
            pause: None,
        }
    }

    pub fn reset(&mut self) {
        self.last_reset = Instant::now();
    }

    pub fn remaining_seconds(&self, interval_minutes: u64) -> u64 {
        interval_minutes
            .saturating_mul(60)
            .saturating_sub(self.last_reset.elapsed().as_secs())
    }

    pub fn pause_remaining(&self) -> Option<u64> {
        self.pause
            .map(|(start, duration)| duration.saturating_sub(start.elapsed().as_secs()))
    }

    pub fn start_pause(&mut self, app: &AppHandle, duration: u64) -> Result<(), String> {
        if self.pause.is_none() {
            overlay::show_overlay(app)?;
            self.pause = Some((Instant::now(), duration));
            let _ = app.emit_to("overlay", "pause-tick", duration);
        }
        Ok(())
    }

    pub fn finish_pause(&mut self, app: &AppHandle) -> Result<(), String> {
        if self.pause_remaining() != Some(0) {
            return Err("The break is still in progress".into());
        }
        overlay::hide_overlay(app)?;
        self.pause = None;
        self.reset();
        Ok(())
    }
}

pub async fn start_timer_loop(app: AppHandle, state: Arc<AppState>) {
    let mut ticks = tokio::time::interval(Duration::from_secs(1));
    ticks.set_missed_tick_behavior(tokio::time::MissedTickBehavior::Skip);
    let mut was_in_focus = false;
    let mut last_tray = None;
    let mut prompt_pending = false;
    let mut save_pending = false;

    loop {
        ticks.tick().await;
        let mut data = state.data.lock().await;
        let now = Local::now();
        let seconds = now.timestamp() as u64;
        let minute = daily_plan::minute_of_day(&now);
        let refreshed = data.refresh(seconds, &storage::today_string());
        let event = data.daily_plan.tick(seconds, minute);
        if refreshed || event.is_some() {
            save_pending = true;
            let _ = app.emit("daily-plan-changed", ());
        }
        if save_pending {
            save_pending = storage::save_data(&app, &data).is_err();
        }
        if refreshed {
            let _ = app.emit("dnd-status-changed", ());
        }
        let focus = data.daily_plan.focus_until(minute);
        if focus.is_some() != was_in_focus {
            was_in_focus = focus.is_some();
            let _ = app.emit("daily-plan-changed", ());
        }

        let mut timer = state.timer.lock().await;
        prompt_pending =
            (prompt_pending || event == Some(PlanEvent::Show)) && !data.daily_plan.locked;
        let remaining = timer.remaining_seconds(data.config.interval_minutes);
        let dnd = data.dnd.is_active(seconds);
        if let Some(left) = timer.pause_remaining() {
            let _ = app.emit_to("overlay", "pause-tick", left);
        } else if dnd {
            timer.reset();
        } else {
            if let Some(main) = app.get_webview_window("main") {
                if main.is_visible().unwrap_or(false) {
                    let _ = main.emit("timer-tick", remaining);
                }
            }
            if remaining == 0 && focus.is_none() {
                if let Err(error) = timer.start_pause(&app, data.config.pause_duration_seconds) {
                    eprintln!("Could not show break: {error}");
                }
            }
        }
        if prompt_pending && timer.pause_remaining().is_none() {
            crate::tray::open_main(&app, Some("show-daily-plan"));
            prompt_pending = false;
        }
        let status = crate::tray::Status {
            minutes: remaining.div_ceil(60),
            focus,
            dnd,
            uses_left: storage::MAX_DND_USES_PER_DAY.saturating_sub(data.dnd.uses_today),
            paused: timer.pause_remaining().is_some(),
        };
        if last_tray.as_ref() != Some(&status) {
            app.state::<crate::tray::Controls>().update(&status);
            last_tray = Some(status);
        }
    }
}
