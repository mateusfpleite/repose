use chrono::{DateTime, Local, TimeZone, Utc};
use serde::{Deserialize, Serialize};
use std::fs;
use std::io::Write;
use std::path::{Path, PathBuf};
use tauri::{AppHandle, Manager};

use crate::daily_plan::DailyPlan;

pub const MAX_DND_USES_PER_DAY: u32 = 2;
pub const MAX_SETTINGS_CHANGES_PER_DAY: u32 = 2;

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Config {
    pub interval_minutes: u64,
    pub pause_duration_seconds: u64,
}

#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct DndState {
    pub uses_today: u32,
    pub active_until: Option<u64>, // Unix timestamp
}

#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct SettingsLock {
    pub changes_today: u32,
}

#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct AppData {
    pub config: Config,
    pub dnd: DndState,
    #[serde(default)]
    pub settings_lock: SettingsLock,
    /// Local date (YYYY-MM-DD) the daily quotas belong to
    #[serde(default)]
    pub day: String,
    #[serde(default)]
    pub daily_plan: DailyPlan,
}

impl AppData {
    /// Starts fresh daily quotas on a new day and ends an expired DND.
    /// Returns true when something changed and should be saved.
    pub fn refresh(&mut self, now: u64, today: &str) -> bool {
        let mut changed = false;

        if self.day != today {
            self.day = today.to_string();
            self.dnd.uses_today = 0;
            self.settings_lock.changes_today = 0;
            self.daily_plan = DailyPlan::default();
            changed = true;
        }

        if self.dnd.active_until.is_some() && !self.dnd.is_active(now) {
            self.dnd.active_until = None;
            changed = true;
        }

        changed
    }

    pub fn apply_config(&mut self, interval_minutes: u64, pause_duration_seconds: u64) -> Result<(), String> {
        if interval_minutes == 0 || pause_duration_seconds == 0 {
            return Err("Choose a positive interval and break duration".into());
        }
        if self.settings_lock.changes_today >= MAX_SETTINGS_CHANGES_PER_DAY {
            return Err("Settings are locked until tomorrow".to_string());
        }

        self.settings_lock.changes_today += 1;
        self.config.interval_minutes = interval_minutes;
        self.config.pause_duration_seconds = pause_duration_seconds;
        Ok(())
    }
}

impl DndState {
    pub fn is_active(&self, now: u64) -> bool {
        self.active_until.is_some_and(|until| now < until)
    }
}

impl Default for Config {
    fn default() -> Self {
        Self {
            // Short interval in debug builds so pauses can be tested quickly
            interval_minutes: if cfg!(debug_assertions) { 1 } else { 45 },
            pause_duration_seconds: 30,
        }
    }
}

pub fn now_secs() -> u64 {
    Utc::now().timestamp() as u64
}

pub fn today_string() -> String {
    day_key(Utc::now(), &Local)
}

fn day_key(instant: DateTime<Utc>, tz: &impl TimeZone) -> String {
    instant.with_timezone(tz).date_naive().to_string()
}

/// Keep this handle alive for the lifetime of the profile's writer. The OS
/// releases the lock even if the application crashes.
pub fn lock_profile(directory: &Path) -> std::io::Result<Option<fs::File>> {
    fs::create_dir_all(directory)?;
    let lock = fs::OpenOptions::new()
        .read(true)
        .write(true)
        .create(true)
        .truncate(false)
        .open(directory.join("repose.lock"))?;
    match lock.try_lock() {
        Ok(()) => Ok(Some(lock)),
        Err(fs::TryLockError::WouldBlock) => Ok(None),
        Err(fs::TryLockError::Error(err)) => Err(err),
    }
}

fn get_data_path(app: &AppHandle) -> PathBuf {
    let mut path = app.path().app_data_dir().expect("Failed to get app data dir");
    fs::create_dir_all(&path).ok();
    path.push("data.json");
    path
}

pub fn load_data(app: &AppHandle) -> AppData {
    let path = get_data_path(app);

    if path.exists() {
        match fs::read_to_string(&path) {
            Ok(content) => {
                match serde_json::from_str::<AppData>(&content) {
                    Ok(mut data) => {
                        data.refresh(now_secs(), &today_string());
                        return data;
                    }
                    Err(_) => {}
                }
            }
            Err(_) => {}
        }
    }

    AppData::default()
}

pub fn save_data(app: &AppHandle, data: &AppData) -> Result<(), String> {
    let path = get_data_path(app);
    let content = serde_json::to_string_pretty(data)
        .map_err(|e| format!("Failed to serialize: {}", e))?;
    let mut file = tempfile::NamedTempFile::new_in(path.parent().expect("data directory"))
        .map_err(|e| format!("Failed to create data file: {e}"))?;
    file.write_all(content.as_bytes()).and_then(|_| file.as_file().sync_all())
        .map_err(|e| format!("Failed to write data: {e}"))?;
    file.persist(path).map_err(|e| format!("Failed to replace data file: {e}"))?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use chrono::{FixedOffset, TimeZone, Utc};

    fn data_on(day: &str) -> AppData {
        AppData { day: day.to_string(), ..AppData::default() }
    }

    #[test]
    fn a_second_writer_can_open_the_profile_only_after_the_first_exits() {
        let directory = tempfile::tempdir().unwrap();
        let first = lock_profile(directory.path()).unwrap().unwrap();
        assert!(lock_profile(directory.path()).unwrap().is_none());
        drop(first);
        assert!(lock_profile(directory.path()).unwrap().is_some());
    }

    #[test]
    fn expired_dnd_is_cleared_on_refresh() {
        let mut data = data_on("2026-09-28");
        data.dnd.active_until = Some(1_000);
        assert!(data.dnd.is_active(999));

        assert!(data.refresh(1_000, "2026-09-28"));
        assert_eq!(data.dnd.active_until, None);
        assert!(!data.dnd.is_active(1_000));
    }

    #[test]
    fn new_day_resets_quotas() {
        let mut data = data_on("2026-09-27");
        data.dnd.uses_today = 2;
        data.settings_lock.changes_today = 2;
        data.daily_plan.locked = true;

        assert!(data.refresh(0, "2026-09-28"));
        assert_eq!(data.day, "2026-09-28");
        assert_eq!(data.dnd.uses_today, 0);
        assert_eq!(data.settings_lock.changes_today, 0);
        assert!(!data.daily_plan.locked);
    }

    #[test]
    fn settings_lock_after_two_changes_a_day() {
        let mut data = AppData::default();
        data.apply_config(30, 60).unwrap();
        data.apply_config(60, 45).unwrap();

        assert!(data.apply_config(90, 30).is_err());
        assert_eq!(data.config.interval_minutes, 60);
    }

    #[test]
    fn data_saved_before_new_fields_still_loads() {
        let json = r#"{
            "config": { "interval_minutes": 60, "pause_duration_seconds": 45 },
            "dnd": { "uses_today": 1, "last_reset_date": "20723", "active_until": null }
        }"#;

        let data: AppData = serde_json::from_str(json).unwrap();
        assert_eq!(data.config.interval_minutes, 60);
    }

    #[test]
    fn day_key_uses_local_date() {
        // 01:30 UTC on the 29th is still the 28th in UTC-3
        let instant = Utc.with_ymd_and_hms(2026, 9, 29, 1, 30, 0).unwrap();
        let utc_minus_3 = FixedOffset::west_opt(3 * 3600).unwrap();

        assert_eq!(day_key(instant, &utc_minus_3), "2026-09-28");
    }
}
