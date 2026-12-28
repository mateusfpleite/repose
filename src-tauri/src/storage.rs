use chrono::{DateTime, Local, TimeZone, Utc};
use serde::{Deserialize, Serialize};
use std::fs;
use std::io::Write;
use std::path::{Path, PathBuf};
use tauri::{AppHandle, Manager};

use crate::daily_plan::{minute_of_day, DailyPlan, DailyPlanView, FocusWindow};

pub const MAX_DND_USES_PER_DAY: u32 = 2;
pub const MAX_SETTINGS_CHANGES_PER_DAY: u32 = 2;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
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
    #[serde(default)]
    pub remembered_personal: Option<Config>,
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

    pub fn plan_view(&self, now: &DateTime<Local>) -> DailyPlanView {
        self.daily_plan.view(now, self.remembered_personal)
    }

    pub fn confirm_plan(
        &mut self,
        now: &DateTime<Local>,
        expected_day: &str,
        windows: Vec<FocusWindow>,
        personal: Option<Config>,
    ) -> Result<(), String> {
        if expected_day != now.date_naive().to_string() {
            return Err("A new day has started. Review today’s plan before confirming".into());
        }
        self.daily_plan.tick(now.timestamp() as u64, minute_of_day(now));
        if !self.plan_view(now).can_plan {
            return Err("Planning has closed for today".into());
        }
        if let Some(config) = personal {
            if !(1..=90).contains(&config.interval_minutes)
                || !(1..=300).contains(&config.pause_duration_seconds)
            {
                return Err("Choose an interval of 1–90 minutes and a break of 1–300 seconds".into());
            }
        }
        self.daily_plan.lock(windows)?;
        if let Some(config) = personal {
            self.config = config;
            self.remembered_personal = Some(config);
            self.daily_plan.personal_locked = true;
        }
        Ok(())
    }

    /// Called under the profile mutex. Publish the new day and the user's
    /// choices together only after the complete file has been replaced.
    pub fn save_changes(
        &mut self,
        now: &DateTime<Local>,
        change: impl FnOnce(&mut Self) -> Result<(), String>,
        persist: impl FnOnce(&Self) -> Result<(), String>,
    ) -> Result<bool, String> {
        let mut updated = self.clone();
        let refreshed = updated.refresh(now.timestamp() as u64, &now.date_naive().to_string());
        change(&mut updated)?;
        persist(&updated)?;
        *self = updated;
        Ok(refreshed)
    }

    pub fn apply_config(&mut self, interval_minutes: u64, pause_duration_seconds: u64) -> Result<(), String> {
        if interval_minutes == 0 || pause_duration_seconds == 0 {
            return Err("Choose a positive interval and break duration".into());
        }
        if self.daily_plan.personal_locked {
            if self.config.interval_minutes == interval_minutes
                && self.config.pause_duration_seconds == pause_duration_seconds
            {
                return Ok(());
            }
            return Err("Your personal rhythm is locked until tomorrow".into());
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
            interval_minutes: 45,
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
    write_profile(&get_data_path(app), data)
}

fn write_profile(path: &Path, data: &AppData) -> Result<(), String> {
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

    fn rhythm(minutes: u64, seconds: u64) -> Config {
        Config { interval_minutes: minutes, pause_duration_seconds: seconds }
    }

    fn morning() -> DateTime<Local> {
        Local.with_ymd_and_hms(2026, 12, 28, 9, 10, 0).single().unwrap()
    }

    #[test]
    fn new_and_legacy_profiles_keep_their_rhythm_when_only_windows_are_confirmed() {
        let legacy = r#"{
            "config": {"interval_minutes":90,"pause_duration_seconds":60},
            "dnd": {"uses_today":0,"active_until":null},
            "daily_plan":{"windows":[],"locked":false,"opened_at":null,"reminders_shown":0}
        }"#;
        for (mut data, expected) in [
            (AppData::default(), rhythm(45, 30)),
            (serde_json::from_str(legacy).unwrap(), rhythm(90, 60)),
        ] {
            data.confirm_plan(&morning(), "2026-12-28", vec![], None).unwrap();
            assert_eq!(data.config, expected);
            assert_eq!(data.remembered_personal, None);
            data.apply_config(30, 120).unwrap();
            assert_eq!(data.config, rhythm(30, 120));
            assert_eq!(data.settings_lock.changes_today, 1);
        }
    }

    #[test]
    fn personal_lock_survives_restart_and_midnight_releases_only_the_commitment() {
        let now = morning();
        let mut data = data_on("2026-12-28");
        let personal = rhythm(90, 300);
        data.apply_config(60, 45).unwrap();
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("data.json");
        data.save_changes(
            &now,
            |updated| updated.confirm_plan(&now, "2026-12-28", vec![], Some(personal)),
            |updated| write_profile(&path, updated),
        ).unwrap();

        let mut reopened: AppData = serde_json::from_slice(&fs::read(&path).unwrap()).unwrap();
        assert!(reopened.plan_view(&now).personal_locked);
        assert_eq!(reopened.config, personal);
        assert_eq!(reopened.plan_view(&now).remembered_personal, Some(personal));
        assert!(reopened.apply_config(45, 30).is_err());
        assert!(reopened.confirm_plan(&now, "2026-12-28", vec![], Some(rhythm(1, 1))).is_err());
        assert_eq!(reopened.settings_lock.changes_today, 1);

        let midnight = Local.with_ymd_and_hms(2026, 12, 29, 0, 0, 0).single().unwrap();
        assert!(reopened.save_changes(
            &midnight,
            |updated| updated.apply_config(30, 120),
            |updated| write_profile(&path, updated),
        ).unwrap());
        assert_eq!(reopened.settings_lock.changes_today, 1);
        assert!(!reopened.daily_plan.personal_locked);
        assert_eq!(reopened.remembered_personal, Some(personal));
        assert!(reopened.confirm_plan(&midnight, "2026-12-28", vec![], Some(rhythm(1, 1))).is_err());
        assert!(!reopened.daily_plan.locked);
        reopened.confirm_plan(&midnight, "2026-12-29", vec![], Some(rhythm(1, 1))).unwrap();
        assert_eq!(reopened.config, rhythm(1, 1));
    }

    #[test]
    fn invalid_personal_values_and_failed_writes_leave_the_plan_editable() {
        let now = morning();
        let mut data = data_on("2026-12-28");
        for invalid in [rhythm(0, 1), rhythm(91, 1), rhythm(1, 0), rhythm(1, 301)] {
            assert!(data.save_changes(
                &now,
                |updated| updated.confirm_plan(&now, "2026-12-28", vec![], Some(invalid)),
                |_| panic!("invalid plan reached storage"),
            ).is_err());
        }
        let directory = tempfile::tempdir().unwrap();
        assert!(data.save_changes(
            &now,
            |updated| updated.confirm_plan(&now, "2026-12-28", vec![], Some(rhythm(1, 1))),
            |updated| write_profile(directory.path(), updated),
        ).is_err());
        assert!(!data.daily_plan.locked);
        assert_eq!(data.daily_plan.opened_at, None);
        assert_eq!(data.remembered_personal, None);
        assert_eq!(data.config, rhythm(45, 30));
    }

    #[test]
    fn competing_plan_and_settings_saves_persist_the_confirmed_personal_rhythm() {
        let data = tokio::sync::Mutex::new(data_on("2026-12-28"));
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("data.json");
        let start = std::sync::Barrier::new(2);
        let personal = rhythm(15, 150);
        let settings_succeeded = std::thread::scope(|threads| {
            let settings = threads.spawn(|| {
                start.wait();
                data.blocking_lock().save_changes(
                    &morning(),
                    |updated| updated.apply_config(60, 45),
                    |updated| write_profile(&path, updated),
                ).is_ok()
            });
            start.wait();
            let now = morning();
            data.blocking_lock().save_changes(
                &now,
                |updated| updated.confirm_plan(&now, "2026-12-28", vec![], Some(personal)),
                |updated| write_profile(&path, updated),
            ).unwrap();
            settings.join().unwrap()
        });
        let stored: AppData = serde_json::from_slice(&fs::read(&path).unwrap()).unwrap();
        assert_eq!(stored.config, personal);
        assert_eq!(stored.remembered_personal, Some(personal));
        assert!(stored.daily_plan.personal_locked);
        assert_eq!(stored.settings_lock.changes_today, u32::from(settings_succeeded));
    }

    #[test]
    fn personal_confirmation_locks_even_when_it_matches_the_active_preset() {
        let mut data = AppData::default();
        data.confirm_plan(&morning(), "2026-12-28", vec![], Some(data.config)).unwrap();
        assert!(data.apply_config(30, 120).is_err());
        assert!(data.apply_config(45, 30).is_ok());
        assert_eq!(data.settings_lock.changes_today, 0);
    }

    #[test]
    fn deadline_does_not_adopt_a_remembered_personal_rhythm() {
        let now = morning();
        let mut data = data_on("2026-12-28");
        data.remembered_personal = Some(rhythm(1, 1));
        data.daily_plan.opened_at = Some(now.timestamp() as u64 - 45 * 60);
        assert!(data.save_changes(
            &now,
            |updated| updated.confirm_plan(&now, "2026-12-28", vec![], Some(rhythm(1, 1))),
            |_| panic!("expired plan reached storage"),
        ).is_err());
        data.daily_plan.tick(now.timestamp() as u64, minute_of_day(&now));
        assert!(data.daily_plan.locked);
        assert!(!data.daily_plan.personal_locked);
        data.apply_config(30, 120).unwrap();
        assert_eq!(data.remembered_personal, Some(rhythm(1, 1)));
    }

    #[test]
    fn day_key_uses_local_date() {
        // 01:30 UTC on the 29th is still the 28th in UTC-3
        let instant = Utc.with_ymd_and_hms(2026, 9, 29, 1, 30, 0).unwrap();
        let utc_minus_3 = FixedOffset::west_opt(3 * 3600).unwrap();

        assert_eq!(day_key(instant, &utc_minus_3), "2026-09-28");
    }
}
