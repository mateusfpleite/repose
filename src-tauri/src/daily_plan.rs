use chrono::{DateTime, Local, Timelike};
use serde::{Deserialize, Serialize};

use crate::storage::Config;

// Active period, in minutes since local midnight. Fixed until active hours become a setting.
pub const ACTIVE_START: u32 = 9 * 60;
pub const ACTIVE_END: u32 = 18 * 60;
pub const MAX_WINDOWS: usize = 3;

// Planning is re-shown twice, 15 minutes apart, then locks with no windows
const REMINDER_SECS: u64 = 15 * 60;
const MAX_REMINDERS: u32 = 2;
const AUTO_LOCK_SECS: u64 = 45 * 60;

#[derive(Debug, Clone, Copy, PartialEq, Serialize, Deserialize)]
pub struct FocusWindow {
    pub start: u32, // minutes since local midnight
    pub end: u32,
}

impl FocusWindow {
    fn contains(&self, minute: u32) -> bool {
        self.start <= minute && minute < self.end
    }

    fn overlaps(&self, other: &FocusWindow) -> bool {
        self.start < other.end && other.start < self.end
    }
}

#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct DailyPlan {
    pub windows: Vec<FocusWindow>,
    pub locked: bool,
    #[serde(default)]
    pub personal_locked: bool,
    pub opened_at: Option<u64>, // Unix timestamp when planning opened today
    pub reminders_shown: u32,
}

/// What the frontend needs to render today's plan
#[derive(Debug, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct DailyPlanView {
    pub day: String,
    pub windows: Vec<FocusWindow>,
    pub locked: bool,
    pub can_plan: bool,
    pub personal_locked: bool,
    pub remembered_personal: Option<Config>,
    pub locks_at: Option<u32>,    // minute of day
    pub focus_until: Option<u32>, // minute of day
    pub active_start: u32,
    pub active_end: u32,
}

#[derive(Debug, PartialEq)]
pub enum PlanEvent {
    Show,
    AutoLocked,
}

impl DailyPlan {
    /// Advances planning: opens it once the active period starts, re-shows it
    /// as a reminder, and locks it with no windows when the deadline passes.
    pub fn tick(&mut self, now: &DateTime<Local>) -> Option<PlanEvent> {
        if self.locked {
            return None;
        }

        if self.planning_seconds_left(now) == 0 {
            self.windows.clear();
            self.locked = true;
            return Some(PlanEvent::AutoLocked);
        }

        let seconds = now.timestamp() as u64;
        let Some(opened_at) = self.opened_at else {
            if minute_of_day(now) >= ACTIVE_START {
                self.opened_at = Some(seconds);
                return Some(PlanEvent::Show);
            }
            return None;
        };

        let elapsed = seconds.saturating_sub(opened_at);
        let next_reminder = REMINDER_SECS * (self.reminders_shown as u64 + 1);
        if self.reminders_shown < MAX_REMINDERS && elapsed >= next_reminder {
            self.reminders_shown += 1;
            return Some(PlanEvent::Show);
        }

        None
    }

    pub fn lock(&mut self, windows: Vec<FocusWindow>) -> Result<(), String> {
        if self.locked {
            return Err("Today's plan is already locked".to_string());
        }
        validate(&windows)?;

        self.windows = windows;
        self.locked = true;
        Ok(())
    }

    fn planning_seconds_left(&self, now: &DateTime<Local>) -> u64 {
        let until_close = u64::from((ACTIVE_END * 60).saturating_sub(now.num_seconds_from_midnight()));
        match self.opened_at {
            Some(opened) => {
                let after_open = opened.saturating_add(AUTO_LOCK_SECS);
                until_close.min(after_open.saturating_sub(now.timestamp() as u64))
            }
            None => until_close,
        }
    }

    /// End of the focus window containing `minute`, if any
    pub fn focus_until(&self, minute: u32) -> Option<u32> {
        self.windows.iter().find(|w| w.contains(minute)).map(|w| w.end)
    }

    pub fn view(&self, now: &DateTime<Local>, remembered_personal: Option<Config>) -> DailyPlanView {
        let minute = minute_of_day(now);
        let seconds_left = self.planning_seconds_left(now);
        let can_plan = !self.locked && seconds_left > 0;
        let locks_at = (can_plan && self.opened_at.is_some())
            .then(|| (now.num_seconds_from_midnight() + seconds_left as u32) / 60);

        DailyPlanView {
            day: now.date_naive().to_string(),
            windows: self.windows.clone(),
            locked: self.locked,
            personal_locked: self.personal_locked,
            remembered_personal,
            can_plan,
            locks_at,
            focus_until: self.focus_until(minute),
            active_start: ACTIVE_START,
            active_end: ACTIVE_END,
        }
    }
}

pub fn minute_of_day(at: &DateTime<Local>) -> u32 {
    at.hour() * 60 + at.minute()
}

fn validate(windows: &[FocusWindow]) -> Result<(), String> {
    if windows.len() > MAX_WINDOWS {
        return Err(format!("At most {} focus windows", MAX_WINDOWS));
    }

    for (i, w) in windows.iter().enumerate() {
        if w.start >= w.end {
            return Err("A focus window must end after it starts".to_string());
        }
        if w.start < ACTIVE_START || w.end > ACTIVE_END {
            return Err("Focus windows must fit between 09:00 and 18:00".to_string());
        }
        if windows[i + 1..].iter().any(|other| w.overlaps(other)) {
            return Err("Focus windows can't overlap".to_string());
        }
    }

    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    use chrono::{Duration, TimeZone};

    fn at(hour: u32, minute: u32) -> DateTime<Local> {
        Local.with_ymd_and_hms(2026, 12, 28, hour, minute, 0).single().unwrap()
    }

    fn window(start: u32, end: u32) -> FocusWindow {
        FocusWindow { start, end }
    }

    fn opened_plan() -> DailyPlan {
        let mut plan = DailyPlan::default();
        assert_eq!(plan.tick(&at(9, 0)), Some(PlanEvent::Show));
        plan
    }

    #[test]
    fn planning_opens_only_during_active_period() {
        let mut plan = DailyPlan::default();

        assert_eq!(plan.tick(&at(8, 59)), None);
        assert_eq!(plan.tick(&at(9, 0)), Some(PlanEvent::Show));
        assert_eq!(plan.tick(&at(9, 1)), None);
    }

    #[test]
    fn planning_reminds_at_15_and_30_minutes() {
        let mut plan = opened_plan();

        assert_eq!(plan.tick(&(at(9, 15) - Duration::seconds(1))), None);
        assert_eq!(plan.tick(&at(9, 15)), Some(PlanEvent::Show));
        assert_eq!(plan.tick(&at(9, 30)), Some(PlanEvent::Show));
        assert_eq!(plan.tick(&at(9, 40)), None);
    }

    #[test]
    fn unconfirmed_plan_locks_empty_after_45_minutes() {
        let mut plan = opened_plan();

        assert_eq!(plan.view(&at(9, 0), None).locks_at, Some(9 * 60 + 45));
        assert_eq!(plan.tick(&at(9, 45)), Some(PlanEvent::AutoLocked));
        assert!(plan.locked);
        assert!(plan.windows.is_empty());
        assert!(plan.lock(vec![window(600, 660)]).is_err());
    }

    #[test]
    fn late_planning_closes_at_the_displayed_end_of_the_active_period() {
        let mut plan = DailyPlan::default();
        assert_eq!(plan.tick(&at(17, 50)), Some(PlanEvent::Show));
        let last_second = at(18, 0) - Duration::seconds(1);
        assert!(plan.view(&last_second, None).can_plan);
        assert_eq!(plan.view(&last_second, None).locks_at, Some(ACTIVE_END));
        assert_eq!(plan.tick(&last_second), None);
        assert!(!plan.view(&at(18, 0), None).can_plan);
        assert_eq!(plan.tick(&at(18, 0)), Some(PlanEvent::AutoLocked));
        assert!(plan.locked);
        assert_eq!(plan.tick(&at(18, 1)), None);
    }

    #[test]
    fn invalid_windows_are_rejected() {
        let cases = [
            vec![window(660, 600)],                   // ends before it starts
            vec![window(ACTIVE_START - 30, 600)],     // starts before the active period
            vec![window(1020, ACTIVE_END + 30)],      // ends after the active period
            vec![window(600, 720), window(690, 750)], // overlapping
            vec![window(540, 570), window(600, 630), window(660, 690), window(720, 750)],
        ];

        for windows in cases {
            let mut plan = DailyPlan::default();
            assert!(plan.lock(windows.clone()).is_err(), "accepted {:?}", windows);
            assert!(!plan.locked);
        }
    }

    #[test]
    fn locked_plan_cannot_change() {
        let mut plan = DailyPlan::default();
        plan.lock(vec![window(600, 660)]).unwrap();

        assert!(plan.lock(vec![window(720, 780)]).is_err());
        assert_eq!(plan.windows, vec![window(600, 660)]);
    }

    #[test]
    fn focus_lasts_until_window_end() {
        let mut plan = DailyPlan::default();
        plan.lock(vec![window(600, 660)]).unwrap();

        assert_eq!(plan.focus_until(599), None);
        assert_eq!(plan.focus_until(600), Some(660));
        assert_eq!(plan.focus_until(660), None);
    }
}
