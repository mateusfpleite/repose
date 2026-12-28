use chrono::{DateTime, Local, TimeZone, Timelike};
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
    pub fn tick(&mut self, now: u64, minute: u32) -> Option<PlanEvent> {
        if self.locked {
            return None;
        }

        let Some(opened_at) = self.opened_at else {
            if (ACTIVE_START..ACTIVE_END).contains(&minute) {
                self.opened_at = Some(now);
                return Some(PlanEvent::Show);
            }
            return None;
        };

        let elapsed = now.saturating_sub(opened_at);
        if elapsed >= AUTO_LOCK_SECS {
            self.windows.clear();
            self.locked = true;
            return Some(PlanEvent::AutoLocked);
        }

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

    /// Unix timestamp when an open plan locks itself
    pub fn locks_at(&self) -> Option<u64> {
        match (self.locked, self.opened_at) {
            (false, Some(opened_at)) => Some(opened_at + AUTO_LOCK_SECS),
            _ => None,
        }
    }

    /// End of the focus window containing `minute`, if any
    pub fn focus_until(&self, minute: u32) -> Option<u32> {
        self.windows.iter().find(|w| w.contains(minute)).map(|w| w.end)
    }

    pub fn view(&self, now: &DateTime<Local>, remembered_personal: Option<Config>) -> DailyPlanView {
        let minute = minute_of_day(now);
        let locks_at = self
            .locks_at()
            .and_then(|at| Local.timestamp_opt(at as i64, 0).single())
            .map(|at| minute_of_day(&at));

        DailyPlanView {
            day: now.date_naive().to_string(),
            windows: self.windows.clone(),
            locked: self.locked,
            personal_locked: self.personal_locked,
            remembered_personal,
            can_plan: !self.locked && minute < ACTIVE_END,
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

    const T0: u64 = 1_000_000;
    const MIN: u64 = 60;

    fn window(start: u32, end: u32) -> FocusWindow {
        FocusWindow { start, end }
    }

    fn opened_plan() -> DailyPlan {
        let mut plan = DailyPlan::default();
        assert_eq!(plan.tick(T0, ACTIVE_START), Some(PlanEvent::Show));
        plan
    }

    #[test]
    fn planning_opens_only_during_active_period() {
        let mut plan = DailyPlan::default();

        assert_eq!(plan.tick(T0, ACTIVE_START - 1), None);
        assert_eq!(plan.tick(T0, ACTIVE_END), None);
        assert_eq!(plan.tick(T0, ACTIVE_START), Some(PlanEvent::Show));
        assert_eq!(plan.tick(T0 + 1, ACTIVE_START), None);
    }

    #[test]
    fn planning_reminds_at_15_and_30_minutes() {
        let mut plan = opened_plan();

        assert_eq!(plan.tick(T0 + 15 * MIN - 1, ACTIVE_START), None);
        assert_eq!(plan.tick(T0 + 15 * MIN, ACTIVE_START), Some(PlanEvent::Show));
        assert_eq!(plan.tick(T0 + 30 * MIN, ACTIVE_START), Some(PlanEvent::Show));
        assert_eq!(plan.tick(T0 + 40 * MIN, ACTIVE_START), None);
    }

    #[test]
    fn unconfirmed_plan_locks_empty_after_45_minutes() {
        let mut plan = opened_plan();

        assert_eq!(plan.tick(T0 + 45 * MIN, ACTIVE_START), Some(PlanEvent::AutoLocked));
        assert!(plan.locked);
        assert!(plan.windows.is_empty());
        assert!(plan.lock(vec![window(600, 660)]).is_err());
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
