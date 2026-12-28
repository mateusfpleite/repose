// Day Plan - Quint Specification
// Specifies the "Plan your day" feature for Repose
//
// Summary:
// - At the start of the active period, the planning screen opens
// - User defines 0-3 non-interruption windows (free time picker)
// - 45 minutes to confirm, with warnings at 15min and 30min
// - If not confirmed, locks with 0 windows (default)
// - After locked, read-only until next active period
// - Pauses scheduled during a window are delayed to the end of the window
// - DND system is separate (doesn't interact with windows)

module day_plan {

  // ==========================================================================
  // TYPES
  // ==========================================================================

  // Time represented as minutes since midnight (0-1439)
  // e.g., 540 = 9:00, 1080 = 18:00
  type Time = int

  // A non-interruption window with start and end times
  // Using -1 for start to indicate "empty slot"
  type Window = { start: Time, end: Time }

  // Planning states
  type PlanPhase =
    | Dormant        // Outside active period (night, weekend)
    | PlanningOpen   // Planning screen open, waiting for user
    | Warning1       // First warning shown (15min elapsed)
    | Warning2       // Second warning shown (30min elapsed)
    | Locked         // Plan locked for the rest of the day

  // Windows as fixed slots (0-3 windows)
  // Using start == -1 to indicate empty slot
  type WindowSlots = {
    w0: Window,
    w1: Window,
    w2: Window,
    count: int  // 0-3, how many are actually used
  }

  // Complete day plan state
  type DayPlanState = {
    phase: PlanPhase,
    windows: WindowSlots,            // Confirmed windows
    pendingWindows: WindowSlots,     // Windows being edited (before confirm)
    planningStartedAt: Time,         // When planning screen opened
    currentTime: Time,               // Current time (minutes since midnight)
    dayNumber: int,                  // Day counter (to detect day change)
    activeStart: Time,               // Start of active period (e.g., 540 = 9:00)
    activeEnd: Time                  // End of active period (e.g., 1080 = 18:00)
  }

  // ==========================================================================
  // CONSTANTS
  // ==========================================================================

  pure val MAX_WINDOWS: int = 3
  pure val WARNING1_DELAY: int = 15   // First warning after 15 minutes
  pure val WARNING2_DELAY: int = 30   // Second warning after 30 minutes
  pure val LOCK_DELAY: int = 45       // Auto-lock after 45 minutes
  pure val MINUTES_PER_DAY: int = 1440

  // Empty window marker
  pure val EMPTY_WINDOW: Window = { start: -1, end: -1 }
  pure val EMPTY_SLOTS: WindowSlots = { w0: EMPTY_WINDOW, w1: EMPTY_WINDOW, w2: EMPTY_WINDOW, count: 0 }

  // ==========================================================================
  // INITIAL STATE
  // ==========================================================================

  pure val initialState: DayPlanState = {
    phase: Dormant,
    windows: EMPTY_SLOTS,
    pendingWindows: EMPTY_SLOTS,
    planningStartedAt: 0,
    currentTime: 0,
    dayNumber: 0,
    activeStart: 540,     // Default: 9:00
    activeEnd: 1080       // Default: 18:00
  }

  // ==========================================================================
  // HELPER FUNCTIONS
  // ==========================================================================

  // Check if a window slot is empty
  pure def isEmptyWindow(w: Window): bool = {
    w.start == -1
  }

  // Check if a time is within the active period
  pure def isInActivePeriod(t: Time, start: Time, end: Time): bool = {
    t >= start and t < end
  }

  // Check if a time is within a specific window
  pure def isInWindow(t: Time, w: Window): bool = {
    not(isEmptyWindow(w)) and t >= w.start and t < w.end
  }

  // Check if a time is within any of the windows
  pure def isInAnyWindow(t: Time, slots: WindowSlots): bool = {
    isInWindow(t, slots.w0) or isInWindow(t, slots.w1) or isInWindow(t, slots.w2)
  }

  // Find the end time of the window containing a given time (if any)
  pure def windowEndAt(t: Time, slots: WindowSlots): Time = {
    if (isInWindow(t, slots.w0)) slots.w0.end
    else if (isInWindow(t, slots.w1)) slots.w1.end
    else if (isInWindow(t, slots.w2)) slots.w2.end
    else t  // Not in any window, return same time
  }

  // Validate a single window (non-empty)
  pure def isValidWindow(w: Window, activeStart: Time, activeEnd: Time): bool = {
    and {
      not(isEmptyWindow(w)),
      w.start < w.end,                    // End must be after start
      w.start >= activeStart,             // Window must start within active period
      w.end <= activeEnd                  // Window must end within active period
    }
  }

  // Check if two windows overlap (both non-empty)
  pure def windowsOverlap(w1: Window, w2: Window): bool = {
    and {
      not(isEmptyWindow(w1)),
      not(isEmptyWindow(w2)),
      w1.start < w2.end,
      w2.start < w1.end
    }
  }

  // Validate all windows in slots
  pure def areSlotsValid(slots: WindowSlots, activeStart: Time, activeEnd: Time): bool = {
    val v0 = isEmptyWindow(slots.w0) or isValidWindow(slots.w0, activeStart, activeEnd)
    val v1 = isEmptyWindow(slots.w1) or isValidWindow(slots.w1, activeStart, activeEnd)
    val v2 = isEmptyWindow(slots.w2) or isValidWindow(slots.w2, activeStart, activeEnd)
    val noOverlap01 = not(windowsOverlap(slots.w0, slots.w1))
    val noOverlap02 = not(windowsOverlap(slots.w0, slots.w2))
    val noOverlap12 = not(windowsOverlap(slots.w1, slots.w2))
    v0 and v1 and v2 and noOverlap01 and noOverlap02 and noOverlap12
  }

  // Minutes elapsed since planning started
  pure def minutesSincePlanningStart(s: DayPlanState): int = {
    if (s.currentTime >= s.planningStartedAt) {
      s.currentTime - s.planningStartedAt
    } else {
      // Wrapped past midnight (edge case)
      MINUTES_PER_DAY - s.planningStartedAt + s.currentTime
    }
  }

  // Check if currently in planning phase (any of the planning states)
  pure def isInPlanningPhase(s: DayPlanState): bool = {
    s.phase == PlanningOpen or s.phase == Warning1 or s.phase == Warning2
  }

  // ==========================================================================
  // SLOT OPERATIONS
  // ==========================================================================

  // Add a window to the first empty slot
  pure def addWindowToSlots(slots: WindowSlots, w: Window): WindowSlots = {
    if (slots.count >= MAX_WINDOWS) slots
    else if (isEmptyWindow(slots.w0)) { w0: w, w1: slots.w1, w2: slots.w2, count: slots.count + 1 }
    else if (isEmptyWindow(slots.w1)) { w0: slots.w0, w1: w, w2: slots.w2, count: slots.count + 1 }
    else if (isEmptyWindow(slots.w2)) { w0: slots.w0, w1: slots.w1, w2: w, count: slots.count + 1 }
    else slots
  }

  // Remove a window from a specific slot (0, 1, or 2)
  pure def removeWindowFromSlot(slots: WindowSlots, slotIndex: int): WindowSlots = {
    if (slotIndex == 0 and not(isEmptyWindow(slots.w0))) {
      { w0: EMPTY_WINDOW, w1: slots.w1, w2: slots.w2, count: slots.count - 1 }
    } else if (slotIndex == 1 and not(isEmptyWindow(slots.w1))) {
      { w0: slots.w0, w1: EMPTY_WINDOW, w2: slots.w2, count: slots.count - 1 }
    } else if (slotIndex == 2 and not(isEmptyWindow(slots.w2))) {
      { w0: slots.w0, w1: slots.w1, w2: EMPTY_WINDOW, count: slots.count - 1 }
    } else {
      slots
    }
  }

  // Check if a window overlaps with any existing window in slots
  pure def overlapsAnyInSlots(w: Window, slots: WindowSlots): bool = {
    windowsOverlap(w, slots.w0) or windowsOverlap(w, slots.w1) or windowsOverlap(w, slots.w2)
  }

  // ==========================================================================
  // STATE TRANSITIONS (pure functions)
  // ==========================================================================

  // --- Time advancement ---

  pure def advanceTime(s: DayPlanState, newTime: Time): DayPlanState = {
    val newDay = if (newTime < s.currentTime) s.dayNumber + 1 else s.dayNumber
    { ...s, currentTime: newTime, dayNumber: newDay }
  }

  // --- Dormant → PlanningOpen ---

  pure def canStartActivePeriod(s: DayPlanState): bool = {
    s.phase == Dormant and isInActivePeriod(s.currentTime, s.activeStart, s.activeEnd)
  }

  pure def startActivePeriod(s: DayPlanState): DayPlanState = {
    { ...s, phase: PlanningOpen, planningStartedAt: s.currentTime, pendingWindows: EMPTY_SLOTS, windows: EMPTY_SLOTS }
  }

  // --- Warning transitions ---

  pure def shouldShowWarning1(s: DayPlanState): bool = {
    s.phase == PlanningOpen and minutesSincePlanningStart(s) >= WARNING1_DELAY
  }

  pure def showWarning1(s: DayPlanState): DayPlanState = {
    { ...s, phase: Warning1 }
  }

  pure def shouldShowWarning2(s: DayPlanState): bool = {
    s.phase == Warning1 and minutesSincePlanningStart(s) >= WARNING2_DELAY
  }

  pure def showWarning2(s: DayPlanState): DayPlanState = {
    { ...s, phase: Warning2 }
  }

  // --- Auto-lock ---

  pure def shouldAutoLock(s: DayPlanState): bool = {
    s.phase == Warning2 and minutesSincePlanningStart(s) >= LOCK_DELAY
  }

  pure def autoLockWithDefault(s: DayPlanState): DayPlanState = {
    { ...s, phase: Locked, windows: EMPTY_SLOTS, pendingWindows: EMPTY_SLOTS }
  }

  // --- User actions during planning ---

  pure def canAddWindow(s: DayPlanState, w: Window): bool = {
    and {
      isInPlanningPhase(s),
      s.pendingWindows.count < MAX_WINDOWS,
      isValidWindow(w, s.activeStart, s.activeEnd),
      not(overlapsAnyInSlots(w, s.pendingWindows))
    }
  }

  pure def addWindow(s: DayPlanState, w: Window): DayPlanState = {
    { ...s, pendingWindows: addWindowToSlots(s.pendingWindows, w) }
  }

  pure def canRemoveWindow(s: DayPlanState, slotIndex: int): bool = {
    and {
      isInPlanningPhase(s),
      slotIndex >= 0,
      slotIndex < MAX_WINDOWS,
      if (slotIndex == 0) not(isEmptyWindow(s.pendingWindows.w0))
      else if (slotIndex == 1) not(isEmptyWindow(s.pendingWindows.w1))
      else not(isEmptyWindow(s.pendingWindows.w2))
    }
  }

  pure def removeWindow(s: DayPlanState, slotIndex: int): DayPlanState = {
    { ...s, pendingWindows: removeWindowFromSlot(s.pendingWindows, slotIndex) }
  }

  pure def canConfirmPlan(s: DayPlanState): bool = {
    isInPlanningPhase(s) and areSlotsValid(s.pendingWindows, s.activeStart, s.activeEnd)
  }

  pure def confirmPlan(s: DayPlanState): DayPlanState = {
    { ...s, phase: Locked, windows: s.pendingWindows, pendingWindows: EMPTY_SLOTS }
  }

  // --- Day ends ---

  pure def hasActivePeriodEnded(s: DayPlanState): bool = {
    s.phase == Locked and not(isInActivePeriod(s.currentTime, s.activeStart, s.activeEnd))
  }

  pure def endActivePeriod(s: DayPlanState): DayPlanState = {
    { ...s, phase: Dormant, windows: EMPTY_SLOTS, pendingWindows: EMPTY_SLOTS, planningStartedAt: 0 }
  }

  // ==========================================================================
  // PAUSE INTERACTION
  // ==========================================================================

  pure def effectivePauseTime(scheduledTime: Time, slots: WindowSlots): Time = {
    if (isInAnyWindow(scheduledTime, slots)) {
      windowEndAt(scheduledTime, slots)
    } else {
      scheduledTime
    }
  }

  pure def shouldPauseFire(s: DayPlanState, scheduledTime: Time): bool = {
    and {
      s.phase == Locked,
      s.currentTime >= effectivePauseTime(scheduledTime, s.windows),
      not(isInAnyWindow(s.currentTime, s.windows))
    }
  }

  // ==========================================================================
  // INVARIANTS
  // ==========================================================================

  pure def inv_windowsValidWhenLocked(s: DayPlanState): bool = {
    s.phase == Locked implies areSlotsValid(s.windows, s.activeStart, s.activeEnd)
  }

  pure def inv_maxWindowsRespected(s: DayPlanState): bool = {
    s.windows.count <= MAX_WINDOWS and s.pendingWindows.count <= MAX_WINDOWS
  }

  pure def inv_planningOnlyDuringActive(s: DayPlanState): bool = {
    isInPlanningPhase(s) implies isInActivePeriod(s.currentTime, s.activeStart, s.activeEnd)
  }

  pure def inv_countConsistent(slots: WindowSlots): bool = {
    val actualCount = (if (isEmptyWindow(slots.w0)) 0 else 1) +
                      (if (isEmptyWindow(slots.w1)) 0 else 1) +
                      (if (isEmptyWindow(slots.w2)) 0 else 1)
    slots.count == actualCount
  }

  // ==========================================================================
  // TESTS
  // ==========================================================================

  // Test: Window validation - valid window
  val test_validWindow: bool = {
    isValidWindow({ start: 600, end: 720 }, 540, 1080)  // 10:00-12:00 in 9:00-18:00
  }

  // Test: Window validation - invalid (end before start)
  val test_invalidWindowEndBeforeStart: bool = {
    not(isValidWindow({ start: 720, end: 600 }, 540, 1080))
  }

  // Test: Window validation - invalid (outside active period)
  val test_invalidWindowOutsideActive: bool = {
    not(isValidWindow({ start: 400, end: 500 }, 540, 1080))  // Before 9:00
  }

  // Test: Windows overlap detection
  val test_windowsOverlap: bool = {
    windowsOverlap({ start: 600, end: 720 }, { start: 660, end: 780 })  // 10:00-12:00 and 11:00-13:00
  }

  // Test: Windows don't overlap
  val test_windowsNoOverlap: bool = {
    not(windowsOverlap({ start: 600, end: 660 }, { start: 720, end: 780 }))  // 10:00-11:00 and 12:00-13:00
  }

  // Test: Normal flow - user confirms before any warning
  val test_normalConfirmation: bool = {
    val s0 = { ...initialState, currentTime: 540 }  // 9:00
    val s1 = startActivePeriod(s0)
    val s2 = addWindow(s1, { start: 600, end: 690 })  // 10:00-11:30
    val s3 = confirmPlan(s2)
    and {
      s3.phase == Locked,
      s3.windows.count == 1,
      s3.windows.w0.start == 600,
      s3.windows.w0.end == 690
    }
  }

  // Test: Multiple windows
  val test_multipleWindows: bool = {
    val s0 = { ...initialState, currentTime: 540 }
    val s1 = startActivePeriod(s0)
    val s2 = addWindow(s1, { start: 600, end: 660 })   // 10:00-11:00
    val s3 = addWindow(s2, { start: 720, end: 780 })   // 12:00-13:00
    val s4 = addWindow(s3, { start: 840, end: 900 })   // 14:00-15:00
    val s5 = confirmPlan(s4)
    s5.phase == Locked and s5.windows.count == 3
  }

  // Test: Cannot add more than MAX_WINDOWS
  val test_cannotExceedMaxWindows: bool = {
    val s0 = { ...initialState, currentTime: 540 }
    val s1 = startActivePeriod(s0)
    val s2 = addWindow(s1, { start: 600, end: 630 })
    val s3 = addWindow(s2, { start: 660, end: 690 })
    val s4 = addWindow(s3, { start: 720, end: 750 })
    not(canAddWindow(s4, { start: 780, end: 810 }))
  }

  // Test: Auto-lock timing
  val test_autoLockTiming: bool = {
    val s0 = { ...initialState, currentTime: 540, planningStartedAt: 540 }
    val s1 = { ...s0, phase: PlanningOpen }
    val s2 = advanceTime(s1, 555)
    val w1 = shouldShowWarning1(s2)
    val s3 = { ...showWarning1(s2), currentTime: 570 }
    val w2 = shouldShowWarning2(s3)
    val s4 = { ...showWarning2(s3), currentTime: 585 }
    val lock = shouldAutoLock(s4)
    w1 and w2 and lock
  }

  // Test: Auto-lock results in empty windows
  val test_autoLockEmptyWindows: bool = {
    val s0 = { ...initialState, currentTime: 540, planningStartedAt: 540, phase: Warning2 }
    val s1 = advanceTime(s0, 585)
    val s2 = autoLockWithDefault(s1)
    s2.phase == Locked and s2.windows.count == 0
  }

  // Test: Pause delayed when inside window
  val test_pauseDelayedInWindow: bool = {
    val s0 = { ...initialState, currentTime: 540 }
    val s1 = startActivePeriod(s0)
    val s2 = addWindow(s1, { start: 600, end: 690 })  // 10:00-11:30
    val s3 = confirmPlan(s2)
    // Pause scheduled at 10:30 (inside window) should fire at 11:30
    effectivePauseTime(630, s3.windows) == 690
  }

  // Test: Pause not delayed when outside window
  val test_pauseNotDelayedOutsideWindow: bool = {
    val s0 = { ...initialState, currentTime: 540 }
    val s1 = startActivePeriod(s0)
    val s2 = addWindow(s1, { start: 600, end: 690 })  // 10:00-11:30
    val s3 = confirmPlan(s2)
    effectivePauseTime(570, s3.windows) == 570  // 9:30 stays at 9:30
  }

  // Test: Day reset
  val test_dayReset: bool = {
    val w = { start: 600, end: 690 }
    val slots = { w0: w, w1: EMPTY_WINDOW, w2: EMPTY_WINDOW, count: 1 }
    val s0 = { ...initialState, currentTime: 1080, phase: Locked, windows: slots }
    val s1 = endActivePeriod(s0)
    s1.phase == Dormant and s1.windows.count == 0
  }

  // Test: Cannot add overlapping window
  val test_cannotAddOverlappingWindow: bool = {
    val s0 = { ...initialState, currentTime: 540 }
    val s1 = startActivePeriod(s0)
    val s2 = addWindow(s1, { start: 600, end: 720 })  // 10:00-12:00
    not(canAddWindow(s2, { start: 660, end: 780 }))   // 11:00-13:00 overlaps
  }

  // Test: Invariant holds for locked state
  val test_invariantLockedState: bool = {
    val s0 = { ...initialState, currentTime: 540 }
    val s1 = startActivePeriod(s0)
    val s2 = addWindow(s1, { start: 600, end: 690 })
    val s3 = confirmPlan(s2)
    inv_windowsValidWhenLocked(s3) and inv_maxWindowsRespected(s3)
  }

  // ==========================================================================
  // STATE MACHINE FOR SIMULATION
  // ==========================================================================

  var state: DayPlanState

  action init = {
    state' = initialState
  }

  action step = any {
    // Time advances
    all { state' = advanceTime(state, (state.currentTime + 1) % MINUTES_PER_DAY) },
    // Start active period
    all { canStartActivePeriod(state), state' = startActivePeriod(state) },
    // Warning 1
    all { shouldShowWarning1(state), state' = showWarning1(state) },
    // Warning 2
    all { shouldShowWarning2(state), state' = showWarning2(state) },
    // Auto-lock
    all { shouldAutoLock(state), state' = autoLockWithDefault(state) },
    // User confirms
    all { canConfirmPlan(state), state' = confirmPlan(state) },
    // End active period
    all { hasActivePeriodEnded(state), state' = endActivePeriod(state) }
  }

  val stateInvariant: bool = {
    inv_windowsValidWhenLocked(state) and inv_maxWindowsRespected(state)
  }
}
