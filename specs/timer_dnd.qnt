// Timer + DND (Do Not Disturb) State Machine Specification
// Repose Desktop App
//
// Models the timer that triggers breaks and the DND system that allows
// users to temporarily silence the timer (max 2x/day, 1hr each).
//
// This spec models BOTH the intended behavior AND the actual implementation
// to find drift and potential bugs.

module timer_dnd {

  // ==========================================================================
  // TYPES
  // ==========================================================================

  // Time is modeled as discrete ticks (seconds)
  type Time = int

  // DND state persisted to disk
  type DndData = {
    usesToday: int,          // 0, 1, or 2
    lastResetDate: int,      // Day number (days since epoch)
    activeUntil: int         // Unix timestamp when DND expires, -1 if inactive
  }

  // Timer state (in-memory, Rust side)
  type TimerState = {
    intervalSeconds: int,      // Break interval in seconds
    pauseDurationSeconds: int, // How long break lasts
    isPaused: bool,            // DND mode active
    pauseTriggered: bool,      // Prevents re-emit of timer-complete
    lastReset: Time            // When timer was last reset
  }

  // Complete system state
  type SystemState = {
    timer: TimerState,
    dnd: DndData,
    currentTime: Time,         // Current system time
    currentDay: int,           // Current day number
    overlayVisible: bool       // Is pause overlay showing
  }

  // Events that can occur
  type Event =
    | Tick                     // 1 second passes
    | ActivateDnd              // User clicks "Snooze"
    | DeactivateDnd            // User clicks "End snooze"
    | ClosePause               // User dismisses pause overlay
    | DayChanges               // Midnight - new day begins

  // ==========================================================================
  // CONSTANTS
  // ==========================================================================

  pure val MAX_DND_USES: int = 2
  pure val DND_DURATION_SECONDS: int = 3600  // 1 hour
  pure val DEFAULT_INTERVAL: int = 2700      // 45 minutes in seconds
  pure val DEFAULT_PAUSE_DURATION: int = 30

  // ==========================================================================
  // INITIAL STATE
  // ==========================================================================

  pure val initialState: SystemState = {
    timer: {
      intervalSeconds: DEFAULT_INTERVAL,
      pauseDurationSeconds: DEFAULT_PAUSE_DURATION,
      isPaused: false,
      pauseTriggered: false,
      lastReset: 0
    },
    dnd: {
      usesToday: 0,
      lastResetDate: 0,
      activeUntil: -1
    },
    currentTime: 0,
    currentDay: 0,
    overlayVisible: false
  }

  // ==========================================================================
  // HELPER FUNCTIONS
  // ==========================================================================

  pure def elapsedSeconds(s: SystemState): int = {
    s.currentTime - s.timer.lastReset
  }

  pure def remainingSeconds(s: SystemState): int = {
    val elapsed = elapsedSeconds(s)
    if (elapsed >= s.timer.intervalSeconds) 0
    else s.timer.intervalSeconds - elapsed
  }

  pure def dndUsesRemaining(s: SystemState): int = {
    MAX_DND_USES - s.dnd.usesToday
  }

  pure def isDndExpired(s: SystemState): bool = {
    s.dnd.activeUntil >= 0 and s.currentTime >= s.dnd.activeUntil
  }

  // ==========================================================================
  // TICK - One second passes (AS IMPLEMENTED)
  // ==========================================================================

  // This models what the ACTUAL code does
  pure def tick_asImplemented(s: SystemState): SystemState = {
    val newTime = s.currentTime + 1

    if (s.timer.isPaused) {
      // DND active: reset timer every tick, don't check expiration
      // BUG: Implementation never checks if DND has expired!
      {
        timer: {
          intervalSeconds: s.timer.intervalSeconds,
          pauseDurationSeconds: s.timer.pauseDurationSeconds,
          isPaused: s.timer.isPaused,
          pauseTriggered: false,  // Reset on every tick when paused
          lastReset: newTime      // Keep resetting
        },
        dnd: s.dnd,
        currentTime: newTime,
        currentDay: s.currentDay,
        overlayVisible: s.overlayVisible
      }
    } else {
      // Normal operation
      val remaining = s.timer.intervalSeconds - (newTime - s.timer.lastReset)

      if (remaining <= 0 and not(s.timer.pauseTriggered)) {
        // Time to show overlay (timer complete)
        {
          timer: {
            intervalSeconds: s.timer.intervalSeconds,
            pauseDurationSeconds: s.timer.pauseDurationSeconds,
            isPaused: s.timer.isPaused,
            pauseTriggered: true,  // Prevent re-emit
            lastReset: s.timer.lastReset
          },
          dnd: s.dnd,
          currentTime: newTime,
          currentDay: s.currentDay,
          overlayVisible: true  // Show overlay
        }
      } else {
        // Just advance time
        {
          timer: s.timer,
          dnd: s.dnd,
          currentTime: newTime,
          currentDay: s.currentDay,
          overlayVisible: s.overlayVisible
        }
      }
    }
  }

  // ==========================================================================
  // TICK - One second passes (AS INTENDED)
  // ==========================================================================

  // This models what the code SHOULD do
  pure def tick_intended(s: SystemState): SystemState = {
    val newTime = s.currentTime + 1

    // First, check if DND has expired
    val dndExpired = s.timer.isPaused and s.dnd.activeUntil >= 0 and newTime >= s.dnd.activeUntil

    val newIsPaused = if (dndExpired) false else s.timer.isPaused
    val newActiveUntil = if (dndExpired) -1 else s.dnd.activeUntil

    if (newIsPaused) {
      // DND still active: reset timer
      {
        timer: {
          intervalSeconds: s.timer.intervalSeconds,
          pauseDurationSeconds: s.timer.pauseDurationSeconds,
          isPaused: true,
          pauseTriggered: false,
          lastReset: newTime
        },
        dnd: {
          usesToday: s.dnd.usesToday,
          lastResetDate: s.dnd.lastResetDate,
          activeUntil: newActiveUntil
        },
        currentTime: newTime,
        currentDay: s.currentDay,
        overlayVisible: s.overlayVisible
      }
    } else {
      // DND not active (or just expired)
      val effectiveLastReset = if (dndExpired) newTime else s.timer.lastReset
      val remaining = s.timer.intervalSeconds - (newTime - effectiveLastReset)

      if (remaining <= 0 and not(s.timer.pauseTriggered) and not(dndExpired)) {
        // Timer complete - show overlay
        {
          timer: {
            intervalSeconds: s.timer.intervalSeconds,
            pauseDurationSeconds: s.timer.pauseDurationSeconds,
            isPaused: false,
            pauseTriggered: true,
            lastReset: s.timer.lastReset
          },
          dnd: {
            usesToday: s.dnd.usesToday,
            lastResetDate: s.dnd.lastResetDate,
            activeUntil: newActiveUntil
          },
          currentTime: newTime,
          currentDay: s.currentDay,
          overlayVisible: true
        }
      } else {
        // Normal tick
        {
          timer: {
            intervalSeconds: s.timer.intervalSeconds,
            pauseDurationSeconds: s.timer.pauseDurationSeconds,
            isPaused: false,
            pauseTriggered: if (dndExpired) false else s.timer.pauseTriggered,
            lastReset: effectiveLastReset
          },
          dnd: {
            usesToday: s.dnd.usesToday,
            lastResetDate: s.dnd.lastResetDate,
            activeUntil: newActiveUntil
          },
          currentTime: newTime,
          currentDay: s.currentDay,
          overlayVisible: s.overlayVisible
        }
      }
    }
  }

  // ==========================================================================
  // ACTIVATE DND
  // ==========================================================================

  pure def activateDnd(s: SystemState): SystemState = {
    if (s.dnd.usesToday >= MAX_DND_USES) {
      // No uses remaining
      s
    } else if (s.timer.isPaused) {
      // Already paused - implementation allows this (potential issue?)
      s
    } else {
      {
        timer: {
          intervalSeconds: s.timer.intervalSeconds,
          pauseDurationSeconds: s.timer.pauseDurationSeconds,
          isPaused: true,
          pauseTriggered: s.timer.pauseTriggered,
          lastReset: s.timer.lastReset
        },
        dnd: {
          usesToday: s.dnd.usesToday + 1,
          lastResetDate: s.dnd.lastResetDate,
          activeUntil: s.currentTime + DND_DURATION_SECONDS
        },
        currentTime: s.currentTime,
        currentDay: s.currentDay,
        overlayVisible: s.overlayVisible
      }
    }
  }

  // ==========================================================================
  // DEACTIVATE DND
  // ==========================================================================

  pure def deactivateDnd(s: SystemState): SystemState = {
    {
      timer: {
        intervalSeconds: s.timer.intervalSeconds,
        pauseDurationSeconds: s.timer.pauseDurationSeconds,
        isPaused: false,
        pauseTriggered: false,  // Reset so timer can trigger again
        lastReset: s.currentTime  // Reset timer
      },
      dnd: {
        usesToday: s.dnd.usesToday,
        lastResetDate: s.dnd.lastResetDate,
        activeUntil: -1
      },
      currentTime: s.currentTime,
      currentDay: s.currentDay,
      overlayVisible: s.overlayVisible
    }
  }

  // ==========================================================================
  // CLOSE PAUSE OVERLAY
  // ==========================================================================

  pure def closePause(s: SystemState): SystemState = {
    {
      timer: {
        intervalSeconds: s.timer.intervalSeconds,
        pauseDurationSeconds: s.timer.pauseDurationSeconds,
        isPaused: s.timer.isPaused,
        pauseTriggered: false,  // Allow next trigger
        lastReset: s.currentTime  // Reset timer
      },
      dnd: s.dnd,
      currentTime: s.currentTime,
      currentDay: s.currentDay,
      overlayVisible: false
    }
  }

  // ==========================================================================
  // DAY CHANGES (midnight)
  // ==========================================================================

  pure def dayChanges(s: SystemState): SystemState = {
    val newDay = s.currentDay + 1
    {
      timer: s.timer,
      dnd: {
        usesToday: 0,  // Reset quota
        lastResetDate: newDay,
        activeUntil: s.dnd.activeUntil  // DND might still be active
      },
      currentTime: s.currentTime,
      currentDay: newDay,
      overlayVisible: s.overlayVisible
    }
  }

  // ==========================================================================
  // INVARIANTS
  // ==========================================================================

  // INV1: DND uses never exceed maximum
  pure def inv_dndUsesWithinLimit(s: SystemState): bool = {
    s.dnd.usesToday >= 0 and s.dnd.usesToday <= MAX_DND_USES
  }

  // INV2: When isPaused is true, usesToday > 0 (you had to activate it)
  pure def inv_pausedImpliesUsed(s: SystemState): bool = {
    s.timer.isPaused implies s.dnd.usesToday > 0
  }

  // INV3: activeUntil is either -1 (inactive) or in the future when set
  pure def inv_activeUntilConsistent(s: SystemState): bool = {
    if (s.dnd.activeUntil >= 0) {
      // When DND is active, activeUntil should be within DND_DURATION from activation
      s.dnd.activeUntil <= s.currentTime + DND_DURATION_SECONDS
    } else {
      true
    }
  }

  // INV4: Timer remaining is never negative
  pure def inv_remainingNonNegative(s: SystemState): bool = {
    remainingSeconds(s) >= 0
  }

  // INV5: Overlay only shows when timer completed (pauseTriggered was set)
  pure def inv_overlayConsistent(s: SystemState): bool = {
    s.overlayVisible implies (s.timer.pauseTriggered or s.timer.isPaused)
  }

  // ==========================================================================
  // BUG DETECTION - Properties that SHOULD hold but DON'T in implementation
  // ==========================================================================

  // PROP1: DND should automatically expire after 1 hour
  // In implementation: DND NEVER expires automatically!
  pure def prop_dndExpiresAutomatically(before: SystemState, after: SystemState): bool = {
    // If DND was active and enough time passed, it should be inactive
    val enoughTimePassed = before.dnd.activeUntil >= 0 and
                           after.currentTime >= before.dnd.activeUntil
    enoughTimePassed implies not(after.timer.isPaused)
  }

  // PROP2: If DND expired, timer should restart from 0
  pure def prop_timerRestartsAfterDndExpires(before: SystemState, after: SystemState): bool = {
    val dndJustExpired = before.timer.isPaused and
                         not(after.timer.isPaused) and
                         before.dnd.activeUntil >= 0
    dndJustExpired implies after.timer.lastReset == after.currentTime
  }

  // ==========================================================================
  // TESTS
  // ==========================================================================

  // Test: Can activate DND when quota available
  val test_canActivateDnd: bool = {
    val s0 = initialState
    val s1 = activateDnd(s0)
    s1.timer.isPaused and
    s1.dnd.usesToday == 1 and
    s1.dnd.activeUntil == DND_DURATION_SECONDS
  }

  // Test: Cannot activate DND when quota exhausted
  val test_cannotActivateDndWhenExhausted: bool = {
    val s0 = initialState
    val s1 = activateDnd(s0)
    val s2 = deactivateDnd(s1)
    val s3 = activateDnd(s2)
    val s4 = deactivateDnd(s3)
    val s5 = activateDnd(s4)  // Third attempt
    not(s5.timer.isPaused) and s5.dnd.usesToday == 2
  }

  // Test: DND resets timer every tick
  val test_dndResetTimerEveryTick: bool = {
    val s0 = initialState
    val s1 = activateDnd(s0)
    val s2 = tick_asImplemented(s1)
    val s3 = tick_asImplemented(s2)
    s3.timer.lastReset == s3.currentTime
  }

  // Test: Timer triggers overlay when complete
  val test_timerTriggersOverlay: bool = {
    // Start with timer about to complete
    val s0 = {
      timer: {
        intervalSeconds: 5,  // 5 second interval for testing
        pauseDurationSeconds: 30,
        isPaused: false,
        pauseTriggered: false,
        lastReset: 0
      },
      dnd: initialState.dnd,
      currentTime: 4,  // 4 seconds elapsed
      currentDay: 0,
      overlayVisible: false
    }
    val s1 = tick_asImplemented(s0)  // Time 5 - should trigger
    s1.overlayVisible and s1.timer.pauseTriggered
  }

  // Test: pauseTriggered prevents double-trigger
  val test_pauseTriggeredPreventsDoubleEmit: bool = {
    val s0 = {
      timer: {
        intervalSeconds: 5,
        pauseDurationSeconds: 30,
        isPaused: false,
        pauseTriggered: true,  // Already triggered
        lastReset: 0
      },
      dnd: initialState.dnd,
      currentTime: 5,
      currentDay: 0,
      overlayVisible: true
    }
    val s1 = tick_asImplemented(s0)
    // Should NOT re-trigger (overlayVisible stays same, no crash)
    s1.timer.pauseTriggered
  }

  // Test: Day change resets DND quota
  val test_dayChangeResetsQuota: bool = {
    val s0 = initialState
    val s1 = activateDnd(s0)
    val s2 = deactivateDnd(s1)
    val s3 = activateDnd(s2)  // usesToday = 2
    val s4 = dayChanges(s3)
    s4.dnd.usesToday == 0  // Reset!
  }

  // Test: BUG - DND never expires in implementation
  val test_BUG_dndNeverExpires: bool = {
    val s0 = initialState
    val s1 = activateDnd(s0)  // activeUntil = 3600
    // Simulate 3601 ticks (more than 1 hour)
    val s2 = {
      timer: s1.timer,
      dnd: s1.dnd,
      currentTime: 3601,  // Past expiration
      currentDay: 0,
      overlayVisible: false
    }
    val s3 = tick_asImplemented(s2)
    // BUG: DND is still active even though activeUntil has passed!
    s3.timer.isPaused == true  // This is the bug!
  }

  // Test: INTENDED - DND should expire
  val test_INTENDED_dndExpires: bool = {
    val s0 = initialState
    val s1 = activateDnd(s0)
    val s2 = {
      timer: s1.timer,
      dnd: s1.dnd,
      currentTime: 3601,
      currentDay: 0,
      overlayVisible: false
    }
    val s3 = tick_intended(s2)
    // With intended behavior, DND should now be inactive
    s3.timer.isPaused == false
  }

  // ==========================================================================
  // STATE MACHINE FOR SIMULATION
  // ==========================================================================

  var state: SystemState

  action init = {
    state' = initialState
  }

  action step = {
    any {
      // Time passes (most common)
      state' = tick_asImplemented(state),
      // User actions (less common)
      state' = activateDnd(state),
      state' = deactivateDnd(state),
      state' = closePause(state),
      state' = dayChanges(state)
    }
  }

  // Invariant for model checking
  val stateInvariant: bool = {
    inv_dndUsesWithinLimit(state) and
    inv_remainingNonNegative(state)
  }
}
