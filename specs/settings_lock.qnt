// Settings Lock State Machine Specification
// Repose Desktop App
//
// Models the "gentle friction" mechanism that prevents users from constantly
// adjusting their break settings. Users get one free change, one exception,
// then they're locked until tomorrow.

module settings_lock {

  // ==========================================================================
  // TYPES
  // ==========================================================================

  // Lock states - progression is unidirectional
  type LockState = Unlocked | FirstWarning | PleaseClicked | FullyLocked

  // Dialog states
  type DialogState = NoDialog | WarningDialog | PleaseDialog | LockedDialog

  // Complete UI state
  type Model = {
    lockState: LockState,
    dialog: DialogState,
    currentInterval: int,
    currentPauseDuration: int,
    lastSavedInterval: int,
    lastSavedPauseDuration: int
  }

  // ==========================================================================
  // INITIAL STATE
  // ==========================================================================

  pure val initialModel: Model = {
    lockState: Unlocked,
    dialog: NoDialog,
    currentInterval: 45,
    currentPauseDuration: 30,
    lastSavedInterval: 45,
    lastSavedPauseDuration: 30
  }

  // ==========================================================================
  // HELPER: Update specific fields
  // ==========================================================================

  pure def withCurrentInterval(m: Model, v: int): Model = {
    {
      lockState: m.lockState,
      dialog: m.dialog,
      currentInterval: v,
      currentPauseDuration: m.currentPauseDuration,
      lastSavedInterval: m.lastSavedInterval,
      lastSavedPauseDuration: m.lastSavedPauseDuration
    }
  }

  pure def withCurrentPauseDuration(m: Model, v: int): Model = {
    {
      lockState: m.lockState,
      dialog: m.dialog,
      currentInterval: m.currentInterval,
      currentPauseDuration: v,
      lastSavedInterval: m.lastSavedInterval,
      lastSavedPauseDuration: m.lastSavedPauseDuration
    }
  }

  pure def withDialog(m: Model, d: DialogState): Model = {
    {
      lockState: m.lockState,
      dialog: d,
      currentInterval: m.currentInterval,
      currentPauseDuration: m.currentPauseDuration,
      lastSavedInterval: m.lastSavedInterval,
      lastSavedPauseDuration: m.lastSavedPauseDuration
    }
  }

  pure def withLockState(m: Model, ls: LockState): Model = {
    {
      lockState: ls,
      dialog: m.dialog,
      currentInterval: m.currentInterval,
      currentPauseDuration: m.currentPauseDuration,
      lastSavedInterval: m.lastSavedInterval,
      lastSavedPauseDuration: m.lastSavedPauseDuration
    }
  }

  // ==========================================================================
  // ACTIONS
  // ==========================================================================

  // Set interval slider
  pure def setInterval(m: Model, v: int): Model = {
    withCurrentInterval(m, v)
  }

  // Set pause duration slider
  pure def setPauseDuration(m: Model, v: int): Model = {
    withCurrentPauseDuration(m, v)
  }

  // SaveSettings behavior depends on lock state
  pure def saveSettings(m: Model): Model = {
    if (m.lockState == Unlocked) {
      // First save: allow and transition to FirstWarning
      {
        lockState: FirstWarning,
        dialog: NoDialog,
        currentInterval: m.currentInterval,
        currentPauseDuration: m.currentPauseDuration,
        lastSavedInterval: m.currentInterval,
        lastSavedPauseDuration: m.currentPauseDuration
      }
    } else if (m.lockState == FirstWarning) {
      // Second attempt: show warning dialog, don't save
      withDialog(m, WarningDialog)
    } else if (m.lockState == PleaseClicked) {
      // This shouldn't happen (dialog handles ConfirmOverride)
      m
    } else {
      // FullyLocked: show locked dialog, don't save
      withDialog(m, LockedDialog)
    }
  }

  // DismissDialog: revert sliders and close
  pure def dismissDialog(m: Model): Model = {
    {
      lockState: m.lockState,
      dialog: NoDialog,
      currentInterval: m.lastSavedInterval,
      currentPauseDuration: m.lastSavedPauseDuration,
      lastSavedInterval: m.lastSavedInterval,
      lastSavedPauseDuration: m.lastSavedPauseDuration
    }
  }

  // User clicked "Please, I really need to change"
  pure def pleaseLetMeChange(m: Model): Model = {
    if (m.dialog == WarningDialog) {
      {
        lockState: PleaseClicked,
        dialog: PleaseDialog,
        currentInterval: m.currentInterval,
        currentPauseDuration: m.currentPauseDuration,
        lastSavedInterval: m.lastSavedInterval,
        lastSavedPauseDuration: m.lastSavedPauseDuration
      }
    } else {
      m  // Invalid action in this state
    }
  }

  // User confirmed after "Ok, but only this time"
  pure def confirmOverride(m: Model): Model = {
    if (m.dialog == PleaseDialog) {
      {
        lockState: FullyLocked,
        dialog: NoDialog,
        currentInterval: m.currentInterval,
        currentPauseDuration: m.currentPauseDuration,
        lastSavedInterval: m.currentInterval,
        lastSavedPauseDuration: m.currentPauseDuration
      }
    } else {
      m  // Invalid action in this state
    }
  }

  // ==========================================================================
  // INVARIANTS
  // ==========================================================================

  // INV1: Dialog state is consistent with lock state
  pure def inv_dialogConsistent(m: Model): bool = {
    if (m.dialog == WarningDialog) {
      m.lockState == FirstWarning
    } else if (m.dialog == PleaseDialog) {
      m.lockState == PleaseClicked
    } else if (m.dialog == LockedDialog) {
      m.lockState == FullyLocked
    } else {
      true  // NoDialog can be any lock state
    }
  }

  // INV2: FullyLocked means no more saves possible
  pure def inv_fullyLockedMeansFinal(m: Model): bool = {
    val afterSave = saveSettings(m)
    if (m.lockState == FullyLocked) {
      m.lastSavedInterval == afterSave.lastSavedInterval and
      m.lastSavedPauseDuration == afterSave.lastSavedPauseDuration
    } else {
      true
    }
  }

  // INV3: Slider values are within valid ranges
  pure def inv_validRanges(m: Model): bool = {
    m.currentInterval >= 5 and m.currentInterval <= 120 and
    m.currentPauseDuration >= 10 and m.currentPauseDuration <= 120 and
    m.lastSavedInterval >= 5 and m.lastSavedInterval <= 120 and
    m.lastSavedPauseDuration >= 10 and m.lastSavedPauseDuration <= 120
  }

  // INV4: Settings can only change via valid transitions
  pure def inv_saveOnlyWhenAllowed(before: Model, after: Model): bool = {
    val settingsChanged = (before.lastSavedInterval != after.lastSavedInterval) or
                          (before.lastSavedPauseDuration != after.lastSavedPauseDuration)
    if (settingsChanged) {
      before.lockState == Unlocked or
      (before.lockState == PleaseClicked and before.dialog == PleaseDialog)
    } else {
      true
    }
  }

  // INV5: Lock state only moves forward
  pure def lockStateOrder(ls: LockState): int = {
    if (ls == Unlocked) 0
    else if (ls == FirstWarning) 1
    else if (ls == PleaseClicked) 2
    else 3  // FullyLocked
  }

  pure def inv_lockStateMonotonic(before: Model, after: Model): bool = {
    lockStateOrder(after.lockState) >= lockStateOrder(before.lockState)
  }

  // ==========================================================================
  // TESTS
  // ==========================================================================

  // Test: Happy path - first save works
  val test_firstSaveWorks: bool = {
    val m0 = initialModel
    val m1 = setInterval(m0, 60)
    val m2 = saveSettings(m1)
    m2.lockState == FirstWarning and
    m2.lastSavedInterval == 60 and
    m2.dialog == NoDialog
  }

  // Test: Second save shows dialog
  val test_secondSaveShowsDialog: bool = {
    val m0 = initialModel
    val m1 = saveSettings(m0)  // First save
    val m2 = setInterval(m1, 60)
    val m3 = saveSettings(m2)  // Second attempt
    m3.dialog == WarningDialog and
    m3.lastSavedInterval == m1.lastSavedInterval  // NOT saved
  }

  // Test: Dismiss reverts slider changes
  val test_dismissReverts: bool = {
    val m0 = initialModel
    val m1 = saveSettings(m0)  // Save with interval=45
    val m2 = setInterval(m1, 99)  // Change slider
    val m3 = saveSettings(m2)  // Shows dialog
    val m4 = dismissDialog(m3)  // Dismiss
    m4.currentInterval == 45  // Reverted!
  }

  // Test: Full flow to FullyLocked
  val test_fullFlowToLocked: bool = {
    val m0 = initialModel
    val m1 = saveSettings(m0)  // Unlocked -> FirstWarning
    val m2 = setInterval(m1, 60)
    val m3 = saveSettings(m2)  // Shows warning dialog
    val m4 = pleaseLetMeChange(m3)  // FirstWarning -> PleaseClicked
    val m5 = confirmOverride(m4)  // PleaseClicked -> FullyLocked
    m5.lockState == FullyLocked and
    m5.lastSavedInterval == 60
  }

  // Test: FullyLocked cannot save
  val test_fullyLockedCannotSave: bool = {
    val m0 = initialModel
    val m1 = saveSettings(m0)
    val m2 = saveSettings(m1)
    val m3 = pleaseLetMeChange(m2)
    val m4 = confirmOverride(m3)  // Now FullyLocked
    val m5 = setInterval(m4, 99)
    val m6 = saveSettings(m5)  // Try to save
    m6.lastSavedInterval == m4.lastSavedInterval and  // Not saved!
    m6.dialog == LockedDialog
  }

  // Test: Cannot skip PleaseClicked state
  val test_cannotSkipPleaseClicked: bool = {
    val m0 = initialModel
    val m1 = saveSettings(m0)  // FirstWarning
    val m2 = confirmOverride(m1)  // Try to confirm without dialog
    m2.lockState == FirstWarning  // Still FirstWarning
  }

  // Test: pleaseLetMeChange only works in WarningDialog
  val test_pleaseOnlyInWarningDialog: bool = {
    val m0 = initialModel
    val m1 = pleaseLetMeChange(m0)  // No dialog showing
    m1.lockState == Unlocked  // No change
  }

  // Test: Invariants hold after transitions
  val test_invariantsAfterFirstSave: bool = {
    val m0 = initialModel
    val m1 = saveSettings(m0)
    inv_dialogConsistent(m1) and inv_validRanges(m1)
  }

  val test_invariantsAfterFullFlow: bool = {
    val m0 = initialModel
    val m1 = saveSettings(m0)
    val m2 = saveSettings(m1)
    val m3 = pleaseLetMeChange(m2)
    val m4 = confirmOverride(m3)
    inv_dialogConsistent(m4) and inv_validRanges(m4) and inv_fullyLockedMeansFinal(m4)
  }

  // Test: Lock state monotonicity
  val test_lockStateMonotonic: bool = {
    val m0 = initialModel
    val m1 = saveSettings(m0)
    val m2 = saveSettings(m1)
    val m3 = pleaseLetMeChange(m2)
    val m4 = confirmOverride(m3)
    inv_lockStateMonotonic(m0, m1) and
    inv_lockStateMonotonic(m1, m2) and
    inv_lockStateMonotonic(m2, m3) and
    inv_lockStateMonotonic(m3, m4)
  }

  // ==========================================================================
  // STATE MACHINE FOR SIMULATION
  // ==========================================================================

  var state: Model

  action init = {
    state' = initialModel
  }

  action step = {
    // Non-deterministically choose an action
    any {
      // Slider changes (limited set for tractability)
      state' = setInterval(state, 30),
      state' = setInterval(state, 60),
      state' = setInterval(state, 90),
      state' = setPauseDuration(state, 20),
      state' = setPauseDuration(state, 60),
      // Button actions
      state' = saveSettings(state),
      state' = dismissDialog(state),
      state' = pleaseLetMeChange(state),
      state' = confirmOverride(state)
    }
  }

  // Combined invariant for checking
  val stateInvariant: bool = {
    inv_dialogConsistent(state) and
    inv_fullyLockedMeansFinal(state)
  }
}
