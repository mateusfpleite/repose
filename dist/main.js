const { invoke } = window.__TAURI__.core;
const { listen } = window.__TAURI__.event;
const { getCurrentWindow } = window.__TAURI__.window;

// Detect overlay by window label (set by Tauri)
const currentWindow = getCurrentWindow();
const isOverlay = currentWindow.label === 'overlay';

const app = Elm.Main.init({
  node: document.getElementById('app'),
  flags: { isOverlay: isOverlay }
});

console.log('Repose initialized, window:', currentWindow.label, 'isOverlay:', isOverlay);

let configRequest = 0;

async function sendConfig() {
  const request = ++configRequest;
  const [interval, pauseDuration, settingsChangesToday] = await invoke('get_config');
  if (request !== configRequest) return;
  app.ports.receiveFromJs.send({
    type: 'configLoaded',
    interval: Number(interval),
    pauseDuration: Number(pauseDuration),
    settingsChangesToday: Number(settingsChangesToday)
  });
}

async function refreshConfig() {
  try {
    await sendConfig();
  } catch (e) {
    console.error('Failed to refresh config:', e);
  }
}

async function sendDndStatus() {
  const [active, remaining] = await invoke('get_dnd_status');
  app.ports.receiveFromJs.send({
    type: 'dndStatus',
    active: active,
    remaining: Number(remaining)
  });
}

async function sendDailyPlan() {
  const plan = await invoke('get_daily_plan');
  app.ports.receiveFromJs.send({ type: 'dailyPlanLoaded', plan });
  return plan;
}

async function toggleDnd() {
  const [dndActive] = await invoke('get_dnd_status');
  if (dndActive) {
    await invoke('deactivate_dnd');
  } else {
    await invoke('activate_dnd');
  }
  await sendDndStatus();
}

// Handle messages from Elm
app.ports.sendToJs.subscribe(async (message) => {
  console.log('From Elm:', message);

  switch (message.action) {
    case 'init':
      try {
        await sendConfig();
        await sendDndStatus();
        if (!isOverlay) {
          // Planning may have opened before this window was listening
          const plan = await sendDailyPlan();
          if (plan.locksAt !== null) {
            app.ports.receiveFromJs.send({ type: 'showDailyPlan' });
          }
        }
      } catch (e) {
        console.error('Failed to init:', e);
      }
      break;

    case 'loadConfig':
      await refreshConfig();
      break;

    case 'closePause':
      try {
        await invoke('hide_pause_overlay');
      } catch (e) {
        console.error('Failed to close pause:', e);
      }
      break;

    case 'saveConfig':
      try {
        await invoke('set_config', {
          intervalMinutes: message.interval,
          pauseDurationSeconds: message.pauseDuration
        });
      } catch (e) {
        app.ports.receiveFromJs.send({ type: 'dailyPlanError', message: String(e) });
        await refreshConfig();
        break;
      }
      await refreshConfig();
      app.ports.receiveFromJs.send({ type: 'configSaved', settingsVisit: message.settingsVisit });
      break;

    case 'toggleDnd':
      try {
        await toggleDnd();
      } catch (e) {
        console.error('Failed to toggle DND:', e);
      }
      break;

    case 'saveDailyPlan':
      try {
        const plan = await invoke('save_daily_plan', {
          expectedDay: message.expectedDay,
          windows: message.windows,
          personal: message.personal
        });
        await sendConfig();
        app.ports.receiveFromJs.send({ type: 'dailyPlanSaved', plan });
      } catch (e) {
        app.ports.receiveFromJs.send({ type: 'dailyPlanError', message: String(e) });
        await sendDailyPlan();
      }
      break;

    case 'closeApp':
      try {
        await invoke('quit_app');
      } catch (e) {
        console.error('Failed to close app:', e);
      }
      break;
  }
});

// Listen for timer events from Rust
listen('timer-tick', (event) => {
  app.ports.receiveFromJs.send({
    type: 'timerTick',
    remaining: Number(event.payload)
  });
});


if (isOverlay) {
  listen('pause-tick', ({ payload }) => {
    app.ports.receiveFromJs.send({ type: 'showPause', duration: Number(payload) });
  });
} else {
  listen('open-plan', async () => {
    const plan = await sendDailyPlan();
    app.ports.receiveFromJs.send({ type: plan.canPlan ? 'showDailyPlan' : 'showStatus' });
  });
  listen('toggle-dnd', async () => {
    try {
      await toggleDnd();
    } catch (e) {
      console.error('Failed to toggle DND from tray:', e);
    }
  });

  listen('show-settings', () => {
    app.ports.receiveFromJs.send({ type: 'showSettings' });
  });
}

// DND expired or a new day reset the quota
listen('dnd-status-changed', async () => {
  try {
    await sendDndStatus();
  } catch (e) {
    console.error('Failed to refresh DND status:', e);
  }
});

// Daily plan lives in the main window only
if (!isOverlay) {
  listen('show-daily-plan', async () => {
    try {
      await sendDailyPlan();
      app.ports.receiveFromJs.send({ type: 'showDailyPlan' });
    } catch (e) {
      console.error('Failed to show daily plan:', e);
    }
  });

  // Plan locked, focus window started/ended, or a new day began
  listen('daily-plan-changed', async () => {
    try {
      await sendDailyPlan();
    } catch (e) {
      console.error('Failed to refresh daily plan:', e);
    }
  });
}
