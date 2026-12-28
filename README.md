# Repose

Repose is an offline desktop break timer. Plan the parts of your day when you need uninterrupted focus. If a break falls inside a focus window, Repose waits until the window ends, then opens a fullscreen reminder. You can dismiss it once the minimum break time has elapsed.

## Using Repose

- Settings offers a 30-second break every 45 minutes (default), 45 seconds every 60 minutes, or 2 minutes every 30 minutes. Existing schedules stay in effect until you change them, including the previous 90-minute preset.
- Choose up to three non-overlapping focus windows between 09:00 and 18:00 local time. Saving locks the plan until tomorrow. If you leave planning open, Repose reminds you after 15 and 30 minutes and locks an empty plan after 45 minutes or at 18:00 local time, whichever comes first.
- For a personal rhythm, choose Personal when planning the day. Enter an interval of 1–90 minutes and a minimum break of 1–300 seconds. Confirming the plan applies the pair and locks it until the next local day, even with no focus windows. Repose remembers the pair for future plans. Confirming only focus windows keeps your current rhythm and the usual Settings allowance.
- Use the tray to open settings, take an immediate break, or activate an hour of Do Not Disturb. You have two Do Not Disturb uses per local day.
- Closing the main window leaves the timer running in the tray. Settings, the daily plan and daily allowances are saved in `data.json` in the application's local data directory.

## Build and test

Install Node.js 20 with npm, current stable Rust (the profile lock requires Rust 1.89 or newer), and the [Tauri 2 prerequisites for your operating system](https://v2.tauri.app/start/prerequisites/). On Linux, these include WebKitGTK 4.1, GTK 3 and Ayatana AppIndicator development libraries.

Run these commands from the repository root.

```sh
npm ci
npm run elm:build
npm test
npm run dev
```

`npm run dev` starts the Elm watcher and the desktop application. For a release build, run `npm run build`. Installers are written to `src-tauri/target/release/bundle/`. The release workflow targets Linux AppImage and Windows MSI. macOS has no packaging job in this repository.

On Linux x86_64, a release build was exercised on an isolated X11 desktop with Openbox and WebKitGTK. The timer deferred a due break until a saved focus window ended. During the break, the application rejected early dismissal, quitting and Do Not Disturb. Continue became available after the configured minimum. The native tray menu was also exercised. Windows, macOS and native Wayland have not been tested in this verification.

Repose opens a single fullscreen window. Its placement, focus and tray availability depend on the desktop environment. Multi-monitor coverage and behavior under individual Wayland compositors require testing on the target desktop.

## Licenses

Repose source code is available under the [MIT license](LICENSE). Bundled fonts retain their SIL Open Font Licenses. [Figtree notice](dist/fonts/OFL-Figtree.txt) · [JetBrains Mono notice](dist/fonts/OFL-JetBrainsMono.txt).
