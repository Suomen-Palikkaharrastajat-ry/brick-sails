# TODO: brick-sails changes to handle elsewhere

I reviewed the `git log --since="52 hours ago"` window on `main` up to `bd61465`, which is 73 commits including merges. A few of them were authored on 2026-11-27 but committed inside the window. I checked each target against `/workspace/brick-family/brick-studio` at `d18a15a`, which both games pin as `vendor/brick-studio`, and `/workspace/brick-family/brick-racer` at `de3763d`.

## Refactor upstream (brick-studio)

1. **Crash guard and notice** (`31b8909`, `bd61465`)
   - What changed: `crash-guard.js` records the page phase so the load after an iOS web-content kill starts in safe mode. `notice.js` shows the toast. `bd61465` adds a BroadcastChannel liveness ping so that a second open tab is not judged a crash, and a closing tab no longer overwrites a newer tab's record.
   - Target: `packages/brick-frame-game/runtime/crash-guard.js` and `runtime/notice.js`, with the guard key, channel name and log prefix as parameters. `bootGame` in `game-boot.js` could run it.
   - Why: brick-racer has copies. `notice.js` is byte-identical. `crash-guard.js` differs only in the key/prefix and the multi-tab fix. Upstream has neither file.

2. **WebGL memory and context helpers** (`0c5c37e`, `91a71f0`, `31b8909`)
   - What changed:
     - `webgl-kernel-patch.mjs` is a Vite plugin that patches the elm-explorations/webgl kernel.
     - `webgl-buffer-cache.js` frees the GPU buffers of meshes left undrawn, and frees them faster in safe mode.
     - `webgl-release.js` loses the context of detached `data-webgl-release` canvases.
     - `webgl-recovery.js` reloads, with a cap, after a lost context on canvases that cannot restore themselves.
   - Target: `packages/brick-frame-viewport/runtime/`, so brick-play, studio and brick-frame can use them too. The fallback is `packages/brick-frame-game/runtime/`.
   - Why: the four files are duplicated in brick-racer. The kernel patch is identical, and the others differ only in comments. When merging `webgl-recovery.js`, take racer's injectable `language` option: sails still reads `document.documentElement.lang` directly.

3. **Self-restoring 3D canvas after context loss** (`2d76497`, `9c6fa56`, `517db2d`)
   - What changed: `Pages.Sail` pauses on `webglcontextlost` and blocks player input while the graphics are lost. On restore, or after a 5 s retry (at most 3 times), it re-keys the canvas so a fresh one is created. If that still fails, it shows a give-up message with a way back. The canvas is marked `data-webgl-recovery="self"`.
   - Target: a small state machine in `packages/brick-frame-game/src/Game/` (for example `Game.GraphicsLoss`: `graphicsTick`, `graphicsGaveUp`, `pausedWhileLost`, canvas event attributes).
   - Why: the logic is not about sailing, and brick-racer's race view still falls back to a full reload, which restarts the race from the garage.

4. **Adaptive canvas resolution, FrameGuard** (`331355b`, `31b8909`)
   - What changed: `Sails.FrameGuard` steps the canvas resolution down while frames stay slow and back up when they are fast again. `limit`/`safeModeScale` cap it in safe mode.
   - Target: `packages/brick-frame-viewport/src/` or `packages/brick-frame-game/src/Game/FrameGuard.elm`.
   - Why: it is generic. brick-racer only has the fixed `Racer.SafeMode.canvasScale = 0.7`, which this would replace.

5. **Audio engine pieces** (`5f1944c`, `31b8909`, `2c202e3`)
   - What changed:
     - `audio-voices.js` adds `VoicePool`: a cap on simultaneous voices, a per-kind cap, a minimum interval and voice stealing, so long sessions do not pile up audio nodes.
     - `audio.js` resumes an iOS context in the `'interrupted'` state, suspends the context on `visibilitychange` to hidden, and skips the UI click tick on elements marked `[data-no-click-sfx]`.
   - Target: `packages/brick-frame-game/runtime/audio-engine.js`. Put `VoicePool` there or in a new `runtime/audio-voices.js`. Move the interrupted resume and hidden suspend into `BaseAudioEngine.ensureContext` and its constructor.
   - Why: `BaseAudioEngine` only resumes `'suspended'`. brick-racer `audio.js` already carries the same `'interrupted'` workaround, and it never suspends the context when the page is hidden.

6. **Ship-editor movement mode** (`4222758`, `31d2e95`, `ff82b59`)
   - What changed: two taps or a double-click on a selected brick open a toolbar with undo/redo, the six move directions, a step size (Stud, half stud, Bit) and Done. Each move is one history step, and the locked base never moves.
   - Target: `packages/brick-frame-studio/src/Studio/MoveMode.elm`, or a `Studio.Core` API, plus the toolbar view in `brick-frame-ui`.
   - Why: brick-racer ported it by hand as a copy (`efac4a4`, `df6941c`). Both `Pages/Build.elm` files now carry the same `canMove`, `stepDistances` and `movementControls`, which mirror brick-play's `Step.elm`.

7. **Builder share, QR and modal kit** (`c7b3bef`, `a74c6e2`)
   - What changed:
     - `Sails.QrShare` provides `shareUrl`, `qrCode` with the `maxQrLength`/`TooLong` limit, and `parseScanned`, which rejects other apps' hosts and room links.
     - `modalFrame` gives modals a shade, a close X and Escape to close.
     - `main.js` adds the share dialog's `readClipboard`/`clipboardRead`/`clipboardReadFailed` ports, the `downloadStudioIo` BrickLink Studio `.io` zip, and Escape to close the camera QR scanner.
   - Target:
     - `packages/brick-frame-game/src/Game/QrShare.elm`, with the own and rejected hosts as parameters.
     - `packages/brick-frame-ui/src/UI/Modal.elm`.
     - Clipboard-read and `.io` download ports in `Game.Ports` and `runtime/game-runtime.js`.
     - Escape handling in `runtime/qr-camera-scanner.js`.
   - Why: none of this exists upstream. Upstream has only `copyShareUrl` (write) and no Escape on the scanner overlay. brick-racer needs the same kit (see "Apply to brick-racer", item 2).

8. **Room code from a scanned QR** (`175a8cf`)
   - What changed: `Sails.Room.scannedRoomCode` accepts a bare code, or a `room=`/`join=` link only from this game's own hosts, and rejects other games' links and ship links.
   - Target: `packages/brick-frame-game/src/Game/Multiplayer.elm`, next to `roomCodeFrom`, with the own hosts as a parameter.
   - Why: brick-racer's `QrCodeScanned` in `src/Main.elm` joins any text that contains `room=`, including Brick Sails or Brick Play room links.

9. **Game thumbnails wrapper** (`c7b3bef`)
   - What changed: `thumbnails.js` `initGameThumbnails` gives the part pictures and the model pictures two separate `thumbnail-pipeline.js` queues.
   - Target: `packages/brick-frame-game/runtime/thumbnails.js`, next to `Game.ModelPreview`.
   - Why: brick-racer's `thumbnails.js` is the same code with different comments.

10. **Crash-resume snapshot store** (`e909491`), optional
    - What changed: `voyage-snapshot.js` keeps a JSON snapshot in localStorage with a maximum age, guarded storage access and dropping of corrupt entries.
    - Target: `packages/brick-frame-game/runtime/session-snapshot.js`.
    - Why: the storage half is generic and pairs with the crash guard. The Elm codec (`Sails.VoyageSnapshot`) stays in sails.

## Apply to brick-racer

1. **Crash guard multi-tab fix** (`bd61465`)
   - Change: port the BroadcastChannel liveness ping, the `tab` id on the record, the `owned()` check before writing, and `await initCrashGuard()`.
   - Where: `/workspace/brick-family/brick-racer/crash-guard.js`, `crash-guard.test.mjs` and `main.js`.
   - Status: missing. Racer's guard is still synchronous with one record per origin, so a second racer tab starts in safe mode. This goes away if upstream item 1 is done.

2. **Builder share kit** (`c7b3bef`, `a74c6e2`)
   - Change: show the build as a QR code (racer's builder can only scan one), add a share dialog with a read-only link, a `.io` download and a clipboard paste button, and add Escape to close the QR scanner.
   - Where: `/workspace/brick-family/brick-racer/src/Pages/Build.elm` and `main.js`.
   - Status: missing. Racer has only "copy build code" and a text paste field. This would come through upstream item 7.

3. **Drive the last used build** (`bd61465`)
   - Change: a page opened without a build in its link uses the newest saved build once `BuildHistoryLoaded` arrives (the `awaitingLastBuild` flag and `useLastBuild`).
   - Where: `/workspace/brick-family/brick-racer/src/Main.elm`, in the `BuildHistoryLoaded` branch.
   - Status: missing. Racer only stores the history there.

4. **Release held keys on window blur** (`705f75d`)
   - Change: in `main.js`, `window.addEventListener('blur', () => ports.windowBlurred.send(null))`, with a port that clears `pressedKeys` and the touch state.
   - Where: `/workspace/brick-family/brick-racer/main.js` and `src/Ports.elm`.
   - Status: missing. Racer clears keys only on `VisibilityChanged Hidden`, so alt-tabbing mid-race leaves the steering held. Better done as a shared port in `Game.Ports` and `game-boot.js`.

5. **Preview server serves the local catalog** (`f307061`)
   - Change: factor out the `serveViewerAssets` middleware and also register it in `configurePreviewServer`.
   - Where: `/workspace/brick-family/brick-racer/vite.config.mjs`.
   - Status: missing. Racer registers it in `configureServer` only, so `make preview` cannot use `../brick-catalog/dist`.

6. **No per-frame CSS transitions on the HUD** (`e909491`)
   - Change: drop the CSS transitions on the per-frame HUD transforms, and the unused `.racer-hud-glass` backdrop blur.
   - Where: `/workspace/brick-family/brick-racer/src/Racer/HUD.elm` (`transition: transform 0.12s linear` on the speedometer needle near line 721, and `transition: transform 0.3s ease` near line 988) and `main.css`.
   - Status: missing. Sails found that transforms updated every frame under a transition stack up in iOS Safari, and blur over the redrawn canvas is costly.

7. **Race view restores itself after context loss** (`2d76497`, `517db2d`)
   - Change: mark the race canvas `data-webgl-recovery="self"` and pause, re-key and retry as `Pages.Sail` does.
   - Where: `/workspace/brick-family/brick-racer/src/Pages/Race.elm` and `src/Racer/Render.elm`.
   - Status: missing. Racer reloads the page and the race restarts from the garage. Best done after upstream item 3.

8. **Room QR scan check and clearing the field** (`175a8cf`)
   - Change: accept only own-host room links or bare codes (upstream item 8), and clear `roomCodeInput` when going back to the garage.
   - Where: `/workspace/brick-family/brick-racer/src/Main.elm` (`QrCodeScanned` and the return-to-garage path).
   - Status: missing. Racer resets the field only in `init`.

9. **SVG class guard test** (`e909491`)
   - Change: copy `svg-class.test.mjs`, which fails when a Feather/SVG icon gets `Html.Attributes.class`. That sets the read-only `className` and freezes the view.
   - Where: `/workspace/brick-family/brick-racer/svg-class.test.mjs`, run by `make js-test`.
   - Status: racer has no violations today but no guard either. This would be better as an `elm-review` rule in master-builder's `review/src/LlmAgent`.

## Not picked

- **Already in brick-racer:**
  - The `'interrupted'` audio resume.
  - The WebGL buffer cache, kernel patch, release and recovery.
  - Safe-mode canvas scale and the reload fallback screen.
  - The builder tab scrollbar fix.
  - Grouping lock and base lock control, build history, live model previews and copy build code.
  - Click-only mute/help toggles (the `278b14c` double-toggle bug does not exist in racer's `hudIconBtn`).
  - The movement toolbar (racer has it as a copy, so it is listed upstream only).
- **Already upstream:** the build history, the model thumbnail pipeline and the grouping lock in `Studio.Core`, all covered by the `vendor/brick-studio` bumps to `f0dd954` and `d18a15a`.
- **Not applicable to racer:** the music mute, the shanty music, ambience and new sound effects (`5395ab3`, `2323091`, `e05f818`); racer has no music. The `data-no-click-sfx` exclusion; racer plays no UI click tick. Both are mentioned under upstream item 5 only.
- **Sails-only gameplay and content:**
  - Land party, treasure, pirates and garrison, difficulty.
  - Destructible buildings, durability bars and damage marks, wreck repair.
  - Cannons, sails and yards, ghost ship.
  - Island meshes and decor, along with the mesh rebake/visibility optimisations (`766fec3`, `049fce9`).
  - The goal arrows, hull colours, coin counter, fire-button icon and land-party icons in the HUD.
  - The minimal network HUD with a room QR button (`7e06f2a`).
  - Removing the hull lock, the solo-crew revert pair, and the voyage-in-progress flag (`voyage-flag.js`, a diagnostic largely superseded by the crash guard).
- **Renames and content:** app titles and metadata (`d7d991b`, `c8bb27f`, `cb298e5`), docs, help text and tests-only commits.
- **Cleanup:** `e05f818` is mostly dead-code removal in HUD, I18n, World and Render; only its music mute was relevant, and that is sails-only.
- **Merges:** `b954846`, `ac041bb` and `fbcb5ee` carry no new changes.
- **Older duplication left out:** the biome, season and weather icons in `Sails.MenuIcons` and `Racer.MenuIcons` are still near-duplicates and could move to `Game.MapPicker`. They are not new in this window.
