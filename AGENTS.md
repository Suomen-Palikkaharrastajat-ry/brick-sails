# AGENTS.md — Brick Sails

3D LEGO® / LDraw sailing, exploration, hot-seat split-screen, and building game (`ohoi.palikkaharrastajat.fi`) built with Elm 0.19.1, WebGL, and Tailwind CSS v4.

## Architecture & Modules

- **Shipyard (`src/Pages/Shipyard.elm`)**: Main menu featuring 3D boat preview, **World** (`Sails.Chart` nautical preview + biome/season/weather/seed/difficulty), **Crew** (unified `SoloPlay`, `HotSeatTwoPlayer`, `OnlineTwoPlayer`, `OnlineGridSession` toggles + topology SVG preview + dedicated room join/QR row), and **Settings** (`fourth-framing-toggle`, `pvp-shooting-toggle`, `dynamic-split-toggle`, `unsinkable-hull-toggle`, `free-building-toggle`, `music-toggle`, and gamepad-gated `fullscreen-toggle`).
- **Voyage (`src/Pages/Sail.elm`, `src/Sails/HUD.elm`)**: Fixed-timestep sailing physics (`Sails.Physics`), dynamic camera framing (`Sails.CameraRig` — rule-of-fourths + hot-seat proximity merge/split), patrol & peaceful NPC ships (`Sails.Pirates`), ghost ship (`Sails.GhostShip`), ashore land parties (`Sails.LandParty`), trading (`Sails.Trading`), and full real-time 2-player hot-seat split screen with independent ashore plot builders.
- **Toasts (`src/Sails/Toast.elm`)**: Typed `Toast` ADT rendering icon-based badges for gameplay/combat events (with `sr-only` + `aria-label` accessibility phrases) and icon + text badges for rare system/network error states.
- **Ship & Plot Builder (`src/Pages/Build.elm`, `src/Sails/Editor.elm`)**: Wraps `Studio.Core` from `vendor/brick-studio` for building custom ships (`ShipMode`) and island structures (`PlotMode`, 1 coin = 1 brick).

## Documentation

- **[`docs/toasts.md`](docs/toasts.md)**: Complete reference table of all iconized Sailing HUD toasts and textual Builder/Shipyard notifications.

## Commands

Run inside the CI/dev Nix environment (`devenv shell --profile ci -- ...`):

```bash
devenv shell --profile ci -- make elm-format  # Auto-format Elm sources & tests
devenv shell --profile ci -- make check       # elm-format --validate + elm-review
devenv shell --profile ci -- make test        # check + elm-test + node --test (*.test.mjs)
devenv shell --profile ci -- make build       # Production Vite bundle -> build/
```
