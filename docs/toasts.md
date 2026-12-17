# Brick Sails Notifications & Toasts Reference

This document records the canonical catalog of notifications and toasts in **Brick Sails**, separated into:

1. **Sailing HUD Toasts (`Sails.Toast`)** — live-region (`role="status"`, `aria-live="polite"`) badges rendered by [`Sails.HUD.viewToast`](../src/Sails/HUD.elm).
   - **23 gameplay, combat & change-of-host toasts** are **iconized** (`data-toast-mode="icon"`): compact SVG icons + optional numbers/pips keep split-screen viewports clean and language-neutral, while `<span class="sr-only">` and `aria-label` retain full localized screen-reader phrases from [`Sails.I18n`](../src/Sails/I18n.elm).
   - **4 recovery & runtime error toasts** remain **icon + text** (`data-toast-mode="text"`) because they communicate rare or actionable system states.
2. **Builder, Shipyard & Fullscreen Overlay Notifications** — explanatory copy that stays textual so players know why an edit or load failed and how to resolve it.

---

## 1. Sailing HUD Toasts (`Sails.Toast`)

| Constructor | `data-toast-kind` | Mode | Visual Badge Composition | Duration | Accessible Label (`Fi` / `En`) | Trigger / Source |
|---|---|---|---|---:|---|---|
| `AnchorDropped` | `anchor-dropped` | Icon | Anchor (`text-brand-yellow`) + Arrow Down (`text-sky-300`) | 1.5 s | `Ankkuri laskettu!` / `Anchor dropped!` | Mooring away from an intact harbour (`Pages.Sail`: P1/P2 `DropAnchor`) |
| `AnchorWeighed` | `anchor-weighed` | Icon | Anchor (`text-brand-yellow`) + Arrow Up (`text-emerald-400`) | 1.5 s | `Ankkuri nostettu!` / `Anchor weighed!` | Weighing anchor (`Pages.Sail`: P1/P2 `DropAnchor`) |
| `HarbourDocked n total coins` | `harbour-docked` | Icon | Map Pin (`text-emerald-400`) + `n/total` · Coin `+coins` | 1.0–2.0 s | `Satama <n>/<total> · +<coins> kolikkoa` / `Harbour <n>/<total> · +<coins> coins` | Reaching or anchoring at next harbour waypoint (`Pages.Sail`) |
| `TreasureFound coins` | `treasure-found` | Icon | Treasure Chest (`text-amber-300`) + Coin `+coins` | 1.6 s | `Aarre! +<coins> kolikkoa` / `Treasure! +<coins> coins` | Sea chest pickup or land party X dig (`Pages.Sail`) |
| `CannonHit` | `cannon-hit` | Icon | Starburst (`text-brand-yellow`) | 1.0 s | `Osuma!` / `Hit!` | Player cannonball hits a non-sunk enemy target (`Pages.Sail`) |
| `HullDamaged pct` | `hull-damaged` | Icon | Shield Off (`amber-300`, `rose-400` if `<= 35%`) + `pct%` | 1.2 s | `Runko vaurioitui: <pct>%` / `Hull damaged: <pct>%` | Boat takes hull damage without sinking (`Pages.Sail`) |
| `ReefScrape` | `reef-scrape` | Icon | Reef silhouette (`text-sky-300`) + Alert Triangle (`text-amber-300`) | 1.8 s | `Riutta raapii köliä!` / `The reef scrapes your keel!` | Deep keel scrapes a shallow coral reef (`Pages.Sail`) |
| `FactionSunk faction coins` | `faction-sunk` | Icon | Faction-coloured Ship + Red X (`text-rose-400`) + Coin `+coins` | 1.4 s | `Merirosvo/Sinitakki/Punatakki upposi! +<c> kolikkoa` / `Pirate/BlueCoat/RedCoat sunk! +<c> coins` | Patrol ship sunk by cannon fire (`Pages.Sail`) |
| `PeacefulSunk coins` | `peaceful-sunk` | Icon | White-sail Ship + Red X (`text-rose-400`) + Red Coin `-coins` | 1.6 s | `Rauhallinen laiva upposi. -<c> kolikkoa.` / `Peaceful ship sunk. -<c> coins.` | Peaceful merchant ship sunk (`Pages.Sail`) |
| `FactionBoarding faction coins` | `faction-boarding` | Icon | Faction-coloured Crossed Swords + Coin `+coins` | 1.4 s | `Merirosvot/Sinitakit/Punatakit kimppuun! +<c> kolikkoa` / `Pirates/BlueCoats/RedCoats boarded! +<c> coins` | Patrol ship boards player boat (`Pages.Sail`) |
| `HarbourSmashed` | `harbour-smashed` | Icon | Broken Pier (`text-rose-400`) + Red X (`text-rose-400`) | 1.8 s | `Laituri hajosi! Sinne ei voi enää kiinnittyä.` / `The pier is smashed! No docking there now.` | Harbour pier destroyed by fire or ramming (`Pages.Sail`) |
| `GhostShipAppeared` | `ghost-ship-appeared` | Icon | Ghost (`text-cyan-300`) + Alert Circle (`text-cyan-300`) | 2.0 s | `Aavelaiva nousee sumusta!` / `The Ghost Ship rises from the mist!` | Stormy weather spawns the spectral ghost ship (`Pages.Sail`) |
| `GhostShipBanished` | `ghost-ship-banished` | Icon | Ghost (`text-cyan-300`) + Check (`text-emerald-400`) | 2.5 s | `Aavelaiva karkotettu!` / `Ghost Ship banished!` | Ghost ship banished by cannon hit (`Pages.Sail`) |
| `Shipwrecked` | `shipwrecked` | Icon | Damaged Ship (`text-rose-400`) + Red X (`text-rose-400`) | 2.0 s | `Haaksirikko!` / `Shipwrecked!` | Boat hull drops to 0 (`Pages.Sail`) |
| `BandLanded faction` | `band-landed` | Icon | Faction Crossed Swords + Footprints + Alert Circle (`text-rose-400`) | 2.2 s | `…rantautuvat! Juokse!` / `…landing! Run!` | Hostile patrol lands an island chase band (`Pages.Sail`) |
| `PartyCaught coins` | `party-caught` | Icon | Crew Users (`text-amber-300`) + Red X (`text-rose-400`) + optional Red Coin `-coins` (`> 0`) | 2.2 s | `Maihinnousuryhmä kiinni!` *(with `-<c> kolikkoa` if > 0)* / `Land party caught!` *(with `-<c> coins`)* | Pirate band catches the ashore land party (`Pages.Sail`) |
| `StandardSeized faction` | `standard-seized` | Icon | Faction Flag + Arrow Right + Citadel (`text-brand-yellow`) | 2.0 s | `…lippu/vaakuna vallattu! Suuntaa kotisatamaan!` / `Seized the …! Head for home port!` | Regalia standard recovered from sea or citadel (`Pages.Sail`) |
| `StandardDropped faction` | `standard-dropped` | Icon | Faction Flag + Arrow Down (`text-sky-300`) | 1.8 s | `…putosi aaltoihin!` / `…lost at sea!` | Carried regalia standard lost on wreck (`Pages.Sail`) |
| `StandardRepatriated faction` | `standard-repatriated` | Icon | Faction Flag + Citadel (`text-brand-yellow`) + Check (`text-emerald-400`) | 2.5 s | `…kotiutettu!` / `…repatriated!` | Carried regalia standard returned to home citadel (`Pages.Sail`) |
| `PlotBusy` | `plot-busy` | Icon | Brick & Hammer (`text-amber-300`) + Lock (`text-amber-300`) | 2.2 s | `Toinen pelaaja rakentaa tällä tontilla` / `Other player is building on this plot` | Hot-seat player tries to open a plot the other player is already editing (`Main`) |
| `NowHosting roomId` | `now-hosting` | Icon | Crown (`text-brand-yellow`) + Check (`text-emerald-400`) | 3.0 s | `Olet nyt huoneen <code> isäntä` / `You are now hosting room <code>` | This page took the room over after its host was lost (`connection.change = BecameHost`, `Pages.Sail.setConnection`) |
| `NewHost name` | `new-host` | Icon | Crown (`text-sky-300`) + Repeat (`text-white/80`) | 3.0 s | `<name> on nyt isäntä` / `<name> is now hosting` | Another crewmate took the room over (`HostChanged`, `Pages.Sail.setConnection`) |
| `RejoinedCrew name` | `rejoined-crew` | Icon | Log In (`text-emerald-400`) + Crew Users (`text-amber-300`) | 3.0 s | `<name> on nyt isäntä — palasit miehistöön.` / `<name> is hosting now — you rejoined the crew.` | A reloaded host found its room taken over and rejoined in its seat (`RejoinedAsPlayer`, `Pages.Sail.setConnection`) |
| `ResumedVoyage` | `resumed-voyage` | Icon + Text | Compass (`text-brand-yellow`) + localized text | 4.0 s | `Jatketaan purjehdusta siitä, mihin jäätiin` / `Resuming your voyage where it stopped` | Voyage auto-resumed from crash-recovery snapshot (`Main`) |
| `GraphicsRestoring` | `graphics-restoring` | Icon + Text | Refresh CW (`text-amber-300`) + localized text | Persistent while lost | `Grafiikkaa palautetaan…` / `Restoring graphics…` | WebGL context lost and restoring (`Pages.Sail`) |
| `GraphicsFailed` | `graphics-failed` | Icon + Text | Alert Triangle (`text-rose-400`) + localized text | Persistent | `Grafiikkaa ei voitu palauttaa` / `Graphics could not be restored` | WebGL context recovery exhausted retries (`Pages.Sail`) |
| `NetworkError err` | `network-error` | Icon + Text | Wifi Off (`text-rose-400`) + error string | 4.0 s | `<raw error string>` | Multiplayer signaling / room runtime error (`Main`) |

> Change-of-host toasts replace the info notices of the shared connection banner (`Game.MultiplayerUI.viewConnectionBanner`), which the sail page renders with `change = NoChange`. The banner itself stays textual (see section 2) because its states are actionable.

### Sizing: toasts follow the view, not the window

Toasts scale with the game view they sit in, so they stay legible on a 1080p desktop and keep today's size on a phone in landscape. The shared utilities come from `brick-frame-ui/game.css` through `Game.HudScale` (`vendor/brick-studio/packages/brick-frame-game`):

| Class | Where | Size |
|---|---|---|
| `hud-scope` | `Sails.HUD.viewHud` root (`absolute inset-0`, `data-testid="hud-overlay"`) | `container-type: size`: the box the others measure. Each split-screen half has its own HUD root, so each sizes its own toasts. |
| `hud-toast-text` | The toast pill (`hud-toast`) | `clamp(1.125rem, 0.5rem + 2cqmin, 2.25rem)`: 18 px on an 844×390 phone, about 30 px at 1920×1080, at most 36 px. |
| `hud-icon` | Every toast icon (`HudScale.icon`, an SVG class: `Html.Attributes.class` does not reach SVG) | `1.25em` square, so it follows the pill's text (about 37 px at 1080p). |
| `hud-notice-text` | The room connection banner (section 2, shared `Game.MultiplayerUI`) | `clamp(0.75rem, 0.35rem + 1.1cqmin, 1.125rem)`; its controller glyphs are `XboxHints.badgeScaled`. The banner sits outside a HUD root, so it measures the small viewport (`svmin`), the whole online view. |

The pill's padding and gaps are in `em` (`px-[0.9em] py-[0.3em] gap-[0.4em]`), its numbers `text-[0.9em]` and the text of text-mode toasts `text-[0.8em]`, so the whole badge grows with its text. `main.css` scans `vendor/brick-studio/packages/brick-frame-game/src` (`@source`) so Tailwind emits these utilities.

> Faction colour coding in iconized toasts: `Pirates` (`text-amber-300`), `BlueCoats` (`text-sky-400`), `RedCoats` (`text-rose-400`).

---

## 2. Builder, Shipyard & Modal Notifications (Kept Textual)

These notifications stay textual because they provide specific validation reasons, limits, or corrective actions:

| Surface | Triggers / Message Keys | Module |
|---|---|---|
| **Builder banner** (`builder-notice`) | Added part (`➕ Lisätty`), gamepad step size (`Askel`), locked hull/foundation/colour guards (`keepBaseText`, `keepBaseColours`, `keepFoundationText`), plot coin budget/bounds (`budgetExceededText`, `plotBlockedText`), build history restore (`buildHistoryRestored`), QR scan results (`qrScanOpened`, `qrCameraFailed`, wrong-app/invalid QR errors) | [`Pages.Build`](../src/Pages/Build.elm) |
| **Builder paste field** (`pasteError`) | Empty/denied/unavailable clipboard (`clipboardEmpty`, `clipboardDenied`, `clipboardUnavailable`), invalid build data, plot budget exceeded | [`Pages.Build`](../src/Pages/Build.elm), [`Sails.Ingest`](../src/Sails/Ingest.elm) |
| **Builder Share dialog** | Build link copied (`shareCopied`), link too large for QR (`qrTooLarge`) | [`Pages.Build`](../src/Pages/Build.elm) |
| **Shipyard alerts** (`role="alert"`) | Ship load/ingest failures (`shipLoadError`), invalid room QR (`qrScanNotARoom`), multiplayer runtime errors (`MultiplayerError`) | [`Pages.Shipyard`](../src/Pages/Shipyard.elm), [`Main`](../src/Main.elm) |
| **Shipyard live region** (`aria-live="polite"`) | All ship bricks loaded (`bricksReadyLabel`) | [`Pages.Shipyard`](../src/Pages/Shipyard.elm) |
| **Room connection banner** (`role="status"`, `aria-live="polite"`) | Host lost with a `m:ss` countdown to its deadline plus **Continue solo** (leaves the room, keeps sailing) and **Leave room** (back to the boats) buttons (`connectionHostLost`, `continueSolo`, `leaveRoom`); room reconnecting (`connectionReconnecting`); taking the room over (`connectionMigrating`), again with **Continue solo** and **Leave room**, so a player need not wait out the takeover. Rendered by the shared `Game.MultiplayerUI.viewConnectionBannerWithHints` with `Sails.I18n.connectionLabels`; with a controller connected it shows the Start (Continue solo) and View (Leave room) glyphs, the buttons `Pages.Sail.connectionPadAction` maps | [`Pages.Sail`](../src/Pages/Sail.elm) |
| **Lobby roster dropped seat** (`roster-seat-dropped`) | A crewmate who dropped out, greyed with `· yhdistää uudelleen…` / `· reconnecting…` (`seatReconnecting`) while the room keeps its seat | [`Pages.Sail`](../src/Pages/Sail.elm) |
| **Shipwreck outcome overlay** | Full-screen dialog (`shipwrecked` + `shipwreckedText`) with restart & exit actions | [`Sails.HUD`](../src/Sails/HUD.elm) |
