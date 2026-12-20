import './main.css'
import { bootGame } from './vendor/packages/brick-frame-game/runtime/game-boot.js'
import { readLanguage } from './vendor/packages/brick-frame-game/runtime/language.js'
import { initGameThumbnails } from './vendor/packages/brick-frame-game/runtime/thumbnails.js'
import { createAudioEngine } from './audio.js'
import { initVoyageFlag } from './voyage-flag.js'
import { initWebglRelease } from './vendor/packages/brick-frame-viewport/runtime/webgl-release.js'
import { installBufferCache } from './vendor/packages/brick-frame-viewport/runtime/webgl-buffer-cache.js'
import { initCrashGuard } from './vendor/packages/brick-frame-game/runtime/crash-guard.js'
import {
  bufferCacheOptionsFor,
  clearLegacyQualityTier,
  detectInitialQuality,
  initQualityMonitor,
  readQualityMode,
} from './vendor/packages/brick-frame-game/runtime/quality-monitor.js'
import { createVoyageSnapshotStore } from './vendor/packages/brick-frame-game/runtime/snapshot-store.js'
import { setupBuilderShare } from './vendor/packages/brick-frame-game/runtime/builder-share.js'
import { initFocusTrap } from './vendor/packages/brick-frame-game/runtime/focus-trap.js'
import { initWebglRecovery } from './vendor/packages/brick-frame-viewport/runtime/webgl-recovery.js'
import { createNotice } from './vendor/packages/brick-frame-game/runtime/notice.js'
import { Elm } from './src/Main.elm'

// The page language follows the game's (Finnish unless a ?lang= link or a
// saved choice says English), so the rotate hint in index.html shows only the
// player's language. The game's FI / EN switch saves its choice through
// `storeLanguage`; the page follows it there too.
document.documentElement.lang = readLanguage()

// The boot guard (crash-guard.js): when the previous page did not end
// normally (iOS killed it, most likely for memory, and reloaded it), this
// load starts in safe mode: the 3D canvas at a lower resolution
// (`Ports.safeModeChanged`), undrawn meshes freed sooner and no music. One
// load only; the next normal start is back to full detail.
const crashGuard = await initCrashGuard({
  storageKey: 'palikkakehys.sails.session',
  channelName: 'palikkakehys.sails.guard',
  logPrefix: '[brick-sails]',
})
const safeMode = crashGuard.safeMode
const QUALITY_MODE_STORAGE_KEY = 'palikkakehys.sails.qualityMode'
clearLegacyQualityTier({ storageKey: 'palikkakehys.sails.qualityTier' })
const initialQualityMode = readQualityMode({ storageKey: QUALITY_MODE_STORAGE_KEY })
const initialQuality = detectInitialQuality({ modeStorageKey: QUALITY_MODE_STORAGE_KEY, safeMode })
const notice = createNotice()

// Phones play in landscape. On the first touch, ask for fullscreen and lock the
// screen to landscape where the browser allows it (fullscreen and a user gesture
// are needed on some browsers; iOS has no lock). Where the lock is not possible,
// the rotate hint in index.html and main.css covers the portrait phone.
if (window.matchMedia?.('(pointer: coarse)').matches) {
  window.addEventListener(
    'pointerdown',
    async () => {
      try {
        if (document.fullscreenEnabled && !document.fullscreenElement) {
          await document.documentElement.requestFullscreen()
        }
      } catch {
        // Fullscreen refused: the orientation lock may still work.
      }
      try {
        await screen.orientation?.lock?.('landscape')
      } catch {
        // Not supported or refused: the rotate hint takes over.
      }
    },
    { once: true, capture: true, passive: true },
  )
}

// Elm's WebGL keeps every mesh's GPU buffers for as long as the mesh lives,
// and the game keeps its meshes for the whole voyage. The build swaps in a
// cache that frees the buffers of meshes left undrawn (webgl-buffer-cache.js,
// webgl-kernel-patch.mjs); it has to be in place before the first canvas.
installBufferCache(globalThis, bufferCacheOptionsFor(initialQuality))

// The music's mute (the HUD's music button), saved per viewer like the
// effects mute (the shared runtime's `audioMuted` key). Blocked storage means
// the music plays. It is read here for the audio engine, and handed to Elm
// after start-up (`Ports.musicMutedLoaded`).
const MUSIC_MUTED_KEY = 'palikkakehys.sails.musicMuted'
function readMusicMuted() {
  try {
    return window.localStorage.getItem(MUSIC_MUTED_KEY) === '1'
  } catch {
    return false
  }
}
const savedMusicMuted = readMusicMuted()
let audioEngine = null

// A build link in the page URL (`#b/...` or `#model=...`) is loaded as the
// player's own ship; without one the four built-in boats are offered.
const { ports, qrScanner } = bootGame({
  elm: Elm.Main,
  env: import.meta.env,
  storagePrefix: 'sails',
  createAudioEngine: (muted) => {
    audioEngine = createAudioEngine(muted, { lowMemory: safeMode || initialQuality === 'low', musicMuted: savedMusicMuted })
    return audioEngine
  },
  playerPrefix: 'Sailor ',
  // Phones always steer by tilt (there is no toggle); the on-screen buttons
  // are only the fallback when the sensor is missing or permission is
  // refused. The iOS permission prompt runs on the first tap anywhere.
  tiltSteer: { storageKey: 'sails.steerMode', forceOnPhones: true },
  // Rooms outlive a host's reload or dropped network: a dropped crewmate gets
  // its seat back, and a lost host's room passes to the first crewmate
  // (`docs/multiplayer-resilience.md` in brick-frame-game).
  multiplayer: { resilient: true },
})

// A voyage in progress is flagged in sessionStorage (`Ports.voyageInProgress`),
// so a load after the browser killed the tab mid-voyage is logged once.
initVoyageFlag(ports)
initQualityMonitor(ports, {
  modeStorageKey: QUALITY_MODE_STORAGE_KEY,
  safeMode,
  initialMode: initialQualityMode,
  initialTier: initialQuality,
  onLowMemory: (low) => audioEngine?.setLowMemory?.(low),
})

// Elm's WebGL never frees the context of a canvas it drops (the shipyard
// preview when a voyage starts, the sail view when it ends): release them,
// so repeated voyages do not pile up live contexts (webgl-release.js).
initWebglRelease()

// The sail canvas handles a lost WebGL context itself (`Pages.Sail`: the
// voyage waits, a toast says the graphics are being restored, and a restored
// context gets a fresh canvas). The shipyard preview and the ship editor
// cannot: their lost context is recovered by a reload, at most twice in five
// minutes (webgl-recovery.js). These only log it, for crash reports. The
// events do not bubble, hence the capture phase.
initWebglRecovery({ guard: crashGuard, notice })
window.addEventListener('webglcontextlost', () => console.warn('[brick-sails] WebGL context lost'), true)
window.addEventListener('webglcontextrestored', () => console.warn('[brick-sails] WebGL context restored'), true)

// If elm-explorations/webgl cannot obtain a WebGL context (e.g. iOS GPU
// process refuses getContext on a fresh generation), it mounts a <div>
// instead of a <canvas> while keeping the attributes; surface a reload notice
// rather than leaving a dead viewport behind a responsive UI.
if (typeof MutationObserver !== 'undefined' && document.body) {
  const showFallbackNotice = () => {
    const isEn = document.documentElement.lang?.startsWith('en')
    notice.show(
      isEn ? 'The graphics were lost. Reload the game.' : 'Grafiikka katosi. Lataa peli uudelleen.',
      { label: isEn ? 'Reload' : 'Lataa uudelleen', onClick: () => window.location.reload() },
    )
  }
  const fallbackObserver = new MutationObserver(() => {
    if (document.querySelector('div[data-webgl-recovery="self"]')) {
      showFallbackNotice()
    }
  })
  fallbackObserver.observe(document.body, { childList: true, subtree: true })
}

// Keys held when the window loses focus send their key-up elsewhere: the
// voyage lets go of its held controls on the blur (`Ports.windowBlurred`).
window.addEventListener('blur', () => ports?.windowBlurred?.send(null))

// iOS Safari can retain a vertical scroll offset after rotating to landscape
// or collapsing the URL bar; reset it so the viewport stays pinned.
const resetScrollOffset = () => {
  if (window.scrollY !== 0 || window.scrollX !== 0) {
    window.scrollTo(0, 0)
  }
}
window.addEventListener('orientationchange', resetScrollOffset, { passive: true })
window.visualViewport?.addEventListener('resize', resetScrollOffset, { passive: true })

ports?.storeLanguage?.subscribe((lang) => {
  try {
    document.documentElement.lang = lang
  } catch (err) {
    console.warn('[brick-sails] storeLanguage failed', err)
  }
})
// Part pictures for the ship editor's dock (`Pages.Build`) and pictures of
// whole hulls and saved builds, from the same catalog the game loads its parts
// from. The hull pictures do not wait behind the dock's part pictures
// (see thumbnails.js).
initGameThumbnails(ports,import.meta.env.VITE_LDRAW_BASE || 'https://catalog.palikkaharrastajat.fi/raw')

ports?.setMusicMuted?.subscribe((muted) => {
  try {
    const next = Boolean(muted)
    audioEngine?.setMusicMuted?.(next)
    try {
      window.localStorage.setItem(MUSIC_MUTED_KEY, next ? '1' : '0')
    } catch {
      // Not saved; the setting holds for this visit.
    }
  } catch (err) {
    console.warn('[brick-sails] setMusicMuted failed', err)
  }
})
setTimeout(() => ports?.musicMutedLoaded?.send(savedMusicMuted), 0)

// The ship editor's build history (`Game.BuildHistory`): saved on every change,
// handed back to Elm at start-up. Storage may be blocked (private mode, full
// quota); the game then simply has no saved builds.
const BUILD_HISTORY_KEY = 'palikkakehys.sails.buildHistory'
ports?.saveBuildHistory?.subscribe((json) => {
  try {
    window.localStorage.setItem(BUILD_HISTORY_KEY, String(json ?? ''))
  } catch {
    // Not saved; the build stays in memory.
  }
})
let savedBuildHistory = ''
try {
  savedBuildHistory = window.localStorage.getItem(BUILD_HISTORY_KEY) || ''
} catch {
  savedBuildHistory = ''
}
// After the app's first subscriptions are in place.
setTimeout(() => ports?.buildHistoryLoaded?.send(savedBuildHistory), 0)

// The building editor's history: kept apart from the ship builds under its own key.
const PLOT_HISTORY_KEY = 'palikkakehys.sails.plotHistory'
ports?.savePlotHistory?.subscribe((json) => {
  try {
    window.localStorage.setItem(PLOT_HISTORY_KEY, String(json ?? ''))
  } catch {
    // Not saved; the building stays in memory.
  }
})
let savedPlotHistory = ''
try {
  savedPlotHistory = window.localStorage.getItem(PLOT_HISTORY_KEY) || ''
} catch {
  savedPlotHistory = ''
}
setTimeout(() => ports?.plotHistoryLoaded?.send(savedPlotHistory), 0)

// The shipyard's sea setting (`Sails.Difficulty`: how many other ships, and
// whether they are hostile), saved on every change and handed back at
// start-up. Blocked storage leaves the default, the full hostile fleet.
const DIFFICULTY_KEY = 'palikkakehys.sails.difficulty'
ports?.saveDifficulty?.subscribe((value) => {
  try {
    window.localStorage.setItem(DIFFICULTY_KEY, String(value ?? ''))
  } catch {
    // Not saved; the setting holds for this visit.
  }
})
let savedDifficulty = ''
try {
  savedDifficulty = window.localStorage.getItem(DIFFICULTY_KEY) || ''
} catch {
  savedDifficulty = ''
}
setTimeout(() => ports?.difficultyLoaded?.send(savedDifficulty), 0)

// The voyage snapshot (`Sails.VoyageSnapshot` JSON, saved by Elm while a voyage
// races and cleared when it ends normally): after a crash, this load hands it
// back to Elm, which resumes it only when the same course is started
// (`Ports.voyageSnapshotFound`). The default storage is localStorage.
const voyageSnapshots = createVoyageSnapshotStore()

// The saved game (Save game): kept until the player deletes it or the voyage
// ends, so it never expires.
const savedGames = createVoyageSnapshotStore({ key: 'palikkakehys.sails.savedGame', maxAgeMs: Infinity })
ports?.saveSavedGame?.subscribe((json) => {
  try {
    savedGames.save(json)
  } catch (err) {
    console.warn('[brick-sails] saveSavedGame failed', err)
  }
})
ports?.deleteSavedGame?.subscribe(() => {
  try {
    savedGames.clear()
  } catch (err) {
    console.warn('[brick-sails] deleteSavedGame failed', err)
  }
})
setTimeout(() => ports?.savedGameLoaded?.send(savedGames.load() ?? ''), 0)
ports?.saveVoyageSnapshot?.subscribe((json) => {
  try {
    voyageSnapshots.save(String(json ?? ''))
  } catch (err) {
    console.warn('[brick-sails] saveVoyageSnapshot failed', err)
  }
})
ports?.clearVoyageSnapshot?.subscribe(() => {
  try {
    voyageSnapshots.clear()
  } catch (err) {
    console.warn('[brick-sails] clearVoyageSnapshot failed', err)
  }
})

// Watchdog for Elm's Browser.AnimationManager (`Tick`): if an active voyage is
// visible, audio ticks were arriving, and they stop for > 3 s while rAF itself
// is still alive, surface a reload notice instead of a frozen viewport.
let voyageActive = false
let lastAudioTick = 0
let stallNotified = false
ports?.voyageInProgress?.subscribe((inProgress) => {
  voyageActive = Boolean(inProgress)
  if (!voyageActive) lastAudioTick = 0
})
ports?.updateAudioState?.subscribe(() => {
  const now = performance.now()
  lastAudioTick = now
  window.__brickSailsLastTick = now
})
document.addEventListener('visibilitychange', () => {
  if (document.visibilityState !== 'visible') lastAudioTick = 0
})
setInterval(() => {
  if (stallNotified || !voyageActive || document.visibilityState !== 'visible') return
  if (lastAudioTick <= 0 || performance.now() - lastAudioTick <= 3000) return
  requestAnimationFrame(() => {
    if (stallNotified || !voyageActive || document.visibilityState !== 'visible') return
    if (lastAudioTick <= 0 || performance.now() - lastAudioTick <= 3000) return
    stallNotified = true
    console.warn('[brick-sails] Animation loop stalled; offering reload')
    const isEn = document.documentElement.lang?.startsWith('en')
    notice.show(
      isEn ? 'The game froze. Reload to continue.' : 'Peli pysähtyi. Lataa uudelleen jatkaaksesi.',
      { label: isEn ? 'Reload' : 'Lataa uudelleen', onClick: () => window.location.reload() },
    )
  })
}, 1000)

if (safeMode) {
  setTimeout(() => ports?.safeModeChanged?.send(true), 0)
  setTimeout(() => {
    const snapshot = voyageSnapshots.load()
    if (typeof snapshot === 'string') ports?.voyageSnapshotFound?.send(snapshot)
  }, 0)
  notice.show(
    document.documentElement.lang.startsWith('en')
      ? 'The game restarted after a crash: lighter graphics for now.'
      : 'Peli käynnistyi uudelleen kaatumisen jälkeen: kevyempi grafiikka tällä kertaa.',
  )
}

setupBuilderShare(ports, { defaultIoFilename: 'ship.io', qrScanner })
initFocusTrap()
