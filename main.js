import './main.css'
import { zipSync, strToU8 } from 'fflate'
import { bootGame } from './vendor/packages/brick-frame-game/runtime/game-boot.js'
import { readLanguage } from './vendor/packages/brick-frame-game/runtime/language.js'
import { initGameThumbnails } from './thumbnails.js'
import { createAudioEngine } from './audio.js'
import { initVoyageFlag } from './voyage-flag.js'
import { initWebglRelease } from './webgl-release.js'
import { installBufferCache } from './webgl-buffer-cache.js'
import { initCrashGuard } from './crash-guard.js'
import { createVoyageSnapshotStore } from './voyage-snapshot.js'
import { initWebglRecovery } from './webgl-recovery.js'
import { createNotice } from './notice.js'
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
const crashGuard = await initCrashGuard()
const safeMode = crashGuard.safeMode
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
installBufferCache(globalThis, safeMode ? { idleSweeps: 2 } : {})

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
    audioEngine = createAudioEngine(muted, { lowMemory: safeMode, musicMuted: savedMusicMuted })
    return audioEngine
  },
  playerPrefix: 'Sailor ',
  // Phones always steer by tilt (there is no toggle); the on-screen buttons
  // are only the fallback when the sensor is missing or permission is
  // refused. The iOS permission prompt runs on the first tap anywhere.
  tiltSteer: { storageKey: 'sails.steerMode', forceOnPhones: true },
})

// A voyage in progress is flagged in sessionStorage (`Ports.voyageInProgress`),
// so a load after the browser killed the tab mid-voyage is logged once.
initVoyageFlag(ports)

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

// Keys held when the window loses focus send their key-up elsewhere: the
// voyage lets go of its held controls on the blur (`Ports.windowBlurred`).
window.addEventListener('blur', () => ports?.windowBlurred?.send(null))

ports?.storeLanguage?.subscribe((lang) => {
  document.documentElement.lang = lang
})
// Part pictures for the ship editor's dock (`Pages.Build`) and pictures of
// whole hulls and saved builds, from the same catalog the game loads its parts
// from. The hull pictures do not wait behind the dock's part pictures
// (see thumbnails.js).
initGameThumbnails(ports,import.meta.env.VITE_LDRAW_BASE || 'https://catalog.palikkaharrastajat.fi/raw')

ports?.setMusicMuted?.subscribe((muted) => {
  const next = Boolean(muted)
  audioEngine?.setMusicMuted?.(next)
  try {
    window.localStorage.setItem(MUSIC_MUTED_KEY, next ? '1' : '0')
  } catch {
    // Not saved; the setting holds for this visit.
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
  savedGames.save(json)
})
ports?.deleteSavedGame?.subscribe(() => savedGames.clear())
setTimeout(() => ports?.savedGameLoaded?.send(savedGames.load() ?? ''), 0)
ports?.saveVoyageSnapshot?.subscribe((json) => {
  voyageSnapshots.save(String(json ?? ''))
})
ports?.clearVoyageSnapshot?.subscribe(() => voyageSnapshots.clear())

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

// The ship editor's paste button: read a shared build (a link or LDraw text)
// from the clipboard. The browser may refuse (no permission, no API, an
// insecure page); the editor then says so and the text field still works.
ports?.readClipboard?.subscribe(async () => {
  if (!navigator.clipboard?.readText) {
    ports?.clipboardReadFailed?.send('unsupported')
    return
  }
  try {
    const text = await navigator.clipboard.readText()
    ports?.clipboardRead?.send(String(text ?? ''))
  } catch (err) {
    ports?.clipboardReadFailed?.send(err?.name === 'NotAllowedError' ? 'denied' : 'failed')
  }
})

// The share dialog's BrickLink Studio download: a .io archive holding the
// build as model.ldr (the same archive Brick Play downloads).
ports?.downloadStudioIo?.subscribe(({ filename, ldrText }) => {
  const zipData = zipSync({ 'model.ldr': strToU8(String(ldrText ?? '')) })
  const blob = new Blob([zipData], { type: 'application/octet-stream' })
  const url = URL.createObjectURL(blob)
  const link = document.createElement('a')
  link.href = url
  link.download = filename || 'ship.io'
  document.body.appendChild(link)
  link.click()
  link.remove()
  setTimeout(() => URL.revokeObjectURL(url), 0)
})

// Escape closes the camera's QR scanner (the shared runtime's overlay has its
// own close button and backdrop, but no key). It is caught before the editor's
// own Escape, which would otherwise also close the dialog under the scanner.
window.addEventListener(
  'keydown',
  (event) => {
    if (event.key !== 'Escape') return
    const scanner = document.getElementById('brick-qr-scanner-modal')
    if (scanner && scanner.style.display !== 'none') {
      event.stopImmediatePropagation()
      event.preventDefault()
      qrScanner?.close()
    }
  },
  true,
)
