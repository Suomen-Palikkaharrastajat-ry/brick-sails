/**
 * Brick Sails Web Audio engine: pre-rendered seamless .ogg/.m4a sea-shanty
 * music loops and layered SFX buffers (Aarrekartta architecture), paired with
 * gusty, non-fatiguing event-driven sea/wind/hull ambience (`audio-ambience.js`).
 *
 * - Music: `MUSIC_TRACKS` (`public/audio/music-sails-*.{ogg,m4a}`), looping
 *   gaplessly (`AudioBufferSourceNode.loop = true`) with smooth crossfades.
 *   Only one decoded music track stays in memory (two briefly during a
 *   crossfade); once faded out, its nodes and buffer reference are dropped.
 *   Skipped in crash-guard `lowMemory` mode and silenced independently by
 *   `musicMuted`.
 * - One-shot SFX (`playSfx`): plays rich pre-rendered stereo buffers from
 *   `public/audio/sfx-*.{ogg,m4a}` through a bounded `VoicePool` (2 nodes per
 *   hit, with subtle pitch/gain variation), falling back cleanly to lightweight
 *   procedural voices while a buffer is still fetching or offline.
 * - Ambience (`updateContinuous`): no constant wind or sea hiss; telemetry
 *   schedules organic gusts, wave swells, hull creaks, and distant gulls.
 * - Nothing is created before the first user gesture (`unlock()`); iOS
 *   `'interrupted'` and `'suspended'` contexts are resumed automatically; the
 *   context suspends when the tab is hidden.
 */

import {
  BaseAudioEngine,
  VoicePool,
  attachUiClickSfx,
  attachVisibilitySuspend,
  createPinkNoiseBuffer,
  isDocumentHidden,
} from './vendor/packages/brick-frame-game/runtime/audio-engine.js'
import {
  MUSIC_TRACKS,
  defaultAudioBaseUrl,
  midiToHz,
  nextTrackIndex,
  selectAudioExt,
  startTrackIndexForSeed,
} from './audio-music.js'
import { initialAmbience, planAmbience } from './audio-ambience.js'

export { MUSIC_TRACKS, selectAudioExt }

/** Level of the effects bus and of the music bus (under the master gain). */
export const SFX_LEVEL = 0.9
export const MUSIC_LEVEL = 0.36
export const MUSIC_FADE = 0.8

/** Seconds of silence after which sailing rotates to the next shanty track. */
const MUSIC_ROTATE_AFTER = 6

export const SFX_LIMITS = {
  maxVoices: 14,
  perKind: {
    cannon: 3,
    enemyCannon: 2,
    splash: 3,
    hitShip: 3,
    hitDock: 2,
    hitBuilding: 2,
    sunk: 2,
    collapse: 2,
    hullHit: 2,
    wrecked: 1,
    bump: 2,
    coins: 2,
    debrisCollected: 2,
    bell: 2,
    finish: 1,
    horn: 1,
    anchorDrop: 1,
    anchorWeigh: 1,
    thunder: 1,
    ghostAppear: 1,
    ghostBanish: 1,
    click: 2,
    gull: 1,
    gust: 2,
    swell: 2,
    creak: 1,
  },
  minInterval: {
    cannon: 0.06,
    enemyCannon: 0.15,
    splash: 0.07,
    hitShip: 0.05,
    hitDock: 0.05,
    hitBuilding: 0.05,
    hullHit: 0.08,
    bump: 0.2,
    coins: 0.08,
    debrisCollected: 0.1,
    click: 0.05,
    thunder: 0.5,
    gull: 4,
  },
}

/** Pre-rendered audio file id in `public/audio/` for each sound kind. */
export const SFX_FILES = {
  cannon: 'sfx-cannon',
  enemyCannon: 'sfx-enemy-cannon',
  splash: 'sfx-splash',
  hitShip: 'sfx-hit-ship',
  hitDock: 'sfx-hit-dock',
  hitBuilding: 'sfx-hit-building',
  sunk: 'sfx-sunk',
  collapse: 'sfx-collapse',
  hullHit: 'sfx-hull-hit',
  wrecked: 'sfx-wrecked',
  bump: 'sfx-bump',
  coins: 'sfx-coins',
  debrisCollected: 'sfx-debris-collected',
  bell: 'sfx-bell',
  finish: 'sfx-finish',
  horn: 'sfx-horn',
  anchorDrop: 'sfx-anchor-drop',
  anchorWeigh: 'sfx-anchor-weigh',
  thunder: 'sfx-thunder',
  ghostAppear: 'sfx-ghost-appear',
  ghostBanish: 'sfx-ghost-banish',
  click: 'sfx-click',
  gull: 'sfx-gull',
}

export const SFX_EXTRA_FILES = ['sfx-coins-big']

const PITCH_SPREAD = {
  splash: 0.07,
  hitShip: 0.07,
  hitDock: 0.06,
  hitBuilding: 0.06,
  hullHit: 0.06,
  bump: 0.06,
  debrisCollected: 0.04,
  click: 0.03,
  gull: 0.08,
}

const ALIASES = {
  checkpoint: 'coins',
  treasure: 'coins',
  coin: 'coins',
  destroy: 'collapse',
}

/**
 * The one-shot sound a `playSfx` event asks for, as `{ kind, strength,
 * count }`, or `null` for an unknown one. Pure; exported for the tests.
 */
export function resolveSound(event) {
  const type = typeof event === 'string' ? event : event?.type
  if (typeof type !== 'string') return null
  const rawStrength = typeof event === 'object' && typeof event?.strength === 'number' ? event.strength : 1
  const strength = Math.max(0.1, Math.min(1.5, rawStrength))
  const rawCount = typeof event === 'object' && typeof event?.count === 'number' ? event.count : 1
  const count = Math.max(1, Math.min(100, Math.round(rawCount)))
  let kind = ALIASES[type] ?? type
  if (type === 'impact') kind = strength >= 0.95 ? 'hitShip' : 'hullHit'
  if (!(kind in SOUNDS)) return null
  return { kind, strength, count }
}

export function sfxFileForSound(sound) {
  if (sound.kind === 'coins' && sound.count >= 20) return 'sfx-coins-big'
  return SFX_FILES[sound.kind] ?? null
}

/**
 * Random spread of one cannon shot so broadsides never sound mechanical:
 * `pitch` (+/- 7%), `level` (+/- 12%), `tail` (+/- 15%). Pure; exported.
 */
export function shotVariation(random = Math.random) {
  const spread = (pct) => 1 + (random() * 2 - 1) * pct
  return { pitch: spread(0.07), level: spread(0.12), tail: spread(0.15) }
}

const vary = (x, pct = 0.06) => x * (1 + (Math.random() * 2 - 1) * pct)

function makeWhiteNoise(ctx, seconds = 1) {
  const len = Math.max(1, Math.floor(ctx.sampleRate * seconds))
  const buf = ctx.createBuffer(1, len, ctx.sampleRate)
  const data = buf.getChannelData(0)
  for (let i = 0; i < len; i++) data[i] = Math.random() * 2 - 1
  return buf
}

/* ── Lightweight procedural primitives (ambience + offline SFX fallback) ── */

function envGain(v, t, peak, attack, decay) {
  const g = v.node(v.ctx.createGain())
  const p = Math.max(0.0002, peak)
  g.gain.setValueAtTime(0.0001, t)
  g.gain.exponentialRampToValueAtTime(p, t + Math.max(0.001, attack))
  g.gain.exponentialRampToValueAtTime(0.0001, t + Math.max(0.001, attack) + Math.max(0.01, decay))
  return g
}

function tone(v, { type = 'sine', f, f2, t, attack = 0.004, decay = 0.2, peak = 0.2, glide, dest = v.out }) {
  const osc = v.source(v.ctx.createOscillator())
  osc.type = type
  osc.frequency.setValueAtTime(f, t)
  if (f2) osc.frequency.exponentialRampToValueAtTime(f2, t + (glide ?? attack + decay))
  const g = envGain(v, t, peak, attack, decay)
  osc.connect(g)
  g.connect(dest)
  osc.start(t)
  osc.stop(t + attack + decay + 0.03)
  return osc
}

function noise(v, { buffer, t, dur, type = 'lowpass', f, f2, Q, peak = 0.2, attack = 0.003, dest = v.out }) {
  const buf = buffer ?? v.white
  const src = v.source(v.ctx.createBufferSource())
  src.buffer = buf
  const filter = v.node(v.ctx.createBiquadFilter())
  filter.type = type
  filter.frequency.setValueAtTime(f, t)
  if (f2) filter.frequency.exponentialRampToValueAtTime(f2, t + dur)
  if (typeof Q === 'number') filter.Q.value = Q
  const g = envGain(v, t, peak, attack, Math.max(0.01, dur - attack))
  src.connect(filter)
  filter.connect(g)
  g.connect(dest)
  const room = Math.max(0, (buf.duration ?? 1) - dur - 0.05)
  src.start(t, Math.random() * room)
  src.stop(t + dur + 0.03)
  return src
}

function strikes(v, { type = 'sine', notes, dest = v.out }) {
  if (notes.length === 0) return
  const list = notes.slice().sort((x, y) => x.at - y.at)
  const osc = v.source(v.ctx.createOscillator())
  osc.type = type
  const g = v.node(v.ctx.createGain())
  const t0 = list[0].at
  g.gain.setValueAtTime(0.0001, t0)
  let free = t0
  list.forEach((n, i) => {
    const at = Math.max(n.at, free)
    const nextAt = i + 1 < list.length ? Math.max(list[i + 1].at, at + 0.01) : Infinity
    const decay = Math.max(0.005, Math.min(n.decay, nextAt - at - 0.004))
    osc.frequency.setValueAtTime(n.f, at)
    g.gain.setValueAtTime(0.0001, at)
    g.gain.exponentialRampToValueAtTime(Math.max(0.0002, n.p), at + 0.002)
    g.gain.exponentialRampToValueAtTime(0.0001, at + 0.002 + decay)
    free = at + 0.003 + decay
  })
  osc.connect(g)
  g.connect(dest)
  osc.start(t0)
  osc.stop(free + 0.02)
}

function clatter(v, { t, count, spread, lo, hi, peak, falling = false, type = 'triangle' }) {
  const notes = []
  for (let i = 0; i < count; i++) {
    const at = t + (falling ? (spread * i) / Math.max(1, count - 1) : Math.random() * spread)
    const span = falling ? 1 - i / Math.max(1, count) : Math.random()
    notes.push({ at, f: vary(lo + (hi - lo) * span, 0.08), decay: 0.03 + Math.random() * 0.03, p: peak * (0.6 + 0.4 * Math.random()) })
  }
  strikes(v, { type, notes })
}

function chimes(v, t, run) {
  strikes(v, { notes: run.map(([at, midi, p, decay]) => ({ at: t + at, f: midiToHz(midi), p, decay })) })
}

function woodKnock(v, t, f, peak) {
  tone(v, { type: 'triangle', f, f2: f * 0.8, t, attack: 0.002, decay: 0.09, peak })
  noise(v, { t, dur: 0.04, type: 'bandpass', f: f * 3, Q: 4, peak: peak * 0.5 })
}

function thud(v, t, f, peak, decay = 0.22) {
  tone(v, { type: 'sine', f, f2: f * 0.45, t, attack: 0.003, decay, peak, glide: decay * 0.8 })
}

/* ── Ambience: single gusts, waves and creaks (see `audio-ambience.js`) ── */

function gust(v, t, { dur, strength, hz }) {
  const src = v.source(v.ctx.createBufferSource())
  src.buffer = v.air
  const bp = v.node(v.ctx.createBiquadFilter())
  bp.type = 'bandpass'
  bp.Q.value = 0.9
  const rise = dur * (0.35 + 0.15 * Math.random())
  bp.frequency.setValueAtTime(hz * 0.55, t)
  bp.frequency.exponentialRampToValueAtTime(hz, t + rise)
  bp.frequency.exponentialRampToValueAtTime(hz * 0.6, t + dur)
  const peak = 0.06 + 0.22 * strength
  const g = v.node(v.ctx.createGain())
  g.gain.setValueAtTime(0.0001, t)
  g.gain.exponentialRampToValueAtTime(peak * 0.55, t + rise * 0.5)
  g.gain.exponentialRampToValueAtTime(peak, t + rise)
  g.gain.exponentialRampToValueAtTime(peak * 0.45, t + rise + (dur - rise) * 0.4)
  g.gain.exponentialRampToValueAtTime(0.0001, t + dur)
  src.connect(bp)
  bp.connect(g)
  g.connect(v.out)
  if (strength > 0.55) {
    const whistle = v.node(v.ctx.createBiquadFilter())
    whistle.type = 'bandpass'
    whistle.Q.value = 9
    whistle.frequency.setValueAtTime(hz * 2.1, t)
    whistle.frequency.exponentialRampToValueAtTime(hz * 2.7, t + rise)
    whistle.frequency.exponentialRampToValueAtTime(hz * 2, t + dur)
    const wg = envGain(v, t, 0.05 * strength, rise, dur - rise)
    src.connect(whistle)
    whistle.connect(wg)
    wg.connect(v.out)
  }
  const room = Math.max(0, (v.air.duration ?? 1) - dur - 0.05)
  src.start(t, Math.random() * room)
  src.stop(t + dur + 0.05)
}

function swell(v, t, { dur, strength, hz }) {
  const src = v.source(v.ctx.createBufferSource())
  src.buffer = v.air
  const lp = v.node(v.ctx.createBiquadFilter())
  lp.type = 'lowpass'
  const rise = dur * 0.45
  lp.frequency.setValueAtTime(160, t)
  lp.frequency.exponentialRampToValueAtTime(hz, t + rise)
  lp.frequency.exponentialRampToValueAtTime(200, t + dur)
  const g = envGain(v, t, 0.08 + 0.28 * strength, rise, dur - rise)
  src.connect(lp)
  lp.connect(g)
  g.connect(v.out)
  const room = Math.max(0, (v.air.duration ?? 1) - dur - 0.05)
  src.start(t, Math.random() * room)
  src.stop(t + dur + 0.05)
  noise(v, { buffer: v.air, t: t + rise * 0.85, dur: dur * 0.5, type: 'bandpass', f: 2400, f2: 900, Q: 0.7, peak: 0.03 + 0.08 * strength, attack: 0.05 })
  if (strength > 0.5) thud(v, t + rise, vary(140), 0.12 * strength, 0.15)
}

function creak(v, t, { dur, strength, hz }) {
  const bp = v.node(v.ctx.createBiquadFilter())
  bp.type = 'bandpass'
  bp.frequency.value = hz * 4
  bp.Q.value = 2
  bp.connect(v.out)
  const notes = []
  const rate = 32 + 14 * Math.random()
  const n = Math.max(3, Math.floor(dur * rate))
  for (let i = 0; i < n; i++) {
    const k = i / n
    notes.push({ at: t + i / rate, f: hz * (1 + 0.25 * k), p: (0.05 + 0.07 * strength) * Math.sin(Math.PI * (0.15 + 0.85 * k)), decay: 0.012 })
  }
  strikes(v, { type: 'sawtooth', notes, dest: bp })
}

export const AMBIENCE_VOICES = {
  gust: [0, gust],
  swell: [0, swell],
  creak: [0, creak],
}

/* ── Procedural fallback SFX voices (used only before .ogg/.m4a decodes) ── */

function fallbackCannon(v, t, s, far, shot = shotVariation()) {
  const at = far ? t + 0.05 : t
  const k = shot.pitch
  const l = s * shot.level
  tone(v, { type: 'sine', f: (far ? 110 : 150) * k, f2: (far ? 38 : 42) * k, t: at, attack: 0.002, decay: far ? 0.55 : 0.45, peak: (far ? 0.4 : 0.75) * l, glide: 0.1 })
  noise(v, { buffer: v.pink, t: at, dur: far ? 0.45 : 0.3, type: 'lowpass', f: (far ? 650 : 2200) * k, f2: 200, peak: (far ? 0.38 : 0.52) * l, attack: 0.002 })
}

function fallbackImpact(v, t, s, f = 180) {
  tone(v, { type: 'sine', f, f2: 38, t, attack: 0.001, decay: 0.22, peak: 0.85 * s, glide: 0.045 })
  noise(v, { buffer: v.pink, t, dur: 0.22, type: 'lowpass', f: 1600, f2: 180, peak: 0.72 * s, attack: 0.002 })
  clatter(v, { t: t + 0.02, count: 4, spread: 0.12, lo: 1300, hi: 2800, peak: 0.26 * s })
}

function fallbackSplash(v, t, s) {
  tone(v, { type: 'sine', f: vary(560, 0.1), f2: 150, t, attack: 0.002, decay: 0.12, peak: 0.32 * s, glide: 0.09 })
  noise(v, { buffer: v.pink, t, dur: 0.38, type: 'bandpass', f: 1400, f2: 420, Q: 0.8, peak: 0.26 * s, attack: 0.01 })
}

/**
 * Every one-shot sound: `[seconds long, priority, fallbackPlay(v, t, sound)]`.
 * When pre-rendered `.ogg`/`.m4a` buffers are loaded, `playSfx` plays the
 * decoded buffer directly (2 nodes); `fallbackPlay` covers the cold-start /
 * offline case seamlessly.
 */
export const SOUNDS = {
  cannon: [0.95, 2, (v, t, { strength }) => fallbackCannon(v, t, Math.min(1, strength), false)],
  enemyCannon: [1.25, 1, (v, t) => fallbackCannon(v, t, 0.32, true)],
  splash: [0.68, 1, (v, t, { strength }) => fallbackSplash(v, t, Math.min(1, 0.4 + strength * 0.6))],
  hitShip: [0.44, 2, (v, t) => fallbackImpact(v, t, 1, 195)],
  hitDock: [0.48, 2, (v, t) => fallbackImpact(v, t, 1, 165)],
  hitBuilding: [0.52, 2, (v, t) => fallbackImpact(v, t, 1, 180)],
  sunk: [1.15, 3, (v, t) => {
    tone(v, { type: 'sine', f: 155, f2: 38, t, attack: 0.008, decay: 0.7, peak: 0.36, glide: 0.5 })
    noise(v, { buffer: v.pink, t, dur: 0.6, type: 'lowpass', f: 620, f2: 140, peak: 0.25, attack: 0.02 })
    clatter(v, { t, count: 5, spread: 0.4, lo: 1300, hi: 2600, peak: 0.14, falling: true })
  }],
  collapse: [0.92, 3, (v, t) => fallbackImpact(v, t, 1, 145)],
  hullHit: [0.45, 2, (v, t, { strength }) => fallbackImpact(v, t, Math.min(1, strength), 155)],
  wrecked: [1.95, 3, (v, t) => {
    fallbackImpact(v, t, 1, 145)
    chimes(v, t, [[0.4, 67, 0.2, 0.24], [0.68, 64, 0.2, 0.24], [0.96, 60, 0.2, 0.6]])
  }],
  bump: [0.4, 2, (v, t) => {
    thud(v, t, 90, 0.34, 0.2)
    woodKnock(v, t + 0.01, vary(240, 0.08), 0.18)
  }],
  coins: [0.82, 3, (v, t, { count }) => {
    const notes = count >= 20 ? [83, 88, 91, 95] : [83, 88, 91]
    chimes(v, t, notes.map((midi, i) => [i * 0.065, midi, 0.2, i === notes.length - 1 ? 0.38 : 0.14]))
  }],
  debrisCollected: [0.34, 1, (v, t) => {
    woodKnock(v, t, vary(420), 0.16)
    chimes(v, t, [[0.045, 81, 0.1, 0.06], [0.09, 88, 0.12, 0.1]])
  }],
  bell: [1.95, 3, (v, t) => {
    tone(v, { type: 'sine', f: 740, t, attack: 0.003, decay: 0.8, peak: 0.22 })
    tone(v, { type: 'sine', f: 740, t: t + 0.32, attack: 0.003, decay: 0.9, peak: 0.16 })
  }],
  finish: [2.45, 3, (v, t) => {
    chimes(v, t, [72, 76, 79, 84, 88].map((midi, i) => [i * 0.1, midi, 0.22, i === 4 ? 0.85 : 0.22]))
  }],
  horn: [1.55, 3, (v, t) => {
    tone(v, { type: 'sawtooth', f: 146.8, t, attack: 0.04, decay: 0.24, peak: 0.18 })
    tone(v, { type: 'sawtooth', f: 146.8, t: t + 0.34, attack: 0.04, decay: 0.8, peak: 0.2 })
  }],
  anchorDrop: [1.05, 2, (v, t) => {
    clatter(v, { t, count: 6, spread: 0.3, lo: 2400, hi: 4000, peak: 0.08, type: 'square' })
    fallbackSplash(v, t + 0.34, 0.7)
  }],
  anchorWeigh: [0.56, 2, (v, t) => {
    strikes(v, { type: 'triangle', notes: [0, 1, 2, 3, 4, 5].map((i) => ({ at: t + i * 0.06, f: 1800 + i * 160, p: 0.1, decay: 0.03 })) })
    woodKnock(v, t + 0.38, 300, 0.2)
  }],
  thunder: [1.85, 2, (v, t) => {
    tone(v, { type: 'sine', f: 62, f2: 34, t, attack: 0.02, decay: 0.75, peak: 0.3, glide: 0.45 })
    noise(v, { buffer: v.pink, t, dur: 1.4, type: 'lowpass', f: 240, f2: 85, peak: 0.45, attack: 0.04 })
  }],
  ghostAppear: [1.75, 2, (v, t) => {
    tone(v, { type: 'sine', f: 440, f2: 392, t, attack: 0.3, decay: 1.1, peak: 0.1 })
    tone(v, { type: 'sine', f: 110, t, attack: 0.2, decay: 1.2, peak: 0.09 })
  }],
  ghostBanish: [1.15, 3, (v, t) => {
    chimes(v, t, [84, 88, 91, 96, 100].map((midi, i) => [i * 0.055, midi, 0.15, 0.3]))
  }],
  click: [0.09, 1, (v, t) => {
    tone(v, { type: 'sine', f: vary(1500, 0.03), f2: 1100, t, attack: 0.001, decay: 0.03, peak: 0.1 })
  }],
  gull: [0.78, 0, (v, t) => {
    const g = vary(1, 0.08)
    tone(v, { type: 'sine', f: 1300 * g, f2: 1900 * g, t, attack: 0.03, decay: 0.18, peak: 0.04, glide: 0.08 })
    tone(v, { type: 'sine', f: 1800 * g, f2: 1250 * g, t: t + 0.22, attack: 0.02, decay: 0.22, peak: 0.035 })
  }],
}

export function createAudioEngine(initialMuted = false, options = {}) {
  const {
    lowMemory = false,
    musicMuted = false,
    baseUrl = defaultAudioBaseUrl(),
    fetchImpl = typeof globalThis.fetch === 'function' ? globalThis.fetch.bind(globalThis) : null,
    ext = selectAudioExt(),
    seed = Math.floor(Math.random() * 4294967296),
  } = options

  const engine = new BaseAudioEngine(initialMuted)
  engine.lowMemory = Boolean(lowMemory)
  engine.musicMuted = Boolean(musicMuted)
  engine.audioExt = ext
  engine.audioBaseUrl = baseUrl

  const sfxPool = new VoicePool(SFX_LIMITS)
  engine.sfxPool = sfxPool

  let gestured = false
  let sfxBus = null
  let musicBus = null
  let white = null
  let air = null
  let ambience = initialAmbience()
  let nextGullAt = Infinity

  // Pre-rendered audio buffer state (Aarrekartta memory discipline)
  const sfxBuffers = new Map() // fileId -> AudioBuffer
  const sfxLoading = new Map() // fileId -> Promise<AudioBuffer>
  let wantedMusic = null
  let currentMusic = null // { id, source, gain }
  let musicLoad = null // { id, promise }
  let trackIndex = startTrackIndexForSeed(seed)
  let musicStoppedAt = -Infinity
  let prefetched = false

  engine.currentMusicId = null
  engine.wantedMusicId = null

  function fetchAudioBuffer(id) {
    if (!engine.ctx || !fetchImpl || typeof engine.ctx.decodeAudioData !== 'function') {
      return Promise.reject(new Error('Audio buffer loading unavailable'))
    }
    const url = `${baseUrl}${id}.${ext}`
    return Promise.resolve()
      .then(() => fetchImpl(url))
      .then((res) => {
        if (!res || !res.ok) throw new Error(`${id}: HTTP ${res?.status ?? 'err'}`)
        return res.arrayBuffer()
      })
      .then((data) => engine.ctx.decodeAudioData(data))
  }

  function loadSfxBuffer(fileId) {
    if (sfxBuffers.has(fileId)) return Promise.resolve(sfxBuffers.get(fileId))
    if (!sfxLoading.has(fileId)) {
      const p = fetchAudioBuffer(fileId)
        .then((buf) => {
          sfxBuffers.set(fileId, buf)
          sfxLoading.delete(fileId)
          return buf
        })
        .catch((err) => {
          sfxLoading.delete(fileId)
          throw err
        })
      sfxLoading.set(fileId, p)
    }
    return sfxLoading.get(fileId)
  }

  function prefetchSfx() {
    if (prefetched || engine.lowMemory || !fetchImpl || !engine.ctx || typeof engine.ctx.decodeAudioData !== 'function') {
      return
    }
    prefetched = true
    for (const fileId of [...Object.values(SFX_FILES), ...SFX_EXTRA_FILES]) {
      loadSfxBuffer(fileId).catch(() => {})
    }
  }

  function loadMusicBuffer(id) {
    if (!musicLoad || musicLoad.id !== id) {
      const promise = fetchAudioBuffer(id)
      musicLoad = { id, promise }
      promise.catch(() => {
        if (musicLoad && musicLoad.promise === promise) musicLoad = null
      })
    }
    return musicLoad.promise
  }

  function stopCurrentMusic(fadeSec = MUSIC_FADE) {
    if (!currentMusic || !engine.ctx) {
      currentMusic = null
      engine.currentMusicId = null
      return
    }
    const old = currentMusic
    currentMusic = null
    engine.currentMusicId = null
    const now = engine.ctx.currentTime
    try {
      old.gain.gain.cancelScheduledValues?.(now)
      old.gain.gain.setValueAtTime(old.gain.gain.value, now)
      old.gain.gain.linearRampToValueAtTime(0, now + fadeSec)
    } catch {}
    const cleanup = () => {
      try {
        old.source.disconnect()
      } catch {}
      try {
        old.gain.disconnect()
      } catch {}
    }
    old.source.onended = cleanup
    try {
      old.source.stop(now + fadeSec + 0.05)
    } catch {
      cleanup()
    }
  }

  function startMusic(id) {
    wantedMusic = id
    engine.wantedMusicId = id
    if (!id || engine.muted || engine.musicMuted || engine.lowMemory || !engine.ctx || !musicBus) {
      return
    }
    if (currentMusic && currentMusic.id === id) return
    loadMusicBuffer(id)
      .then((buffer) => {
        if (wantedMusic !== id || engine.muted || engine.musicMuted || engine.lowMemory || !engine.ctx || !musicBus) {
          if (musicLoad && musicLoad.id === id) musicLoad = null
          return
        }
        if (currentMusic && currentMusic.id === id) {
          if (currentMusic.source.buffer !== buffer && musicLoad && musicLoad.id === id) musicLoad = null
          return
        }
        stopCurrentMusic(MUSIC_FADE)
        const now = engine.ctx.currentTime
        const source = engine.ctx.createBufferSource()
        source.buffer = buffer
        source.loop = true
        const gain = engine.ctx.createGain()
        gain.gain.setValueAtTime(0, now)
        gain.gain.linearRampToValueAtTime(1, now + MUSIC_FADE)
        source.connect(gain)
        gain.connect(musicBus)
        source.start(now)
        currentMusic = { id, source, gain }
        engine.currentMusicId = id
      })
      .catch(() => {
        // Offline or missing audio asset: voyage continues without music.
      })
  }

  function stopMusic(now, fadeSec = MUSIC_FADE) {
    if (wantedMusic !== null) musicStoppedAt = now
    wantedMusic = null
    engine.wantedMusicId = null
    musicLoad = null
    stopCurrentMusic(fadeSec)
  }

  engine.setMusicTrack = function (id) {
    if (!id) {
      stopMusic(engine.ctx?.currentTime ?? 0, MUSIC_FADE)
      return
    }
    startMusic(id)
  }

  engine.initContinuousLoops = function (ctx, noiseBuffer, masterGain) {
    white = makeWhiteNoise(ctx, 1)

    const comp = ctx.createDynamicsCompressor()
    comp.threshold.value = -18
    comp.knee.value = 12
    comp.ratio.value = 4
    comp.attack.value = 0.005
    comp.release.value = 0.2
    comp.connect(masterGain)

    sfxBus = ctx.createGain()
    sfxBus.gain.value = SFX_LEVEL
    sfxBus.connect(comp)

    air = createPinkNoiseBuffer(ctx, 4)

    const musicTone = ctx.createBiquadFilter()
    musicTone.type = 'lowpass'
    musicTone.frequency.value = 11000
    musicTone.connect(masterGain)
    musicBus = ctx.createGain()
    musicBus.gain.value = MUSIC_LEVEL
    musicBus.connect(musicTone)
  }

  const baseUnlock = engine.unlock.bind(engine)
  engine.unlock = function () {
    gestured = true
    const ctx = baseUnlock()
    prefetchSfx()
    if (wantedMusic && !engine.muted && !engine.musicMuted && !engine.lowMemory) {
      startMusic(wantedMusic)
    }
    return ctx
  }

  function ready() {
    if (!gestured) return null
    if (isDocumentHidden()) return null
    return engine.ensureContext()
  }

  function startVoice(pool, kind, t, length, priority, bus, build, level = 1) {
    const ctx = engine.ctx
    const nodes = []
    const sources = []
    let done = false
    let out = null
    const disconnectAll = () => {
      if (done) return
      done = true
      for (const n of nodes) {
        try {
          n.disconnect()
        } catch {}
      }
      nodes.length = 0
      sources.length = 0
    }
    const id = pool.request(kind, ctx.currentTime, {
      endsAt: t + length,
      priority,
      onEvict: (stolen) => {
        if (!stolen || done) return disconnectAll()
        const now = ctx.currentTime
        try {
          out.gain.cancelScheduledValues(now)
          out.gain.setValueAtTime(out.gain.value, now)
          out.gain.linearRampToValueAtTime(0, now + 0.03)
        } catch {}
        for (const s of sources) {
          try {
            s.stop(now + 0.04)
          } catch {}
        }
        setTimeout(disconnectAll, 200)
      },
    })
    if (id === null) return false

    out = ctx.createGain()
    out.gain.value = level
    out.connect(bus)
    nodes.push(out)
    const v = {
      ctx,
      out,
      white,
      pink: engine.noiseBuffer,
      air: air ?? engine.noiseBuffer,
      node: (n) => {
        nodes.push(n)
        return n
      },
      source: (s) => {
        nodes.push(s)
        sources.push(s)
        return s
      },
    }
    try {
      build(v, t)
    } catch {}
    let left = sources.length
    const ended = () => {
      left -= 1
      if (left <= 0) {
        disconnectAll()
        pool.release(id)
      }
    }
    if (left === 0) ended()
    for (const s of sources.slice()) s.onended = ended
    return true
  }

  engine.playSfx = function (event) {
    if (engine.muted) return
    const sound = resolveSound(event)
    if (!sound || !ready() || !sfxBus) return
    const [fallbackLen, priority, fallbackPlay] = SOUNDS[sound.kind]
    const fileId = sfxFileForSound(sound)
    const cached = fileId ? sfxBuffers.get(fileId) : null
    const t = engine.ctx.currentTime + 0.005

    if (cached) {
      let rate = 1
      let gainLevel = 1
      if (sound.kind === 'cannon' || sound.kind === 'enemyCannon') {
        const shot = shotVariation()
        rate = shot.pitch
        gainLevel = (sound.kind === 'enemyCannon' ? 0.55 : Math.min(1, sound.strength)) * shot.level
      } else {
        const spread = PITCH_SPREAD[sound.kind] || 0
        if (spread) rate = 1 + (Math.random() * 2 - 1) * spread
        if (sound.kind === 'splash' || sound.kind === 'hullHit') {
          gainLevel = Math.min(1, 0.4 + sound.strength * 0.6)
        } else if (sound.kind === 'click') {
          gainLevel = 0.52
        } else if (sound.kind === 'gull') {
          gainLevel = 0.55
        }
      }
      const dur = (cached.duration || fallbackLen) / rate
      startVoice(
        sfxPool,
        sound.kind,
        t,
        dur + 0.05,
        priority,
        sfxBus,
        (v, at) => {
          const src = v.source(v.ctx.createBufferSource())
          src.buffer = cached
          if (src.playbackRate) src.playbackRate.value = rate
          src.connect(v.out)
          src.start(at)
          if (typeof src.stop === 'function' && cached.duration > 0) {
            src.stop(at + dur + 0.02)
          }
        },
        gainLevel,
      )
      return
    }

    // Trigger async buffer load for subsequent hits while playing fallback now.
    if (fileId && fetchImpl && typeof engine.ctx.decodeAudioData === 'function') {
      loadSfxBuffer(fileId).catch(() => {})
    }
    startVoice(sfxPool, sound.kind, t, fallbackLen, priority, sfxBus, (v, at) => fallbackPlay(v, at, sound))
  }

  engine.playAmbience = function (event) {
    if (engine.muted || !ready() || !sfxBus) return
    const voice = AMBIENCE_VOICES[event?.kind]
    if (!voice) return
    const [priority, play] = voice
    const t = engine.ctx.currentTime + 0.005
    startVoice(sfxPool, event.kind, t, event.dur + 0.1, priority, sfxBus, (v, at) => play(v, at, event))
  }

  engine.updateContinuous = function (telemetry) {
    if (!telemetry || !ready()) return
    const now = engine.ctx.currentTime

    if (!telemetry.active || engine.muted) {
      ambience = initialAmbience()
      if (wantedMusic !== null || currentMusic !== null) stopMusic(now, 0.6)
      nextGullAt = Infinity
      return
    }

    // Wind and sea: organic gusts, wave swells, and hull creaks (no steady hiss).
    const planned = planAmbience(ambience, now, telemetry)
    ambience = planned.state
    for (const event of planned.events) engine.playAmbience(event)

    // Pre-rendered gapless sea-shanty loop.
    if (engine.musicMuted || engine.lowMemory) {
      if (wantedMusic !== null || currentMusic !== null) stopMusic(now, 0.5)
    } else if (wantedMusic === null) {
      if (now - musicStoppedAt > MUSIC_ROTATE_AFTER && musicStoppedAt > -Infinity) {
        trackIndex = nextTrackIndex(trackIndex)
      }
      startMusic(MUSIC_TRACKS[trackIndex])
    }

    if (nextGullAt === Infinity) nextGullAt = now + 10 + Math.random() * 20
    if (now >= nextGullAt) {
      engine.playSfx('gull')
      nextGullAt = now + 18 + Math.random() * 30
    }
  }

  const baseSetMuted = engine.setMuted.bind(engine)
  engine.setLowMemory = function (nextLowMemory) {
    engine.lowMemory = Boolean(nextLowMemory)
    if (engine.lowMemory && engine.ctx) {
      stopMusic(engine.ctx.currentTime, 0.2)
    }
  }

  engine.setMuted = function (nextMuted) {
    baseSetMuted(nextMuted)
    if (engine.muted) {
      sfxPool.clear()
      if (engine.ctx) stopMusic(engine.ctx.currentTime, 0.08)
    }
  }

  engine.setMusicMuted = function (nextMuted) {
    engine.musicMuted = Boolean(nextMuted)
    if (engine.musicMuted && engine.ctx) {
      stopMusic(engine.ctx.currentTime, 0.15)
    }
  }

  attachVisibilitySuspend(engine, {
    onHidden: (e) => {
      if (e.ctx) stopMusic(e.ctx.currentTime, 0.1)
    },
  })
  attachUiClickSfx(engine)

  return engine
}
