/**
 * Procedural Web Audio synthesizer for Brick Sails: no sound files, only
 * small synth voices, tuned to a soft toy-boat-by-the-sea feel (wooden
 * knocks, plastic brick clatter, plunks and bubbles, ship's bells, a toy
 * horn) rather than realistic war sounds.
 *
 * Built on the shared `BaseAudioEngine` (context, master gain, mute, unlock):
 *
 * - Ambience (per frame from `updateAudioState`): no constant wind or sea
 *   bed. The telemetry only sets how often and how hard single events come
 *   (`audio-ambience.js`): a gust of wind swelling and dying away, a wave
 *   rolling in and breaking, a hull creak when heeling, a far-off gull.
 * - Music (`audio-music.js`): traditional sea shanties, one section each,
 *   played by a small procedural band (`MUSIC_VOICES`: tin whistle or
 *   fiddle lead, second fiddle a third below, plucked bass, squeezebox
 *   off-beats, snare backbeat, bodhran pulse, woodblock and bell accents),
 *   at a low level while the voyage is on, faded out when it is not.
 * - One-shot sounds (`playSfx`, see `SOUNDS`): the events of `Sails.Sound`.
 *   The shared `Game.Audio` events (`impact`, `checkpoint`, ...) still work.
 * - UI clicks: a soft wooden tick for any button pressed on the page.
 *
 * Long voyages must not pile up audio nodes (mobile browsers crash when they
 * do), so every sound is a voice of a bounded `VoicePool`
 * (`audio-voices.js`): at most `SFX_LIMITS.maxVoices` effects and
 * `MUSIC_LIMITS.maxVoices` music notes sound at once, and every node a voice
 * made is disconnected when it ends (or is stolen). Noise comes from two
 * buffers made once, never per sound.
 *
 * Nothing is created before the first user gesture (the shared runtime calls
 * `unlock()` on it); the context is suspended while the page is hidden.
 */

import { BaseAudioEngine, createPinkNoiseBuffer } from './vendor/packages/brick-frame-game/runtime/audio-engine.js'
import { VoicePool } from './audio-voices.js'
import { BEAT, barSeconds, composeBar, midiToHz } from './audio-music.js'
import { initialAmbience, planAmbience } from './audio-ambience.js'

/** Level of the effects bus and of the music bus (under the master gain). */
export const SFX_LEVEL = 0.9
export const MUSIC_LEVEL = 0.3

/** Seconds of music scheduled ahead of the audio clock. */
export const MUSIC_LOOKAHEAD = 0.35

/** Seconds of silence after which the music starts a fresh tune. */
const MUSIC_RESTART_AFTER = 6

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

// Raised from 10 for the shanty band (up to nine parts can overlap on a
// downbeat); a music voice is at most six nodes, so the cap adds at most 24
// live nodes, well inside the long-battle headroom in `audio.test.mjs`.
export const MUSIC_LIMITS = { maxVoices: 14 }

/**
 * Old names (`Game.Audio` and earlier builds) for the sounds of `SOUNDS`.
 * `impact` maps by its strength in `resolveSound`.
 */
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

const vary = (x, pct = 0.06) => x * (1 + (Math.random() * 2 - 1) * pct)

function makeWhiteNoise(ctx, seconds = 1) {
  const len = Math.max(1, Math.floor(ctx.sampleRate * seconds))
  const buf = ctx.createBuffer(1, len, ctx.sampleRate)
  const data = buf.getChannelData(0)
  for (let i = 0; i < len; i++) data[i] = Math.random() * 2 - 1
  return buf
}

/* ── Voice building blocks ─────────────────────────────────────────────────
 * `v` is a voice under construction (see `startVoice`): `v.node(n)` keeps a
 * node for disconnecting, `v.source(s)` also waits for it to end.
 */

function envGain(v, t, peak, attack, decay) {
  const g = v.node(v.ctx.createGain())
  const p = Math.max(0.0002, peak)
  g.gain.setValueAtTime(0.0001, t)
  g.gain.exponentialRampToValueAtTime(p, t + Math.max(0.001, attack))
  g.gain.exponentialRampToValueAtTime(0.0001, t + Math.max(0.001, attack) + Math.max(0.01, decay))
  return g
}

/** One oscillator with a pluck envelope and an optional pitch glide. */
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

/** A slice of a shared noise buffer through a filter and an envelope. */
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

/**
 * A run of struck notes on ONE oscillator and ONE gain: each note re-pitches
 * the oscillator and re-strikes the envelope (cut short where the next one
 * comes). A brick rattle or an arpeggio then costs two nodes, not two per
 * note. `notes`: `{ at, f, p, decay }`, absolute times.
 */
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

/** Tiny bright ticks: plastic bricks knocking and tumbling. */
function clatter(v, { t, count, spread, lo, hi, peak, falling = false, type = 'triangle' }) {
  const notes = []
  for (let i = 0; i < count; i++) {
    const at = t + (falling ? (spread * i) / Math.max(1, count - 1) : Math.random() * spread)
    const span = falling ? 1 - i / Math.max(1, count) : Math.random()
    notes.push({ at, f: vary(lo + (hi - lo) * span, 0.08), decay: 0.03 + Math.random() * 0.03, p: peak * (0.6 + 0.4 * Math.random()) })
  }
  strikes(v, { type, notes })
}

/**
 * A run of music-box / marimba notes, `[delay, midi, peak, decay]` after
 * `t`: a sine with a faint fourth-octave shimmer.
 */
function chimes(v, t, run) {
  strikes(v, { notes: run.map(([at, midi, p, decay]) => ({ at: t + at, f: midiToHz(midi), p, decay })) })
  strikes(v, { notes: run.map(([at, midi, p, decay]) => ({ at: t + at, f: midiToHz(midi) * 4, p: p * 0.12, decay: decay * 0.25 })) })
}

/** A hollow wooden knock (toy hull, pier plank, woodblock). */
function woodKnock(v, t, f, peak) {
  tone(v, { type: 'triangle', f, f2: f * 0.8, t, attack: 0.002, decay: 0.09, peak })
  noise(v, { t, dur: 0.04, type: 'bandpass', f: f * 3, Q: 4, peak: peak * 0.5 })
}

/** A soft low thump. */
function thud(v, t, f, peak, decay = 0.22) {
  tone(v, { type: 'sine', f, f2: f * 0.45, t, attack: 0.003, decay, peak, glide: decay * 0.8 })
}

function plunk(v, t, s) {
  tone(v, { type: 'sine', f: vary(620, 0.1), f2: 180, t, attack: 0.003, decay: 0.12, peak: 0.32 * s, glide: 0.1 })
  noise(v, { t, dur: 0.42, type: 'bandpass', f: 1800, f2: 800, Q: 0.9, peak: 0.24 * s, attack: 0.015 })
  tone(v, { type: 'sine', f: vary(1000, 0.1), f2: 1600, t: t + 0.13, attack: 0.002, decay: 0.06, peak: 0.08 * s })
}

/**
 * The random spread of one cannon shot, so a broadside never sounds like
 * one sample repeated: `pitch` scales every frequency (plus or minus 7 %),
 * `level` the loudness (plus or minus 12 %), `tail` the length of the roll
 * over the water (plus or minus 15 %). Pure; exported for the tests.
 */
export function shotVariation(random = Math.random) {
  const spread = (pct) => 1 + (random() * 2 - 1) * pct
  return { pitch: spread(0.07), level: spread(0.12), tail: spread(0.15) }
}

/**
 * The rumble of a shot rolling off over the water: pink noise through a
 * lowpass that darkens as it goes, swelling in a moment after the blast,
 * with one softer second swell (the echo coming back off the water) before
 * it dies away. One source, one filter, one gain.
 */
function overWater(v, t, { dur, f, peak }) {
  const src = v.source(v.ctx.createBufferSource())
  src.buffer = v.pink
  const lp = v.node(v.ctx.createBiquadFilter())
  lp.type = 'lowpass'
  lp.Q.value = 0.5
  lp.frequency.setValueAtTime(f, t)
  lp.frequency.exponentialRampToValueAtTime(f * 0.4, t + dur * 0.45)
  lp.frequency.exponentialRampToValueAtTime(90, t + dur)
  const p = Math.max(0.0002, peak)
  const g = v.node(v.ctx.createGain())
  g.gain.setValueAtTime(0.0001, t)
  g.gain.exponentialRampToValueAtTime(p, t + 0.06)
  g.gain.exponentialRampToValueAtTime(p * 0.35, t + dur * 0.35)
  g.gain.exponentialRampToValueAtTime(p * 0.5, t + dur * 0.45)
  g.gain.exponentialRampToValueAtTime(0.0001, t + dur)
  src.connect(lp)
  lp.connect(g)
  g.connect(v.out)
  const room = Math.max(0, (v.pink.duration ?? 1) - dur - 0.05)
  src.start(t, Math.random() * room)
  src.stop(t + dur + 0.03)
}

/**
 * A cannon shot in four layers (five near): a very short highpassed white
 * noise crack (1 ms attack, about 25 ms), a deep sine body whose pitch
 * drops fast (150 to 42 Hz in 90 ms), a blast of pink noise darkening from
 * 2.4 kHz, the gun carriage knocking back (near only), and a rumble rolling
 * off over the water (`overWater`). Each shot varies a little
 * (`shotVariation`). A far shot comes a moment late, loses the crack and
 * the highs and rolls on longer.
 */
function cannonBoom(v, t, s, far, shot = shotVariation()) {
  const at = far ? t + 0.05 : t
  const k = shot.pitch
  const l = s * shot.level
  if (!far) {
    noise(v, { buffer: v.white, t: at, dur: 0.025, type: 'highpass', f: 1800 * k, f2: 1200 * k, Q: 0.7, peak: 0.5 * l, attack: 0.001 })
    // The gun carriage knocking back on the deck.
    tone(v, { type: 'triangle', f: 210 * k, f2: 170 * k, t: at + 0.06, attack: 0.002, decay: 0.07, peak: 0.1 * l })
  }
  tone(v, { type: 'sine', f: (far ? 110 : 150) * k, f2: (far ? 38 : 42) * k, t: at, attack: 0.0015, decay: far ? 0.6 : 0.5, peak: (far ? 0.4 : 0.78) * l, glide: far ? 0.14 : 0.09 })
  noise(v, { buffer: v.pink, t: at, dur: far ? 0.45 : 0.3, type: 'lowpass', f: (far ? 650 : 2400) * k, f2: 220, peak: (far ? 0.4 : 0.55) * l, attack: far ? 0.015 : 0.0015 })
  overWater(v, at + (far ? 0.12 : 0.08), { dur: (far ? 1.0 : 0.75) * shot.tail, f: (far ? 420 : 650) * k, peak: (far ? 0.2 : 0.24) * l })
}

/**
 * A cannonball striking timber: a short white-noise crack (bandpassed at
 * 2.5 kHz, gone in about 35 ms) and the wood's resonance, the same noise
 * plus a triangle tone at `f` (180 to 400 Hz) rung through a narrow
 * bandpass (Q 7) for about 0.12 s. One noise source feeds both, so the
 * whole hit is six nodes.
 */
function timberHit(v, t, f, peak) {
  const src = v.source(v.ctx.createBufferSource())
  src.buffer = v.white
  const crackBp = v.node(v.ctx.createBiquadFilter())
  crackBp.type = 'bandpass'
  crackBp.frequency.setValueAtTime(vary(2500, 0.1), t)
  crackBp.Q.value = 0.9
  const crack = envGain(v, t, peak * 0.8, 0.0008, 0.035)
  src.connect(crackBp)
  crackBp.connect(crack)
  crack.connect(v.out)
  const bodyBp = v.node(v.ctx.createBiquadFilter())
  bodyBp.type = 'bandpass'
  bodyBp.frequency.setValueAtTime(f, t)
  bodyBp.Q.value = 7
  const body = envGain(v, t, peak, 0.002, 0.12)
  src.connect(bodyBp)
  bodyBp.connect(body)
  body.connect(v.out)
  const osc = v.source(v.ctx.createOscillator())
  osc.type = 'triangle'
  osc.frequency.setValueAtTime(f, t)
  osc.frequency.exponentialRampToValueAtTime(f * 0.88, t + 0.12)
  osc.connect(bodyBp)
  const room = Math.max(0, (v.white.duration ?? 1) - 0.2)
  src.start(t, Math.random() * room)
  src.stop(t + 0.16)
  osc.start(t)
  osc.stop(t + 0.16)
}

/* ── Ambience: single gusts, waves and creaks (see `audio-ambience.js`) ── */

/** A gust: bandpassed air swelling, fluttering and dying away. */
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
    // A strong gust whistles faintly in the rigging.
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

/** A wave rolling in under the hull, breaking with a fizz at its crest. */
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

/** The hull groaning: a fast run of tiny sawtooth clicks, a ratchety "rrrk". */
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

/** Ambience voices: `[priority, play(v, t, event)]`; the length is the event's. */
export const AMBIENCE_VOICES = {
  gust: [0, gust],
  swell: [0, swell],
  creak: [0, creak],
}

/* ── Music voices: the shanty band (see `audio-music.js`) ─────────────── */

/**
 * A tin whistle (a lead), held for `length` seconds: a triangle (a nearly
 * pure flute tone with a little odd-harmonic edge) that scoops up a few
 * cents into the note, like a tongued "cut", with a gentle vibrato on long
 * notes (frequency automation only, no extra oscillator), plus a breath of
 * white noise bandpassed just above the note, loudest at the "chiff" of the
 * onset. Five nodes a note.
 */
function whistle(v, t, midi, peak, length) {
  const f = midiToHz(midi)
  const osc = v.source(v.ctx.createOscillator())
  osc.type = 'triangle'
  osc.frequency.setValueAtTime(f * 0.985, t)
  osc.frequency.exponentialRampToValueAtTime(f, t + 0.03)
  if (length > 0.35) vibrato(osc, t, f, length, 0.18, 0.005)
  const g = v.node(v.ctx.createGain())
  const p = Math.max(0.0002, peak)
  const hold = Math.max(0.03, length - 0.04)
  g.gain.setValueAtTime(0.0001, t)
  g.gain.exponentialRampToValueAtTime(p, t + 0.018)
  g.gain.exponentialRampToValueAtTime(p * 0.8, t + hold)
  g.gain.exponentialRampToValueAtTime(0.0001, t + length + 0.06)
  osc.connect(g)
  g.connect(v.out)
  osc.start(t)
  osc.stop(t + length + 0.09)
  noise(v, { t, dur: Math.min(0.5, length + 0.04), type: 'bandpass', f: f * 1.6, Q: 1.4, peak: peak * 0.22, attack: 0.006 })
}

/** A vibrato of about 5.5 Hz and `depth`, from `from` seconds into the note. */
function vibrato(osc, t, f, length, from, depth) {
  const rate = 5.5
  for (let at = from, k = 0; at < length - 0.05; at += 1 / (rate * 2), k++) {
    osc.frequency.linearRampToValueAtTime(f * (k % 2 === 0 ? 1 + depth : 1 - depth), t + at)
  }
}

/**
 * A fiddle, bowed for `length` seconds: a sawtooth through a lowpass that
 * opens with the bow stroke (bright at the start of the note, mellower as it
 * is held), a short bow attack and a vibrato on long notes. `bright` is the
 * lowpass at the top of the stroke: the lead is brighter than the second
 * fiddle (`harmony`). Three nodes a note.
 */
function fiddle(v, t, midi, peak, length, bright = 3200) {
  const f = midiToHz(midi)
  const osc = v.source(v.ctx.createOscillator())
  osc.type = 'sawtooth'
  osc.frequency.setValueAtTime(f, t)
  if (length > 0.3) vibrato(osc, t, f, length, 0.12, 0.004)
  const lp = v.node(v.ctx.createBiquadFilter())
  lp.type = 'lowpass'
  lp.Q.value = 0.9
  lp.frequency.setValueAtTime(bright * 0.6, t)
  lp.frequency.exponentialRampToValueAtTime(bright, t + 0.04)
  lp.frequency.exponentialRampToValueAtTime(bright * 0.55, t + Math.max(0.06, length))
  const g = v.node(v.ctx.createGain())
  const p = Math.max(0.0002, peak)
  g.gain.setValueAtTime(0.0001, t)
  g.gain.exponentialRampToValueAtTime(p, t + 0.03)
  g.gain.exponentialRampToValueAtTime(p * 0.7, t + Math.max(0.04, length - 0.03))
  g.gain.exponentialRampToValueAtTime(0.0001, t + length + 0.07)
  osc.connect(lp)
  lp.connect(g)
  g.connect(v.out)
  osc.start(t)
  osc.stop(t + length + 0.1)
}

/**
 * A small field snare: a burst of white noise through a broad bandpass
 * (the wires, ~3.2 kHz falling to 2 kHz) and a damped triangle "skin" tone
 * dropping 200 to 150 Hz. Five nodes a hit; a ghost hit is the wires only
 * (three nodes).
 */
function snare(v, t, peak, length, ghost = false) {
  noise(v, { t, dur: Math.max(0.05, length), type: 'bandpass', f: 3200, f2: 2000, Q: 0.8, peak, attack: 0.0012 })
  if (!ghost) tone(v, { type: 'triangle', f: 200, f2: 150, t, attack: 0.001, decay: Math.max(0.03, length * 0.45), peak: peak * 0.7 })
}

/**
 * A bodhran (frame drum) stroke: a short sine whose pitch drops from about
 * 105 to 52 Hz, the skin's "dum". Two nodes a stroke.
 */
function bodhran(v, t, peak, length) {
  tone(v, { type: 'sine', f: 105, f2: 52, t, attack: 0.003, decay: length, peak, glide: Math.min(0.12, length) })
}

/** A squeezebox off-beat "pah": three sawtooth reeds through one lowpass. */
function squeezebox(v, t, midis, peak, length) {
  const filter = v.node(v.ctx.createBiquadFilter())
  filter.type = 'lowpass'
  filter.frequency.value = 1500
  filter.Q.value = 0.8
  const g = envGain(v, t, peak, 0.012, length)
  filter.connect(g)
  g.connect(v.out)
  midis.forEach((m, i) => {
    const osc = v.source(v.ctx.createOscillator())
    osc.type = 'sawtooth'
    // A hair out of tune, like reeds.
    osc.frequency.setValueAtTime(midiToHz(m) * (1 + (i - 1) * 0.002), t)
    osc.connect(filter)
    osc.start(t + i * 0.006)
    osc.stop(t + 0.012 + length + 0.04)
  })
}

/**
 * The shanty band, one voice per part `composeBar` writes:
 * `[priority, tail, play(v, t, note)]`, the voice ringing `note.length +
 * tail` seconds. When the pool is full the lowest priority goes first, so
 * the lead and the bass are the last to be cut.
 */
export const MUSIC_VOICES = {
  whistle: [3, 0.1, (v, t, n) => whistle(v, t, n.midi, 0.16 * n.vel, n.length)],
  fiddle: [3, 0.11, (v, t, n) => fiddle(v, t, n.midi, 0.09 * n.vel, n.length)],
  harmony: [1, 0.11, (v, t, n) => fiddle(v, t, n.midi, 0.05 * n.vel, n.length, 1700)],
  bass: [2, 0.05, (v, t, n) => tone(v, { type: 'triangle', f: midiToHz(n.midi), t, attack: 0.006, decay: n.length, peak: 0.45 * n.vel })],
  chord: [1, 0.1, (v, t, n) => squeezebox(v, t, n.midi, 0.07 * n.vel, n.length)],
  snare: [1, 0.05, (v, t, n) => snare(v, t, 0.2 * n.vel, n.length, n.vel < 0.3)],
  bodhran: [2, 0.05, (v, t, n) => bodhran(v, t, 0.5 * n.vel, n.length)],
  knock: [0, 0.05, (v, t, n) => tone(v, { type: 'sine', f: 1250, f2: 900, t, attack: 0.001, decay: n.length, peak: 0.12 * n.vel })],
  bell: [0, 0.05, (v, t, n) => {
    const f = midiToHz(n.midi)
    tone(v, { type: 'sine', f, t, attack: 0.003, decay: n.length, peak: 0.1 * n.vel })
    tone(v, { type: 'sine', f: f * 2.76, t, attack: 0.002, decay: n.length * 0.3, peak: 0.025 * n.vel })
  }],
}

function crumble(v, t, s) {
  noise(v, { buffer: v.pink, t, dur: 0.7, type: 'lowpass', f: 300, f2: 110, peak: 0.34 * s, attack: 0.02 })
  clatter(v, { t: t + 0.02, count: 6, spread: 0.45, lo: 1200, hi: 2700, peak: 0.12 * s, falling: true })
  thud(v, t, 90, 0.42 * s, 0.4)
}

function shipsBell(v, t, peak) {
  const base = vary(740, 0.02)
  const partials = [
    [1, 1, 1.6],
    [2.0, 0.45, 1.1],
    [2.76, 0.35, 0.8],
    [5.4, 0.15, 0.4],
  ]
  // Ship's bells strike in pairs, ding-ding: each partial is struck twice
  // on one oscillator.
  const second = 0.32
  for (const [ratio, amp, decay] of partials) {
    const osc = v.source(v.ctx.createOscillator())
    osc.type = 'sine'
    osc.frequency.setValueAtTime(base * ratio, t)
    const g = v.node(v.ctx.createGain())
    const p1 = Math.max(0.0002, peak * amp)
    const p2 = Math.max(0.0002, peak * amp * 0.6)
    g.gain.setValueAtTime(0.0001, t)
    g.gain.exponentialRampToValueAtTime(p1, t + 0.003)
    g.gain.exponentialRampToValueAtTime(Math.max(0.0001, p1 * Math.exp(-4 * second / decay)), t + second)
    g.gain.exponentialRampToValueAtTime(p2, t + second + 0.003)
    g.gain.exponentialRampToValueAtTime(0.0001, t + second + decay)
    osc.connect(g)
    g.connect(v.out)
    osc.start(t)
    osc.stop(t + second + decay + 0.03)
  }
}

/**
 * Every one-shot sound: `[seconds long, priority, play(v, t, sound)]`.
 * Priority decides which voices may be stolen when the pool is full.
 */
export const SOUNDS = {
  // The player's own broadside: a crack, a deep falling boom, a blast and a
  // roll over the water, a little different every shot.
  cannon: [0.95, 2, (v, t, { strength }) => cannonBoom(v, t, Math.min(1, strength), false)],
  // A pirate or patrol ship firing: the same, quieter and muffled by distance.
  enemyCannon: [1.3, 1, (v, t) => cannonBoom(v, t, 0.32, true)],
  // A ball dropping in the sea: a plunk, a fizz and one bubble.
  splash: [0.6, 1, (v, t, { strength }) => plunk(v, t, Math.min(1, 0.4 + strength * 0.6))],
  // A ball striking a ship: a timber crack, a short thump of the hull and a
  // few bricks rattling.
  hitShip: [0.32, 2, (v, t) => {
    timberHit(v, t, vary(320, 0.12), 0.42)
    thud(v, t, vary(115), 0.22, 0.12)
    clatter(v, { t: t + 0.01, count: 3, spread: 0.09, lo: 1800, hi: 3200, peak: 0.12 })
  }],
  // A ball striking a harbour pier: a deeper plank crack and a thump.
  hitDock: [0.36, 2, (v, t) => {
    timberHit(v, t, vary(200, 0.1), 0.45)
    thud(v, t, 110, 0.32, 0.2)
    clatter(v, { t: t + 0.02, count: 2, spread: 0.08, lo: 1500, hi: 2600, peak: 0.1 })
  }],
  // A ball striking a building: a thump and a spray of bricks.
  hitBuilding: [0.36, 2, (v, t) => {
    thud(v, t, 140, 0.34, 0.18)
    clatter(v, { t, count: 4, spread: 0.14, lo: 2000, hi: 3800, peak: 0.13 })
    noise(v, { t, dur: 0.18, type: 'lowpass', f: 900, peak: 0.14 })
  }],
  // A pirate ship sinks: bricks tumbling down, a falling "womp", bubbles.
  sunk: [1.0, 3, (v, t) => {
    clatter(v, { t, count: 6, spread: 0.5, lo: 1400, hi: 3000, peak: 0.13, falling: true })
    tone(v, { type: 'triangle', f: 360, f2: 110, t, attack: 0.01, decay: 0.7, peak: 0.22 })
    noise(v, { buffer: v.pink, t, dur: 0.6, type: 'lowpass', f: 500, f2: 160, peak: 0.2, attack: 0.01 })
    for (const [at, f] of [
      [0.35, 300],
      [0.5, 380],
      [0.66, 470],
    ]) {
      tone(v, { type: 'sine', f: vary(f), f2: f * 1.7, t: t + at, attack: 0.003, decay: 0.07, peak: 0.1 })
    }
  }],
  // A pier or building falls down.
  collapse: [0.85, 3, (v, t) => crumble(v, t, 1)],
  // The player's own hull takes a knock.
  hullHit: [0.36, 2, (v, t, { strength }) => {
    const s = Math.min(1, strength)
    thud(v, t, 120, 0.45 * s, 0.25)
    timberHit(v, t, vary(250, 0.12), 0.3 * s)
    clatter(v, { t: t + 0.02, count: 2, spread: 0.1, lo: 1600, hi: 2800, peak: 0.1 * s })
  }],
  // The player's ship breaks up: a crumble and a sad little "wah-wah-wah".
  wrecked: [1.7, 3, (v, t) => {
    crumble(v, t, 1)
    chimes(v, t, [
      [0.4, 67, 0.2, 0.26],
      [0.68, 64, 0.2, 0.26],
      [0.96, 60, 0.2, 0.7],
    ])
  }],
  // Scraping a rock or reef: a soft grind and a bump.
  bump: [0.36, 2, (v, t) => {
    noise(v, { buffer: v.pink, t, dur: 0.3, type: 'lowpass', f: 650, f2: 200, peak: 0.24, attack: 0.01 })
    thud(v, t, 95, 0.3, 0.2)
  }],
  // Coins earned: the bright two-note "pling" (three for a big haul).
  coins: [0.6, 3, (v, t, { count }) => {
    const notes = count >= 20 ? [83, 88, 91] : [83, 88]
    chimes(v, t, notes.map((midi, i) => [i * 0.075, midi, 0.2, i === notes.length - 1 ? 0.4 : 0.15]))
  }],
  // Floating debris fished out to patch the hull: a quiet wooden tock and
  // a little rising tick, short and soft.
  debrisCollected: [0.22, 1, (v, t) => {
    woodKnock(v, t, vary(420), 0.14)
    tone(v, { type: 'sine', f: vary(1250, 0.04), f2: 1650, t: t + 0.05, attack: 0.002, decay: 0.08, peak: 0.06, glide: 0.06 })
  }],
  // A buoy or harbour passed: a ship's bell, ding-ding.
  bell: [2.0, 3, (v, t) => shipsBell(v, t, 0.22)],
  // The voyage is done: a little marimba fanfare and the bell.
  finish: [2.2, 3, (v, t) => {
    chimes(v, t, [72, 76, 79, 84].map((midi, i) => [i * 0.11, midi, 0.22, i === 3 ? 0.9 : 0.25]))
    shipsBell(v, t + 0.33, 0.12)
  }],
  // Race start: a toy steamer's horn, toot-tooot.
  horn: [1.4, 3, (v, t) => {
    for (const [at, len] of [
      [0, 0.22],
      [0.32, 0.8],
    ]) {
      const filter = v.node(v.ctx.createBiquadFilter())
      filter.type = 'lowpass'
      filter.frequency.value = 560
      filter.Q.value = 0.7
      const g = v.node(v.ctx.createGain())
      const s = t + at
      g.gain.setValueAtTime(0.0001, s)
      g.gain.exponentialRampToValueAtTime(0.2, s + 0.06)
      g.gain.setValueAtTime(0.2, s + len - 0.08)
      g.gain.exponentialRampToValueAtTime(0.0001, s + len + 0.12)
      filter.connect(g)
      g.connect(v.out)
      for (const f of [146.8, 147.9]) {
        const osc = v.source(v.ctx.createOscillator())
        osc.type = 'sawtooth'
        osc.frequency.setValueAtTime(f, s)
        osc.connect(filter)
        osc.start(s)
        osc.stop(s + len + 0.15)
      }
    }
  }],
  // Anchor dropped: a chain rattle and a plunk.
  anchorDrop: [1.0, 2, (v, t) => {
    clatter(v, { t, count: 7, spread: 0.32, lo: 2500, hi: 4200, peak: 0.08, type: 'square' })
    plunk(v, t + 0.36, 0.7)
  }],
  // Anchor weighed: a ratchet clicking up.
  anchorWeigh: [0.5, 2, (v, t) => {
    strikes(v, {
      type: 'triangle',
      notes: [0, 1, 2, 3, 4, 5].map((i) => ({ at: t + i * 0.06, f: 1800 + i * 160, p: 0.1, decay: 0.03 })),
    })
    woodKnock(v, t + 0.38, 300, 0.2)
  }],
  // Lightning: a soft far rumble with a faint crack.
  thunder: [1.5, 2, (v, t) => {
    noise(v, { buffer: v.pink, t, dur: 1.4, type: 'lowpass', f: 190, f2: 90, peak: 0.45, attack: 0.05 })
    noise(v, { t, dur: 0.08, type: 'highpass', f: 2000, peak: 0.08 })
  }],
  // The ghost ship appears: two slow wavering sines, a low hum.
  ghostAppear: [1.7, 2, (v, t) => {
    tone(v, { type: 'sine', f: 440, f2: 392, t, attack: 0.3, decay: 1.2, peak: 0.1 })
    tone(v, { type: 'sine', f: 446, f2: 396, t, attack: 0.3, decay: 1.2, peak: 0.08 })
    tone(v, { type: 'sine', f: 110, t, attack: 0.2, decay: 1.3, peak: 0.08 })
  }],
  // The ghost ship banished: a rising music-box sparkle.
  ghostBanish: [0.9, 3, (v, t) => {
    chimes(v, t, [84, 88, 91, 96].map((midi, i) => [i * 0.06, midi, 0.14, 0.3]))
  }],
  // A button pressed: a soft woodblock tick.
  click: [0.08, 1, (v, t) => {
    tone(v, { type: 'sine', f: vary(1500, 0.03), f2: 1100, t, attack: 0.001, decay: 0.03, peak: 0.1 })
    noise(v, { t, dur: 0.02, type: 'bandpass', f: 3000, Q: 5, peak: 0.05 })
  }],
  // A far-off gull, now and then while sailing.
  gull: [0.6, 0, (v, t) => {
    const g = vary(1, 0.08)
    tone(v, { type: 'sine', f: 1300 * g, f2: 1900 * g, t, attack: 0.03, decay: 0.18, peak: 0.04, glide: 0.08 })
    tone(v, { type: 'sine', f: 1800 * g, f2: 1250 * g, t: t + 0.22, attack: 0.02, decay: 0.22, peak: 0.035 })
  }],
}

export function createAudioEngine(initialMuted = false, { lowMemory = false, musicMuted = false } = {}) {
  const engine = new BaseAudioEngine(initialMuted)
  // Safe mode after a crash (crash-guard.js, main.js): no music, the
  // busiest user of audio nodes; effects and ambience still play.
  engine.lowMemory = Boolean(lowMemory)
  // The music's own mute (the player's music setting, saved per viewer in
  // main.js). It silences the music bus only: effects, wind and waves go on.
  engine.musicMuted = Boolean(musicMuted)

  const sfxPool = new VoicePool(SFX_LIMITS)
  const musicPool = new VoicePool(MUSIC_LIMITS)
  engine.sfxPool = sfxPool
  engine.musicPool = musicPool

  let gestured = false
  let sfxBus = null
  let musicBus = null
  let white = null
  let air = null
  let ambience = initialAmbience()
  const music = { playing: false, bar: 0, nextBarAt: 0, seed: 1, stoppedAt: -Infinity, pending: [] }
  let nextGullAt = Infinity

  engine.initContinuousLoops = function (ctx, noiseBuffer, masterGain) {
    white = makeWhiteNoise(ctx, 1)

    // Effects go through a gentle compressor, so a busy battle stays soft.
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

    // A longer stretch of pink noise for gusts and waves (made once).
    air = createPinkNoiseBuffer(ctx, 4)

    // Music: its own bus, its very top softened, silent until the voyage is
    // on. Open enough for the whistle's breath and the bell.
    const musicTone = ctx.createBiquadFilter()
    musicTone.type = 'lowpass'
    musicTone.frequency.value = 9000
    musicTone.connect(masterGain)
    musicBus = ctx.createGain()
    musicBus.gain.value = 0
    musicBus.connect(musicTone)

  }

  // Only a real user gesture (the shared runtime's listeners) may make the
  // context; per-frame telemetry before that must not.
  const baseUnlock = engine.unlock.bind(engine)
  engine.unlock = function () {
    gestured = true
    baseUnlock()
  }

  function ready() {
    if (!gestured) return null
    if (typeof document !== 'undefined' && document.hidden) return null
    const ctx = engine.ensureContext()
    // iOS Safari puts the context in 'interrupted' (a call, Siri, another
    // app's audio, the page coming back from the background); the shared
    // base only resumes a 'suspended' one, so the game would stay silent.
    if (ctx && ctx.state === 'interrupted') ctx.resume?.().catch?.(() => {})
    return ctx
  }

  /**
   * Start a voice in `pool`: `build(v, t)` makes its nodes through
   * `v.node` / `v.source` into `v.out`. Every node is disconnected when the
   * last source ends, when the voice is stolen and stopped, or when the pool
   * prunes it after its planned end. Returns false when it did not play.
   */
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
        } catch {
          // Already disconnected.
        }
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
        } catch {
          // A fake or closed context.
        }
        for (const s of sources) {
          try {
            s.stop(now + 0.04)
          } catch {
            // Not started or already stopped.
          }
        }
        // `ended` will disconnect; this is the safety net if it never comes.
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
    } catch {
      // A browser without some node feature: drop the sound, keep the game.
    }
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
    const [length, priority, play] = SOUNDS[sound.kind]
    const t = engine.ctx.currentTime + 0.005
    startVoice(sfxPool, sound.kind, t, length, priority, sfxBus, (v, at) => play(v, at, sound))
  }

  /** One gust, wave or creak, `{ kind, dur, strength, hz }` (see `audio-ambience.js`). */
  engine.playAmbience = function (event) {
    if (engine.muted || !ready() || !sfxBus) return
    const voice = AMBIENCE_VOICES[event?.kind]
    if (!voice) return
    const [priority, play] = voice
    const t = engine.ctx.currentTime + 0.005
    startVoice(sfxPool, event.kind, t, event.dur + 0.1, priority, sfxBus, (v, at) => play(v, at, event))
  }

  /* ── Music ─────────────────────────────────────────────────────────── */

  /** One note of the band (`composeBar`'s `{ voice, midi, length, vel }`) at `t`. */
  function playNote(note, t) {
    const voice = MUSIC_VOICES[note?.voice]
    if (!voice || !musicBus) return false
    const [priority, tail, play] = voice
    return startVoice(musicPool, note.voice, t, note.length + tail, priority, musicBus, (v, at) => play(v, at, note))
  }

  /** For the tests: play one note of the band now (on the music bus). */
  engine.playMusicNote = function (note) {
    if (engine.muted || !ready()) return false
    return playNote(note, engine.ctx.currentTime + 0.005)
  }

  /**
   * Bars are composed once their downbeat is within the lookahead, but each
   * note only gets its voice once its own time is: a voice is then a note
   * that is about to sound, so the pool counts what really plays at once.
   */
  function scheduleMusic(now) {
    if (!music.playing) {
      if (now - music.stoppedAt > MUSIC_RESTART_AFTER) {
        music.seed = (Math.random() * 4294967296) >>> 0
        music.bar = 0
      }
      music.playing = true
      music.pending = []
      music.nextBarAt = now + 0.15
    }
    // Fell far behind (a stalled frame, a resumed context): pick up from now
    // rather than play the missed bars and notes in a heap.
    if (music.nextBarAt < now - 0.1) {
      music.nextBarAt = now + 0.05
      music.pending = []
    }
    while (music.nextBarAt < now + MUSIC_LOOKAHEAD) {
      for (const note of composeBar(music.seed, music.bar)) {
        music.pending.push({ note, at: music.nextBarAt + note.beat * BEAT + Math.random() * 0.008 })
      }
      music.nextBarAt += barSeconds(music.bar)
      music.bar += 1
    }
    const later = []
    for (const p of music.pending) {
      if (p.at < now + MUSIC_LOOKAHEAD) playNote(p.note, Math.max(p.at, now))
      else later.push(p)
    }
    music.pending = later
  }

  function stopMusic(now) {
    if (music.playing) music.stoppedAt = now
    music.playing = false
    music.pending = []
  }

  engine.updateContinuous = function (telemetry) {
    if (!telemetry || !ready()) return
    const now = engine.ctx.currentTime

    if (!telemetry.active || engine.muted) {
      ambience = initialAmbience()
      musicBus?.gain.setTargetAtTime(0, now, 0.6)
      stopMusic(now)
      nextGullAt = Infinity
      return
    }

    // Wind and sea: single gusts and waves, never a constant bed.
    const planned = planAmbience(ambience, now, telemetry)
    ambience = planned.state
    for (const event of planned.events) engine.playAmbience(event)

    if (engine.musicMuted) {
      musicBus?.gain.setTargetAtTime(0, now, 0.6)
      stopMusic(now)
    } else if (engine.lowMemory) {
      stopMusic(now)
    } else {
      musicBus?.gain.setTargetAtTime(MUSIC_LEVEL, now, 0.8)
      scheduleMusic(now)
    }

    if (nextGullAt === Infinity) nextGullAt = now + 10 + Math.random() * 20
    if (now >= nextGullAt) {
      engine.playSfx('gull')
      nextGullAt = now + 18 + Math.random() * 30
    }
  }

  const baseSetMuted = engine.setMuted.bind(engine)
  engine.setMuted = function (nextMuted) {
    baseSetMuted(nextMuted)
    if (engine.muted) {
      sfxPool.clear()
      musicPool.clear()
      if (engine.ctx) stopMusic(engine.ctx.currentTime)
    }
  }

  // Music only (the music button in the HUD): the music bus falls silent and
  // its notes are dropped; sound effects and ambience are not touched.
  engine.setMusicMuted = function (nextMuted) {
    engine.musicMuted = Boolean(nextMuted)
    if (engine.musicMuted) {
      musicPool.clear()
      if (engine.ctx) {
        musicBus?.gain.setTargetAtTime(0, engine.ctx.currentTime, 0.1)
        stopMusic(engine.ctx.currentTime)
      }
    }
  }

  if (typeof document !== 'undefined' && document.addEventListener) {
    // Save the phone's battery and the audio thread while the game is out
    // of sight; the next frame after it is back resumes the context.
    document.addEventListener('visibilitychange', () => {
      if (!document.hidden || !engine.ctx) return
      stopMusic(engine.ctx.currentTime)
      engine.ctx.suspend?.().catch?.(() => {})
    })
    // Every button on the page gives a soft tick, except game controls
    // marked `data-no-click-sfx` (fire, steering, anchor): they have their
    // own sounds, so a tick on every tap would only clutter them.
    document.addEventListener(
      'click',
      (event) => {
        if (event.target?.closest?.('[data-no-click-sfx]')) return
        const el = event.target?.closest?.('button, [role="button"], a[href], summary, select, input[type="checkbox"], input[type="radio"]')
        if (el && !el.disabled) engine.playSfx('click')
      },
      { capture: true, passive: true },
    )
  }

  return engine
}
