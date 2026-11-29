/**
 * The sailing music of Brick Sails: a bright, playful pirate jig led by a
 * glockenspiel. Pure (no Web Audio): `audio.js` asks for the notes of each
 * bar just ahead of time and plays them on small synth voices. Tested in
 * `audio-music.test.mjs`.
 *
 * - 6/8 at a dotted-quarter pulse of 100 a minute (an eighth is 0.2 s, a
 *   bar 1.2 s), in D Dorian: the minor-with-a-bright-sixth mode of many sea
 *   shanties, sunny rather than spooky.
 * - One written 16-bar tune (`TUNE`: an A and a B strain of eight bars,
 *   19.2 s), whose last bar is a pickup back into its first, so it loops
 *   seamlessly. Chords: Dm, C, G, Am (i, VII, IV, v).
 * - Voices: `glock` (the lead, a glockenspiel / celesta bell), `harmony` (a
 *   softer celesta a third below), `bass` (plucked "oom"), `chord` (a short
 *   squeezebox "pah-pah" on the off-beats), `knock` (a woodblock) and `bell`
 *   (high sparkles).
 * - Passes of the loop change texture in a cycle of four (`PASS_KINDS`):
 *   full, shanty (with harmony and woodblock), full again, then a light
 *   breather (glockenspiel, soft bass and sparkles only). After each cycle
 *   (64 bars, about 77 s) the key steps D, G, C Dorian, always at a loop
 *   boundary.
 * - The first pass plays the tune as written; later passes add seeded
 *   ornaments on the weak eighths (neighbour notes, a passing note after a
 *   long one), while the strong beats stay put, so the tune is always
 *   recognisable but never quite verbatim.
 */

/** Seconds per eighth note: a dotted-quarter pulse of 100 per minute. */
export const EIGHTH = 0.2

/** Eighths per bar (6/8). */
export const STEPS_PER_BAR = 6

/** Seconds per bar. */
export const BAR_SECONDS = EIGHTH * STEPS_PER_BAR

/** Bars in one loop of the tune, and loops before the key moves. */
export const LOOP_BARS = 16
export const PASSES_PER_KEY = 4
export const KEY_BARS = LOOP_BARS * PASSES_PER_KEY

/** MIDI tonic (D4) and the key offsets (semitones) it moves through. */
export const TONIC = 62
export const KEYS = [0, 5, -2]

/** The Dorian mode, in semitones. */
export const DORIAN = [0, 2, 3, 5, 7, 9, 10]

/** Textures of the passes of the loop, in turn. */
export const PASS_KINDS = ['full', 'shanty', 'full', 'light']

/** Chord of each bar of the loop, as a scale degree (0 = i = Dm). */
export const CHORDS = [0, 0, 6, 6, 0, 3, 6, 0, 3, 3, 0, 0, 6, 6, 4, 0]

/**
 * The glockenspiel tune, one list per bar of `[step, degree, eighths]`:
 * degree 7 is the tonic an octave above `TONIC` (D5), 14 two octaves (D6).
 * Strong beats (steps 0 and 3) always land on a tone of the bar's chord.
 */
export const TUNE = [
  // A strain
  [[0, 11, 2], [2, 11, 1], [3, 11, 1], [4, 10, 1], [5, 9, 1]],
  [[0, 7, 2], [2, 9, 1], [3, 11, 3]],
  [[0, 10, 2], [2, 10, 1], [3, 10, 1], [4, 9, 1], [5, 8, 1]],
  [[0, 8, 2], [2, 10, 1], [3, 13, 3]],
  [[0, 11, 2], [2, 11, 1], [3, 11, 1], [4, 12, 1], [5, 13, 1]],
  [[0, 14, 2], [2, 13, 1], [3, 12, 2], [5, 11, 1]],
  [[0, 10, 1], [1, 11, 1], [2, 10, 1], [3, 8, 1], [4, 9, 1], [5, 8, 1]],
  [[0, 7, 2], [2, 9, 1], [3, 11, 2], [5, 13, 1]],
  // B strain
  [[0, 14, 2], [2, 14, 1], [3, 12, 2], [5, 10, 1]],
  [[0, 12, 1], [1, 13, 1], [2, 14, 1], [3, 14, 1], [4, 13, 1], [5, 12, 1]],
  [[0, 11, 2], [2, 9, 1], [3, 11, 2], [5, 14, 1]],
  [[0, 14, 2], [2, 13, 1], [3, 11, 3]],
  [[0, 10, 2], [2, 12, 1], [3, 13, 2], [5, 12, 1]],
  [[0, 10, 1], [1, 9, 1], [2, 8, 1], [3, 10, 3]],
  [[0, 11, 2], [2, 13, 1], [3, 15, 2], [5, 12, 1]],
  // The pickup (A, G) leads back into the first bar.
  [[0, 14, 3], [3, 11, 2], [5, 10, 1]],
]

/** Lowest and highest tune degree an ornament may reach. */
const DEGREE_RANGE = [7, 16]

/** Note ranges (MIDI) of each pitched voice, over all keys. */
export const RANGES = {
  bass: [36, 57],
  chord: [55, 74],
  glock: [72, 98],
  harmony: [67, 96],
  bell: [84, 104],
}

/** A small deterministic PRNG (mulberry32). */
export function rng(seed) {
  let a = seed >>> 0
  return function next() {
    a = (a + 0x6d2b79f5) >>> 0
    let t = a
    t = Math.imul(t ^ (t >>> 15), t | 1)
    t ^= t + Math.imul(t ^ (t >>> 7), t | 61)
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296
  }
}

function hash(seed, a, b = 0) {
  let h = (seed | 0) ^ Math.imul(a + 1, 0x9e3779b1) ^ Math.imul(b + 7, 0x85ebca77)
  h = Math.imul(h ^ (h >>> 16), 0x7feb352d)
  h = Math.imul(h ^ (h >>> 15), 0x846ca68b)
  return (h ^ (h >>> 16)) >>> 0
}

function pick(next, list) {
  return list[Math.floor(next() * list.length) % list.length]
}

export function midiToHz(midi) {
  return 440 * Math.pow(2, (midi - 69) / 12)
}

/** Texture of pass `pass` of the loop. */
export function passKind(pass) {
  return PASS_KINDS[((Math.floor(pass) % PASS_KINDS.length) + PASS_KINDS.length) % PASS_KINDS.length]
}

/** Key offset of `bar` (semitones from D). */
export function keyOf(bar) {
  return KEYS[Math.floor(Math.max(0, bar) / KEY_BARS) % KEYS.length]
}

/** Semitone (from the tonic) of scale degree `d` (may exceed an octave). */
function degreeSemis(d) {
  const oct = Math.floor(d / 7)
  return DORIAN[((d % 7) + 7) % 7] + 12 * oct
}

/** MIDI note of tune degree `d` in key `key`. */
export function degreeMidi(d, key) {
  return TONIC + key + degreeSemis(d)
}

/** Whether `midi` is in the Dorian mode of `key`. */
export function inMode(midi, key) {
  return DORIAN.includes((((midi - TONIC - key) % 12) + 12) % 12)
}

function fit(midi, [lo, hi]) {
  let m = midi
  while (m < lo) m += 12
  while (m > hi) m -= 12
  return m
}

/** The triad on scale degree `root`, voiced from `low` up, in `key`. */
function triad(key, root, low) {
  return [root, root + 2, root + 4].map((d) => {
    let m = degreeMidi(d, key)
    while (m < low) m += 12
    while (m >= low + 12) m -= 12
    return m
  })
}

const clampDegree = (d) => (d < DEGREE_RANGE[0] ? DEGREE_RANGE[0] + 1 : d > DEGREE_RANGE[1] ? DEGREE_RANGE[1] - 1 : d)

/**
 * The tune notes of loop bar `inLoop` on pass `pass`: `[step, degree,
 * eighths, ornament]`. Pass 0 is as written; later ones are ornamented on
 * weak eighths only.
 */
export function tuneBar(seed, pass, inLoop) {
  const written = TUNE[inLoop]
  if (pass <= 0) return written.map(([s, d, len]) => [s, d, len, false])
  const next = rng(hash(seed, pass * LOOP_BARS + inLoop, 5))
  const taken = new Set(written.map(([s]) => s))
  const notes = []
  for (const [step, degree, len] of written) {
    const strong = step === 0 || step === 3
    if (!strong && next() < 0.25) {
      notes.push([step, clampDegree(degree + pick(next, [-1, 1])), len, true])
    } else {
      notes.push([step, degree, len, false])
    }
    // A passing note after a long one, toward the next written note.
    if (len >= 2 && !taken.has(step + 1) && step + 1 < STEPS_PER_BAR && next() < 0.2) {
      notes.push([step + 1, clampDegree(degree + pick(next, [-1, 1, 2])), len - 1, true])
      notes[notes.length - 2][2] = 1
    }
  }
  return notes
}

/**
 * The notes of `bar`: a list of `{ step, voice, midi, length, vel }`, where
 * `step` is the eighth (0..5) the note starts on, `length` its ring in
 * seconds and `vel` its loudness (0..1). `chord` has a list of three notes
 * for `midi`; `knock` (unpitched) has `midi: null`.
 */
export function composeBar(seed, bar) {
  const b = Math.max(0, Math.floor(bar))
  const key = keyOf(b)
  const pass = Math.floor(b / LOOP_BARS)
  const inLoop = b % LOOP_BARS
  const kind = passKind(pass)
  const root = CHORDS[inLoop]
  const next = rng(hash(seed, b, 3))
  const events = []
  const chord = triad(key, root, 57)
  const bassRoot = fit(degreeMidi(root, key) - 24, RANGES.bass)
  const bassFifth = fit(degreeMidi(root + 4, key) - 24, RANGES.bass)
  const phraseEnd = inLoop % 4 === 3
  const light = kind === 'light'

  for (const [step, degree, len, ornament] of tuneBar(seed, pass, inLoop)) {
    const strong = step === 0 || step === 3
    const last = phraseEnd && step === 3
    events.push({
      step,
      voice: 'glock',
      midi: degreeMidi(degree, key),
      length: last ? 1.6 : Math.min(1.4, 0.55 + 0.2 * len),
      vel: (strong ? 0.8 : ornament ? 0.5 : 0.62) * (light ? 0.75 : 1),
    })
    if (kind === 'shanty' && strong) {
      events.push({ step, voice: 'harmony', midi: degreeMidi(degree - 2, key), length: 0.9, vel: 0.45 })
    }
  }

  if (light) {
    events.push({ step: 0, voice: 'bass', midi: bassRoot, length: 1.0, vel: 0.5 })
    if (phraseEnd) events.push({ step: 4, voice: 'bell', midi: fit(pick(next, chord) + 24, RANGES.bell), length: 1.2, vel: 0.45 })
    return events
  }

  events.push({ step: 0, voice: 'bass', midi: bassRoot, length: 0.45, vel: 0.85 })
  events.push({ step: 3, voice: 'bass', midi: next() < 0.7 ? bassFifth : bassRoot, length: 0.4, vel: 0.7 })
  events.push({ step: 2, voice: 'chord', midi: chord, length: 0.16, vel: 0.55 })
  events.push({ step: 5, voice: 'chord', midi: chord, length: 0.16, vel: 0.48 })
  if (kind === 'shanty') {
    events.push({ step: 0, voice: 'knock', midi: null, length: 0.06, vel: 0.7 })
    events.push({ step: 3, voice: 'knock', midi: null, length: 0.06, vel: 0.5 })
  }
  return events
}
