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
 * - Voices: `glock` (the jig lead, a glockenspiel / celesta bell), `whistle`
 *   (the shanty lead, a breathy tin whistle), `harmony` (a softer celesta a
 *   third below), `bass` (plucked "oom"), `chord` (a short squeezebox
 *   "pah-pah" on the off-beats), `knock` (a woodblock), `snare` (a small
 *   field snare, shanty sections only) and `bell` (high sparkles).
 * - Passes of the loop change texture in a cycle of four (`PASS_KINDS`):
 *   full, shanty (with harmony and woodblock), full again, then a light
 *   breather (glockenspiel, soft bass and sparkles only). After each key
 *   cycle (four jig passes and two shanty sections, see below) the key
 *   steps D, G, C Dorian, always at a section boundary.
 * - The first pass plays the tune as written; later passes add seeded
 *   ornaments on the weak eighths (neighbour notes, a passing note after a
 *   long one), while the strong beats stay put, so the tune is always
 *   recognisable but never quite verbatim.
 * - Shanty sections (`SCHEDULE`, `SHANTIES`): after every second jig pass a
 *   16-bar "heave" section plays a traditional sea shanty (public domain,
 *   written here as note data) in 2/4. The bar stays 1.2 s, so the beat is
 *   the jig's dotted quarter (100 a minute), but it splits in two eighths
 *   instead of three: a clear change of feel, with no tempo jump. Each key
 *   cycle is jig, jig, shanty, jig, jig, shanty (96 bars, about 115 s), and
 *   the key still moves only at the end of a cycle. In a shanty bar `step`
 *   counts in jig eighths too, so a 2/4 sixteenth is 0.75 of a step.
 * - A shanty is led by a tin whistle (sung shanties are usually backed by a
 *   whistle, fiddle or squeezebox; the squeezebox already plays the
 *   off-beats) and kept steady by a snare: a backbeat on beat two of every
 *   2/4 bar (so beats two and four of each pair of bars, with the woodblock),
 *   and a soft ghost note a sixteenth before the last beat of each phrase.
 */

/** Seconds per eighth note: a dotted-quarter pulse of 100 per minute. */
export const EIGHTH = 0.2

/** Eighths per bar (6/8). */
export const STEPS_PER_BAR = 6

/** Seconds per bar. */
export const BAR_SECONDS = EIGHTH * STEPS_PER_BAR

/** Bars in one loop of the tune, and jig loops before the key moves. */
export const LOOP_BARS = 16
export const PASSES_PER_KEY = 4

/**
 * The sections of one key cycle, each `LOOP_BARS` long: a jig pass, or a
 * `heave` section playing a shanty. Four jig passes, so `PASS_KINDS` still
 * rotates once per key.
 */
export const SCHEDULE = ['jig', 'jig', 'heave', 'jig', 'jig', 'heave']

/** Bars in one key cycle: the key moves after this many. */
export const KEY_BARS = LOOP_BARS * SCHEDULE.length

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

/** Sixteenths per 2/4 shanty bar, and jig steps (eighths) per sixteenth. */
export const UNITS_PER_BAR = 8
export const STEP_PER_UNIT = STEPS_PER_BAR / UNITS_PER_BAR

/**
 * The shanties, traditional and public domain, written down here from the
 * traditional tune (no recording, arrangement or lyric is used). Each has
 * `bars`, one list per 2/4 bar of `[unit, degree, sixteenths]` (degrees as
 * in `TUNE`: 7 is D5, 6 the C below it), the chord of each bar (a scale
 * degree, as in `CHORDS`), the degree of its home note (`home`), and the
 * first bar of the crew's "response" (`response`: lead with harmony; the
 * bars before it are the "call", a lone lead). A phrase is 8 or 16 bars;
 * one of 8 plays twice per section.
 *
 * Only tunes whose traditional melody is known well enough to write down
 * note for note are here; the others of the allowed list ("Haul Away Joe",
 * "Leave Her Johnny", "Johnny I Hardly Knew Ya", "Randy Dandy O") can be
 * added the same way from a traditional transcription.
 */
export const SHANTIES = [
  {
    // "What Shall We Do with the Drunken Sailor", D Dorian: verse, then
    // chorus ("Way hay and up she rises ... early in the morning").
    name: 'Drunken Sailor',
    home: 7,
    response: 8,
    bars: [
      // Verse
      [[0, 11, 2], [2, 11, 1], [3, 11, 1], [4, 11, 2], [6, 11, 1], [7, 11, 1]],
      [[0, 11, 2], [2, 7, 2], [4, 9, 2], [6, 11, 2]],
      [[0, 10, 2], [2, 10, 1], [3, 10, 1], [4, 10, 2], [6, 10, 1], [7, 10, 1]],
      [[0, 10, 2], [2, 6, 2], [4, 8, 2], [6, 10, 2]],
      [[0, 11, 2], [2, 11, 1], [3, 11, 1], [4, 11, 2], [6, 11, 1], [7, 11, 1]],
      [[0, 11, 2], [2, 12, 2], [4, 13, 2], [6, 14, 2]],
      [[0, 13, 2], [2, 11, 2], [4, 10, 2], [6, 8, 2]],
      [[0, 7, 4], [4, 7, 4]],
      // Chorus
      [[0, 11, 4], [4, 11, 4]],
      [[0, 11, 2], [2, 7, 2], [4, 9, 2], [6, 11, 2]],
      [[0, 10, 4], [4, 10, 4]],
      [[0, 10, 2], [2, 6, 2], [4, 8, 2], [6, 10, 2]],
      [[0, 11, 4], [4, 11, 4]],
      [[0, 11, 2], [2, 12, 2], [4, 13, 2], [6, 14, 2]],
      [[0, 13, 2], [2, 11, 2], [4, 10, 2], [6, 8, 2]],
      [[0, 7, 4], [4, 7, 4]],
    ],
    chords: [0, 0, 6, 6, 0, 0, 6, 0, 0, 0, 6, 6, 0, 0, 6, 0],
  },
]

/** Lowest and highest tune degree an ornament may reach. */
const DEGREE_RANGE = [7, 16]

/** Note ranges (MIDI) of each pitched voice, over all keys. */
export const RANGES = {
  bass: [36, 57],
  chord: [55, 74],
  glock: [72, 98],
  whistle: [72, 98],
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
 * Where `bar` falls: `{ kind, key, pass, heave, inSection }`. `pass` counts
 * jig passes from the start (so `passKind(pass)` is its texture), `heave`
 * counts shanty sections, `inSection` is the bar within its section.
 */
export function sectionOf(bar) {
  const b = Math.max(0, Math.floor(bar))
  const cycle = Math.floor(b / KEY_BARS)
  const slot = Math.floor((b % KEY_BARS) / LOOP_BARS)
  const before = SCHEDULE.slice(0, slot)
  const jigsBefore = before.filter((k) => k === 'jig').length
  return {
    kind: SCHEDULE[slot],
    key: keyOf(b),
    pass: cycle * PASSES_PER_KEY + jigsBefore,
    heave: cycle * (SCHEDULE.length - PASSES_PER_KEY) + (slot - jigsBefore),
    inSection: b % LOOP_BARS,
  }
}

/** The shanty that heave section `heave` plays. */
export function shantyOf(heave) {
  return SHANTIES[heave % SHANTIES.length]
}

/** Bars per shanty phrase: the snare's ghost note marks the end of each. */
export const PHRASE_BARS = 8

/**
 * Octave (in degrees: 0, 7 or -7) that keeps the whole of `shanty`, and its
 * harmony a third below, inside the whistle and harmony ranges in `key`.
 */
export function shantyShift(shanty, key) {
  const degrees = shanty.bars.flat().map(([, d]) => d)
  const fits = (shift) =>
    degrees.every((d) => {
      const m = degreeMidi(d + shift, key)
      const h = degreeMidi(d + shift - 2, key)
      return m >= RANGES.whistle[0] && m <= RANGES.whistle[1] && h >= RANGES.harmony[0] && h <= RANGES.harmony[1]
    })
  return [0, 7, -7].find(fits) ?? 0
}

/**
 * Bar `inSection` of a heave section playing `shanty` in `key`: the whistle
 * lead as written (a sung tune is steady, so no ornaments), a harmony a third
 * below on the beats of the response bars, a duple "oom-pah" bass, squeezebox
 * stabs on the off-beat eighths, a woodblock and a snare on the heave (beat
 * two), and a ghost snare a sixteenth before the last beat of each phrase.
 * A whistle note is held for its written length (less a breath), not rung.
 */
function heaveBar(shanty, key, inSection) {
  const i = inSection % shanty.bars.length
  const shift = shantyShift(shanty, key)
  const response = i >= shanty.response
  const phraseEnd = i === shanty.bars.length - 1
  const phraseLast = i % PHRASE_BARS === PHRASE_BARS - 1
  const root = shanty.chords[i]
  const chord = triad(key, root, 57)
  const events = []
  for (const [unit, degree, len] of shanty.bars[i]) {
    const beat = unit === 0 || unit === 4
    events.push({
      step: unit * STEP_PER_UNIT,
      voice: 'whistle',
      midi: degreeMidi(degree + shift, key),
      length: phraseEnd && unit === 4 ? 0.62 : Math.max(0.08, len * STEP_PER_UNIT * EIGHTH - 0.03),
      vel: beat ? 0.8 : 0.6,
    })
    if (response && beat) {
      events.push({ step: unit * STEP_PER_UNIT, voice: 'harmony', midi: degreeMidi(degree + shift - 2, key), length: 0.6, vel: 0.42 })
    }
  }
  events.push({ step: 0, voice: 'bass', midi: fit(degreeMidi(root, key) - 24, RANGES.bass), length: 0.4, vel: 0.85 })
  events.push({ step: 4 * STEP_PER_UNIT, voice: 'bass', midi: fit(degreeMidi(root + 4, key) - 24, RANGES.bass), length: 0.35, vel: 0.7 })
  events.push({ step: 2 * STEP_PER_UNIT, voice: 'chord', midi: chord, length: 0.14, vel: 0.5 })
  events.push({ step: 6 * STEP_PER_UNIT, voice: 'chord', midi: chord, length: 0.14, vel: 0.45 })
  events.push({ step: 4 * STEP_PER_UNIT, voice: 'knock', midi: null, length: 0.07, vel: 0.75 })
  events.push({ step: 4 * STEP_PER_UNIT, voice: 'snare', midi: null, length: 0.16, vel: 0.7 })
  if (phraseLast) events.push({ step: 3 * STEP_PER_UNIT, voice: 'snare', midi: null, length: 0.08, vel: 0.22 })
  return events
}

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
 * `step` is the jig eighth (0..5, fractional in a shanty bar) the note
 * starts on, `length` its ring in seconds and `vel` its loudness (0..1). `chord` has a list of three notes
 * for `midi`; `knock` and `snare` (unpitched) have `midi: null`.
 */
export function composeBar(seed, bar) {
  const b = Math.max(0, Math.floor(bar))
  const section = sectionOf(b)
  const key = section.key
  if (section.kind === 'heave') return heaveBar(shantyOf(section.heave), key, section.inSection)
  const pass = section.pass
  const inLoop = section.inSection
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
