/**
 * The sailing music of Brick Sails: traditional sea shanties played by a
 * small procedural band. Pure (no Web Audio): `audio.js` asks for the notes
 * of each bar just ahead of time and plays them on small synth voices.
 * Tested in `audio-music.test.mjs`.
 *
 * - The tunes (`SHANTIES`) are traditional and written here as note data
 *   from the traditional melody: no recording, arrangement or lyric is used.
 *   Only tunes known well enough to write down note for note are here; the
 *   others asked for are listed, with the reason, in `NOT_INCLUDED`.
 * - A shanty keeps its own meter (`meter` beats a bar, 2 for 2/4) at one
 *   shanty tempo (`BPM`), so the "heave" stays the same across the cycle.
 * - The band, one voice per part (`VOICES`):
 *   - `whistle` or `fiddle`: the lead, the tune as written;
 *   - `harmony`: a softer second fiddle a third below the tune, on the beats;
 *   - `bass`: a plucked bass, root on the first beat, fifth on the second;
 *   - `chord`: a squeezebox "pah" on the off-beat eighths;
 *   - `snare`: a backbeat on beat two (two and four over a pair of 2/4
 *     bars), with a soft ghost hit on the last sixteenth of each bar;
 *   - `bodhran`: a low frame-drum pulse on the first beat and the last
 *     eighth, the pull of the shanty;
 *   - `knock` (woodblock) and `bell`: sparse accents at phrase ends and at
 *     the start and end of a section.
 * - The cycle (`CYCLE`): each entry is one section with a clear start (a
 *   one-bar count-in of drum and squeezebox), the tune twice (the first time
 *   the harmony joins only on the response, the second time it plays
 *   throughout, with woodblock accents) and a clear end (a held home chord
 *   with the bell, then a bar of rest). The last section's rest leads
 *   straight back into the first section's count-in, so the cycle loops.
 * - Deterministic: the same seed and bar always give the same notes. The
 *   seed only moves the woodblock and bell accents, never the tune.
 */

/** Shanty tempo, beats (quarter notes) a minute, and seconds per beat. */
export const BPM = 112
export const BEAT = 60 / BPM

/** Sixteenths per beat, and seconds per sixteenth. */
export const UNITS_PER_BEAT = 4
export const UNIT = BEAT / UNITS_PER_BEAT

/** MIDI tonic of key offset 0 (D4). */
export const TONIC = 62

/** The modes a shanty may be in, in semitones from its tonic. */
export const MODES = {
  dorian: [0, 2, 3, 5, 7, 9, 10],
  aeolian: [0, 2, 3, 5, 7, 8, 10],
  ionian: [0, 2, 4, 5, 7, 9, 11],
  mixolydian: [0, 2, 4, 5, 7, 9, 10],
}

/**
 * The shanties. Each has its `meter` (beats a bar), its `mode`, `bars` (one
 * list per bar of `[unit, degree, sixteenths]`: degree 7 is the tonic an
 * octave above `TONIC`, 6 the step below it), the chord of each bar (a scale
 * degree, 0 = i), the degree of its home note (`home`) and the first bar of
 * the response (`response`; the harmony joins there on the first time
 * through). `confidence` is how sure the transcription is of the melody:
 * only `high` ones are included.
 */
export const SHANTIES = [
  {
    // "What Shall We Do with the Drunken Sailor": a stamp-and-go / windlass
    // shanty, D Dorian, verse then chorus.
    name: 'Drunken Sailor',
    confidence: 'high',
    meter: 2,
    mode: 'dorian',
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
  {
    // "Leave Her Johnny": a halyard / pump shanty, Ionian (major), 4/4,
    // call and response verse then chorus.
    name: 'Leave Her Johnny',
    confidence: 'high',
    meter: 4,
    mode: 'ionian',
    home: 7,
    response: 2,
    bars: [
      // Verse call
      [[0, 9, 2], [2, 11, 2], [4, 11, 4], [8, 11, 2], [10, 11, 2], [12, 12, 4]],
      [[0, 11, 4], [4, 9, 4], [8, 7, 8]],
      // Response ("Leave her, Johnny, leave her!")
      [[0, 10, 4], [4, 10, 2], [6, 9, 2], [8, 8, 4], [12, 9, 4]],
      [[0, 8, 8], [8, 8, 8]],
      // Verse call 2
      [[0, 9, 2], [2, 11, 2], [4, 11, 4], [8, 11, 2], [10, 11, 2], [12, 12, 4]],
      [[0, 11, 4], [4, 9, 4], [8, 7, 8]],
      // Response 2
      [[0, 10, 4], [4, 10, 2], [6, 9, 2], [8, 8, 4], [12, 9, 4]],
      [[0, 7, 8], [8, 7, 8]],
      // Chorus
      [[0, 12, 4], [4, 12, 4], [8, 11, 4], [12, 9, 4]],
      [[0, 11, 4], [4, 9, 4], [8, 7, 8]],
      [[0, 12, 4], [4, 12, 4], [8, 11, 4], [12, 9, 4]],
      [[0, 8, 8], [8, 8, 8]],
      [[0, 9, 2], [2, 11, 2], [4, 11, 4], [8, 11, 2], [10, 11, 2], [12, 12, 4]],
      [[0, 11, 4], [4, 9, 4], [8, 7, 8]],
      [[0, 10, 4], [4, 10, 2], [6, 9, 2], [8, 8, 4], [12, 8, 4]],
      [[0, 7, 8], [8, 7, 8]],
    ],
    chords: [0, 0, 3, 4, 0, 0, 3, 0, 3, 0, 3, 4, 0, 0, 3, 0],
  },
  {
    // "Haul Away Joe": a short-drag shanty, Aeolian (natural minor), 2/4.
    name: 'Haul Away Joe',
    confidence: 'high',
    meter: 2,
    mode: 'aeolian',
    home: 7,
    response: 4,
    bars: [
      [[0, 7, 4], [4, 7, 2], [6, 9, 2]],
      [[0, 11, 4], [4, 11, 2], [6, 10, 2]],
      [[0, 9, 4], [4, 10, 2], [6, 9, 2]],
      [[0, 8, 4], [4, 6, 4]],
      [[0, 7, 4], [4, 7, 2], [6, 9, 2]],
      [[0, 11, 4], [4, 11, 2], [6, 10, 2]],
      [[0, 9, 2], [2, 8, 2], [4, 8, 4]],
      [[0, 7, 4], [4, 7, 4]],
      [[0, 9, 4], [4, 9, 2], [6, 10, 2]],
      [[0, 11, 4], [4, 11, 4]],
      [[0, 10, 4], [4, 10, 2], [6, 9, 2]],
      [[0, 8, 4], [4, 7, 4]],
      [[0, 7, 4], [4, 7, 2], [6, 9, 2]],
      [[0, 11, 4], [4, 11, 2], [6, 10, 2]],
      [[0, 9, 2], [2, 8, 2], [4, 6, 4]],
      [[0, 7, 4], [4, 7, 4]],
    ],
    chords: [0, 0, 5, 6, 0, 0, 6, 0, 2, 2, 6, 0, 0, 0, 6, 0],
  },
  {
    // "Randy Dandy-O": a capstan shanty, Dorian, 2/4.
    name: 'Randy Dandy-O',
    confidence: 'high',
    meter: 2,
    mode: 'dorian',
    home: 7,
    response: 4,
    bars: [
      [[0, 7, 2], [2, 7, 2], [4, 9, 2], [6, 10, 2]],
      [[0, 11, 4], [4, 11, 4]],
      [[0, 10, 2], [2, 9, 2], [4, 8, 2], [6, 6, 2]],
      [[0, 7, 4], [4, 7, 4]],
      [[0, 11, 4], [4, 11, 4]],
      [[0, 12, 2], [2, 11, 2], [4, 10, 4]],
      [[0, 9, 4], [4, 8, 4]],
      [[0, 7, 4], [4, 7, 4]],
      [[0, 7, 2], [2, 7, 2], [4, 9, 2], [6, 10, 2]],
      [[0, 11, 4], [4, 11, 4]],
      [[0, 10, 2], [2, 9, 2], [4, 8, 2], [6, 6, 2]],
      [[0, 7, 4], [4, 7, 4]],
      [[0, 9, 2], [2, 10, 2], [4, 11, 4]],
      [[0, 12, 2], [2, 11, 2], [4, 10, 4]],
      [[0, 9, 2], [2, 8, 2], [4, 6, 4]],
      [[0, 7, 4], [4, 7, 4]],
    ],
    chords: [0, 0, 6, 0, 0, 3, 6, 0, 0, 0, 6, 0, 2, 3, 6, 0],
  },
  {
    // "Fish in the Sea": a traditional halyard shanty, Ionian (major), 4/4.
    name: 'Fish in the Sea',
    confidence: 'high',
    meter: 4,
    mode: 'ionian',
    home: 7,
    response: 2,
    bars: [
      [[0, 7, 2], [2, 9, 2], [4, 11, 4], [8, 11, 4], [12, 12, 2], [14, 11, 2]],
      [[0, 9, 4], [4, 7, 4], [8, 7, 8]],
      [[0, 10, 4], [4, 10, 4], [8, 12, 4], [12, 10, 4]],
      [[0, 9, 4], [4, 8, 4], [8, 8, 8]],
      [[0, 7, 2], [2, 9, 2], [4, 11, 4], [8, 11, 4], [12, 12, 2], [14, 11, 2]],
      [[0, 9, 4], [4, 7, 4], [8, 7, 8]],
      [[0, 8, 4], [4, 9, 4], [8, 10, 4], [12, 8, 4]],
      [[0, 7, 8], [8, 7, 8]],
    ],
    chords: [0, 0, 3, 4, 0, 0, 4, 0],
  },
]

/**
 * Tunes that were asked for but are left out, with the reason. A tune is
 * written down only when its traditional melody is known note for note;
 * none is ever made up under a traditional title.
 */
export const NOT_INCLUDED = [
  { name: 'Johnny I Hardly Knew Ya', confidence: 'medium', reason: 'only the opening phrase is certain, not the whole tune' },
  { name: 'Pique la Baleine', confidence: 'low', reason: 'the traditional melody is not known note for note here' },
  { name: 'The Wellerman', confidence: 'low', reason: 'the tune known today comes from a modern collection and arrangement; no older traditional melody can be given with confidence' },
]

/** Bars of the count-in, times through the tune, and bars of the ending. */
export const INTRO_BARS = 1
export const PASSES = 2
export const TAG_BARS = 2

/**
 * The cycle: one section per entry, `{ shanty, key, lead }`: the shanty (an
 * index in `SHANTIES`), the key offset in semitones from D, and the lead
 * voice. All shanties are included, alternating whistle and fiddle leads in
 * comfortable keys.
 */
export const CYCLE = [
  { shanty: 0, key: 0, lead: 'whistle' },
  { shanty: 1, key: 5, lead: 'fiddle' },
  { shanty: 2, key: -2, lead: 'whistle' },
  { shanty: 3, key: 2, lead: 'fiddle' },
  { shanty: 4, key: 0, lead: 'whistle' },
]

/** Note ranges (MIDI) of each pitched voice, over all keys. */
export const RANGES = {
  whistle: [72, 98],
  fiddle: [62, 96],
  harmony: [57, 93],
  bass: [36, 57],
  chord: [55, 74],
  bell: [84, 104],
}

/** Every voice a note may ask for; `null` midi for the unpitched ones. */
export const VOICES = ['whistle', 'fiddle', 'harmony', 'bass', 'chord', 'snare', 'bodhran', 'knock', 'bell']
export const UNPITCHED = ['snare', 'bodhran', 'knock']

/** Bars in section `entry` of the cycle. */
export function sectionBars(entry) {
  return INTRO_BARS + PASSES * SHANTIES[entry.shanty].bars.length + TAG_BARS
}

/** Bars in one whole cycle. */
export const CYCLE_BARS = CYCLE.reduce((sum, entry) => sum + sectionBars(entry), 0)

/** Seconds in one bar of section `entry`. */
function entryBarSeconds(entry) {
  return SHANTIES[entry.shanty].meter * BEAT
}

/** Seconds in one whole cycle. */
export const CYCLE_SECONDS = CYCLE.reduce((sum, entry) => sum + sectionBars(entry) * entryBarSeconds(entry), 0)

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

export function midiToHz(midi) {
  return 440 * Math.pow(2, (midi - 69) / 12)
}

/** MIDI note of scale degree `d` (may pass an octave) of `mode` in `key`. */
export function degreeMidi(d, key, mode = 'dorian') {
  const steps = MODES[mode]
  const oct = Math.floor(d / 7)
  return TONIC + key + steps[((d % 7) + 7) % 7] + 12 * oct
}

/** Whether `midi` is in `mode` of `key`. */
export function inMode(midi, key, mode = 'dorian') {
  return MODES[mode].includes((((midi - TONIC - key) % 12) + 12) % 12)
}

function fit(midi, [lo, hi]) {
  let m = midi
  while (m < lo) m += 12
  while (m > hi) m -= 12
  return m
}

/** The triad on scale degree `root`, voiced from `low` up. */
function triad(key, mode, root, low) {
  return [root, root + 2, root + 4].map((d) => {
    let m = degreeMidi(d, key, mode)
    while (m < low) m += 12
    while (m >= low + 12) m -= 12
    return m
  })
}

/**
 * Where `bar` falls in the cycle: `{ index, entry, shanty, key, part,
 * pass, inTune, inSection, cycle }`. `part` is `intro`, `tune` or `tag`;
 * `pass` the time through the tune (0 or 1) and `inTune` the tune bar.
 */
export function sectionOf(bar) {
  const b = Math.max(0, Math.floor(bar))
  const cycle = Math.floor(b / CYCLE_BARS)
  let rest = b % CYCLE_BARS
  let index = 0
  while (rest >= sectionBars(CYCLE[index])) {
    rest -= sectionBars(CYCLE[index])
    index += 1
  }
  const entry = CYCLE[index]
  const shanty = SHANTIES[entry.shanty]
  const tuneBars = PASSES * shanty.bars.length
  const inSection = rest
  let part = 'tag'
  if (rest < INTRO_BARS) part = 'intro'
  else if (rest < INTRO_BARS + tuneBars) part = 'tune'
  const inPlay = rest - INTRO_BARS
  return {
    index,
    entry,
    shanty,
    key: entry.key,
    part,
    pass: part === 'tune' ? Math.floor(inPlay / shanty.bars.length) : -1,
    inTune: part === 'tune' ? inPlay % shanty.bars.length : -1,
    inSection,
    cycle,
  }
}

/** Starting bar in the cycle for `seed`, so different voyages begin on different shanties. */
export function startBarForSeed(seed) {
  const index = hash(seed, 0, 17) % CYCLE.length
  let bar = 0
  for (let i = 0; i < index; i++) bar += sectionBars(CYCLE[i])
  return bar
}

/** Seconds in `bar`: its shanty's meter at the shanty tempo. */
export function barSeconds(bar) {
  return entryBarSeconds(sectionOf(bar).entry)
}

/**
 * Octave (in degrees: 0, 7 or -7) that keeps the whole of `shanty`, and its
 * harmony a third below, inside the ranges of `lead` and `harmony` in `key`.
 */
export function shantyShift(shanty, key, lead = 'whistle') {
  const degrees = shanty.bars.flat().map(([, d]) => d)
  const inRange = (m, [lo, hi]) => m >= lo && m <= hi
  const fits = (shift) =>
    degrees.every(
      (d) =>
        inRange(degreeMidi(d + shift, key, shanty.mode), RANGES[lead]) &&
        inRange(degreeMidi(d + shift - 2, key, shanty.mode), RANGES.harmony),
    )
  return [0, 7, -7].find(fits) ?? 0
}

/** A note: `beat` is where it starts in the bar (in beats, may be fractional). */
const note = (unit, voice, midi, length, vel) => ({ beat: unit / UNITS_PER_BEAT, voice, midi, length, vel })

/** The count-in: drum on the beats, squeezebox off-beats, a snare pickup. */
function introBar(shanty, key) {
  const units = shanty.meter * UNITS_PER_BEAT
  const chord = triad(key, shanty.mode, 0, 57)
  const events = []
  for (let beat = 0; beat < shanty.meter; beat++) {
    const u = beat * UNITS_PER_BEAT
    events.push(note(u, 'bodhran', null, 0.3, beat === 0 ? 0.9 : 0.65))
    events.push(note(u + 2, 'chord', chord, 0.14, 0.4))
  }
  events.push(note(units - 2, 'snare', null, 0.06, 0.25))
  events.push(note(units - 1, 'snare', null, 0.06, 0.4))
  return events
}

/**
 * One bar of the tune: the lead as written (held for its written length,
 * less a breath), the harmony a third below on the beats (the response
 * only, the first time through), bass root and fifth, squeezebox off-beats,
 * bodhran pulse, snare backbeat and ghost, and sparse accents.
 */
function tuneBar(seed, shanty, entry, pass, i, bar) {
  const { key, lead } = entry
  const mode = shanty.mode
  const shift = shantyShift(shanty, key, lead)
  const units = shanty.meter * UNITS_PER_BEAT
  const root = shanty.chords[i]
  const chord = triad(key, mode, root, 57)
  const harmonised = pass > 0 || i >= shanty.response
  const lift = pass > 0 ? 0.06 : 0
  const events = []
  for (const [unit, degree, len] of shanty.bars[i]) {
    const onBeat = unit % UNITS_PER_BEAT === 0
    const downbeat = unit === 0
    const leadVel = (downbeat ? 0.86 : onBeat ? 0.78 : 0.62) + lift
    events.push(note(unit, lead, degreeMidi(degree + shift, key, mode), Math.max(0.08, len * UNIT - 0.03), Math.min(1, leadVel)))
    if (harmonised && onBeat) {
      events.push(note(unit, 'harmony', degreeMidi(degree + shift - 2, key, mode), Math.max(0.1, Math.min(len, 4) * UNIT - 0.04), pass > 0 ? 0.48 : 0.38))
    }
  }
  for (let beat = 0; beat < shanty.meter; beat++) {
    const u = beat * UNITS_PER_BEAT
    const degree = beat % 2 === 0 ? root : root + 4
    events.push(note(u, 'bass', fit(degreeMidi(degree, key, mode) - 24, RANGES.bass), 0.38, beat % 2 === 0 ? 0.85 : 0.72))
    events.push(note(u + 2, 'chord', chord, 0.14, (beat % 2 === 0 ? 0.52 : 0.44) + lift))
    if (beat % 2 === 1) events.push(note(u, 'snare', null, 0.16, 0.7 + lift))
  }
  events.push(note(0, 'bodhran', null, 0.28, 0.92))
  if (pass > 0 && shanty.meter >= 2) events.push(note(UNITS_PER_BEAT, 'bodhran', null, 0.22, 0.48))
  events.push(note(units - 2, 'bodhran', null, 0.2, 0.52))
  events.push(note(units - 1, 'snare', null, 0.06, 0.22))
  // Accents: the bell opens the section, the woodblock marks the second
  // time's phrase ends (its place moved by the seed).
  if (pass === 0 && i === 0) events.push(note(0, 'bell', fit(degreeMidi(shanty.home, key, mode) + 12, RANGES.bell), 1.2, 0.5))
  if (pass > 0 && i % 4 === 3) {
    const next = rng(hash(seed, bar % CYCLE_BARS, 3))
    events.push(note(next() < 0.5 ? 2 : 6, 'knock', null, 0.07, 0.6))
  }
  return events
}

/** The ending: the home chord held under the lead and the bell, then rest. */
function tagBar(seed, shanty, entry, k, bar) {
  if (k > 0) return []
  const { key, lead } = entry
  const mode = shanty.mode
  const shift = shantyShift(shanty, key, lead)
  const hold = shanty.meter * BEAT
  const home = shanty.home + shift
  const next = rng(hash(seed, bar % CYCLE_BARS, 9))
  const bellDegree = shanty.home + [0, 2, 4][Math.floor(next() * 3) % 3]
  return [
    note(0, lead, degreeMidi(home, key, mode), hold, 0.75),
    note(0, 'harmony', degreeMidi(home - 2, key, mode), hold, 0.4),
    note(0, 'bass', fit(degreeMidi(0, key, mode) - 24, RANGES.bass), hold, 0.85),
    note(0, 'chord', triad(key, mode, 0, 57), hold * 0.8, 0.5),
    note(0, 'bodhran', null, 0.4, 1),
    note(0, 'bell', fit(degreeMidi(bellDegree, key, mode) + 12, RANGES.bell), 1.6, 0.55),
  ]
}

/**
 * The notes of `bar`: a list of `{ beat, voice, midi, length, vel }`, where
 * `beat` is where the note starts in the bar (beats from its downbeat),
 * `length` its ring in seconds and `vel` its loudness (0..1). `chord` has a
 * list of three notes for `midi`; unpitched voices have `midi: null`.
 */
export function composeBar(seed, bar) {
  const b = Math.max(0, Math.floor(bar))
  const s = sectionOf(b)
  if (s.part === 'intro') return introBar(s.shanty, s.key)
  if (s.part === 'tune') return tuneBar(seed, s.shanty, s.entry, s.pass, s.inTune, b)
  return tagBar(seed, s.shanty, s.entry, s.inSection - INTRO_BARS - PASSES * s.shanty.bars.length, b)
}
