// The sailing music (audio-music.js): a glockenspiel-led 6/8 pirate jig in
// Dorian, one 16-bar tune that loops seamlessly, with seeded ornaments and
// changing textures so a long voyage never hears it quite verbatim, and
// 2/4 shanty sections (traditional tunes, written as note data) between.

import { test } from 'node:test'
import assert from 'node:assert/strict'
import {
  BAR_SECONDS,
  CHORDS,
  DORIAN,
  KEY_BARS,
  LOOP_BARS,
  PASS_KINDS,
  PHRASE_BARS,
  KEYS,
  PASSES_PER_KEY,
  RANGES,
  SCHEDULE,
  SHANTIES,
  STEPS_PER_BAR,
  STEP_PER_UNIT,
  TUNE,
  UNITS_PER_BAR,
  composeBar,
  degreeMidi,
  inMode,
  keyOf,
  midiToHz,
  passKind,
  sectionOf,
  shantyOf,
  shantyShift,
  tuneBar,
} from './audio-music.js'
import { readFileSync } from 'node:fs'

/** The bar where jig pass `pass` plays its loop bar `i`. */
function jigBar(pass, i) {
  for (let b = 0; ; b += LOOP_BARS) {
    const s = sectionOf(b)
    if (s.kind === 'jig' && s.pass === pass) return b + i
  }
}

const EIGHTH_SECONDS = BAR_SECONDS / STEPS_PER_BAR
const BARS = 3000 // an hour at 1.2 s a bar

test('a 6/8 jig at a dotted-quarter of 100, a loop of 19.2 s', () => {
  assert.equal(STEPS_PER_BAR, 6)
  assert.ok(Math.abs(BAR_SECONDS - 1.2) < 1e-9)
  assert.equal(TUNE.length, LOOP_BARS)
  assert.equal(CHORDS.length, LOOP_BARS)
  assert.ok(Math.abs(LOOP_BARS * BAR_SECONDS - 19.2) < 1e-9)
})

test('the written tune: every bar fills 6/8 and strong beats land on chord tones', () => {
  TUNE.forEach((bar, i) => {
    const eighths = bar.reduce((s, [, , len]) => s + len, 0)
    assert.equal(eighths, STEPS_PER_BAR, `bar ${i} has ${eighths} eighths`)
    const tones = [0, 2, 4].map((k) => (CHORDS[i] + k) % 7)
    for (const [step, degree] of bar) {
      if (step === 0 || step === 3) assert.ok(tones.includes(degree % 7), `bar ${i} step ${step}`)
    }
  })
})

test('the same seed and bar always give the same notes', () => {
  for (const bar of [0, 1, 17, 333, 2999]) {
    assert.deepEqual(composeBar(42, bar), composeBar(42, bar))
  }
})

test('every note is within its voice range, in mode, and on a step of the bar', () => {
  for (const seed of [1, 7, 123456789]) {
    for (let bar = 0; bar < BARS; bar++) {
      const key = keyOf(bar)
      for (const note of composeBar(seed, bar)) {
        assert.ok(note.step >= 0 && note.step < STEPS_PER_BAR, `step ${note.step}`)
        assert.ok(note.vel > 0 && note.vel <= 1)
        assert.ok(note.length > 0 && note.length <= 2)
        if (note.voice === 'knock' || note.voice === 'snare') {
          assert.equal(note.midi, null)
          continue
        }
        const [lo, hi] = RANGES[note.voice]
        const notes = Array.isArray(note.midi) ? note.midi : [note.midi]
        for (const m of notes) {
          assert.ok(m >= lo && m <= hi, `${note.voice} ${m} out of range (bar ${bar})`)
          assert.ok(inMode(m, key), `${note.voice} ${m} not in mode ${key} (bar ${bar})`)
        }
      }
    }
  }
})

test('the glockenspiel leads the jig, the whistle the shanty: every bar, above the accompaniment', () => {
  for (let bar = 0; bar < KEY_BARS * KEYS.length; bar++) {
    const notes = composeBar(5, bar)
    const lead = sectionOf(bar).kind === 'heave' ? 'whistle' : 'glock'
    const other = lead === 'glock' ? 'whistle' : 'glock'
    const glock = notes.filter((n) => n.voice === lead)
    assert.ok(glock.length > 0, `bar ${bar} has no ${lead}`)
    assert.ok(!notes.some((n) => n.voice === other), `bar ${bar} has a ${other}`)
    const lowestGlock = Math.min(...glock.map((n) => n.midi))
    for (const n of notes) {
      if (n.voice === 'bass' || n.voice === 'chord') {
        const top = Math.max(...(Array.isArray(n.midi) ? n.midi : [n.midi]))
        assert.ok(top < lowestGlock, `bar ${bar}: ${n.voice} ${top} over the lead ${lowestGlock}`)
      }
    }
  }
})

test('bars stay light: few notes each, so few voices', () => {
  for (let bar = 0; bar < BARS; bar++) {
    assert.ok(composeBar(9, bar).length <= 14)
  }
})

test('loop-friendly: the strong beats of the tune repeat exactly every loop in a key', () => {
  const skeleton = (seed, bar) =>
    composeBar(seed, bar)
      .filter((n) => n.voice === 'glock' && (n.step === 0 || n.step === 3))
      .map((n) => [n.step, n.midi])
  for (let pass = 1; pass < PASSES_PER_KEY; pass++) {
    for (let i = 0; i < LOOP_BARS; i++) {
      assert.deepEqual(skeleton(3, jigBar(pass, i)), skeleton(3, i), `pass ${pass} bar ${i}`)
    }
  }
  // The last bar is a pickup into the first: it ends a step away from it.
  const last = TUNE[LOOP_BARS - 1]
  const lastDegree = last[last.length - 1][1]
  assert.ok(Math.abs(lastDegree - TUNE[0][0][1]) <= 2)
})

test('the first pass is as written; later ones are ornamented, never twice alike', () => {
  for (let i = 0; i < LOOP_BARS; i++) {
    assert.deepEqual(
      tuneBar(1, 0, i).map(([s, d, len]) => [s, d, len]),
      TUNE[i],
    )
  }
  const passes = new Set()
  for (let pass = 1; pass < 9; pass++) {
    const all = []
    for (let i = 0; i < LOOP_BARS; i++) all.push(tuneBar(11, pass, i))
    assert.ok(all.flat().some(([, , , ornament]) => ornament), `pass ${pass} has no ornament`)
    passes.add(JSON.stringify(all))
  }
  assert.equal(passes.size, 8)
})

test('the passes change texture: shanty adds harmony and woodblock, light drops the stabs', () => {
  assert.deepEqual(PASS_KINDS.map((_, i) => passKind(i)), PASS_KINDS)
  const voicesOf = (pass) => {
    const v = new Set()
    for (let i = 0; i < LOOP_BARS; i++) for (const n of composeBar(2, jigBar(pass, i))) v.add(n.voice)
    return v
  }
  const shanty = voicesOf(PASS_KINDS.indexOf('shanty'))
  assert.ok(shanty.has('harmony') && shanty.has('knock') && shanty.has('chord'))
  const light = voicesOf(PASS_KINDS.indexOf('light'))
  assert.ok(!light.has('chord') && !light.has('knock') && light.has('bell') && light.has('glock'))
  const full = voicesOf(0)
  assert.ok(full.has('chord') && full.has('bass') && !full.has('harmony'))
})

test('the key moves at a loop boundary, through Dorian keys', () => {
  assert.equal(KEY_BARS % LOOP_BARS, 0)
  assert.equal(keyOf(0), 0)
  assert.equal(keyOf(KEY_BARS - 1), 0)
  assert.notEqual(keyOf(KEY_BARS), keyOf(0))
  assert.deepEqual(DORIAN, [0, 2, 3, 5, 7, 9, 10])
  assert.equal(degreeMidi(7, 0), 74) // D5
})

test('the schedule: jig, jig, shanty, jig, jig, shanty in every key', () => {
  assert.deepEqual(SCHEDULE, ['jig', 'jig', 'heave', 'jig', 'jig', 'heave'])
  assert.equal(SCHEDULE.filter((k) => k === 'jig').length, PASSES_PER_KEY)
  assert.equal(KEY_BARS, 96)
  const kinds = []
  for (let b = 0; b < KEY_BARS * 2; b += LOOP_BARS) kinds.push(sectionOf(b).kind)
  assert.deepEqual(kinds, [...SCHEDULE, ...SCHEDULE])
  // The first shanty starts at bar 32, after two jig passes, the second at 80.
  assert.equal(sectionOf(31).kind, 'jig')
  assert.deepEqual(sectionOf(32), { kind: 'heave', key: 0, pass: 2, heave: 0, inSection: 0 })
  assert.equal(sectionOf(48).kind, 'jig')
  assert.equal(sectionOf(48).pass, 2)
  assert.equal(sectionOf(80).heave, 1)
  // Jig passes keep their texture rotation, one cycle per key.
  const jigPasses = []
  for (let b = 0; b < KEY_BARS; b += LOOP_BARS) if (sectionOf(b).kind === 'jig') jigPasses.push(passKind(sectionOf(b).pass))
  assert.deepEqual(jigPasses, PASS_KINDS)
  // A shanty bar plays the shanty's lead on the whistle, on the 2/4 grid.
  const glock = composeBar(1, 32).filter((n) => n.voice === 'whistle')
  const first = SHANTIES[0].bars[0]
  assert.deepEqual(
    glock.map((n) => n.step),
    first.map(([u]) => u * STEP_PER_UNIT),
  )
  assert.deepEqual(
    glock.map((n) => n.midi),
    first.map(([, d]) => degreeMidi(d + shantyShift(SHANTIES[0], 0), 0)),
  )
  // The heave: a woodblock on beat two of every shanty bar, none in full jig passes.
  for (let i = 0; i < LOOP_BARS; i++) {
    assert.ok(composeBar(1, 32 + i).some((n) => n.voice === 'knock' && n.step === 4 * STEP_PER_UNIT))
    assert.ok(!composeBar(1, i).some((n) => n.voice === 'knock'))
  }
})

test('the shanty snare: a backbeat on beat two of every bar, a ghost before each phrase end', () => {
  for (let i = 0; i < LOOP_BARS; i++) {
    const snares = composeBar(1, 32 + i).filter((n) => n.voice === 'snare')
    const back = snares.filter((n) => n.step === 4 * STEP_PER_UNIT)
    const ghosts = snares.filter((n) => n.step === 3 * STEP_PER_UNIT)
    assert.equal(back.length, 1, `bar ${i}`)
    assert.equal(snares.length, back.length + ghosts.length, `bar ${i}: a snare off the pattern`)
    assert.equal(ghosts.length, i % PHRASE_BARS === PHRASE_BARS - 1 ? 1 : 0, `bar ${i}`)
    for (const g of ghosts) assert.ok(g.vel < back[0].vel * 0.5, 'the ghost note is light')
    assert.equal(back[0].midi, null)
  }
  // The jig never has a snare.
  for (let b = 0; b < KEY_BARS; b++) {
    if (sectionOf(b).kind === 'jig') assert.ok(!composeBar(3, b).some((n) => n.voice === 'snare'), `bar ${b}`)
  }
})

test('whistle notes are held for their written length and never overlap the next', () => {
  for (const s of SHANTIES) {
    s.bars.forEach((bar, i) => {
      const lead = composeBar(1, 32 + i).filter((n) => n.voice === 'whistle')
      lead.forEach((n, k) => {
        const end = n.step + n.length / EIGHTH_SECONDS
        const next = k + 1 < lead.length ? lead[k + 1].step : STEPS_PER_BAR
        assert.ok(end <= next + 0.25, `${s.name} bar ${i} note ${k} rings into the next`)
      })
    })
  }
})

test('every shanty phrase fills whole 2/4 bars and loops in a section', () => {
  assert.ok(SHANTIES.length > 0)
  assert.equal(UNITS_PER_BAR * STEP_PER_UNIT, STEPS_PER_BAR)
  for (const s of SHANTIES) {
    assert.ok(s.bars.length >= 8 && s.bars.length <= 16, s.name)
    assert.equal(LOOP_BARS % s.bars.length, 0, `${s.name}: ${s.bars.length} bars`)
    assert.equal(s.chords.length, s.bars.length, s.name)
    assert.ok(s.response > 0 && s.response < s.bars.length, s.name)
    s.bars.forEach((bar, i) => {
      const units = bar.reduce((sum, [, , len]) => sum + len, 0)
      assert.equal(units, UNITS_PER_BAR, `${s.name} bar ${i} has ${units} sixteenths`)
      // Notes follow one another, no gap or overlap.
      let at = 0
      for (const [unit, , len] of bar) {
        assert.equal(unit, at, `${s.name} bar ${i}`)
        at += len
      }
    })
  }
})

test('every shanty pitch is in the mode of each key, within the lead range', () => {
  for (const s of SHANTIES) {
    for (const key of KEYS) {
      const shift = shantyShift(s, key)
      for (const [, d] of s.bars.flat()) {
        const m = degreeMidi(d + shift, key)
        assert.ok(Number.isInteger(d), `${s.name} degree ${d}`)
        assert.ok(inMode(m, key), `${s.name} ${m} not in mode ${key}`)
        assert.ok(m >= RANGES.whistle[0] && m <= RANGES.whistle[1], `${s.name} ${m} out of range in ${key}`)
      }
      for (const root of s.chords) assert.ok(Number.isInteger(root) && root >= 0 && root < 7)
    }
  }
})

test('the shanty returns to its start: it ends home and repeats exactly', () => {
  for (const s of SHANTIES) {
    const last = s.bars[s.bars.length - 1]
    assert.equal(last[last.length - 1][1] % 7, s.home % 7, `${s.name} does not end home`)
    assert.equal(s.chords[s.chords.length - 1], s.chords[0], `${s.name} last chord`)
  }
  // Fully deterministic: the same section in the same key, a whole round of
  // keys later (or with another seed), plays the very same notes.
  const round = KEY_BARS * KEYS.length * SHANTIES.length
  for (let b = 0; b < KEY_BARS * KEYS.length; b++) {
    if (sectionOf(b).kind !== 'heave') continue
    assert.deepEqual(composeBar(4, b), composeBar(4, b + round), `bar ${b}`)
    assert.deepEqual(composeBar(4, b), composeBar(99, b), `bar ${b}`)
  }
  // The section after a shanty is a jig pass starting at its first bar.
  assert.equal(sectionOf(48).inSection, 0)
  assert.equal(shantyOf(0), SHANTIES[0])
})

test('all shanty note data is written in the file: no fetch, import or audio file', () => {
  const src = readFileSync(new URL('./audio-music.js', import.meta.url), 'utf8')
  assert.ok(!/\bfetch\s*\(|XMLHttpRequest|import\s*\(|https?:\/\//.test(src))
  assert.ok(!/\.(mp3|wav|ogg|mid|midi|abc|json)\b['"]/.test(src))
  assert.ok(!/^import /m.test(src), 'audio-music.js imports nothing')
  assert.ok(!/Wellerman/i.test(src))
  for (const s of SHANTIES) {
    for (const note of s.bars.flat()) assert.ok(note.every(Number.isInteger))
  }
})

test('midiToHz is concert pitch', () => {
  assert.equal(midiToHz(69), 440)
  assert.ok(Math.abs(midiToHz(60) - 261.63) < 0.01)
})
