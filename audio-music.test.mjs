// The sailing music (audio-music.js): a glockenspiel-led 6/8 pirate jig in
// Dorian, one 16-bar tune that loops seamlessly, with seeded ornaments and
// changing textures so a long voyage never hears it quite verbatim.

import { test } from 'node:test'
import assert from 'node:assert/strict'
import {
  BAR_SECONDS,
  CHORDS,
  DORIAN,
  KEY_BARS,
  LOOP_BARS,
  PASS_KINDS,
  RANGES,
  STEPS_PER_BAR,
  TUNE,
  composeBar,
  degreeMidi,
  inMode,
  keyOf,
  midiToHz,
  passKind,
  tuneBar,
} from './audio-music.js'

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
        if (note.voice === 'knock') {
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

test('the glockenspiel leads: it plays every bar, above the accompaniment', () => {
  for (let bar = 0; bar < LOOP_BARS * PASS_KINDS.length; bar++) {
    const notes = composeBar(5, bar)
    const glock = notes.filter((n) => n.voice === 'glock')
    assert.ok(glock.length > 0, `bar ${bar} has no glockenspiel`)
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
  for (let pass = 1; pass < KEY_BARS / LOOP_BARS; pass++) {
    for (let i = 0; i < LOOP_BARS; i++) {
      assert.deepEqual(skeleton(3, pass * LOOP_BARS + i), skeleton(3, i), `pass ${pass} bar ${i}`)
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
    for (let i = 0; i < LOOP_BARS; i++) for (const n of composeBar(2, pass * LOOP_BARS + i)) v.add(n.voice)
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

test('midiToHz is concert pitch', () => {
  assert.equal(midiToHz(69), 440)
  assert.ok(Math.abs(midiToHz(60) - 261.63) < 0.01)
})
