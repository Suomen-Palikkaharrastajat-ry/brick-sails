// The sea and wind of Brick Sails (audio-ambience.js) come as occasional
// gusts and swells, never as a constant bed: there is always quiet between.

import { test } from 'node:test'
import assert from 'node:assert/strict'
import { AMBIENCE, AMBIENCE_KINDS, gapAfter, initialAmbience, intensities, planAmbience } from './audio-ambience.js'
import { rng } from './audio-music.js'

const calm = { active: true, windGain: 0.12, windHz: 320, washGain: 0.03, washHz: 180, hullGain: 0.01 }
const gale = { active: true, windGain: 0.9, windHz: 600, washGain: 0.6, washHz: 600, hullGain: 0.2 }

/** Ten minutes at 60 frames a second: every event and the time each kind sounds. */
function simulate(telemetry, seed = 3, seconds = 600) {
  const rand = rng(seed)
  let state = initialAmbience()
  const events = []
  for (let frame = 0; frame < seconds * 60; frame++) {
    const out = planAmbience(state, frame / 60, telemetry, rand)
    state = out.state
    events.push(...out.events)
  }
  return events
}

function soundingFraction(events, seconds, kinds = AMBIENCE_KINDS) {
  const step = 0.05
  let on = 0
  for (let t = 0; t < seconds; t += step) {
    if (events.some((e) => kinds.includes(e.kind) && t >= e.at && t < e.at + e.dur)) on += step
  }
  return on / seconds
}

test('no voyage, no wind or sea', () => {
  assert.equal(simulate({ ...gale, active: false }).length, 0)
})

test('every kind leaves at least its minimum gap of quiet after each event', () => {
  for (const telemetry of [calm, gale]) {
    const events = simulate(telemetry)
    for (const kind of AMBIENCE_KINDS) {
      const list = events.filter((e) => e.kind === kind)
      for (let i = 1; i < list.length; i++) {
        const quiet = list[i].at - (list[i - 1].at + list[i - 1].dur)
        assert.ok(quiet >= AMBIENCE[kind].minGap - 1e-9, `${kind} quiet ${quiet.toFixed(2)} s`)
      }
    }
  }
})

test('even a gale is gusty: wind and sea are never a constant bed', () => {
  const events = simulate(gale)
  const gusts = soundingFraction(events, 600, ['gust'])
  const swells = soundingFraction(events, 600, ['swell'])
  const any = soundingFraction(events, 600)
  assert.ok(gusts > 0.1 && gusts < 0.45, `gusts sound ${(gusts * 100).toFixed(0)} % of the time`)
  assert.ok(swells > 0.1 && swells < 0.45, `swells sound ${(swells * 100).toFixed(0)} % of the time`)
  assert.ok(any < 0.75, `wind or sea sounds ${(any * 100).toFixed(0)} % of the time`)
})

test('a calm sea is mostly quiet, with an occasional puff or lap', () => {
  const events = simulate(calm)
  assert.ok(events.length > 0, 'not a single gust or wave in ten minutes')
  assert.ok(soundingFraction(events, 600) < 0.3)
  assert.equal(events.filter((e) => e.kind === 'creak').length, 0, 'an upright hull creaked')
})

test('more wind brings more and stronger gusts', () => {
  const few = simulate(calm).filter((e) => e.kind === 'gust')
  const many = simulate(gale).filter((e) => e.kind === 'gust')
  assert.ok(many.length > few.length * 1.5, `${few.length} vs ${many.length}`)
  const mean = (l) => l.reduce((s, e) => s + e.strength, 0) / l.length
  assert.ok(mean(many) > mean(few))
})

test('events are in range', () => {
  for (const e of simulate(gale)) {
    const k = AMBIENCE[e.kind]
    assert.ok(e.strength > 0 && e.strength <= 1)
    assert.ok(e.dur >= k.minDur * 0.85 && e.dur <= k.maxDur * 1.15 + 1e-9)
    assert.ok(e.hz > 50 && e.hz <= 2200)
  }
})

test('the first event waits a moment after the voyage starts', () => {
  const events = simulate(gale)
  for (const kind of AMBIENCE_KINDS) {
    const first = events.find((e) => e.kind === kind)
    assert.ok(first && first.at >= AMBIENCE[kind].firstDelay[0] - 0.02, `${kind} at ${first?.at}`)
  }
})

test('intensities clamp the telemetry, gaps never fall under the minimum', () => {
  assert.deepEqual(intensities({ windGain: 5, washGain: -1, hullGain: NaN }), { gust: 1, swell: 0, creak: 0 })
  for (const kind of AMBIENCE_KINDS) assert.equal(gapAfter(kind, 1, 0), Math.max(AMBIENCE[kind].minGap, AMBIENCE[kind].stormGap * 0.6))
})
