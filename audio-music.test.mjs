// The sailing music (audio-music.js): traditional sea shanties, written as
// note data, played by a small procedural band in sections that loop as one
// cycle. The band itself (audio.js) is checked here on a fake Web Audio
// context: every voice frees its nodes and a whole cycle stays light.

import { test } from 'node:test'
import assert from 'node:assert/strict'
import { readFileSync } from 'node:fs'
import {
  BEAT,
  BPM,
  CYCLE,
  CYCLE_BARS,
  CYCLE_SECONDS,
  INTRO_BARS,
  MODES,
  NOT_INCLUDED,
  PASSES,
  RANGES,
  SHANTIES,
  TAG_BARS,
  UNITS_PER_BEAT,
  UNPITCHED,
  VOICES,
  barSeconds,
  composeBar,
  degreeMidi,
  inMode,
  midiToHz,
  rng,
  sectionBars,
  sectionOf,
  shantyShift,
  startBarForSeed,
} from './audio-music.js'

/* ── A minimal fake Web Audio context (as in audio.test.mjs) ─────────── */

class FakeParam {
  constructor(value = 0) {
    this.value = value
  }
  setValueAtTime(v) {
    this.value = v
  }
  linearRampToValueAtTime(v) {
    this.value = v
  }
  exponentialRampToValueAtTime(v) {
    if (!(v > 0)) throw new RangeError('exponential ramp to a non-positive value')
    this.value = v
  }
  setTargetAtTime(v) {
    this.value = v
  }
  cancelScheduledValues() {}
}

class FakeNode {
  constructor(ctx) {
    this.ctx = ctx
    this.outputs = new Set()
    ctx.created += 1
  }
  connect(dest) {
    if (this.outputs.size === 0) this.ctx.live += 1
    this.outputs.add(dest)
    return dest
  }
  disconnect() {
    if (this.outputs.size > 0) this.ctx.live -= 1
    this.outputs.clear()
  }
}

class FakeSource extends FakeNode {
  constructor(ctx) {
    super(ctx)
    this.startAt = null
    this.stopAt = Infinity
    this.onended = null
    ctx.sources.push(this)
  }
  start(t = 0) {
    if (this.startAt !== null) throw new Error('started twice')
    this.startAt = t
  }
  stop(t = 0) {
    if (this.startAt === null) throw new Error('stop before start')
    this.stopAt = Math.max(t, this.ctx.currentTime)
  }
}

class FakeContext {
  constructor() {
    this.currentTime = 0
    this.sampleRate = 4000
    this.state = 'running'
    this.created = 0
    this.live = 0
    this.sources = []
    this.destination = new FakeNode(this)
  }
  createGain() {
    const n = new FakeNode(this)
    n.gain = new FakeParam(1)
    return n
  }
  createBiquadFilter() {
    const n = new FakeNode(this)
    n.frequency = new FakeParam(350)
    n.Q = new FakeParam(1)
    return n
  }
  createDynamicsCompressor() {
    const n = new FakeNode(this)
    for (const k of ['threshold', 'knee', 'ratio', 'attack', 'release']) n[k] = new FakeParam(0)
    return n
  }
  createOscillator() {
    const n = new FakeSource(this)
    n.frequency = new FakeParam(440)
    return n
  }
  createBufferSource() {
    const n = new FakeSource(this)
    n.buffer = null
    n.loop = false
    return n
  }
  createBuffer(channels, length, sampleRate) {
    const data = new Float32Array(length)
    return { duration: length / sampleRate, getChannelData: () => data }
  }
  resume() {
    this.state = 'running'
    return Promise.resolve()
  }
  suspend() {
    this.state = 'suspended'
    return Promise.resolve()
  }
  advance(dt) {
    this.currentTime += dt
    const due = []
    const keep = []
    for (const s of this.sources) {
      if (!s.loop && s.startAt !== null && s.stopAt <= this.currentTime) due.push(s)
      else keep.push(s)
    }
    this.sources = keep
    for (const s of due) s.onended?.()
  }
}

globalThis.window = { AudioContext: FakeContext }
const { createAudioEngine, MUSIC_VOICES, MUSIC_LIMITS } = await import('./audio.js')

const sailing = { active: true, windGain: 0.5, windHz: 400, washGain: 0.3, washHz: 200, hullGain: 0.05, toneHz: 0, toneGain: 0 }

/** Live nodes of the music alone may never pass this, however busy a bar. */
const MUSIC_NODE_LIMIT = 90

/** Every bar of `count` cycles from bar 0. */
const cycleBars = (count = 1) => Array.from({ length: CYCLE_BARS * count }, (_, b) => b)

/* ── The tunes ────────────────────────────────────────────────────────── */

test('a shanty tempo, and every shanty keeps its own 2/4 or 4/4 meter', () => {
  assert.ok(BPM >= 100 && BPM <= 120, `tempo ${BPM}`)
  assert.ok(Math.abs(BEAT - 60 / BPM) < 1e-12)
  for (const s of SHANTIES) assert.ok([2, 4].includes(s.meter), `${s.name} meter ${s.meter}`)
  for (const b of cycleBars()) {
    const s = sectionOf(b).shanty
    assert.ok(Math.abs(barSeconds(b) - s.meter * BEAT) < 1e-12)
  }
})

test('every melody bar sums to a whole bar of its meter, note after note', () => {
  assert.ok(SHANTIES.length > 0)
  for (const s of SHANTIES) {
    const units = s.meter * UNITS_PER_BEAT
    assert.equal(s.chords.length, s.bars.length, s.name)
    assert.ok(s.response > 0 && s.response < s.bars.length, s.name)
    s.bars.forEach((bar, i) => {
      let at = 0
      for (const [unit, degree, len] of bar) {
        assert.ok([unit, degree, len].every(Number.isInteger), `${s.name} bar ${i}`)
        assert.equal(unit, at, `${s.name} bar ${i}: a gap or overlap`)
        assert.ok(len > 0)
        at += len
      }
      assert.equal(at, units, `${s.name} bar ${i} has ${at} sixteenths, not ${units}`)
    })
    // The tune ends on its home note, over its home chord.
    const last = s.bars[s.bars.length - 1]
    assert.equal(last[last.length - 1][1] % 7, s.home % 7, `${s.name} does not end home`)
    assert.equal(s.chords[s.chords.length - 1], 0, `${s.name} ends off its home chord`)
  }
})

test('every pitch is inside the stated mode, in every key it is played in', () => {
  for (const s of SHANTIES) assert.ok(s.mode in MODES, `${s.name} mode ${s.mode}`)
  for (const entry of CYCLE) {
    const s = SHANTIES[entry.shanty]
    const shift = shantyShift(s, entry.key, entry.lead)
    for (const [, d] of s.bars.flat()) {
      const m = degreeMidi(d + shift, entry.key, s.mode)
      assert.ok(inMode(m, entry.key, s.mode), `${s.name} ${m}`)
      const [lo, hi] = RANGES[entry.lead]
      assert.ok(m >= lo && m <= hi, `${s.name} ${m} out of the ${entry.lead} range`)
    }
    for (const root of s.chords) assert.ok(Number.isInteger(root) && root >= 0 && root < 7)
  }
  // And every note the band plays, over two cycles and a few seeds.
  for (const seed of [1, 7, 123456789]) {
    for (const b of cycleBars(2)) {
      const { key, shanty } = sectionOf(b)
      for (const n of composeBar(seed, b)) {
        assert.ok(VOICES.includes(n.voice), n.voice)
        assert.ok(n.beat >= 0 && n.beat < shanty.meter, `bar ${b} beat ${n.beat}`)
        assert.ok(n.vel > 0 && n.vel <= 1)
        assert.ok(n.length > 0 && n.length <= 2.5)
        if (UNPITCHED.includes(n.voice)) {
          assert.equal(n.midi, null)
          continue
        }
        const [lo, hi] = RANGES[n.voice]
        for (const m of Array.isArray(n.midi) ? n.midi : [n.midi]) {
          assert.ok(m >= lo && m <= hi, `${n.voice} ${m} out of range (bar ${b})`)
          assert.ok(inMode(m, key, shanty.mode), `${n.voice} ${m} out of mode (bar ${b})`)
        }
      }
    }
  }
})

test('only confident traditional tunes are included; the rest are listed with a reason', () => {
  for (const s of SHANTIES) assert.equal(s.confidence, 'high', s.name)
  const included = new Set(SHANTIES.map((s) => s.name))
  for (const t of NOT_INCLUDED) {
    assert.ok(!included.has(t.name), `${t.name} is both in and out`)
    assert.ok(t.reason.length > 10 && ['low', 'medium'].includes(t.confidence), t.name)
  }
  assert.ok(!SHANTIES.some((s) => /wellerman/i.test(s.name)))
  const asked = ['Drunken Sailor', 'Haul Away Joe', 'Johnny I Hardly Knew Ya', 'Leave Her Johnny', 'Randy Dandy-O', 'Fish in the Sea', 'Pique la Baleine']
  for (const name of asked) assert.ok(included.has(name) || NOT_INCLUDED.some((t) => t.name === name), `${name} is not accounted for`)
})

/* ── The cycle ────────────────────────────────────────────────────────── */

test('each shanty has a section in the cycle, with a clear start and a clear end', () => {
  SHANTIES.forEach((_, i) => assert.ok(CYCLE.some((e) => e.shanty === i), `shanty ${i} never plays`))
  let start = 0
  CYCLE.forEach((entry, index) => {
    const s = SHANTIES[entry.shanty]
    const bars = sectionBars(entry)
    assert.equal(bars, INTRO_BARS + PASSES * s.bars.length + TAG_BARS)
    // Start: a count-in of drum and squeezebox, no tune yet.
    const intro = composeBar(1, start)
    assert.equal(sectionOf(start).index, index)
    assert.equal(sectionOf(start).part, 'intro')
    assert.ok(intro.some((n) => n.voice === 'bodhran' && n.beat === 0))
    assert.ok(!intro.some((n) => n.voice === entry.lead))
    // The tune, as written, twice.
    for (let pass = 0; pass < PASSES; pass++) {
      s.bars.forEach((bar, i) => {
        const b = start + INTRO_BARS + pass * s.bars.length + i
        const lead = composeBar(1, b).filter((n) => n.voice === entry.lead)
        const shift = shantyShift(s, entry.key, entry.lead)
        assert.deepEqual(
          lead.map((n) => [n.beat * UNITS_PER_BEAT, n.midi]),
          bar.map(([u, d]) => [u, degreeMidi(d + shift, entry.key, s.mode)]),
          `${s.name} pass ${pass} bar ${i}`,
        )
      })
    }
    // End: the home note held with the bell, then a bar of rest.
    const tag = start + INTRO_BARS + PASSES * s.bars.length
    const end = composeBar(1, tag)
    const home = end.find((n) => n.voice === entry.lead)
    assert.equal(home.midi, degreeMidi(s.home + shantyShift(s, entry.key, entry.lead), entry.key, s.mode))
    assert.ok(Math.abs(home.length - s.meter * BEAT) < 1e-9)
    assert.ok(end.some((n) => n.voice === 'bell'))
    assert.deepEqual(composeBar(1, start + bars - 1), [], 'the last bar of a section rests')
    start += bars
  })
  assert.equal(start, CYCLE_BARS)
  const seconds = cycleBars().reduce((t, b) => t + barSeconds(b), 0)
  assert.ok(Math.abs(seconds - CYCLE_SECONDS) < 1e-9)
  assert.ok(CYCLE_SECONDS > 60 && CYCLE_SECONDS < 240, `cycle ${CYCLE_SECONDS} s`)
})

test('different seeds select different starting shanties in the cycle', () => {
  assert.ok(SHANTIES.length >= 4, `expected at least 4 shanties, got ${SHANTIES.length}`)
  for (let i = 1; i < CYCLE.length; i++) {
    assert.notEqual(CYCLE[i].lead, CYCLE[i - 1].lead, `CYCLE[${i}] did not alternate lead`)
  }
  const startingShanties = new Set()
  for (let seed = 0; seed < 40; seed++) {
    const startBar = startBarForSeed(seed)
    const sec = sectionOf(startBar)
    assert.equal(sec.part, 'intro')
    assert.equal(sec.inSection, 0)
    startingShanties.add(sec.shanty.name)
    // Advancing past this section moves to the next entry in CYCLE.
    const nextSec = sectionOf(startBar + sectionBars(sec.entry))
    assert.equal(nextSec.index, (sec.index + 1) % CYCLE.length)
  }
  assert.equal(startingShanties.size, SHANTIES.length, `only saw starting shanties: ${[...startingShanties].join(', ')}`)
})

test('the cycle loops back to its start', () => {
  assert.deepEqual(sectionOf(CYCLE_BARS), { ...sectionOf(0), cycle: 1 })
  assert.equal(sectionOf(CYCLE_BARS - 1).index, CYCLE.length - 1)
  for (const b of cycleBars()) {
    assert.deepEqual(composeBar(5, b), composeBar(5, b + CYCLE_BARS), `bar ${b}`)
    assert.deepEqual(composeBar(5, b), composeBar(5, b + 3 * CYCLE_BARS), `bar ${b}`)
  }
})

test('deterministic: the same seed gives the same notes; the seed never moves the tune', () => {
  for (const b of cycleBars()) {
    assert.deepEqual(composeBar(42, b), composeBar(42, b), `bar ${b}`)
    const lead = (seed) => composeBar(seed, b).filter((n) => n.voice === sectionOf(b).entry.lead)
    assert.deepEqual(lead(1), lead(987654321), `bar ${b}`)
  }
  const a = rng(9)
  const c = rng(9)
  for (let i = 0; i < 10; i++) assert.equal(a(), c())
})

/* ── The arrangement ─────────────────────────────────────────────────── */

test('the band: harmony a third below, root and fifth, off-beat squeezebox, backbeat and ghost, bodhran', () => {
  for (const b of cycleBars()) {
    const s = sectionOf(b)
    if (s.part !== 'tune') continue
    const { shanty, entry, key } = s
    const notes = composeBar(3, b)
    const of = (voice) => notes.filter((n) => n.voice === voice)
    const lead = of(entry.lead)
    // Harmony: on the beats only, a diatonic third under the lead note there.
    const harmony = of('harmony')
    if (s.pass > 0 || s.inTune >= shanty.response) assert.ok(harmony.length > 0, `bar ${b} has no harmony`)
    else assert.equal(harmony.length, 0, `bar ${b}: harmony in the call`)
    for (const h of harmony) {
      assert.ok(Number.isInteger(h.beat), `bar ${b}: harmony off the beat`)
      const over = lead.find((n) => n.beat === h.beat)
      const gap = over.midi - h.midi
      assert.ok(gap === 3 || gap === 4, `bar ${b}: harmony ${gap} semitones under`)
    }
    // Bass: root on beat one, fifth on beat two, one note a beat.
    const bass = of('bass')
    assert.deepEqual(bass.map((n) => n.beat), Array.from({ length: shanty.meter }, (_, i) => i))
    const root = degreeMidi(shanty.chords[s.inTune], key, shanty.mode)
    assert.equal((((bass[0].midi - root) % 12) + 12) % 12, 0, `bar ${b}: bass root`)
    assert.equal((((bass[1].midi - root) % 12) + 12) % 12, 7, `bar ${b}: bass fifth`)
    // Squeezebox on the off-beat eighths only.
    for (const c of of('chord')) assert.equal(c.beat % 1, 0.5, `bar ${b}: chord on ${c.beat}`)
    // Snare: backbeat on beats two (and four), a light ghost on the last sixteenth.
    const snares = of('snare')
    const back = snares.filter((n) => n.beat % 2 === 1)
    assert.equal(back.length, shanty.meter / 2, `bar ${b}: backbeat`)
    const ghosts = snares.filter((n) => !back.includes(n))
    assert.equal(ghosts.length, 1)
    assert.equal(ghosts[0].beat, shanty.meter - 1 / UNITS_PER_BEAT)
    assert.ok(ghosts[0].vel < back[0].vel * 0.5, 'the ghost hit is light')
    // Bodhran: the downbeat, strongest.
    const drum = of('bodhran')
    assert.ok(drum.some((n) => n.beat === 0 && n.vel === Math.max(...drum.map((d) => d.vel))))
    // The lead is above the bass and the squeezebox.
    const lowest = Math.min(...lead.map((n) => n.midi))
    for (const n of [...bass, ...of('chord')]) {
      assert.ok(Math.max(...[n.midi].flat()) < lowest, `bar ${b}: ${n.voice} over the lead`)
    }
  }
})

test('the accents stay sparse', () => {
  let accents = 0
  for (const b of cycleBars()) accents += composeBar(8, b).filter((n) => n.voice === 'bell' || n.voice === 'knock').length
  assert.ok(accents > 0 && accents < CYCLE_BARS / 3, `${accents} accents in ${CYCLE_BARS} bars`)
  // Each tune voice is used, and both leads (whistle and fiddle) take a turn.
  const used = new Set(cycleBars().flatMap((b) => composeBar(8, b).map((n) => n.voice)))
  for (const v of VOICES) assert.ok(used.has(v), `${v} never plays`)
})

test('all note data is written in the file: no fetch, import or audio file', () => {
  for (const file of ['./audio-music.js', './audio.js']) {
    const src = readFileSync(new URL(file, import.meta.url), 'utf8')
    assert.ok(!/\bfetch\s*\(|XMLHttpRequest|import\s*\(|https?:\/\//.test(src), file)
    assert.ok(!/\.(mp3|wav|ogg|flac|mid|midi|abc)\b['"]/.test(src), file)
    assert.ok(!/decodeAudioData|new Audio\b|<audio/.test(src), file)
  }
  const music = readFileSync(new URL('./audio-music.js', import.meta.url), 'utf8')
  assert.ok(!/^import /m.test(music), 'audio-music.js imports nothing')
})

test('midiToHz is concert pitch', () => {
  assert.equal(midiToHz(69), 440)
  assert.ok(Math.abs(midiToHz(60) - 261.63) < 0.01)
})

/* ── The band on a fake Web Audio context ────────────────────────────── */

test('every voice of the band plays and then frees all of its nodes', () => {
  const engine = createAudioEngine(false)
  engine.unlock()
  const ctx = engine.ctx
  const baseline = ctx.live
  assert.deepEqual(Object.keys(MUSIC_VOICES).sort(), [...VOICES].sort())
  const samples = { chord: [57, 62, 65], bass: 38, bell: 86, harmony: 72, whistle: 74, fiddle: 74 }
  for (const voice of VOICES) {
    for (const [length, vel] of [[0.1, 0.2], [1.2, 0.9]]) {
      const created = ctx.created
      assert.ok(engine.playMusicNote({ voice, midi: samples[voice] ?? null, length, vel }), `${voice} did not play`)
      assert.ok(ctx.created > created, `${voice} made no nodes`)
      assert.ok(ctx.created - created <= 7, `${voice} made ${ctx.created - created} nodes`)
      ctx.advance(3)
      assert.equal(ctx.live, baseline, `${voice} left nodes connected`)
      assert.equal(engine.musicPool.size, 0, `${voice} kept its voice`)
    }
  }
  assert.equal(engine.playMusicNote({ voice: 'nope', midi: 60, length: 1, vel: 1 }), false)
})

test('a whole cycle of music: voices under the cap, node peak under the limit, all freed at the end', () => {
  const engine = createAudioEngine(false)
  engine.unlock()
  const ctx = engine.ctx
  const baseline = ctx.live
  // The ambience may play too; count the music bus's share through its pool.
  const stolen = {}
  const steal = engine.musicPool.steal.bind(engine.musicPool)
  engine.musicPool.steal = (v) => {
    if (v) stolen[v.kind] = (stolen[v.kind] ?? 0) + 1
    steal(v)
  }
  let peakVoices = 0
  let peakLive = 0
  const frames = Math.ceil((CYCLE_SECONDS + 5) * 60)
  for (let f = 0; f < frames; f++) {
    engine.updateContinuous(sailing)
    ctx.advance(1 / 60)
    peakVoices = Math.max(peakVoices, engine.musicPool.size)
    peakLive = Math.max(peakLive, ctx.live - baseline)
  }
  assert.ok(peakVoices <= MUSIC_LIMITS.maxVoices, `music voices ${peakVoices}`)
  assert.ok(peakLive < MUSIC_NODE_LIMIT + 40, `live nodes peaked at ${peakLive}`)
  assert.ok(!stolen.whistle && !stolen.fiddle, `lead notes were cut: ${JSON.stringify(stolen)}`)
  console.log(`music peak: ${peakVoices} voices, ${peakLive} live nodes (with ambience); stolen ${JSON.stringify(stolen)}`)
  engine.updateContinuous({ ...sailing, active: false })
  ctx.advance(5)
  assert.equal(engine.musicPool.size, 0)
  assert.equal(engine.sfxPool.size, 0)
  assert.equal(ctx.live, baseline)
})

test('the music alone stays under the node limit in its busiest bars', () => {
  // Every note of a cycle played at its own time, with no ambience at all.
  const engine = createAudioEngine(false)
  engine.unlock()
  const ctx = engine.ctx
  const baseline = ctx.live
  const queue = []
  let at = 0.1
  for (const b of cycleBars()) {
    for (const n of composeBar(2, b)) queue.push({ at: at + n.beat * BEAT, n })
    at += barSeconds(b)
  }
  queue.sort((x, y) => x.at - y.at)
  let peak = 0
  let k = 0
  while (ctx.currentTime < at + 3) {
    while (k < queue.length && queue[k].at <= ctx.currentTime) engine.playMusicNote(queue[k++].n)
    ctx.advance(1 / 120)
    peak = Math.max(peak, ctx.live - baseline)
  }
  assert.equal(k, queue.length)
  assert.ok(peak < MUSIC_NODE_LIMIT, `music nodes peaked at ${peak}`)
  console.log(`music alone: ${peak} live nodes at peak`)
  assert.equal(ctx.live, baseline)
})
