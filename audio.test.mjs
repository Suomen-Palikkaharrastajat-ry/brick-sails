// Brick Sails audio engine (audio.js) on a fake Web Audio context:
// waits for a user gesture, respects mute/musicMuted/lowMemory, plays
// pre-rendered .ogg/.m4a music loops & SFX buffers (with procedural fallback),
// keeps ambience gusty, and never leaks audio nodes.

import { test } from 'node:test'
import assert from 'node:assert/strict'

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
    this.endedFired = false
    this.onended = null
    this.playbackRate = new FakeParam(1)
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
    FakeContext.created += 1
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
    n.type = 'lowpass'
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
    n.type = 'sine'
    return n
  }
  createBufferSource() {
    const n = new FakeSource(this)
    n.buffer = null
    n.loop = false
    return n
  }
  createBuffer(_channels, length, sampleRate) {
    const data = new Float32Array(length)
    return { duration: length / sampleRate, getChannelData: () => data }
  }
  decodeAudioData(buf) {
    const tag = new TextDecoder().decode(buf)
    return Promise.resolve({ duration: tag.includes('music-') ? 60 : 0.45, tag })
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
      if (s.startAt !== null && s.stopAt <= this.currentTime) due.push(s)
      else keep.push(s)
    }
    this.sources = keep
    for (const s of due) {
      s.endedFired = true
      s.onended?.()
    }
  }
  liveNodes() {
    return this.live
  }
}
FakeContext.created = 0

globalThis.window = { AudioContext: FakeContext }

const { createAudioEngine, resolveSound, shotVariation, SOUNDS, AMBIENCE_VOICES, SFX_LIMITS, MUSIC_TRACKS } = await import('./audio.js')

const sailing = {
  active: true,
  windGain: 0.5,
  windHz: 400,
  washGain: 0.3,
  washHz: 200,
  hullGain: 0.05,
  toneHz: 0,
  toneGain: 0,
}

const flush = () => new Promise((r) => setTimeout(r, 15))

function mockFetch(urls = []) {
  return (url) => {
    urls.push(url)
    return Promise.resolve({
      ok: true,
      status: 200,
      arrayBuffer: () => Promise.resolve(new TextEncoder().encode(url).buffer),
    })
  }
}

function unlocked(muted = false, opts = {}) {
  const engine = createAudioEngine(muted, opts)
  engine.unlock()
  return { engine, ctx: engine.ctx }
}

test('nothing is made before the first user gesture', () => {
  const before = FakeContext.created
  const engine = createAudioEngine(false, { fetchImpl: null })
  engine.updateContinuous(sailing)
  engine.playSfx({ type: 'cannon' })
  assert.equal(FakeContext.created, before)
  assert.equal(engine.ctx, null)
  engine.unlock()
  assert.equal(FakeContext.created, before + 1)
})

test('events resolve to sounds; the shared Game.Audio names still work', () => {
  assert.equal(resolveSound({ type: 'cannon' }).kind, 'cannon')
  assert.equal(resolveSound('click').kind, 'click')
  assert.equal(resolveSound({ type: 'impact', strength: 1.0 }).kind, 'hitShip')
  assert.equal(resolveSound({ type: 'impact', strength: 0.5 }).kind, 'hullHit')
  assert.equal(resolveSound({ type: 'checkpoint' }).kind, 'coins')
  assert.equal(resolveSound({ type: 'coins', count: 25 }).count, 25)
  assert.equal(resolveSound({ type: 'splash', strength: 9 }).strength, 1.5)
  for (const t of ['bell', 'finish', 'horn', 'splash']) assert.equal(resolveSound({ type: t }).kind, t)
  assert.equal(resolveSound({ type: 'nope' }), null)
  assert.equal(resolveSound(null), null)
})

test('every sound plays and then frees all of its nodes (fallback & pre-rendered buffers)', async () => {
  // 1. Offline procedural fallback path
  const { engine, ctx } = unlocked(false, { fetchImpl: null })
  const baseline = ctx.liveNodes()
  for (const kind of Object.keys(SOUNDS)) {
    const created = ctx.created
    engine.playSfx({ type: kind, strength: 1, count: 30 })
    assert.ok(ctx.created > created, `${kind} made no nodes`)
    ctx.advance(3)
    assert.equal(ctx.liveNodes(), baseline, `${kind} left nodes connected`)
    assert.equal(engine.sfxPool.size, 0, `${kind} kept its voice`)
  }

  // 2. Pre-rendered .ogg/.m4a buffer playback path (only 2 nodes per hit!)
  const fetched = []
  const { engine: bufEngine, ctx: bufCtx } = unlocked(false, {
    fetchImpl: mockFetch(fetched),
    ext: 'ogg',
    baseUrl: './audio/',
  })
  await flush()
  const bufBase = bufCtx.liveNodes()
  for (const kind of Object.keys(SOUNDS)) {
    const created = bufCtx.created
    bufEngine.playSfx({ type: kind, strength: 1, count: 30 })
    assert.equal(bufCtx.created - created, 2, `${kind} pre-rendered hit should use exactly 2 nodes`)
    bufCtx.advance(2)
    assert.equal(bufCtx.liveNodes(), bufBase, `${kind} buffer hit leaked nodes`)
    assert.equal(bufEngine.sfxPool.size, 0)
  }
  assert.ok(fetched.includes('./audio/sfx-coins-big.ogg'))
})

test('every gust, wave and creak plays and then frees all of its nodes', () => {
  const { engine, ctx } = unlocked(false, { fetchImpl: null })
  const baseline = ctx.liveNodes()
  for (const kind of Object.keys(AMBIENCE_VOICES)) {
    for (const strength of [0.2, 1]) {
      const created = ctx.created
      engine.playAmbience({ kind, dur: 2, strength, hz: 500 })
      assert.ok(ctx.created > created, `${kind} made no nodes`)
      ctx.advance(4)
      assert.equal(ctx.liveNodes(), baseline, `${kind} left nodes connected`)
      assert.equal(engine.sfxPool.size, 0, `${kind} kept its voice`)
    }
  }
  engine.playAmbience({ kind: 'nope', dur: 1, strength: 1, hz: 400 })
  assert.equal(engine.sfxPool.size, 0)
})

test('cannon shots and hits stay small and free every node they make', () => {
  const { engine, ctx } = unlocked(false, { fetchImpl: null })
  const baseline = ctx.liveNodes()
  const caps = { cannon: 16, enemyCannon: 14, hitShip: 12, hitDock: 12, hullHit: 12 }
  for (const [kind, cap] of Object.entries(caps)) {
    for (const strength of [0.3, 1]) {
      const created = ctx.created
      engine.playSfx({ type: kind, strength })
      const made = ctx.created - created
      assert.ok(made > 0, `${kind} made no nodes`)
      assert.ok(made <= cap, `${kind} made ${made} nodes`)
      ctx.advance(3)
      assert.equal(ctx.liveNodes(), baseline, `${kind} left nodes connected`)
      assert.equal(engine.sfxPool.size, 0, `${kind} kept its voice`)
    }
  }
  for (let i = 0; i < 12; i++) {
    engine.playSfx({ type: i % 2 ? 'hitShip' : 'cannon' })
    ctx.advance(0.07)
  }
  ctx.advance(3)
  assert.equal(ctx.liveNodes(), baseline)
  assert.equal(engine.sfxPool.size, 0)
})

test('no two cannon shots are alike, but each stays near the design', () => {
  const seen = new Set()
  for (let i = 0; i < 50; i++) {
    const { pitch, level, tail } = shotVariation()
    assert.ok(pitch >= 0.93 && pitch <= 1.07, `pitch ${pitch}`)
    assert.ok(level >= 0.88 && level <= 1.12, `level ${level}`)
    assert.ok(tail >= 0.85 && tail <= 1.15, `tail ${tail}`)
    seen.add(`${pitch}:${level}`)
  }
  assert.ok(seen.size > 45)
  assert.deepEqual(shotVariation(() => 0.5), { pitch: 1, level: 1, tail: 1 })
})

test('no constant wind or sea: the fixed graph has no looping ambience sources', () => {
  const { engine, ctx } = unlocked(false, { fetchImpl: null })
  engine.updateContinuous(sailing)
  assert.equal(ctx.sources.filter((s) => s.loop || s.stopAt === Infinity).length, 0)
})

test('while sailing, wind and waves come and go as single events', () => {
  const { engine, ctx } = unlocked(false, { fetchImpl: null })
  const kinds = []
  const play = engine.playAmbience
  engine.playAmbience = (event) => {
    kinds.push(event.kind)
    play(event)
  }
  for (let frame = 0; frame < 60 * 120; frame++) {
    engine.updateContinuous(sailing)
    ctx.advance(1 / 60)
  }
  assert.ok(kinds.includes('gust') && kinds.includes('swell'), kinds.join(','))
  assert.ok(kinds.length < 60, `${kinds.length} events in two minutes`)
})

test('muted, nothing is made; unmuted again, sounds play', () => {
  const { engine, ctx } = unlocked(true, { fetchImpl: null })
  const created = ctx.created
  engine.playSfx({ type: 'cannon' })
  engine.updateContinuous(sailing)
  assert.equal(ctx.created, created)
  engine.setMuted(false)
  engine.playSfx({ type: 'cannon' })
  assert.ok(ctx.created > created)
})

test('a long noisy battle keeps the voices and nodes bounded', async () => {
  const { engine, ctx } = unlocked(false, { fetchImpl: mockFetch(), ext: 'ogg', baseUrl: './audio/' })
  await flush()
  const baseline = ctx.liveNodes()
  const kinds = Object.keys(SOUNDS)
  let maxLive = 0
  let maxVoices = 0
  for (let frame = 0; frame < 36000; frame++) {
    engine.updateContinuous(sailing)
    const n = frame % 3 === 0 ? 4 : 1
    for (let i = 0; i < n; i++) {
      engine.playSfx({ type: kinds[(frame * 7 + i * 13) % kinds.length], strength: 1, count: 5 })
    }
    ctx.advance(1 / 60)
    maxLive = Math.max(maxLive, ctx.liveNodes())
    maxVoices = Math.max(maxVoices, engine.sfxPool.size)
  }
  assert.ok(maxVoices <= SFX_LIMITS.maxVoices, `voices ${maxVoices}`)
  assert.ok(maxLive < 120, `live nodes peaked at ${maxLive}`)

  engine.updateContinuous({ ...sailing, active: false })
  ctx.advance(5)
  assert.equal(engine.sfxPool.size, 0)
  assert.equal(engine.currentMusicId, null)
  assert.equal(ctx.liveNodes(), baseline)
})

test('the music plays while sailing and stops when the voyage ends', async () => {
  const fetched = []
  const { engine, ctx } = unlocked(false, { fetchImpl: mockFetch(fetched), ext: 'ogg', baseUrl: './audio/' })
  await flush()
  const baseline = ctx.liveNodes()

  engine.updateContinuous(sailing)
  await flush()
  assert.ok(MUSIC_TRACKS.includes(engine.currentMusicId))

  engine.updateContinuous({ ...sailing, active: false })
  ctx.advance(2)
  assert.equal(engine.currentMusicId, null)
  assert.equal(ctx.liveNodes(), baseline)
})

test('the music mute silences the music, not the effects', async () => {
  const fetched = []
  const { engine, ctx } = unlocked(false, { fetchImpl: mockFetch(fetched), ext: 'ogg', baseUrl: './audio/' })
  await flush()
  engine.setMusicMuted(true)
  assert.equal(engine.muted, false)
  engine.updateContinuous(sailing)
  await flush()
  assert.equal(engine.currentMusicId, null)
  assert.ok(!fetched.some((u) => u.includes('music-')))
  const created = ctx.created
  engine.playSfx({ type: 'cannon' })
  assert.ok(ctx.created > created)
  ctx.advance(2)
})

test('the music comes back when the music mute is lifted', async () => {
  const { engine, ctx } = unlocked(false, { fetchImpl: mockFetch(), ext: 'ogg', baseUrl: './audio/' })
  await flush()
  engine.setMusicMuted(true)
  engine.updateContinuous(sailing)
  await flush()
  assert.equal(engine.currentMusicId, null)
  engine.setMusicMuted(false)
  engine.updateContinuous(sailing)
  await flush()
  assert.ok(MUSIC_TRACKS.includes(engine.currentMusicId))
  engine.updateContinuous({ ...sailing, active: false })
  ctx.advance(2)
})

test('the effects mute silences effects but leaves the music setting alone', async () => {
  const { engine, ctx } = unlocked(false, { fetchImpl: mockFetch(), ext: 'ogg', baseUrl: './audio/' })
  await flush()
  engine.setMusicMuted(true)
  engine.setMuted(true)
  engine.setMuted(false)
  assert.equal(engine.musicMuted, true)
  engine.updateContinuous(sailing)
  await flush()
  assert.equal(engine.currentMusicId, null)
  const created = ctx.created
  engine.setMuted(true)
  engine.playSfx({ type: 'cannon' })
  assert.equal(ctx.created, created)
})

test('a music mute saved before start-up holds from the first frame', async () => {
  const { engine } = unlocked(false, { musicMuted: true, fetchImpl: mockFetch(), ext: 'ogg', baseUrl: './audio/' })
  assert.equal(engine.musicMuted, true)
  engine.updateContinuous(sailing)
  await flush()
  assert.equal(engine.currentMusicId, null)
})

test('in safe mode (lowMemory) no music plays, sounds still do', async () => {
  const fetched = []
  const { engine, ctx } = unlocked(false, { lowMemory: true, fetchImpl: mockFetch(fetched), ext: 'm4a', baseUrl: './audio/' })
  engine.updateContinuous(sailing)
  await flush()
  assert.equal(engine.currentMusicId, null)
  assert.ok(!fetched.some((u) => u.includes('music-')))
  const created = ctx.created
  engine.playSfx({ type: 'cannon' })
  assert.ok(ctx.created > created)
})

test('an iOS-interrupted context is resumed on the next sound', () => {
  const { engine, ctx } = unlocked(false, { fetchImpl: null })
  ctx.state = 'interrupted'
  engine.playSfx({ type: 'bell' })
  assert.equal(ctx.state, 'running')
})

test('muting stops every voice and music at once', async () => {
  const { engine, ctx } = unlocked(false, { fetchImpl: mockFetch(), ext: 'ogg', baseUrl: './audio/' })
  await flush()
  for (let i = 0; i < 6; i++) engine.playSfx({ type: 'bell' })
  engine.updateContinuous(sailing)
  await flush()
  assert.ok(engine.sfxPool.size > 0)
  assert.ok(engine.currentMusicId !== null)
  engine.setMuted(true)
  assert.equal(engine.sfxPool.size, 0)
  assert.equal(engine.currentMusicId, null)
  ctx.advance(1)
})

test('every sound Sails.Sound sends has a voice and pre-rendered file in audio.js', async () => {
  const { readFileSync } = await import('node:fs')
  const elm = readFileSync(new URL('./src/Sails/Sound.elm', import.meta.url), 'utf8')
  const names = [...elm.matchAll(/(?:kind|withStrength|Encode\.string) "([A-Za-z]+)"/g)].map((m) => m[1])
  const types = names.filter((n) => n !== 'type')
  assert.ok(types.length >= 20, `found ${types.length}`)
  for (const t of types) assert.ok(resolveSound({ type: t }), `${t} has no sound`)
})

class FakeElement {
  constructor(tag, attrs = {}, parent = null) {
    this.tagName = tag.toUpperCase()
    this.attrs = attrs
    this.parent = parent
    this.disabled = false
  }
  matches(selector) {
    return selector.split(',').some((part) => {
      const s = part.trim()
      const attr = /^\[([\w-]+)\]$/.exec(s)
      if (attr) return attr[1] in this.attrs
      return /^[a-z]+$/.test(s) && s.toUpperCase() === this.tagName
    })
  }
  closest(selector) {
    for (let el = this; el; el = el.parent) if (el.matches(selector)) return el
    return null
  }
}

test('a click ticks, but not on a game control marked data-no-click-sfx', () => {
  const listeners = {}
  globalThis.document = {
    hidden: false,
    addEventListener: (type, fn) => {
      listeners[type] = fn
    },
  }
  try {
    const { engine, ctx } = unlocked(false, { fetchImpl: null })
    const click = (target) => {
      const before = ctx.created
      listeners.click({ target })
      return ctx.created - before
    }
    const fire = new FakeElement('button', { 'data-no-click-sfx': '' })
    const icon = new FakeElement('span', {}, fire)
    assert.equal(click(fire), 0, 'the fire button ticked')
    assert.equal(click(icon), 0, 'an icon inside the fire button ticked')
    ctx.advance(1)
    assert.ok(click(new FakeElement('button')) > 0, 'a plain button did not tick')
  } finally {
    delete globalThis.document
  }
})

test('setLowMemory stops active music without throwing when ctx exists', async () => {
  const { engine, ctx } = unlocked(false, { fetchImpl: mockFetch(), ext: 'ogg', baseUrl: './audio/' })
  await flush()
  engine.updateContinuous(sailing)
  await flush()
  assert.ok(engine.currentMusicId !== null)
  engine.setLowMemory(true)
  assert.equal(engine.lowMemory, true)
  ctx.advance(1)
  assert.equal(engine.currentMusicId, null)
})
