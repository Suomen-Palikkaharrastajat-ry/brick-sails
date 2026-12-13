// Brick Sails pre-rendered shanty catalog and gapless Web Audio music playback:
// verifies every track ships both .ogg and .m4a in public/audio/, deterministic
// seed selection/rotation, gapless looping, crossfade, and buffer/node cleanup.

import { test } from 'node:test'
import assert from 'node:assert/strict'
import { existsSync, statSync } from 'node:fs'
import {
  MUSIC_TRACKS,
  MUSIC_TRACK_META,
  midiToHz,
  nextTrackIndex,
  rng,
  selectAudioExt,
  startTrackIndexForSeed,
} from './audio-music.js'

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
    if (!(v > 0)) throw new RangeError('non-positive exponential ramp')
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
    this.loop = false
    this.buffer = null
    this.onended = null
    this.playbackRate = new FakeParam(1)
    ctx.sources.push(this)
  }
  start(t = 0) {
    this.startAt = t
  }
  stop(t = 0) {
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
    return new FakeSource(this)
  }
  createBuffer(_ch, len, sr) {
    const data = new Float32Array(len)
    return { duration: len / sr, getChannelData: () => data }
  }
  decodeAudioData(buf) {
    const tag = new TextDecoder().decode(buf)
    return Promise.resolve({ duration: tag.includes('music-') ? 60 : 0.4, tag })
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
    for (const s of due) s.onended?.()
  }
}

globalThis.window = { AudioContext: FakeContext }
const { createAudioEngine, SFX_FILES, SFX_EXTRA_FILES } = await import('./audio.js')

const sailing = { active: true, windGain: 0.5, windHz: 400, washGain: 0.3, washHz: 200, hullGain: 0.05, toneHz: 0, toneGain: 0 }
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

test('every declared shanty track and SFX ships both .ogg and .m4a in public/audio/', () => {
  assert.ok(MUSIC_TRACKS.length >= 3)
  const ids = [...MUSIC_TRACKS, ...Object.values(SFX_FILES), ...SFX_EXTRA_FILES]
  for (const id of ids) {
    for (const ext of ['ogg', 'm4a']) {
      const path = new URL(`./public/audio/${id}.${ext}`, import.meta.url)
      assert.ok(existsSync(path), `missing public/audio/${id}.${ext}`)
      assert.ok(statSync(path).size > 500, `empty public/audio/${id}.${ext}`)
    }
  }
  for (const id of MUSIC_TRACKS) {
    assert.ok(MUSIC_TRACK_META[id]?.title, `missing metadata for ${id}`)
  }
})

test('different seeds select every shanty track and rotation cycles cleanly', () => {
  const seen = new Set()
  for (let s = 0; s < 40; s++) {
    const idx = startTrackIndexForSeed(s)
    assert.ok(idx >= 0 && idx < MUSIC_TRACKS.length)
    seen.add(idx)
  }
  assert.equal(seen.size, MUSIC_TRACKS.length)
  assert.equal(nextTrackIndex(MUSIC_TRACKS.length - 1), 0)
  const a = rng(9)
  const b = rng(9)
  for (let i = 0; i < 10; i++) assert.equal(a(), b())
})

test('selectAudioExt picks ogg where supported and m4a otherwise', () => {
  assert.equal(selectAudioExt({ createElement: () => ({ canPlayType: () => 'probably' }) }), 'ogg')
  assert.equal(selectAudioExt({ createElement: () => ({ canPlayType: () => '' }) }), 'm4a')
  assert.equal(selectAudioExt(null), 'm4a')
})

test('midiToHz is concert pitch', () => {
  assert.equal(midiToHz(69), 440)
  assert.ok(Math.abs(midiToHz(60) - 261.63) < 0.01)
})

test('sailing music loops gaplessly, crossfades between tracks, and frees old nodes', async () => {
  const fetched = []
  const engine = createAudioEngine(false, {
    fetchImpl: mockFetch(fetched),
    ext: 'ogg',
    baseUrl: './audio/',
    seed: 1,
  })
  engine.unlock()
  await flush()
  const ctx = engine.ctx
  const baseline = ctx.live

  engine.updateContinuous(sailing)
  await flush()
  const firstTrack = engine.currentMusicId
  assert.ok(MUSIC_TRACKS.includes(firstTrack))
  assert.ok(fetched.includes(`./audio/${firstTrack}.ogg`))
  assert.equal(ctx.sources.filter((s) => s.loop && s.buffer?.tag?.includes('music-')).length, 1)

  const secondTrack = MUSIC_TRACKS[(MUSIC_TRACKS.indexOf(firstTrack) + 1) % MUSIC_TRACKS.length]
  engine.setMusicTrack(secondTrack)
  await flush()
  assert.equal(engine.currentMusicId, secondTrack)
  ctx.advance(1.2)
  // After crossfade ends, only the new track remains connected
  assert.equal(ctx.sources.filter((s) => s.loop && s.buffer?.tag?.includes('music-')).length, 1)

  // Ending the voyage fades out and returns to exact baseline live nodes
  engine.updateContinuous({ ...sailing, active: false })
  ctx.advance(1.2)
  assert.equal(engine.currentMusicId, null)
  assert.equal(ctx.live, baseline)
})

test('after a quiet break, the next voyage rotates to a fresh shanty track', async () => {
  const fetched = []
  const engine = createAudioEngine(false, {
    fetchImpl: mockFetch(fetched),
    ext: 'ogg',
    baseUrl: './audio/',
    seed: 2,
  })
  engine.unlock()
  await flush()
  const ctx = engine.ctx

  engine.updateContinuous(sailing)
  await flush()
  const first = engine.currentMusicId
  engine.updateContinuous({ ...sailing, active: false })
  ctx.advance(8)
  engine.updateContinuous(sailing)
  await flush()
  assert.notEqual(engine.currentMusicId, first)
})
