import test from 'node:test'
import assert from 'node:assert/strict'
import { bufferCacheOptionsFor, detectInitialQuality, initQualityMonitor, samplePressure } from './quality-monitor.js'

test('detectInitialQuality returns low in safeMode', () => {
  assert.equal(detectInitialQuality({ safeMode: true, nav: { deviceMemory: 16, hardwareConcurrency: 12 } }), 'low')
})

test('detectInitialQuality respects saved tier in storage', () => {
  const storage = { getItem: () => 'balanced' }
  assert.equal(detectInitialQuality({ safeMode: false, storage, nav: { deviceMemory: 16, hardwareConcurrency: 12 } }), 'balanced')
})

test('detectInitialQuality classifies low-RAM / low-core / coarse-pointer devices', () => {
  const empty = { getItem: () => null }
  assert.equal(detectInitialQuality({ storage: empty, nav: { deviceMemory: 2, hardwareConcurrency: 8 } }), 'low')
  assert.equal(detectInitialQuality({ storage: empty, nav: { deviceMemory: 4, hardwareConcurrency: 8 } }), 'balanced')
  assert.equal(
    detectInitialQuality({
      storage: empty,
      nav: { deviceMemory: 8, hardwareConcurrency: 8 },
      matchMedia: () => ({ matches: true }),
    }),
    'balanced',
  )
  assert.equal(
    detectInitialQuality({
      storage: empty,
      nav: { deviceMemory: 8, hardwareConcurrency: 8 },
      matchMedia: () => ({ matches: false }),
    }),
    'high',
  )
})

test('bufferCacheOptionsFor maps tiers to idleSweeps', () => {
  assert.deepEqual(bufferCacheOptionsFor('low'), { idleSweeps: 2 })
  assert.deepEqual(bufferCacheOptionsFor('balanced'), { idleSweeps: 4 })
  assert.deepEqual(bufferCacheOptionsFor('high'), {})
})

test('samplePressure detects JS heap pressure and coarse mesh cache pressure', () => {
  assert.equal(
    samplePressure({
      perf: { memory: { usedJSHeapSize: 800, jsHeapSizeLimit: 1000 } },
      bufferCache: { caches: [] },
      isCoarse: false,
    }),
    'memory',
  )
  assert.equal(
    samplePressure({
      perf: {},
      bufferCache: { caches: [{ stats: () => ({ meshes: 130 }) }] },
      isCoarse: true,
    }),
    'meshes',
  )
  assert.equal(
    samplePressure({
      perf: {},
      bufferCache: { caches: [{ stats: () => ({ meshes: 130 }) }] },
      isCoarse: false,
    }),
    null,
  )
})

test('initQualityMonitor notifies ports on pressure and syncs audio lowMemory', () => {
  const sent = []
  let onChanged = null
  const ports = {
    qualityLoaded: { send: (v) => sent.push(['loaded', v]) },
    qualityStepDown: { send: (v) => sent.push(['stepDown', v]) },
    qualityTierChanged: { subscribe: (fn) => { onChanged = fn } },
  }
  const lowMemCalls = []
  const stored = new Map()
  const monitor = initQualityMonitor(ports, {
    safeMode: false,
    initialTier: 'balanced',
    getAudioEngine: () => ({ setLowMemory: (v) => lowMemCalls.push(v) }),
    storage: { setItem: (k, v) => stored.set(k, v) },
    doc: { visibilityState: 'visible' },
    perf: { memory: { usedJSHeapSize: 900, jsHeapSizeLimit: 1000 } },
    intervalMs: 60000,
  })

  try {
    assert.equal(monitor.checkNow(), 'memory')
    assert.deepEqual(sent, [['stepDown', 'memory']])
    onChanged('low')
    assert.deepEqual(lowMemCalls, [true])
    assert.equal(stored.get('palikkakehys.sails.qualityTier'), 'low')
  } finally {
    monitor.stop()
  }
})
