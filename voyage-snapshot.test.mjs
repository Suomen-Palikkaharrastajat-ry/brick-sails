// The voyage snapshot store (voyage-snapshot.js): a saved voyage comes back
// as the same string, only while it is fresh; corrupt or stale entries are
// dropped, and broken storage never throws.

import { test } from 'node:test'
import assert from 'node:assert/strict'
import { DEFAULT_MAX_AGE_MS, createVoyageSnapshotStore } from './voyage-snapshot.js'

const KEY = 'sails.voyageSnapshot'
const JSON_TEXT = '{"version":1,"voyage":"sea"}'

function memoryStorage(initial = {}) {
  const data = { ...initial }
  return {
    data,
    getItem: (k) => (k in data ? data[k] : null),
    setItem: (k, v) => {
      data[k] = String(v)
    },
    removeItem: (k) => {
      delete data[k]
    },
  }
}

const throwingStorage = {
  getItem() {
    throw new Error('SecurityError')
  },
  setItem() {
    throw new Error('QuotaExceededError')
  },
  removeItem() {
    throw new Error('SecurityError')
  },
}

/** A store on a manual clock. */
function setup({ storage = memoryStorage(), start = 1_000_000, maxAgeMs } = {}) {
  let clock = start
  const store = createVoyageSnapshotStore({ storage, now: () => clock, maxAgeMs })
  return { storage, store, advance: (ms) => (clock += ms), setClock: (t) => (clock = t) }
}

test('save then load returns the same string', () => {
  const { storage, store } = setup()
  assert.equal(store.save(JSON_TEXT), true)
  assert.deepEqual(JSON.parse(storage.data[KEY]).json, JSON_TEXT)
  assert.equal(store.load(), JSON_TEXT)
})

test('load after maxAgeMs returns null and drops the entry', () => {
  const { storage, store, advance } = setup()
  store.save(JSON_TEXT)
  advance(DEFAULT_MAX_AGE_MS)
  assert.equal(store.load(), JSON_TEXT, 'exactly maxAgeMs old is still fresh')
  advance(1)
  assert.equal(store.load(), null)
  assert.equal(KEY in storage.data, false)
})

test('a custom maxAgeMs is honoured', () => {
  const { store, advance } = setup({ maxAgeMs: 1000 })
  store.save(JSON_TEXT)
  advance(1001)
  assert.equal(store.load(), null)
})

test('a savedAt in the future returns null and drops the entry', () => {
  const { storage, store, setClock } = setup({ start: 5_000_000 })
  store.save(JSON_TEXT)
  setClock(4_000_000)
  assert.equal(store.load(), null)
  assert.equal(KEY in storage.data, false)
})

test('corrupt JSON in storage returns null and removes it', () => {
  const storage = memoryStorage({ [KEY]: '{not json' })
  const { store } = setup({ storage })
  assert.equal(store.load(), null)
  assert.equal(KEY in storage.data, false)
})

test('a record without a usable json string or savedAt returns null and is removed', () => {
  for (const bad of [
    JSON.stringify({ savedAt: 1_000_000 }),
    JSON.stringify({ json: '', savedAt: 1_000_000 }),
    JSON.stringify({ json: 42, savedAt: 1_000_000 }),
    JSON.stringify({ json: JSON_TEXT, savedAt: 'soon' }),
    JSON.stringify(null),
    JSON.stringify('just a string'),
  ]) {
    const storage = memoryStorage({ [KEY]: bad })
    assert.equal(setup({ storage }).store.load(), null, bad)
    assert.equal(KEY in storage.data, false, `removed: ${bad}`)
  }
})

test('storage that throws: save returns false and load returns null', () => {
  const { store } = setup({ storage: throwingStorage })
  assert.equal(store.save(JSON_TEXT), false)
  assert.equal(store.load(), null)
  assert.doesNotThrow(() => store.clear())
})

test('a full storage (quota exceeded) makes save return false and stores nothing', () => {
  const storage = memoryStorage()
  storage.setItem = () => {
    throw new Error('QuotaExceededError')
  }
  const { store } = setup({ storage })
  assert.equal(store.save(JSON_TEXT), false)
  assert.equal(KEY in storage.data, false)
})

test('a missing storage object never throws', () => {
  const store = createVoyageSnapshotStore({ storage: null, now: () => 0 })
  assert.equal(store.save(JSON_TEXT), false)
  assert.equal(store.load(), null)
  assert.doesNotThrow(() => store.clear())
})

test('save of an empty or non-string value returns false and stores nothing', () => {
  for (const bad of ['', 0, null, undefined, {}, ['x'], 42]) {
    const { storage, store } = setup()
    assert.equal(store.save(bad), false, String(bad))
    assert.equal(KEY in storage.data, false, String(bad))
  }
})

test('clear removes the entry', () => {
  const { storage, store } = setup()
  store.save(JSON_TEXT)
  assert.equal(KEY in storage.data, true)
  store.clear()
  assert.equal(KEY in storage.data, false)
  assert.equal(store.load(), null)
})

test('clear with throwing storage does not throw', () => {
  const { store } = setup({ storage: throwingStorage })
  assert.doesNotThrow(() => store.clear())
})

test('load with nothing stored returns null and leaves storage alone', () => {
  const storage = memoryStorage({ other: 'keep' })
  const { store } = setup({ storage })
  assert.equal(store.load(), null)
  assert.deepEqual(storage.data, { other: 'keep' })
})

test('a custom key keeps snapshots apart', () => {
  const storage = memoryStorage()
  const a = createVoyageSnapshotStore({ storage, now: () => 0, key: 'a' })
  const b = createVoyageSnapshotStore({ storage, now: () => 0, key: 'b' })
  a.save('one')
  assert.equal(b.load(), null)
  assert.equal(a.load(), 'one')
})
