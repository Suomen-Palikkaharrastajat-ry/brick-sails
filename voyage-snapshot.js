// A short-lived copy of the voyage in progress, kept so that a page the
// browser killed and reloaded (see crash-guard.js) can resume the voyage where
// it was. Elm builds the snapshot and its codec (`Sails.VoyageSnapshot`); this
// module only stores the JSON string it is given, and hands it back.
//
// The record lives in localStorage under one key, so it is per viewer and per
// browser: it never reaches other viewers or other devices. It may be missing
// or blocked (private mode, sandboxed frames) or full (quota exceeded); then
// `save` returns false and `load` returns null, and the game simply starts a
// new voyage. A stored copy older than `maxAgeMs`, or dated in the future, is
// dropped on load. Corrupt entries are removed. What a snapshot means (whether
// it is still a voyage worth resuming) is decided by the Elm side, not here.

const defaultStorageKey = 'sails.voyageSnapshot'

/** A snapshot older than this (ms) is not resumed. */
export const DEFAULT_MAX_AGE_MS = 30 * 60 * 1000

function defaultStorage() {
  try {
    return globalThis.localStorage ?? null
  } catch {
    return null
  }
}

/**
 * Create a store for the voyage snapshot. `save(json)` stores a JSON string
 * and returns whether it was stored; `load()` returns the stored string or
 * null; `clear()` removes it. None of them throws.
 */
export function createVoyageSnapshotStore({
  storage = defaultStorage(),
  now = Date.now,
  key = defaultStorageKey,
  maxAgeMs = DEFAULT_MAX_AGE_MS,
} = {}) {
  const remove = () => {
    try {
      storage?.removeItem(key)
    } catch {
      // Nothing more can be done with storage that refuses the removal.
    }
  }

  return {
    save(json) {
      try {
        if (typeof json !== 'string' || json === '') return false
        if (!storage) return false
        storage.setItem(key, JSON.stringify({ json, savedAt: now() }))
        return true
      } catch {
        return false
      }
    },

    load() {
      try {
        const raw = storage?.getItem(key)
        if (raw == null) return null
        const record = JSON.parse(raw)
        const json = record && typeof record === 'object' ? record.json : undefined
        const savedAt = record && typeof record === 'object' ? record.savedAt : undefined
        if (typeof json !== 'string' || json === '' || !Number.isFinite(savedAt)) {
          remove()
          return null
        }
        const age = now() - savedAt
        if (age < 0 || age > maxAgeMs) {
          remove()
          return null
        }
        return json
      } catch {
        remove()
        return null
      }
    },

    clear() {
      remove()
    },
  }
}
