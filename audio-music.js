/**
 * Brick Sails pre-rendered sea-shanty track catalog and selection helpers.
 *
 * Each track is offline-rendered into `public/audio/<id>.ogg` (Vorbis) and
 * `public/audio/<id>.m4a` (AAC fallback for Safari/iOS < 17) by
 * `tools/music/build.sh` on a circular buffer for gapless Web Audio looping.
 */

export const MUSIC_TRACKS = [
  'music-sails-voyage',
  'music-sails-shanty',
  'music-sails-horizon',
]

export const MUSIC_TRACK_META = {
  'music-sails-voyage': {
    title: 'Blow the Man Down (trad.)',
    key: 'G major',
    meter: '2/4',
    bpm: 128,
  },
  'music-sails-shanty': {
    title: 'Drunken Sailor (trad.)',
    key: 'D dorian',
    meter: '2/4',
    bpm: 124,
  },
  'music-sails-horizon': {
    title: 'Horizon (original shanty)',
    key: 'C major',
    meter: '4/4',
    bpm: 120,
  },
}

/** Deterministic PRNG (mulberry32), shared with `audio-ambience.test.mjs`. */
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

export function midiToHz(midi) {
  return 440 * Math.pow(2, (midi - 69) / 12)
}

/** Deterministic starting track index for a voyage seed. */
export function startTrackIndexForSeed(seed) {
  let h = (seed | 0) ^ 0x9e3779b1
  h = Math.imul(h ^ (h >>> 16), 0x7feb352d)
  h = Math.imul(h ^ (h >>> 15), 0x846ca68b)
  return ((h ^ (h >>> 16)) >>> 0) % MUSIC_TRACKS.length
}

/** Advance to the next track in the sailing rotation. */
export function nextTrackIndex(index) {
  return ((index | 0) + 1 + MUSIC_TRACKS.length) % MUSIC_TRACKS.length
}

/** Pick Ogg Vorbis where supported, AAC (.m4a) otherwise (Safari/iOS < 17). */
export function selectAudioExt(doc = globalThis.document) {
  try {
    return doc?.createElement?.('audio')?.canPlayType?.('audio/ogg; codecs="vorbis"') ? 'ogg' : 'm4a'
  } catch {
    return 'm4a'
  }
}

export function defaultAudioBaseUrl() {
  const base = (typeof import.meta !== 'undefined' && import.meta.env?.BASE_URL) || './'
  return `${base.endsWith('/') ? base : `${base}/`}audio/`
}
