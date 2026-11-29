/**
 * When the sea and the wind speak up, for the Brick Sails synthesizer
 * (`audio.js`). Pure (no Web Audio), tested in `audio-ambience.test.mjs`.
 *
 * There is no constant wind or sea bed: a steady hiss under the music tires
 * the ear over a long voyage. Instead the per-frame telemetry sets how
 * *often* and how *strongly* single events come:
 *
 * - `gust`: a puff of wind swelling and dying away (bandpassed air, with a
 *   faint whistle when it is strong). From `windGain` / `windHz`.
 * - `swell`: a wave rolling in under the hull and breaking with a little
 *   fizz. From `washGain` / `washHz` (the ship's speed).
 * - `creak`: a short wooden groan of the hull, only when the ship heels
 *   over. From `hullGain`.
 *
 * Every kind leaves at least `minGap` seconds of silence after each event,
 * and its gaps shrink from `calmGap` (barely any wind) to `stormGap` (a gale)
 * but never vanish, so even a storm comes in gusts with quiet in between.
 */

export const AMBIENCE = {
  gust: { threshold: 0.06, minGap: 3, calmGap: 20, stormGap: 6, minDur: 1.6, maxDur: 3.4, firstDelay: [2, 7] },
  swell: { threshold: 0.04, minGap: 2.5, calmGap: 16, stormGap: 5, minDur: 1.4, maxDur: 2.8, firstDelay: [1.5, 5] },
  creak: { threshold: 0.3, minGap: 5, calmGap: 22, stormGap: 9, minDur: 0.25, maxDur: 0.55, firstDelay: [3, 9] },
}

export const AMBIENCE_KINDS = Object.keys(AMBIENCE)

const clamp01 = (x) => Math.max(0, Math.min(1, Number.isFinite(x) ? x : 0))
const lerp = (a, b, k) => a + (b - a) * k

/** How hard each kind is driven by the telemetry, 0..1. */
export function intensities(telemetry) {
  return {
    gust: clamp01((telemetry?.windGain ?? 0) / 0.9),
    swell: clamp01((telemetry?.washGain ?? 0) / 0.6),
    creak: clamp01((telemetry?.hullGain ?? 0) / 0.2),
  }
}

/** Seconds of quiet after an event of `kind`, at intensity `i`. */
export function gapAfter(kind, i, r) {
  const k = AMBIENCE[kind]
  return Math.max(k.minGap, lerp(k.calmGap, k.stormGap, clamp01(i)) * (0.6 + 0.8 * r))
}

/** A fresh schedule: nothing planned yet. */
export function initialAmbience() {
  return { next: { gust: null, swell: null, creak: null } }
}

function makeEvent(kind, i, telemetry, at, rand) {
  const k = AMBIENCE[kind]
  const dur = lerp(k.minDur, k.maxDur, rand()) * (0.85 + 0.3 * i)
  const strength = i * (0.7 + 0.3 * rand())
  let hz
  if (kind === 'gust') hz = Math.max(220, Math.min(2200, (telemetry?.windHz ?? 400) * (1.1 + 0.6 * rand())))
  else if (kind === 'swell') hz = Math.max(250, Math.min(1100, 300 + 600 * i + 200 * rand()))
  else hz = 120 + 90 * rand()
  return { kind, at, dur, strength, hz }
}

/**
 * Advance the schedule to `now` (seconds): returns `{ state, events }`, the
 * new schedule and the events that start now, each
 * `{ kind, at, dur, strength (0..1), hz }`. `rand` is a `() => [0, 1)`.
 * Inactive telemetry (no voyage) clears the schedule.
 */
export function planAmbience(state, now, telemetry, rand = Math.random) {
  if (!telemetry?.active) return { state: initialAmbience(), events: [] }
  const level = intensities(telemetry)
  const next = { ...state.next }
  const events = []
  for (const kind of AMBIENCE_KINDS) {
    const k = AMBIENCE[kind]
    const i = level[kind]
    if (i < k.threshold) {
      // Calm: nothing planned; the first event after it picks up comes after
      // a fresh delay, not at once.
      if (next[kind] !== null && next[kind] <= now) next[kind] = null
      continue
    }
    if (next[kind] === null) {
      const [lo, hi] = k.firstDelay
      next[kind] = now + lerp(lo, hi, rand())
      continue
    }
    if (now >= next[kind]) {
      const event = makeEvent(kind, i, telemetry, now, rand)
      events.push(event)
      next[kind] = now + event.dur + gapAfter(kind, i, rand())
    }
  }
  return { state: { next }, events }
}
