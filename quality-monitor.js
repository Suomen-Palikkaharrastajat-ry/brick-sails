const QUALITY_KEY = 'palikkakehys.sails.qualityTier'
const VALID_TIERS = new Set(['high', 'balanced', 'low'])

export function detectInitialQuality({
  safeMode = false,
  storage = safeStorage(),
  nav = typeof navigator !== 'undefined' ? navigator : undefined,
  matchMedia = typeof window !== 'undefined' ? window.matchMedia?.bind(window) : undefined,
} = {}) {
  if (safeMode) return 'low'

  try {
    const saved = storage?.getItem?.(QUALITY_KEY)
    if (VALID_TIERS.has(saved)) return saved
  } catch {
    // Storage blocked: fall back to hardware heuristics.
  }

  const mem = typeof nav?.deviceMemory === 'number' ? nav.deviceMemory : null
  const cores = typeof nav?.hardwareConcurrency === 'number' ? nav.hardwareConcurrency : null
  const coarse = Boolean(matchMedia?.('(pointer: coarse)')?.matches)

  if ((mem !== null && mem <= 2) || (cores !== null && cores <= 2)) {
    return 'low'
  }
  if (coarse || (mem !== null && mem <= 4) || (cores !== null && cores <= 4)) {
    return 'balanced'
  }
  return 'high'
}

export function bufferCacheOptionsFor(tier) {
  if (tier === 'low') return { idleSweeps: 2 }
  if (tier === 'balanced') return { idleSweeps: 4 }
  return {}
}

export function samplePressure({
  perf = typeof performance !== 'undefined' ? performance : undefined,
  bufferCache = globalThis.__brickWebglBufferCache,
  isCoarse = false,
} = {}) {
  const mem = perf?.memory
  if (mem && typeof mem.usedJSHeapSize === 'number' && typeof mem.jsHeapSizeLimit === 'number' && mem.jsHeapSizeLimit > 0) {
    if (mem.usedJSHeapSize / mem.jsHeapSizeLimit > 0.75) {
      return 'memory'
    }
  }

  const caches = Array.isArray(bufferCache?.caches) ? bufferCache.caches : []
  let totalMeshes = 0
  for (const cache of caches) {
    const stats = cache?.stats?.()
    if (typeof stats?.meshes === 'number') {
      totalMeshes += stats.meshes
    }
  }
  if (isCoarse && totalMeshes > 120) {
    return 'meshes'
  }

  return null
}

export function initQualityMonitor(
  ports,
  {
    safeMode = false,
    initialTier = 'high',
    getAudioEngine = () => null,
    storage = safeStorage(),
    doc = typeof document !== 'undefined' ? document : undefined,
    perf = typeof performance !== 'undefined' ? performance : undefined,
    bufferCache = globalThis.__brickWebglBufferCache,
    isCoarse = typeof window !== 'undefined' ? Boolean(window.matchMedia?.('(pointer: coarse)')?.matches) : false,
    intervalMs = 5000,
  } = {},
) {
  setTimeout(() => ports?.qualityLoaded?.send(initialTier), 0)

  let lastReasonSent = null
  ports?.qualityTierChanged?.subscribe((rawTier) => {
    try {
      const tier = VALID_TIERS.has(rawTier) ? rawTier : 'balanced'
      getAudioEngine()?.setLowMemory?.(tier === 'low')
      if (!(safeMode && tier === 'low')) {
        try {
          storage?.setItem?.(QUALITY_KEY, tier)
        } catch {
          // Storage blocked: keep for this session only.
        }
      }
    } catch (err) {
      console.warn('[brick-sails] qualityTierChanged handler failed', err)
    }
  })

  const checkNow = () => {
    if (doc?.visibilityState === 'hidden') return null
    const reason = samplePressure({ perf, bufferCache, isCoarse })
    if (reason && reason !== lastReasonSent) {
      lastReasonSent = reason
      ports?.qualityStepDown?.send(reason)
    }
    return reason
  }

  const timer = setInterval(checkNow, intervalMs)
  return {
    checkNow,
    stop: () => clearInterval(timer),
  }
}

function safeStorage() {
  try {
    return typeof window !== 'undefined' ? window.localStorage : null
  } catch {
    return null
  }
}
