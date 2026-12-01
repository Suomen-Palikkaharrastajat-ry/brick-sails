// Build src/Sails/IslandTemplates.elm from the LDraw island templates in
// starters/islands/*.ldr. Run from the repo root:
//   node starters/build-islands.mjs
//
// Each .ldr file uses authentic LDraw coordinates:
//   1 stud = 20 LDU, 1 plate = 8 LDU, 1 brick = 24 LDU, -Y is up.
// A standard LDraw part placed at (x, y, z) has its top surface at y and its
// bottom at y + heightLdu. Max bottom Y sets the island's bottom (0 plates);
// each cell keeps the highest top elevation (in plates) and its tier color.

import { readdirSync, readFileSync, writeFileSync } from 'node:fs'
import { join } from 'node:path'
import { spawnSync } from 'node:child_process'

export const WORLD_SPAN_BY_ROLE = {
  hub: 2.08,
  harbour: 2.08,
  treasure: 2.08,
  skerry: 2.08,
}

// Standard catalog LDraw brick & plate footprint table: [studsX, studsZ, heightLdu].
export const PART_DIMS = {
  '3001': [4, 2, 24], // Brick 2 x 4
  '3002': [3, 2, 24], // Brick 2 x 3
  '3003': [2, 2, 24], // Brick 2 x 2
  '3004': [2, 1, 24], // Brick 1 x 2
  '3005': [1, 1, 24], // Brick 1 x 1
  '3008': [8, 1, 24], // Brick 1 x 8
  '3009': [6, 1, 24], // Brick 1 x 6
  '3010': [4, 1, 24], // Brick 1 x 4
  '3020': [4, 2, 8], // Plate 2 x 4
  '3021': [3, 2, 8], // Plate 2 x 3
  '3022': [2, 2, 8], // Plate 2 x 2
  '3023': [2, 1, 8], // Plate 1 x 2
  '3023b': [2, 1, 8], // Plate 1 x 2
  '3024': [1, 1, 8], // Plate 1 x 1
  '3031': [4, 4, 8], // Plate 4 x 4
  '3032': [6, 4, 8], // Plate 4 x 6
  '3034': [8, 2, 8], // Plate 2 x 8
  '3035': [8, 4, 8], // Plate 4 x 8
  '3036': [8, 6, 8], // Plate 6 x 8
  '3460': [8, 1, 8], // Plate 1 x 8
  '3622': [3, 1, 24], // Brick 1 x 3
  '3623': [3, 1, 8], // Plate 1 x 3
  '3666': [6, 1, 8], // Plate 1 x 6
  '3710': [4, 1, 8], // Plate 1 x 4
  '3795': [6, 2, 8], // Plate 2 x 6
  '3958': [6, 6, 8], // Plate 6 x 6
  '41539': [8, 8, 8], // Plate 8 x 8
}

export const TIER_BY_COLOR = {
  19: 'Beach', // Tan
  28: 'Shore', // Dark Tan
  2: 'Grass', // Green
  71: 'Hill', // Light Bluish Gray
}

function normalizePartName(raw) {
  return raw.trim().toLowerCase().replace(/^s\\/, '').replace(/\.dat$/i, '')
}

export function tierFromColor(color) {
  return TIER_BY_COLOR[color] ?? 'Hill'
}

export function parseLdrParts(ldrText) {
  const parts = []
  let declaredGrid = null
  const lines = ldrText.split(/\r?\n/)
  for (let idx = 0; idx < lines.length; idx++) {
    const trimmed = lines[idx].trim()
    const gridMatch = trimmed.match(/^0\s+!ISLAND_GRID\s+(\d+)\s*$/i)
    if (gridMatch) {
      declaredGrid = Number(gridMatch[1])
      continue
    }
    if (!trimmed || !trimmed.startsWith('1 ')) continue
    const tokens = trimmed.split(/\s+/)
    if (tokens.length < 15) {
      throw new Error(`Invalid type-1 line ${idx + 1}: ${trimmed}`)
    }
    const color = Number(tokens[1])
    const x = Number(tokens[2])
    const y = Number(tokens[3])
    const z = Number(tokens[4])
    const m = tokens.slice(5, 14).map(Number)
    const partName = normalizePartName(tokens.slice(14).join(' '))
    const dims = PART_DIMS[partName]
    if (!dims) {
      throw new Error(`Unknown island part "${partName}" on line ${idx + 1}`)
    }
    if ([color, x, y, z, ...m].some((v) => !Number.isFinite(v))) {
      throw new Error(`Non-numeric transform on line ${idx + 1}`)
    }
    parts.push({ color, x, y, z, m, partName, dims })
  }
  if (parts.length === 0) {
    throw new Error('Island template contains zero LDraw parts')
  }
  return { parts, declaredGrid }
}

export function compileIslandLdr(ldrText, { role = 'hub' } = {}) {
  const { parts, declaredGrid } = parseLdrParts(ldrText)
  const maxBottomY = Math.max(...parts.map((p) => p.y + p.dims[2]))

  const stamped = []
  let minStudX = Infinity
  let maxStudX = -Infinity
  let minStudZ = Infinity
  let maxStudZ = -Infinity

  for (const part of parts) {
    const [w, d] = part.dims
    const [a, , c, , , , g, , i] = part.m
    const topPlates = Math.round((maxBottomY - part.y) / 8)
    const tier = tierFromColor(part.color)

    for (let sx = 0; sx < w; sx++) {
      for (let sz = 0; sz < d; sz++) {
        const lx = (-w / 2 + sx + 0.5) * 20
        const lz = (-d / 2 + sz + 0.5) * 20
        const wx = a * lx + c * lz + part.x
        const wz = g * lx + i * lz + part.z
        const ix = Math.round(wx / 20 - 0.5)
        const iz = Math.round(wz / 20 - 0.5)
        minStudX = Math.min(minStudX, ix)
        maxStudX = Math.max(maxStudX, ix)
        minStudZ = Math.min(minStudZ, iz)
        maxStudZ = Math.max(maxStudZ, iz)
        stamped.push({ ix, iz, plates: topPlates, tier })
      }
    }
  }

  const maxHalf = Math.max(
    Math.abs(minStudX),
    Math.abs(maxStudX + 1),
    Math.abs(minStudZ),
    Math.abs(maxStudZ + 1),
  )
  const gridSize = declaredGrid ?? 2 * maxHalf
  const half = Math.floor(gridSize / 2)
  const originX = -half
  const originZ = -half

  const cells = new Array(gridSize * gridSize).fill(null)
  for (const s of stamped) {
    const gx = s.ix - originX
    const gz = s.iz - originZ
    if (gx < 0 || gx >= gridSize || gz < 0 || gz >= gridSize) {
      throw new Error(`Stamped stud out of bounds (${s.ix}, ${s.iz}) -> (${gx}, ${gz}) for grid ${gridSize}`)
    }
    const idx = gz * gridSize + gx
    const prev = cells[idx]
    if (!prev || s.plates >= prev.plates) {
      cells[idx] = { plates: s.plates, tier: s.tier }
    }
  }

  return {
    width: gridSize,
    depth: gridSize,
    worldSpan: WORLD_SPAN_BY_ROLE[role] ?? 2.08,
    partCount: parts.length,
    cells,
  }
}

export function loadAllTemplates(dir = join('starters', 'islands')) {
  const files = readdirSync(dir).filter((f) => f.endsWith('.ldr')).sort()
  return files.map((file) => {
    const base = file.replace(/\.ldr$/, '')
    const [roleKey, variantKey] = base.split('-')
    const grid = compileIslandLdr(readFileSync(join(dir, file), 'utf8'), { role: roleKey })
    return { file, roleKey, variantKey, ...grid }
  })
}

function roleConstructor(roleKey) {
  switch (roleKey) {
    case 'hub':
      return 'Hub'
    case 'harbour':
      return 'HarbourIsle'
    case 'treasure':
      return 'TreasureIsle'
    case 'skerry':
      return 'Skerry'
    default:
      throw new Error(`Unknown island role prefix: ${roleKey}`)
  }
}

function cellGlyph(cell) {
  if (!cell) return '.'
  if (cell.tier === 'Beach' && cell.plates === 2) return 'b'
  if (cell.tier === 'Shore' && cell.plates === 4) return 's'
  if (cell.tier === 'Grass' && cell.plates === 6) return 'g'
  if (cell.tier === 'Hill' && cell.plates === 8) return 'h'
  if (cell.tier === 'Hill' && cell.plates === 10) return 't'
  throw new Error(`Unsupported cell encoding (${cell.tier}, ${cell.plates} plates)`)
}

function toRows(template) {
  const rows = []
  for (let iz = 0; iz < template.depth; iz++) {
    let row = ''
    for (let ix = 0; ix < template.width; ix++) {
      row += cellGlyph(template.cells[iz * template.width + ix])
    }
    rows.push(row)
  }
  return rows
}

export function renderTemplatesElm(templates) {
  const byRole = {
    hub: [],
    harbour: [],
    treasure: [],
    skerry: [],
  }
  for (const t of templates) {
    if (!byRole[t.roleKey]) throw new Error(`Unknown role ${t.roleKey}`)
    byRole[t.roleKey].push(t)
  }

  const defs = templates
    .map((t) => {
      const fnName = `${t.roleKey}${t.variantKey.toUpperCase()}`
      const rows = toRows(t).map((r) => JSON.stringify(r)).join('\n        , ')
      return `${fnName} : Grid\n${fnName} =\n    IslandGrid.fromRows ${t.worldSpan}\n        [ ${rows}\n        ]`
    })
    .join('\n\n\n')

  const roleCases = Object.entries(byRole)
    .map(([roleKey, list]) => {
      const ctor = roleConstructor(roleKey)
      const names = list.map((t) => `${t.roleKey}${t.variantKey.toUpperCase()}`)
      if (names.length < 2) throw new Error(`Role ${roleKey} needs at least 2 templates`)
      return `        ${ctor} ->\n            if modBy 2 variant == 0 then\n                ${names[0]}\n\n            else\n                ${names[1]}`
    })
    .join('\n\n')

  return `module Sails.IslandTemplates exposing (templateFor)

{-| Baked height-tier grids generated from the real LDraw island templates in
\`starters/islands/*.ldr\`. Generated by \`node starters/build-islands.mjs\`; do
not edit by hand.
-}

import Sails.IslandGrid as IslandGrid exposing (Grid)
import Sails.Types exposing (IslandRole(..))


{-| Select the pre-baked brick grid for an island role and variant index
(0 = \`-a\`, 1 = \`-b\`).
-}
templateFor : IslandRole -> Int -> Grid
templateFor role variant =
    case role of
${roleCases}


${defs}
`
}

if (import.meta.url === `file://${process.argv[1]}`) {
  const templates = loadAllTemplates()
  const elmSource = renderTemplatesElm(templates)
  const out = join('src', 'Sails', 'IslandTemplates.elm')
  writeFileSync(out, elmSource)
  const fmt = spawnSync('elm-format', ['--yes', out], { stdio: 'inherit' })
  if (fmt.status !== 0) {
    console.warn(`elm-format warning/non-zero on ${out}; run elm-format --yes ${out}`)
  }
  console.log(`wrote ${out} (${templates.length} island templates)`)
}
