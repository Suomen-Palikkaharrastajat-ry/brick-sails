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

export function stripOccludedParts(ldrText) {
  const { parts } = parseLdrParts(ldrText)
  const maxBottomY = Math.max(...parts.map((p) => p.y + p.dims[2]))
  const occupied = new Set()
  const voxelsByPart = new Map()

  const lines = ldrText.split(/\r?\n/)
  const parsedByLineIdx = new Map()
  let partIdx = 0
  for (let idx = 0; idx < lines.length; idx++) {
    const trimmed = lines[idx].trim()
    if (!trimmed || !trimmed.startsWith('1 ')) continue
    const part = parts[partIdx++]
    const [w, d, h] = part.dims
    const [a, , c, , , , g, , i] = part.m
    const topPlates = Math.round((maxBottomY - part.y) / 8)
    const numPlates = Math.round(h / 8)
    const voxels = []
    for (let sx = 0; sx < w; sx++) {
      for (let sz = 0; sz < d; sz++) {
        const lx = (-w / 2 + sx + 0.5) * 20
        const lz = (-d / 2 + sz + 0.5) * 20
        const wx = a * lx + c * lz + part.x
        const wz = g * lx + i * lz + part.z
        const ix = Math.round(wx / 20 - 0.5)
        const iz = Math.round(wz / 20 - 0.5)
        for (let p = 0; p < numPlates; p++) {
          const layer = topPlates - p
          occupied.add(`${ix},${iz},${layer}`)
          voxels.push([ix, iz, layer])
        }
      }
    }
    voxelsByPart.set(idx, voxels)
    parsedByLineIdx.set(idx, part)
  }

  const keptLines = []
  let afterCount = 0
  for (let idx = 0; idx < lines.length; idx++) {
    const voxels = voxelsByPart.get(idx)
    if (!voxels) {
      keptLines.push(lines[idx])
      continue
    }
    const exposed = voxels.some(
      ([ix, iz, l]) =>
        !occupied.has(`${ix},${iz},${l + 1}`) ||
        !occupied.has(`${ix - 1},${iz},${l}`) ||
        !occupied.has(`${ix + 1},${iz},${l}`) ||
        !occupied.has(`${ix},${iz - 1},${l}`) ||
        !occupied.has(`${ix},${iz + 1},${l}`),
    )
    if (exposed) {
      keptLines.push(lines[idx])
      afterCount++
    }
  }

  return {
    ldrText: keptLines.join('\n'),
    beforeCount: parts.length,
    afterCount,
  }
}

export function loadAllTemplates(dir = join('starters', 'islands')) {
  const files = readdirSync(dir).filter((f) => f.endsWith('.ldr')).sort()
  return files.map((file) => {
    const base = file.replace(/\.ldr$/, '')
    const [roleKey, variantKey] = base.split('-')
    const rawLdr = readFileSync(join(dir, file), 'utf8')
    const { ldrText } = stripOccludedParts(rawLdr)
    const grid = compileIslandLdr(ldrText, { role: roleKey })
    return { file, roleKey, variantKey, ldrText, ...grid }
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

function cellGlyph(cell, maxHillPlates) {
  if (!cell) return '.'
  if (cell.tier === 'Beach') return 'b'
  if (cell.tier === 'Shore') return 's'
  if (cell.tier === 'Grass') return 'g'
  if (cell.tier === 'Hill') return cell.plates >= maxHillPlates ? 't' : 'h'
  throw new Error(`Unsupported cell encoding (${cell.tier}, ${cell.plates} plates)`)
}

function toRows(template) {
  const hillPlates = template.cells.filter((c) => c && c.tier === 'Hill').map((c) => c.plates)
  const maxHillPlates = hillPlates.length > 0 ? Math.max(...hillPlates) : 0
  const rows = []
  for (let iz = 0; iz < template.depth; iz++) {
    let row = ''
    for (let ix = 0; ix < template.width; ix++) {
      row += cellGlyph(template.cells[iz * template.width + ix], maxHillPlates)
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
      const ldrLines = t.ldrText
        .split(/\r?\n/)
        .map((l) => l.trim())
        .filter((l) => l.startsWith('1 '))
        .map((l) => JSON.stringify(l))
        .join('\n        , ')
      return `${fnName} : Grid\n${fnName} =\n    IslandGrid.fromRows ${t.worldSpan}\n        [ ${rows}\n        ]\n\n\n${fnName}Ldr : String\n${fnName}Ldr =\n    String.join "\\n"\n        [ ${ldrLines}\n        ]`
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

  const ldrCases = Object.entries(byRole)
    .map(([roleKey, list]) => {
      const ctor = roleConstructor(roleKey)
      const names = list.map((t) => `${t.roleKey}${t.variantKey.toUpperCase()}Ldr`)
      return `        ${ctor} ->\n            if modBy 2 variant == 0 then\n                ${names[0]}\n\n            else\n                ${names[1]}`
    })
    .join('\n\n')

  return `module Sails.IslandTemplates exposing (gridFor, ldrFor, propName, recolorLdr, templateFor, variantFor)

{-| Baked height-tier grids and outermost-layer LDraw models generated from the
real LDraw island templates in \`starters/islands/*.ldr\`. Generated by
\`node starters/build-islands.mjs\`; do not edit by hand.
-}

import Sails.IslandGrid as IslandGrid exposing (Grid)
import Sails.Types exposing (Island, IslandRole(..))
import Sails.World exposing (IslandPalette)


{-| Select the pre-baked brick grid for an island role and variant index
(0 = \`-a\`, 1 = \`-b\`).
-}
templateFor : IslandRole -> Int -> Grid
templateFor role variant =
    case role of
${roleCases}


{-| Deterministic template variant (\`0\` or \`1\`) and 90° rotation step
(\`0..3\`) chosen for \`isl\` from its world coordinates.
-}
variantFor : Island -> { variant : Int, rotSteps : Int }
variantFor isl =
    let
        hash =
            abs (round (isl.x * 13 + isl.z * 29))
    in
    { variant = modBy 2 hash
    , rotSteps = modBy 4 (hash // 2)
    }


{-| Deterministic brick template and 90° rotation chosen for \`isl\` from its
world coordinates.
-}
gridFor : Island -> Grid
gridFor isl =
    let
        { variant, rotSteps } =
            variantFor isl
    in
    templateFor isl.role variant
        |> IslandGrid.rotate90 rotSteps


{-| Outermost-layer LDraw model text for an island role and variant index
(0 = \`-a\`, 1 = \`-b\`), using the four template colours (19, 28, 2, 71).
-}
ldrFor : IslandRole -> Int -> String
ldrFor role variant =
    case role of
${ldrCases}


{-| Prop key for an island role and variant under \`palette\`. Starts with
\`"island-"\` so \`Sails.Render.propDetailOptions\` selects terrain detail.
-}
propName : IslandPalette -> IslandRole -> Int -> String
propName palette role variant =
    let
        roleTag =
            case role of
                Hub ->
                    "hub"

                HarbourIsle ->
                    "harbour"

                TreasureIsle ->
                    "treasure"

                Skerry ->
                    "skerry"

        varTag =
            if modBy 2 variant == 0 then
                "a"

            else
                "b"
    in
    palette.key ++ "-" ++ roleTag ++ "-" ++ varTag


{-| Recolour the four template LDraw colours (19 Beach, 28 Shore, 2 Grass,
71 Hill) to match \`palette\`.
-}
recolorLdr : IslandPalette -> String -> String
recolorLdr palette ldr =
    ldr
        |> String.lines
        |> List.map (recolorLine palette)
        |> String.join "\\n"


recolorLine : IslandPalette -> String -> String
recolorLine palette line =
    case String.words line of
        "1" :: col :: rest ->
            let
                mapped =
                    case col of
                        "19" ->
                            String.fromInt palette.beach

                        "28" ->
                            String.fromInt palette.shore

                        "2" ->
                            String.fromInt palette.grass

                        "71" ->
                            String.fromInt palette.hill

                        _ ->
                            col
            in
            String.join " " ("1" :: mapped :: rest)

        _ ->
            line


${defs}
`
}

const COLOR_BY_TIER = {
  Beach: 19,
  Shore: 28,
  Grass: 2,
  Hill: 71,
}

const PLATE_CATALOG = [
  ['41539', 8, 8],
  ['3036', 8, 6],
  ['3958', 6, 6],
  ['3035', 8, 4],
  ['3032', 6, 4],
  ['3031', 4, 4],
  ['3034', 8, 2],
  ['3795', 6, 2],
  ['3020', 4, 2],
  ['3021', 3, 2],
  ['3022', 2, 2],
  ['3460', 8, 1],
  ['3666', 6, 1],
  ['3710', 4, 1],
  ['3623', 3, 1],
  ['3023b', 2, 1],
  ['3024', 1, 1],
]

const BRICK_CATALOG = [
  ['3008', 8, 1],
  ['3001', 4, 2],
  ['3009', 6, 1],
  ['3002', 3, 2],
  ['3010', 4, 1],
  ['3003', 2, 2],
  ['3622', 3, 1],
  ['3004', 2, 1],
  ['3005', 1, 1],
]

// 1:1 Scenery.metersPerLdu (0.035 m/LDU -> 0.70 m/stud, 0.28 m/plate)
const ROLE_SPECS = {
  skerry: {
    gridSize: 32,
    levels: { Beach: 3, Shore: 5, Grass: 8, Hill: 10, Summit: 13 },
  },
  treasure: {
    gridSize: 32,
    levels: { Beach: 3, Shore: 6, Grass: 10, Hill: 13, Summit: 16 },
  },
  hub: {
    gridSize: 64,
    levels: { Beach: 5, Shore: 9, Grass: 14, Hill: 18, Summit: 23 },
  },
  harbour: {
    gridSize: 96,
    levels: { Beach: 6, Shore: 11, Grass: 17, Hill: 23, Summit: 29 },
  },
}

function buildIslandHeightfield(roleKey, variantKey) {
  const spec = ROLE_SPECS[roleKey]
  const n = spec.gridSize
  const half = n / 2
  const cells = new Array(n * n).fill(null)

  // Organic multi-lobed coastline & hill profile distinct between 'a' and 'b'
  const phase = variantKey === 'a' ? 0.35 : 2.1
  const lobe2 = variantKey === 'a' ? 0.04 : -0.04
  const lobe3 = variantKey === 'a' ? 0.025 : 0.025
  const peakShiftX = variantKey === 'a' ? 0.03 : -0.04
  const peakShiftZ = variantKey === 'a' ? -0.03 : 0.04

  for (let gz = 0; gz < n; gz++) {
    for (let gx = 0; gx < n; gx++) {
      const dx = (gx + 0.5 - half) / (half * 0.91)
      const dz = (gz + 0.5 - half) / (half * 0.91)
      const r = Math.hypot(dx, dz)
      const ang = Math.atan2(dz, dx)
      const coastMod =
        1 +
        lobe2 * Math.cos(2 * ang + phase) +
        lobe3 * Math.sin(3 * ang - phase * 0.7)
      const rNorm = r / coastMod
      if (rNorm > 1.0) continue

      const pdx = dx - peakShiftX
      const pdz = dz - peakShiftZ
      const pr = Math.hypot(pdx, pdz) / (1 + 0.04 * Math.sin(2 * ang + phase))

      let level
      if (pr < 0.33) {
        level = 'Summit'
      } else if (pr < 0.41) {
        level = 'Hill'
      } else if (rNorm < 0.80) {
        level = 'Grass'
      } else if (rNorm < 0.84) {
        level = 'Shore'
      } else {
        level = 'Beach'
      }

      const tier = level === 'Summit' ? 'Hill' : level
      cells[gz * n + gx] = {
        plates: spec.levels[level],
        tier,
      }
    }
  }

  return { gridSize: n, cells }
}

function greedyPackLayer(gridSize, getGroup, catalog, onPlace) {
  const done = new Uint8Array(gridSize * gridSize)
  const candidates = []
  for (const [part, w, d] of catalog) {
    candidates.push({ part, w, d, rot: false, area: w * d })
    if (w !== d) {
      candidates.push({ part, w: d, d: w, rot: true, area: w * d })
    }
  }
  candidates.sort((a, b) => b.area - a.area)

  for (let gz = 0; gz < gridSize; gz++) {
    for (let gx = 0; gx < gridSize; gx++) {
      const idx = gz * gridSize + gx
      if (done[idx]) continue
      const group = getGroup(gx, gz)
      if (!group) continue

      let chosen = null
      for (const cand of candidates) {
        if (gx + cand.w > gridSize || gz + cand.d > gridSize) continue
        let ok = true
        for (let dz = 0; dz < cand.d && ok; dz++) {
          for (let dx = 0; dx < cand.w; dx++) {
            const cIdx = (gz + dz) * gridSize + (gx + dx)
            if (done[cIdx] || getGroup(gx + dx, gz + dz) !== group) {
              ok = false
              break
            }
          }
        }
        if (ok) {
          chosen = cand
          break
        }
      }
      if (!chosen) continue
      for (let dz = 0; dz < chosen.d; dz++) {
        for (let dx = 0; dx < chosen.w; dx++) {
          done[(gz + dz) * gridSize + (gx + dx)] = 1
        }
      }
      onPlace(gx, gz, chosen, group)
    }
  }
}

function packIslandLdr(roleKey, variantKey) {
  const { gridSize, cells } = buildIslandHeightfield(roleKey, variantKey)
  const half = gridSize / 2
  const filled = new Set()
  const lines = [
    `0 ${roleKey}-${variantKey} brick island template`,
    `0 Name: ${roleKey}-${variantKey}.ldr`,
    `0 Author: Brick Sails Generator`,
    `0 !LDRAW_ORG Unofficial_Model`,
    `0 !ISLAND_GRID ${gridSize}`,
    ``,
  ]

  const cellAt = (gx, gz) =>
    gx >= 0 && gx < gridSize && gz >= 0 && gz < gridSize ? cells[gz * gridSize + gx] : null
  const platesAt = (gx, gz) => cellAt(gx, gz)?.plates ?? 0
  const isExposed = (gx, gz, p) =>
    platesAt(gx - 1, gz) < p ||
    platesAt(gx + 1, gz) < p ||
    platesAt(gx, gz - 1) < p ||
    platesAt(gx, gz + 1) < p

  const emitPart = (gx, gz, topPlate, hPlates, chosen, color) => {
    const ix0 = gx - half
    const iz0 = gz - half
    const cx = (ix0 + chosen.w / 2) * 20
    const cz = (iz0 + chosen.d / 2) * 20
    const cy = -8 * topPlate
    const mat = chosen.rot ? '0 0 1 0 1 0 -1 0 0' : '1 0 0 0 1 0 0 0 1'
    lines.push(`1 ${color} ${cx} ${cy} ${cz} ${mat} ${chosen.part}.dat`)
    for (let dz = 0; dz < chosen.d; dz++) {
      for (let dx = 0; dx < chosen.w; dx++) {
        for (let k = 0; k < hPlates; k++) {
          filled.add(`${gx + dx},${gz + dz},${topPlate - k}`)
        }
      }
    }
  }

  // 1. Top surface plates (every occupied cell's top layer)
  greedyPackLayer(
    gridSize,
    (gx, gz) => {
      const c = cellAt(gx, gz)
      return c ? `${c.plates}:${c.tier}` : null
    },
    PLATE_CATALOG,
    (gx, gz, chosen, group) => {
      const [pStr, tier] = group.split(':')
      emitPart(gx, gz, Number(pStr), 1, chosen, COLOR_BY_TIER[tier])
    },
  )

  const maxPlates = Math.max(...cells.filter(Boolean).map((c) => c.plates))

  // 2. Exposed cliff walls: 3-plate brick courses first
  for (let p = maxPlates - 1; p >= 3; p--) {
    greedyPackLayer(
      gridSize,
      (gx, gz) => {
        const c = cellAt(gx, gz)
        if (!c || p >= c.plates) return null
        for (let k = 0; k < 3; k++) {
          const layer = p - k
          if (filled.has(`${gx},${gz},${layer}`) || !isExposed(gx, gz, layer)) {
            return null
          }
        }
        return c.tier
      },
      BRICK_CATALOG,
      (gx, gz, chosen, tier) => {
        emitPart(gx, gz, p, 3, chosen, COLOR_BY_TIER[tier])
      },
    )
  }

  // 3. Exposed cliff walls: remaining 1-plate courses
  for (let p = maxPlates - 1; p >= 1; p--) {
    greedyPackLayer(
      gridSize,
      (gx, gz) => {
        const c = cellAt(gx, gz)
        if (!c || p >= c.plates) return null
        if (filled.has(`${gx},${gz},${p}`) || !isExposed(gx, gz, p)) {
          return null
        }
        return c.tier
      },
      PLATE_CATALOG,
      (gx, gz, chosen, tier) => {
        emitPart(gx, gz, p, 1, chosen, COLOR_BY_TIER[tier])
      },
    )
  }

  return lines.join('\n') + '\n'
}

export function generateAllIslands(dir = join('starters', 'islands')) {
  for (const roleKey of Object.keys(ROLE_SPECS)) {
    for (const variantKey of ['a', 'b']) {
      const ldr = packIslandLdr(roleKey, variantKey)
      const path = join(dir, `${roleKey}-${variantKey}.ldr`)
      writeFileSync(path, ldr)
    }
  }
}

if (import.meta.url === `file://${process.argv[1]}`) {
  if (process.argv.includes('--generate')) {
    generateAllIslands()
  }
  if (process.argv.includes('--strip')) {
    const dir = join('starters', 'islands')
    const files = readdirSync(dir).filter((f) => f.endsWith('.ldr')).sort()
    for (const file of files) {
      const path = join(dir, file)
      const raw = readFileSync(path, 'utf8')
      const { ldrText, beforeCount, afterCount } = stripOccludedParts(raw)
      writeFileSync(path, ldrText)
      console.log(`${file}: ${beforeCount} -> ${afterCount} parts (removed ${beforeCount - afterCount} occluded)`)
    }
  }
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
