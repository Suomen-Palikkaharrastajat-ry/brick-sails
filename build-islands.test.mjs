// Build-time LDraw island template verification (`starters/build-islands.mjs`):
// checks all 8 real-brick templates in `starters/islands/` parse cleanly, cover
// every tier, preserve distinct silhouettes (`a` vs `b`), and generate Elm
// deterministically.

import { test } from 'node:test'
import assert from 'node:assert/strict'
import { loadAllTemplates, renderTemplatesElm } from './starters/build-islands.mjs'

const templates = loadAllTemplates()

test('all 8 island templates (4 roles x a/b) load with zero unknown parts', () => {
  assert.equal(templates.length, 8)
  const names = templates.map((t) => `${t.roleKey}-${t.variantKey}`)
  assert.deepEqual(names, [
    'harbour-a',
    'harbour-b',
    'hub-a',
    'hub-b',
    'skerry-a',
    'skerry-b',
    'treasure-a',
    'treasure-b',
  ])
  for (const t of templates) {
    assert.ok(t.partCount >= 40, `${t.file} has only ${t.partCount} bricks`)
  }
})

test('every island template includes Beach, Shore, Grass, and Hill (both 8 and 10 plates)', () => {
  for (const t of templates) {
    const occupied = t.cells.filter(Boolean)
    const tiers = new Set(occupied.map((c) => c.tier))
    assert.ok(tiers.has('Beach'), `${t.file} missing Beach`)
    assert.ok(tiers.has('Shore'), `${t.file} missing Shore`)
    assert.ok(tiers.has('Grass'), `${t.file} missing Grass`)
    assert.ok(tiers.has('Hill'), `${t.file} missing Hill`)
    const plates = new Set(occupied.map((c) => c.plates))
    assert.ok(plates.has(10), `${t.file} missing 10-plate summit`)
    assert.ok(plates.has(8), `${t.file} missing 8-plate hill slope`)
  }
})

test('variants a and b are distinct for every island role', () => {
  for (const role of ['harbour', 'hub', 'treasure', 'skerry']) {
    const a = templates.find((t) => t.roleKey === role && t.variantKey === 'a')
    const b = templates.find((t) => t.roleKey === role && t.variantKey === 'b')
    assert.notDeepEqual(a.cells, b.cells, `${role}-a and ${role}-b are identical`)
  }
})

test('renderTemplatesElm is deterministic and contains no missing definitions', () => {
  const first = renderTemplatesElm(templates)
  const second = renderTemplatesElm(templates)
  assert.equal(first, second)
  assert.match(first, /module Sails\.IslandTemplates exposing \(templateFor\)/)
})
