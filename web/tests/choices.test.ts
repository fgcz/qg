import assert from 'node:assert/strict'
import { test } from 'node:test'

import type { Combination } from '../src/api.ts'
import { cascade, matches, pathSegment } from '../src/choices.ts'

const vial: Combination = {
  tech_area: 'Proteomics', queue_type: 'Vial', sampler: 'MClass', instrument: 'ASTRAL_1',
  plate_layout: 'MClass_48', qc_layout_name: 'standard', pattern_name: 'standard',
  output_format: 'xcalibur_sii', default_pattern: 'standard'
}
const plate: Combination = {
  ...vial, queue_type: 'Plate', sampler: 'Vanquish', instrument: 'EXPLORIS_1',
  plate_layout: 'Plate_96'
}

test('defaults follow the selected source and replace incompatible choices', () => {
  const combos = [{...vial, pattern_name: 'alpha'}, vial, plate]
  assert.deepEqual(cascade(combos, {}, ['Vial', 'Plate']).active, vial)
  assert.deepEqual(cascade(combos, vial, ['Plate']).active, plate)
  assert.equal(cascade(combos, {}, []).active, undefined)
})

test('keeps an explicit compatible pattern override', () => {
  const alpha = {...vial, pattern_name: 'alpha'}
  const state = cascade([vial, alpha], { pattern_name: 'alpha' }, ['Vial'])
  assert.deepEqual(state.active, alpha)
  assert.equal(matches(vial, state.selection), false)
})

test('matches qg path segment replacement and truncation', () => {
  assert.equal(pathSegment('  Hello / World  '), 'Hello_World')
  assert.equal(pathSegment('.../..'), '')
  assert.equal(pathSegment('.' + 'a'.repeat(35)), 'a'.repeat(31))
})
