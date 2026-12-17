import assert from 'node:assert/strict'
import test from 'node:test'

import { PortalSampleDraft } from '../src/sample-draft.ts'

const vial = {container_id: 1, sample_id: 11, sample_name: 'Sample'}
const plate = {...vial, plate_id: 2, grid_position: 'A1'}

test('conversion carries well edits through filtering and appends newly admitted samples', () => {
  const draft = new PortalSampleDraft()
  draft.load([plate], [])
  const [sample] = draft.rows
  sample.included = false
  sample.position = 4
  sample.values.sample_name = 'Renamed'
  for (const field of ['included', 'order', 'sample_name']) draft.record({rows: [sample], field})

  draft.load([], [])
  const added = {container_id: 2, sample_id: 22, sample_name: 'New sample'}
  draft.load([added, vial], [plate])
  assert.deepEqual(draft.rows.map(row => row.values.sample_name), ['Renamed', 'New sample'])
  assert.equal(draft.rows[0].included, false)
  assert.equal(draft.rows[0].values.grid_position, undefined)

  draft.load([plate], [])
  assert.equal(draft.rows[0].values.grid_position, 'A1')
  assert.equal(draft.rows[0].position, 4)
})

test('a duplicate placement needs an explicit well choice and keeps edits scoped to that well', () => {
  const draft = new PortalSampleDraft()
  const otherWell = {...plate, grid_position: 'A2'}
  draft.load([plate, otherWell], [])
  draft.rows[1].values.grouping_var = 'Second well'
  draft.record({rows: [draft.rows[1]], field: 'grouping_var'})

  draft.load([vial], [plate, otherWell])
  assert.equal(draft.rows.length, 0)
  const [conflict] = draft.conflicts
  assert.equal(conflict.choice, '')
  draft.choose(conflict.key, 'Plate 2, well A2')
  assert.deepEqual(draft.rows[0].values, {...vial, grouping_var: 'Second well'})
  draft.choose(conflict.key, 'Exclude sample')
  assert.equal(draft.rows.length, 0)

  draft.load([plate, otherWell], [])
  assert.equal(draft.conflicts.length, 0)
  assert.equal(draft.rows[0].values.grouping_var, undefined)
  assert.equal(draft.rows[1].values.grouping_var, 'Second well')
})
