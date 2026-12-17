import type { Row } from './api.ts'

export interface Sample {
  key: string
  included: boolean
  position: number
  values: Row
}

export interface SampleChange {
  rows: Sample[]
  field: string
}

const sampleKey = (row: Row): string => JSON.stringify([row.container_id, row.sample_id])
const wellKey = (row: Row): string => JSON.stringify([row.container_id, row.sample_id, row.plate_id, row.grid_position])
const wellLabel = (row: Row): string => `Plate ${row.plate_id}, well ${row.grid_position}`
const editableFields = new Set(['sample_name', 'grouping_var', 'sample_type'])

type Edit = { included?: boolean, position?: number, values?: Row }

export class PortalSampleDraft {
  rows: Sample[] = []
  conflicts: { key: string, name: string, labels: string[], choice: string }[] = []
  private sourceRows: Row[] = []
  private sourcesBySample = new Map<string, Row[]>()
  private edits = new Map<string, Edit>()
  private order = new Map<string, number>()
  private nextPosition = 1
  private choices = new Map<string, string>()

  load (rows: Row[], origins: Row[]): void {
    this.sourceRows = rows
    this.sourcesBySample.clear()
    for (const origin of origins) {
      const key = sampleKey(origin)
      const wells = this.sourcesBySample.get(key) ?? []
      if (!wells.some(well => wellKey(well) === wellKey(origin))) wells.push(origin)
      this.sourcesBySample.set(key, wells)
    }
    this.merge()
  }

  choose (key: string, label: string): void {
    this.choices.set(key, label)
    this.merge()
  }

  record ({rows, field}: SampleChange): void {
    for (const row of rows) {
      const edit = this.edits.get(row.key) ?? {}
      if (field === 'included') edit.included = row.included
      else if (field === 'order') {
        edit.position = row.position
        this.nextPosition = Math.max(this.nextPosition, row.position + 1)
      }
      else if (editableFields.has(field)) edit.values = {...edit.values, [field]: row.values[field]}
      else continue
      this.edits.set(row.key, edit)
    }
  }

  private merge (): void {
    this.conflicts = []
    this.rows = this.sourceRows.flatMap(values => {
      const identity = sampleKey(values)
      const wells = this.sourcesBySample.get(identity) ?? []
      let origin = wells[0]
      if (wells.length > 1) {
        const labels = wells.map(wellLabel)
        const saved = this.choices.get(identity) ?? ''
        const choice = saved === 'Exclude sample' || labels.includes(saved) ? saved : ''
        this.conflicts.push({key: identity, name: `${values.sample_name} (order ${values.container_id}, sample ${values.sample_id})`, labels, choice})
        if (!choice || choice === 'Exclude sample') return []
        origin = wells.find(well => wellLabel(well) === choice)!
      }
      const key = origin ? wellKey(origin) : values.plate_id != null ? wellKey(values) : identity
      if (!this.order.has(key)) this.order.set(key, this.nextPosition++)
      const edit = this.edits.get(key)
      return [{
        key, included: edit?.included ?? true, position: edit?.position ?? this.order.get(key)!,
        values: {...values, ...edit?.values}
      }]
    }).sort((a, b) => a.position - b.position)
  }
}
