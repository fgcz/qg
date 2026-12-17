import type { Combination, Mode } from './api.ts'

export const combinationKeys = [
  'tech_area', 'queue_type', 'sampler', 'instrument', 'plate_layout', 'qc_layout_name', 'pattern_name'
] as const
export type Choice = typeof combinationKeys[number]
export type Selection = Partial<Record<Choice, string>>
export const choiceLabels: Record<Choice, string> = {
  tech_area: 'Technology', queue_type: 'Queue type', sampler: 'Sampler', instrument: 'Instrument',
  plate_layout: 'Plate layout', qc_layout_name: 'QC layout', pattern_name: 'Pattern'
}

export function cascade (
  combinations: Combination[], current: Selection, modes: Mode[]
): { selection: Selection, options: Record<Choice, string[]>, active: Combination | undefined } {
  const selection: Selection = {}
  const options = {} as Record<Choice, string[]>
  let filtered = combinations
  for (const key of combinationKeys) {
    const defaults = filtered.find(row => row.pattern_name === row.default_pattern)
    const values = [...new Set(filtered.map(row => row[key]))].sort()
    options[key] = key === 'queue_type' ? modes.filter(mode => values.includes(mode)) : values
    const preferred = key === 'qc_layout_name' || key === 'pattern_name' ? defaults?.[key] : undefined
    const chosen = [current[key], preferred, options[key][0]].find(value => value && options[key].includes(value))
    if (chosen !== undefined) selection[key] = chosen
    filtered = filtered.filter(row => row[key] === chosen)
  }
  return { selection, options, active: filtered[0] }
}

export function matches (combo: Combination, selection: Selection): boolean {
  return combinationKeys.every(key => selection[key] === undefined || selection[key] === combo[key])
}

export function pathSegment (value: string): string {
  return value.trim().replace(/[^A-Za-z0-9._-]+/g, '_').slice(0, 32).replace(/^[._-]+|[._-]+$/g, '')
}
