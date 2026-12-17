import { getStaticTOMLValue, ParseError, parseTOML } from 'toml-eslint-parser'

import type { EditorBootstrap, Row } from './api.ts'

export const editorLocations = {
  samples: { tab: 'Samples', label: 'Samples', requires: [] },
  samplers: { tab: 'Position', label: 'Samplers', requires: [] },
  plate_layouts: { tab: 'Position', label: 'Plate layouts', requires: [] },
  instruments: { tab: 'Formatting', label: 'Instrument files and paths', requires: ['samples'] },
  output_formats: { tab: 'Formatting', label: 'Output formats', requires: ['samples'] },
  sampler_plate_layouts: { tab: 'Position', label: 'Sampler and plate layouts', requires: ['samplers', 'plate_layouts'] },
  qc_layouts_well: { tab: 'QC Layouts Well', label: 'QC Layouts Well', requires: ['samples', 'plate_layouts', 'sampler_plate_layouts'] },
  qc_layouts_tip: { tab: 'QC Layouts Tip', label: 'QC Layouts Tip', requires: ['samples', 'plate_layouts', 'sampler_plate_layouts'] },
  queue_patterns: { tab: 'Queue Patterns', label: 'Queue Patterns', requires: ['samples', 'qc_layouts_well', 'qc_layouts_tip'] },
  methods: { tab: 'Methods', label: 'Methods', requires: ['instruments', 'samples'] },
  instrument_configs: { tab: 'Instrument Config', label: 'Instrument Config', requires: ['instruments', 'sampler_plate_layouts', 'output_formats', 'queue_patterns', 'methods'] },
  tech_area_defaults: { tab: 'Tech Area Defaults', label: 'Tech Area Defaults', requires: [] }
} as const

export type EditorLocation = keyof typeof editorLocations

export const editingSteps: readonly { label: string, locations: readonly EditorLocation[] }[] = [
  { label: 'Define samples, hardware and output formats', locations: ['samples', 'samplers', 'plate_layouts', 'instruments', 'output_formats'] },
  { label: 'Pair samplers and plates, then place QC samples', locations: ['sampler_plate_layouts', 'qc_layouts_well', 'qc_layouts_tip'] },
  { label: 'Write patterns and add acquisition methods', locations: ['queue_patterns', 'methods'] },
  { label: 'Expose the instrument in the queue app', locations: ['instrument_configs'] }
]

export interface Reference {
  source: EditorLocation
  choices: (row: Row) => string[] | undefined
  repair?: (row: Row) => ReferenceAction | undefined
}

export type References = Readonly<Record<string, Reference>>

type Definition = 'samplers' | 'plate_layouts' | 'output_formats' | 'queue_patterns'

export type ReferenceAction =
  | { kind: 'open', location: EditorLocation }
  | { kind: 'row', location: 'samples' | 'instruments' | 'sampler_plate_layouts', seed: Row, field: string }
  | { kind: 'toml', location: Definition, section: string }
  | { kind: 'methods', location: 'methods', instrument: string }

const definitionFields: Record<Definition, string> = {
  samplers: '# Set sampler_type (well or tip), trays, and position_fun.',
  plate_layouts: '# Set rows and cols to the actual plate geometry.',
  output_formats: '# Set description, file_extension, position_format, and columns.',
  queue_patterns: '# Set description and run_QC_after_n_samples, then add the injection lists.'
}

type TomlTable = Record<string, unknown>

function table (value: unknown): TomlTable {
  return value !== null && typeof value === 'object' && !Array.isArray(value) ? value as TomlTable : {}
}

function entry (data: TomlTable | undefined, key: string): TomlTable {
  return data && Object.hasOwn(data, key) ? table(data[key]) : {}
}

function values (value: unknown): string[] {
  return Array.isArray(value) ? value.filter(item => typeof item === 'string' || typeof item === 'number').map(String) : []
}

function sorted (choices: Iterable<string>): string[] {
  return [...new Set(choices)].filter(Boolean).sort((a, b) => a.localeCompare(b, undefined, { numeric: true }))
}

function column (rows: readonly Row[], field: string): string[] {
  return sorted(rows.map(row => String(row[field] ?? '')))
}

export const sampleLists = ['start', 'middle', 'end', 'separation', 'middle_extended'] as const

function tomlKey (name: string): string {
  return /^[A-Za-z0-9_-]+$/.test(name) ? name : JSON.stringify(name).replaceAll('\u007f', '\\u007f')
}

export class EditorReferences {
  private readonly parsed = new Map<string, { text: string, data: TomlTable | undefined }>()
  private readonly methodsPaths: ReadonlyMap<string, string>

  constructor (private readonly draft: EditorBootstrap) {
    this.methodsPaths = new Map(draft.tables.instruments.map(row => [`${row.tech_area}/${row.instrument}`, String(row.methods_file ?? '')]))
  }

  private document (key: string): TomlTable | undefined {
    const text = this.draft.toml[key] ?? ''
    const cached = this.parsed.get(key)
    if (cached?.text === text) return cached.data
    let data: TomlTable | undefined
    try {
      data = table(getStaticTOMLValue(parseTOML(text, { tomlVersion: '1.0' })))
    } catch (error) {
      // An unfinished TOML edit cannot provide reference choices for other sections.
      if (!(error instanceof ParseError)) throw error
    }
    this.parsed.set(key, { text, data })
    return data
  }

  defaultPolarities (technology: string): string[] {
    return values(entry(this.document('tech_area_defaults'), technology).default_polarities)
  }

  layoutGeometry (name: string): {rows: string[], columns: string[]} {
    const layout = entry(this.document('plate_layouts'), name)
    return {rows: values(layout.rows), columns: values(layout.cols)}
  }

  technologies (): string[] {
    return column(this.draft.tables.samples, 'tech_area')
  }

  sampleIds (technology: string): string[] {
    return column(this.draft.tables.samples.filter(row => row.tech_area === technology), 'sample_id')
  }

  private names (key: string): string[] | undefined {
    const source = this.document(key)
    return source && sorted(Object.keys(source))
  }

  private definition (location: Definition, path: string[]): ReferenceAction | undefined {
    const source = this.document(location)
    if (!source || path.some(name => !name)) return undefined
    const owner = path.slice(0, -1).reduce<TomlTable>(entry, source)
    if (Object.hasOwn(owner, path.at(-1)!)) return undefined
    const section = `[${path.map(tomlKey).join('.')}]\n${definitionFields[location]}\n`
    try {
      // A definition inside an inline table must be added within that table.
      parseTOML(`${this.draft.toml[location]}\n\n${section}`, { tomlVersion: '1.0' })
    } catch (error) {
      if (!(error instanceof ParseError)) throw error
      return { kind: 'open', location }
    }
    return { kind: 'toml', location, section }
  }

  private sample (technology: string, id: string): ReferenceAction | undefined {
    if (!technology || !id || this.sampleIds(technology).includes(id)) return undefined
    return { kind: 'row', location: 'samples', seed: { tech_area: technology, sample_id: id }, field: 'inj_vol' }
  }

  private technologyReference (): Reference {
    return {
      source: 'samples', choices: () => this.technologies(),
      repair: row => this.sample(String(row.tech_area ?? ''), 'default')
    }
  }

  private namedDefinition (location: Definition, field: string): Reference {
    return {
      source: location, choices: () => this.names(location),
      repair: row => this.definition(location, [String(row[field] ?? '')])
    }
  }

  private instrumentRows (technology: unknown): Row[] {
    return this.draft.tables.instruments.filter(row => row.tech_area === technology)
  }

  private instrument (row: Row): ReferenceAction | undefined {
    const { tech_area, instrument } = row
    if (!tech_area || this.instrumentRows(tech_area).some(entry => entry.instrument === instrument)) return undefined
    const seed: Row = { tech_area, instrument }
    if (instrument) seed.methods_file = `methods/${tech_area}/${instrument}_methods.csv`
    return { kind: 'row', location: 'instruments', seed, field: instrument ? 'path_template' : 'instrument' }
  }

  private mappedSamplers (): string[] | undefined {
    const samplers = this.names('samplers')
    const plates = this.document('plate_layouts')
    if (!samplers || !plates) return undefined
    const mapped = this.draft.tables.sampler_plate_layouts.filter(row =>
      row.queue_type && Object.hasOwn(plates, String(row.plate_layout)))
    return samplers.filter(name => mapped.some(row => row.sampler === name))
  }

  private samplerMapping (row: Row): ReferenceAction | undefined {
    const name = String(row.sampler ?? '')
    if (!name || this.mappedSamplers()?.includes(name)) return undefined
    const definition = this.definition('samplers', [name])
    if (definition) return definition
    if (this.draft.tables.sampler_plate_layouts.some(entry => entry.sampler === name)) return undefined
    return { kind: 'row', location: 'sampler_plate_layouts', seed: { sampler: name }, field: 'plate_layout' }
  }

  private defaultPattern (row: Row): ReferenceAction | undefined {
    const name = String(row.default_pattern ?? '')
    if (name === 'no_layout') return { kind: 'open', location: 'tech_area_defaults' }
    const created = this.definition('queue_patterns', [String(row.tech_area ?? ''), name])
    if (created || !row.sampler) return created
    const sampler = entry(this.document('samplers'), String(row.sampler))
    if (!sampler.sampler_type) return { kind: 'open', location: 'samplers' }
    return { kind: 'open', location: sampler.sampler_type === 'tip' ? 'qc_layouts_tip' : 'qc_layouts_well' }
  }

  private samplersForPlate (plate: string, type: 'well' | 'tip'): TomlTable[] | undefined {
    const source = this.document('samplers')
    if (!source) return undefined
    return this.draft.tables.sampler_plate_layouts
      .filter(row => row.plate_layout === plate)
      .map(row => entry(source, String(row.sampler)))
      .filter(sampler => sampler.sampler_type === type)
  }

  private defaults (row: Row): string[] | undefined {
    const patterns = this.document('queue_patterns')
    const samplers = this.document('samplers')
    const plates = this.document('plate_layouts')
    const technologyDefaults = this.document('tech_area_defaults')
    if (!patterns || !samplers || !plates || !technologyDefaults) return undefined
    if (!row.tech_area || !row.sampler) return []

    const mappedPlates = new Set(this.draft.tables.sampler_plate_layouts
      .filter(mapping => mapping.sampler === row.sampler && Object.hasOwn(plates, String(mapping.plate_layout)))
      .map(mapping => mapping.plate_layout))
    const sampler = entry(samplers, String(row.sampler))
    if (!sampler.sampler_type || !mappedPlates.size) return []

    const tip = sampler.sampler_type === 'tip'
    const positions = tip ? this.draft.tables.qc_layouts_tip : this.draft.tables.qc_layouts_well
    const sampleIds = new Set(this.sampleIds(String(row.tech_area)))
    const layouts = new Map<string, Set<string>>()
    for (const position of positions) {
      if (position.tech_area !== row.tech_area || !position.qc_layout_name || !mappedPlates.has(position.plate_layout)) continue
      if (!position.tray || !(tip ? position.position_start && position.position_end : position.row && position.col)) continue
      const sample = String(position.sample_id ?? '')
      if (!sampleIds.has(sample)) continue
      const key = JSON.stringify([position.plate_layout, position.qc_layout_name])
      const covered = layouts.get(key) ?? new Set<string>()
      covered.add(sample)
      layouts.set(key, covered)
    }
    const choices = Object.entries(entry(patterns, String(row.tech_area))).filter(([, config]) => {
      const required = sampleLists.flatMap(key => values(table(config)[key]))
      return [...layouts.values()].some(covered => required.every(id => covered.has(id)))
    }).map(([name]) => name)
    if (entry(technologyDefaults, String(row.tech_area)).allow_no_layout !== false) choices.push('no_layout')
    return sorted(choices)
  }

  private qcPositions (type: 'well' | 'tip'): References {
    const coordinates = (row: Row, axis: 'rows' | 'cols'): string[] | undefined => {
      const plates = this.document('plate_layouts')
      return plates && values(entry(plates, String(row.plate_layout))[axis])
    }
    const wells = (row: Row): string[] | undefined => {
      const rows = coordinates(row, 'rows')
      const cols = coordinates(row, 'cols')
      return rows && cols && rows.flatMap(letter => cols.map(number => letter + number))
    }
    return {
      tech_area: this.technologyReference(),
      sample_id: {
        source: 'samples', choices: row => this.sampleIds(String(row.tech_area ?? '')),
        repair: row => this.sample(String(row.tech_area ?? ''), String(row.sample_id ?? ''))
      },
      plate_layout: this.namedDefinition('plate_layouts', 'plate_layout'),
      tray: { source: 'sampler_plate_layouts', choices: row => sortedTrays(this.samplersForPlate(String(row.plate_layout), type)) },
      ...(type === 'well'
        ? {
            row: { source: 'plate_layouts', choices: row => coordinates(row, 'rows') },
            col: { source: 'plate_layouts', choices: row => coordinates(row, 'cols') }
          }
        : {
            position_start: { source: 'plate_layouts', choices: wells },
            position_end: { source: 'plate_layouts', choices: wells }
          })
    }
  }

  bindings (key: string, methodTechnology = ''): References {
    switch (key) {
      case 'instruments': return {
        tech_area: this.technologyReference(),
        methods_file: {
          source: 'methods',
          choices: row => {
            if (!row.tech_area || !row.instrument) return []
            const instrument = `${row.tech_area}/${row.instrument}`
            return sorted([`methods/${instrument}_methods.csv`, this.methodsPaths.get(instrument) ?? ''])
          },
          repair: row => {
            if (!row.tech_area || !row.instrument) return undefined
            const instrument = `${row.tech_area}/${row.instrument}`
            if (Object.hasOwn(this.draft.methods, instrument) || row.methods_file !== `methods/${instrument}_methods.csv`) return undefined
            return { kind: 'methods', location: 'methods', instrument }
          }
        }
      }
      case 'sampler_plate_layouts': return {
        sampler: this.namedDefinition('samplers', 'sampler'),
        plate_layout: this.namedDefinition('plate_layouts', 'plate_layout')
      }
      case 'qc_layouts_well': return this.qcPositions('well')
      case 'qc_layouts_tip': return this.qcPositions('tip')
      case 'methods': return {
        sample_type: {
          source: 'samples', choices: () => this.sampleIds(methodTechnology),
          repair: row => this.sample(methodTechnology, String(row.sample_type ?? ''))
        }
      }
      case 'instrument_configs': return {
        tech_area: {
          source: 'instruments', choices: () => column(this.draft.tables.instruments, 'tech_area'),
          repair: row => this.instrumentRows(row.tech_area).length ? undefined : this.instrument(row)
        },
        instrument: {
          source: 'instruments', choices: row => column(this.instrumentRows(row.tech_area), 'instrument'),
          repair: row => this.instrument(row)
        },
        sampler: { source: 'sampler_plate_layouts', choices: () => this.mappedSamplers(), repair: row => this.samplerMapping(row) },
        output_format: this.namedDefinition('output_formats', 'output_format'),
        default_pattern: { source: 'queue_patterns', choices: row => this.defaults(row), repair: row => this.defaultPattern(row) }
      }
      default: return {}
    }
  }
}

function sortedTrays (samplers: TomlTable[] | undefined): string[] | undefined {
  return samplers && sorted(samplers.flatMap(sampler => values(sampler.trays)))
}
