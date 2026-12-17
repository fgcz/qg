import { html, nothing } from 'lit'
import type { PropertyValues, TemplateResult } from 'lit'
import { keyed } from 'lit/directives/keyed.js'

import { get, message, post } from './api.ts'
import './config-table.ts'
import './toml-editor.ts'
import type { ReferenceRequest, TableFocus } from './config-table.ts'
import type { TomlEditor } from './toml-editor.ts'
import type { EditorBootstrap, Row } from './api.ts'
import { cascade, choiceLabels, combinationKeys } from './choices.ts'
import type { Selection } from './choices.ts'
import { editingSteps, EditorReferences, editorLocations } from './editor-references.ts'
import type { EditorLocation } from './editor-references.ts'
import { referenceCompletions } from './toml-references.ts'
import { alert, PageElement, select, tabBar, textField } from './ui.ts'

const sections = [
  'Overview', 'Queue Patterns', 'Samples', 'QC Layouts Well', 'QC Layouts Tip', 'Instrument Config',
  'Tech Area Defaults', 'Formatting', 'Position', 'Methods', 'All Combinations'
]

function properties (data: object | undefined): Row[] {
  return Object.entries(data ?? {}).map(([key, value]) => ({
    Property: key.replaceAll('_', ' '),
    Value: Array.isArray(value) ? value.join(', ') : String(value)
  }))
}

interface ReferenceVisit {
  location: EditorLocation
  instrument: string
  origin: TableFocus
  destination: EditorLocation
  creating: boolean
}

export class ConfigEditor extends PageElement {
  static override properties = { data: {attribute: false} }
  data!: EditorBootstrap
  private section = sections[0]
  private choice: Selection = {}
  private instrument = ''
  private description = ''
  private saving = false
  private dirty = false
  private error = ''
  private result = ''
  private mergeRequest = ''
  private references!: EditorReferences
  private readonly visits: ReferenceVisit[] = []
  private tableFocus?: { location: EditorLocation, request: TableFocus }

  protected override willUpdate (changed: PropertyValues<this>): void {
    if (changed.has('data')) this.references = new EditorReferences(this.data)
  }

  private changed (): void {
    this.dirty = true
    this.result = ''
    this.error = ''
    this.mergeRequest = ''
    this.requestUpdate()
  }

  private chooseSection (section: string): void {
    this.section = section
    this.requestUpdate()
  }

  private async openLocation (location: EditorLocation): Promise<void> {
    this.chooseSection(editorLocations[location].tab)
    await this.updateComplete
    const target = this.querySelector<HTMLElement>(`[data-editor-location="${location}"]`) ??
      this.querySelector<HTMLElement>('.editor-fields')
    target?.focus({ preventScroll: true })
    target?.scrollIntoView({ block: 'nearest' })
  }

  private async repairReference (location: EditorLocation, instrument: string, { action, origin }: ReferenceRequest): Promise<void> {
    if (this.saving) return
    this.visits.push({ location, instrument, origin, destination: action.location, creating: action.kind !== 'open' })

    if (action.kind === 'row') {
      const columns = this.data.table_columns[action.location]
      const row = Object.fromEntries(columns.map(field => [field, action.seed[field] ?? null]))
      this.data.tables[action.location] = [...this.data.tables[action.location], row]
      this.tableFocus = { location: action.location, request: { row, field: action.field } }
      this.changed()
    } else if (action.kind === 'methods') {
      this.instrument = action.instrument
      const row = Object.fromEntries(this.data.method_columns.map(field => [field, field === 'sample_type' ? 'default' : null]))
      this.data.methods[action.instrument] = [row]
      this.tableFocus = { location: 'methods', request: { row, field: 'method_name' } }
      this.changed()
    }

    if (this.tableFocus?.location === action.location) {
      this.chooseSection(editorLocations[action.location].tab)
    } else {
      await this.openLocation(action.location)
    }
    if (action.kind === 'toml') {
      const editor = this.querySelector<TomlEditor>(`qg-toml-editor[data-toml-key="${action.location}"]`)
      await editor?.appendDefinition(action.section)
    }
  }

  private returnToEditingRow (): void {
    const visit = this.visits.pop()
    if (!visit) return
    if (visit.location === 'methods') this.instrument = visit.instrument
    this.tableFocus = { location: visit.location, request: visit.origin }
    this.chooseSection(editorLocations[visit.location].tab)
  }

  private locationLink (location: EditorLocation): TemplateResult {
    const label = editorLocations[location].label
    return html`<button class="editor-location" type="button" aria-label=${`Open ${label}`} ?disabled=${this.saving}
      @click=${() => { void this.openLocation(location) }}>${label}</button>`
  }

  private editingOrder (): TemplateResult {
    return html`<details class="editor-order">
      <summary>Editing order</summary>
      <ol>${editingSteps.map(step => html`<li><strong>${step.label}</strong>
        <div class="editor-links">${step.locations.map(location => this.locationLink(location))}</div>
      </li>`)}</ol>
    </details>`
  }

  private prerequisites (location: EditorLocation): TemplateResult | typeof nothing {
    const requires: readonly EditorLocation[] = editorLocations[location].requires
    if (!requires.length) return nothing
    const label = location === 'queue_patterns' ? 'For QC injections, check' :
      location === 'output_formats' ? 'For technology overrides, check' : 'Define entries first in'
    return html`<div class="editor-prerequisites editor-links" role="group" aria-label="Prerequisites">
      <span>${label}</span>${requires.map(key => this.locationLink(key))}
    </div>`
  }

  private subsection (location: EditorLocation, content: TemplateResult): TemplateResult {
    return html`<section class="editor-subsection" tabindex="-1" data-editor-location=${location}>
      <h3>${editorLocations[location].label}</h3>${this.prerequisites(location)}${content}
    </section>`
  }

  private async action (name: 'validate' | 'save' | 'review' | 'reload'): Promise<void> {
    if (this.saving) return
    if (name === 'reload' && this.dirty && !window.confirm('Reload the configuration and discard your unsaved edits?')) return
    this.saving = true
    this.result = ''
    this.error = ''
    this.mergeRequest = ''
    this.requestUpdate()
    try {
      if (name === 'reload') {
        this.data = await get<EditorBootstrap>('api/bootstrap')
        this.visits.length = 0
        this.tableFocus = undefined
        this.dirty = false
        this.result = 'Reloaded the current configuration.'
      } else {
        const result = await post<{ message: string, revision?: string, url?: string }>(`api/editor/${name}`, {
          revision: this.data.revision, tables: this.data.tables, toml: this.data.toml,
          methods: this.data.methods, description: this.description
        })
        if (result.revision) {
          this.data.revision = result.revision
          this.dirty = false
        }
        this.result = result.message
        this.mergeRequest = result.url ?? ''
      }
    } catch (error) {
      this.error = message(error)
    } finally {
      this.saving = false
      this.requestUpdate()
    }
  }

  private toml (key: EditorLocation, label: string): TemplateResult {
    const choices = key === 'queue_patterns' || key === 'output_formats' || key === 'tech_area_defaults'
      ? (context: Parameters<typeof referenceCompletions>[2]) => referenceCompletions(this.references, key, context)
      : undefined
    const hint = key === 'queue_patterns'
      ? 'Place the cursor on a technology in a heading or inside an injection array.'
      : 'Place the cursor on a technology name in a TOML heading.'
    return html`<qg-toml-editor data-toml-key=${key} .label=${label} .value=${this.data.toml[key] ?? ''} .locked=${this.saving}
      .choices=${choices} .choiceHint=${hint}
      @toml-input=${(event: CustomEvent<string>) => {
        this.data.toml[key] = event.detail
        this.changed()
      }}></qg-toml-editor>`
  }

  private table (key: EditorLocation, label: string, rows: Row[], columns: string[], instrument = ''): TemplateResult {
    return html`${keyed(rows, html`<qg-config-table .label=${label} .rows=${rows} .fields=${columns}
      .references=${this.references.bindings(key, instrument.split('/', 1)[0])}
      .focusRequest=${this.tableFocus?.location === key ? this.tableFocus.request : undefined}
      @config-focus=${(event: CustomEvent<TableFocus>) => {
        if (this.tableFocus?.request === event.detail) this.tableFocus = undefined
      }}
      @config-reference=${(event: CustomEvent<ReferenceRequest>) => { void this.repairReference(key, instrument, event.detail) }}
      .disabled=${this.saving} @config-change=${this.changed}></qg-config-table>`)}`
  }

  private dataTable (key: EditorLocation, label: string): TemplateResult {
    return this.table(key, label, this.data.tables[key], this.data.table_columns[key])
  }

  private methods (): TemplateResult {
    const configured = this.data.tables.instruments
      .filter(row => row.tech_area && row.instrument).map(row => `${row.tech_area}/${row.instrument}`)
    const options = [...new Set([...this.data.method_options, ...configured])].sort()
    const current = options.includes(this.instrument) ? this.instrument : options[0] ?? ''
    const rows = this.data.methods[current]
    return html`${this.prerequisites('methods')}${select('Technology and instrument', current, options, value => {
      this.instrument = value; this.requestUpdate()
    })}
    ${rows ? this.table('methods', 'Acquisition methods', rows, this.data.method_columns, current) : current
      ? html`<button @click=${() => { this.data.methods[current] = []; this.changed() }}>Create methods table</button>` : nothing}`
  }

  private overview (): TemplateResult {
    const all = this.data.overview.filter(row => row.pattern_name && row.qc_layout_name)
    const choices = cascade(all, this.choice, ['Vial', 'Plate'])
    const combo = choices.active
    const qc = combo ? [
      ...this.data.tables.qc_layouts_well, ...this.data.tables.qc_layouts_tip
    ].filter(row => row.tech_area === combo.tech_area && row.qc_layout_name === combo.qc_layout_name &&
      row.plate_layout === combo.plate_layout) : []
    const methods = combo ? this.data.methods[`${combo.tech_area}/${combo.instrument}`] ?? [] : []
    const sampler = combo && this.data.settings.samplers[combo.sampler]
    const pattern = combo && this.data.settings.patterns[combo.tech_area]?.[combo.pattern_name]
    return html`<div class="filters">${combinationKeys.map(key =>
      select(choiceLabels[key], choices.selection[key] ?? '', choices.options[key], value => {
        this.choice = { ...choices.selection, [key]: value }
        this.requestUpdate()
      }))}</div>
    ${combo ? html`<div class="source-grid">
      <div><h3>Sampler</h3><qg-table .rows=${properties(sampler)}></qg-table></div>
      <div><h3>Queue pattern</h3><qg-table .rows=${properties(pattern)}></qg-table></div>
    </div>
    <p>Output format · <strong>${combo.output_format}</strong> · Default pattern · <strong>${combo.default_pattern}</strong></p>
    <h3>QC positions</h3>${qc.length ? html`<qg-table .rows=${qc}></qg-table>` : html`<p class="muted">No positions in this layout.</p>`}
    <h3>Methods</h3>${methods.length ? html`<qg-table .rows=${methods}></qg-table>` : html`<p class="muted">No methods configured.</p>`}
    ` : html`<p class="muted">No matching combination.</p>`}`
  }

  private content (): TemplateResult {
    switch (this.section) {
      case 'Overview': return this.overview()
      case 'Queue Patterns': return html`${this.prerequisites('queue_patterns')}${this.toml('queue_patterns', 'Queue patterns TOML')}`
      case 'Samples': return this.dataTable('samples', 'Sample types')
      case 'QC Layouts Well': return html`${this.prerequisites('qc_layouts_well')}${this.dataTable('qc_layouts_well', 'Well-plate QC positions')}`
      case 'QC Layouts Tip': return html`${this.prerequisites('qc_layouts_tip')}${this.dataTable('qc_layouts_tip', 'Tip-plate QC positions')}`
      case 'Instrument Config': return html`${this.prerequisites('instrument_configs')}${this.dataTable('instrument_configs', 'Instrument and sampler defaults')}`
      case 'Tech Area Defaults': return this.toml('tech_area_defaults', 'Technology defaults TOML')
      case 'Formatting': return html`
        ${this.subsection('instruments', this.dataTable('instruments', 'Instrument files and paths'))}
        ${this.subsection('output_formats', this.toml('output_formats', 'Output formats TOML'))}`
      case 'Position': return html`
        ${this.subsection('sampler_plate_layouts', this.dataTable('sampler_plate_layouts', 'Sampler and plate layouts'))}
        ${this.subsection('samplers', this.toml('samplers', 'Samplers TOML'))}
        ${this.subsection('plate_layouts', this.toml('plate_layouts', 'Plate layouts TOML'))}`
      case 'Methods': return this.methods()
      default: return html`<p class="muted editor-count">${this.data.overview.length} configurations</p>
        <qg-table .rows=${this.data.overview} label="All combinations"></qg-table>`
    }
  }

  protected override render (): TemplateResult {
    const mode = this.data.editor_mode
    const label = mode === 'preview' ? 'Preview mode' : mode === 'save' ? 'Save mode' : 'GitLab review'
    const visit = this.visits.at(-1)
    return html`<header class="masthead"><div class="brand"><strong>qg</strong><span>Configuration Editor</span></div>
      <span class="session">${label}${this.data.login ? ` · ${this.data.login}` : ''}</span>
    </header>
    <main class="editor-workspace">
      <section class="panel editor-actions">
        ${mode === 'review' && !this.data.review_error ? textField('Change description', this.description, value => {
          this.description = value
          this.requestUpdate()
        }, {disabled: this.saving}) : nothing}
        ${this.data.review_error ? html`<p class="notice">GitLab review is unavailable. ${this.data.review_error}</p>` : nothing}
        <div class="button-row">
          <button ?disabled=${this.saving} @click=${() => { void this.action('reload') }}>Reload original</button>
          <button class=${mode === 'preview' ? 'primary' : ''} ?disabled=${this.saving}
            @click=${() => { void this.action('validate') }}>Validate</button>
          ${mode === 'save' ? html`<button class="primary" ?disabled=${this.saving} @click=${() => { void this.action('save') }}>
            Save all</button>` : nothing}
          ${mode === 'review' && !this.data.review_error ? html`<button class="primary" ?disabled=${this.saving || !this.description.trim()}
            @click=${() => { void this.action('review') }}>Submit for review</button>` : nothing}
        </div>
        ${visit ? html`<div class="button-row editor-return">
          <button type="button" ?disabled=${this.saving} @click=${this.returnToEditingRow}>Return to editing row</button>
          <span class="muted" role="status">${visit.creating ? 'Complete the draft entry in' : 'Check'} ${editorLocations[visit.destination].label}.</span>
        </div>` : nothing}
        ${mode === 'preview' ? html`<p class="muted">Preview edits are kept in this browser tab.</p>` : nothing}
        ${this.saving ? html`<p role="status">Working…</p>` : nothing}
        ${alert(this.error)}
        ${this.result ? html`<p class="notice success" role="status">${this.result}
          ${this.mergeRequest ? html`<a href=${this.mergeRequest} target="_blank" rel="noopener">Open merge request</a>` : nothing}</p>` : nothing}
      </section>
      <section class="panel output">
        ${this.editingOrder()}
        ${tabBar(sections, this.section, section => this.chooseSection(section))}
        <fieldset class="view editor-fields" aria-label=${this.section} tabindex="-1" ?disabled=${this.saving}>
          ${this.content()}
        </fieldset>
      </section>
    </main>`
  }
}

customElements.define('qg-editor', ConfigEditor)
