import { html, nothing } from 'lit'
import type { PropertyValues, TemplateResult } from 'lit'
import { guard } from 'lit/directives/guard.js'
import { repeat } from 'lit/directives/repeat.js'
import { keyed } from 'lit/directives/keyed.js'

import { get, message, post, RequestError } from './api.ts'
import './config-table.ts'
import './toml-editor.ts'
import type { ConfigTable, ReferenceRequest, TableFocus } from './config-table.ts'
import type { TomlEditor } from './toml-editor.ts'
import { gridColumn, gridKey } from './table.ts'
import type { Combination, EditorBootstrap, EditorIssue, EditorProjection, Row } from './api.ts'
import { cascade, choiceLabels, combinationKeys } from './choices.ts'
import type { Selection } from './choices.ts'
import { editingSteps, EditorReferences, editorLocations } from './editor-references.ts'
import type { EditorLocation } from './editor-references.ts'
import { referenceCompletions } from './toml-references.ts'
import { alert, display, PageElement, select, tabBar, textField } from './ui.ts'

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
  private stale = false
  private conflict = false
  private issues: EditorIssue[] = []
  private visitedSections = new Set(['Overview'])
  private baseline = new Map<string, string | Map<Row, string>>()
  private copyStatus = ''
  private qcRows: Partial<Record<EditorLocation, Row>> = {}
  private readonly warnOnClose = (event: BeforeUnloadEvent): void => {
    if (!this.dirty) return
    event.preventDefault()
    event.returnValue = ''
  }
  private error = ''
  private result = ''
  private mergeRequest = ''
  private references!: EditorReferences
  private readonly visits: ReferenceVisit[] = []
  private tableFocus?: { location: EditorLocation, request: TableFocus }

  protected override willUpdate (changed: PropertyValues<this>): void {
    if (changed.has('data')) {
      this.references = new EditorReferences(this.data)
      this.captureBaseline()
    }
  }

  override connectedCallback (): void {
    super.connectedCallback()
    window.addEventListener('beforeunload', this.warnOnClose)
  }

  override disconnectedCallback (): void {
    window.removeEventListener('beforeunload', this.warnOnClose)
    super.disconnectedCallback()
  }

  private draftSections (): [string, string | Row[]][] {
    return [...Object.entries(this.data.toml), ...Object.entries(this.data.tables),
      ...Object.entries(this.data.methods).map(([key, rows]): [string, Row[]] => [`Methods · ${key}`, rows])]
  }

  private captureBaseline (): void {
    this.baseline = new Map(this.draftSections().map(([key, content]) => [
      key, typeof content === 'string' ? content : new Map(content.map(row => [row, JSON.stringify(row)]))
    ]))
  }

  private changeSummary (): TemplateResult | typeof nothing {
    const changed = this.draftSections().flatMap(([key, content]) => {
      const baseline = this.baseline.get(key)
      const label = key in editorLocations ? editorLocations[key as EditorLocation].label : key
      if (typeof content === 'string') return baseline === content ? [] : [`${label} · TOML edited`]
      const previous = baseline instanceof Map ? baseline : new Map<Row, string>()
      const added = content.filter(row => !previous.has(row)).length
      const removed = [...previous.keys()].filter(row => !content.includes(row)).length
      const edited = content.filter(row => previous.has(row) && previous.get(row) !== JSON.stringify(row)).length
      return added || removed || edited ? [`${label} · ${added} added, ${removed} removed, ${edited} edited`] : []
    })
    return changed.length ? html`<details class="change-summary"><summary>${changed.length} changed sections</summary>
      <ul>${changed.map(change => html`<li>${change}</li>`)}</ul>
    </details>` : nothing
  }

  private payload (): object {
    return {revision: this.data.revision, tables: this.data.tables, toml: this.data.toml,
      methods: this.data.methods, description: this.description}
  }

  private async copyDraft (): Promise<void> {
    const text = JSON.stringify(this.payload(), null, 2)
    try {
      await navigator.clipboard.writeText(text)
      this.copyStatus = 'Draft copied.'
    } catch {
      const address = URL.createObjectURL(new Blob([text], {type: 'application/json'}))
      const link = document.createElement('a')
      link.href = address
      link.download = 'qg-configuration-draft.json'
      link.click()
      setTimeout(() => URL.revokeObjectURL(address), 1000)
      this.copyStatus = 'Draft downloaded.'
    }
    this.requestUpdate()
  }

  private changed (): void {
    this.dirty = true
    this.stale = true
    this.issues = []
    this.result = ''
    this.error = ''
    this.mergeRequest = ''
    this.requestUpdate()
  }

  private chooseSection (section: string): void {
    this.section = section
    this.visitedSections.add(section)
    this.requestUpdate()
  }

  private async openLocation (location: EditorLocation): Promise<void> {
    this.chooseSection(editorLocations[location].tab)
    await this.updateComplete
    const target = this.querySelector<HTMLElement>(`[data-editor-location="${location}"]`) ??
      this.querySelector<HTMLElement>('.editor-fields:not([hidden])')
    target?.focus({ preventScroll: true })
    target?.scrollIntoView({ block: 'nearest' })
  }

  private async repairReference (location: EditorLocation, instrument: string, { action, origin }: ReferenceRequest): Promise<void> {
    if (this.saving) return
    this.visits.push({ location, instrument, origin, destination: action.location, creating: action.kind !== 'open' })
    if (action.location === 'methods' && origin.row.tech_area && origin.row.instrument) {
      this.instrument = `${origin.row.tech_area}/${origin.row.instrument}`
    }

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
      if (action.kind === 'open' && action.location !== 'methods') {
        const [tech, name] = instrument.split('/')
        const filters: Row = {}
        const technology = origin.row.tech_area ?? tech
        const selectedInstrument = origin.row.instrument ?? name
        if (technology) filters.tech_area = technology
        if (selectedInstrument) filters.instrument = selectedInstrument
        if (Object.keys(filters).length) {
          this.querySelector<ConfigTable>(`[data-config-key="${action.location}"]`)?.filter(filters)
        }
      }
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
      @click=${() => {
        const combo = this.overviewChoices().active
        if (combo && !this.visits.length && location === 'methods') void this.openCombination(combo, location)
        else void this.openLocation(location)
      }}>${label}</button>`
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

  private issueTab (issue: EditorIssue): string {
    return editorLocations[issue.section as EditorLocation]?.tab ?? 'Overview'
  }

  private issueLabel (issue: EditorIssue): string {
    const label = issue.method ?? editorLocations[issue.section as EditorLocation]?.label ?? 'Configuration'
    if (issue.line != null) return `${label} · Line ${issue.line}, column ${issue.column ?? 1}`
    if (issue.row != null) return `${label} · Row ${issue.row + 1} · ${issue.field?.replaceAll('_', ' ') ?? 'Check row'}`
    return label
  }

  private async gotoIssue (issue: EditorIssue): Promise<void> {
    const location = issue.section as EditorLocation
    if (issue.method) this.instrument = issue.method
    if (issue.row != null) {
      const rows = issue.method ? this.data.methods[issue.method] : this.data.tables[location]
      const row = rows?.[issue.row]
      if (row) this.tableFocus = { location, request: {row, field: issue.field ?? ''} }
    }
    this.chooseSection(this.issueTab(issue))
    await this.updateComplete
    if (issue.line != null) {
      const editor = this.querySelector<TomlEditor>(`qg-toml-editor[data-toml-key="${location}"]`)
      await editor?.focusLine(issue.line, issue.column ?? 1)
    } else if (issue.row == null) {
      this.querySelector<HTMLElement>('.editor-fields:not([hidden])')?.focus()
    }
  }

  private async action (name: 'validate' | 'save' | 'review' | 'reload'): Promise<void> {
    if (this.saving) return
    if (name === 'reload' && this.dirty && !window.confirm('Reload the configuration and discard your unsaved edits?')) return
    this.saving = true
    this.issues = []
    this.conflict = false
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
        this.stale = false
        this.result = 'Reloaded the current configuration.'
      } else {
        const result = await post<{ message: string, revision?: string, url?: string, projection?: EditorProjection }>(
          `api/editor/${name}`, this.payload()
        )
        if (result.projection) {
          this.data.projection = result.projection
          this.data.method_options = result.projection.method_options
          this.stale = false
        }
        if (result.revision) {
          this.data.revision = result.revision
          this.dirty = false
          this.captureBaseline()
        }
        this.result = result.message
        this.mergeRequest = result.url ?? ''
      }
    } catch (error) {
      this.error = message(error)
      if (error instanceof RequestError) {
        this.issues = error.issues
        this.conflict = error.status === 409
        if (this.issues.length) this.stale = true
      }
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
    return html`${keyed(rows, html`<qg-config-table data-config-key=${key} .label=${label} .rows=${rows} .fields=${columns}
      .references=${this.references.bindings(key, instrument.split('/', 1)[0])}
      .focusRequest=${this.tableFocus?.location === key ? this.tableFocus.request : undefined}
      @config-focus=${(event: CustomEvent<TableFocus>) => {
        if (this.tableFocus?.request === event.detail) this.tableFocus = undefined
      }}
      @config-row=${(event: CustomEvent<Row>) => { if (key === 'qc_layouts_well' || key === 'qc_layouts_tip') {
          this.qcRows[key] = event.detail
          this.requestUpdate()
        } }}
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
    const [tech] = current.split('/')
    const defaults = rows?.filter(row => row.sample_type === 'default') ?? []
    const required = defaults.some(row => row.polarity)
      ? this.references.defaultPolarities(tech) : ['']
    const missing = required.filter(pol => !defaults.some(row => display(row.polarity) === pol && row.method_name && row.method_path))
    return html`${this.prerequisites('methods')}${select('Technology and instrument', current, options, value => {
      this.instrument = value; this.requestUpdate()
    })}
    ${current && missing.length ? html`<p class="notice">Missing default acquisition methods ·
      ${missing.map(pol => pol || 'no polarity specified').join(', ')}. Check the technology’s required polarities.</p>` : nothing}
    ${rows ? this.table('methods', 'Acquisition methods', rows, this.data.method_columns, current) : current
      ? html`<button @click=${() => { this.data.methods[current] = []; this.changed() }}>Create methods table</button>` : nothing}`
  }

  private overviewChoices () {
    return cascade(this.data.projection.overview.filter(row => row.pattern_name && row.qc_layout_name),
      this.choice, ['Vial', 'Plate'])
  }

  private async openCombination (combo: Combination, location: EditorLocation): Promise<void> {
    this.choice = Object.fromEntries(combinationKeys.map(key => [key, combo[key]]))
    if (location === 'methods') this.instrument = `${combo.tech_area}/${combo.instrument}`
    await this.openLocation(location)
    if (location === 'queue_patterns') {
      this.querySelector<TomlEditor>('[data-toml-key="queue_patterns"]')?.jump(`${combo.tech_area}.${combo.pattern_name}`)
    }
    if (location === 'qc_layouts_well' || location === 'qc_layouts_tip') {
      this.querySelector<ConfigTable>(`[data-config-key="${location}"]`)?.filter({
        tech_area: combo.tech_area, qc_layout_name: combo.qc_layout_name, plate_layout: combo.plate_layout
      })
    }
  }

  private combinationLinks (combo: Combination): TemplateResult {
    const sampler = this.data.projection.settings.samplers[combo.sampler] as {sampler_type?: string} | undefined
    const layout = sampler?.sampler_type === 'tip' ? 'qc_layouts_tip' : 'qc_layouts_well'
    return html`<div class="button-row combination-links">
      <button @click=${() => { void this.openCombination(combo, 'queue_patterns') }}>Open pattern</button>
      <button @click=${() => { void this.openCombination(combo, 'methods') }}>Open methods</button>
      ${combo.qc_layout_name !== 'no_layout'
        ? html`<button @click=${() => { void this.openCombination(combo, layout) }}>Open QC layout</button>` : nothing}
    </div>`
  }

  private qcPreview (location: 'qc_layouts_well' | 'qc_layouts_tip'): TemplateResult | typeof nothing {
    const row = this.qcRows[location]
    if (!row || !this.data.tables[location].includes(row)) return nothing
    const geometry = this.references.layoutGeometry(display(row.plate_layout))
    const start = Number(row.position_start)
    const end = Number(row.position_end)
    const highlighted = (well: string, column: string, position: number) => location === 'qc_layouts_well'
      ? well === display(row.row) && column === display(row.col) : position >= start && position <= end
    return html`<div class="qc-preview">
      <p>${display(row.sample_id) || 'QC sample'} · Tray ${display(row.tray) || 'unassigned'} ·
        ${location === 'qc_layouts_well' ? `${display(row.row)}${display(row.col)}` : `Tips ${start}–${end}`}</p>
      ${geometry.rows.length && geometry.columns.length ? html`<div class="qc-mini-plate" role="img"
        aria-label=${location === 'qc_layouts_well' ? `Highlighted well ${display(row.row)}${display(row.col)}` : `Highlighted tips ${start} to ${end}`}
        style=${`grid-template-columns: repeat(${geometry.columns.length}, 1fr)`}>
        ${geometry.rows.flatMap((well, index) => geometry.columns.map((col, i) =>
          html`<span class=${highlighted(well, col, index * geometry.columns.length + i + 1) ? 'selected-well' : ''} title=${well + col}></span>`))}
      </div>` : nothing}
    </div>`
  }

  private formatExample (kind: 'path' | 'position'): TemplateResult | typeof nothing {
    const combo = this.overviewChoices().active
    if (!combo) return nothing
    const instrument = this.data.tables.instruments.find(row => row.tech_area === combo.tech_area && row.instrument === combo.instrument)
    const pathFields: Record<string, string> = {container: '12345', user: 'operator', date: '20260115', queue_name: 'example'}
    const example = kind === 'path'
      ? display(instrument?.path_template).replace(/\{(\w+)\}/g, (placeholder, key) => pathFields[key] ?? placeholder)
      : this.data.projection.position_examples[[combo.sampler, combo.plate_layout, combo.output_format].join('/')]
    if (!example) return nothing
    return html`<p class="notice format-example"><strong>${kind === 'path' ? 'Example data path' : 'Example formatted position'}</strong>
      <code>${example}</code>
      <small>${combo.tech_area} · ${combo.instrument} · ${combo.sampler}${kind === 'position' && this.stale ? ' · Last validated' : ''}</small></p>`
  }

  private allCombinations (): TemplateResult {
    const rows = this.data.projection.overview
    const view = guard([rows], () => rows.map((row, index) => ({ ...row, [gridKey]: index })))
    const columns = guard([Object.keys(rows[0] ?? {}).join()], () => [
      {
        title: 'Open', headerSort: false, frozen: true, width: 155,
        formatter: (cell: import('tabulator-tables').CellComponent) => {
          const combo = this.data.projection.overview[Number(cell.getRow().getIndex())]
          const button = document.createElement('button')
          button.type = 'button'
          button.className = 'grid-action'
          button.textContent = 'Inspect'
          button.onclick = () => {
            this.choice = Object.fromEntries(combinationKeys.map(key => [key, combo[key]]))
            this.chooseSection('Overview')
          }
          return button
        }
      },
      ...Object.keys(rows[0] ?? {}).map(gridColumn)
    ])
    return html`<p class="muted editor-count">${rows.length} configurations</p>
      <qg-table .rows=${view} .columns=${columns} label="All combinations"></qg-table>`
  }

  private overview (): TemplateResult {
    const snapshot = this.data.projection
    const choices = this.overviewChoices()
    const combo = choices.active
    const qc = combo ? [
      ...snapshot.qc_layouts_well, ...snapshot.qc_layouts_tip
    ].filter(row => row.tech_area === combo.tech_area && row.qc_layout_name === combo.qc_layout_name &&
      row.plate_layout === combo.plate_layout) : []
    const methods = combo ? snapshot.methods[`${combo.tech_area}/${combo.instrument}`] ?? [] : []
    const sampler = combo && snapshot.settings.samplers[combo.sampler]
    const pattern = combo && snapshot.settings.patterns[combo.tech_area]?.[combo.pattern_name]
    return html`<div class="filters">${combinationKeys.map(key =>
      select(choiceLabels[key], choices.selection[key] ?? '', choices.options[key], value => {
        this.choice = { ...choices.selection, [key]: value }
        this.requestUpdate()
      }))}</div>
    ${combo ? html`<div class="source-grid">
      <div><h3>Sampler</h3><qg-table .rows=${properties(sampler)}></qg-table></div>
      <div><h3>Queue pattern</h3><dl class="facts">${properties(pattern).map(row =>
        html`<div><dt>${row.Property}</dt><dd>${row.Value}</dd></div>`)}</dl></div>
    </div>
    ${this.combinationLinks(combo)}
    <p>Output format · <strong>${combo.output_format}</strong> · Default pattern · <strong>${combo.default_pattern}</strong></p>
    <h3>QC positions</h3>${qc.length ? html`<qg-table .rows=${qc}></qg-table>` : html`<p class="muted">No positions in this layout.</p>`}
    <h3>Methods</h3>${methods.length ? html`<qg-table .rows=${methods}></qg-table>` : html`<p class="muted">No methods configured.</p>`}
    ` : html`<p class="muted">No matching combination.</p>`}`
  }

  private content (section: string): TemplateResult {
    switch (section) {
      case 'Overview': return this.overview()
      case 'Queue Patterns': return html`${this.prerequisites('queue_patterns')}${this.toml('queue_patterns', 'Queue patterns TOML')}`
      case 'Samples': return this.dataTable('samples', 'Sample types')
      case 'QC Layouts Well': return html`${this.prerequisites('qc_layouts_well')}${this.dataTable('qc_layouts_well', 'Well-plate QC positions')}${this.qcPreview('qc_layouts_well')}`
      case 'QC Layouts Tip': return html`${this.prerequisites('qc_layouts_tip')}${this.dataTable('qc_layouts_tip', 'Tip-plate QC positions')}${this.qcPreview('qc_layouts_tip')}`
      case 'Instrument Config': return html`${this.prerequisites('instrument_configs')}${this.dataTable('instrument_configs', 'Instrument and sampler defaults')}`
      case 'Tech Area Defaults': return this.toml('tech_area_defaults', 'Technology defaults TOML')
      case 'Formatting': return html`
        <div class="editor-links">${this.locationLink('instruments')}${this.locationLink('output_formats')}</div>
        ${this.formatExample('path')}
        ${this.subsection('instruments', this.dataTable('instruments', 'Instrument files and paths'))}
        ${this.subsection('output_formats', this.toml('output_formats', 'Output formats TOML'))}`
      case 'Position': return html`
        <div class="editor-links">${this.locationLink('sampler_plate_layouts')}${this.locationLink('samplers')}${this.locationLink('plate_layouts')}</div>
        ${this.formatExample('position')}
        ${this.subsection('sampler_plate_layouts', this.dataTable('sampler_plate_layouts', 'Sampler and plate layouts'))}
        ${this.subsection('samplers', this.toml('samplers', 'Samplers TOML'))}
        ${this.subsection('plate_layouts', this.toml('plate_layouts', 'Plate layouts TOML'))}`
      case 'Methods': return this.methods()
      default: return this.allCombinations()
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
        ${this.changeSummary()}
        ${this.conflict ? html`<button @click=${() => { void this.copyDraft() }}>Copy draft</button>
          <span role="status">${this.copyStatus}</span>` : nothing}
        ${this.issues.length ? html`<div class="notice error editor-issues" role="alert">
          <strong>${this.issues.length} configuration ${this.issues.length === 1 ? 'issue' : 'issues'}</strong>
          <ul>${this.issues.map(issue => html`<li>
            <button @click=${() => { void this.gotoIssue(issue) }}>${this.issueLabel(issue)}</button>
            <span>${issue.message}</span>
          </li>`)}</ul>
          <details><summary>Technical details</summary><pre>${this.error}</pre></details>
        </div>` : alert(this.error)}
        ${this.result ? html`<p class="notice success" role="status">${this.result}
          ${this.mergeRequest ? html`<a href=${this.mergeRequest} target="_blank" rel="noopener">Open merge request</a>` : nothing}</p>` : nothing}
      </section>
      <section class="panel output">
        ${this.editingOrder()}
        ${tabBar(sections, this.section, section => this.chooseSection(section), section => {
          const count = this.issues.filter(issue => this.issueTab(issue) === section).length
          return count ? `${count}` : ''
        })}
        ${repeat(sections.filter(section => this.visitedSections.has(section)), section => section,
          section => html`<fieldset class="view editor-fields" aria-label=${section} tabindex="-1"
            ?hidden=${section !== this.section} ?disabled=${this.saving}>
            ${this.stale && ['Overview', 'All Combinations'].includes(section)
              ? html`<p class="notice">Showing the last validated configuration. Validate the draft to refresh this view.</p>` : nothing}
            ${this.content(section)}
          </fieldset>`)}
      </section>
    </main>`
  }
}

customElements.define('qg-editor', ConfigEditor)
