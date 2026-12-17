import { html, nothing } from 'lit'
import type { TemplateResult } from 'lit'
import { guard } from 'lit/directives/guard.js'

import { download, get, getText, message, post, upload, url } from './api.ts'
import type {
  Combination, Example, LocalBootstrap, Mode, OrderSelection, Polarity, PortalBootstrap, QueueOptions, Row, Run
} from './api.ts'
import { cascade, choiceLabels, combinationKeys, matches, pathSegment } from './choices.ts'
import type { Choice, Selection } from './choices.ts'
import type { Sample } from './samples.ts'
import './samples.ts'
import './chart.ts'
import { checkboxColumn, gridColumn, gridKey, gridPinOrder } from './table.ts'
import type { GridOptions } from './table.ts'
import { alert, display, PageElement, select, tabBar, textField } from './ui.ts'

type Bootstrap = LocalBootstrap | PortalBootstrap
type Placement = { on_plate: number, in_storage: number, loose: number, derived: number }
type SourceFile = { rows: Row[], mode: Mode, filename: string }
type UploadReceipt = { message: string, url: string | null }

const tabs = ['Queue preview', 'Edit samples', 'Visualizations', 'Parameters', 'Valid combinations']
const defaultSuffixes = ['none']
const polarities: Polarity[] = ['pos', 'neg']
const units = ['pmol', 'nmol', 'umol', 'pgml', 'ngml', 'ugml']
const dilution = [100, 50, 25, 12, 6, 3, 1]

function today (): string {
  const now = new Date()
  return [now.getFullYear(), now.getMonth() + 1, now.getDate()].map(part => String(part).padStart(2, '0')).join('-')
}

function selectedFile (event: Event): File | undefined {
  const input = event.currentTarget as HTMLInputElement
  return input.files?.[0]
}

export class QueuePage extends PageElement {
  static override properties = { data: {attribute: false} }
  data!: Bootstrap

  private selection: Selection = {}
  private requested: Selection = {}
  private choices = cascade([], {}, [])
  private modes: Mode[] = []
  private options: QueueOptions | null = null
  private optionsKey = ''
  private optionError = ''
  private samples: Sample[] = []
  private run: Run | null = null
  private runError = ''
  private downloadError = ''
  private parameters = ''
  private sourceError = ''
  private sourceLoading = false
  private building = false
  private timer = 0
  private runRevision = 0
  private optionsRevision = 0
  private sourceRevision = 0
  private samplesRevision = 0
  private tab = tabs[0]
  private formatted = true
  private replaying = false
  private replayName = ''
  private qcPositions: Row[] = []

  private polarity: Polarity[] = []
  private method: Record<Polarity, string> = { pos: '', neg: '' }
  private startTray = ''
  private startPosition = 'A1'
  private concentrations: Record<number, { value: string, unit: string }> = {}
  private date = today()
  private user = ''
  private queueName = ''
  private injVol = '1'
  private qcFrequency = ''
  private randomization = 'no'
  private suffix = 'none'

  private sampleExample = ''
  private sampleFile: File | undefined
  private sourceName = ''
  private paramsExample = ''
  private paramsFile: File | undefined

  private orders: Row[] = []
  private selectedOrders: number[] = []
  private orderFilter = ''
  private source = ''
  private orderSelection: OrderSelection | null = null
  private platesAsVials = false
  private generations: number[] = []
  private plates: number[] = []
  private placement: Placement | null = null
  private uploadTarget = ''
  private uploaded: Record<string, UploadReceipt> = {}
  private uploading = false
  private uploadError = ''

  protected override firstUpdated (): void {
    this.user = this.data.user
    if (this.data.mode === 'portal') {
      const launch = this.data.launch_order
      const area = launch?.Area
      const tech = Object.keys(this.data.technology).find(
        name => name === area || (name === 'Metabolomics' && area === 'Metabolomics/Biophysics')
      )
      if (tech) this.requested.tech_area = tech
      if (launch) this.orders = [launch]
      if (this.data.launch_id !== null) this.selectedOrders = [this.data.launch_id]
      this.source = this.data.sources[0]
      if (this.data.employee) void this.loadOrders(false)
      if (this.selectedOrders.length) void this.loadOrderSelection()
    }
    this.reconcile()
  }

  override disconnectedCallback (): void {
    window.clearTimeout(this.timer)
    this.runRevision++
    this.optionsRevision++
    this.sourceRevision++
    this.samplesRevision++
    super.disconnectedCallback()
  }

  private invalidate (): void {
    window.clearTimeout(this.timer)
    this.runRevision++
    this.run = null
    this.runError = ''
    this.downloadError = ''
    this.parameters = ''
    this.uploadError = ''
    this.uploadTarget = ''
    this.uploaded = {}
    this.uploading = false
    this.building = false
    this.qcPositions = []
    this.requestUpdate()
  }

  private schedule (): void {
    if (this.replaying) return
    this.invalidate()
    if (this.choices.active && this.options && this.samples.some(row => row.included)) {
      this.building = true
      const revision = this.runRevision
      const combo = this.choices.active
      this.timer = window.setTimeout(() => { void this.generate(combo, revision) }, 280)
    }
  }

  private async generate (combo: Combination, revision: number): Promise<void> {
    const rows = this.samples.filter(sample => sample.included).sort((a, b) => a.position - b.position)
      .map(sample => ({
        ...sample.values,
        sample_name: this.suffix === 'none' ? sample.values.sample_name : `${display(sample.values.sample_name)}_${this.suffix}`
      }))
    try {
      const run = await post<Run>('api/queue/runs', {
        combination: combo, rows, selection_id: this.orderSelection?.id ?? '',
        plates_as_vials: this.platesAsVials,
        date: this.date, user: this.user, queue_name: this.queueName, polarity: this.polarity,
        method: this.method, randomization: this.randomization, inj_vol: this.injVol,
        qc_frequency: this.qcFrequency, start_tray: this.startTray, start_position: this.startPosition,
        level_concentrations: Object.fromEntries(Object.entries(this.concentrations)
          .filter(([, entry]) => entry.value !== '').map(([level, entry]) => [level, entry.value + entry.unit]))
      })
      if (revision !== this.runRevision) return
      this.setRun(run, revision)
    } catch (error) {
      if (revision !== this.runRevision) return
      this.runError = message(error)
      if (this.tab !== 'Visualizations' && this.data.mode === 'portal' && /Not enough (trays|positions)/i.test(this.runError)) {
        this.tab = 'Edit samples'
      }
    } finally {
      if (revision === this.runRevision) {
        this.building = false
        this.requestUpdate()
      }
    }
  }

  private setRun (run: Run, revision: number): void {
    this.run = run
    this.uploadTarget = String(Math.max(...run.container_ids))
    this.requestUpdate()
    if (this.tab === 'Parameters') void this.loadParameters(run)
    void get<Row[]>(`api/queue/runs/${run.id}/qc-positions`).then(rows => {
      if (revision === this.runRevision) {
        this.qcPositions = rows
        this.requestUpdate()
      }
    }).catch(() => {
      // QC positions are supplementary to a successful run.
      if (revision === this.runRevision) this.requestUpdate()
    })
  }

  private async loadParameters (run: Run): Promise<void> {
    try {
      const [json] = await Promise.all([
        getText(`api/queue/runs/${run.id}/parameters`), import('./parameters-json.ts')
      ])
      if (this.run?.id === run.id) this.parameters = json
    } catch (error) {
      if (this.run?.id === run.id) this.downloadError = message(error)
    }
    this.requestUpdate()
  }

  private download (event: Event, path: string, name: string): void {
    event.preventDefault()
    this.downloadError = ''
    this.requestUpdate()
    void download(path, name).catch(error => {
      this.downloadError = message(error)
      this.requestUpdate()
    })
  }

  private reconcile (forceTechnologyDefaults = false): void {
    const previous = this.selection.tech_area
    this.choices = cascade(this.data.combinations, this.requested, this.modes)
    this.selection = this.choices.selection
    if (this.choices.active) {
      for (const key of combinationKeys) {
        if (this.requested[key] !== this.selection[key]) delete this.requested[key]
      }
    }
    const tech = this.selection.tech_area ?? ''
    if (!this.polarity.length || forceTechnologyDefaults || previous !== tech) {
      const defaults = this.data.technology[tech]
      this.polarity = [...(defaults?.polarities ?? [])]
      this.suffix = 'none'
      if (this.data.mode === 'portal' && this.data.employee) this.user = defaults?.user.trim() || this.data.user
    }
    const combo = this.choices.active
    const key = combo ? combinationKeys.map(field => combo[field]).join('\0') : ''
    if (key !== this.optionsKey || (combo && !this.options)) {
      const revision = ++this.optionsRevision
      this.optionsKey = key
      this.options = null
      this.optionError = ''
      if (combo) void this.loadOptions(combo, revision)
    }
    this.schedule()
  }

  private async loadOptions (combo: Combination, revision: number): Promise<void> {
    try {
      const options = await post<QueueOptions>('api/queue/options', combo)
      if (revision !== this.optionsRevision) return
      this.options = options
      for (const polarity of polarities) {
        if (!options.methods[polarity].includes(this.method[polarity])) {
          this.method[polarity] = options.methods[polarity][0] ?? ''
        }
      }
      if (!options.trays.includes(this.startTray)) this.startTray = options.trays[0] ?? ''
      if (!options.wells.includes(this.startPosition)) this.startPosition = 'A1'
      this.concentrations = Object.fromEntries(options.levels.map((level, index) =>
        [level, this.concentrations[level] ?? { value: String(dilution[index] ?? 1), unit: 'umol' }]))
      this.schedule()
    } catch (error) {
      if (revision === this.optionsRevision) {
        this.optionError = message(error)
        this.requestUpdate()
      }
    }
  }

  private choose (key: Choice, value: string): void {
    const mode = this.selection.queue_type
    if (key === 'queue_type' && mode !== value) this.samples = []
    this.requested = { ...this.requested, [key]: value }
    this.reconcile(key === 'tech_area')
    if (this.orderSelection && mode !== this.selection.queue_type) void this.loadOrderSamples()
  }

  private acceptRows (rows: Row[]): void {
    this.samples = rows.map((values, key) => ({ key, included: true, position: key + 1, values }))
    this.schedule()
  }

  private async loadLocalSamples (): Promise<void> {
    const revision = ++this.sourceRevision
    this.sourceError = ''
    this.sourceName = ''
    this.samples = []
    this.modes = []
    this.sourceLoading = Boolean(this.sampleFile || this.sampleExample)
    this.reconcile()
    if (!this.sourceLoading) return
    try {
      const data = this.sampleFile
        ? await upload<SourceFile>('api/samples/upload', this.sampleFile)
        : await get<SourceFile>(`api/samples/examples/${this.sampleExample}`)
      if (revision !== this.sourceRevision) return
      this.sourceName = data.filename
      this.modes = [data.mode]
      this.acceptRows(data.rows)
      this.reconcile()
    } catch (error) {
      if (revision === this.sourceRevision) this.sourceError = message(error)
    } finally {
      if (revision === this.sourceRevision) {
        this.sourceLoading = false
        this.requestUpdate()
      }
    }
  }

  private async loadReplay (): Promise<void> {
    this.invalidate()
    this.replaying = Boolean(this.paramsFile || this.paramsExample)
    const revision = this.runRevision
    if (!this.replaying) {
      this.schedule()
      return
    }
    this.replayName = this.paramsFile?.name ??
      (this.data.mode === 'local' ? this.data.params_examples.find(item => item.id === this.paramsExample)?.filename : '') ?? ''
    this.tab = 'Queue preview'
    this.building = true
    this.requestUpdate()
    try {
      const run = this.paramsFile ? await upload<Run>('api/queue/replay', this.paramsFile)
        : await post<Run>(`api/queue/replay/${this.paramsExample}`, {})
      if (revision === this.runRevision) this.setRun(run, revision)
    } catch (error) {
      if (revision === this.runRevision) this.runError = message(error)
    } finally {
      if (revision === this.runRevision) {
        this.building = false
        this.requestUpdate()
      }
    }
  }

  private async loadOrders (refresh: boolean): Promise<void> {
    try {
      const rows = refresh ? await post<Row[]>('api/orders/refresh', {}) : await get<Row[]>('api/orders')
      const launch = this.data.mode === 'portal' ? this.data.launch_order : null
      this.orders = launch && !rows.some(row => row['Container ID'] === launch['Container ID'])
        ? [launch, ...rows] : rows
    } catch (error) {
      this.sourceError = message(error)
    }
    this.requestUpdate()
  }

  private async loadOrderSelection (): Promise<void> {
    const revision = ++this.sourceRevision
    this.samplesRevision++
    this.sourceError = ''
    this.placement = null
    this.samples = []
    this.orderSelection = null
    this.platesAsVials = false
    this.modes = []
    this.sourceLoading = Boolean(this.selectedOrders.length)
    this.reconcile()
    if (!this.sourceLoading) return
    try {
      const selection = await post<OrderSelection>('api/orders/select', {
        container_ids: this.selectedOrders, source: this.source
      })
      if (revision !== this.sourceRevision) return
      this.orderSelection = selection
      this.modes = selection.modes
      this.generations = selection.generations.map(group => group.id)
      this.plates = []
      this.reconcile()
      if (this.selection.queue_type) await this.loadOrderSamples()
      else this.sourceLoading = false
    } catch (error) {
      if (revision === this.sourceRevision) {
        this.sourceLoading = false
        this.sourceError = message(error)
      }
    }
    this.requestUpdate()
  }

  private setPlatesAsVials (checked: boolean): void {
    const selection = this.orderSelection
    if (!selection?.modes.includes('Plate')) return
    this.samplesRevision++
    this.platesAsVials = checked
    this.modes = checked ? ['Vial'] : selection.modes
    this.placement = null
    this.samples = []
    this.sourceLoading = false
    this.reconcile()
    if (this.selection.queue_type) void this.loadOrderSamples()
  }

  private async loadOrderSamples (): Promise<void> {
    const revision = ++this.samplesRevision
    this.sourceError = ''
    this.sourceLoading = true
    this.samples = []
    this.schedule()
    try {
      const data = await post<{ rows: Row[], placement: Placement }>('api/orders/samples', {
        selection_id: this.orderSelection?.id, queue_type: this.selection.queue_type,
        generations: this.generations, plate_ids: this.plates, plates_as_vials: this.platesAsVials
      })
      if (revision === this.samplesRevision) {
        this.placement = data.placement
        this.acceptRows(data.rows)
      }
    } catch (error) {
      if (revision === this.samplesRevision) this.sourceError = message(error)
    } finally {
      if (revision === this.samplesRevision) {
        this.sourceLoading = false
        this.requestUpdate()
      }
    }
  }

  private async uploadRun (run: Run): Promise<void> {
    if (this.uploading) return
    const target = this.uploadTarget
    this.uploading = true
    this.uploadError = ''
    this.requestUpdate()
    try {
      const receipt = await post<UploadReceipt>(`api/queue/runs/${run.id}/upload`, { container_id: Number(target) })
      if (this.run?.id === run.id) this.uploaded = {...this.uploaded, [target]: receipt}
    } catch (error) {
      if (this.run?.id === run.id) this.uploadError = message(error)
    } finally {
      if (this.run?.id === run.id) this.uploading = false
      this.requestUpdate()
    }
  }

  private sidebar (): TemplateResult {
    if (this.replaying) return html`<aside class="settings panel">
      <h2>Reproducing a saved run</h2>
      <p>${this.replayName}</p>
      ${this.run ? html`<dl class="facts">
        ${(['tech_area', 'instrument', 'sampler', 'plate_layout', 'queue_pattern', 'qc_layout_name', 'randomization', 'seed'] as const).map(key =>
          html`<div><dt>${key.replaceAll('_', ' ')}</dt><dd>${display(this.run?.parameters[key])}</dd></div>`)}
        <div><dt>qg version</dt><dd>${this.run.qg_version}</dd></div>
      </dl>` : nothing}
      <p class="muted">Settings come from the embedded configuration.</p>
    </aside>`
    const options = this.options
    const change = (set: (value: string) => void) => (value: string) => { set(value); this.schedule() }
    const filenameHint = (label: string, value: string) => value.trim() && pathSegment(value) !== value.trim()
      ? html`<small class="muted">${label} in data path · ${pathSegment(value) || 'automatic'}</small>` : nothing
    const positionRows = this.run ? this.qcPositions : options?.qc_positions ?? []
    return html`<aside class="settings panel">
      <h2>Queue settings</h2>
      <div class="settings-grid">
        ${combinationKeys.filter(key => key !== 'pattern_name' || this.selection.qc_layout_name !== 'no_layout').map(key =>
          select(choiceLabels[key], this.selection[key] ?? '', this.choices.options[key], value => this.choose(key, value)))}
        ${this.choices.active ? html`<div class="format"><span>Output format</span><strong>${this.choices.active.output_format}</strong></div>` : nothing}
        ${options ? select('Starting tray', this.startTray, options.trays, change(value => { this.startTray = value })) : nothing}
        ${options && this.selection.queue_type === 'Vial'
          ? select('Starting well', this.startPosition, options.wells, change(value => { this.startPosition = value })) : nothing}
      </div>
      <fieldset><legend>Polarity and methods</legend>
        <div class="check-row">${polarities.map(polarity => html`<label><input type="checkbox" .checked=${this.polarity.includes(polarity)}
          @change=${(event: Event) => {
            this.polarity = (event.currentTarget as HTMLInputElement).checked
              ? [...this.polarity, polarity] : this.polarity.filter(value => value !== polarity)
            this.schedule()
          }}>${polarity === 'pos' ? 'Positive' : 'Negative'}</label>`)}</div>
        ${polarities.filter(polarity => this.polarity.includes(polarity)).map(polarity =>
          select(`Method (${polarity})`, this.method[polarity], ['', ...(options?.methods[polarity] ?? [])],
            change(value => { this.method[polarity] = value }), {disabled: !options}))}
      </fieldset>
      <div class="settings-grid">
        ${select('Randomization', this.randomization, ['no', 'random', 'blocked', 'blocked_uniform'], change(value => { this.randomization = value }))}
        ${textField('Date', this.date, change(value => { this.date = value }), {type: 'date'})}
        ${textField('User', this.user, change(value => { this.user = value }), {disabled: this.data.mode === 'portal' && !this.data.employee})}
        ${textField('Queue name', this.queueName, change(value => { this.queueName = value }), {placeholder: 'Automatic (seed)'})}
        ${filenameHint('User', this.user)}${filenameHint('Queue name', this.queueName)}
        ${textField('Injection volume (µL)', this.injVol, change(value => { this.injVol = value }), {type: 'number'})}
        ${textField('QC frequency', this.qcFrequency, change(value => { this.qcFrequency = value }), {
          type: 'number', placeholder: String(options?.qc_frequency ?? 16)
        })}
      </div>
      ${Object.keys(this.concentrations).length && options ? html`<fieldset><legend>Standard concentrations</legend>
        ${Object.entries(this.concentrations).map(([level, concentration]) => html`<div class="settings-grid">
          ${textField(`Level ${level}`, concentration.value, change(value => { concentration.value = value }), {type: 'number'})}
          ${select(`Unit for level ${level}`, concentration.unit, units, change(unit => { concentration.unit = unit }))}
        </div>`)}
      </fieldset>` : nothing}
      ${positionRows.length ? html`<details><summary>QC positions</summary><qg-table .rows=${positionRows}></qg-table></details>` : nothing}
      ${alert(this.optionError)}
    </aside>`
  }

  private examples (
    label: string, entries: Example[], id: string, set: (value: string) => void
  ): TemplateResult {
    return html`<label class="control">${label}<select @change=${(event: Event) => set((event.currentTarget as HTMLSelectElement).value)}>
      <option value="">Choose an example</option>
      ${entries.map(entry => html`<option value=${entry.id} ?selected=${entry.id === id}>${entry.label}</option>`)}
    </select></label>`
  }

  private localSource (data: LocalBootstrap): TemplateResult {
    const example = data.sample_examples.find(entry => entry.id === this.sampleExample)
    return html`<div class="source-grid">
      <div><h3>Start from a sample table</h3>
        <label class="control">Upload CSV or XLSX
          <input type="file" accept=".csv,.xlsx,.xls" @change=${(event: Event) => { this.sampleFile = selectedFile(event); void this.loadLocalSamples() }}>
        </label>
        ${this.sampleFile ? html`<button @click=${(event: Event) => {
          const input = (event.currentTarget as HTMLElement).previousElementSibling?.querySelector('input')
          if (input) input.value = ''
          this.sampleFile = undefined
          void this.loadLocalSamples()
        }}>Clear upload</button>` : nothing}
        ${this.examples('Bundled sample tables', data.sample_examples, this.sampleExample, value => {
          this.sampleExample = value; void this.loadLocalSamples()
        })}
        ${example ? html`<p class="muted">${example.description}</p>
          <p class="muted">${Object.values(example.recommended_settings ?? {}).join(' · ')}</p>
          <a href=${url(`api/samples/examples/${example.id}?download=true`)}>Download example table</a>` : nothing}
        ${this.sourceName ? html`<p class="source-name">${this.sourceName} · ${this.samples.length} samples</p>` : nothing}
      </div>
      <div><h3>Reproduce a saved queue</h3>
        <label class="control">Upload Parameters JSON
          <input type="file" accept=".json" @change=${(event: Event) => { this.paramsFile = selectedFile(event); void this.loadReplay() }}>
        </label>
        ${this.paramsFile ? html`<button @click=${(event: Event) => {
          const input = (event.currentTarget as HTMLElement).previousElementSibling?.querySelector('input')
          if (input) input.value = ''
          this.paramsFile = undefined
          void this.loadReplay()
        }}>Clear saved run upload</button>` : nothing}
        ${this.examples('Bundled saved runs', data.params_examples, this.paramsExample, value => {
          this.paramsExample = value; void this.loadReplay()
        })}
        ${this.replaying ? html`<p class="source-name">Replaying ${this.replayName}</p>` : nothing}
      </div>
    </div>`
  }

  private orderGrid (data: PortalBootstrap): TemplateResult {
    const areas = data.technology[this.selection.tech_area ?? '']?.areas ?? []
    const query = this.orderFilter.trim().toLowerCase()
    const positions = new Map(this.selectedOrders.map((id, index) => [id, index]))
    const rows = this.orders.filter(row => {
      const id = Number(row['Container ID'])
      const matchesArea = id === data.launch_id || !areas.length || areas.includes(display(row.Area))
      return positions.has(id) || (matchesArea &&
        (!query || Object.values(row).some(value => display(value).toLowerCase().includes(query))))
    })
      .map(row => {
        const id = Number(row['Container ID'])
        return { ...row, [gridKey]: id, [gridPinOrder]: positions.get(id) ?? null }
      })
    return html`<qg-table label="Orders and projects" .rows=${rows}
      .columns=${guard([this.orders], () => [
        checkboxColumn('Select', row => this.selectedOrders.includes(Number(row[gridKey])),
          row => `Select order ${row[gridKey]}`, (row, selected) => {
            const id = Number(row[gridKey])
            this.selectedOrders = selected
              ? [...this.selectedOrders, id] : this.selectedOrders.filter(value => value !== id)
            void this.loadOrderSelection()
          }),
        ...Object.keys(this.orders[0] ?? {}).map(field => ({
          ...gridColumn(field),
          headerFilterFunc: (filter: unknown, value: unknown, row: Row) => typeof row[gridPinOrder] === 'number' ||
            (value != null && String(value).toLowerCase().includes(String(filter).toLowerCase()))
        }))
      ])}
      .options=${{
        maxHeight: '38vh', placeholder: 'No matching orders in the cache.',
        pinRows: true
      } satisfies GridOptions}></qg-table>`
  }

  private orderBrowser (data: PortalBootstrap): TemplateResult {
    return html`<div class="filters">
      ${textField('Find an order or project', this.orderFilter, value => { this.orderFilter = value; this.requestUpdate() })}
      <button @click=${() => { void this.loadOrders(true) }}>Refresh projects</button>
      ${this.selectedOrders.length ? html`<span>Selected · ${this.selectedOrders.join(', ')}</span>
        <button @click=${() => { this.selectedOrders = []; void this.loadOrderSelection() }}>Clear selection</button>` : nothing}
    </div>
    ${guard([data, this.orders, this.selection.tech_area, this.orderFilter, this.selectedOrders], () => this.orderGrid(data))}`
  }

  private portalSource (data: PortalBootstrap): TemplateResult {
    const selection = this.orderSelection
    const placement = this.placement
    const types = new Map<string, number>()
    for (const sample of this.samples) {
      const type = display(sample.values.sample_type) || 'Unspecified'
      types.set(type, (types.get(type) ?? 0) + 1)
    }
    const counts = [...types].map(([type, count]) => `${count} × ${type}`).join(', ')
    return html`${data.employee ? this.orderBrowser(data) : html`<p class="source-name">Container ${data.launch_id}</p>`}
      <div class="filters">
        ${select('Sample source', this.source, data.sources, value => { this.source = value; void this.loadOrderSelection() })}
        ${selection && selection.generations.length > 1 ? html`<fieldset><legend>Sample generations</legend>
          <div class="check-row">${selection.generations.map(group => html`<label>
            <input type="checkbox" .checked=${this.generations.includes(group.id)} @change=${(event: Event) => {
              this.generations = (event.currentTarget as HTMLInputElement).checked ? [...this.generations, group.id]
                : this.generations.filter(value => value !== group.id)
              void this.loadOrderSamples()
            }}>${group.label}</label>`)}</div></fieldset>` : nothing}
        ${selection?.plates.length && this.selection.queue_type === 'Plate' ? html`<fieldset><legend>Plates (first order)</legend>
          <div class="check-row">${selection.plates.map(plate => html`<label>
            <input type="checkbox" .checked=${this.plates.includes(plate)} @change=${(event: Event) => {
              this.plates = (event.currentTarget as HTMLInputElement).checked ? [...this.plates, plate]
                : this.plates.filter(value => value !== plate)
              void this.loadOrderSamples()
            }}>${plate}</label>`)}</div><small>Leaving all plates unchecked includes every plate.</small></fieldset>` : nothing}
      </div>
      ${this.modes.length > 1 ? html`<p class="notice">This selection contains injection-plate samples and storage-box or loose samples.</p>` : nothing}
      ${placement ? html`<p class="muted">${counts ? `${counts} · ` : ''}${placement.on_plate} on injection plates · ${placement.in_storage} in storage boxes ·
        ${placement.loose} loose${placement.derived ? ` · ${placement.derived} derived` : ''}</p>` : nothing}
      ${selection?.fallback_ids.length ? html`<p class="notice">No order items for ${selection.fallback_ids.join(', ')}.
        Showing all container samples.</p>` : nothing}
      ${selection && !this.sourceLoading && !this.samples.length
        ? data.employee ? html`<p class="notice" role="status">No samples found for this selection.</p>`
          : alert('No samples found in the launch container for this selection.')
        : nothing}`
  }

  private preview (run: Run): TemplateResult {
    const rows = this.formatted ? run.formatted : run.raw
    const receipt = this.uploaded[this.uploadTarget]
    return html`<div class="result-bar">
      <div class="button-row">
        <p class="muted">${rows.length} injections · ${run.filename}</p>
        <label class="check-row"><input type="checkbox" .checked=${this.formatted} @change=${(event: Event) => {
          this.formatted = (event.currentTarget as HTMLInputElement).checked
          this.requestUpdate()
        }}>Formatted preview</label>
      </div>
      <div class="button-row">
        ${this.data.mode === 'portal' ? html`
          ${select('Upload target', this.uploadTarget, run.container_ids.map(String), target => {
            this.uploadTarget = target; this.uploadError = ''; this.requestUpdate()
          }, {disabled: this.uploading})}
          <button class="primary" ?disabled=${this.uploading || Boolean(receipt)} @click=${() => { void this.uploadRun(run) }}>
            ${this.uploading ? 'Uploading…' : 'Upload to B-Fabric'}
          </button>` : nothing}
        ${this.data.mode === 'local' || Object.keys(this.uploaded).length
          ? html`<a class="button primary" href=${url(`api/queue/runs/${run.id}/download`)}
              @click=${(event: Event) => this.download(event, `api/queue/runs/${run.id}/download`, run.filename)}>Download queue file</a>`
          : html`<button disabled title="Upload this run before downloading">Download queue file</button>`}
      </div>
    </div>
    ${receipt ? html`<p class="notice success" role="status">${receipt.message}
      ${receipt.url ? html`<a href=${receipt.url} target="_blank" rel="noopener">Open workunit</a>` : nothing}</p>` : nothing}
    ${alert(this.uploadError)}
    <qg-table .rows=${rows} label=${this.formatted ? 'Formatted queue' : 'Raw queue'}></qg-table>`
  }

  private combinations (): TemplateResult {
    const rows = this.data.combinations.map(row => {
      const {default_pattern: _default, ...values} = row
      return {Match: matches(row, this.selection) ? '✓' : '', ...values}
    }).sort((left, right) => right.Match.localeCompare(left.Match))
    return html`<p class="muted">${rows.filter(row => row.Match).length} of ${rows.length} match the current settings.</p>
      <qg-table .rows=${rows} label="Valid combinations"></qg-table>`
  }

  private parameterView (run: Run): TemplateResult {
    const params = run.parameters
    const counts = new Map<string, number>()
    for (const row of run.raw) {
      const category = row.slot_kind === 'user' ? 'user' : display(row.sample_type)
      counts.set(category, (counts.get(category) ?? 0) + 1)
    }
    const sampleInjections = counts.get('user') ?? 0
    // The generator emits one injection for each selected polarity per sample entry.
    const samples = sampleInjections / Math.max(1, params.polarity.length)
    const qc = counts.get('QC') ?? 0
    const blanks = counts.get('Blank') ?? 0
    const standards = counts.get('Std Bracket') ?? 0
    const other = run.raw.length - sampleInjections - qc - blanks - standards
    const statistics = [
      ['Total injections', run.raw.length],
      ['Samples', samples],
      ...(sampleInjections === samples ? [] : [['Sample injections', sampleInjections]]),
      ['QC injections', qc],
      ['Blank injections', blanks],
      ['Standard injections', standards],
      ...(other ? [['Other injections', other]] : [])
    ]
    const facts = [
      ['Queue name', params.queue_name],
      ['Technology', params.tech_area],
      ['Instrument', params.instrument],
      ['Sampler', params.sampler],
      ['Queue type', params.queue_type],
      ['Queue pattern', params.queue_pattern],
      ['QC layout', params.qc_layout_name],
      ['Seed', params.seed]
    ]
    const path = `api/queue/runs/${run.id}/parameters`
    return html`<div class="result-bar">
      <p class="muted">${run.params_name}</p>
      <a class="button primary" href=${url(path)}
        @click=${(event: Event) => this.download(event, path, run.params_name)}>Download Parameters JSON</a>
    </div>
    <dl class="parameter-summary injection-summary" aria-label="Queue statistics">${statistics.map(([label, value]) =>
      html`<div><dt>${label}</dt><dd>${value.toLocaleString()}</dd></div>`)}
    </dl>
    <dl class="parameter-summary" aria-label="Run settings">${facts.map(([label, value]) =>
      html`<div><dt>${label}</dt><dd>${display(value)}</dd></div>`)}
    </dl>
    ${this.parameters ? html`<qg-parameters-json .value=${this.parameters}></qg-parameters-json>` : nothing}`
  }

  private content (): TemplateResult {
    if (this.tab === 'Valid combinations') return this.combinations()
    if (this.tab === 'Edit samples' && !this.replaying) {
      const suffixOptions = this.data.technology[this.selection.tech_area ?? '']?.suffixes ?? defaultSuffixes
      return html`${this.orderSelection?.modes.includes('Plate') ? html`<div class="result-bar">
          <label class="check-row"><input type="checkbox" .checked=${this.platesAsVials} @change=${(event: Event) => {
            this.setPlatesAsVials((event.currentTarget as HTMLInputElement).checked)
          }}>Run plate samples as vials</label>
        </div>` : nothing}
        <qg-sample-table .rows=${this.samples} .suffix=${this.suffix} .suffixOptions=${suffixOptions}
          .portal=${this.data.mode === 'portal'} @samples-change=${() => this.schedule()}
          @sample-suffix-change=${(event: CustomEvent<string>) => { this.suffix = event.detail; this.schedule() }}>
        </qg-sample-table>
        ${alert(this.runError)}`
    }
    const empty = this.data.mode === 'portal' ? 'Select an order and include at least one sample.'
      : 'Upload a sample table, choose an example, or open a saved run.'
    const status = this.building ? html`<p class="status" role="status">Generating the queue…</p>`
      : this.runError ? alert(this.runError) : html`<p class="status">${empty}</p>`
    if (this.tab === 'Visualizations') {
      return html`<qg-chart .runId=${this.run?.id ?? ''}></qg-chart>${this.run ? nothing : status}`
    }
    if (!this.run) return html`${status}`
    if (this.tab === 'Parameters') return this.parameterView(this.run)
    return this.preview(this.run)
  }

  protected override render (): TemplateResult {
    const data = this.data
    const availableTabs = this.replaying ? tabs.filter(tab => tab !== 'Edit samples' && tab !== 'Valid combinations') : tabs
    return html`<header class="masthead"><div class="brand"><strong>qg</strong><span>Queue Generator</span></div>
      <span class="session">${data.mode === 'portal' ? `${data.user} · ${data.instance}` : `Standalone · v${data.version}`}</span>
    </header>
    <main class="workspace">
      <section class="panel sources" aria-label="Sample input">
          <h2>${data.mode === 'portal' ? 'Orders and samples' : 'Input'}</h2>
          ${data.mode === 'portal' ? this.portalSource(data) : this.localSource(data)}
          ${this.sourceLoading ? html`<p class="status" role="status">Loading samples…</p>` : nothing}
          ${alert(this.sourceError)}
      </section>
      ${this.sidebar()}
      <section class="panel output" aria-label="Queue results">
          ${tabBar(availableTabs, this.tab, tab => {
            this.tab = tab
            if (tab === 'Parameters' && this.run && !this.parameters) void this.loadParameters(this.run)
            this.requestUpdate()
          })}
          <div class="view">${this.content()}
            ${alert(this.downloadError)}
            ${this.downloadError && this.run ? html`<button @click=${() => {
              if (this.replaying) void this.loadReplay()
              else this.schedule()
            }}>Build preview again</button>` : nothing}
          </div>
      </section>
    </main>`
  }
}

customElements.define('qg-queue', QueuePage)
