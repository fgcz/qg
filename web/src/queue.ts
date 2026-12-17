import { html, nothing } from 'lit'
import type { TemplateResult } from 'lit'
import { keyed } from 'lit/directives/keyed.js'
import { repeat } from 'lit/directives/repeat.js'
import { live } from 'lit/directives/live.js'
import { guard } from 'lit/directives/guard.js'

import { download, get, getText, message, post, RequestError, upload, url } from './api.ts'
import type {
  Combination, Example, LocalBootstrap, Mode, OrderSelection, Polarity, PortalBootstrap, QueueOptions, Row, Run
} from './api.ts'
import { cascade, choiceLabels, combinationKeys, matches, pathSegment } from './choices.ts'
import type { Choice, Selection } from './choices.ts'
import { PortalSampleDraft } from './sample-draft.ts'
import type { Sample, SampleChange } from './sample-draft.ts'
import './samples.ts'
import './chart.ts'
import { checkboxColumn, gridColumn, gridKey, gridPinOrder } from './table.ts'
import type { GridOptions } from './table.ts'
import { alert, display, PageElement, select, tabBar, textField } from './ui.ts'

type Bootstrap = LocalBootstrap | PortalBootstrap
type Placement = { on_plate: number, in_storage: number, loose: number, derived: number }
type SourceFile = { rows: Row[], mode: Mode, filename: string }
type UploadReceipt = { message: string, url: string | null }
type CompletedUpload = UploadReceipt & { runId: string, target: string, filename: string }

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
  private parametersId = ''
  private seed: number | undefined
  private exportedPaths = new Map<string, string>()
  private sourceCollapsed = false
  private mobileSettingsOpen = false
  private conversionCount = 0
  private qcError = ''
  private inspection: { field: string, value: string } | null = null
  private pendingCombo: Combination | null = null
  private viewEpoch = 0
  private visited = new Set([tabs[0]])
  private lastRun: Run | null = null
  private lastOrders: number[] = []
  private ordersError = ''
  private sourceFailure: 'selection' | 'samples' | '' = ''
  private expired = false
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
  private localMode: 'samples' | 'saved' = 'samples'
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
  private badVolumeInput = false
  private badFrequencyInput = false
  private randomization = 'no'
  private suffix = 'none'

  private sampleExample = ''
  private sampleFile: File | undefined
  private sourceName = ''
  private incompletePlate = false
  private paramsExample = ''
  private paramsFile: File | undefined

  private orders: Row[] = []
  private selectedOrders: number[] = []
  private orderFilter = ''
  private source = ''
  private orderSelection: OrderSelection | null = null
  private platesAsVials = false
  private generations: number[] = []
  private excludedGenerations = new Set<number>()
  private firstOrder: number | undefined
  private portalDraft = new PortalSampleDraft()
  private plates: number[] = []
  private placement: Placement | null = null
  private uploadTarget = ''
  private requireUploadChoice = false
  private uploaded: CompletedUpload[] = []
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
    this.parametersId = ''
    this.building = false
    this.qcPositions = []
    this.qcError = ''
    this.inspection = null
    this.requestUpdate()
  }

  private get volumeError (): string {
    const volume = Number(this.injVol)
    return this.badVolumeInput || (this.injVol && (!Number.isFinite(volume) || volume <= 0))
      ? 'Sample volume must be a positive finite number.' : ''
  }

  private get frequencyError (): string {
    return this.selection.qc_layout_name !== 'no_layout' && (
      this.badFrequencyInput || (this.qcFrequency && (!/^\+?\d+$/.test(this.qcFrequency) ||
        !Number.isSafeInteger(Number(this.qcFrequency)) || Number(this.qcFrequency) <= 0))
    ) ? 'QC frequency must be a positive whole number.' : ''
  }

  private targetFor (run: Run): string {
    if (run.container_ids.includes(Number(this.uploadTarget))) return this.uploadTarget
    return run.container_ids.length === 1 && !this.requireUploadChoice ? String(run.container_ids[0]) : ''
  }

  private schedule (): void {
    if (this.replaying) return
    this.invalidate()
    if (this.platesAsVials && this.portalDraft.conflicts.some(conflict => !conflict.choice)) {
      this.runError = 'Resolve the samples registered in multiple wells in Edit samples.'
      return
    }
    if (this.volumeError || this.frequencyError || !this.polarity.length) {
      if (this.samples.length) this.runError = 'Correct the highlighted queue settings to generate the queue.'
      return
    }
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
        method: this.method, randomization: this.randomization, seed: this.seed, inj_vol: this.injVol,
        qc_frequency: this.qcFrequency, start_tray: this.startTray, start_position: this.startPosition,
        level_concentrations: Object.fromEntries(Object.entries(this.concentrations)
          .filter(([, entry]) => entry.value !== '').map(([level, entry]) => [level, entry.value + entry.unit]))
      })
      if (revision !== this.runRevision) return
      this.setRun(run, revision)
    } catch (error) {
      if (revision !== this.runRevision) return
      this.runError = message(error)

    } finally {
      if (revision === this.runRevision) {
        this.building = false
        this.requestUpdate()
      }
    }
  }

  private setRun (run: Run, revision: number): void {
    this.run = run
    this.lastRun = run
    if (!this.replaying) this.seed = run.parameters.seed
    this.requestUpdate()
    if (this.visited.has('Parameters')) void this.loadParameters(run)
    void this.loadQcPositions(run, revision)
  }

  private async loadQcPositions (run: Run, revision = this.runRevision): Promise<void> {
    this.qcError = ''
    this.requestUpdate()
    try {
      const rows = await get<Row[]>(`api/queue/runs/${run.id}/qc-positions`)
      if (revision === this.runRevision) this.qcPositions = rows
    } catch {
      if (revision === this.runRevision) this.qcError = 'Could not load QC positions.'
    }
    this.requestUpdate()
  }

  private markExported (run: Run): void {
    for (const row of run.raw) {
      const path = display(row.data_path)
      if (path) this.exportedPaths.set(path, run.id)
    }
    this.requestUpdate()
  }

  private async loadParameters (run: Run): Promise<void> {
    try {
      const [json] = await Promise.all([
        getText(`api/queue/runs/${run.id}/parameters`), import('./parameters-json.ts')
      ])
      if (this.run?.id === run.id) {
        this.parameters = json
        this.parametersId = run.id
      }
    } catch (error) {
      if (this.run?.id === run.id) this.downloadError = message(error)
    }
    this.requestUpdate()
  }

  private download (event: Event, path: string, name: string): void {
    event.preventDefault()
    this.downloadError = ''
    this.requestUpdate()
    const run = this.run
    void download(path, name).then(() => {
      if (!this.replaying && run && path.endsWith('/download')) this.markExported(run)
    }).catch(error => {
      this.downloadError = message(error)
      this.requestUpdate()
    })
  }

  private resetDraftViews (): void {
    this.seed = undefined
    this.exportedPaths.clear()
    this.sourceCollapsed = false
    this.pendingCombo = null
    this.lastRun = null
    this.parameters = ''
    this.viewEpoch++
  }

  private showTab (tab: string): void {
    this.tab = tab
    this.visited.add(tab)
    if (tab === 'Parameters' && this.run && this.parametersId !== this.run.id) void this.loadParameters(this.run)
    this.requestUpdate()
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
    if (forceTechnologyDefaults || previous !== tech) {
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
    this.samples = rows.map((values, index) => ({ key: String(index), included: true, position: index + 1, values }))
    this.schedule()
  }

  private async loadLocalSamples (asVials = false): Promise<void> {
    const revision = ++this.sourceRevision
    this.resetDraftViews()
    this.sourceError = ''
    this.incompletePlate = false
    this.sourceName = ''
    this.samples = []
    this.modes = []
    this.sourceLoading = Boolean(this.sampleFile || this.sampleExample)
    this.reconcile()
    if (!this.sourceLoading) return
    try {
      const data = this.sampleFile
        ? await upload<SourceFile>(asVials ? 'api/samples/upload?as_vials=true' : 'api/samples/upload', this.sampleFile)
        : await get<SourceFile>(`api/samples/examples/${this.sampleExample}`)
      if (revision !== this.sourceRevision) return
      this.sourceName = data.filename
      this.modes = [data.mode]
      this.acceptRows(data.rows)
      this.reconcile()
    } catch (error) {
      if (revision === this.sourceRevision) {
        this.sourceError = message(error)
        this.incompletePlate = error instanceof RequestError && error.status === 422 && error.code === 'incomplete_plate'
      }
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
    this.showTab('Queue preview')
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
    this.ordersError = ''
    this.requestUpdate()
    try {
      const rows = refresh ? await post<Row[]>('api/orders/refresh', {}) : await get<Row[]>('api/orders')
      const launch = this.data.mode === 'portal' ? this.data.launch_order : null
      this.orders = launch && !rows.some(row => row['Container ID'] === launch['Container ID'])
        ? [launch, ...rows] : rows
    } catch (error) {
      this.expired = error instanceof RequestError && [401, 403].includes(error.status)
      this.ordersError = message(error)
    }
    this.requestUpdate()
  }

  private async loadOrderSelection (): Promise<void> {
    const revision = ++this.sourceRevision
    this.samplesRevision++
    this.sourceError = ''
    this.sourceFailure = ''
    this.expired = false
    if (!this.selectedOrders.some(id => this.lastOrders.includes(id))) {
      this.resetDraftViews()
      this.portalDraft = new PortalSampleDraft()
      this.excludedGenerations.clear()
    }
    this.lastOrders = [...this.selectedOrders]
    this.placement = null
    this.samples = []
    this.orderSelection = null
    if (!this.selectedOrders.includes(Number(this.uploadTarget)) && this.uploadTarget) {
      this.uploadTarget = ''
      this.requireUploadChoice = true
    }
    if (this.firstOrder !== this.selectedOrders[0]) this.plates = []
    this.firstOrder = this.selectedOrders[0]
    if (!this.selectedOrders.length) {
      this.platesAsVials = false
      this.requireUploadChoice = false
      this.portalDraft = new PortalSampleDraft()
      this.excludedGenerations.clear()
    }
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
      this.platesAsVials = this.platesAsVials && selection.modes.includes('Plate')
      this.modes = this.platesAsVials ? ['Vial'] : selection.modes
      this.generations = selection.generations.map(group => group.id).filter(id => !this.excludedGenerations.has(id))
      this.plates = this.plates.filter(id => selection.plates.includes(id))
      this.reconcile()
      if (this.selection.queue_type) await this.loadOrderSamples()
      else this.sourceLoading = false
    } catch (error) {
      if (revision === this.sourceRevision) {
        this.sourceLoading = false
        this.sourceFailure = 'selection'
        this.expired = error instanceof RequestError && [401, 403].includes(error.status)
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
    this.sourceFailure = ''
    this.expired = false
    this.sourceLoading = true
    this.samples = []
    this.schedule()
    try {
      const data = await post<{ rows: Row[], placement: Placement, plate_origins: Row[], vials_after_conversion: number }>('api/orders/samples', {
        selection_id: this.orderSelection?.id, queue_type: this.selection.queue_type,
        generations: this.generations, plate_ids: this.plates, plates_as_vials: this.platesAsVials
      })
      if (revision === this.samplesRevision) {
        this.conversionCount = data.vials_after_conversion
        this.placement = data.placement
        this.portalDraft.load(data.rows, data.plate_origins)
        this.samples = this.portalDraft.rows
        this.schedule()
      }
    } catch (error) {
      if (revision === this.samplesRevision) {
        this.sourceFailure = 'samples'
        this.expired = error instanceof RequestError && [401, 403].includes(error.status)
        this.sourceError = message(error)
        if (error instanceof RequestError && error.status === 404) this.sourceFailure = 'selection'
      }
    } finally {
      if (revision === this.samplesRevision) {
        this.sourceLoading = false
        this.requestUpdate()
      }
    }
  }

  private async uploadRun (run: Run): Promise<void> {
    const target = this.targetFor(run)
    if (!target || this.uploading || this.run?.id !== run.id) return
    this.uploading = true
    this.uploadError = ''
    this.requestUpdate()
    try {
      const receipt = await post<UploadReceipt>(`api/queue/runs/${run.id}/upload`, { container_id: Number(target) })
      this.uploaded = [...this.uploaded, {...receipt, target, runId: run.id, filename: run.filename}]
      this.markExported(run)
    } catch (error) {
      this.uploadError = `Order ${target} · ${message(error)}`
    } finally {
      this.uploading = false
      this.requestUpdate()
    }
  }

  private sidebar (): TemplateResult {
    if (this.replaying) return html`<aside class="settings panel">
      <h2>Reproducing a saved run</h2>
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
        ${this.polarity.length ? nothing : html`<small class="field-error" role="alert">Select at least one polarity.</small>`}
        ${polarities.filter(polarity => this.polarity.includes(polarity)).map(polarity =>
          select(`Method (${polarity})`, this.method[polarity], ['', ...(options?.methods[polarity] ?? [])],
            change(value => { this.method[polarity] = value }), {disabled: !options}))}
      </fieldset>
      <div class="settings-grid">
        ${select('Randomization', this.randomization, ['no', 'random', 'blocked', 'blocked_uniform'], change(value => { this.randomization = value }))}
        <div class="seed-control">
          <span class="muted">Seed · ${this.seed ?? 'Pending generation'}</span>
          <button ?disabled=${!this.samples.some(row => row.included)} @click=${() => {
            const previous = this.seed
            do { this.seed = crypto.getRandomValues(new Uint32Array(1))[0] } while (this.seed === previous)
            this.schedule()
          }}>Reshuffle</button>
        </div>
        ${this.randomization.startsWith('blocked') ? html`<small class="muted">
          Uses the Group column within each container.
          ${this.samples.some(sample => sample.included && !display(sample.values.grouping_var).trim())
            ? 'Some included samples have no group.' : ''}
        </small>` : nothing}
        ${textField('Date', this.date, change(value => { this.date = value }), {type: 'date'})}
        ${textField('User', this.user, change(value => { this.user = value }), {disabled: this.data.mode === 'portal' && !this.data.employee})}
        ${textField('Queue name', this.queueName, change(value => { this.queueName = value }), {placeholder: 'Automatic (seed)'})}
        ${filenameHint('User', this.user)}${filenameHint('Queue name', this.queueName)}
        <div>
          ${textField('Sample volume (µL)', this.injVol, (value, badInput) => {
            this.injVol = value; this.badVolumeInput = badInput; this.schedule()
          }, {type: 'number', step: 'any', error: this.volumeError})}
          ${!this.injVol && !this.badVolumeInput && options
            ? html`<small class="muted">Using configured volume · ${options.sample_volume} µL</small>` : nothing}
        </div>
        <div>
          ${textField('QC frequency', this.selection.qc_layout_name === 'no_layout' ? '' : this.qcFrequency,
            (value, badInput) => {
              this.qcFrequency = value; this.badFrequencyInput = badInput; this.schedule()
            }, {
              type: 'number', placeholder: this.selection.qc_layout_name === 'no_layout' ? 'QC is off' : String(options?.qc_frequency ?? ''),
              disabled: this.selection.qc_layout_name === 'no_layout', error: this.frequencyError
            })}
        </div>
      </div>
      ${Object.keys(this.concentrations).length && options ? html`<fieldset><legend>Standard concentrations</legend>
        ${Object.entries(this.concentrations).map(([level, concentration]) => html`<div class="settings-grid">
          ${textField(`Level ${level}`, concentration.value, change(value => { concentration.value = value }), {type: 'number'})}
          ${select(`Unit for level ${level}`, concentration.unit, units, change(unit => { concentration.unit = unit }))}
        </div>`)}
      </fieldset>` : nothing}
      ${this.run?.raw.some(row => {
        const exported = this.exportedPaths.get(display(row.data_path))
        return exported && exported !== this.run?.id
      }) ? html`<p class="notice">This queue reuses a previously exported data path. Change the queue name before exporting if it is a new acquisition.</p>` : nothing}
      ${positionRows.length || this.qcError ? html`<details ?open=${!!this.qcError}><summary>QC positions</summary>
        ${this.qcError ? html`${alert(this.qcError)}<button @click=${() => {
          if (this.run) void this.loadQcPositions(this.run)
        }}>Retry QC positions</button>` : nothing}
        ${positionRows.length ? html`<qg-table .rows=${positionRows}
          .columns=${guard([Object.keys(positionRows[0]).join()], () =>
            Object.keys(positionRows[0]).map(field => ({...gridColumn(field), frozen: field === 'visits'})))}
          label="QC positions"></qg-table>` : nothing}
      </details>` : nothing}
      ${alert(this.optionError)}
    </aside>`
  }

  private examples (
    label: string, entries: Example[], id: string, set: (value: string) => void
  ): TemplateResult {
    return html`<label class="control">${label}<select @change=${(event: Event) => set((event.currentTarget as HTMLSelectElement).value)}>
      <option value="" .selected=${live(!id)}>Choose an example</option>
      ${entries.map(entry => html`<option value=${entry.id} .selected=${live(entry.id === id)}>${entry.label}</option>`)}
    </select></label>`
  }

  private switchLocalMode (mode: 'samples' | 'saved'): void {
    if (mode === this.localMode) return
    this.localMode = mode
    if (mode === 'samples') {
      this.paramsFile = undefined
      this.paramsExample = ''
      void this.loadReplay()
    } else {
      this.replaying = true
      this.invalidate()
      this.showTab('Queue preview')
    }
    this.requestUpdate()
  }

  private localSource (data: LocalBootstrap): TemplateResult {
    const example = data.sample_examples.find(entry => entry.id === this.sampleExample)
    const saved = this.localMode === 'saved'
    return html`<div class="button-row source-modes">
      <button aria-pressed=${!saved} @click=${() => this.switchLocalMode('samples')}>Sample table</button>
      <button aria-pressed=${saved} @click=${() => this.switchLocalMode('saved')}>Saved run</button>
    </div>
    ${saved ? html`<label class="control">${this.paramsFile || this.paramsExample ? 'Replace saved run' : 'Upload Parameters JSON'}
      <input type="file" accept=".json" @change=${(event: Event) => {
        const file = selectedFile(event)
        if (!file) return
        this.paramsExample = ''
        this.paramsFile = file
        void this.loadReplay()
      }}>
    </label>
    ${this.examples('Bundled saved runs', data.params_examples, this.paramsExample, value => {
      this.paramsExample = value
      this.paramsFile = undefined
      const input = this.querySelector<HTMLInputElement>('.sources input[type="file"]')
      if (input) input.value = ''
      if (value) void this.loadReplay()
      else { this.invalidate(); this.replayName = ''; this.requestUpdate() }
    })}
    ${this.replayName ? html`<p class="source-name">Replaying ${this.replayName}</p>` : nothing}
    <button @click=${() => this.switchLocalMode('samples')}>Exit replay</button>`
    : html`<label class="control">${this.sampleFile || this.sampleExample ? 'Replace sample table' : 'Upload CSV or XLSX'}
      <input type="file" accept=".csv,.xlsx,.xls" @change=${(event: Event) => {
        const file = selectedFile(event)
        if (!file) return
        this.sampleExample = ''
        this.sampleFile = file
        void this.loadLocalSamples()
      }}>
    </label>
    ${this.incompletePlate && this.sampleFile
      ? html`${alert(this.sourceError)}<button @click=${() => { void this.loadLocalSamples(true) }}>Use as vials</button>` : nothing}
    ${this.examples('Bundled sample tables', data.sample_examples, this.sampleExample, value => {
      this.sampleExample = value
      this.sampleFile = undefined
      const input = this.querySelector<HTMLInputElement>('.sources input[type="file"]')
      if (input) input.value = ''
      void this.loadLocalSamples()
    })}
    ${example ? html`<p class="muted">${example.description}</p>
      <div class="button-row">
        <a href=${url(`api/samples/examples/${example.id}?download=true`)}>Download example table</a>
        <button @click=${() => {
          this.requested = {...example.recommended_settings}
          this.reconcile(true)
        }}>Use recommended settings</button>
      </div>` : nothing}
    ${this.sourceName ? html`<p class="source-name">${this.sourceName} · ${this.samples.length} samples</p>`
      : this.sampleFile ? html`<p class="source-name">${this.sampleFile.name}</p>` : nothing}`}
    `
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
    rows.sort((a, b) => Number(a[gridPinOrder] ?? Infinity) - Number(b[gridPinOrder] ?? Infinity))
    return html`<qg-table class="orders-grid" label="Orders and projects" .rows=${rows}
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
        frozenRows: row => typeof row.getData()[gridPinOrder] === 'number'
      } satisfies GridOptions}></qg-table>`
  }

  private orderBrowser (data: PortalBootstrap): TemplateResult {
    return html`<div class="filters">
      ${textField('Find an order or project', this.orderFilter, value => { this.orderFilter = value; this.requestUpdate() })}
      <button @click=${() => { void this.loadOrders(true) }}>Refresh projects</button>
      ${this.selectedOrders.length ? html`<span>Selected · ${this.selectedOrders.join(', ')}</span>
        <button @click=${() => { this.selectedOrders = []; void this.loadOrderSelection() }}>Clear selection</button>` : nothing}
    </div>
    ${this.ordersError ? html`${alert(this.expired ? 'Access expired. Reopen Queue Generator from B-Fabric.' : 'Could not load orders.')}
      ${this.expired ? nothing : html`<button @click=${() => { void this.loadOrders(true) }}>Retry refreshing orders</button>`}` : nothing}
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
              if ((event.currentTarget as HTMLInputElement).checked) {
                this.excludedGenerations.delete(group.id)
                this.generations = [...this.generations, group.id]
              } else {
                this.excludedGenerations.add(group.id)
                this.generations = this.generations.filter(value => value !== group.id)
              }
              void this.loadOrderSamples()
            }}>${group.label}</label>`)}</div></fieldset>` : nothing}
        ${selection?.plates.length && this.selection.queue_type === 'Plate' ? html`<fieldset><legend>Plates · order ${this.selectedOrders[0]}</legend>
          <div class="check-row">${selection.plates.map(plate => html`<label>
            <input type="checkbox" .checked=${this.plates.includes(plate)} @change=${(event: Event) => {
              this.plates = (event.currentTarget as HTMLInputElement).checked ? [...this.plates, plate]
                : this.plates.filter(value => value !== plate)
              void this.loadOrderSamples()
            }}>${plate}</label>`)}</div>
          <button ?disabled=${!this.plates.length} @click=${() => { this.plates = []; void this.loadOrderSamples() }}>All plates</button>
        </fieldset>` : nothing}
      </div>
      ${this.modes.length > 1 ? html`<p class="notice">This selection contains injection-plate samples and storage-box or loose samples.</p>` : nothing}
      ${placement ? html`<p class="muted">${counts ? `${counts} · ` : ''}${placement.on_plate} on injection plates · ${placement.in_storage} in storage boxes ·
        ${placement.loose} loose${placement.derived ? ` · ${placement.derived} derived` : ''}</p>` : nothing}
      ${selection?.fallback_ids.length ? html`<p class="notice">No order items for ${selection.fallback_ids.join(', ')}.
        Showing all container samples.</p>` : nothing}
      ${selection && !this.sourceLoading && !this.sourceError && !this.samples.length && !this.portalDraft.conflicts.length
        ? data.employee ? html`<p class="notice" role="status">No samples found for this selection.</p>`
          : alert('No samples found in the launch container for this selection.')
        : nothing}`
  }

  private preview (run: Run): TemplateResult {
    const rows = (this.formatted ? run.formatted : run.raw).map((row, index) => ({...row, [gridKey]: index + 1} as Row))
    const fields = Object.keys(rows[0] ?? {}).filter(field => field !== gridKey)
    const columns = guard([fields.join()], () => fields.map(field => {
      const base = gridColumn(field)
      if (field === 'run_number' || field === 'sample_name') return {...base, frozen: true}
      if (/(path|method)/i.test(field)) return {...base, formatter: (cell: import('tabulator-tables').CellComponent) => {
        const button = document.createElement('button')
        const value = display(cell.getValue())
        button.type = 'button'
        button.className = 'full-value'
        button.textContent = value
        button.title = value
        button.setAttribute('aria-label', `View full ${base.title}`)
        button.disabled = !value
        button.onclick = () => {
          this.inspection = { field: base.title, value }
          this.requestUpdate()
          void this.updateComplete.then(() => this.querySelector<HTMLElement>('.full-value-panel')?.focus())
        }
        return button
      }}
      return base
    }))
    const target = this.targetFor(run)
    const receipts = this.uploaded.filter(receipt => receipt.runId === run.id)
    const alreadyUploaded = receipts.some(receipt => receipt.target === target)
    return html`<div class="result-bar">
      <div class="button-row">
        <p class="muted">${run.filename}</p>
        <label class="check-row"><input type="checkbox" .checked=${this.formatted} @change=${(event: Event) => {
          this.formatted = (event.currentTarget as HTMLInputElement).checked
          this.requestUpdate()
        }}>Formatted preview</label>
      </div>
      <div class="button-row">
        ${this.data.mode === 'portal' ? html`
          ${select('Upload target', target, run.container_ids.map(String), value => {
            this.uploadTarget = value; this.requireUploadChoice = true; this.requestUpdate()
          }, {disabled: this.uploading, empty: 'Choose an order'})}
          <button class="primary" ?disabled=${this.uploading || !target || alreadyUploaded}
            @click=${() => { void this.uploadRun(run) }}>
            ${this.uploading ? 'Uploading…' : target ? `Upload to order ${target}` : 'Choose an upload target'}
          </button>` : nothing}
        ${this.data.mode === 'local' || receipts.length
          ? html`<a class="button primary" href=${url(`api/queue/runs/${run.id}/download`)}
              @click=${(event: Event) => this.download(event, `api/queue/runs/${run.id}/download`, run.filename)}>Download queue file</a>`
          : html`<button disabled title="Upload this run before downloading">Download queue file</button>`}
      </div>
    </div>
    ${receipts.map(receipt => this.receiptView(receipt, false))}
    ${this.runStatistics(run, true)}
    ${this.inspection ? html`<div class="full-value-panel notice" tabindex="-1">
      <strong>${this.inspection.field}</strong><pre>${this.inspection.value}</pre>
      <button @click=${() => { this.inspection = null; this.requestUpdate() }}>Close full value</button>
    </div>` : nothing}
    ${this.formatted ? nothing : html`<small class="muted">Injection number is the acquisition order. Sorting the preview leaves the export order unchanged.</small>`}
    <qg-table .rows=${rows} .columns=${columns} label=${this.formatted ? 'Formatted queue' : 'Raw queue'}></qg-table>`
  }

  private receiptView (receipt: CompletedUpload, previous: boolean): TemplateResult {
    return html`<p class="notice success" role=${previous ? nothing : 'status'}>
      ${previous ? `Previous run · ${receipt.filename} · ` : ''}Order ${receipt.target} · ${receipt.message}
      ${receipt.url ? html`<a href=${receipt.url} target="_blank" rel="noopener">Open workunit</a>` : nothing}</p>`
  }

  private compatible (combo: Combination): boolean {
    return (!this.modes.length || this.modes.includes(combo.queue_type)) &&
      (!this.platesAsVials || combo.queue_type === 'Vial')
  }

  private combinations (): TemplateResult {
    const rows = this.data.combinations.map((row, index) => {
      const {default_pattern: _default, ...values} = row
      return {Match: matches(row, this.selection) ? '✓' : '', ...values, [gridKey]: index}
    }).sort((left, right) => right.Match.localeCompare(left.Match))
    const combo = this.pendingCombo
    const changes = combo ? combinationKeys.filter(key => this.selection[key] !== combo[key]) : []
    const columns = guard([this.data.combinations], () => [
      {
        title: 'Apply', width: 82, headerSort: false, frozen: true,
        formatter: (cell: import('tabulator-tables').CellComponent) => {
          const row = this.data.combinations[Number(cell.getRow().getIndex())]
          const button = document.createElement('button')
          button.type = 'button'
          button.className = 'grid-action'
          button.textContent = 'Apply'
          button.setAttribute('aria-label', `Apply ${row.tech_area} ${row.instrument} ${row.sampler} ${row.queue_type} ${row.plate_layout} ${row.qc_layout_name} ${row.pattern_name}`)
          button.disabled = !this.compatible(row)
          if (button.disabled) button.title = 'Incompatible with the loaded sample mode'
          button.onclick = () => { this.pendingCombo = row; this.requestUpdate() }
          return button
        }
      },
      ...Object.keys(rows[0] ?? {}).filter(field => field !== gridKey).map(gridColumn)
    ])
    return html`<p class="muted">${rows.filter(row => row.Match).length} of ${rows.length} match the current settings.
      Apply is available for combinations compatible with the loaded sample mode.</p>
      ${combo ? html`<div class="notice">
        <strong>Apply combination</strong>
        ${changes.length ? html`<ul>${changes.map(key => html`<li>${choiceLabels[key]} · ${this.selection[key]} → ${combo[key]}</li>`)}</ul>`
          : html`<p>These settings are already applied.</p>`}
        <button ?disabled=${!changes.length || !this.compatible(combo)} @click=${() => {
          const previousMode = this.selection.queue_type
          this.requested = Object.fromEntries(combinationKeys.map(key => [key, combo[key]]))
          this.pendingCombo = null
          this.reconcile()
          if (this.orderSelection && this.selection.queue_type !== previousMode) void this.loadOrderSamples()
        }}>Apply settings</button>
        <button @click=${() => { this.pendingCombo = null; this.requestUpdate() }}>Cancel</button>
      </div>` : nothing}
      <qg-table .rows=${rows} .columns=${columns} label="Valid combinations"></qg-table>`
  }

  private runStatistics (run: Run, compact = false): TemplateResult {
    const counts = new Map<string, number>()
    const samples = new Set<string>()
    for (const row of run.raw) {
      const category = row.slot_kind === 'user' ? 'user' : display(row.sample_type)
      if (row.slot_kind === 'user') samples.add(JSON.stringify([row.container_id, row.sample_id]))
      counts.set(category, (counts.get(category) ?? 0) + 1)
    }
    const sampleInjections = counts.get('user') ?? 0
    const qc = counts.get('QC') ?? 0
    const blanks = counts.get('Blank') ?? 0
    const standards = counts.get('Std Bracket') ?? 0
    const other = run.raw.length - sampleInjections - qc - blanks - standards
    const statistics = [
      ['Total injections', run.raw.length], ['Samples', samples.size],
      ...(sampleInjections === samples.size ? [] : [['Sample injections', sampleInjections]]),
      ['QC injections', qc], ['Blank injections', blanks], ['Standard injections', standards],
      ...(other ? [['Other injections', other]] : [])
    ]
    return html`<dl class=${compact ? 'compact-summary' : 'parameter-summary injection-summary'} aria-label="Queue statistics">
      ${statistics.map(([label, value]) => html`<div><dt>${label}</dt><dd>${value.toLocaleString()}</dd></div>`)}
    </dl>`
  }

  private parameterView (run: Run): TemplateResult {
    const params = run.parameters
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
    ${this.runStatistics(run)}
    <dl class="parameter-summary" aria-label="Run settings">${facts.map(([label, value]) =>
      html`<div><dt>${label}</dt><dd>${display(value)}</dd></div>`)}
    </dl>
    ${this.parameters ? html`<div ?hidden=${this.parametersId !== run.id}>
      <qg-parameters-json .value=${this.parameters}></qg-parameters-json>
    </div>` : nothing}
    ${this.run?.id === run.id && this.parametersId !== run.id && !this.downloadError
      ? html`<p class="status" role="status">Loading Parameters JSON…</p>` : nothing}`
  }

  private content (tab: string): TemplateResult {
    if (tab === 'Valid combinations') return this.combinations()
    if (tab === 'Edit samples') {
      const suffixOptions = this.data.technology[this.selection.tech_area ?? '']?.suffixes ?? defaultSuffixes
      return html`${this.orderSelection?.modes.includes('Plate') ? html`<div class="result-bar">
          <label class="check-row"><input type="checkbox" .checked=${this.platesAsVials} @change=${(event: Event) => {
            this.setPlatesAsVials((event.currentTarget as HTMLInputElement).checked)
          }}>Run plate samples as vials</label>
          ${this.placement ? html`<small class="muted">${this.samples.length} available · ${this.samples.filter(row => row.included).length} included
            ${this.platesAsVials ? '' : ` · ${this.conversionCount} available in conversion mode`}</small>` : nothing}
        </div>` : nothing}
        ${this.platesAsVials && this.portalDraft.conflicts.length ? html`<fieldset>
          <legend>Samples registered in multiple wells</legend>
          <p>Select the original well to use for each vial, or exclude the sample.</p>
          ${this.portalDraft.conflicts.map(conflict =>
            select(conflict.name, conflict.choice, [...conflict.labels, 'Exclude sample'], choice => {
              this.portalDraft.choose(conflict.key, choice)
              this.samples = this.portalDraft.rows
              this.schedule()
            }, {empty: 'Choose a well'}))}
        </fieldset>` : nothing}
        <qg-sample-table .rows=${this.samples} .suffix=${this.suffix} .suffixOptions=${suffixOptions}
          .portal=${this.data.mode === 'portal'} @samples-change=${(event: CustomEvent<SampleChange>) => {
            if (this.data.mode === 'portal') this.portalDraft.record(event.detail)
            this.schedule()
          }}
          @sample-suffix-change=${(event: CustomEvent<string>) => { this.suffix = event.detail; this.schedule() }}>
        </qg-sample-table>
        ${alert(this.runError)}`
    }
    const empty = this.replaying ? 'Choose a saved run or upload Parameters JSON.'
      : this.data.mode === 'portal' ? 'Select an order and include at least one sample.'
        : 'Upload a sample table, choose an example, or open a saved run.'
    const excluded = this.samples.length && !this.samples.some(row => row.included)
    const status = this.building || this.sourceLoading ? html`<p class="status" role="status">${this.sourceLoading ? 'Loading samples…' : 'Generating the queue…'}</p>`
      : this.runError ? html`${alert(this.runError)}
        ${/Not enough (trays|positions)/i.test(this.runError) ? html`<button @click=${() => {
          this.showTab('Edit samples')
          this.querySelector<HTMLElement>('.sources')?.scrollIntoView({ block: 'start' })
        }}>Choose fewer plates</button>` : nothing}`
      : this.sourceError || this.ordersError ? nothing
        : excluded ? html`<p class="status">0 of ${this.samples.length} included
          <button @click=${() => this.showTab('Edit samples')}>Edit selection</button></p>`
          : this.orderSelection ? nothing : html`<p class="status">${empty}</p>`
    if (tab === 'Visualizations') {
      return html`<qg-chart .rows=${this.run?.raw ?? []} .active=${tab === this.tab} .runId=${this.run?.id ?? ''}></qg-chart>${this.run ? nothing : status}`
    }
    const run = this.run ?? this.lastRun
    return html`<div ?hidden=${!this.run}>${run ? tab === 'Parameters' ? this.parameterView(run) : this.preview(run) : nothing}</div>
      ${this.run ? nothing : status}`
  }

  protected override render (): TemplateResult {
    const data = this.data
    const availableTabs = this.replaying ? tabs.filter(tab => tab !== 'Edit samples' && tab !== 'Valid combinations') : tabs
    return html`<header class="masthead"><div class="brand"><strong>qg</strong><span>Queue Generator</span></div>
      <span class="session">${data.mode === 'portal' ? `${data.user} · ${data.instance}` : `Standalone · v${data.version}`}</span>
    </header>
    <main class="workspace">
      <section class="panel sources" aria-label="Sample input">
          <div class="result-bar source-header">
            ${this.sourceCollapsed ? html`<strong>${data.mode === 'portal'
              ? `${this.selectedOrders.length} ${this.selectedOrders.length === 1 ? 'order' : 'orders'} · ${this.samples.filter(row => row.included).length} included`
              : this.localMode === 'saved' ? this.replayName : `${this.sourceName} · ${this.samples.filter(row => row.included).length} included`}</strong>`
              : html`<h2>${data.mode === 'portal' ? 'Orders and samples' : 'Input'}</h2>`}
            <div class="button-row">
              ${this.samples.length || (this.replaying && this.run) ? html`<button @click=${() => {
                this.sourceCollapsed = !this.sourceCollapsed; this.requestUpdate()
              }}>${this.sourceCollapsed ? data.mode === 'portal' ? 'Edit orders' : 'Edit input' : 'Collapse input'}</button>` : nothing}
              <a href="#queue-results" @click=${(event: Event) => {
                event.preventDefault()
                const section = this.querySelector<HTMLElement>('#queue-results')
                section?.focus({preventScroll: true})
                section?.scrollIntoView({block: 'start'})
              }}>Jump to results</a>
            </div>
          </div>
          <div ?hidden=${this.sourceCollapsed}>${data.mode === 'portal' ? this.portalSource(data) : this.localSource(data)}</div>
          ${this.sourceLoading ? html`<p class="status" role="status">Loading samples…</p>` : nothing}
          ${this.incompletePlate ? nothing : this.sourceFailure ? html`
            ${alert(this.expired ? 'Access expired or was denied. Reopen Queue Generator from B-Fabric.'
              : this.sourceFailure === 'samples' ? 'Could not load samples for the selected orders.' : 'Could not load the selected orders.')}
            ${this.expired ? nothing : html`<button @click=${() => {
              if (this.sourceFailure === 'samples') void this.loadOrderSamples()
              else void this.loadOrderSelection()
            }}>${this.sourceFailure === 'samples' ? 'Retry loading samples' : 'Retry selection'}</button>`}`
            : alert(this.sourceError)}
      </section>
      <div class="settings-container ${this.mobileSettingsOpen ? 'settings-open' : ''}">
        <button class="toggle-settings" aria-expanded=${this.mobileSettingsOpen} @click=${() => {
          this.mobileSettingsOpen = !this.mobileSettingsOpen; this.requestUpdate()
        }}>${this.mobileSettingsOpen ? 'Hide queue settings' : 'Show queue settings'}</button>
        ${this.sidebar()}
      </div>
      <section id="queue-results" tabindex="-1" class="panel output" aria-label="Queue results">
          ${tabBar(availableTabs, this.tab, tab => this.showTab(tab))}
          <div class="view">
            ${keyed(this.viewEpoch, repeat(tabs.filter(tab => this.visited.has(tab)), tab => tab,
              tab => html`<div ?hidden=${tab !== this.tab}>${this.content(tab)}</div>`))}
            ${this.tab === 'Queue preview' ? this.uploaded.filter(receipt => receipt.runId !== this.run?.id)
              .map(receipt => this.receiptView(receipt, true)) : nothing}
            ${alert(this.uploadError)}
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
