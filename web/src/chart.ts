import { html, nothing } from 'lit'
import type { TemplateResult } from 'lit'
import type { Data, Layout, PlotlyHTMLElement, PlotMouseEvent } from 'plotly.js'

import { get, message } from './api.ts'
import type { Row } from './api.ts'
import { gridColumn, gridKey } from './table.ts'
import { alert, display, PageElement, select } from './ui.ts'

interface Chart {
  figure?: { data: Data[], layout: Partial<Layout> }
  score?: number | null
  message?: string
}

export class QueueChart extends PageElement {
  static override properties = { runId: {attribute: false}, rows: {attribute: false}, active: {type: Boolean}, plotMessage: {state: true}, error: {state: true} }
  runId = ''
  rows: Row[] = []
  private tray = ''
  private selectedWell: [string, string] | undefined
  private selectedInjection: number | undefined
  active = true
  private kind = 'Plate layout'
  private plateColor = 'Sample type'
  private timelineColor = 'Injection class'
  private cell = 30
  private revision = 0
  private score: number | null = null
  private plotMessage = ''
  private error = ''
  private plotly: typeof import('plotly.js-dist-min').default | undefined

  protected override updated (changed: Map<string, unknown>): void {
    if (changed.has('runId')) {
      this.selectedWell = undefined
      this.selectedInjection = undefined
    }
    if (changed.has('active') && !this.active) this.revision++
    if (this.active && (changed.has('runId') || changed.has('active'))) void this.draw()
  }

  override disconnectedCallback (): void {
    this.revision++
    const canvas = this.querySelector<HTMLDivElement>('.chart')
    if (canvas && this.plotly) this.plotly.purge(canvas)
    super.disconnectedCallback()
  }

  private refresh (): void {
    this.requestUpdate()
    void this.draw()
  }

  private async draw (): Promise<void> {
    const revision = ++this.revision
    const plate = this.kind === 'Plate layout'
    const color = plate ? (this.plateColor === 'Group' ? 'group' : 'type')
      : (this.timelineColor === 'QC cadence' ? 'qc' : 'group')
    this.error = ''
    this.plotMessage = this.runId ? 'Loading chart…' : ''
    const canvas = this.querySelector<HTMLDivElement>('.chart')
    if (canvas) delete canvas.dataset.rendered
    this.score = null
    if (!this.runId) {
      if (canvas && this.plotly) this.plotly.purge(canvas)
      return
    }
    try {
      const chart = await get<Chart>(`api/queue/runs/${this.runId}/chart?kind=${plate ? 'plate' : 'timeline'}&color=${color}&cell=${this.cell}&tray=${encodeURIComponent(this.tray)}`)
      if (revision !== this.revision) return
      this.plotMessage = chart.message ?? ''
      this.score = chart.score ?? null
      this.requestUpdate()
      await this.updateComplete
      const canvas = this.querySelector<HTMLDivElement>('.chart')
      if (!canvas) return
      if (!chart.figure) {
        this.plotly?.purge(canvas)
        return
      }
      this.plotly ??= (await import('plotly.js-dist-min')).default
      if (revision === this.revision) {
        const layout = {...chart.figure.layout, autosize: true}
        delete layout.width
        if (plate) {
          layout.margin = {...layout.margin, r: 20, b: (layout.margin?.b ?? 40) + 100}
          layout.height = (layout.height ?? 320) + 100
          layout.legend = {...layout.legend, orientation: 'h', x: 0, xanchor: 'left', y: -0.1, yanchor: 'top'}
        }
        const plot = await this.plotly.react(canvas, chart.figure.data, layout, { responsive: true, displaylogo: false })
        if (revision === this.revision) {
          canvas.dataset.rendered = plate ? 'plate' : 'queue'
          this.linkInjections(plot, plate)
        }
      }
    } catch (error) {
      if (revision !== this.revision) return
      this.plotMessage = ''
      this.error = message(error)
    }
  }

  private linkInjections (plot: PlotlyHTMLElement, plate: boolean): void {
    plot.removeAllListeners('plotly_click')
    plot.on('plotly_click', (event: PlotMouseEvent) => {
      const point = event.points[0]
      if (!point) return
      const well = point.customdata
      if (plate) {
        if (!Array.isArray(well) || well.length !== 2) return
        this.selectedWell = [String(well[0]), String(well[1])]
      } else {
        this.selectedInjection = Number(point.x)
      }
      const details = this.querySelector<HTMLDetailsElement>('.chart-rows')
      if (details) details.open = true
      this.requestUpdate()
    })
  }

  private injectionRows (plate: boolean): TemplateResult {
    const well = plate ? this.selectedWell : undefined
    const injection = !plate ? this.selectedInjection : undefined
    const rows = this.rows.filter(row => {
      if (well) return display(row.tray) === well[0] && row.grid_position === well[1]
      if (injection !== undefined) return row.run_number === injection
      return !plate || !this.tray || this.tray === display(row.tray)
    }).map(row => ({...row, [gridKey]: row.run_number}))
    return html`<details class="chart-rows">
      <summary>Injection table${well ? ` · ${well.join(':')}` : injection != null ? ` · Injection ${injection}` : ''}</summary>
      ${well || injection != null ? html`<button @click=${() => {
        this.selectedWell = undefined; this.selectedInjection = undefined; this.requestUpdate()
      }}>Show all injections</button>` : nothing}
      <qg-table label="Chart injections" .rows=${rows} .columns=${[
        'run_number', 'sample_name', 'polarity', 'tray', 'grid_position', 'container_id'
      ].map(gridColumn)}></qg-table>
    </details>`
  }

  protected override render (): TemplateResult {
    const plate = this.kind === 'Plate layout'
    const trays = [...new Set(this.rows.filter(row => row.row && row.col).map(row => display(row.tray)))]
    if (this.tray && !trays.includes(this.tray) && trays.length) this.tray = ''
    return html`<div class="filters">
      ${select('View', this.kind, ['Plate layout', 'Acquisition timeline'], value => { this.kind = value; this.refresh() })}
      ${plate
        ? select('Color by', this.plateColor, ['Sample type', 'Group'], value => { this.plateColor = value; this.refresh() })
        : select('Color by', this.timelineColor, ['Injection class', 'QC cadence'], value => { this.timelineColor = value; this.refresh() })}
      ${plate && trays.length > 1 ? select('Focus tray', this.tray, trays, tray => {
      this.tray = tray; this.selectedWell = undefined; this.refresh()
    }, {empty: 'All trays'}) : nothing}
    ${plate ? html`<label class="control">Well size
        <input type="range" min="14" max="52" step="2" .value=${String(this.cell)}
          @change=${(event: Event) => { this.cell = Number((event.currentTarget as HTMLInputElement).value); this.refresh() }}>
      </label>` : nothing}
    </div>
    ${this.plotMessage ? html`<p class="muted" role="status">${this.plotMessage}</p>` : this.runId && !this.error
      ? html`<p class="muted">Group ↔ ${plate ? 'plate' : 'queue'} position (η²) ·
        ${this.score === null ? 'N/A (no grouping variable)' : `${this.score.toFixed(2)} · 0 balanced, 1 separated`}</p>` : nothing}
    ${alert(this.error)}
    <div class="chart" ?hidden=${!this.runId || Boolean(this.plotMessage || this.error)}></div>
    ${this.runId && this.rows.length ? this.injectionRows(plate) : nothing}`
  }
}

customElements.define('qg-chart', QueueChart)
