import { html, nothing } from 'lit'
import type { TemplateResult } from 'lit'
import type { Data, Layout } from 'plotly.js'

import { get, message } from './api.ts'
import { alert, PageElement, select } from './ui.ts'

interface Chart {
  figure?: { data: Data[], layout: Partial<Layout> }
  score?: number | null
  message?: string
}

export class QueueChart extends PageElement {
  static override properties = { runId: {attribute: false}, plotMessage: {state: true}, error: {state: true} }
  runId = ''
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
    if (changed.has('runId')) void this.draw()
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
      const chart = await get<Chart>(`api/queue/runs/${this.runId}/chart?kind=${plate ? 'plate' : 'timeline'}&color=${color}&cell=${this.cell}`)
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
        await this.plotly.react(canvas, chart.figure.data, chart.figure.layout, { responsive: true, displaylogo: false })
        if (revision === this.revision) canvas.dataset.rendered = plate ? 'plate' : 'queue'
      }
    } catch (error) {
      if (revision !== this.revision) return
      this.plotMessage = ''
      this.error = message(error)
    }
  }

  protected override render (): TemplateResult {
    const plate = this.kind === 'Plate layout'
    return html`<div class="filters">
      ${select('View', this.kind, ['Plate layout', 'Acquisition timeline'], value => { this.kind = value; this.refresh() })}
      ${plate
        ? select('Color by', this.plateColor, ['Sample type', 'Group'], value => { this.plateColor = value; this.refresh() })
        : select('Color by', this.timelineColor, ['Injection class', 'QC cadence'], value => { this.timelineColor = value; this.refresh() })}
      ${plate ? html`<label class="control">Well size
        <input type="range" min="14" max="52" step="2" .value=${String(this.cell)}
          @change=${(event: Event) => { this.cell = Number((event.currentTarget as HTMLInputElement).value); this.refresh() }}>
      </label>` : nothing}
    </div>
    ${this.plotMessage ? html`<p class="muted" role="status">${this.plotMessage}</p>` : this.runId && !this.error
      ? html`<p class="muted">Group ↔ ${plate ? 'plate' : 'queue'} position (η²) ·
        ${this.score === null ? 'N/A (no grouping variable)' : `${this.score.toFixed(2)} · 0 balanced, 1 separated`}</p>` : nothing}
    ${alert(this.error)}
    <div class="chart" ?hidden=${!this.runId || Boolean(this.plotMessage || this.error)}></div>`
  }
}

customElements.define('qg-chart', QueueChart)
