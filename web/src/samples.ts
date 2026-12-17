import { html } from 'lit'
import type { PropertyValues, TemplateResult } from 'lit'
import type { CellComponent, ColumnDefinition, Tabulator } from 'tabulator-tables'

import type { Row } from './api.ts'
import { checkboxColumn, gridColumn, gridKey } from './table.ts'
import { display, PageElement, select } from './ui.ts'

import type { Sample, SampleChange } from './sample-draft.ts'

const inclusionKey = '_qg_included'
const portalFields = new Set(['sample_name', 'grouping_var', 'sample_type'])

export class SampleTable extends PageElement {
  static override properties = {
    rows: {attribute: false}, suffix: {type: String}, suffixOptions: {attribute: false},
    portal: {type: Boolean}, editing: {state: true}
  }
  rows: Sample[] = []
  suffix = 'none'
  suffixOptions: readonly string[] = []
  portal = false
  private editing = false
  private records: Row[] = []
  private byKey = new Map<string, Sample>()
  private visibleKeys: string[] | null = null
  private columns: ColumnDefinition[] = []

  protected override willUpdate (changed: PropertyValues): void {
    if (!changed.size) return
    if (changed.has('editing')) this.visibleKeys = null
    const fields = ['sample_name', ...Object.keys(this.rows[0]?.values ?? {}).filter(key => key !== 'sample_name')]
    this.byKey = new Map(this.rows.map(row => [row.key, row]))
    const included = checkboxColumn(
      'Include', row => row[inclusionKey] === true,
      row => `Include ${display(row.sample_name)}`, (row, checked) => {
        const sample = this.byKey.get(String(row[gridKey]))
        if (!sample) return
        sample.included = checked
        this.changed([sample], 'included')
      }
    )
    if (this.columns.length && !changed.has('editing') && !changed.has('suffix') &&
        this.columns.slice(1).map(column => column.field).join() === fields.join()) {
      this.setRecords()
      return
    }
    this.columns = [
      this.editing ? { ...gridColumn('order'), editor: 'number', frozen: true } : included,
      ...fields.map(field => this.column(field))
    ]
    this.setRecords()
  }

  private setRecords (): void {
    const rows = this.editing ? this.rows.filter(sample => sample.included) : this.rows
    this.records = rows.map(sample => ({ ...sample.values, order: sample.position, [gridKey]: sample.key, [inclusionKey]: sample.included }))
  }

  private column (field: string): ColumnDefinition {
    const column = gridColumn(field)
    if (this.editing && (!this.portal || portalFields.has(field))) column.editor = 'input'
    if (field === 'sample_name' && this.suffix !== 'none') {
      column.formatter = cell => this.suffixedName(cell)
      column.tooltip = (_event, cell) => this.suffixedName(cell)
    }
    return column
  }

  private suffixedName (cell: CellComponent): HTMLElement {
    const label = document.createElement('span')
    label.textContent = `${display(cell.getValue())}_${this.suffix}`
    return label
  }

  private changed (rows: Sample[], field: string): void {
    const detail: SampleChange = {rows, field}
    this.dispatchEvent(new CustomEvent('samples-change', { bubbles: true, detail }))
    this.setRecords()
    this.requestUpdate()
  }

  private edit (cell: CellComponent): void {
    const sample = this.byKey.get(String(cell.getRow().getIndex()))
    if (!sample) return
    const column = cell.getField()
    const value = display(cell.getValue())
    if (column === 'order') sample.position = Number(value)
    else sample.values[column] = value === '' && column !== 'sample_name' ? null : value
    this.changed([sample], column)
  }

  protected override render (): TemplateResult {
    const filtered = this.visibleKeys?.map(key => this.byKey.get(key)).filter((row): row is Sample => !!row) ?? []
    return html`<div class="button-row sample-toolbar">
      <button aria-pressed=${!this.editing} @click=${() => { this.editing = false }}>Sample selection</button>
      <button aria-pressed=${this.editing} @click=${() => { this.editing = true }}>Sample editor</button>
      ${!this.editing && this.rows.length ? html`<label class="check-row">
        <input type="checkbox" .checked=${this.rows.every(row => row.included)}
          .indeterminate=${this.rows.some(row => row.included) && this.rows.some(row => !row.included)}
          @change=${(event: Event) => {
            const included = (event.currentTarget as HTMLInputElement).checked
            for (const row of this.rows) row.included = included
            this.changed(this.rows, 'included')
          }}>Include all samples
      </label>` : ''}
      ${!this.editing && filtered.length && filtered.length < this.rows.length ? html`
        <span class="muted">${filtered.length} filtered</span>
        <button @click=${() => {
          for (const row of filtered) row.included = true
          this.changed(filtered, 'included')
        }}>Include filtered samples</button>
        <button @click=${() => {
          for (const row of filtered) row.included = false
          this.changed(filtered, 'included')
        }}>Exclude filtered samples</button>` : ''}
      <span class="muted">${this.rows.filter(row => row.included).length} of ${this.rows.length} included</span>
      ${select('Append sample name suffix', this.suffix, this.suffixOptions, value => {
        this.dispatchEvent(new CustomEvent('sample-suffix-change', {detail: value}))
      })}
    </div>
    <qg-table .rows=${this.records} .columns=${this.columns} label=${this.editing ? 'Editable samples' : 'Sample selection'}
      @grid-ready=${(event: CustomEvent<Tabulator>) => {
        this.visibleKeys = event.detail.getRows('active').map(row => String(row.getIndex()))
        this.requestUpdate()
      }} @grid-filtered=${(event: CustomEvent<(number | string)[]>) => {
        this.visibleKeys = event.detail.map(String)
        this.requestUpdate()
      }}
      @grid-edit=${(event: CustomEvent<CellComponent>) => this.edit(event.detail)}></qg-table>
    ${this.editing ? html`<p class="grid-help muted">Click a cell to edit. Change Order to move an injection.</p>` : ''}`
  }
}

customElements.define('qg-sample-table', SampleTable)
