import { html } from 'lit'
import type { PropertyValues, TemplateResult } from 'lit'
import type { CellComponent, ColumnDefinition } from 'tabulator-tables'

import type { Row } from './api.ts'
import { checkboxColumn, gridColumn, gridKey } from './table.ts'
import { display, PageElement, select } from './ui.ts'

export interface Sample {
  key: number
  included: boolean
  position: number
  values: Row
}

const protectedFields = new Set(['sample_id', 'container_id', 'plate_id', 'grid_position'])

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
  private columns: ColumnDefinition[] = []

  protected override willUpdate (changed: PropertyValues<this>): void {
    if (!changed.size) return
    const fields = ['sample_name', ...Object.keys(this.rows[0]?.values ?? {}).filter(key => key !== 'sample_name')]
    const included = checkboxColumn(
      'Include', row => this.rows[Number(row[gridKey])].included,
      row => `Include ${display(row.sample_name)}`, (row, checked) => {
        this.rows[Number(row[gridKey])].included = checked
        this.changed()
      }
    )
    this.columns = [
      this.editing ? { ...gridColumn('order'), editor: 'number', frozen: true } : included,
      ...fields.map(field => this.column(field))
    ]
    this.setRecords()
  }

  private setRecords (): void {
    const rows = this.editing ? this.rows.filter(sample => sample.included) : this.rows
    this.records = rows.map(sample => ({ ...sample.values, order: sample.position, [gridKey]: sample.key }))
  }

  private column (field: string): ColumnDefinition {
    const column = gridColumn(field)
    if (this.editing && !(this.portal && protectedFields.has(field))) column.editor = 'input'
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

  private changed (): void {
    this.dispatchEvent(new CustomEvent('samples-change', { bubbles: true }))
    this.requestUpdate()
  }

  private edit (cell: CellComponent): void {
    const sample = this.rows[Number(cell.getRow().getIndex())]
    const column = cell.getField()
    const value = display(cell.getValue())
    if (column === 'order') sample.position = Number(value)
    else sample.values[column] = value === '' && column !== 'sample_name' ? null : value
    this.changed()
  }

  protected override render (): TemplateResult {
    return html`<div class="button-row sample-toolbar">
      <button aria-pressed=${!this.editing} @click=${() => { this.editing = false }}>Sample selection</button>
      <button aria-pressed=${this.editing} @click=${() => { this.editing = true }}>Sample editor</button>
      ${!this.editing && this.rows.length ? html`<label class="check-row">
        <input type="checkbox" .checked=${this.rows.every(row => row.included)}
          .indeterminate=${this.rows.some(row => row.included) && this.rows.some(row => !row.included)}
          @change=${(event: Event) => {
            const included = (event.currentTarget as HTMLInputElement).checked
            for (const row of this.rows) row.included = included
            this.setRecords()
            this.changed()
          }}>Include all samples
      </label>` : ''}
      <span class="muted">${this.rows.filter(row => row.included).length} of ${this.rows.length} included</span>
      ${select('Append sample name suffix', this.suffix, this.suffixOptions, value => {
        this.dispatchEvent(new CustomEvent('sample-suffix-change', {detail: value}))
      })}
    </div>
    <qg-table .rows=${this.records} .columns=${this.columns} label=${this.editing ? 'Editable samples' : 'Sample selection'}
      @grid-edit=${(event: CustomEvent<CellComponent>) => this.edit(event.detail)}></qg-table>
    ${this.editing ? html`<p class="grid-help muted">Click a cell to edit. Change Order to move an injection.</p>` : ''}`
  }
}

customElements.define('qg-sample-table', SampleTable)
