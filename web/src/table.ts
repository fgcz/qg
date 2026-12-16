import 'tabulator-tables/dist/css/tabulator.min.css'

import { html } from 'lit'
import type { PropertyValues, TemplateResult } from 'lit'
import { Module, TabulatorFull } from 'tabulator-tables'
import type { CellComponent, ColumnDefinition, Options, Tabulator } from 'tabulator-tables'

import type { Cell, Row } from './api.ts'
import { display, PageElement } from './ui.ts'

export const gridKey = '_qg_row_id'
export const gridPinOrder = '_qg_pin_order'

export interface GridOptions extends Options {
  pinRows?: boolean
}

type GridRow = { getData: () => Row }

class PinnedRows extends Module {
  static override moduleName = 'qgPinnedRows'
  declare registerDataHandler: (handler: (rows: GridRow[]) => GridRow[], priority: number) => void

  constructor (table: Tabulator) {
    super(table)
    this.registerTableOption('pinRows', false)
  }

  override initialize (): void {
    if (!(this.table.options as GridOptions).pinRows) return
    // Run after Tabulator's filter (10) and sort (20) stages.
    this.registerDataHandler(rows => {
      const pinned: GridRow[] = []
      const remaining: GridRow[] = []
      for (const row of rows) {
        const order = row.getData()[gridPinOrder]
        if (typeof order === 'number') pinned[order] = row
        else remaining.push(row)
      }
      return [...pinned.filter(Boolean), ...remaining]
    }, 30)
  }
}

TabulatorFull.registerModule(PinnedRows)

const titles: Record<string, string> = {
  tech_area: 'Technology', sample_id: 'Sample ID', sample_name: 'Sample name', sample_type: 'Sample type',
  qc_class: 'QC class', inj_vol: 'Volume (µL)', file_name_template: 'Filename template', grid_position: 'Well',
  grouping_var: 'Group', plate_id: 'Plate ID', tube_id: 'Tube ID', container_id: 'Container ID',
  qc_layout_name: 'QC layout', order: 'Order', level: 'Level', description: 'Description', start_position: 'Start position', position_start: 'First tip', position_end: 'Last tip'
}

const narrow = new Set(['level', 'inj_vol', 'col', 'row', 'tray', 'order', 'polarity', 'position_start', 'position_end'])
const widths: Record<string, number> = {
  tech_area: 115, sample_name: 125, sample_type: 115, qc_class: 135, inj_vol: 95,
  description: 155, file_name_template: 155
}
const wide = new Set(['description', 'path', 'file_name_template', 'method_path', 'path_template', 'methods_file', 'Value'])
const categorical = new Set([
  'tech_area', 'sample_type', 'qc_class', 'instrument', 'sampler', 'plate_layout', 'queue_type',
  'output_format', 'default_pattern', 'qc_layout_name', 'pattern_name', 'polarity'
])

function textNode (value: Cell | undefined): HTMLElement {
  const text = document.createElement('span')
  text.textContent = display(value)
  return text
}

function categoryFilter (title: string): Pick<ColumnDefinition, 'headerFilter' | 'headerFilterLiveFilter' | 'headerFilterFunc'> {
  return {
    headerFilter (cell, _onRendered, success) {
      const select = document.createElement('select')
      select.setAttribute('aria-label', `Filter ${title}`)
      select.add(new Option('All', ''))
      const initial = display(cell.getValue())
      if (initial) select.add(new Option(initial, initial, true, true))

      const field = cell.getField()
      // Read the full table on focus so draft edits are reflected in the choices.
      select.addEventListener('focus', () => {
        const selected = select.value
        const values = new Set((cell.getTable().getData() as Row[]).map(row => display(row[field])))
        values.add(selected)
        values.delete('')
        const options = [...values].sort((a, b) => a.localeCompare(b))
        select.replaceChildren(new Option('All', ''), ...options.map(value => new Option(value, value)))
        select.value = selected
      })
      select.addEventListener('change', () => success(select.value))
      return select
    },
    headerFilterLiveFilter: false,
    headerFilterFunc: '='
  }
}

export function gridColumn (field: string): ColumnDefinition {
  const name = field.replaceAll('_', ' ')
  const title = titles[field] ?? (name ? name[0].toUpperCase() + name.slice(1) : '#')
  return {
    title,
    titleFormatter: () => {
      const heading = textNode(title)
      heading.title = title
      return heading
    },
    field,
    minWidth: widths[field] ?? (narrow.has(field) ? 74 : wide.has(field) ? 130 : 109),
    widthGrow: wide.has(field) ? 2 : 1,
    formatter: cell => textNode(cell.getValue()),
    tooltip: (_event, cell) => textNode(cell.getValue()),
    ...(categorical.has(field) ? categoryFilter(title) : {
      headerFilter: 'input',
      headerFilterPlaceholder: 'Filter',
      headerFilterParams: { elementAttributes: { 'aria-label': `Filter ${title}` } }
    }),
    sorter: narrow.has(field) && field !== 'row' && field !== 'tray' && field !== 'polarity' ? 'number' : undefined
  }
}

export function checkboxColumn (
  label: string, checked: (row: Row) => boolean, name: (row: Row) => string,
  change: (row: Row, included: boolean) => void
): ColumnDefinition {
  return {
    title: label,
    width: 76,
    hozAlign: 'center',
    headerSort: false,
    frozen: true,
    formatter: cell => {
      const row = cell.getRow().getData() as Row
      const input = document.createElement('input')
      input.type = 'checkbox'
      input.checked = checked(row)
      input.setAttribute('aria-label', name(row))
      input.addEventListener('change', () => change(row, input.checked))
      return input
    }
  }
}

// The shared grid owns the Tabulator lifecycle and keeps its data separate from the draft.
export class GridTable extends PageElement {
  static override properties = {
    rows: { attribute: false }, columns: { attribute: false }, label: { type: String }, options: { attribute: false }
  }
  rows: readonly Row[] = []
  columns: ColumnDefinition[] = []
  label = 'Results'
  options: GridOptions = {}

  private grid: Tabulator | undefined
  private built = false
  private appliedRows: readonly Row[] | undefined
  private appliedColumns: ColumnDefinition[] = []
  private appliedFields = ''

  protected override updated (_changed: PropertyValues): void {
    if (!this.grid) this.mount()
    else if (this.built) this.sync()
  }

  override connectedCallback (): void {
    super.connectedCallback()
    this.requestUpdate()
  }

  override disconnectedCallback (): void {
    const grid = this.grid
    this.grid = undefined
    if (this.built) grid?.destroy()
    this.built = false
    super.disconnectedCallback()
  }

  private definitions (): ColumnDefinition[] {
    return this.columns.length ? this.columns : Object.keys(this.rows[0] ?? {}).map(gridColumn)
  }

  private mount (): void {
    const host = this.querySelector<HTMLElement>('.grid-host')!
    const columns = this.definitions()
    this.appliedColumns = this.columns
    this.appliedFields = JSON.stringify(columns.map(column => column.field))
    this.appliedRows = this.rows
    const grid = new TabulatorFull(host, {
      layout: 'fitColumns',
      maxHeight: '54vh',
      minHeight: 104,
      rowHeight: 34,
      columnDefaults: { headerHozAlign: 'left', resizable: true },
      nestedFieldSeparator: false,
      placeholder: 'No rows',
      index: gridKey,
      ...this.options,
      data: this.rows.map(row => ({ ...row })),
      columns
    })
    this.grid = grid
    host.setAttribute('aria-label', this.label)
    grid.on('tableBuilt', () => {
      if (this.grid !== grid) {
        grid.destroy()
        return
      }
      this.built = true
      this.sync()
      this.dispatchEvent(new CustomEvent('grid-ready', { detail: grid }))
    })
    grid.on('cellEditing', (cell: CellComponent) => {
      const field = cell.getColumn().getDefinition().title
      queueMicrotask(() => {
        cell.getElement().querySelector('input, textarea, select')?.setAttribute('aria-label', `Edit ${field}`)
      })
    })
    grid.on('cellEdited', (cell: CellComponent) => {
      this.dispatchEvent(new CustomEvent('grid-edit', { detail: cell }))
    })
  }

  private sync (): void {
    const grid = this.grid!
    const columns = this.definitions()
    const fields = JSON.stringify(columns.map(column => column.field))
    if (this.appliedColumns !== this.columns || this.appliedFields !== fields) {
      this.appliedColumns = this.columns
      this.appliedFields = fields
      grid.setColumns(columns)
    }
    if (this.appliedRows !== this.rows) {
      this.appliedRows = this.rows
      const focused = document.activeElement
      const checkboxLabel = this.options.pinRows && focused instanceof HTMLInputElement &&
        focused.type === 'checkbox' && grid.element.contains(focused) ? focused.getAttribute('aria-label') : null
      void grid.replaceData(this.rows.map(row => ({ ...row }))).then(() => {
        if (checkboxLabel && document.activeElement === document.body) {
          grid.element.querySelector<HTMLInputElement>(`input[type="checkbox"][aria-label="${CSS.escape(checkboxLabel)}"]`)
            ?.focus({ preventScroll: true })
        }
      })
    }
    grid.element.setAttribute('aria-label', this.label)
  }

  protected override render (): TemplateResult {
    return html`<div class="grid-host"></div>`
  }
}

customElements.define('qg-table', GridTable)
