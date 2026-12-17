import { html } from 'lit'
import type { PropertyValues, TemplateResult } from 'lit'
import type { CellComponent, ColumnDefinition, Filter, Sorter, Tabulator } from 'tabulator-tables'

import type { Cell, Row } from './api.ts'
import { editorLocations } from './editor-references.ts'
import type { ReferenceAction, References } from './editor-references.ts'
import { gridColumn, gridKey, isCategoryFilter } from './table.ts'
import { display, PageElement } from './ui.ts'

const numeric = new Set(['level', 'inj_vol', 'col', 'position_start', 'position_end'])
const enumOptions: Record<string, string[]> = {
  queue_type: ['Vial', 'Plate'],
  polarity: ['pos', 'neg']
}

export interface TableFocus {
  row: Row
  field: string
  filters?: Pick<Filter, 'field' | 'value'>[]
  sort?: Sorter[]
}

export interface ReferenceRequest {
  action: ReferenceAction
  origin: TableFocus
}

export class ConfigTable extends PageElement {
  static override properties = {
    label: {type: String}, rows: {attribute: false}, fields: {attribute: false},
    references: {attribute: false}, focusRequest: {attribute: false}, disabled: {type: Boolean}
  }

  label = ''
  rows!: Row[]
  fields!: string[]
  references: References = {}
  focusRequest: TableFocus | undefined
  disabled = false

  private nextKey = 0
  private draft = new Map<number, Row>()
  private grid: Tabulator | undefined
  private gridRows: Row[] = []
  private columns: ColumnDefinition[] = []
  private source: Row[] | undefined
  private error = ''
  private handledFocus?: TableFocus
  // A height change from adding or filtering rows should leave the active cell editor intact.
  private readonly gridOptions = {autoResize: false}
  private deleted?: { row: Row, index: number }
  private activeCount: number | null = null
  private pendingFilters?: Row
  private previousFilters?: Pick<Filter, 'field' | 'value'>[]

  protected override willUpdate (): void {
    if (this.source === this.rows) return
    this.source = this.rows
    this.draft.clear()
    this.deleted = undefined
    this.previousFilters = undefined
    this.activeCount = null
    this.gridRows = this.rows.map(row => this.indexed(row))
    this.columns = [this.removeColumn(), ...this.fields.map(field => this.editableColumn(field))]
  }

  protected override updated (changed: PropertyValues<this>): void {
    if (changed.has('references')) {
      for (const row of this.grid?.getRows() ?? []) {
        if (!row.getElement().querySelector('.tabulator-editing')) row.reformat()
      }
    }
    if (this.grid && this.focusRequest && this.focusRequest !== this.handledFocus) {
      const request = this.focusRequest
      this.handledFocus = request
      this.dispatchEvent(new CustomEvent('config-focus', { detail: request }))
      void this.reveal(this.grid, request).catch(() => {
        if (!this.isConnected) return
        this.error = 'The table could not return to that cell.'
        this.requestUpdate()
      })
    }
  }

  private indexed (row: Row): Row {
    const id = this.nextKey++
    this.draft.set(id, row)
    return { ...row, [gridKey]: id }
  }

  private editableColumn (field: string): ColumnDefinition {
    const base = { ...gridColumn(field), editable: () => !this.disabled }
    if (this.references[field]) {
      const rowData = (cell: CellComponent) => cell.getRow().getData() as Row
      const choices = (cell: CellComponent) => this.references[field].choices(rowData(cell))
      const source = editorLocations[this.references[field].source].label
      const problem = (cell: CellComponent): { text: string, action: ReferenceAction } | undefined => {
        const value = display(cell.getValue())
        if (!value) return undefined
        const reference = this.references[field]
        const options = choices(cell)
        const open: ReferenceAction = { kind: 'open', location: reference.source }
        if (!options) return { text: 'Fix the prerequisite TOML to refresh choices.', action: open }
        const repair = reference.repair?.(rowData(cell))
        if (options.includes(value) && (!repair || repair.kind === 'open')) return undefined
        return { text: `Unresolved reference. Check ${source} and the preceding fields.`, action: repair ?? open }
      }
      return {
        ...base,
        formatter: cell => {
          const text = document.createElement('span')
          text.textContent = display(cell.getValue())
          const issue = problem(cell)
          const element = cell.getElement()
          element.classList.toggle('config-reference-missing', Boolean(issue))
          if (!issue) {
            element.removeAttribute('aria-label')
            element.removeAttribute('aria-description')
            return text
          }
          element.setAttribute('aria-label', text.textContent)
          element.setAttribute('aria-description', issue.text)
          text.title = issue.text
          const content = document.createElement('div')
          content.className = 'config-reference'
          content.append(text, this.referenceButton(cell, issue.action))
          return content
        },
        tooltip: (_event, cell) => {
          const text = document.createElement('span')
          text.textContent = problem(cell)?.text ?? display(cell.getValue())
          return text
        },
        editor: (cell, onRendered, success, cancel) => {
          const select = document.createElement('select')
          select.setAttribute('aria-label', `Edit ${base.title}`)
          const current = display(cell.getValue())
          const options = choices(cell)
          const placeholder = !options ? 'Fix the prerequisite TOML' : options.length ? 'Choose…' : `Check ${source} first`
          select.add(new Option(!current || !options?.length ? placeholder : 'Clear selection', ''))
          for (const option of options ?? []) select.add(new Option(option, option))
          if (current && !options?.includes(current)) select.add(new Option(options ? `${current} (unresolved)` : current, current))
          select.value = current
          onRendered(() => select.focus({ preventScroll: true }))
          select.addEventListener('change', () => success(select.value))
          select.addEventListener('keydown', event => {
            if (event.key === 'Escape') cancel(current)
          })
          const issue = problem(cell)
          if (!issue) {
            select.addEventListener('blur', () => cancel(current))
            return select
          }
          const content = document.createElement('div')
          content.className = 'config-reference config-reference-editor'
          const button = this.referenceButton(cell, issue.action)
          content.append(select, button)
          content.addEventListener('focusout', event => {
            if (!content.contains(event.relatedTarget as Node | null)) cancel(current)
          })
          content.addEventListener('keydown', event => {
            if (event.key === 'Tab' && (event.target === select ? !event.shiftKey : event.shiftKey)) event.stopPropagation()
          })
          return content
        }
      }
    }
    if (enumOptions[field]) {
      return { ...base, editor: 'list', editorParams: { values: enumOptions[field], autocomplete: true, listOnEmpty: true, allowEmpty: true } }
    }
    return { ...base, editor: 'input' }
  }

  private referenceButton (cell: CellComponent, action: ReferenceAction): HTMLButtonElement {
    const button = document.createElement('button')
    const create = action.kind !== 'open'
    button.type = 'button'
    button.className = 'config-reference-action'
    button.textContent = create ? 'Create' : 'Open'
    button.title = create ? 'Create missing entry' : 'Open prerequisite'
    button.setAttribute('aria-label', button.title)
    button.disabled = this.disabled
    button.addEventListener('mousedown', event => event.stopPropagation())
    button.addEventListener('keydown', event => {
      if (event.key === 'Enter' || event.key === ' ') event.stopPropagation()
    })
    button.addEventListener('click', event => {
      event.stopPropagation()
      const row = this.draft.get(Number(cell.getRow().getIndex()))
      const grid = this.grid
      if (!row || !grid || this.disabled) return
      const origin = {
        row, field: cell.getField(), filters: grid.getHeaderFilters(),
        sort: grid.getSorters().map(({ field, dir }) => ({ column: field, dir }))
      }
      this.dispatchEvent(new CustomEvent<ReferenceRequest>('config-reference', { detail: { action, origin } }))
    })
    return button
  }

  private async reveal (grid: Tabulator, request: TableFocus): Promise<void> {
    const key = [...this.draft].find(([, value]) => value === request.row)?.[0]
    const row = typeof key === 'number' && grid.getRow(key)
    if (!row) {
      this.error = 'The original row was removed.'
      this.requestUpdate()
      return
    }
    if (request.sort?.length) grid.setSort(request.sort)
    for (const filter of request.filters ?? []) grid.setHeaderFilterValue(filter.field, filter.value)
    if (!grid.getRows('active').some(active => active.getIndex() === row.getIndex())) {
      this.previousFilters = grid.getHeaderFilters()
      grid.clearHeaderFilter()
      this.requestUpdate()
    }
    this.dispatchEvent(new CustomEvent<Row>('config-row', { detail: request.row }))
    // Let the tab become visible and Tabulator lay out the filtered rows before moving focus.
    await new Promise<void>(resolve => requestAnimationFrame(() => resolve()))
    await row.scrollTo('nearest', true)
    const cell = row.getCell(this.fields.includes(request.field) ? request.field : this.fields[0])
    await cell.getColumn().scrollTo('middle', true)
    if (!this.isConnected || this.grid !== grid) return
    cell.getElement().scrollIntoView({ block: 'nearest', inline: 'nearest' })
    // Scrolling can cause the virtual table to rebuild cells during the next frame.
    await new Promise<void>(resolve => requestAnimationFrame(() => resolve()))
    if (this.isConnected && this.grid === grid) cell.edit()
  }

  private removeColumn (): ColumnDefinition {
    return {
      title: '', width: 50, frozen: true, headerSort: false, hozAlign: 'center',
      formatter: cell => {
        const button = document.createElement('button')
        button.type = 'button'
        button.className = 'grid-delete'
        const row = cell.getRow().getData() as Row
        const identity = ['tech_area', 'instrument', 'sampler', 'sample_id', 'qc_layout_name', 'plate_layout', 'method_name']
          .map(field => display(row[field])).filter(Boolean).join(' · ')
        button.title = `Delete row · ${identity || Number(cell.getRow().getPosition())}`
        button.setAttribute('aria-label', button.title)
        button.disabled = this.disabled
        button.textContent = '×'
        button.addEventListener('click', () => { void this.deleteRow(cell) })
        return button
      }
    }
  }

  private changed (): void {
    this.error = ''
    this.dispatchEvent(new CustomEvent('config-change', { bubbles: true }))
    this.requestUpdate()
  }

  private edit (cell: CellComponent): void {
    const row = this.draft.get(Number(cell.getRow().getIndex()))
    if (!row) return
    const field = cell.getField()
    const value = String(cell.getValue() ?? '')
    const typed: Cell = value === '' ? null : numeric.has(field) && Number.isFinite(Number(value)) ? Number(value) : value
    row[field] = typed
    cell.getRow().reformat()
    this.changed()
  }

  private async add (): Promise<void> {
    const grid = this.grid
    if (!grid || this.disabled) return
    const row = Object.fromEntries(this.fields.map(field => [field, null])) as Row
    const filters = grid.getHeaderFilters()
    for (const {field, value} of filters) {
      if (isCategoryFilter(field) && value && this.fields.includes(field)) row[field] = String(value)
    }
    const record = this.indexed(row)
    try {
      if (filters.some(({field, value}) => row[field] !== value)) {
        this.previousFilters = filters
        grid.clearHeaderFilter()
      }
      await grid.addRow(record)
      this.rows.push(row)
      this.gridRows.push(record)
      this.activeCount = grid.getRows('active').length
      this.changed()
      await this.reveal(grid, {row, field: this.fields.find(field => row[field] == null) ?? this.fields[0]})
    } catch {
      this.error = 'The table could not show the new row.'
      this.requestUpdate()
    }
  }

  private async deleteRow (cell: CellComponent): Promise<void> {
    if (this.disabled) return
    const row = cell.getRow()
    const id = Number(row.getIndex())
    const draft = this.draft.get(id)
    if (!draft) return
    const index = this.rows.indexOf(draft)
    await row.delete()
    this.rows.splice(index, 1)
    this.gridRows.splice(this.gridRows.findIndex(record => record[gridKey] === id), 1)
    this.draft.delete(id)
    this.activeCount = this.grid?.getRows('active').length ?? null
    this.deleted = {row: draft, index}
    this.changed()
  }

  private async undoDelete (): Promise<void> {
    if (!this.grid || !this.deleted || this.disabled) return
    const {row, index} = this.deleted
    const next = this.gridRows[index]?.[gridKey]
    const record = this.indexed(row)
    await this.grid.addRow(record, next != null, next == null ? undefined : Number(next))
    this.rows.splice(index, 0, row)
    this.gridRows.splice(index, 0, record)
    this.activeCount = this.grid.getRows('active').length
    this.deleted = undefined
    this.changed()
  }

  filter (fields: Row): void {
    if (!this.grid) { this.pendingFilters = fields; return }
    this.grid.clearHeaderFilter()
    for (const [field, value] of Object.entries(fields)) {
      if (this.fields.includes(field)) this.grid?.setHeaderFilterValue(field, display(value))
    }
  }

  protected override render (): TemplateResult {
    return html`<div class="button-row config-table-toolbar">
      <span class="muted">${this.activeCount != null && this.activeCount !== this.rows.length ? `${this.activeCount} of ` : ''}${this.rows.length} rows</span>
      ${this.deleted ? html`<button ?disabled=${this.disabled} @click=${() => { void this.undoDelete() }}>Undo delete</button>` : ''}
      ${this.previousFilters?.length ? html`<button @click=${() => {
        const filters = this.previousFilters ?? []
        this.previousFilters = undefined
        this.filter(Object.fromEntries(filters.map(({field, value}) => [field, value])))
        this.requestUpdate()
      }}>Restore filters</button>` : ''}
      <button type="button" ?disabled=${!this.grid || this.disabled} @click=${() => { void this.add() }}>Add row</button>
    </div>
    <qg-table .rows=${this.gridRows} .columns=${this.columns} .label=${this.label} .options=${this.gridOptions}
      @grid-ready=${(event: CustomEvent<Tabulator>) => {
        this.grid = event.detail
        if (this.pendingFilters) {
          this.filter(this.pendingFilters)
          this.pendingFilters = undefined
        }
        this.requestUpdate()
      }}
      @grid-cell=${(event: CustomEvent<CellComponent>) => {
        const row = this.draft.get(Number(event.detail.getRow().getIndex()))
        if (row) this.dispatchEvent(new CustomEvent<Row>('config-row', { detail: row }))
      }}
      @grid-filtered=${(event: CustomEvent<string[]>) => {
        this.activeCount = event.detail.length
        this.requestUpdate()
      }}
      @grid-edit=${(event: CustomEvent<CellComponent>) => this.edit(event.detail)}></qg-table>
    ${this.error ? html`<p class="notice error" role="alert">${this.error}</p>` : ''}`
  }
}

customElements.define('qg-config-table', ConfigTable)
