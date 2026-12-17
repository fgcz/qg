import { json, jsonLanguage } from '@codemirror/lang-json'
import { foldedRanges, foldEffect, foldGutter, foldInside, foldKeymap, foldService, syntaxHighlighting } from '@codemirror/language'
import { EditorState } from '@codemirror/state'
import { EditorView, keymap, lineNumbers } from '@codemirror/view'
import { classHighlighter } from '@lezer/highlight'
import { html } from 'lit'
import type { TemplateResult } from 'lit'

import { PageElement } from './ui.ts'

class ParametersJson extends PageElement {
  static override properties = { value: { type: String } }

  value = ''
  private view: EditorView | undefined
  private sections = new Map<string, {from: number, to: number}>()

  override connectedCallback (): void {
    super.connectedCallback()
    this.requestUpdate()
  }

  override disconnectedCallback (): void {
    this.view?.destroy()
    this.view = undefined
    super.disconnectedCallback()
  }

  protected override updated (): void {
    // Make top-level sections foldable even when they extend past the viewport parser's lookahead.
    const view = this.view
    if (view?.state.doc.toString() === this.value) return
    const folded = new Set<string>()
    if (view) {
      const ranges = foldedRanges(view.state)
      for (const [name, range] of this.sections) {
        ranges.between(range.from, range.to, (from, to) => {
          if (range.from === from && range.to === to) folded.add(name)
        })
      }
    }
    const root = jsonLanguage.parser.parse(this.value).topNode.getChild('Object')
    this.sections = new Map()
    for (const property of root?.getChildren('Property') ?? []) {
      const key = property.getChild('PropertyName')
      const block = property.getChild('Object') ?? property.getChild('Array')
      const range = block && foldInside(block)
      if (key && range) this.sections.set(this.value.slice(key.from, key.to), range)
    }
    const sectionFolds = [...this.sections.values()]
    const state = EditorState.create({
      doc: this.value,
      extensions: [
        json(),
        syntaxHighlighting(classHighlighter),
        lineNumbers(),
        foldGutter(),
        foldService.of((_state, from, to) => sectionFolds.find(range =>
          range.from >= from && range.from <= to && range.to > to) ?? null),
        keymap.of(foldKeymap),
        EditorState.readOnly.of(true),
        EditorView.editable.of(false),
        EditorView.lineWrapping,
        EditorView.contentAttributes.of({ 'aria-label': 'Parameters JSON', tabindex: '0' })
      ]
    })
    if (view) {
      const top = view.scrollDOM.scrollTop
      view.setState(state)
      view.dispatch({effects: [...this.sections].filter(([name]) => folded.has(name)).map(([, range]) => foldEffect.of(range))})
      view.scrollDOM.scrollTop = top
    }
    else this.view = new EditorView({ state, parent: this.querySelector<HTMLElement>('.code-editor')! })
  }

  protected override render (): TemplateResult {
    return html`<div class="code-editor"></div>`
  }
}

customElements.define('qg-parameters-json', ParametersJson)
