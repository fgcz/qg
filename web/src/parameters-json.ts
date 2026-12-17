import { json, jsonLanguage } from '@codemirror/lang-json'
import { foldGutter, foldInside, foldKeymap, foldService, syntaxHighlighting } from '@codemirror/language'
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
    const root = jsonLanguage.parser.parse(this.value).topNode.getChild('Object')
    const sectionFolds = (root?.getChildren('Property') ?? []).flatMap(property => {
      const block = property.getChild('Object') ?? property.getChild('Array')
      const range = block && foldInside(block)
      return range ? [range] : []
    })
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
    if (this.view) this.view.setState(state)
    else this.view = new EditorView({ state, parent: this.querySelector<HTMLElement>('.code-editor')! })
  }

  protected override render (): TemplateResult {
    return html`<div class="code-editor"></div>`
  }
}

customElements.define('qg-parameters-json', ParametersJson)
