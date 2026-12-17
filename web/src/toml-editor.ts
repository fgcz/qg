import { autocompletion, CompletionContext, startCompletion } from '@codemirror/autocomplete'
import type { CompletionSource } from '@codemirror/autocomplete'
import { defaultKeymap, history, historyKeymap } from '@codemirror/commands'
import { StreamLanguage, syntaxHighlighting } from '@codemirror/language'
import { toml } from '@codemirror/legacy-modes/mode/toml'
import { Compartment, EditorState } from '@codemirror/state'
import { EditorView, highlightActiveLine, highlightActiveLineGutter, keymap, lineNumbers } from '@codemirror/view'
import { classHighlighter } from '@lezer/highlight'
import { html, nothing } from 'lit'
import type { PropertyValues, TemplateResult } from 'lit'

import { PageElement } from './ui.ts'

const tomlLanguage = StreamLanguage.define(toml)

export class TomlEditor extends PageElement {
  static override properties = {
    label: { type: String }, value: { type: String }, locked: { type: Boolean },
    choices: { attribute: false }, choiceHint: { type: String }
  }

  label = 'TOML'
  value = ''
  locked = false
  choices: CompletionSource | undefined
  choiceHint = ''

  private view: EditorView | undefined
  private readonly readOnly = new Compartment()
  private showHint = false

  override connectedCallback (): void {
    super.connectedCallback()
    this.requestUpdate()
  }

  override disconnectedCallback (): void {
    this.view?.destroy()
    this.view = undefined
    super.disconnectedCallback()
  }

  protected override updated (changed: PropertyValues<this>): void {
    if (!this.view) {
      this.view = new EditorView({
        parent: this.querySelector<HTMLElement>('.toml-editor-host')!,
        state: this.editorState()
      })
      return
    }

    if (changed.has('label') || (changed.has('value') && this.view.state.doc.toString() !== this.value)) {
      this.view.setState(this.editorState())
    } else if (changed.has('locked')) {
      this.view.dispatch({ effects: this.readOnly.reconfigure(EditorState.readOnly.of(this.locked)) })
    }
  }

  private editorState (): EditorState {
    return EditorState.create({
      doc: this.value,
      extensions: [
        tomlLanguage,
        syntaxHighlighting(classHighlighter),
        lineNumbers(),
        highlightActiveLine(),
        highlightActiveLineGutter(),
        EditorView.lineWrapping,
        history(),
        keymap.of([...defaultKeymap, ...historyKeymap]),
        autocompletion({
          activateOnTyping: false,
          override: [context => this.locked ? null : (this.choices?.(context) ?? null)]
        }),
        this.readOnly.of(EditorState.readOnly.of(this.locked)),
        EditorView.contentAttributes.of({
          'aria-label': this.label,
          spellcheck: 'false',
          autocorrect: 'off',
          autocapitalize: 'off'
        }),
        EditorView.updateListener.of(update => {
          if (this.showHint && update.selectionSet) {
            this.showHint = false
            this.requestUpdate()
          }
          if (update.docChanged) {
            this.value = update.state.doc.toString()
            this.dispatchEvent(new CustomEvent<string>('toml-input', { detail: this.value }))
          }
        })
      ]
    })
  }

  private showChoices (): void {
    const view = this.view
    if (!view || this.locked) return
    const context = new CompletionContext(view.state, view.state.selection.main.head, true, view)
    this.showHint = !this.choices?.(context)
    this.requestUpdate()
    view.focus()
    if (!this.showHint) startCompletion(view)
  }

  async appendDefinition (section: string): Promise<void> {
    await this.updateComplete
    const view = this.view
    if (!view || this.locked) return
    const end = view.state.doc.length
    const separator = end ? (view.state.doc.sliceString(end - 1) === '\n' ? '\n' : '\n\n') : ''
    const insertion = separator + section
    view.dispatch({
      changes: { from: end, insert: insertion },
      selection: { anchor: end + insertion.length },
      scrollIntoView: true
    })
    view.focus()
  }

  protected override render (): TemplateResult {
    return html`${this.choices ? html`<div class="button-row toml-reference-tools">
      <button type="button" ?disabled=${this.locked} @click=${this.showChoices}>Choose reference</button>
      ${this.showHint ? html`<span class="muted" role="status">${this.choiceHint}</span>` : nothing}
    </div>` : nothing}<div class="toml-editor-host code-editor"></div>`
  }
}

customElements.define('qg-toml-editor', TomlEditor)
