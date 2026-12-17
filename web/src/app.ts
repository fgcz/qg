import { html } from 'lit'
import type { TemplateResult } from 'lit'

import './table.ts'
import './app.css'
import { get, message } from './api.ts'
import type { Bootstrap } from './api.ts'
import './queue.ts'
import { alert, PageElement } from './ui.ts'

class App extends PageElement {
  static override properties = { data: {state: true}, error: {state: true} }
  private data: Bootstrap | null = null
  private error = ''

  protected override firstUpdated (): void {
    void get<Bootstrap>('api/bootstrap').then(async data => {
      if (data.mode === 'editor') await import('./editor.ts')
      this.data = data
      document.title = data.mode === 'editor' ? 'qg · Configuration Editor' : 'qg · Queue Generator'
    }).catch(error => { this.error = message(error) })
  }

  protected override render (): TemplateResult {
    if (this.data?.mode === 'editor') return html`<qg-editor .data=${this.data}></qg-editor>`
    if (this.data) return html`<qg-queue .data=${this.data}></qg-queue>`
    return html`<header class="masthead"><div class="brand"><strong>qg</strong><span>Queue Generator</span></div></header>
      <main class="startup">${this.error ? alert(this.error) : html`<p role="status">Loading configuration…</p>`}</main>`
  }
}

customElements.define('qg-app', App)
