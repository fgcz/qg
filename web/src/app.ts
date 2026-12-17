import { html, nothing } from 'lit'
import type { TemplateResult } from 'lit'

import './table.ts'
import './app.css'
import { get, message, RequestError } from './api.ts'
import type { Bootstrap } from './api.ts'
import './queue.ts'
import { alert, PageElement } from './ui.ts'

class App extends PageElement {
  static override properties = { data: {state: true}, error: {state: true} }
  private data: Bootstrap | null = null
  private error = ''
  private expired = false

  protected override firstUpdated (): void {
    this.load()
  }

  private load (): void {
    this.error = ''
    this.expired = false
    void get<Bootstrap>('api/bootstrap').then(async data => {
      if (data.mode === 'editor') await import('./editor.ts')
      this.data = data
      document.title = data.mode === 'editor' ? 'qg · Configuration Editor' : 'qg · Queue Generator'
    }).catch(error => {
      this.expired = error instanceof RequestError && [401, 403].includes(error.status)
      this.error = this.expired ? 'Access expired or was denied. Reopen this app from B-Fabric.' : message(error)
    })
  }

  protected override render (): TemplateResult {
    if (this.data?.mode === 'editor') return html`<qg-editor .data=${this.data}></qg-editor>`
    if (this.data) return html`<qg-queue .data=${this.data}></qg-queue>`
    return html`<header class="masthead"><div class="brand"><strong>qg</strong><span>Queue Generator</span></div></header>
      <main class="startup">${this.error ? html`${alert(this.error)}${this.expired ? nothing : html`<button @click=${this.load}>Retry</button>`}` : html`<p role="status">Loading configuration…</p>`}</main>`
  }
}

customElements.define('qg-app', App)
