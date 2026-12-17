import { LitElement, html, nothing } from 'lit'
import type { TemplateResult } from 'lit'
import { live } from 'lit/directives/live.js'
import { repeat } from 'lit/directives/repeat.js'

import type { Cell } from './api.ts'
import fgczLogo from './assets/fgcz-logo.png'

export class PageElement extends LitElement {
  protected override createRenderRoot (): HTMLElement {
    return this
  }
}

export function masthead (title: string, session?: string): TemplateResult {
  return html`<header class="masthead">
    <div class="brand"><strong>qg</strong><span>${title}</span></div>
    ${session ? html`<span class="session">${session}</span>` : nothing}
    <img class="masthead-logo" src=${fgczLogo} alt="Functional Genomics Center Zurich (FGCZ)" width="375" height="209">
  </header>`
}

export function select (
  label: string, value: string, options: readonly string[], update: (value: string) => void,
  settings: { empty?: string, disabled?: boolean } = {}
): TemplateResult {
  return html`<label class="control">${label}
    <select aria-label=${label} ?disabled=${settings.disabled || options.length === 0}
      @change=${(event: Event) => update((event.currentTarget as HTMLSelectElement).value)}>
      ${settings.empty === undefined ? nothing : html`<option value="" .selected=${live(value === '')}>${settings.empty}</option>`}
      ${repeat(options, option => option, option =>
        html`<option .value=${option} .selected=${live(option === value)}>${option || 'None'}</option>`)}
    </select>
  </label>`
}

export function textField (
  label: string, value: string, update: (value: string, badInput: boolean) => void,
  settings: { type?: string, placeholder?: string, disabled?: boolean, step?: string, error?: string } = {}
): TemplateResult {
  return html`<label class="control">${label}
    <input aria-label=${label} type=${settings.type ?? 'text'} .value=${value} placeholder=${settings.placeholder ?? ''}
      step=${settings.step ?? nothing} aria-invalid=${settings.error ? 'true' : 'false'}
      ?disabled=${settings.disabled ?? false}
      @input=${(event: Event) => {
        const input = event.currentTarget as HTMLInputElement
        update(input.value, input.validity.badInput)
      }}>
    ${settings.error ? html`<small class="field-error" role="alert">${settings.error}</small>` : nothing}
  </label>`
}

export function alert (error: string): TemplateResult | typeof nothing {
  return error ? html`<p class="notice error" role="alert">${error}</p>` : nothing
}

export function display (value: Cell | undefined): string {
  return value == null ? '' : String(value)
}

export function tabBar (options: readonly string[], active: string, choose: (value: string) => void, badge?: (value: string) => string): TemplateResult {
  return html`<nav class="tabs" aria-label="Views">${options.map(tab =>
    html`<button type="button" aria-current=${tab === active ? 'page' : 'false'}
      @click=${() => choose(tab)}>${tab}${badge?.(tab) ? html` <span class="issue-count">${badge(tab)}</span>` : nothing}</button>`)}
  </nav>`
}
