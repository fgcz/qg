export type Cell = string | number | boolean | null
export type Row = Record<string, Cell>
export type Mode = 'Vial' | 'Plate'
export type Polarity = 'pos' | 'neg'

export interface Combination {
  tech_area: string
  queue_type: Mode
  sampler: string
  instrument: string
  plate_layout: string
  qc_layout_name: string
  pattern_name: string
  output_format: string
  default_pattern: string
}

export interface Technology {
  polarities: Polarity[]
  suffixes: string[]
  user: string
  areas: string[]
}

export interface Example {
  id: string
  label: string
  filename: string
  description: string
  recommended_settings?: Record<string, string>
}

interface QueueBootstrap {
  version: string
  user: string
  combinations: Combination[]
  technology: Record<string, Technology>
}

export interface LocalBootstrap extends QueueBootstrap {
  mode: 'local'
  sample_examples: Example[]
  params_examples: Example[]
}

export interface PortalBootstrap extends QueueBootstrap {
  mode: 'portal'
  instance: string
  employee: boolean
  launch_id: number | null
  launch_order: Row | null
  sources: string[]
}

export interface EditorIssue {
  section: string
  message: string
  row: number | null
  field: string | null
  method: string | null
  line: number | null
  column: number | null
}

export interface EditorProjection {
  position_examples: Record<string, string>
  overview: Combination[]
  settings: EditorBootstrap['settings']
  qc_layouts_well: Row[]
  qc_layouts_tip: Row[]
  methods: Record<string, Row[]>
  method_options: string[]
}

export interface EditorBootstrap {
  mode: 'editor'
  editor_mode: 'preview' | 'save' | 'review'
  login: string
  revision: string
  review_error: string
  tables: Record<string, Row[]>
  table_columns: Record<string, string[]>
  toml: Record<string, string>
  methods: Record<string, Row[]>
  method_columns: string[]
  method_options: string[]
  overview: Combination[]
  projection: EditorProjection
  settings: {
    samplers: Record<string, object>
    patterns: Record<string, Record<string, object>>
  }
}

export type Bootstrap = LocalBootstrap | PortalBootstrap | EditorBootstrap

export interface QueueOptions {
  trays: string[]
  wells: string[]
  methods: Record<Polarity, string[]>
  qc_frequency: number
  sample_volume: number
  qc_positions: Row[]
  levels: number[]
}

export interface OrderSelection {
  id: string
  modes: Mode[]
  generations: { id: number, label: string }[]
  plates: number[]
  fallback_ids: number[]
}

export interface Run {
  id: string
  filename: string
  params_name: string
  qg_version: string
  parameters: {
    tech_area: string
    instrument: string
    sampler: string
    queue_type: Mode
    plate_layout: string
    queue_pattern: string
    qc_layout_name: string
    polarity: Polarity[]
    randomization: string
    seed: number
    queue_name: string
    user: string
  }
  raw: Row[]
  formatted: Row[]
  container_ids: number[]
}

export function url (path: string): string {
  return new URL(path, document.baseURI).href
}

export class RequestError extends Error {
  constructor (message: string, readonly status: number, readonly code?: string, readonly issues: EditorIssue[] = []) { super(message) }
}

async function request (path: string, options: RequestInit): Promise<Response> {
  const response = await fetch(url(path), { cache: 'no-store', ...options })
  if (!response.ok) {
    const fallback = response.status === 401 || response.status === 403
      ? 'Access denied or the session has expired.'
      : `Request failed (${response.status}).`
    const body = await response.json().catch(() => null) as { detail?: unknown, issues?: EditorIssue[] } | null
    const detail = body?.detail
    if (Array.isArray(detail)) {
      throw new RequestError(detail.map(item => `${item.loc?.slice(1).join(' › ')}: ${item.msg}`).join('\n'), response.status)
    }
    if (detail && typeof detail === 'object' && 'message' in detail && typeof detail.message === 'string') {
      throw new RequestError(detail.message, response.status, 'code' in detail ? String(detail.code) : undefined)
    }
    throw new RequestError(typeof detail === 'string' ? detail : fallback, response.status, undefined, body?.issues)
  }
  return response
}

export async function get<T> (path: string, options: RequestInit = {}): Promise<T> {
  return await (await request(path, options)).json() as T
}

export async function getText (path: string): Promise<string> {
  return await (await request(path, {})).text()
}

export async function download (path: string, filename: string): Promise<void> {
  const payload = await (await request(path, {})).blob()
  const objectUrl = URL.createObjectURL(payload)
  const link = document.createElement('a')
  link.href = objectUrl
  link.download = filename
  link.click()
  window.setTimeout(() => URL.revokeObjectURL(objectUrl), 1000)
}

export function post<T> (path: string, body: unknown): Promise<T> {
  return get<T>(path, {
    method: 'POST',
    headers: { 'Content-Type': 'application/json', 'X-QG-Request': '1' },
    body: JSON.stringify(body)
  })
}

export function upload<T> (path: string, file: File): Promise<T> {
  const data = new FormData()
  data.append('file', file)
  return get<T>(path, { method: 'POST', headers: { 'X-QG-Request': '1' }, body: data })
}

export function message (error: unknown): string {
  return error instanceof Error ? error.message : String(error)
}
