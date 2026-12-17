import type { CompletionContext, CompletionResult } from '@codemirror/autocomplete'
import { ParseError, parseTOML } from 'toml-eslint-parser'
import type { AST } from 'toml-eslint-parser'

import { sampleLists } from './editor-references.ts'
import type { EditorReferences } from './editor-references.ts'

type ReferenceDocument = 'queue_patterns' | 'output_formats' | 'tech_area_defaults'
type Slot = { range: AST.Range, technology?: string, comma?: boolean }

function includes (range: AST.Range, position: number): boolean {
  return range[0] <= position && position <= range[1]
}

function slotAt (document: AST.TOMLProgram, position: number, kind: ReferenceDocument): Slot | undefined {
  if (document.comments.some(comment => includes(comment.range, position))) return undefined
  const section = document.body[0].body.find((node): node is AST.TOMLTable =>
    node.type === 'TOMLTable' && node.kind === 'standard' && includes(node.range, position))
  if (!section) return undefined

  const path = section.resolvedKey
  const techKey = kind === 'output_formats' ? (path.length === 3 && path[1] === 'columns' ? 2 : -1) : 0
  const key = section.key.keys[techKey]
  if (key && includes(key.range, position)) return { range: key.range }

  if (kind !== 'queue_patterns' || path.length !== 2) return undefined
  for (const { key, value } of section.body) {
    if (value.type !== 'TOMLArray' || position <= value.range[0] || position >= value.range[1]) continue
    const name = key.keys[0]
    if (key.keys.length !== 1 || !sampleLists.some(field => field === (name.type === 'TOMLBare' ? name.name : name.value))) continue
    const element = value.elements.find(item => includes(item.range, position))
    const technology = String(path[0])
    if (element) return element.type === 'TOMLValue' && element.kind === 'string' ? { range: element.range, technology } : undefined

    const previous = document.tokens.findLast(token => token.range[1] <= position)
    if (previous?.type === 'Punctuator' && (previous.value === '[' || previous.value === ',')) {
      return { range: [position, position], technology, comma: value.elements.some(item => item.range[0] > position) }
    }
  }
}

function locate (text: string, position: number, kind: ReferenceDocument): Slot | undefined {
  // An empty table key or an unfinished string can have a reference at the caret.
  for (const addition of ['', 'qg_ref_placeholder', '"', "'"]) {
    const candidate = text.slice(0, position) + addition + text.slice(position)
    try {
      const slot = slotAt(parseTOML(candidate, { tomlVersion: '1.0' }), position, kind)
      if (!slot) return undefined
      const [from, end] = slot.range
      return { ...slot, range: [from, end > position ? Math.max(position, end - addition.length) : end] }
    } catch (error) {
      // Continue only through the small set of repairs at this cursor position.
      if (!(error instanceof ParseError)) throw error
    }
  }
}

export function referenceCompletions (
  references: EditorReferences, document: ReferenceDocument, context: CompletionContext
): CompletionResult | null {
  const slot = locate(context.state.doc.toString(), context.pos, document)
  if (!slot) return null
  const names = slot.technology === undefined ? references.technologies() : references.sampleIds(slot.technology)
  if (!names.length) return null
  return {
    from: slot.range[0],
    to: slot.range[1],
    filter: false,
    options: names.map(label => ({
      label,
      apply: slot.technology === undefined && /^[A-Za-z0-9_-]+$/.test(label)
        ? label
        : JSON.stringify(label).replaceAll('\u007f', '\\u007f') + (slot.comma ? ', ' : ''),
      type: slot.technology === undefined ? 'namespace' : 'constant'
    }))
  }
}
