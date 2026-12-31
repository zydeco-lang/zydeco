/**
 * What `zydeco trace` prints: one event on each line. Zydeco's compiler reference describes the format in the section
 * "Compilation Traces". A pass works on the last program before it, and an evaluation runs that program.
 */

import { count, flag, integer, list, number, optional, part, record, text, variant, word, type Reader } from './decode.ts'

/** The format that this file describes. Zydeco counts it up when an older reader would misread a trace. */
export const FORMAT = 1

export type TraceEvent = StartEvent | PassEvent | EvaluationEvent

export interface StartEvent {
  readonly event: 'start'
  readonly format: number
  readonly program: Program
}

export interface PassEvent {
  readonly event: 'pass'
  readonly name: string
  readonly millis: number
  readonly remarks: readonly {
    /** In the program before the pass. */
    readonly node: number
    readonly message: string
    readonly applied?: string
    readonly missed?: string
  }[]
  readonly result:
    | { readonly program: Program }
    | 'unchanged'
    /** The file is fine, but there is nothing to run in it, as in a type. */
    | 'accepted'
    | { readonly diagnostics: readonly DiagnosticEntry[] }
}

export interface DiagnosticEntry {
  readonly message: string
  /** In the source text. */
  readonly range?: Range
  /** In another file, such as `lib/int.zy:12`. */
  readonly place?: string
}

export interface EvaluationEvent {
  readonly event: 'evaluation'
  readonly outcome:
    | { readonly exit: number }
    | { readonly error: string }
    | { readonly exhausted: 'steps' | 'cells' }
    /** The operation that the program was stopped at, because it reaches outside of the interpreter. */
    | { readonly refused: string }
  readonly output: string
  /** Whether the program printed more than that. */
  readonly truncated?: true
  readonly steps: number
  readonly cells: number
}

/** The part of a text from the first offset up to but excluding the second. */
export type Range = readonly [from: number, to: number]

export interface Program {
  readonly language: 'source' | 'core' | 'sps' | 'sps-low'
  readonly text: string
  /** How many nodes the program has, with those that the text leaves out. */
  readonly size: number
  /** In the order of the text. Two names with the same number are the same variable, in every program of the trace. */
  readonly names: readonly ProgramName[]
  /** Outer nodes come first, and no two of them cross. */
  readonly nodes: readonly ProgramNode[]
}

export interface ProgramName {
  readonly range: Range
  readonly symbol: number
  /** Whether the variable gets its value here. Every other place only mentions it. */
  readonly binds?: true
}

export interface ProgramNode {
  readonly range: Range
  /** The node of the program before the pass that this one was made from. */
  readonly origin?: number
  readonly type?: string
  readonly protocol?: string
  /** Where the code is from, unless it is from the source text. */
  readonly place?: string
}

// --- Reading -------------------------------------------------------------------------------------------------------

const RANGE: Reader<Range> = (value) => {
  const [from, to, ...more] = list(count)(value)
  if (from === undefined || to === undefined || more.length > 0) throw new Error('expected two offsets')
  return [from, to]
}

const PROGRAM = record<Program>({
  language: word('source', 'core', 'sps', 'sps-low'), text, size: count,
  names: list(record<ProgramName>({ range: RANGE, symbol: count, binds: optional(flag) })),
  nodes: list(record<ProgramNode>({
    range: RANGE, origin: optional(count), type: optional(text), protocol: optional(text), place: optional(text),
  })),
})

const START = record<StartEvent>({ event: word('start'), format: count, program: PROGRAM })

const RESULT = variant<Extract<PassEvent['result'], object>>({
  program: PROGRAM,
  diagnostics: list(record<DiagnosticEntry>({ message: text, range: optional(RANGE), place: optional(text) })),
})

const PASS = record<PassEvent>({
  event: word('pass'), name: text, millis: number,
  remarks: list(record<PassEvent['remarks'][number]>({ node: count, message: text, applied: optional(text), missed: optional(text) })),
  result: (value) => (typeof value === 'string' ? word('unchanged', 'accepted')(value) : RESULT(value)),
})

const EVALUATION = record<EvaluationEvent>({
  event: word('evaluation'),
  outcome: variant<EvaluationEvent['outcome']>({ exit: integer, error: text, exhausted: word('steps', 'cells'), refused: text }),
  output: text, truncated: optional(flag), steps: count, cells: count,
})

/** Makes sure that names and nodes stand in the text in the order of the format, and that every origin exists. */
function fit({ text: { length }, names, nodes }: Program, before: Program | null): void {
  const isInside = ([from, to]: Range, outer: Range) => outer[0] <= from && from < to && to <= outer[1]
  let end = 0
  names.forEach(({ range }, name) => part(`names: ${name}`, () => {
    if (!isInside(range, [end, length])) throw new Error('misplaced')
    end = range[1]
  }))
  const open: Range[] = [[0, length]]
  nodes.forEach(({ range, origin }, node) => part(`nodes: ${node}`, () => {
    while (open.length > 1 && open.at(-1)![1] <= range[0]) open.pop()
    if (!isInside(range, open.at(-1)!)) throw new Error('misplaced')
    open.push(range)
    if (origin !== undefined && !before?.nodes[origin]) throw new Error(`no origin ${origin}`)
  }))
}

/** Reads only the format from the first line of a trace. The rest of it can be different in another format. */
export const readFormat = (line: string): number =>
  record<Omit<StartEvent, 'program'>>({ event: word('start'), format: count })(JSON.parse(line)).format

/** Reads the first line of a trace. */
export function readStart(line: string): StartEvent {
  const start = START(JSON.parse(line))
  fit(start.program, null)
  return start
}

/** Reads any other line. It is about the last program before it. */
export function readEvent(line: string, before: Program): PassEvent | EvaluationEvent {
  const value: unknown = JSON.parse(line)
  const { event } = record<{ readonly event: 'pass' | 'evaluation' }>({ event: word('pass', 'evaluation') })(value)
  if (event === 'evaluation') return EVALUATION(value)
  const pass = PASS(value)
  pass.remarks.forEach(({ node }, remark) => { if (!before.nodes[node]) throw new Error(`remarks: ${remark}: no node ${node}`) })
  const { result } = pass
  if (typeof result === 'object' && 'program' in result) fit(result.program, before)
  return pass
}
