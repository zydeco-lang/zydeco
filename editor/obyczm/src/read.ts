/** Turns the events of `zydeco trace` into a trace for the page. */

import {
  artifactId, nodeId, SOURCE,
  type Artifact, type ArtifactId, type Diagnostic, type EvalResult, type Evaluation, type LanguageInfo, type NodeId,
  type Output, type PassInfo, type PassRun, type Position, type Reading, type Remark,
} from '@miorin/obyczm'
import { part } from './decode.ts'
import {
  FORMAT, readEvent, readFormat, readStart, type DiagnosticEntry, type EvaluationEvent, type PassEvent, type Program,
} from './events.ts'
import { factsOf, fitted, ownTexts, stillThere, viewOf } from './program.ts'

const LANGUAGES: Readonly<Record<Program['language'], LanguageInfo>> = {
  source: SOURCE,
  core: { id: 'core', title: 'Core' },
  sps: { id: 'sps', title: 'Stack-passing' },
  'sps-low': { id: 'sps-low', title: 'Closed code' },
}

export const OPTIMIZATIONS = {
  normalize: {
    id: 'normalize', title: 'Normalize', role: 'optimize', summary: 'Local reductions that preserve sharing.',
  },
  localize: {
    id: 'localize', title: 'Localize', role: 'optimize',
    summary: 'Turns closures, fixed points, and guarded continuations into procedures.',
  },
  specialize: {
    id: 'specialize', title: 'Specialize', role: 'optimize', summary: 'Specializes recursive wrappers to their call patterns.',
  },
  contify: {
    id: 'contify', title: 'Contify', role: 'optimize', summary: 'Moves trailing continuations into tail-recursive procedures.',
  },
} as const satisfies Readonly<Record<string, PassInfo>>

const PASSES: Readonly<Record<string, PassInfo>> = {
  ...OPTIMIZATIONS,
  check: {
    id: 'check', title: 'Check and elaborate', role: 'elaborate',
    summary: 'Resolves names, checks types, and evaluates everything that is static.',
  },
  lower: { id: 'lower', title: 'Lower', role: 'lower', summary: 'Names the stack that every computation runs on.' },
  close: {
    id: 'close', title: 'Convert closures', role: 'lower',
    summary: 'Gives closures and continuations an explicit environment.',
  },
}

const passNamed = (id: string): PassInfo =>
  (Object.hasOwn(PASSES, id) ? PASSES[id]! : { id, title: id, role: 'optimize', summary: '' })

/** Why the compiler stopped before it was done. A program that it rejects is no reason to. */
function problemOf({ end, stderr }: Output): string | null {
  if (end.kind === 'stopped') return end.reason
  if (end.code === 0) return null
  // A program that crashes the interpreter does not end the compiler, but it leaves its message, too.
  const panic = [...stderr.matchAll(/panicked at .*\n(.*)/g)].at(-1)?.[1]
  if (panic) return `It crashed: ${panic}`
  if (/unrecognized subcommand/.test(stderr)) {
    return 'This Zydeco is too old to be watched, because it has no `zydeco trace`. Build a newer one.'
  }
  return stderr.trim() || `It stopped with code ${end.code}.`
}

function evaluationOf({ outcome, output, truncated, steps, cells }: EvaluationEvent): Evaluation {
  const result: EvalResult = 'exit' in outcome ? { kind: 'value', text: `exit ${outcome.exit}` }
    : 'error' in outcome ? { kind: 'error', text: outcome.error }
    : 'refused' in outcome ? { kind: 'refused', text: outcome.refused }
    : { kind: 'exhausted', resource: outcome.exhausted === 'steps' ? 'steps' : 'memory' }
  return { result, printed: truncated ? `${output}…` : output, steps, cells }
}

/** A program under the names that it has in the trace of the page. */
interface Known {
  readonly program: Program
  readonly artifact: ArtifactId
  readonly ids: readonly NodeId[]
  readonly own: readonly string[]
}

export function readTrace(_source: string, output: Output): Required<Reading> {
  const problem = problemOf(output)
  const lines = output.stdout.split('\n')
  // The last line is unfinished if the compiler was stopped while it wrote.
  if (lines.pop() !== '' && problem === null) throw new Error('The trace ends in the middle of a line.')
  if (lines.length === 0) throw new Error(problem ?? 'The compiler printed no trace.')
  /** A line that does not fit is about something that this page does not know, so the rest could show something wrong. */
  const readLine = <Value>(line: number, read: (text: string) => Value): Value =>
    part(`Line ${line + 1} of the trace`, () => read(lines[line]!))
  const format = readLine(0, readFormat)
  if (format !== FORMAT) {
    throw new Error(`This page reads traces of format ${FORMAT}, but this Zydeco writes format ${format}. Update the older one.`)
  }
  const start = readLine(0, readStart)

  const artifacts: Artifact[] = []
  const runs: PassRun[] = []
  const parents: Record<NodeId, readonly NodeId[]> = {}
  const evaluations = new Map<ArtifactId, Evaluation>()

  /** Names every node of a program: like its origin if the pass left that one alone, and anew if not. */
  const add = (program: Program, before: Known | null): Known => {
    const own = ownTexts(program)
    // Another language says everything in its own way.
    const kept = before?.program.language === program.language ? stillThere(program.nodes, before.own, own) : null
    const ids = program.nodes.map(({ origin }, node) => {
      const parent = origin === undefined ? undefined : before?.ids[origin]
      if (parent !== undefined && kept?.[node]) return parent
      const id = nodeId(`${artifacts.length}:${node}`)
      if (parent !== undefined) parents[id] = [parent]
      return id
    })
    const language = LANGUAGES[program.language]
    const artifact = artifactId(`${language.id}@${artifacts.length}`)
    artifacts.push({
      id: artifact, language, size: program.size,
      view: viewOf(program.language === 'source' ? program : fitted(program), ids),
      facts: Object.fromEntries(program.nodes.map((node, index) => [ids[index]!, factsOf(node)])) as Artifact['facts'],
    })
    return { program, artifact, ids, own }
  }

  /** Adds a pass, and answers with the program that is there after it. */
  const run = ({ name, millis, remarks, result }: PassEvent, before: Known): Known => {
    const after = typeof result === 'object' && 'program' in result ? add(result.program, before) : before
    const outputs = after === before ? null : Map.groupBy(after.program.nodes.keys(), (node) => after.program.nodes[node]!.origin)
    const pass = passNamed(name)
    runs.push({
      pass, millis, inputs: [before.artifact],
      occurrence: runs.filter((run) => run.pass.id === pass.id).length + 1,
      result: result === 'accepted' ? { kind: 'accepted' }
        : typeof result === 'object' && 'diagnostics' in result ? { kind: 'failed', diagnostics: result.diagnostics.map(diagnosticOf) }
        : { kind: result === 'unchanged' ? 'unchanged' : 'done', output: after.artifact },
      remarks: remarks.map(({ node, message, applied, missed }): Remark => ({
        ...(applied === undefined ? { rule: missed ?? '', tone: 'missed' } : { rule: applied, tone: 'applied' }), message,
        nodes: [...new Set([before.ids[node]!, ...(outputs?.get(node) ?? []).map((made) => after.ids[made]!)])],
      })),
    })
    return after
  }

  const diagnosticOf = ({ message, range, place }: DiagnosticEntry): Diagnostic => ({
    message: place === undefined ? message : `${place}: ${message}`,
    ...(range && { at: { from: positionIn(start.program.text, range[0]), to: positionIn(start.program.text, range[1]) } }),
  })

  let last = add(start.program, null)
  for (let line = 1; line < lines.length; line++) {
    const event = readLine(line, (text) => readEvent(text, last.program))
    if (event.event === 'pass') last = run(event, last)
    else evaluations.set(last.artifact, evaluationOf(event))
  }
  return { trace: { compiler: 'zydeco', artifacts, runs: withEnding(runs, last, problem), parents, provenance: 'recorded' }, evaluations, problem }
}

/** Says why nothing follows on Core, if the compiler had nothing against the program. */
function withEnding(runs: readonly PassRun[], { program, ids }: Known, problem: string | null): readonly PassRun[] {
  const last = runs.at(-1)
  if (problem !== null || program.language !== 'core' || last?.result.kind !== 'done') return runs
  const remark: Remark = { rule: 'value', tone: 'note', message: 'This file is a value, so there is nothing to run.', nodes: ids.slice(0, 1) }
  return [...runs.slice(0, -1), { ...last, remarks: [...last.remarks, remark] }]
}

function positionIn(text: string, offset: number): Position {
  const before = text.slice(0, offset).split('\n')
  return { line: before.length - 1, column: before.at(-1)!.length }
}
