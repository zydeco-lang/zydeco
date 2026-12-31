import assert from 'node:assert/strict'
import { test } from 'node:test'
import { nodesOf, occurrences, stagesOf, textOf, type NodeId, type Output, type TextView } from '@miorin/obyczm'
import zydeco from '../index.ts'
import type { Program, ProgramNode } from '../src/events.ts'
import { readTrace } from '../src/read.ts'

/** Reads a program in which `«…»` is a node, `«7:…»` one that was made from node 7, `x~2` or `x[#5]~2` the variable 2, and `*x~2` its binding. */
function program(language: Program['language'], marked: string, facts: Readonly<Record<number, Partial<ProgramNode>>> = {}): Program {
  const nodes: { range: [number, number]; origin?: number }[] = []
  const names: { range: [number, number]; symbol: number; binds?: true }[] = []
  const open: number[] = []
  let text = ''
  for (const [piece, , origin, binds, name, symbol] of marked.matchAll(/«((\d+):)?|»|(\*?)([a-z_]+(?:\[#\d+\])?)~(\d+)|[^]/g)) {
    if (piece.startsWith('«')) open.push(nodes.push({ range: [text.length, 0], ...(origin && { origin: Number(origin) }) }) - 1)
    else if (piece === '»') nodes[open.pop()!]!.range[1] = text.length
    else {
      if (symbol) names.push({ range: [text.length, text.length + name!.length], symbol: Number(symbol), ...(binds && { binds: true }) })
      text += name ?? piece
    }
  }
  return { language, text, size: nodes.length, names, nodes: nodes.map((node, index) => ({ ...node, ...facts[index] })) }
}

const start = (source: Program) => ({ event: 'start', format: 1, compiler: '0', program: source })
const pass = (name: string, result: unknown, remarks: readonly object[] = []) => ({ event: 'pass', name, millis: 1, remarks, result })
const output = (events: readonly object[], rest: Partial<Output> = {}): Output =>
  ({ end: { kind: 'exit', code: 0 }, stdout: events.map((event) => `${JSON.stringify(event)}\n`).join(''), stderr: '', ...rest })
const read = (events: readonly object[], rest: Partial<Output> = {}) => readTrace('', output(events, rest))

const views = (reading: ReturnType<typeof read>) => reading.trace.artifacts.map(({ view }) => view as TextView)
/** The text of every region, by its node. */
const texts = (view: TextView): ReadonlyMap<NodeId, string> => new Map(view.regions.map(({ node, from, to }) => [node,
  view.lines.slice(from.line, to.line + 1).map((tokens, index, { length }) => tokens.map(({ text }) => text).join('')
    .slice(index === 0 ? from.column : 0, index === length - 1 ? to.column : undefined)).join('\n')]))

const SOURCE = program('source', 'let *x~0 = «1» in «f «x~0»»')

test('a node keeps its name as long as it says the same, and anything else knows what it was made from', () => {
  const reading = read([
    start(SOURCE),
    pass('check', { program: program('core', '«let x~0 = «0:1» in «1:f «2:x~0»»»') }),
    pass('normalize', { program: program('core', '«0:let x[#1]~0 = «1:2» in\n  «2:f «3:x[#1]~0»»»') }),
    // The second pass copies the call.
    pass('normalize', { program: program('core', '«0:let x[#1]~0 = «1:2» in «0:let y~5 = «2:f «3:x[#1]~0»» in «2:f «3:x[#1]~0»»»»') }),
    // A newer Zydeco may have passes that the page does not know.
    pass('polish', 'unchanged'),
  ])
  const [source, core, changed, copied] = views(reading).map(texts) as [ReturnType<typeof texts>, ...ReturnType<typeof texts>[]]
  const parentsIn = (view: ReadonlyMap<NodeId, string>, before: ReadonlyMap<NodeId, string>) => [...view].map(([node, text]) =>
    [text, before.has(node) ? 'same' : (reading.trace.parents[node] ?? []).map((parent) => before.get(parent))])
  assert.deepEqual(parentsIn(core!, source), [['let x = 1 in', []], ['1', ['1']], ['f x', ['f x']], ['x', ['x']]])
  // A new layout or number is no change, and neither is what became of a child.
  assert.deepEqual(parentsIn(changed!, core!), [['let x[#1] = 2 in', 'same'], ['2', ['1']], ['f x[#1]', 'same'], ['x[#1]', 'same']])
  assert.deepEqual(parentsIn(copied!, changed!), [
    ['let x[#1] = 2 in', 'same'], ['2', 'same'], ['let y = f x[#1] in', ['let x[#1] = 2 in']],
    ['f x[#1]', 'same'], ['x[#1]', 'same'], ['f x[#1]', ['f x[#1]']], ['x[#1]', ['x[#1]']],
  ])
  assert.deepEqual(reading.trace.runs.map(({ pass: { id }, occurrence, result }) => `${id} ${occurrence} ${result.kind}`),
    ['check 1 done', 'normalize 1 done', 'normalize 2 done', 'polish 1 unchanged'])
})

test('a line break is no change, and another procedure is one', () => {
  const versions = ['«f («a») «b» ! «c»»', '«0:f («1:a»)\n    «2:b» !\n    «3:c»»', '«loop[#1]~4 «a»»', '«0:loop[#7]~4 «1:a»»', '«0:loop_local[#8]~4 «1:a»»', '«0:loop[#9]~9 «1:a»»']
  const kept = (before: number, after: number) => {
    const [first, second] = views(read([start(SOURCE), ...[before, after].map((version) => pass('normalize', { program: program('sps', versions[version]!) }))])).slice(1)
    return [...texts(second!)].filter(([node]) => nodesOf(first!).has(node)).map(([, text]) => text.replace(/\s+/g, ' '))
  }
  assert.deepEqual(kept(0, 1), ['f (a) b ! c', 'a', 'b', 'c'])
  // Only the first is the same procedure. The second is a copy, and the third merely has the same name.
  assert.deepEqual([kept(2, 3), kept(2, 4), kept(2, 5)], [['loop[#7] a', 'a'], ['a'], ['a']])
})

test('a binding ends where the rest of the program starts', () => {
  for (const binding of ['let x = 1 in', 'def x = 1 that', 'do x <- 1;']) {
    const [, core] = views(read([start(SOURCE), pass('check', { program: program('core', `«${binding.replace('1', '«1»')} «f»»`) })]))
    assert.deepEqual([...texts(core!).values()], [binding, '1', 'f'])
  }
})

test('a variable is the same in every program, and defined where the compiler binds it', () => {
  const reading = read([start(SOURCE), pass('check', { program: program('core', '«y~1 «let *x~0 = «0:1» in «1:f «2:x~0»»»»') })])
  const [source, core] = views(reading)
  const symbol = source!.lines.flat().find(({ text }) => text === 'x')!.symbol!
  assert.deepEqual(occurrences(source!, symbol).map(({ role, at }) => [role, at.column]), [['name', 4], ['name', 15]])
  assert.deepEqual(occurrences(core!, symbol).map(({ role, at }) => [role, at.column]), [['definition', 6], ['name', 17]])
  // The binding of the other one is not part of the text.
  assert.equal(core!.lines.flat().find(({ text }) => text === 'y')!.role, 'name')
})

test('long lines are broken, and everything on them moves along', () => {
  const long = Array.from({ length: 40 }, (_, index) => `«item~${index}»`).join(', ')
  const [, view] = views(read([start(SOURCE), pass('check', { program: program('core', `«let\n  «f (${long})»»`) })]))
  assert.deepEqual(view!.lines.map((tokens) => tokens.reduce((sum, { text }) => sum + text.length, 0) <= 116), [true, true, true, true])
  assert.equal(view!.lines.map(textOf).join('\n').replace(/\s+/g, ' '), `let f (${Array(40).fill('item').join(', ')})`)
  assert.deepEqual([...texts(view!).values()].slice(2), Array(40).fill('item'))
  assert.deepEqual(view!.lines.flat().filter(({ symbol }) => symbol).map(({ text }) => text), Array(40).fill('item'))
  // A break inside of a constant would be part of it.
  for (const word of ['x'.repeat(150), `"${'a \\" '.repeat(40)}"`, `‹${'my '.repeat(50)}file.zy:3›`]) {
    const [, wide] = views(read([start(SOURCE), pass('check', { program: program('core', `«f ${word} g ' ' ${word}»`) })]))
    assert.deepEqual(wide!.lines.map((tokens) => tokens.map(({ text }) => text).join('')), ['f', `    ${word}`, "    g ' '", `    ${word}`])
  }
})

test('a remark is about a node and what the pass made of it', () => {
  const lowered = pass('lower', { program: program('sps', '«0:f «1:x~0»»') })
  const remarks = [{ node: 0, applied: 'inlined', message: 'Yes.' }, { node: 1, missed: 'too-large', message: 'No.' }]
  const { trace } = read([start(SOURCE), lowered, pass('normalize', { program: program('sps', '«0:g «0:h»»') }, remarks)])
  const [before, after] = trace.artifacts.slice(1).map(({ view }) => [...nodesOf(view)])
  assert.equal(trace.runs[1]!.pass.title, 'Normalize')
  assert.deepEqual(trace.runs[1]!.remarks, [
    { rule: 'inlined', tone: 'applied', message: 'Yes.', nodes: [before![0], ...after!] },
    { rule: 'too-large', tone: 'missed', message: 'No.', nodes: [before![1]] },
  ])
})

test('facts belong to nodes, and say where the code of other files is from', () => {
  const facts = { 0: { type: 'Int', protocol: 'Int' }, 1: { type: 'OS', protocol: 'Codata', place: 'lib/int.zy:3' } }
  const { trace } = read([start(SOURCE), pass('check', { program: program('core', '«f «g»»', facts) })])
  assert.deepEqual(Object.values(trace.artifacts[1]!.facts), [
    [{ label: 'type', value: 'Int' }],
    [{ label: 'type', value: 'OS' }, { label: 'protocol', value: 'Codata' }, { label: 'from', value: 'lib/int.zy:3' }],
  ])
})

test('what the versions of a program do is read with it', () => {
  const run = (outcome: object, printed: string, truncated = false) => {
    const evaluation = { event: 'evaluation', outcome, output: printed, ...(truncated && { truncated }), steps: 3, cells: 4 }
    const { trace, evaluations } = read([start(SOURCE), pass('check', { program: program('core', '«f»') }), evaluation, pass('contify', 'unchanged')])
    assert.deepEqual([...evaluations.keys()], [trace.artifacts[1]!.id])
    const { result, printed: text, steps, cells } = [...evaluations.values()][0]!
    assert.deepEqual([steps, cells], [3, 4])
    return [result, text]
  }
  assert.deepEqual(run({ exit: 7 }, 'a\nb\n'), [{ kind: 'value', text: 'exit 7' }, 'a\nb\n'])
  assert.deepEqual(run({ error: 'integer division by zero' }, ''), [{ kind: 'error', text: 'integer division by zero' }, ''])
  assert.deepEqual(run({ exhausted: 'steps' }, 'a\nb'), [{ kind: 'exhausted', resource: 'steps' }, 'a\nb'])
  assert.deepEqual(run({ exhausted: 'cells' }, ''), [{ kind: 'exhausted', resource: 'memory' }, ''])
  assert.deepEqual(run({ refused: 'fs_open_reader' }, 'a'), [{ kind: 'refused', text: 'fs_open_reader' }, 'a'])
  assert.deepEqual(run({ exit: 0 }, 'a\nb', true), [{ kind: 'value', text: 'exit 0' }, 'a\nb…'])
})

test('a trace can end early, and says how', () => {
  const results = (events: readonly object[]) => read(events).trace.runs.map(({ result }) => result)
  const diagnostics = [{ message: 'Unbound variable: x', range: [18, 19] }, { message: 'Type mismatch', place: 'lib/int.zy:3' }]
  assert.deepEqual(results([start({ ...SOURCE, text: 'let\nx = 1 in f y + z' }), pass('check', { diagnostics })]), [{
    kind: 'failed',
    diagnostics: [{ message: 'Unbound variable: x', at: { from: { line: 1, column: 14 }, to: { line: 1, column: 15 } } }, { message: 'lib/int.zy:3: Type mismatch' }],
  }])
  assert.deepEqual(results([start(SOURCE), pass('check', 'accepted')]), [{ kind: 'accepted' }])
  const value = read([start(SOURCE), pass('check', { program: program('core', '«{ «f» }»') })])
  assert.deepEqual(value.trace.runs[0]!.remarks.map(({ tone, nodes }) => [tone, nodes]), [['note', [views(value)[1]!.regions[0]!.node]]])
})

test('what a compiler said before it broke down is kept', () => {
  const events = [start(SOURCE), pass('check', { program: program('core', '«f»') }), pass('lower', { program: program('sps', '«0:f»') })]
  const stopped = { end: { kind: 'stopped', reason: 'Stopped after 10 seconds.' } } as const
  const whole = output(events).stdout
  const cut = read([], { ...stopped, stdout: whole.slice(0, -20) })
  assert.deepEqual([stagesOf(cut.trace).map(({ id }) => id), cut.trace.runs[0]!.remarks, cut.problem], [['source', 'core'], [], 'Stopped after 10 seconds.'])
  const crashed = { end: { kind: 'exit', code: 101 }, stderr: "thread 'main' panicked at lang/x.rs:1:2:\nno entry\nnote: run with" } as const
  assert.equal(read(events, crashed).problem, 'It crashed: no entry')
  const interpreter = "thread 'main' panicked at lang/dynamics/src/stack.rs:3:4:\nstuck\n"
  assert.equal(read(events, { ...crashed, stderr: interpreter + crashed.stderr }).problem, 'It crashed: no entry')
  assert.equal(read(events).problem, null)
  // Without a first line there is nothing to show.
  assert.throws(() => read([], stopped), /Stopped after 10 seconds/)
  assert.throws(() => read([], { end: { kind: 'exit', code: 2 }, stderr: "error: unrecognized subcommand 'trace'" }), /too old/)
  assert.throws(() => read([], { stdout: whole.slice(0, -20) }), /ends in the middle of a line/)
})

test('a line that does not fit the format is refused with its place', () => {
  const core = program('core', '«0:let *x~0 = «1:1» in «f «x~0»»»')
  const evaluation = { event: 'evaluation', outcome: { exit: 0 }, output: '', steps: 1, cells: 1 }
  const ending = [pass('normalize', 'unchanged', [{ node: 3, applied: 'inlined', message: 'Yes.' }]), evaluation]
  const events = [start(SOURCE), pass('check', { program: core }), ...ending]
  assert.equal(read(events).trace.artifacts.length, 2)
  const { names: [binding, use], nodes: [root, one, call, argument] } = core
  const programs: readonly (readonly [damage: object, message: RegExp])[] = [
    [{ language: 'zasm' }, /language: expected source or core or sps or sps-low, found "zasm"/],
    [{ size: -1 }, /size: expected a natural number, found -1/],
    [{ names: [{ ...binding, symbol: undefined }, use] }, /names: 0: symbol: expected a natural number, found nothing/],
    [{ names: [{ ...binding, range: [4] }, use] }, /names: 0: range: expected two offsets/],
    // The page would never get past an empty name.
    [{ names: [{ ...binding, range: [4, 4] }, use] }, /names: 0: misplaced/],
    [{ names: [use, binding] }, /names: 1: misplaced/],
    [{ nodes: [root, one, { ...call, range: [13, 99] }, argument] }, /nodes: 2: misplaced/],
    // These two cross.
    [{ nodes: [root, one, { ...call, range: [13, 15] }, { ...argument, range: [14, 16] }] }, /nodes: 3: misplaced/],
    [{ nodes: [root, { ...one, origin: 4 }, call, argument] }, /nodes: 1: no origin 4/],
  ]
  for (const [damage, message] of programs) {
    assert.throws(() => read([start(SOURCE), pass('check', { program: { ...core, ...damage } }), ...ending]), message)
  }
  const lines: readonly (readonly [event: object, message: RegExp])[] = [
    [start(SOURCE), /Line 2 of the trace: event: expected pass or evaluation, found "start"/],
    [pass('check', 'ignored'), /result: expected unchanged or accepted, found "ignored"/],
    [pass('check', {}), /result: expected an object with program or diagnostics, found {}/],
    [pass('check', { diagnostics: [{}] }), /result: diagnostics: 0: message: expected text, found nothing/],
    [pass('check', 'unchanged', [{ node: 4, applied: 'inlined', message: 'Yes.' }]), /remarks: 0: no node 4/],
    [{ ...evaluation, outcome: { crashed: 'stack' } }, /outcome: expected an object with exit or error or exhausted or refused, found {"crashed":"stack"}/],
    [{ ...evaluation, steps: undefined }, /steps: expected a natural number, found nothing/],
  ]
  for (const [event, message] of lines) assert.throws(() => read([start(SOURCE), event]), message)
  assert.throws(() => read([], { stdout: 'Compiling\n' }), /Line 1 of the trace: Unexpected token/)
  // Nothing else is certain about another format.
  assert.throws(() => read([{ event: 'start', format: 2 }]), /format 1, but this Zydeco writes format 2/)
})

test('settings turn into arguments that only compile and interpret', () => {
  assert.deepEqual(zydeco.command('f', { plan: [], fragment: 'dup' }), ['trace', 'f', '--stdin', '--run', '--sps-passes', 'none', '--sps-fragment', 'dup'])
  assert.equal(zydeco.command('f', { plan: ['normalize', 'contify'], fragment: 'br' })[5], 'normalize,contify')
})

const colors = (lines: TextView['lines']) => lines.map((tokens) => tokens.filter(({ text }) => text.trim() !== '').map(({ text, role }) => `${role} ${text.trim()}`))

test('comments can span lines, and characters are no names', () => {
  assert.deepEqual(colors(zydeco.highlight("/- one\n two -/ x\n'a' -- three")), [['comment /- one'], ['comment two -/', 'name x'], ["constant 'a'", 'comment -- three']])
  const characters = ["'''", "'\\''", "'\\n'", "'\\u{1F600}'", "'😀'", "'中'"]
  assert.deepEqual(colors(zydeco.highlight(characters.join(' '))), [characters.map((character) => `constant ${character}`)])
})

test('what the compiler prints has its colors, too', () => {
  const [, core] = views(read([start(SOURCE), pass('check', { program: program('core', `«+A'(‹lib/int.zy:3›) :: +B' -> String("a b") Char('c') compare int/eq(x~0, -1) T'»`) })]))
  assert.deepEqual(colors(core!.lines), [[
    "label +A'", 'punctuation (', 'comment ‹lib/int.zy:3›', 'punctuation )', 'operator ::', "label +B'", 'operator ->',
    'plain String', 'punctuation (', 'constant "a b"', 'punctuation )', 'plain Char', 'punctuation (', "constant 'c'", 'punctuation )',
    'keyword compare', 'instruction int/eq', 'punctuation (', 'name x', 'punctuation ,', 'constant -1', 'punctuation )', "type T'",
  ]])
})

test('a pass that this page does not know keeps its name', () => {
  const { trace } = read([start(SOURCE), pass('check', { program: program('core', '«f»') }), pass('toString', 'unchanged')])
  assert.deepEqual([trace.runs[1]!.pass.title, trace.runs[1]!.result.kind], ['toString', 'unchanged'])
})
