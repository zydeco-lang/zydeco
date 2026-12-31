/** One program of a trace: which of its nodes a pass left alone, and what the page shows of it. */

import {
  highlight, symbolId, tokenize, withoutNumber,
  type Fact, type Names, type NodeId, type Position, type Region, type TextView, type Token,
} from '@miorin/obyczm'
import type { Program, ProgramNode, Range } from './events.ts'
import { PRINTED, SOURCE } from './lexicons.ts'

/** How many numbers of a sorted list are not above a limit. */
function countUpTo(sorted: readonly number[], limit: number): number {
  let [low, high] = [0, sorted.length]
  while (low < high) {
    const middle = (low + high) >> 1
    if (sorted[middle]! <= limit) low = middle + 1
    else high = middle
  }
  return low
}

// --- What a pass left alone ----------------------------------------------------------------------------------------

/**
 * What every node says itself: its text with a mark where each child stands, and with every variable by its name and
 * its symbol. The layout does not count, because the printers break a line only where they would print one space.
 */
export function ownTexts({ text, names, nodes }: Program): readonly string[] {
  const own = nodes.map(() => '')
  const open: number[] = []
  let done = 0
  let next = 0
  /** Gives everything up to an offset to the innermost open node. */
  const readTo = (offset: number) => {
    let said = ''
    for (; next < names.length && names[next]!.range[0] < offset; next++) {
      const { range: [from, to], symbol } = names[next]!
      said += `${text.slice(done, from)}\u0001${withoutNumber(text.slice(from, to))} ${symbol}\u0001`
      done = to
    }
    said += text.slice(done, offset)
    done = offset
    const node = open.at(-1)
    if (node !== undefined) own[node] += said
  }
  const closeUpTo = (offset: number) => {
    for (let node = open.at(-1); node !== undefined && nodes[node]!.range[1] <= offset; node = open.at(-1)) {
      readTo(nodes[node]!.range[1])
      open.pop()
    }
  }
  nodes.forEach(({ range: [from] }, node) => {
    closeUpTo(from)
    readTo(from)
    if (open.length > 0) own[open.at(-1)!] += '\u0002'
    open.push(node)
  })
  closeUpTo(text.length)
  return own.map((said) => said.replace(/\s*\n\s*/g, ' '))
}

/**
 * Whether each node is still the one that it was made from: if both say the same, and no node before it is that one
 * already. So the first of several copies counts as the original. What became of the children is their own matter.
 */
export function stillThere(nodes: readonly ProgramNode[], before: readonly string[], after: readonly string[]): readonly boolean[] {
  const taken = new Set<number>()
  return nodes.map(({ origin }, node) => {
    if (origin === undefined || before[origin] !== after[node] || taken.has(origin)) return false
    taken.add(origin)
    return true
  })
}

// --- What the page shows -------------------------------------------------------------------------------------------

/** What fits on a card without getting tiny. */
const WIDTH = 110

/** The spaces between the words of a line. A constant is one word, and so is a name that stands for other code. */
function gapsIn(line: string): readonly number[] {
  const gaps: number[] = []
  let done = 0
  for (const { offset, text } of [...tokenize(line, PRINTED), { offset: line.length, text: '' }]) {
    for (let at = done; at < offset; at++) if (line[at] === ' ') gaps.push(at)
    done = offset + text.length
  }
  return gaps
}

/** Breaks long lines at a space, because the printers know no other place to break a tuple or a stack. */
export function fitted(program: Program): Program {
  /** Where indentation was added, once for every character of it. */
  const added: number[] = []
  let start = 0
  const lines = program.text.split('\n').map((line) => {
    // The indentation itself does not count, so a block breaks in the same places when it moves outward.
    const inset = line.search(/\S|$/)
    const indent = inset + 4
    const gaps = line.length - inset > WIDTH ? gapsIn(line) : []
    const pieces: string[] = []
    let from = 0
    for (let at = inset; line.length - at > WIDTH; at = from) {
      const next = countUpTo(gaps, at + WIDTH)
      const last = gaps[next - 1]
      // A word that is longer than a line stays whole.
      const space = last !== undefined && last > at ? last : gaps[next]
      if (space === undefined) break
      pieces.push(line.slice(from, space))
      added.push(...Array<number>(indent).fill(start + space + 1))
      from = space + 1
    }
    start += line.length + 1
    return [...pieces, line.slice(from)].join(`\n${' '.repeat(indent)}`)
  })
  const moved = (offset: number) => offset + countUpTo(added, offset)
  const move = <Item extends { readonly range: Range }>(item: Item): Item =>
    ({ ...item, range: [moved(item.range[0]), moved(item.range[1])] })
  return { ...program, text: lines.join('\n'), names: program.names.map(move), nodes: program.nodes.map(move) }
}

export function viewOf({ language, text, names, nodes }: Program, ids: readonly NodeId[]): TextView {
  const printed = language !== 'source'
  // A source text looks like it does in the editor, so that nothing flickers when the trace arrives.
  const known: Names = new Map(names.map(({ range: [from, to], symbol, binds }) =>
    [from, { length: to - from, symbol: symbolId(`x${symbol}`), ...(printed && binds && { role: 'definition' as const }) }]))
  const lines = highlight(text, printed ? PRINTED : SOURCE, known)
  return { kind: 'text', lines, regions: regionsOf(text, nodes, ids, lines) }
}

/** Words that end a binding. */
const AFTER_BINDING = new Set(['in', 'that', ';'])

/**
 * The rest of a program belongs to the binding in front of it, but it has nodes of its own. So the region of a binding
 * ends after the `in`, `that`, or `;` in front of its last child.
 */
function regionsOf(
  text: string, nodes: readonly ProgramNode[], ids: readonly NodeId[], lines: readonly (readonly Token[])[],
): readonly Region[] {
  const starts = [0, ...[...text.matchAll(/\n/g)].map(({ index }) => index + 1)]
  const place = (offset: number): Position => {
    const line = countUpTo(starts, offset) - 1
    return { line, column: offset - starts[line]! }
  }
  const words = lines.flatMap((tokens, line) => {
    let end = starts[line]!
    return tokens.flatMap((token) => {
      end += token.text.length
      return token.role === 'comment' || token.text.trim() === '' ? [] : [{ text: token.text, end }]
    })
  })
  const ends = words.map(({ end }) => end)

  const lastChild: (number | undefined)[] = nodes.map(() => undefined)
  const open: number[] = []
  nodes.forEach(({ range: [from] }, node) => {
    while (open.length > 0 && nodes[open.at(-1)!]!.range[1] <= from) open.pop()
    if (open.length > 0) lastChild[open.at(-1)!] = node
    open.push(node)
  })
  return nodes.map(({ range: [from, to] }, node) => {
    const child = lastChild[node]
    const [start, end] = child === undefined ? [to, null] : nodes[child]!.range
    const word = end === to ? words[countUpTo(ends, start) - 1] : undefined
    const isBinding = word !== undefined && word.end > from && AFTER_BINDING.has(word.text)
    return { node: ids[node]!, from: place(from), to: place(isBinding ? word.end : to) }
  })
}

export const factsOf = ({ type, protocol, place }: ProgramNode): readonly Fact[] => [
  ...(type === undefined ? [] : [{ label: 'type', value: type }]),
  ...(protocol === undefined || protocol === type ? [] : [{ label: 'protocol', value: protocol }]),
  ...(place === undefined ? [] : [{ label: 'from', value: place }]),
]
