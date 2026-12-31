/** Reads data that another program wrote. A value that is not what it should be is an error, and the error says where. */

export type Reader<Value> = (value: unknown) => Value

const mismatch = (wanted: string, value: unknown) =>
  new Error(`expected ${wanted}, found ${value === undefined ? 'nothing' : JSON.stringify(value).slice(0, 40)}`)

const such = <Value>(wanted: string, fits: (value: unknown) => boolean): Reader<Value> => (value) => {
  if (!fits(value)) throw mismatch(wanted, value)
  return value as Value
}

export const text = such<string>('text', (value) => typeof value === 'string')
export const flag = such<true>('true', (value) => value === true)
export const number = such<number>('a number', (value) => typeof value === 'number')
export const integer = such<number>('a whole number', Number.isSafeInteger)
export const count = such<number>('a natural number', (value) => Number.isSafeInteger(value) && (value as number) >= 0)
export const word = <const Word extends string>(...words: readonly Word[]): Reader<Word> =>
  such(words.join(' or '), (value) => words.some((item) => item === value))
export const optional = <Value>(read: Reader<Value>): Reader<Value | undefined> => (value) => (value === undefined ? undefined : read(value))

const object = such<Readonly<Record<string, unknown>>>('an object', (value) => typeof value === 'object' && value !== null && !Array.isArray(value))
const items = such<readonly unknown[]>('a list', Array.isArray)

/** Reads a part of something, and says which one it was if it does not fit. */
export function part<Value>(name: string | number, read: () => Value): Value {
  try { return read() } catch (error) { throw new Error(`${name}: ${(error as Error).message}`) }
}

export const list = <Value>(read: Reader<Value>): Reader<readonly Value[]> => (value) =>
  items(value).map((item, index) => part(index, () => read(item)))

/** An object with these fields. Others do no harm. */
export function record<Value extends object>(fields: { readonly [Name in keyof Value]-?: Reader<Value[Name]> }): Reader<Value> {
  const names = Object.keys(fields) as (keyof Value & string)[]
  return (value) => {
    const found = object(value)
    for (const name of names) part(name, () => fields[name](found[name]))
    return found as Value
  }
}

type Names<Union> = Union extends unknown ? keyof Union : never

/** An object with exactly one of these fields, which says what it is about. */
export const variant = <Union extends object>(
  fields: { readonly [Name in Names<Union>]: Reader<Extract<Union, Readonly<Record<Name, unknown>>>[Name]> },
): Reader<Union> => (value) => {
  const found = object(value)
  const [name, ...more] = Object.keys(found)
  if (name === undefined || more.length > 0 || !Object.hasOwn(fields, name)) throw mismatch(`an object with ${Object.keys(fields).join(' or ')}`, value)
  part(name, () => fields[name as Names<Union>](found[name]))
  return found as Union
}
