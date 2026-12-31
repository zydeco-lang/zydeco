import type { Lexicon } from '@miorin/obyczm'

const words = (role: Lexicon['words'][string], ...items: readonly string[]) => Object.fromEntries(items.map((word) => [word, role]))

/** One character. A character above U+FFFF takes two units of a string. */
const CHARACTER = /'(?:[\uD800-\uDBFF][\uDC00-\uDFFF]|\\u\{[^'\n]*\}|\\.|[^\\\n])'/

export const SOURCE: Lexicon = {
  rules: [
    [/--.*/, 'comment'],
    // Zydeco nests these, and a pattern cannot count. A comment inside of another one ends both here.
    [/\/-[\s\S]*?-\//, 'comment'],
    [/"(?:[^"\\]|\\.)*"?/, 'constant'],
    [CHARACTER, 'constant'],
    [/[+-]?[0-9][0-9A-Za-z_.]*/, 'constant'],
    [/\+[A-Z][A-Za-z0-9_'?+*\-=~]*|\.[a-z][A-Za-z0-9_'?+*\-=~]*/, 'label'],
    [/#[A-Za-z_][A-Za-z0-9_'?+*\-=~]*/, 'label'],
    [/[A-Z][A-Za-z0-9_'?+*\-=~]*/, 'type'],
    [/[a-z_][A-Za-z0-9_'?+*\-=~]*/, 'name'],
    [/=>|->|~>|<-|\|>|<\||::|[=:!/|+*.]/, 'operator'],
    [/[()[\]{},;@]/, 'punctuation'],
  ],
  words: {
    ...words('keyword', 'end', 'begin', 'data', 'codata', 'as', 'def', 'let', 'param', 'val', 'in', 'that', 'do', 'ret', 'fn', 'pi',
      'fix', 'match', 'comatch', 'forall', 'sigma', 'exists', 'pack', 'where', 'is', 'seal'),
    ...words('instruction', 'import', 'intrinsic', 'builtin', 'package'),
  },
}

/** The languages that the compiler prints. Variables have no rule, because the trace says where they are. */
export const PRINTED: Lexicon = {
  rules: [
    // `‹int.zy:12›` stands for code of another file.
    [/‹[^›]*›/, 'comment'],
    [/<[a-z]+:[^>]*>|@\(intrinsic\([^)]*\)\)|ffi\[[^\]]*\]/, 'instruction'],
    [/"(?:[^"\\]|\\.)*"?/, 'constant'],
    [CHARACTER, 'constant'],
    // Core prints what kind of constant follows.
    [/(?:Integer|String|Char|Float)(?=\()/, 'plain'],
    [/[+-]?[0-9][0-9A-Za-z_.]*/, 'constant'],
    [/(?:Thk|Ret)(?=\()/, 'type'],
    [/\+?[A-Z][A-Za-z0-9_'?+*\-=~]*(?=\()|\+[A-Z][A-Za-z0-9_'?+*\-=~]*|\.[a-z][A-Za-z0-9_'?+*\-=~]*/, 'label'],
    [/[A-Z][A-Za-z0-9_'?+*\-=~]*/, 'type'],
    // `compare int/eq(…)`
    [/[a-z][a-z0-9]*\/[a-z0-9_/-]+/, 'instruction'],
    [/[a-z_][A-Za-z0-9_-]*/, 'name'],
    [/=>|->|<-|::|[=:!@|]/, 'operator'],
    [/./, 'punctuation'],
  ],
  words: {
    ...words('keyword', 'let', 'in', 'fix', 'rec', 'kont', 'case', 'cocase', 'compare', 'end', 'letproc', 'label', 'jump', 'closed', 'load',
      'store', 'as', 'block', 'closure', 'continuation', 'pack-closure', 'pack-continuation', 'open-closure', 'open-continuation',
      'match-product', 'result', 'environment', 'fn', 'do', 'ret', 'match', 'comatch', 'forall', 'codata', 'cont'),
    ...words('constant', 'true', 'false'),
    ...words('label', 'arg', 'tag'),
  },
}
