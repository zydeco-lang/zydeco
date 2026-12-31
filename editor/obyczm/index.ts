/** Shows in Obyczm what `zydeco trace` records. */

import { choice, defineExternal, highlight, plan } from '@miorin/obyczm'
import { SOURCE } from './src/lexicons.ts'
import { OPTIMIZATIONS, readTrace } from './src/read.ts'

const PROLOGUE = `param (/process; builtin) : @(import("lib/std/builtin.zy")) in
let (/numeric) = @(import("lib/std/primitive/package.zy")) in
let int = numeric/int in
`

export default defineExternal({
  id: 'zydeco',
  title: 'Zydeco',
  summary: 'The Zydeco compiler itself, from source to closed stack-passing code.',
  program: '../../target/release/zydeco',
  // The root of the repository, so that programs and examples find the standard library.
  takes: { kind: 'stdin', name: 'main.zy', files: { folder: '../..', endings: ['.zy', '.zydeco'] } },
  controls: {
    plan: plan('Optimizations', OPTIMIZATIONS, [
      { title: 'Default', plan: ['normalize', 'localize', 'specialize', 'contify', 'normalize', 'localize'] },
      { title: 'Normalize only', plan: ['normalize'] },
    ]),
    fragment: choice('Branches', { br: 'Share the stack', dup: 'Copy the stack', full: 'Name every frame' }, 'br'),
  },
  examples: [
    {
      title: 'A loop with a join',
      source: `-- Both branches of "step" continue in the same place. Which pass finds that out?
${PROLOGUE}let fix loop (i : Int) (acc : Int) : OS =
  ! int/eq OS i 0
    { ! process/exit acc }
    {
      do step <- ! int/lt (Ret Int) i 50 { ret 1 } { ret 2 };
      do i' <- ! int/sub i 1;
      do acc' <- ! int/add acc step;
      ! loop i' acc'
    }
in
! loop 100 0
`,
    },
    {
      title: 'Factorial',
      source: `-- The product waits for the inner call, so every call needs a continuation.
${PROLOGUE}let fix fact (n : Int) : Ret Int =
  ! int/lt (Ret Int) n 2
    { ret 1 }
    {
      do m <- ! int/sub n 1;
      do rest <- ! fact m;
      ! int/mul n rest
    }
in
do result <- ! fact 5;
! process/exit result
`,
    },
    {
      title: 'Unary numbers',
      source: `param (/process; builtin) : @(import("lib/std/builtin.zy")) in
begin
  def Nat : VType =
    data
    | +Z : Unit
    | +S : Nat
    end
  that
  def fix add (x : Nat) (y : Nat) : Ret Nat =
    match x
    | +Z() => ret y
    | +S(x) => ! add x +S(y)
    end
  that
  do n <- ! add +S(+S(+Z())) +S(+Z());
  match n
  | +Z() => ! process/exit 1
  | +S(_) => ! process/exit 0
  end
end
`,
    },
    {
      title: 'Higher order',
      source: `-- Thunks are values. What is left of these functions after normalization?
${PROLOGUE}let ! twice (f : Thk (Int -> Ret Int)) (x : Int) : Ret Int =
  do y <- ! f x;
  ! f y
in
let ! step (x : Int) : Ret Int = ! int/add x 3 in
do result <- ! twice step 4;
! process/exit result
`,
    },
  ],
  highlight: (text) => highlight(text, SOURCE),
  // `--run` interprets the versions of the program for a moment, without files, raw memory, or foreign code.
  command: (file, { plan: passes, fragment }) => [
    'trace', file, '--stdin', '--run', '--sps-passes', passes.length > 0 ? passes.join(',') : 'none', '--sps-fragment', fragment,
  ],
  read: readTrace,
})
