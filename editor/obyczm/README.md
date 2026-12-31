# Zydeco for Obyczm

[Obyczm](https://github.com/miorin-chan/obyczm) shows a program at every step
of its compilation, side by side on one canvas.
This package teaches it to read [`zydeco trace`](../../docs/references/compiler/src/tooling/compilation-traces.md),
which records the source, Core, stack-passing code, and closed code, what each pass changed,
and what every version of the program computes.

## Start

Obyczm expects a release build of Zydeco.
With a checkout of Obyczm next to this repository:

```sh
cargo build --release --bin zydeco
cd ../obyczm
pnpm install
npm run dev -- ../zydeco/editor/obyczm
```

The page opens the programs of this repository under **Files** and runs the compiler anew after every edit.
Pass `--program zydeco=PATH` for another binary, or `--folder zydeco=PATH` for programs elsewhere.

## Development

[index.ts](index.ts) describes the compiler to Obyczm: its options, its examples, and the command to run.
[src/events.ts](src/events.ts) mirrors the format of a trace,
and [src/read.ts](src/read.ts) turns one into what the page shows.
When the format changes, change its number on both sides.

```sh
pnpm install
pnpm check
```

The types and the tests also use the checkout of Obyczm next to this repository.
