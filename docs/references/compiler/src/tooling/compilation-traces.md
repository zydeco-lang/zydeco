# Compilation Traces

A finished artifact does not show how the compiler arrived at it.
`zydeco trace FILE` compiles a source root like the backends do, as far as SPSLow, and writes every program on the way.
Each part of a program leads back to the part it was made from, so a viewer can follow one expression
of the source through all steps.

```sh
zydeco trace lib/tests/core/loop-direct.zy
zydeco trace draft.zy --stdin --run --sps-passes normalize
```

With `--stdin`, the text comes from standard input and `FILE` need not exist.
The path still selects the folder that imports start from, so an editor can trace a draft before saving it.
With `--run`, every program is evaluated as well.
The [`zydeco-trace`](../../../../../lang/trace/src/lib.rs) crate records the trace,
and its [events](../../../../../lang/trace/src/event.rs) declare the format.
What a trace looks like on a screen is up to its reader.
The reader in [`editor/obyczm`](../../../../../editor/obyczm/README.md) shows it in Obyczm, side by side on one canvas.

## Events

A trace is a sequence of JSON objects, one on each line.
The field `event` tells them apart.

| Event | Content |
| --- | --- |
| `start` | The number of the format, the version of the compiler, and the source as the first program |
| `pass` | What one step of the compiler did to the last program: its `name`, `millis`, `remarks`, and `result` |
| `evaluation` | How the last program behaves |

The `result` of a pass takes one of four forms:

| Result | Meaning |
| --- | --- |
| `{"program": …}` | The next program |
| `"unchanged"` | The program is still the one before |
| `"accepted"` | The source is correct but leaves nothing to run, as a type does |
| `{"diagnostics": […]}` | The compiler rejects the program, and the trace ends here |

The trace of a value, such as a library that exports functions, ends with its core program,
because the compiler lowers only computations.
A rejected program has a complete trace, so the command succeeds.
It fails when it cannot read the source as text, a project file on the way is broken, or nobody takes the trace.
The number in `format` increases when an older reader would misread the output;
a new optional field or remark leaves it alone.

## Programs and Nodes

A program consists of its `language` (`source`, `core`, `sps`, or `sps-low`),
its `text`, and what is known about the text.
A range `[start, end]` selects a part of the text in UTF-16 units, as editors and browsers count.

The list `nodes` holds the values, patterns, stacks, and computations of the text, and in the source also the types.
Remarks and origins refer to a node by its position in this list.
Ranges are never empty, two of them are disjoint or nested, and the outer node comes first.
`size` counts the nodes of the whole program, including those that the text leaves out.

The list `names` holds every variable, procedure, and label in the order of the text.
Two names are the same variable exactly when their `symbol` numbers are equal, across all programs of a trace.
A variable therefore keeps its number when a pass copies it or closure conversion captures it.
A name that `binds` is where the variable gets its value, and the others mention it.

Checked nodes of the source and the core program carry their `type`, which is a kind for a type of the source.
Of the patterns in the source, only names have one.
A value or pattern of the core program also carries its `protocol`, as do `fix` and a computation with destructors.
An `…` ends a very long one. Later programs do not repeat them, because their nodes lead back to the core program.

## Origins

The `origin` of a node is the node of the previous program that it was made from.
Several nodes share an origin when a pass copies or expands it.
A node has no origin if the compiler introduced it, or made it from something that the previous text leaves out.

For a renamed variable, a pass notes the one that it stands for.
Nodes need no such note: each already carries a [site](../compiler-data.md)
that passes hand on to what they build from it.
Before each step, [`FragmentProgram::numbered`](../../../../../lang/stackir/src/history.rs) replaces the sites
by numbers of the nodes themselves, and the sites of the result are then the origins.
The history is thus exact even where a pass rebuilds the whole program.

A trace shows the traced file.
Other code appears as a name in guillemets, unless it is very short: `‹int/sub›` for a host operation,
`‹helper.zy:3›` for something from another file, and `‹…›` for something that the compiler cannot place.
When a pass brings such code into the file's own, by unfolding a library function
for example, its nodes are shown as well.
Their `place` says where they are from, and their origin is the name that stood for them.
When the program uses a value several times, the checker binds it in front of all uses.
This `let` belongs to the value or, if only the name of the value is from the file, to the name.

## Remarks

A result shows what changed, but not why, and an unchanged call does not show what was in the way.
A pass can attach a [remark](../../../../../lang/stackir/src/remark.rs) to a node of its input.
The remark names either the rule that the pass `applied` or the obstacle for which it `missed` one,
and its `message` explains it in one sentence.
Remarks about code that the text only names are left out.
The one exception is a decided comparison, because the author compares two numbers by calling a host operation:
its remark is about the name of that operation.

## Evaluations

An optimization must not change what a program does. With `--run`, each new program
that can exit runs once on the [interpreter for its language](../reference-interpreter.md#stack-programs)
with empty input, no arguments, and the same random numbers.
A trace is often made while its author still types, so a program gets neither files, raw memory, nor foreign code,
and it stops after a fixed number of steps or cells.

| Outcome | Meaning |
| --- | --- |
| `{"exit": …}` | The program exited with this status |
| `{"error": …}` | It ended with a runtime error, or a pass left a program that makes no sense |
| `{"exhausted": …}` | It was stopped because it took too many `steps` or `cells` |
| `{"refused": …}` | It was stopped before this host operation or foreign function |

`output` holds the first 64 KiB of the standard output, and `truncated` marks a longer one.
Two evaluations agree when their outcomes and outputs are equal.
Each program takes its own steps, however, and reaches the bounds at a different time.
An `exhausted` one therefore agrees with every other whose output begins with its own.
