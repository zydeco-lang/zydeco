# A small UTF-8 text interface

A scanner needs to advance through text.
A parser also needs to save a position and return part of the input.
Neither needs to choose an allocator or decide what happens on the first write.
This proposal keeps immutable `String` storage, adds byte access,
and puts a single read-only slice type `Str` in Zydeco source.
Construction and copy-on-write belong to separate libraries.

This is a design draft. The
[current scalar-indexed contract](../references/language/src/primitives-and-capabilities.md#text-and-raw-scalar-storage)
and [standard library](../../lib/std/text/package.zy) still apply.

## What to take from Rust

Rust separates a text invariant, a reference to text, and storage management.
The same separation works with different lifetime mechanisms.

| Rust | Responsibility | Proposed Zydeco counterpart |
| --- | --- | --- |
| [`str`](https://doc.rust-lang.org/std/primitive.str.html) | A dynamically sized sequence of valid UTF-8 bytes | The invariant of every `String` and `Str` |
| `&str` | Shared access to a byte range for a limited lifetime | A sealed library value `Str` keeping its source alive |
| [`String`](https://doc.rust-lang.org/std/string/struct.String.html) | An owned, growable UTF-8 buffer backed by `Vec<u8>` | An optional allocator-aware library buffer |
| [`Cow<'a, str>`](https://doc.rust-lang.org/std/borrow/enum.Cow.html) | Either `&'a str` or the owned type of `str`, namely `String` | A library choice between a view and separately managed storage |

A Zydeco string literal and a decoded string both have type `String`.
Each denotes a complete immutable value. Its operations resemble reading a Rust `&str`,
but a Zydeco value can escape its producer and keep its backing storage alive.
It carries neither a Rust borrow lifetime nor a growable buffer’s spare capacity.
Keep this type and the current literal and call representations.

Rust maps `str` to `String` through [`ToOwned`](https://doc.rust-lang.org/std/borrow/trait.ToOwned.html).
This lets `Cow<str>` start with a literal.
`Cow<String>` would borrow `&String`, requiring an existing buffer object.
Neither form belongs in the representation of every immutable string.

## Where the runtime boundary belongs

The [native representation](../../lang/host/src/string.rs) already provides a byte count and contiguous UTF-8.
Keep the managed or static object intact.
The [native collector](../references/compiler/src/native-runtime.md#safepoint-roots-and-control-stack)
relocates managed objects through payload bases.
An interior address cannot serve as the root for a substring.
A view instead keeps the original `String` as an ordinary traced value and holds two integer offsets.
The interpreter and Wasm can implement the same operations over their existing storage.

For read-only access, keep `string/byte_length` and add one checked load
to [the pure operations](../../lib/std/primitive/package.zy).
The proposed intrinsic signature is

```text
string/byte_at : Thk (forall (R : CType) .
  String -> Int -> Thk R -> Thk (UInt8 -> R) -> R)
```

For `0 <= i < byte_length(s)` it selects success with the exact octet, including a continuation byte.
Otherwise it selects failure before computing an address.
No pointer escapes, no content is copied, and the operation needs no memory capability.
Use the same contract for literals and dynamically produced strings.
For numeric decoding, supply exact widening `UInt8 -> Int` in the numeric layer.
The current [integer operations](../../lib/std/primitive/package.zy) lack that direct conversion.

The existing [`Bytes`](../references/library/src/memory/views-and-buffers.md#immutable-owners-and-source-bytes)
has a different storage contract.
Its allocations are retained until runtime teardown.
Routing every read through `bytes/from_string` would copy the input into that storage.
Rust’s `as_bytes()` motivates a read-only interpretation of the same bytes.
In Zydeco a byte iterator can use the checked load directly.
Keep `bytes/from_string` as an explicit export and `bytes/to_string` as a checked UTF-8 import.
Arbitrary bytes enter the text domain only after validation.

## One slice supports scanning and parsing

Seal `Str` in [the pure text library](../../lib/std/text/package.zy)
with private fields `(source : String, start : Int, end : Int)`.
Both offsets are absolute UTF-8 boundaries in `source`, with `0 <= start <= end <= byte_length(source)`.
A nested slice refers directly to the original source.
The fields describe logical state.
Their physical packing remains a compiler choice.

The following signatures describe the public operations, omitting outer thunks and `Ret` for value results.
All positions on `Str` are byte offsets relative to the receiving slice.

```text
string/as_str         : String -> Str
str/byte_length       : Str -> Int
str/is_empty          : Str -> Bool
str/is_char_boundary  : Str -> Int -> Bool
str/get               : Str -> Int -> Int -> Option Str
str/split_at          : Str -> Int -> Option (Str * Str)
str/uncons            : Str -> Option (Char * Str)
str/to_string         : Str -> String
```

`as_str` covers the complete string. `byte_length` subtracts the endpoints and `is_empty` compares them.
Following Rust’s [checked range access](https://doc.rust-lang.org/std/primitive.str.html#method.get),
`get v lo hi` selects bytes from `lo` inclusive to `hi` exclusive.

Check `0 <= lo <= hi <= end - start` before addition, since `Int` arithmetic wraps.
Zero and the length are boundaries. At an interior offset the byte must lie outside `0x80..=0xBF`.
Check both endpoints even for an empty interval.
`split_at` applies the same rule to a single cut.

Neither operation copies payload bytes. A small result can keep a large source alive.
`to_string` materializes a proper subrange into an independent string so callers can release the source.
The full range may reuse its source and an empty range may return the empty literal.

For `v = as_str "éλ🙂"`, the byte length is 8 and the boundaries are 0, 2, 4 and 8.

| Expression | Expected result |
| --- | --- |
| `get v 2 8` | A view of `"λ🙂"` |
| `get` on that view with `0 2` | A view of `"λ"` |
| `get v 8 8` | An empty view |
| `get v 1 1`, `get v 2 6` | Failure, an endpoint lies inside a scalar |
| `get v (-1) 2`, `get v 4 2`, `get v 0 9` | Failure, invalid bounds |
| `uncons v` | `Some ('é', view of "λ🙂")` |
| `uncons` on the empty view | `None` |

## Iteration in source

Rust’s [`Chars::as_str`](https://doc.rust-lang.org/std/str/struct.Chars.html#method.as_str) exposes the remaining slice.
Use that slice itself as the immutable traversal state.
A parser can save a `Str`, try a branch and reuse the original value on failure.
A token spanning two positions can be cut from the saved input using the number of bytes consumed on that branch.
A separate cursor type would duplicate this state.

Implement one private step in Zydeco. For an empty range take the end branch.
Otherwise read the leading octet at `start`.
With valid UTF-8 and checked endpoints the following cases are exhaustive.

| Leading byte `b` | Width | Initial code point bits |
| --- | ---: | --- |
| `00..=7F` | 1 | `b` |
| `C2..=DF` | 2 | `b mod 32` |
| `E0..=EF` | 3 | `b mod 16` |
| `F0..=F4` | 4 | `b mod 8` |

For each remaining octet `x`, compute `cp = cp * 64 + (x mod 64)` and use `char/from_codepoint`.
The success continuation receives the character and the next byte position.
A failed load or conversion inside a nonempty validated range indicates an invariant violation.
Only `start == end` denotes exhaustion.
This decoder assumes validated input and cannot validate an arbitrary `Bytes` buffer.

Derive `uncons` by packaging the suffix. For a complete scan, use the private step directly
in a tail loop with `source`, the current offset, `end` and an accumulator.
Follow the existing [`list/fold_left`](../../lib/std/data/package.zy) argument order.

```text
str/fold_left : Thk (forall (A : VType) . Str -> A -> Thk (A -> Char -> Ret A) -> Ret A)
str/fold_char_indices : Thk (forall (A : VType) .
  Str -> A -> Thk (A -> Int -> Char -> Ret A) -> Ret A)
```

The indexed variant reports each leading byte position relative to the initial view.
On `"éλ🙂"` it reports `(0, é), (2, λ), (4, 🙂)`.
Derive scalar count by folding, and scalar lookup by advancing until the requested ordinal or the end.
There is no constant-time scalar subscript.
A scanner can accumulate count and checksum together without a length pass.
A parser can stop early with `uncons`.
Neither needs a `List Char`.

## Keep construction and mutation separate

Producing a new flat string requires access to its destination storage.
Keep the existing `append` and `char/to_string` producers for now.
For explicit materialization replace the two host split operations with one checked `copy_range(source, lo, hi)`
that accepts absolute byte boundaries and copies only that range.
Use the same rejection rules as `get`, including for direct intrinsic calls.
A native helper must root the source across allocation and reload it before copying.
Searching for a separator and deciding which pieces to keep belong in source.
The read-only path needs no materialization primitive.

For a future growable owner, let a library choose the allocator, capacity and release protocol.
A batch constructor can sum checked byte lengths, reserve once and fill an initialized prefix.
Publishing immutable text requires validation or a construction invariant,
plus a copy or an exclusive transfer of storage.
The existing [manual buffer](../../lib/std/memory/buffer.zy) has duplicable handles and unsafe mutation.
It does not establish exclusive transfer to a managed `String`.

A source library could model copy-on-write as `View Str | Owned Buffer`. An unchanged operation can return
the original view. The first edit of a view copies only its selected bytes into a private buffer.
An edit of an owned value may reuse storage only with evidence of exclusive access.
With ordinary duplicable handles, copy before mutation or require an explicit unsafe ownership protocol.
The sum tag alone provides no such evidence.
A mutable buffer also needs a lifetime or snapshot rule before it can expose immutable text.
This policy adds no flag, reference count or write check to `String`.

## Implementation and evaluation

1. Introduce the checked load and numeric widening.
   Implement `Str`, slicing and iteration in source.
   Preserve the existing scalar meaning of `string/length`, `string/get` and `string/split_at`.
   In particular `string/get s 1` yields the second scalar while `str/get v 1 2` requests a byte range.
   Implement both emptiness checks using byte lengths.
2. Move scalar operations and splitting into source.
   Translate scalar split positions to byte boundaries before materializing the two results.
   Migrate direct primitive callers and remove superseded host entries together.
   Keep equality as a candidate for bulk comparison.
   Integer parsing is a separate numeric concern.
3. Compare the [scanner](../../bench/suites/memory-functors/utf8-scanner/scan.zy)
   and [backtracking parser](../../lib/tests/monadic/cbpv-monadic.zy) with their current versions.
   Preserve scalar error positions separately when the parser reports them.
   Exercise the same inputs on the interpreter, native and Wasm, including empty input,
   embedded NUL, combining marks and four-byte characters.
   Reject truncated, overlong and surrogate encodings at import.
   Stress native collection while only a nested view remains live.
   Test static literals and heap strings, including materialization across a collection.

The target for a single traversal is linear byte work and no copied suffix payloads.
Benchmark elapsed time, host transfers and allocated bytes independently
against the [previous scanner study](../evaluations/2026-12-18-utf8-scanner/README.md).
Checked loads may cross the host boundary up to four times per scalar.
If that dominates, compare compiler inlining or a fused decode of the same source step
before extending the public primitive interface.
The model makes no assumption that a slice record or a continuation is allocation-free.
