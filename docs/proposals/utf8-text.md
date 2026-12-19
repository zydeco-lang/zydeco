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

## Which operations require compiler support?

Keep the current literal types, the immutable flat representation and the guarantee
that every `Char` is a Unicode scalar.
Three of the [eleven operations](../../lang/abi/src/builtin.rs) depend on these representations.
Add one checked byte load for source algorithms.
Creating a new flat value also needs a trusted way to publish text, already present in the memory interface.

The distinction is about what source programs can express.
A primitive can lower to a load or a checked conversion without a host call.
Conversely a source algorithm may compile to a bulk operation without making that operation part of the language.
The table covers the `String` and `Char` operations in [the primitive package](../../lib/std/primitive/package.zy).
Literals, numeric rendering, I/O and foreign value exchange continue to use the same valid representations.

| Current operation | Final home | Implementation and observable behavior |
| --- | --- | --- |
| `string/byte_length` | Primitive | Read the encoded size of a whole value, including embedded NUL bytes. |
| `char/codepoint` | Primitive | Project a `Char` to its exact nonnegative `Int` value. |
| `char/from_codepoint` | Primitive | Construct `Char` only for `0..=0x10FFFF` excluding `0xD800..=0xDFFF`. |
| `string/length` | Source | Count leading bytes in validated text. No need to construct each `Char`. |
| `string/get` | Source | Reject negative indices, advance to the scalar ordinal and decode there. The end index fails. |
| `string/eq` | Source | Compare byte lengths and octets, stopping at the first mismatch. No normalization. |
| `string/parse_int` | Source | Parse signed decimal in the numeric library using the byte reader. |
| `string/split_at` | Source with publication | Locate a scalar boundary, accepting both endpoints. Materialize the two ranges only for the whole-string API. |
| `string/split_once` | Source with publication | Find the first matching scalar, exclude its entire encoding and allow empty pieces. Absence selects failure. |
| `string/append` | Source with publication | Place two ranges consecutively with a checked total size. |
| `char/to_string` | Source with publication | Encode one scalar into one to four octets and publish the initialized bytes. |

The runtime knows how to read a `String` and construct an abstract `Char`.
Ordinary integer tests alone cannot produce that typed value.
Keep the check and construction together so direct intrinsic calls cannot forge a surrogate.
Test the full `Int` before narrowing, including values above `0xFFFFFFFF`.
The [interpreter](../../lang/dynamics/src/impls.rs) distinguishes character and integer literals even
when the [native implementation](../../runtime/clif.rs) can reuse the same tagged bits.
With these boundaries, decoding uses `from_codepoint` and encoding uses `codepoint`.
Neither needs the other text algorithm.

Match the [existing parser](../../lang/host/src/string.rs) on an optional ASCII sign followed
by one or more ASCII digits.
Reject whitespace, separators, trailing bytes and values outside the
[machine integer range](../references/language/src/primitives-and-capabilities.md#scalar-ranges-and-conversions).
Accumulate a nonpositive `n` from zero so the most negative `Int` remains representable.
Set `limit` to `Int.MIN` for a minus sign and `-Int.MAX` otherwise.
For each digit `d`, reject `n < limit / 10` before multiplication, with division truncating toward zero.
Then reject `10 * n < limit + d` before setting `n = 10 * n - d`.
Negate the result only for a positive sign or no sign.
This avoids relying on overflow detection after wrapping arithmetic.

## Reading managed storage

The [shared representation](../../lang/host/src/bytes.rs) already provides a byte count and contiguous storage.
[`ByteArray`](../references/language/src/primitives-and-capabilities.md#managed-byte-arrays)
now provides the checked load for arbitrary binary data.
A read-only `String` projection to `ByteArray` could reuse that operation without copying
if the interpreter can also share storage.
The types remain distinct today. Keep the managed or static object intact.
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
A count alone needs only a byte loop that skips continuation bytes.
For scalar lookup, advance until the requested ordinal or the end.
There is no constant-time scalar subscript.
A scanner can accumulate count and checksum together without a length pass.
A parser can stop early with `uncons`.
Neither needs a `List Char`.

## Constructing and materializing text

A view already has a live owner. Only a caller requesting an independent `String` needs to publish bytes.
Use the existing [raw memory interface](../../lib/std/builtin/memory/raw.zy) as the baseline for all producers.
In particular, omit the previously considered `string/copy_range` intrinsic.
A range is one input to the same construction algorithm that handles multiple pieces.

### One publication boundary

`memory/to_string` takes a caller-established readable, initialized address range.
The [interpreter](../../lang/dynamics/src/memory.rs), [native host](../../runtime/clif_memory.rs)
and [Wasm host](../../lang/host/src/wasm.rs) validate UTF-8 and copy valid input into an independent string.
Invalid text reports `InvalidEncoding`.
Bounds, lifetime and initialization are obligations of the caller.
This operation bridges unmanaged memory and a language value.
Even if a library validates its inputs, a direct call must still protect the invariant relied on
by unchecked runtime readers.

| Producer | How to obtain the bytes |
| --- | --- |
| Existing initialized raw range or `Bytes` | Import the selected range directly while its owner is live. |
| Existing `Buffer` | Inside the buffer module, import its initialized prefix. Keep ownership with the caller for a snapshot. |
| Proper `Str` subrange | Copy `end - start` octets from the rooted source into temporary storage. |
| `append` or `concat` | Sum the byte lengths once, then write the pieces in order without intermediate strings. |
| `char/to_string` or `from_chars` | Compute UTF-8 widths and emit leading and continuation bytes into the common destination. |

For encoding, choose widths at `0x80`, `0x800` and `0x10000`.
For a multibyte scalar emit the low six-bit groups as `0x80 + group` from right to left,
then add the remaining high bits to `0xC0`, `0xE0` or `0xF0`.
Use a checked numeric `Int` to `UInt8` conversion for stores, alongside the widening operation used for reads.
Both conversions belong to general numeric support.

When the bytes are scattered, implement the following sequence inside the library.

1. Check each nonnegative length against `Int.MAX - total` before adding.
   Check target layout limits before writing.
   Return the empty literal for an empty result and reuse an unchanged whole string when possible.
2. Request exactly `total` bytes at alignment 1 from the [chosen allocator](../../lib/std/memory/allocation.zy).
   Track the initialized prefix.
   Use `store_u8` for generated bytes and `memory/copy` only between valid unmanaged ranges.
   Read managed input via `byte_at` and keep the original reference live.
3. Require the prefix to equal `total` before calling `memory/to_string`.
   Pass only that prefix, never spare capacity or padding.
   A validation error publishes no value.
4. On every normal exit after allocation, including fill and import failures, release the original base once
   through the same allocator with its original size and alignment before invoking any client continuation.
   Report cleanup failure separately and never retry a potentially completed release.
   Allocation failure before obtaining a base requires no release.

Keep the write loop private.
[Ordinary thunks](../references/library/src/memory/manual-memory.md#unsafe-obligations) may escape,
be dropped or run more than once.
A public fill callback handed an `Addr` could duplicate a completion or retain an alias.
The safe surface accepts data, such as a list of views, and owns all writes.
A custom allocator must satisfy the allocation and release contract.
No managed pointer goes into raw storage.

The reverse direction can use `byte_at` to fill [retained bytes](../../lib/std/text/bytes.zy) directly
when an explicit export is requested.
Avoid `memory/from_string` as temporary access to a managed input.
It creates a retained copy. Likewise `buffer/unsafe/finish_heap` publishes retained `Bytes` until teardown.
Neither path transfers an allocation into the collector.

### Where to supply memory

[Pure text](../../lib/std/text/package.zy) currently has no provider.
Leave views, searching, decoding and equality there.
Delegate `string/parse_int` to a numeric function over the primitive byte reader
so the numeric module needs no dependency on the text library.
Put materializing operations in a source module parameterized by the narrow `MemoryBuiltin`
and instantiate it beside the byte library in [standard library assembly](../../lib/std/std.zy).
The `str/to_string` signature above describes the assembled interface.
Pass a view to the constructor through a read-only range eliminator supplied by the sealing module.
It can expose the original `String` and validated offsets without exposing a way to forge a `Str`.
`Str` itself stays independent of the allocator. A provider-free consumer such
as the [search test helper](../../lib/tests/effects/nondet-test-basis.zy) can take an `append` function
from its caller without acquiring raw memory access.

For example, an allocator-aware constructor can consume a list of views through the following proposed type.

```text
try_concat : Thk (forall (R : CType) .
  Alloc -> List Str -> Thk (Fault -> R) -> Thk (String -> R) -> R)
```

Share the internal write loop with the single-range and two-range constructors so neither has to build a list.
Distinguish size overflow, layout, allocation and encoding errors.
Preserve the existing `Ret String` contract for ordinary construction
and the existing optional branches for absent splits.
Resource exhaustion must follow the runtime allocation failure policy.
It must never turn into an empty string, a missing delimiter or invalid UTF-8.
The current [native managed allocator](../../runtime/clif.rs) terminates on exhaustion.
A raw allocator can report failure.
Retire the old producers only once this difference has a defined and tested mapping on each target.

### Cost of the baseline and direct construction

For an output of `N` bytes assembled from pieces, the baseline writes `N` bytes into scratch,
validates them and copies `N` bytes into the result.
Peak payload includes both buffers. A preexisting raw range skips scratch.
The [native append helper](../../runtime/clif.rs) already writes both inputs directly to one result.
Keep that cost as a target for lowering.
A semantic implementation in source alone proves no speedup.

First try fusing a private, fully initialized temporary with its only import.
A direct implementation must check sizes, root every live source and continuation, allocate an opaque result,
reload relocated sources, fill without exposing an interior pointer and publish only after establishing UTF-8 validity.
Validate unknown bytes.
For proven scalar encodings and whole valid ranges, the compiler may discharge validation statically.
Do not elide observable custom allocator calls or change failure results.
If a safepoint, escaping alias or callback prevents this reasoning, keep the copy.

The reusable part is allocation, initialization and immutable publication.
Today the GC object header, length prefix, static literal representation and Wasm arena all belong to the backend.
Casting a raw allocation to `String` would bypass them.
Keep the final checked text import specialized.
`memory/to_byte_array` now copies an initialized span into an immutable managed value.
Direct initialization still needs a protocol for rooting, exclusive writes and final validation.
Avoid a public operation accepting an arbitrary result type or exposing uninitialized managed storage.

### A runnable check of the existing boundary

This test writes `C3 A9`, expects [error code 2](../../lang/machine/src/memory.rs)
for the truncated prefix, then imports both bytes.
Overwriting and freeing the temporary before comparing the result tests independence.
The test uses the current API. Save it as `publication.zy` and run `zydeco test publication.zy -t all`.

```zydeco
@[package(test(of(/std)))]
param (/process; /memory_ops) : @(import(/std/builtin)) in
let (/numeric; /text) = @(import(/std/primitive/ops)) in
let (/memory; /scalar) = memory_ops in
let fail = { fn (_ : Int) => ! process/exit 1 } in
! memory/allocate OS 2 1 fail {
  fn base =>
    let ! release (done : Thk OS) : OS = ! memory/free OS base 2 1 fail done in
    let reject = { ! release { ! process/exit 2 } } in
    let unexpected = { fn (_ : Int) => ! reject } in
    do second <- ! memory/offset base 1;
    ! scalar/uint8/store_le OS base 195 {
      ! scalar/uint8/store_le OS second 169 {
        ! memory/to_string OS base 1 {
          fn code =>
            ! numeric/int/eq OS code 2 {
              ! memory/to_string OS base 2 unexpected {
                fn result =>
                  ! memory/fill OS base 2 0 {
                    ! release {
                      ! text/string/eq OS result "é" { ! process/exit 0 } { ! process/exit 3 }
                    }
                  }
              }
            } reject
        } { fn _ => ! reject }
      }
    }
}
```

## Ownership policies in libraries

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

1. Introduce the checked byte load and numeric conversions.
   Implement `Str`, iteration and the four read-only source algorithms.
   Preserve the scalar meaning of `string/length`, `string/get` and `string/split_at`.
   In particular `string/get s 1` yields the second scalar while `str/get v 1 2` requests a byte range.
   Implement both emptiness checks using byte lengths.
2. Exercise temporary construction through the existing memory capability before replacing direct producers.
   Test exact capacity, empty output, rejected allocation, overflow before allocation,
   cleanup on error and snapshots with unused capacity.
   Compare copied bytes, retained bytes and managed allocations separately.
   Check integer extrema, their out-of-range neighbors, surrogate boundaries and four-byte round trips.
   Migrate primitive callers, ABI entries, all three implementations and their tests together for each removal.
   Keep public results and failure continuations unchanged.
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
