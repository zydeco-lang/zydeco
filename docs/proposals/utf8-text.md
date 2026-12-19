# UTF-8 construction and traversal costs

[Whole-string algorithms](../references/library/src/memory/views-and-buffers.md#whole-string-operations) now live
in Zydeco source.
The [language boundary](../references/language/src/primitives-and-capabilities.md#text-and-raw-scalar-storage)
keeps the immutable UTF-8 representation and checked scalar construction.
The [library roadmap](text-and-byte-apis.md) records the completed API batches.

The open questions concern copying during publication, ownership of a future growable buffer
and the cost of scanning shared text.
A parser can save a `Str`, try a branch and reuse the original value on failure.
A token spanning two positions can be cut from the saved input using the number of bytes consumed.
A scanner can count and hash scalars without a separate length pass.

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

## Cost of the baseline and direct construction

The [shared materializer](../../lib/std/text/materialize.zy) accepts data and keeps its writers private.
A public callback with a raw address could retain an alias or duplicate a completion.
The [fault tests](../../lib/tests/std/str-to-string.zy) exercise allocation rejection,
import failure and release failure, including simultaneous faults.
Any optimization must preserve those outcomes.

For an output of `N` bytes assembled from pieces, the baseline writes `N` bytes into scratch,
validates them and copies `N` bytes into the result.
Peak payload includes both buffers. A preexisting raw range skips scratch.
The previous native append helper filled one result directly.
Use that cost as a target for lowering.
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

The [managed initialization experiment](../evaluations/2026-12-19-managed-init/README.md) tests a runtime operation
on two immutable byte ranges.
It keeps every allocator-aware call on the original path.
Append benefited on both targets. The 256-byte Wasm delimiter split regressed in every paired round,
so the measurements support evaluating individual call sites separately.

## Checking publication

The [managed import](../references/library/src/memory/views-and-buffers.md#materializing-an-independent-string)
validates and copies an initialized span.
Keep this check for arbitrary bytes even when a source algorithm can establish valid UTF-8 for its own output.
Avoid `memory/from_string` as temporary access to a managed input.
It creates a retained copy. Likewise `buffer/unsafe/finish_heap` publishes retained `Bytes` until teardown.

This test writes `C3 A9`, expects [error code 2](../../lang/machine/src/memory.rs)
for the truncated prefix, then imports both bytes.
Overwriting and freeing the temporary before comparing the result tests independence.
The test uses the current API. Save it as `publication.zy` and run `zydeco test publication.zy -t all`.

```zydeco
@[package(test(of(/std)))]
param (/process; /memory_ops) : @(import(/std/builtin)) in
let (/numeric) = @(import(/std/primitive/ops)) in
let (/string) = @(import(/std/text)) in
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
                      do same <- ! string/eq result "é";
                      match same
                      | +True() => ! process/exit 0
                      | +False() => ! process/exit 3
                      end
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

## Evaluation

The [whole-string measurements](../evaluations/2026-12-19-whole-string/README.md) compared the one-pass
[scanner](../../bench/suites/memory-functors/utf8-scanner/scan.zy) with its former indexed loop.
The [lowering study](../evaluations/2026-12-19-text-lowering/README.md) holds the algorithm fixed
to isolate direct reads and range copying.
Evaluate a shared-input [backtracking parser](../../lib/tests/monadic/cbpv-monadic.zy)
against the current whole-string implementation.
Preserve scalar error positions separately when the parser reports them.
Exercise empty input, embedded NUL, combining marks and four-byte characters on all three backends.
Keep nested views live across collections.
Compare copied bytes, retained bytes and managed allocations separately, including snapshots with unused capacity.

The target for a single traversal is linear byte work and no copied suffix payloads.
Benchmark elapsed time, host transfers and allocated bytes independently
against the [previous scanner study](../evaluations/2026-12-18-utf8-scanner/README.md).
The compiled targets now perform checked loads and scalar construction directly.
The [allocation census](../evaluations/2026-12-19-allocation-sites/README.md) traced repeated callback construction
to byte access and scalar validation.
Static records remove their heap allocations.
[Matching continuations](../evaluations/2026-12-19-callback-returns/README.md) now receive the tag
and payload of eligible callback results directly.
Accumulator pairs dominate the remaining 128-byte window allocation.
Compare source inlining and a fused decode before extending the public primitive interface.
The model makes no assumption that a slice record or a continuation is allocation-free.
