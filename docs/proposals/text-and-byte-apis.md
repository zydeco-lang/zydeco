# Text and byte library roadmap

Use this page to resume the library work across sessions.
Check the [current contracts](../references/library/src/memory/views-and-buffers.md)
and the public exports before selecting a batch.
Update the table when a batch lands, link its contract and tests, and keep the remaining choices here.

The baseline is Zydeco `65b4b6cb` and the stable Rust 1.100.0 APIs
for [str](https://doc.rust-lang.org/1.100.0/std/primitive.str.html),
[String](https://doc.rust-lang.org/1.100.0/std/string/struct.String.html)
and [byte slices](https://doc.rust-lang.org/1.100.0/std/primitive.slice.html).
Rust supplies examples and differential test cases.
Zydeco keeps immutable managed storage, sealed views, explicit failure
and [checked UTF-8 construction](../references/library/src/memory/views-and-buffers.md#whole-string-operations).
The [remaining design work](utf8-text.md) concerns copying, ownership and performance.

## Scope and dependencies

P0 establishes shared read operations. P1 serves common consumers.
A through H are implemented. G and H extend the pure view APIs.
E and F share checked sizing, writing and release.
Window validation and managed imports enforce the different guarantees for shared views and independent snapshots.

| Batch | Priority | State | Depends on | Scope |
| --- | --- | --- | --- | --- |
| A | P0 | Implemented | Checked byte windows | Text comparison, prefix and suffix handling, forward and reverse search, one-shot splits |
| B | P0 | Implemented | Shared comparison helper and existing slices | Byte endpoints, splits, comparison and membership, text boundary rounding |
| C | P1 | Implemented | A | Directional, limited, inclusive and terminator splits, matches, match indices and lines |
| D | P1 | Implemented | Byte reads only | ASCII classification, case-insensitive comparison, trimming and ASCII whitespace splitting |
| E | P1 | Implemented | Existing materialization, A for replacement, D for ASCII conversion | Repeat, replace, replacen and ASCII case conversion with checked construction |
| F | P1 | Implemented | Byte windows, managed imports, D for ASCII conversion | Independent byte snapshots, validated shared text, binary repeat and ASCII case conversion |
| G | P2 | Implemented | A and B, numeric parsing | Optional and repeated affix removal, circumfix removal and integer parsing on views |
| H | P2 | Implemented | B | Windows, forward and reverse chunks, exact chunks, grouping and predicate splits |

## Implemented foundation

[Whole-string operations](../references/library/src/memory/views-and-buffers.md#whole-string-operations)
now reuse these views, the checked decimal parser and the shared materializer.
The [boundary tests](../../lib/tests/std/whole-string.zy) cover scalar indexing, UTF-8 encoding and splitting.

A and B share the [bounded byte search](../../lib/std/data/byte-search.zy).
Keep the implementation behind the sealed view APIs.
The [range tests](../../lib/tests/std/byte-search.zy) exercise both directions and invalid bounds.
The existing [split tests](../../lib/tests/std/str-split.zy) also cover shared fields
and reconstruction with `str/join`.

- A follows the [text search contract](../references/library/src/memory/views-and-buffers.md#searching-text-views).
  Run the [search examples](../../lib/tests/std/str-search.zy) for empty patterns, overlapping matches,
  shared results and relative UTF-8 byte offsets.
- B follows the [byte window](../references/library/src/memory/views-and-buffers.md#managed-byte-slices)
  and [boundary rounding](../references/library/src/memory/views-and-buffers.md#checked-byte-ranges) contracts.
  Run the [binary examples](../../lib/tests/std/byte-slice-ops.zy) and the text search examples together.
- C follows the [match traversal contract](../references/library/src/memory/views-and-buffers.md#traversing-matches).
  Check [matches](../../lib/tests/std/str-matches.zy)
  and [directional splits and lines](../../lib/tests/std/str-fields.zy), including reverse overlap,
  bounded output and CRLF.
- D follows the
  [ASCII contract](../references/library/src/memory/views-and-buffers.md#ascii-operations-on-both-view-types).
  Run the [ASCII view tests](../../lib/tests/std/ascii-views.zy) over the entire byte domain, including VT and FF.
- E follows the
  [construction](../references/library/src/memory/views-and-buffers.md#repetition-ascii-conversion-and-byte-snapshots)
  and [replacement](../references/library/src/memory/views-and-buffers.md#replacing-text) contracts.
  Run [transformations](../../lib/tests/std/view-transform.zy), [replacement](../../lib/tests/std/str-replace.zy)
  and [allocator failures](../../lib/tests/std/str-to-string.zy) together.
- F distinguishes [shared UTF-8 views](../references/library/src/memory/views-and-buffers.md#validating-a-byte-window)
  from [independent snapshots](../references/library/src/memory/views-and-buffers.md#copying-a-byte-window-to-text).
  Compare [subwindows](../../lib/tests/std/byte-slice-utf8.zy) against whole-array validation,
  and run the transformation and allocator tests above for the binary and text import paths.
- G follows the
  [affix and integer parsing contract](../references/library/src/memory/views-and-buffers.md#removing-affixes-and-parsing-integers).
  Run the [affix tests](../../lib/tests/std/view-affixes.zy) on both view types and the
  [parser comparison](../../lib/tests/std/str-parse-int.zy) on nested windows and whole strings.
- H covers [windows and chunks](../references/library/src/memory/views-and-buffers.md#byte-windows-and-chunks)
  and [predicate splits](../references/library/src/memory/views-and-buffers.md#splitting-bytes-by-predicate).
  Run the [chunk tests](../../lib/tests/std/byte-chunks.zy) for width and remainder handling
  and the [predicate tests](../../lib/tests/std/byte-split.zy) for grouping, scan order and early termination.

## Verification and Deferred Work

Test both pure package imports and the assembled library.
Compare compatible behavior with Rust and test deliberate differences separately.
Run each affected example with `zydeco test <path> -t all` and keep the shared search,
window and split regressions passing.

Defer mutable or growable storage until ownership and alias rules exist.
Unicode properties and full case mapping need a data version and update process.
UTF-16, lossy decoding and escaping need consumer-specific contracts.
Raw pointers and provenance queries need lifetime or identity guarantees.
Fixed arrays, generic sorting and iterator or pattern abstractions belong with their respective collection designs.
