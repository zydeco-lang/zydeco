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
and the existing [UTF-8 construction plan](utf8-text.md).

## Scope and dependencies

P0 establishes shared read operations.
P1 serves common consumers. P2 depends on concrete usage.
A and B are implemented. C and D can proceed independently.
For E and F, the ASCII conversions depend on D, while repeat and snapshots can proceed separately.

| Batch | Priority | State | Depends on | Scope |
| --- | --- | --- | --- | --- |
| A | P0 | Implemented | Checked byte windows | Text comparison, prefix and suffix handling, forward and reverse search, one-shot splits |
| B | P0 | Implemented | Shared comparison helper and existing slices | Byte endpoints, splits, comparison and membership, text boundary rounding |
| C | P1 | Proposed | A | Directional, limited, inclusive and terminator splits, matches, match indices and lines |
| D | P1 | Proposed | Byte reads only | ASCII classification, case-insensitive comparison, trimming and ASCII whitespace splitting |
| E | P1 | Proposed | Existing materialization, A for replacement, D for ASCII conversion | Repeat, replace, replacen and ASCII case conversion with checked construction |
| F | P1 | Proposed | Byte windows, managed imports, D for ASCII conversion | Independent byte snapshots, validated shared text, binary repeat and ASCII case conversion |
| G | P2 | Proposed | A and B, numeric parsing | Optional and repeated affix removal, circumfix removal and integer parsing on views |
| H | P2 | Proposed | B | Windows, forward and reverse chunks, exact chunks, grouping and predicate splits |

## Implemented foundation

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

For subsequent batches, test both pure package imports and the assembled library.
Compare compatible behavior with Rust and test deliberate differences separately.
Run each affected example with `zydeco test <path> -t all` and keep the shared search,
window and split regressions passing.

## Decisions for later batches

These are candidate names. Settle the return types, invalid inputs and traversal order before implementing each group.

- **C, text traversal.** Share a search cursor that can stop early across `rsplit`,
  `splitn`, `rsplitn`, `split_inclusive`, `split_terminator`, `rsplit_terminator`,
  `matches`, `rmatches`, `match_indices` and `rmatch_indices`.
  Check limits 0 and 1, overlap in reverse searches and trailing empty fields.
  For `lines`, distinguish LF, CRLF and isolated CR.
- **D, ASCII.** Share byte classification across `is_ascii`, `eq_ignore_ascii_case`,
  `trim_ascii`, `trim_ascii_start` and `trim_ascii_end` on both view types.
  Add `str/split_ascii_whitespace`.
  Test every octet, including VT and FF.
- **E, text construction.** Build `repeat`, `replace`, `replacen`, `to_ascii_lowercase` and `to_ascii_uppercase` on the
  [materialization protocol](../references/library/src/memory/views-and-buffers.md#materializing-an-independent-string).
  Decide how empty replacement patterns behave.
  Retain explicit failure and cleanup paths.
- **F, byte construction.** Distinguish an independent `to_byte_array` snapshot from a shared `to_str`.
  Validate every visible byte before sharing text.
  Consider an independent `to_string`, binary `repeat` and the two ASCII case conversions.
- **G, affixes and parsing.** Explore `trim_prefix`, `trim_suffix` and `strip_circumfix` on both view types.
  For `str/trim_matches`, `trim_start_matches` and `trim_end_matches`, guarantee progress
  on empty patterns and avoid consuming overlapping affixes twice.
  Let `str/parse_int` reuse the integer grammar.
- **H, byte traversal.** Define `windows`, `chunks`, `rchunks`, `chunks_exact`, `rchunks_exact` and `chunk_by`.
  Specify zero width, remainders and callback evaluation count.
  Keep predicate-based `split`, `rsplit`, `split_inclusive`, `splitn` and `rsplitn` distinct from text pattern searches.

Defer mutable or growable storage until ownership and alias rules exist.
Unicode properties and full case mapping need a data version and update process.
UTF-16, lossy decoding and escaping need consumer-specific contracts.
Raw pointers and provenance queries need lifetime or identity guarantees.
Fixed arrays, generic sorting and iterator or pattern abstractions belong with their respective collection designs.
