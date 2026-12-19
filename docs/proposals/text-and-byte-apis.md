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

P0 establishes shared read operations. P1 serves common consumers.
P2 depends on concrete usage. The current scope is A and B. Implement the shared comparison and search first,
then the byte operations, then the text operations.
Check all three targets before committing each implementation stage.

| Batch | Priority | State | Depends on | Scope |
| --- | --- | --- | --- | --- |
| A | P0 | Planned | Checked byte windows | Text comparison, prefix and suffix handling, forward and reverse search, one-shot splits |
| B | P0 | Planned | A’s comparison helper and existing slices | Byte endpoints, splits, comparison and membership, text boundary rounding |
| C | P1 | Proposed | A | Directional, limited, inclusive and terminator splits, matches, match indices and lines |
| D | P1 | Proposed | Byte reads only | ASCII classification, case-insensitive comparison, trimming and ASCII whitespace splitting |
| E | P1 | Proposed | Existing materialization, A for replacement, D for ASCII conversion | Repeat, replace, replacen and ASCII case conversion with checked construction |
| F | P1 | Proposed | Byte windows, managed imports, D for ASCII conversion | Independent byte snapshots, validated shared text, binary repeat and ASCII case conversion |
| G | P2 | Proposed | A and B, numeric parsing | Optional and repeated affix removal, circumfix removal and integer parsing on views |
| H | P2 | Proposed | B | Windows, forward and reverse chunks, exact chunks, grouping and predicate splits |

## A and B acceptance criteria

- Share a private comparison and bounded search over `ByteSlice`.
  Reuse it in `str/split` and keep non-overlapping leftmost matches.
  Do not publish a raw constructor, expose addresses or materialize either input.
- A adds `str/eq`, `starts_with`, `ends_with`, `strip_prefix`, `strip_suffix`, `find`,
  `rfind`, `contains`, `split_once` and `rsplit_once`.
  Use relative byte offsets.
  Empty queries match both ends, but empty separators yield `Nil` for `split` and `None` for the one-shot operations.
- B adds `byte_slice/is_empty`, `first`, `last`, `split_first`, `split_last`, `split_at`,
  `eq`, `contains`, `starts_with`, `ends_with`, `strip_prefix` and `strip_suffix`.
  Membership takes one `UInt8`. Keep arbitrary binary input valid.
  Add `str/floor_char_boundary` and `ceil_char_boundary` with `None` for negative indices
  and the byte length for indices past the end.
  Keep strict `get` and `split_at` unchanged.
- Run the interpreter, native and Wasm on nested views, empty and oversized inputs, overlapping patterns,
  arbitrary bytes, multi-byte scalars and views kept alive across allocation.
  Compare shared semantics with Rust and test Zydeco-specific choices separately.
  Check both pure packages and the assembled library.

## Decisions for later batches

- C should share a traversal that can stop early.
  Check output limits 0 and 1, overlapping reverse matches, trailing empty fields, CRLF and isolated CR.
  D should test every octet, including VT and FF.
- E needs an explicit choice for empty replacement patterns.
  Preserve checked sizing, one scratch allocation and separate cleanup errors.
  F must validate every visible byte before sharing a text view.
- G must guarantee progress on empty patterns and avoid consuming overlapping affixes twice.
  H needs rules for zero width, remainders and callback evaluation count.

Defer mutable or growable storage until ownership and alias rules exist.
Unicode properties and full case mapping need a data version and update process.
UTF-16, lossy decoding and escaping need consumer-specific contracts.
Raw pointers and provenance queries need lifetime or identity guarantees.
Fixed arrays, generic sorting and iterator or pattern abstractions belong with their respective collection designs.
