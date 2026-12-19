# Memory Views, Bytes, and Buffers

## Memory Views

Storage layout, handle representation, and handle interpretation are independent choices.
A handle `H` is the value passed by the caller; a view describes how it leads to a payload pointer and observations.
A logical fat handle does not itself prescribe native field placement or a C argument layout.
Its own storage representation is selected separately.

The [view library](../../../../../lib/std/memory/view.zy) defines these ordinary source types:

```text
Cps A             = forall R. Thk (A -> R) -> R
Checked E A       = forall R. Thk (E -> R) -> Thk (A -> R) -> R
View P H A        = val pi (handle : H). Thk (P A)
DynamicView P H A = Thk (H -> P A)
```

`View` selects a recipe statically and produces a computation for its handle.
`! (view handle)` executes that operation; a CPS operation then receives `R` and its successor.
Typical results are `Ptr L S * M`, where `M` is runtime metadata, but a view can yield another handle for composition.
`Ret` serves pure calculations, while `Cps` and `Checked` sequence memory observations
under the [Ret and explicit CPS convention](../../../language/src/computations-and-control.md#ret-and-explicit-cps).
Applying a value function never executes a load.

`identity`, `precompose`, `map`, and `compose` adapt and combine pure views.
`as_cps` lifts a pure view; `map_cps` and `compose_cps` preserve the CPS protocol.
`as_checked`, `map_checked`, and `compose_checked` propagate explicit failure without running a later step.
No adapter asserts that arbitrary CPS code is pure.
The fixed recipe itself must disappear under [static elimination](../../../language/src/static-elimination.md);
runtime handle fields and captured context can remain.

For runtime selection, `materialize` explicitly produces `DynamicView` with its ordinary thunk and captured data.
Different handle types can be paired with their matching operations in an existential value.
Neither form inserts a view dictionary into each handle.

```zydeco
param (/Addr = _; memory_builtin) : @(import("../../lib/std/builtin/memory.zy")) in
let (/views) = memory_builtin |> (@(import("../../lib/std/memory/package.zy"))) in
let (/Cps; /View; /identity; /as_cps) = views in
let run : Thk (Int -> Ret Int) = {
  fn value => ! ((as_cps Int Int (identity Int)) value) (Ret Int) { fn result => ret result }
} in
! run 7
```

The supplied constructors support these handle forms:

| Constructor | Handle | Observation |
| --- | --- | --- |
| `thin` | `Ptr L S` | Same pointer and `Unit`, through `Ret` |
| `fat` | `Ptr L S * M` | Carried pointer and arbitrary runtime metadata, through `Ret` |
| `unsafe/header` | Abstract `H S`, backed by `Addr` | Read through a metadata codec at a fixed signed displacement; calculate payload address through CPS |
| `unsafe/inline` | Header address in `H S` | Metadata at the handle; payload at a fixed displacement |
| `unsafe/prefix` | Payload address in `H S` | Metadata at a signed displacement; preserve payload address |
| `unsafe/indirect` | Address of an unmanaged pointer slot | Load its pointer, then run another CPS view |

A `Header M Payload` packed value supplies the handle family `H S` and its unsafe wrapping,
address, and opening operations.
The caller establishes initialized metadata fields and payload state `S` independently;
finding an uninitialized destination does not require a fully initialized enclosing object.
For a counted initialized element interpretation, the obligation covers the stated extent, not spare capacity.
The fixed header constructors receive `Codec Metadata M` without requiring its allocation geometry.
`unsafe/dynamic_header` receives `DynamicCodec Metadata M`, runtime displacements,
and a raw address under these same obligations.
A header containing a vtable address is supported as data;
calling code pointers has its separate [FFI boundary](../../../language/src/foreign-interfaces.md).

[headers/from_fields](../../../../../lib/std/memory/header.zy) derives inline and prefix recipes
from metadata and payload paths sharing one parent layout.
Prefix recovery includes the padding chosen by that layout.
For example, an `Int` length followed by four `UInt32` elements with payload alignment 16 has offsets 0
and 16, total size 32, and alignment 16.
The inline handle is the allocation base; the prefix handle is `base + 16`.

`bounded` wraps a counted CPS view with checks for nonnegative capacity and `0 <= length <= capacity`.
`counted` and `counted_checked` receive `Storage L`, derive rounded element stride,
validate index and multiplication bounds, and produce an element pointer.
`dynamic_counted` and `dynamic_counted_checked` use `DynamicStorage L` and compute checked stride at runtime.
These checks cannot establish allocation validity or initialized contents from an arbitrary header.
A fixed array can instead use a thin interpretation, keeping its bound in the recipe without a carried length.

An opening is a snapshot: later metadata changes do not update earlier observations or copied handles.
Reopening performs fresh loads.
Synchronization, alias validity, and exact allocation release remain the caller's task;
release uses the original base and allocation layout, not a mutable length header.
Fixed recipes and state witnesses erase, while ordinary products, thunks,
and frames retain the compiler's representation policy.
Staging and CPS alone do not guarantee that all runtime allocations disappear.

## Managed Byte Slices

The [sealed `ByteSlice` library](../../../../../lib/std/data/byte-slice.zy) provides a read-only window
over a [managed byte array](../../../language/src/primitives-and-capabilities.md#managed-byte-arrays).
Both `std/data` and `std` export `ByteSlice` and `byte_slice`.
The operations require no memory provider.
A window stores the original array, an absolute byte offset and a byte count.
Subdividing a window adjusts the offset and count in constant time without copying bytes
or retaining a chain of parent views.
Even an empty window can keep the entire array live.

`byte_slice/from_byte_array array` covers the complete array.
`length` returns the window size in bytes.
`get view index` returns `Some` with one `UInt8` for `0 <= index < length`, otherwise `None`.
`slice view start size` returns `Some` with the relative interval `[start, start + size)`
when `0 <= start <= length` and `0 <= size <= length - start`.
It returns `None` otherwise.
Checking the remaining length before addition avoids overflow and permits empty slices at the end.
Offsets may split a UTF-8 encoding.

The [read-only operations](../../../../../lib/std/data/byte-slice-ops.zy) use the same checked windows.
`is_empty` tests for zero bytes. `first` and `last` return `Option UInt8`.
`split_first` and `split_last` both return the selected byte first and the remaining window second,
or `None` for empty input.
`split_at view index` returns `Some(left, right)` for offsets from zero
through the byte length inclusive, and `None` otherwise.
These endpoint operations take constant time.

`eq` compares visible bytes. `contains view byte` looks for one `UInt8`.
`starts_with` and `ends_with` accept another `ByteSlice`.
`strip_prefix` and `strip_suffix` remove one matching prefix or suffix and return `Some`
with the shared remainder, or `None` on mismatch.
Empty patterns match at both ends and leave the content unchanged.
All comparisons stop at the first decisive byte and never inspect bytes outside either window.
The [binary tests](../../../../../lib/tests/std/byte-slice-ops.zy) cover nested ranges, embedded zero,
invalid UTF-8, empty results and out-of-range offsets.

`fold_left B view initial combine` visits the window in increasing index order.
Each call to `combine` receives the accumulator of type `B` and the current `UInt8`,
and returns the next accumulator through `Ret B`.
An empty window returns `initial` without calling `combine`.
See the [three-backend examples](../../../../../lib/tests/std/byte-slice.zy) for nested windows and traversal.

### Byte Windows and Chunks

The [traversal operations](../../../../../lib/std/data/byte-traversal.zy) collect shared windows into lists.
Each returned window keeps the original array alive.
The space for the list and its views grows with the number of parts, even when overlapping windows cover the same bytes.

Pass the view first and the width in bytes second.
All five operations return `None` for zero or negative widths, including on empty input.
A positive width yields `Some` of the result below.
Each part preserves its source byte order, even when the scan starts on the right.

| Operation | Result for `abcde` with width 2 |
| --- | --- |
| `byte_slice/windows` | `[ab, bc, cd, de]` |
| `byte_slice/chunks` | `[ab, cd, e]` |
| `byte_slice/rchunks` | `[de, bc, a]` |
| `byte_slice/chunks_exact` | `([ab, cd], e)` |
| `byte_slice/rchunks_exact` | `([de, bc], a)` |

`windows`, `chunks` and `rchunks` yield a `List ByteSlice`.
Sliding windows advance by one byte and require the full width.
Ordinary chunks include a final short part if present.
The exact variants yield a pair `(List ByteSlice * ByteSlice)` containing full chunks
and a separate remainder, which can be empty.
When the width exceeds the input length, the entire input becomes the remainder.
Empty input yields no parts.

`byte_slice/chunk_by view together` accepts `Thk (UInt8 -> UInt8 -> Ret Bool)` and returns a `List ByteSlice`.
It tests each adjacent pair once from left to right, starting a new group
at the second byte when the pair returns false.
Empty input gives no groups. A single byte gives one group.
Neither case calls the predicate.
See the [window and chunk tests](../../../../../lib/tests/std/byte-chunks.zy).

### Splitting Bytes by Predicate

Each operation accepts a separator predicate of type `Thk (UInt8 -> Ret Bool)` and produces a `List ByteSlice`.
A true result identifies one separator byte.
The predicate runs once per examined byte in scan order.

- `byte_slice/split view predicate` scans from the left and `rsplit` scans from the right.
  Both omit separators and keep empty fields at the ends and between consecutive separators.
  Empty input yields one empty field.
  Fields appear in scan order, with their internal byte order intact.
- `byte_slice/split_inclusive view predicate` scans from the left and keeps each separator at the end of its field.
  A final separator produces no extra field.
  Empty input yields no fields.
- `byte_slice/splitn view count predicate` and `rsplitn` limit the number of fields in their respective directions.
  Nonpositive counts yield no fields. A count of one returns the whole view.
  Neither case evaluates the predicate.
  Once one slot remains, the unexamined interval becomes the last field.

The [predicate tests](../../../../../lib/tests/std/byte-split.zy) record the exact call order for splitting
and grouping, including early termination and adjacent pairs across group boundaries.

## UTF-8 Text Views

`string/as_str` exposes a complete `String` as an immutable `Str`.
The [pure text package](../../../../../lib/std/text/package.zy) and `std` export the same sealed type and operations.
The [implementation](../../../../../lib/std/text/str.zy) projects the shared UTF-8 storage
into a [`ByteSlice`](#managed-byte-slices) and maintains the invariant that both ends are Unicode scalar boundaries.
`str/as_byte_slice` exposes that exact byte window.
An arbitrary byte slice cannot be used as a `Str`.
Nested views share the original array, so a small token can keep the entire input alive.

### Validating a Byte Window

`byte_slice/to_str : Thk (ByteSlice -> Ret (Option Str))` is available from `std/text` and `std`.
The [validator](../../../../../lib/std/text/validate-utf8.zy) reads only the visible window.
It checks the leading and continuation bytes of each scalar, including the restrictions
that exclude overlong encodings, surrogates and values above U+10FFFF.
A truncated final sequence or an invalid interior byte returns `None`.
A valid window returns `Some` of a sealed `Str` sharing the same byte range.
The surrounding bytes need not be valid text.
Empty windows and embedded NUL bytes are valid, even if an empty window sits inside a scalar of the surrounding array.
A successful scan takes linear time without scratch storage or a payload copy.

The [window tests](../../../../../lib/tests/std/byte-slice-utf8.zy) compare the result with whole-array validation
after copying just the selected bytes.

### Checked Byte Ranges

All offsets are relative to the current view.
`str/byte_length` counts bytes, `str/length` counts Unicode scalars, and `str/is_empty` tests for zero bytes.
`str/is_char_boundary view index` accepts zero and the byte length.
At an interior position the byte must be outside the continuation range `0x80..=0xBF`.
Out-of-range offsets return false.
A scalar boundary can fall inside a grapheme cluster.

`str/get view lo hi` returns `Some` with the half-open interval `[lo, hi)`
if both offsets are boundaries and `lo <= hi`.
Both checks apply to empty intervals.
`str/split_at view offset` returns `Some` with the prefix and suffix at a boundary.
Invalid requests return `None` before computing any unchecked offsets.
All these operations take constant time except `str/length`, which scans for leading bytes.

For `aé中🙂` the boundaries are 0, 1, 3, 6 and 10. Selecting `[1, 6)` gives `é中`.
Within that view `[2, 5)` gives `中`, while `[1, 1)` fails inside `é`.
The second argument after the view in `str/get` is the exclusive end.
`byte_slice/slice` takes a size in that position.

`str/floor_char_boundary view index` and `str/ceil_char_boundary view index` return `Option Int`.
Both return `None` for a negative index and `Some` of the byte length for an index past the end.
A valid boundary stays unchanged.
Inside a scalar the former rounds down and the latter rounds up, moving at most three bytes.
For example, offset 8 in `aé中🙂` rounds to 6 or 10.
Use these operations explicitly when rounding is acceptable.
`get` and `split_at` remain strict.

### Searching Text Views

All patterns are `Str` views. `str/eq` compares the complete visible ranges.
`str/starts_with` and `str/ends_with` compare a single prefix or suffix.
`str/strip_prefix` and `str/strip_suffix` remove one matching occurrence and return `Some`
of the shared remainder, or `None` on mismatch.
An empty prefix or suffix always matches and leaves the text unchanged.

`str/find view pattern` and `str/rfind view pattern` return `Some` of the first
or last matching byte offset relative to `view`, or `None` if the pattern is absent.
`str/contains` tests for any match.
For an empty pattern, `find` returns `Some(0)` and `rfind` returns `Some` of the byte length.
The [bounded search](../../../../../lib/std/data/byte-search.zy) checks exact UTF-8 bytes in either direction.
For example, `aa` starts at both 0 and 1 in `aaa`.
The two searches return 0 and 1 respectively.

`str/split_once view separator` and `str/rsplit_once view separator` select the first or last match.
They return `Some(left, right)` in source order, excluding the separator, with both views sharing the source.
An empty or absent separator returns `None`.
The [search tests](../../../../../lib/tests/std/str-search.zy) also exercise nested windows
and results retained across allocation.

### Removing Affixes and Parsing Integers

`str` and `byte_slice` both provide the following operations.
Each pattern has the same type as its input.
All results share the original storage.

- `trim_prefix view prefix` and `trim_suffix view suffix` remove at most one occurrence.
  A mismatch or an empty pattern returns the original view.
- `strip_circumfix view prefix suffix` returns `Some` of the middle when both ends match.
  The suffix must fit after removing the prefix.
  A mismatch or overlap returns `None`. Either pattern can be empty.
  Removing `aa` from both ends of `aaaa` leaves an empty view, while the same request on `aaa` fails.

`str/trim_start_matches view pattern` and `str/trim_end_matches view pattern` repeatedly remove a matching prefix
or suffix.
`str/trim_matches` removes prefixes first and then suffixes from the remainder.
For example, trimming `aba` from `ababa` leaves `ba`.
All three return the original view for an empty pattern.
See the [text and binary examples](../../../../../lib/tests/std/view-affixes.zy).

`str/parse_int : Thk (Str -> Ret (Option Int))` parses the entire visible token directly.
It accepts the same grammar as `string/parse_int`, an optional ASCII `+` or `-` followed
by one or more ASCII decimal digits.
Leading zeros are valid.
Whitespace, underscores, radix prefixes, embedded NUL, non-ASCII digits and out-of-range values return `None`.
Use `str/trim_ascii` first to accept surrounding ASCII whitespace.
The [parser](../../../../../lib/std/text/parse-int.zy) accumulates a nonpositive value
and checks the bound before each multiplication and subtraction.
Both `-4611686018427387904` and `4611686018427387903` fit.
The [integer tests](../../../../../lib/tests/std/str-parse-int.zy) compare nested views
with the same tokens parsed as whole strings.

### Traversing Matches

`str/matches view pattern` and `str/rmatches view pattern` return a `List Str`
of non-overlapping matches sharing the source.
`str/match_indices` and `str/rmatch_indices` return a `List (Int * Str)`
with each match’s relative byte offset and view.
The forward scan resumes after the matched bytes.
The reverse scan resumes before the match and emits the rightmost match first.
For example, `aa` in `aaaaa` yields offsets 0 and 2 going forward, or 3 and 1 going backward.

An empty query matches each Unicode scalar boundary exactly once, including the end of the view.
For `é中` the offsets are 0, 2 and 5. Empty input has one such boundary.
The [traversal tests](../../../../../lib/tests/std/str-matches.zy) check both directions, nested windows,
overlapping candidates and missing matches.

### Splitting into Shared Views

`str/split : Thk (Str -> Str -> Ret (List Str))` takes the input view first and the separator second.
The separator must be nonempty. An empty separator returns `Nil` immediately, even for empty input.
Every valid split returns at least one field.
If no match exists, the sole field is the input view itself.

`str/split view separator` selects the leftmost exact UTF-8 byte match,
omits the matched separator and resumes after its last byte.
Matches never overlap. The final field is always included.
The examples below use quoted text for views and brackets for lists.

| Input | Separator | Fields |
| --- | --- | --- |
| `""` | `","` | `[""]` |
| `",a,,b,"` | `","` | `["", "a", "", "b", ""]` |
| `"aaaaa"` | `"aa"` | `["", "", "a"]` |
| `"a中🙂b"` | `"中🙂"` | `["a", "b"]` |
| `"abc"` | `""` | `[]` |

A nonempty UTF-8 separator starts with a leading byte and ends with a complete scalar.
A full match therefore establishes both scalar boundaries even though the search advances one byte after a mismatch.
Matching applies no Unicode normalization.
Each field shares the original byte array, including empty fields.
Retaining a field can keep the entire source live.

For `n` input bytes and a separator of `m > 0` bytes, the search takes O(n × m) byte comparisons in the worst case.
The scan accumulates fields in reverse order and reverses the list once, using O(k) list
and view storage for `k` fields without copying the text payload.
The [three-backend tests](../../../../../lib/tests/std/str-split.zy) check the fields individually and verify
that `str/join separator fields` reproduces the input for every nonempty separator tested.

### Directional Splits and Lines

All separator-based variants return a `List Str` and reject an empty separator with `Nil`.
`str/rsplit view separator` selects non-overlapping matches from the right and emits the rightmost field first.
For `ababa` with `aba`, `split` gives `["", "ba"]` and `rsplit` gives `["", "ab"]`.

`str/splitn view count separator` and `str/rsplitn view count separator` return at most `count` fields.
A nonpositive count returns `Nil`. With one slot left, the scan stops immediately
and returns the entire remaining interval as the last field, even if empty.
For `a:b:c` with limit 2, the results are `["a", "b:c"]` and `["c", "a:b"]`.

`str/split_inclusive` keeps each separator on the preceding field.
`str/split_terminator` and `str/rsplit_terminator` discard the separators.
All three omit only the empty field at the source end.
That field comes first during reverse traversal.
Empty input yields `Nil` for these three variants.
For `,a,,`, the inclusive fields are `[",", "a,", ","]` and the forward terminated fields are `["", "a", ""]`.

`str/lines view` splits at LF and removes a single CR immediately before each LF.
An isolated CR stays in the text.
Empty input returns `Nil`, a single LF gives `[""]` and a final LF adds no extra field.
The [field tests](../../../../../lib/tests/std/str-fields.zy) cover both directions, count limits,
nested UTF-8 windows and partial line endings.

### ASCII Operations on Both View Types

`byte_slice` and `str` share the [same ASCII operations](../../../../../lib/std/data/byte-ascii.zy).
`is_ascii` accepts an empty view or any view containing only bytes below 128.
`eq_ignore_ascii_case` requires equal byte lengths and compares corresponding bytes
after folding ASCII `A` through `Z` to lowercase.
Other bytes compare exactly, so `éA` matches `éa` and `ÉA` does not.

`trim_ascii_start`, `trim_ascii_end` and `trim_ascii` return a shared view of the same type,
removing whitespace from the start, the end or both ends respectively.
ASCII whitespace consists of HT, LF, FF, CR and space (bytes 9, 10, 12, 13 and 32).
Vertical tab (11), NUL and nonbreaking space stay intact.
Removing whole ASCII bytes preserves scalar boundaries in text.
Binary windows need no encoding validation.

`str/split_ascii_whitespace` returns a `List Str` of nonempty runs between those same whitespace bytes.
Empty input and all-whitespace input yield `Nil`.
The [ASCII tests](../../../../../lib/tests/std/ascii-views.zy) check all 256 byte values
as well as text and binary windows.

### Scalar Traversal

`str/uncons` returns `Some` with the first `Char` and the remaining `Str`, or `None` for an empty view.
It reads one to four bytes and shares the suffix. The original view remains usable.
`str/fold_left A view initial combine` calls `combine` with the accumulator and each `Char` in order.
`str/fold_char_indices` also passes the leading byte offset between the accumulator and the character.
For `é中` the offsets are 0 and 2.
Both folds return the initial value unchanged for empty input.

The folds advance a byte offset without constructing a suffix for each step.
The decoder uses the leading byte to determine the width, then appends six bits per continuation byte.
The invariant established at construction makes each load and scalar conversion valid.
Traversal is linear in the byte length excluding callback work, with no copied text payload.
The [three-backend tests](../../../../../lib/tests/std/str.zy) cover nested windows, width transitions,
embedded NUL, combining marks and storage lifetime.

### Whole-String Operations

Use `std/text` for read-only queries and `std` when the result requires new flat strings.
The [query functions](../../../../../lib/std/text/branches.zy) project a complete `String` to `Str`.
`string/length` counts Unicode scalars, `string/byte_length` measures UTF-8 bytes
and `string/is_empty` uses the byte length.
`string/eq` compares the encoding exactly, including embedded NUL bytes.
`string/parse_int` uses the [same checked parser](#removing-affixes-and-parsing-integers) as `str/parse_int`.

`string/get value index` returns `Option Char` at a zero-based scalar position.
`string/head` selects position zero. Negative indices and the end position give `None`.
`string/split_at value index` also counts scalars and accepts the end position.
For example, `string/get "é中" 1` yields `中`, and splitting at 1 yields `Some("é", "中")`.
The corresponding `str/split_at` byte offset is 2.
Advancing to an ordinal takes time proportional to the prefix examined.
Use [scalar traversal](#scalar-traversal) for a single pass over a string.

The [constructors](../../../../../lib/std/text/operations.zy) are available through `std`.
`string/split_once value delimiter` splits at the first occurrence of a `Char`, excluding its entire encoding.
Both split operations return `Option (String * String)` and allow empty pieces.
An absent delimiter or invalid split position returns `None`.
`string/uncons` returns `Some` of the leading character and a new suffix string, or `None` for empty input.
`str/uncons` shares that suffix when a view suffices.

`string/append` writes two inputs consecutively into one checked destination.
`string/concat` orders the input views once and delegates to `str/concat`.
`string/to_chars` collects scalars without materializing any suffix.
`char/to_string` and `string/from_chars` [encode](../../../../../lib/std/text/encode.zy) each scalar
in one to four bytes.
They precompute the exact total and write leading and continuation bytes in order.
Empty output yields `""`.
For each positive output length, the [materializer](#materializing-an-independent-string) reserves scratch,
fills it, validates and copies the initialized bytes into managed storage, then releases scratch.
Resource, import and release failures stop evaluation before the caller receives a result.
Only a semantic miss selects the missing branch of a split.
The [boundary tests](../../../../../lib/tests/std/whole-string.zy) cover scalar indices, UTF-8 widths and round trips.

### Materializing an Independent String

Use `str/to_string` to keep a token without retaining the input through that token.
Use `str/concat` to combine a list of views into one independent string in list order, without a separator.
Use `str/join separator views` to insert a `Str` separator between each pair of adjacent views.
The [assembled standard library](../../../../../lib/std/std.zy) extends `str` with these operations
from the [materializer](../../../../../lib/std/text/materialize.zy).
It supplies the memory capability there, so `std/text` remains provider-independent.

```text
str/to_string : Thk (Str -> Ret String)
str/try_to_string : Thk (forall (R : CType) .
  Alloc -> Str -> Thk (Fault -> R) -> Thk (Option Fault -> Fault -> R) -> Thk (String -> R) -> R)
str/concat : Thk (List Str -> Ret String)
str/try_concat : Thk (forall (R : CType) .
  Alloc -> List Str -> Thk (Fault -> R) -> Thk (Option Fault -> Fault -> R) -> Thk (String -> R) -> R)
str/join : Thk (Str -> List Str -> Ret String)
str/try_join : Thk (forall (R : CType) .
  Alloc -> Str -> List Str -> Thk (Fault -> R) -> Thk (Option Fault -> Fault -> R) -> Thk (String -> R) -> R)
```

An empty list yields `""` and a singleton yields its visible text.
Neither uses the separator. In a longer list, empty views retain their positions.
For example, joining `""`, `"a"`, `""` and `""` with `"|"` yields `"|a||"`.
Joining three empty views with the same separator yields `"||"`.
An empty separator gives the same result as `str/concat`.

Both list operations first [sum the visible byte lengths](../../../../../lib/std/text/concat-size.zy).
For a nonempty list, `str/join` starts with the first view’s length and reads the separator’s byte length once.
For each remaining view it adds the separator length and then the view length,
checking each addition against the remaining `Int` range.
A total of zero returns `""` without scratch space.

For a positive total `n`, all three operations request exactly `n` bytes at alignment 1
from the [allocator](manual-memory.md#allocation-and-release) once, even for a single whole-string view.
The second pass writes the views and any separators directly into that allocation in output order.
It builds no intermediate strings or list of interleaved views. Each nonempty view contributes one
[checked range copy](../../../language/src/primitives-and-capabilities.md#managed-byte-arrays).
The private writer retains the exact base and count of a nested slice.
Only a successful copy advances the initialized prefix.
A rejected range stops further writes, skips publication and follows the `Bounds` release path.
Once the prefix equals `n`, one call to `memory/to_string` validates UTF-8 and copies the bytes into a managed string.
The result preserves embedded NUL bytes and has no dependency on the source or the scratch address.
The caller owns no manual allocation.
Existing views still keep their own backing array live.

`str/try_to_string R allocator view no cleanup yes`, `str/try_concat R allocator views no cleanup yes`
and `str/try_join R allocator separator views no cleanup yes` share the following outcomes.

| Outcome | Continuation |
| --- | --- |
| Empty input or successful import and release | `yes result` |
| Total length exceeds `Int` | `no Overflow` before allocation |
| Reservation rejected | `no fault`, without a release |
| Rejected range or import, followed by successful release | `no fault` with `Bounds` or the import fault |
| Release failed after successful import | `cleanup None release_fault` |
| Release failed after an earlier error | `cleanup (Some fault) release_fault` |

After allocation, every returning path attempts release exactly once before invoking a client continuation.
Release uses the same allocator, base, size and alignment.
A release failure suppresses delivery of the result.
The allocator may already have freed the storage, so the library never retries.
Custom allocators must supply exclusive writable storage and complete each operation exactly once.

`str/to_string`, `str/concat` and `str/join` use `allocation/heap`.
A reported failure stops evaluation through a failed partial pattern.
Use `try_to_string`, `try_concat` or `try_join` to handle faults explicitly.
The allocator controls only scratch space.
Exhaustion during managed allocation follows the target runtime policy and can terminate execution
without running further cleanup.

Materializing `k` views takes O(k + n) time, where `n` counts all output bytes including separators.
The `n` scratch bytes and the new `n` payload bytes coexist during import,
in addition to the input and any runtime overhead.
No retained `Bytes` allocation is involved.
The [concatenation tests](../../../../../lib/tests/std/str-concat.zy) exercise nested views, empty positions,
repeated inputs and length checks at the `Int` limit for both views and separators.
The [fault-injection tests](../../../../../lib/tests/std/str-to-string.zy) overwrite the scratch bytes
before release and check allocation limits, callback order and simultaneous import and release failures.

### Repetition, ASCII Conversion and Byte Snapshots

The assembled `std` adds `repeat view count`, `to_ascii_lowercase view`
and `to_ascii_uppercase view` to both `str` and `byte_slice`.
The result is an independent `String` for `Str` and a managed `ByteArray` for `ByteSlice`.
Only ASCII letters change case. All other bytes, including NUL and arbitrary binary data, remain unchanged.
`byte_slice/to_byte_array view` copies exactly the visible bytes without decoding them.

The corresponding `try_repeat`, `try_to_ascii_lowercase`, `try_to_ascii_uppercase`
and `try_to_byte_array` take `R` and an `Alloc` before the ordinary arguments, then `no`,
`cleanup` and `yes` as in [string materialization](#materializing-an-independent-string).
Negative counts select `no Bounds` even on empty input.
Multiplication beyond `Int.MAX` selects `no Overflow`.
Both checks precede allocation. Zero repetitions and empty inputs produce empty results without scratch storage.

Every positive result uses one exact-size scratch allocation at alignment 1 and a single managed import.
Snapshots and repetition copy complete ranges.
Case conversion visits each byte because the mapping can change it.
Text uses `memory/to_string` and binary output uses `memory/to_byte_array`.
Release precedes delivery, including on import failure.
Convenience operations use the heap and stop on resource failure.
The [transformation tests](../../../../../lib/tests/std/view-transform.zy) cover nested ranges, arbitrary bytes,
allocation limits, negative counts and overflow.

### Copying a Byte Window to Text

Choose the result by its storage lifetime and encoding requirements.

| Operation | Result | Encoding and ownership |
| --- | --- | --- |
| `byte_slice/to_str` | `Option Str` | Validate and share the original byte window. |
| `byte_slice/to_string` | `Option String` | Validate and copy the visible text into independent storage. |
| `byte_slice/to_byte_array` | `ByteArray` | Copy the visible bytes unchanged, including invalid UTF-8. |

Both copying operations require the assembled `std`.
`byte_slice/to_string` returns `None` for invalid input.
`byte_slice/try_to_string R allocator view no cleanup yes` selects `no InvalidEncoding`
before allocation if [window validation](#validating-a-byte-window) fails.
On success it delegates to [string materialization](#materializing-an-independent-string),
including the runtime check when publishing a managed string.
It passes the independent `String` directly to `yes`.
A release failure still suppresses the result.
Resource errors stop the convenience operation and remain explicit through the `try_` interface.

### Replacing Text

`str/replace view pattern replacement` returns an independent `String` containing all replacements.
`str/replacen view pattern replacement count` stops after at most `count` replacements
and copies the unexamined suffix unchanged.
Both operations inspect the original view from left to right.
Matches never overlap and inserted bytes are never searched.
Replacing `aa` by `b` in `aaaaa` gives `bba` or, with limit 1, `baaa`.
A zero limit or an absent match still produces an independent copy.

An empty pattern follows [match traversal](#traversing-matches).
It inserts once per scalar boundary, including the start and end.
Inserting `|` into `é中` produces `|é|中|`, or `|é|中` with limit 2.
Empty input has one boundary. An empty replacement deletes the matched bytes.

`str/try_replace` and `str/try_replacen` take `R` and an allocator first, followed by the arguments above
and the [materialization continuations](#materializing-an-independent-string).
A negative limit selects `no Bounds`.
The [range traversal](../../../../../lib/std/text/replace.zy) checks each output addition
before allocation and selects `no Overflow` if the result cannot fit in `Int`.
The writer replays the same traversal into one exact-size allocation for a nonempty result,
without collecting matches or intermediate strings.
See the [replacement tests](../../../../../lib/tests/std/str-replace.zy) for limits, deletion and empty patterns.

## Immutable Owners and Source Bytes

[Bytes](../../../../../lib/std/text/bytes.zy) is a source abstraction with a private address and byte count.
Its backing allocations are explicitly retained until the runtime instance is destroyed.
Copying and slicing share storage without per-copy reference counting; a small slice can retain a large allocation.
Text conversion and I/O reads import their results into that retained storage.
No mutable operation is available through the immutable content interface.

`bytes/to_byte_array` copies the visible window
into a [managed byte array](../../../language/src/primitives-and-capabilities.md#managed-byte-arrays).
The assembled interface returns `Option ByteArray`, selecting `None` if the target cannot represent the size.
The snapshot has no dependency on the source address.
Taking it leaves the original retention unchanged.
For temporary unmanaged input, `memory/to_byte_array` avoids first creating a retained allocation.

`bytes/unsafe/build R count alignment fill no yes` allocates a private destination.
The fill callback receives its address, a failure successor, and completion.
It must initialize every published byte and invoke exactly one successor.
Failure frees the allocation before forwarding the error; completion transfers ownership
to runtime retention before publishing `Bytes`.
A retention reservation failure also frees the allocation.
After success, no alias may mutate or free the storage.
Escaped aliases and repeated completions violate this caller contract; the callback type does not prevent them.

`bytes/unsafe/from_retained` wraps an address and nonnegative length whose retention,
immutability, and initialized extent the caller establishes.
`with_window` exposes the address and byte count for a trusted read-only consumer.
`copy_to` copies initialized contents into a caller-provided destination.
Retaining an allocation with unused spare capacity is permitted when only its initialized prefix is published.
Retention transfers ownership, without scanning bytes or tracking initialization.

`empty`, `length`, content comparison, slicing, concatenation, scalar codecs,
and UTF-8 conversion preserve immutable-content semantics.
Bounds and UTF-8 failures remain explicit branches.
Concatenation allocates once and copies each input; alignment conversion allocates a suitably aligned copy.
These pure-content wrappers may use internal allocation
while following the [Ret convention](../../../language/src/computations-and-control.md#ret-and-explicit-cps).

## Byte Builders

The source [Buffer](../../../../../lib/std/memory/buffer.zy) is a manually managed byte builder.
`allocate` takes an explicit allocator and capacity and starts with an empty initialized prefix.
`unsafe/push` and `unsafe/extend` check capacity before writes and deliver an updated handle through CPS.
A capacity failure leaves storage and the supplied handle's prefix unchanged.
Copying a handle does not keep its prefix metadata synchronized with later updates; callers retire stale handles.

`unsafe/snapshot` copies the initialized prefix into retained `Bytes`.
`unsafe/finish_heap` transfers a builtin-heap allocation to retention and publishes its initialized prefix
without copying its payload; the caller must not reuse any old handle.
It requires builtin-heap allocation, since retention eventually frees through that allocator.
`unsafe/close` instead releases storage through the original allocator.
Neither repeated finish nor access after close is a checked operation. Growth and integration
with `Writer` remain an [open idea](../../../../ideas/README.md#growable-byte-builders-and-incremental-streams).

## Stored-Call Interfaces

Source modules share pointer types and CPS operations from the same layout opening.
A worker can accept `Ptr L Init`, take its fields, initialize the same destination,
and deliver `Ptr L Init` without allocating another payload.
There is no separate storage-conversion or call-adapter module.
A different layout needs an explicit allocation and field conversion, with both allocations' lifetimes settled.
Equal numerical placement does not equate independent witnesses.
These calls use the existing source word convention; managed logical values and continuations may still allocate.
See the [standard library guide](../../../../../lib/std/README.md#explicit-storage) for view, byte,
buffer, and stored-call examples.
