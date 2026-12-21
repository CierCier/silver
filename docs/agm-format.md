# AGM module artifact format

Stage1 reads and writes **v12**. Stage0 reads **v16 and v17**. It writes
v16 for ordinary modules and v17 for modules exporting const generic
templates. Rebuild modules and their compiled objects with the consuming
compiler. The headers prevent an older reader from silently skipping
dependent declarations.

All integers are little-endian. Strings are `u32 byte_length` followed by exactly that many UTF-8 bytes (no terminator). Optional strings are a one-byte tag (`0` absent, `1` present) followed by a string for tag `1`. Counts are `u32`. Boolean fields occupy one byte.

### Stage1 v12

1. Six bytes `41 47 4d 00 00 0c` (`AGM\0\0\x0c`).
2. Module name, module path, source path strings.
3. Source FNV-1a-64 hash as a little-endian `u64`.
4. Compiler-version and target-triple strings.
5. Static-library and shared-library booleans.
6. Direct dependency count and strings; transitive dependency count and strings.
7. Export count, then each export in deterministic `(kind byte, name, signature)` ascending order: kind byte (`1` function, `2` struct, `3` enum, `4` trait, `5` constant, `6` global, `7` type alias), name and signature strings, type-parameter count and strings, optional link-name, optional ABI byte (`1` C, `2` Silver, `3` system, `4` Rust, `5` cdecl, `6` stdcall, `7` fastcall), variadic boolean, optional canonical type key, fields (count then name/type-key strings and tag maps), optional layout (size and alignment optional `u64`s, then packed boolean), optional enum backing type, variants (name, signed 128-bit little-endian value, payload type strings, payload fields), trait items (name/signature pairs), optional constant value, mutable boolean, and optional implementation-trait string.
8. Native-library count and strings; native-library-path count and strings; generic-template count and strings.

### Stage0 v16 and v17

The [stage0 reader and writer](../bootstrap/stage0/agc/src/module_artifact.rs)
use the same outer record order with version byte `10` or `11` in hex.
Each trait item also carries a count and strings for its type parameters.
The trait item list is followed by the supertrait count and records
(name, counted generic arguments and counted associated type bindings),
then a trait alias boolean. The export ends with a thread safety boolean.

Stage0 stores source declarations in the template section for generic items and
all trait implementations. Complete implementation declarations preserve trait
arguments, owner parameters, and bounds, including implementations with no methods.
Bound checking uses these templates rather than inferring an implementation from
the optional trait name on a method export.

Version 17 appends a count followed by source strings for const generic
templates. Each declaration retains its parameter kinds, declared types,
dependent expressions and body. A consumer reparses these declarations
before specialization. The [cache test](../bootstrap/stage0/agc/tests/build_cache.rs)
builds a consumer after removing the module source.

Stage0 cache keys include `internal-call-abi5` and the identity of the `agc`
executable; native object cache keys use
`silver-stage1-native-object-v4-borrow-state-abi1`. Neither compiler may reuse an
object compiled with the earlier internal reference ABI.

The current stage1 writer publishes free, non-generic function exports with
primitive scalar or unit parameter and result types. It emits the
reader-compatible v12 envelope, sorts exports by kind/name/signature, and writes
empty/default values only for function fields that stage1 does not yet model.
`artifact-source` rejects unsupported signatures, export kinds, and generic
parameters. `build --emit=module` omits unsupported exports from this projection
while still emitting the compiled object. This is not yet a lossless writer
for stage0's rich struct/enum/ABI/native-library metadata; consumers needing
those fields must continue to use stage0-produced artifacts.

`artifact-source` records the FNV-1a-64 hash of the source bytes. Both stage1
publication commands write `compiler_version="foreign"` and
`target_triple="unknown"`. Stage0 treats these as portable markers, skipping
compiler/source freshness and target-triple rejection for stage1 projections.
