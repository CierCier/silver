# AGM module artifact format

The compiler reads and writes **v22**. Rebuild modules and their compiled
objects with the consuming compiler: any other version is rejected with
`invalid module interface header`.

## Layout

1. Six bytes `41 47 4d 00 00 16` in hex. The last one is the version.
2. One JSON object, UTF-8, up to the end of the file. Bytes after it are an error.

The object is the `ModuleArtifact` struct in the
[reader and writer](../bootstrap/stage0/agc/src/module_artifact.rs), as `serde_json`
encodes it, and that file documents each field. A field is keyed by its Rust
name. An absent optional value is `null`. An enum variant is a string with its
Rust name, such as `"Function"`.

| Keys | Content |
| --- | --- |
| `module_name`, `module_path`, `source_path` | Names of the module and its source |
| `source_hash_fnv1a64` | FNV-1a-64 hash of the source, as a number |
| `compiler_version`, `target_triple` | What built the module, and for which target |
| `code_artifacts` | Whether a static and a shared library were built beside it |
| `module_deps`, `transitive_deps` | Imported modules |
| `exports` | Every exported declaration, in source order |
| `native_libs`, `native_lib_paths` | Libraries to link and where to look for them |
| `generic_templates`, `const_templates` | Source text of declarations that importers specialize |
| `template_facts` | What type checking decided about the expressions in `generic_templates` |
| `unsafe_to_call` | Link name and reason for each function that is unsafe to call |

Change the version byte with any change to these types or to what their strings mean.

## Templates

The compiler stores source declarations in `generic_templates` for generic items,
all trait implementations, and each implementation with a method that has type
parameters of its own. Such a method has no export. The other public methods of
an implementation without type parameters have one. Complete implementation
declarations preserve trait arguments, owner parameters, and bounds, including
implementations with no methods. Bound checking uses these templates rather than inferring an implementation from
the optional trait name on a method export.

An importer does not check the bodies of `generic_templates`. `template_facts`
tells it the type of each expression, which function a call means and with which
type arguments, what a `for` loop iterates with, which enum a bare `Some(x)`
builds, and where a user-defined cast converts a stored value. A fact names the
template, the place where the expression is written, and how many expressions
from that place come before it, since each use of a macro makes one.

`const_templates` holds the const generic declarations. Each retains its
parameter kinds, declared types, dependent expressions and body. A consumer
reparses these declarations before specialization. The
[cache test](../bootstrap/stage0/agc/tests/build_cache.rs)
builds a consumer after removing the module source.

Cache keys include `internal-call-abi5` and the identity of the `agc` executable,
so an object compiled with an earlier internal ABI is never reused.
