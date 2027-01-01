# AGM module artifact format

The compiler reads and writes **v31**. Rebuild modules and their compiled
objects with the consuming compiler: any other version is rejected with
`invalid module interface header`.

## Layout

1. Six bytes `41 47 4d 00 00 1d` in hex. The last one is the version.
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
| `exports` | Every public exported declaration, in source order |
| `internal_exports` | Private declarations needed to compile and link instantiations of published templates; excluded from source-level name lookup |
| `native_libs`, `native_lib_paths` | Libraries to link and where to look for them |
| `generic_templates`, `const_templates` | Source text of declarations that importers specialize |
| `trait_defaults` | Which default methods the implementations in `generic_templates` take from their traits, and the traits and macros of other modules that the templates need |
| `template_facts` | What type checking decided about the expressions in `generic_templates` |
| `type_names` | The names that are types everywhere in the module's source |
| `unsafe_to_call` | Link name and reason for each function that is unsafe to call |
| `view_summaries` | Link name and summary of each function whose arguments can lead to a view: what one argument holds that a call may leave in another place, and what the result can view through each parameter |
| `device_bitcode` | LLVM bitcode bytes (JSON array of numbers) for non-generic `#[kernel]` / `#[device]` helpers so importers can link them on GPU targets |
| `device_trap_symbols` | Device-side trap helper symbol names referenced by `device_bitcode` |

An exported struct includes every field in declaration order so importers can
compute its layout. Each field records `is_private`. Importers cannot read,
write or initialize a private field directly.

Change the version byte with any change to these types or to what their strings mean.

## Templates

The compiler stores source declarations in `generic_templates` for generic items,
all trait implementations, traits with default methods, and each implementation
with a method that has type parameters of its own. Such a method has no export. The other public methods of
an implementation without type parameters have one. Complete implementation
declarations preserve trait arguments, owner parameters, and bounds, including
implementations with no methods. Bound checking uses these templates rather than inferring an implementation from
the optional trait name on a method export.

Each text in `generic_templates` and `const_templates` is exactly one
declaration that the module's source writes out, except that `const_templates`
also holds `type <symbol> = <spelling>;` for each const instance that an export
names. Other instances and lowered lambdas are not published. Whether `Name*[2] p;` declares `p` depends on `Name`
being a type, so the text is parsed with the module's `type_names`.

An implementation's text lacks the default methods that it takes from its trait.
`trait_defaults` lists them, since which ones apply depends on the implementations
that the module's build saw. An entry names the implementation, the trait, and
where the method's name starts in the trait's text. A trait of another module, or a
macro of one that a template uses, is stored there too, with its source path and the `type_names` of its module. The
importer adds the copies to the implementation before it expands macros and reads
`template_facts`. An implementation in the importing program takes the defaults of
a trait in `generic_templates` as it does those of its own traits.

An interface with a text that does not parse, or that is not one declaration, or
with a copied default that its trait does not have, is invalid, whether or not the
importing program uses it. The import fails with an error that names the interface
file and the declaration. In the build cache,
such an interface is discarded and the module is compiled again. A macro call in
a published body that does not fit its macro fails the import as well.

An importer does not check the bodies of `generic_templates`. `template_facts`
tells it the type of each expression, which function a call means and with which
type arguments, which method with type parameters a call, an index, a slice, an
operator or a loop means and with which type arguments, what a `for` loop iterates
with, and which enum a bare `Some(x)` builds. A fact names the template, the place where the expression is written,
and how many expressions from that place come before it, since each use of a macro
makes one.

A method is named by its declaration without the body: the trait, type, type
parameters and bounds of its `impl`, and its own name, type parameters and
signature. A method of a type parameter has the types of its receiver and
arguments and the trait that a bound names instead, since each instance finds the
method in its own type. The symbol of an instance hashes the declaration, so
modules agree on it, and two declarations never share one.

`const_templates` holds the const generic declarations. Each retains its
parameter kinds, declared types, dependent expressions and body. A consumer
reparses these declarations before specialization. The
[cache test](../bootstrap/stage0/agc/tests/build_cache.rs)
builds a consumer after removing the module source.

Cache keys include `internal-call-abi5` and the identity of the `agc` executable,
so an object compiled with an earlier internal ABI is never reused.
