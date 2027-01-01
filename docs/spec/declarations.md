# Declarations

## Modules and names

**`decl.module`** Each file is a module. `import a.b;` makes the public items of
`a/b.ag` visible. `import a.b { x, y as z };` also gives `y` the local name `z`.
Selecting names does not hide the module's other items.

**`decl.order`** Items can be used before they are declared.

**`decl.visibility`** Items, fields and methods are public. `private` limits one to
the file that declares it. There is no `pub`.

```silver run
private i32 twice(i32 n) { return n * 2; }
i32 main() { return twice(21) - 42; }
```

**`decl.unique`** Two types, two globals or two functions of one module cannot
have the same name. Nor can two fields of one struct, two variants of one enum or
two parameters of one function. The exception is functions whose parameter types
differ: those are overloads (`call.overload`).

**`decl.scope`** A local is visible from its declaration to the end of its block.
An inner block can declare the name again. The same block cannot. A function's
body is an inner block of its parameters.

```silver error="duplicate variable 'x'"
i32 x = 1;
i32 x = 2;
```

**`decl.shadow`** A local or parameter hides a function of the same name for its
whole scope, whether or not it can be called.

```silver error="'size' is not callable"
i32 size(i32 x) { return x; }
i32 main() {
    i64 size = 3;
    return size(1);
}
```

## Functions

**`decl.fn`** A function is `ReturnType name(Type param, ...) { ... }`. A path that
reaches the end of a function that returns a value is an error. Functions cannot
be declared inside functions, where a lambda does the same (`decl.callable`).

**`decl.main`** A program starts at `i32 main()`. Its result is the exit status.

```silver error="the entry point must be defined as"
i32 main(str first) { return 0; }
```

Tests: `main_*`

**`decl.extern`** `extern "C" T name(...);` declares a foreign function or variable.
The ABI is `"C"`, `"system"`, `"cdecl"`, `"stdcall"`, `"fastcall"`, `"Rust"` or
`"Silver"`. A call has the declared result type, and its arguments follow
`conv.implicit`.

Tests: `extern_call_result`, `cast_c_*`

## Variables

**`decl.var`** `T name = value;` declares a variable, and `let name = value;` takes
the type from the value. Variables can change. There is no `mut` on a variable.
`let _ = value;` keeps the value until the block ends but gives it no name, so one
block can have several. A declaration, a field or a `let` names one variable, or
destructures with `let [a, b] = value;`. `T a = 1, b;` and `let a, b = value;` are
errors that show the separate declarations or the brackets to write.

```silver error="a declaration names one variable"
i32 low = 1, high = 2;
```

Tests: `retired_declarator_list`, `retired_let_list`

**`decl.callable`** `R name(A, B) = value;` declares a variable that can be called with an
`A` and a `B` and gives an `R`. The value is a function, a function pointer, `null` or a
lambda, which takes the types of its parameters from the declaration. The variable is a
function pointer, `R(A, B)`, unless the value is a lambda that captures: then it has the
lambda's own type, and only a local that is not `static` can hold it.

```silver prints="8 9 6"
i64 double(i64 x) { return x * 2; }
&i64 first(&i64 a) { return a; }
i32 main() {
    i64 step = 5;
    i64 add(i64) = (x) [copy step] => x + step;
    i64 op(i64) = double;
    &i64 pick(&i64) = first;
    i64 n = 9;
    @println("{} {} {}", add(3), *pick(&n), op(3));
    return 0;
}
```

A variable without a value has the type before its name, and so do a field and a
parameter: `i64(i64) op;`. With a value, that order is an error that shows the
declaration to write. An alias of a function type goes before the name too, and stays a
function pointer.

```silver error="the parameter types follow the name"
i64 double(i64 x) { return x * 2; }
i32 main() {
    i64(i64) op = double;
    return 0;
}
```

Tests: `callable_declaration*`, `retired_function_pointer`

**`decl.const`** A `const` variable cannot change after it is initialized, directly
or through a `&mut` borrow. On a pointer, `const` applies to the value pointed
to (`type.pointer`).

```silver error="cannot assign to const variable"
const i32 limit = 1;
limit = 2;
```

Tests: `const_*`

**`decl.global`** The initializer of a global is computed at compile time. A global
without one is all zero bytes, if its type has such a value (`init.no-zero`). Constants can refer to each other in any order,
but not in a cycle.

**`decl.static`** A `static` local keeps its value between calls. Without an
initializer, it starts zero-initialized when its type has a zero value
(`init.no-zero`). Only a local can be `static`: a top-level declaration is hidden
from other modules with `private`, and `static` there is an error that says so.

```silver prints="1 2"
i32 next() {
    static i32 n;
    n += 1;
    return n;
}
i32 main() {
    @println("{} {}", next(), next());
    return 0;
}
```

```silver error="hidden from other modules with"
static i64 counter = 0;
i32 main() { return 0; }
```

Tests: `retired_static_item`

## Structs and enums

**`decl.struct`** A struct has fields, each ending in `;`. `{ .x = 1, .y = 2 }`
initializes by name and `{ 1, 2 }` by order. Either form must give every field
exactly once.

```silver error="missing field"
struct Point { i32 x; i32 y; }
i32 main() {
    Point p = { .x = 1 };
    return 0;
}
```

**`decl.array-init`** `{ 1, 2, 3 }` initializes an array by order and
`{ [2] = 5 }` by index. Elements that are not given are zero. Too many is an
error.

**`decl.enum`** An enum has variants, each ending in `;`: `A;`, `B(T, U);` or
`C { T x; }`. Without payloads, a variant can set its number with `= 3`, and the
next one continues from there. An enum with payloads needs a different number
for each variant.

**`decl.enum-display`** A variant can end with a `"display:text"` tag. When any
variant of an enum has one, the enum implements `Display`, and the text is what
`{}` prints for that variant. The text is a format string whose `{}` stand for the
payload values in order, so it needs exactly one for each value, and every value
it prints must be printable with `{}`. An untagged variant prints its name
exactly as declared. If it has payload values, it prints them in declaration
order inside parentheses, separated by `, `. An enum with a `display` tag cannot
also have a written `impl Display`.

```silver prints="missing input, InvalidPort, At(17)"
enum ConfigError { Missing "display:missing input"; InvalidPort; At(i64); }
i32 main() {
    @println("{}, {}, {}", ConfigError.Missing, ConfigError.InvalidPort, ConfigError.At(17));
    return 0;
}
```

**`decl.enum-value`** A value names the enum: `Shape.Circle(1.5)`. A pattern
does not have to (`match.pattern`).

## Traits and methods

**`trait.method`** An `impl T { ... }` block adds methods to a type. The first
parameter says how the method takes the value: `self` by value, `&self` and
`&mut self` by reference, `*self` by raw pointer. A function without one is
called on the type: `Vec<i64>.new()` or `T.make()`.

```silver prints="4"
trait Make { i32 make(); }
struct S { i32 a; }
impl Make for S { i32 make() { return 4; } }
i32 call<T{Make}>(&T _x) { return T.make(); }
i32 main() {
    S s = { .a = 1 };
    @println("{}", call(&s));
    return 0;
}
```

**`trait.impl`** `impl Trait for T` must define every method of the trait that has
no default body. A type implements a trait at most once for the same trait
arguments.

```silver error="missing method 'area'"
trait Area { f64 area(&self); }
struct Square { f64 side; }
impl Area for Square { }
i32 main() { return 0; }
```

A default method can bound a type parameter or associated type of its trait, as in
`where Item{Mark}`. Only the types that meet the bound have that method.

Tests: `trait_default_bound_missing`

**`trait.super`** `trait X = A + B { ... }` requires `A` and `B`. A type that
implements `X` must implement them too. `trait X = A + B;` is an alias: a type
has it when it has `A` and `B`, and nobody implements it directly.

Tests: `impl_supertrait_*`, `trait_alias_*`, `supertrait_*`

**`trait.same-name`** A call through a trait bound resolves to that trait's
method. Otherwise, if two methods with the same name fit a call equally well
(including across two bounds on a type parameter, or when one comes from a trait
and one does not), the call is an error; explicit trait qualification
(`Trait.method(...)`) selects the intended trait's method as a fallback.

```silver prints="2 2"
trait Named { i64 name(&self); }
struct S { i64 n; }
impl S { i64 name(&self) { return 1; } }
impl Named for S { i64 name(&self) { return 2; } }
i64 show<T{Named}>(&T x) { return x.name(); }
i32 main() {
    S s = { .n = 1 };
    @println("{} {}", show(&s), Named.name(&s));
    return 0;
}
```

```silver error="ambiguous overload for 'name'"
trait Named { i64 name(&self); }
struct S { i64 n; }
impl S { i64 name(&self) { return 1; } }
impl Named for S { i64 name(&self) { return 2; } }
i32 main() { S s = { .n = 1 }; return i32.low_bits(s.name()); }
```

An integer type's built-in methods, the `checked_*` ones it has (`expr.checked-arith`)
and `low_bits` and `same_bits`, cannot be declared for it again. The `impl` that does
so is the error.

```silver error="is a built-in method of"
trait Loud { i64 checked_add(self, i64 other); }
impl Loud for i64 { i64 checked_add(self, i64 other) { return 0; } }
i32 main() { return 0; }
```

Tests: `method_call_same_signature_ok`, `method_call_bound_ambiguous`,
`method_call_generic_bound_ambiguous`, `trait_bound_same_name_ok`,
`trait_qualified_errors`, `integer_method_conflict`

## Generics

**`generic.params`** A function, struct, enum, trait, `impl` or method can take
type parameters and constant parameters: `<T, const i64 N>`. Type parameters can
have defaults, after those that do not. A list has at least one parameter, and no
two type or constant parameters have the same name. None is named `Self`.

```silver error="duplicate generic parameter 'T'"
struct Pair<T, const i64 T> { T value; }
i32 main() { return 0; }
```

**`generic.impl-params`** An `impl` declares the type parameters of its type in a
list after `impl`: `impl<T> Box<T>`. A name in the arguments of the impl's type that
is neither a type nor in the list is an error that shows the list.

```silver error="an impl declares its type parameters after"
struct Box<T> { T value; }
impl Box<T> { T get(&self) { return self.value; } }
i32 main() { return 0; }
```

Tests: `retired_implicit_impl_parameter`, `impl_param_bound_*`

**`generic.hidden`** A method's type or constant parameter cannot have the name of
one of its `impl` or trait. Another type can have the name: inside the generic it
means the parameter.

```silver error="hides the one of its impl"
struct Box<T> { T value; }
impl<T> Box<T> { i64 size<T>(&self, T _x) { return @size(T); } }
i32 main() { return 0; }
```

Tests: `generic_hidden_parameter`, `trait_default_parameter_names_ok`

**`generic.bounds`** `T{A, B}` means `T` implements `A` and `B`. Each call checks
that the type arguments implement the bounds. A parameter takes its bounds in the
list that declares it. A `where` clause bounds the other names, such as a trait's
associated types, and `where T{A}` for a `T` of the same list is an error that
names `<T{A}>`.

```silver error="is a parameter of this list, so its bound goes there"
trait Named { i64 id(&self); }
i64 show<T>(&T value) where T{Named} { return value.id(); }
i32 main() { return 0; }
```

Tests: `retired_own_parameter_where`

**`generic.checked-once`** A generic body is checked where it is written, not where
it is used. It can call a method or use an operator on a `T` only if a bound of
`T` declares it, and it can copy a `T` only if `T` has a `Copy` bound.

```silver error="cannot call method"
i64 show<T>(&T value) { return value.id(); }
i32 main() { return 0; }
```

Tests: `generic_*`, `bound_*`

**`generic.instances`** Each set of type arguments that a generic declaration is
used with makes one instance, and the program holds all of them. A generic may
lead to other instances of itself if there are finitely many: a function by its
calls, a type by its fields, also behind a pointer, and a destructor by the values
it drops. A chain that always needs larger types has none that is last, even if a
run would stop, and is an error. The compiler does not prove which chains end: it
gives up after 64 larger instances in one chain, or earlier if the types get very
large or very many, and names the limit.

```silver error="generic recursion keeps needing larger types"
struct Tag<T> { T value; }

i64 depth<T{Copy}>(&T value, i32 n) {
    if (n == 0) { return 0; }
    Tag<T> larger = { .value = *value };
    return 1 + depth(&larger, n - 1); // depth<Tag<T>>, depth<Tag<Tag<T>>>, ...
}

i32 main() {
    i32 start = 1;
    return i32.low_bits(depth(&start, 3));
}
```

**`generic.callable`** `F{Out(In)}` means a value of type `F` can be called many
times with an `In` and returns an `Out`. Functions and lambdas fit, except a
lambda that moves a captured value out.

```silver prints="11"
i64 twice<F{i64(i64)}>(F f, i64 x) { return f(f(x)); }
i32 main() {
    i64 step = 5;
    @println("{}", twice((i64 x) [copy step] => x + step, 1));
    return 0;
}
```

Tests: `callable_bound_*`

**`generic.infer`** Type arguments come from the call's arguments and then from the
type the context expects. One that neither decides is an error. A function call
can also write them: `make<i32>()`. A method call cannot.

```silver error="no argument and no expected type decides it"
struct Tag<T> { i64 size; }
Tag<T> make<T>() { return { .size = @size(T) }; }

i64 relay<T>() {
    Tag<T> tag = make(); // the declared type decides
    let other = make();  // nothing does: `T` is another parameter here
    return tag.size + other.size;
}

i32 main() { return i32.low_bits(relay<i32>()); }
```

Tests: `generic_call_bindings_ok`, `generic_call_uninferred`,
`generic_method_uninferred`, `generic_expected_type_unmet_bound`,
`generic_param_named_like_type_ok`, `generic_overload_partly_open_ok`,
`generic_overload_open_bound_ok`, `method_call_type_arguments_ok`,
`method_call_receivers_ok`, `method_call_through_bound_ok`,
`method_call_implicit_ok`, `index_set_type_arguments_ok`

**`generic.defaults`** A type argument that a written type leaves out is its
parameter's default. `Box<T>` and `Box<T, i32>` are one type if that default is
`i32`.

Tests: `generic_default_arguments_ok`

**`generic.copy`** `Copy` is a built-in bound for the types that `own.copy` lists.

## Attributes and configuration

**`decl.attribute`** `#[name]` or `#[name(args)]` before an item changes how it is
compiled. The attributes are `align`, `inline(always)`, `kernel`, `link`,
`link_module`, `link_name`, `no_sanitize`, `noreturn`, `packed`, `repr(C)`,
`safe`, `serialize`, `target_feature`, `test` and `used`. `#[cfg]`, `#[export]`,
`#[serialise]` and `#[volatile]` are errors that name their replacement
(`decl.cfg`, `#[used]`, `#[serialize]`), and so is a `#[serialize]` format other
than `json`.

```silver error="is kept with"
#[volatile]
i32 shim() { return 0; }
i32 main() { return 0; }
```

Tests: `retired_keep_attribute`

**`decl.cfg`** A top-level `if (@cfg(key)) { ... } else { ... }` keeps or drops
items before their names and imports are looked up. A key that is not set is
false. `cpu.*` keys are tested when the program runs, so they cannot select items.
`#[cfg(key)]` is an error that names the `if` to write.

```silver error="conditional compilation is written"
#[cfg(os.linux)]
i64 only_on_linux() { return 1; }
i32 main() { return 0; }
```

Tests: `cfg_else_if_branch`, `retired_cfg_attribute`

**`decl.macro`** `macro` defines a macro and `@name(...)` calls it. A macro
substitutes expressions, so an argument runs as many times as the macro uses it.
See [user macros](../macros.md).
