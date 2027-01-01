# Ownership and borrowing

## Owners

**`own.one`** Every value has one owner: a variable, a field, an element or a
temporary. When the owner goes away, the value is destroyed.

**`own.copy`** Some types copy. These are the scalar types, `str`, raw pointers,
shared references, function pointers, and any struct, enum, tuple or array made
only of types that copy, as long as it does not implement `Drop`. Using such a
value copies its bytes and leaves the original usable. A `&mut`, and any type that holds
one, does not copy.

**`own.move`** Every other value has to be moved. `move x` hands the value to a new
owner and leaves the place `x` empty. Storing or passing a bare `x` is an error,
whether `x` is a variable, a field, an element or what a raw pointer points to.
Each result of a `match` or `?:`, and each argument of `launch`, is stored too. A
value that no place holds, such as the result of a call, needs no `move`.

```silver error="which is not copied, and 'x' is used again"
struct Held { &mut i64 r; }
i32 main() {
    i64 n = 1;
    Held x = { .r = &mut n };
    Held y = x;
    *x.r = 2;
    *y.r = 3;
    return 0;
}
```

Tests: `mutable_reference_copied`

**`own.move-bare`** Two forms move without the word. `return x` does if `x` is a
local variable or a part of one, because the function ends there. The receiver of
a method that takes `self` by value does, as in `x.unwrap()`, and so do `x ? other`
and `for a in x`, which take `x` in the same way.

```silver error="use of moved value 'found'"
import std.string;
import std.optional;
Optional<String> found = Some(String.from_str("text"));
String text = found.unwrap();
@println("{}", found.is_some());
```

```silver error="use of moved value 'a'"
import std.string;
String a = String.from_str("text");
String b = move a;
@println("{}", a);
```

**`own.move-reference`** A reference does not own what it refers to, so the owner
still destroys it. Storing or passing a bare `*r`, or a field reached through `r`, is
an error if the value has to be moved. `move *r` takes the value through a `&mut`
reference that a variable holds, and `own.refill` says what has to follow. Through a
`&` reference it is an error.

```silver error="cannot take a 'String' out of a shared reference"
import std.string;
void eat(String s) { }
void read(&String view) { eat(*view); }
i32 main() {
    String a = String.from_str("text");
    read(&a);
    return 0;
}
```

Tests: `shared_reference_move`, `mut_reference_bare_move`, `reference_move_ok`

**`own.refill`** The owner goes on using a value that it lent. So after `move *r`,
`move r.x`, `wait *r` or `r.drop()`, every path has to assign the place again before
the function returns, `r` leaves its scope, or `r` is made to refer to something else.
Until then the place is empty (`own.path`). The same holds for `move self.x`,
`self.x.drop()` and `self.drop()` in a `*self` method. The `drop` of an enum is the
exception (`own.drop`).

```silver error="is taken out of a reference, and some path leaves it empty"
struct D { i32 n; }
impl Drop for D { void drop(*self) { } }
void eat(D d) { }
void take(&mut D r) { eat(move *r); }
i32 main() { return 0; }
```

```silver prints="1 2"
struct D { i32 n; }
impl Drop for D { void drop(*self) { } }
D replace(&mut D r, D next) {
    D old = move *r;
    *r = move next;
    return old;
}
i32 main() {
    D d = { .n = 1 };
    D old = replace(&mut d, { .n = 2 });
    @println("{} {}", old.n, d.n);
    return 0;
}
```

```silver error="'self.d' is dropped by hand, and its owner drops it again"
struct D { i32 n; }
impl Drop for D { void drop(*self) { } }
struct Pair { D d; }
impl Pair { void clear(*self) { self.d.drop(); } }
i32 main() { return 0; }
```

Tests: `reference_left_empty`, `reference_refilled_ok`, `field_dropped_by_hand*`

**`own.move-convert`** A value that converts to a view on its own, as in
`Slice<i64> view = items`, is only read, and so is the operand of a `cast` block, as in
`str(text)` (`conv.user-operand`). The value stays with its owner.

**`own.global`** Nothing can move a global variable's value, or a part of it, because
the rest of the program still reads it. This includes `return` and receivers.

```silver error="a global keeps its value"
import std.string;
String name;
String take_name() { return name; }
i32 main() { return 0; }
```

**`own.clone`** `Clone` is a trait in `std.clone`, and `x.clone()` makes a second value,
in the way the type defines. The compiler never adds the call: a program that
duplicates such a value says so. A collection has a `clone` if its elements do.

```silver prints="text text"
import std.string;
String a = String.from_str("text");
String b = a.clone();
@println("{} {}", a, b);
```

**`own.move-hint`** The error for a missing `move` suggests the fix. If the place is used
again, later in its scope or in the next turn of a loop, it suggests `.clone()`.
If not, it suggests `move`. If the place is used again and its type has no
`clone`, it says so and suggests a borrow. For a global it always suggests
`.clone()` or a borrow.

```silver error="not copied implicitly; write"
import std.string;
String a = String.from_str("text");
String b = a;
```

```silver error="is used again; write"
import std.string;
String a = String.from_str("text");
String b = a;
@println("{}", a);
```

Tests: `bare_move_*`, `for_item_moved_twice`, `clone_element_missing`

**`own.path`** Using a place is an error if any path to it has emptied it. This
covers branches, loops, `break`, `continue` and `defer`. Assigning a new value
makes the place usable again.

```silver error="use of possibly moved value 's'"
import std.string;
void eat(String s) { }
i32 main() {
    String s = String.from_str("text");
    for i in 0..2 { eat(move s); }
    return 0;
}
```

Tests: `use_after_move`, `moved_sibling_*`

**`own.partial`** A field can be moved out on its own, and the other fields stay
usable. The struct as a whole is not usable until the field has a value again.
A field cannot be moved out of a type that implements `Drop`.

**`own.element`** An array element can be moved out by constant index. After a move
by variable index, no element is usable until that element has a value again. An
assignment does that if it surely names the same element: `a[i]` after `move a[i]`,
where `i` is a constant, or a local variable that cannot have changed in between.
Assigning the whole array does it too. An element cannot be moved out of a
`Vec`, `Slice` or other container by indexing: use a method such as `take` or
`pop`.

```silver error="use of partially moved value 'names[1]'"
import std.string;
String names[2];
names[0] = String.from_str("a");
names[1] = String.from_str("b");
i32 i = 0;
String first = move names[i];
String second = move names[1];
```

```silver error="use of partially moved value 'a': 'a[i]' was moved"
struct D { i32 n; }
impl Drop for D { void drop(*self) { } }
void eat(D d) { }
i32 main() {
    D a[2] = { { .n = 1 }, { .n = 2 } };
    i32 i = 0;
    i32 j = 1;
    eat(move a[i]);
    a[j] = { .n = 3 };
    return a[i].n;
}
```

```silver prints="3 2"
struct D { i32 n; }
impl Drop for D { void drop(*self) { } }
void eat(D d) { }
i32 main() {
    D a[2] = { { .n = 1 }, { .n = 2 } };
    i32 i = 0;
    eat(move a[i]);
    a[i] = { .n = 3 };
    @println("{} {}", a[0].n, a[1].n);
    return 0;
}
```

Tests: `element_moved_twice`, `element_refilled_*`

## Destruction

**`own.drop`** A type implements `Drop` with `void drop(*self)` or `void
drop(&mut self)`. Destroying a value calls its `drop`, then destroys its fields
in the order they are declared, or its elements by index. A `drop` method must
not destroy the fields itself. An enum that implements `Drop` is the exception:
its `drop` must destroy the payload.

```silver error="Drop requires"
struct D { i32 n; }
impl Drop for D { void drop(self) { } }
i32 main() {
    D d = { .n = 1 };
    return 0;
}
```

Tests: `generic_drop_type_named_like_parameter_ok`

**`own.drop-order`** Leaving a block destroys its variables in reverse order of
declaration, in one sequence with its `defer` statements. Places that are empty
are skipped.

```silver prints="end 3 defer 2 W 0 1"
struct D { i32 n; }
impl Drop for D { void drop(*self) { @print("{} ", self.n); } }
struct W { D a; D b; }
impl Drop for W { void drop(*self) { @print("W "); } }
i32 main() {
    W w = { .a = { .n = 0 }, .b = { .n = 1 } };
    D x = { .n = 2 };
    defer @print("defer ");
    D y = { .n = 3 };
    @print("end ");
    return 0;
}
```

**`own.drop-assign`** Assigning to a place destroys the value it held.

**`own.drop-param`** A by-value parameter is destroyed when the called function
returns.

**`own.drop-temp`** A temporary whose field, method or view is used lives until the end
of the enclosing block, like a variable without a name.

**`own.drop-call`** `x.drop()` destroys `x` early, its fields included. `x` is empty
afterwards.

```silver prints="outer inner end"
struct In { i32 n; }
impl Drop for In { void drop(&mut self) { @print("inner "); } }
struct Out { In i; }
impl Drop for Out { void drop(*self) { @print("outer "); } }
i32 main() {
    Out x = { .i = { .n = 1 } };
    x.drop();
    @print("end");
    return 0;
}
```

Tests: `view_of_temporary_*`, `view_use_after_drop`

## References

**`borrow.live`** A reference, and a view such as a slice, a `str` or an iterator, never
outlives what it refers to. The compiler rejects returning one to a local, storing one
in something that lives longer, and using one after its target was moved, destroyed or
left its scope. A string literal is always alive.

```silver error="reference to a block-local value escapes its scope"
i32 outer = 0;
&i32 r = &outer;
{ i32 inner = 1; r = &inner; }
@println("{}", *r);
```

```silver error="returned reference does not outlive the function"
import std.string;
str name() {
    String s = String.from_str("text");
    return s.to_str();
}
i32 main() { return 0; }
```

Tests: `str_borrows*`

**`borrow.exclusive`** While a `&mut` borrow of a place is in use, nothing else can read,
write or borrow that place. While a `&` borrow is in use, the place can be read
and borrowed with `&`, but not changed or moved. A borrow is in use until the last use of the
reference, not until the end of the block. Using a value uses every borrow it holds, and
every borrow held by what it refers to.

```silver error="cannot borrow 'v' as mutable because it is already borrowed as shared"
import std.mem.vec;
Vec<i64> v;
v.push(1);
&i64 first = v.get_ref(0);
v.push(2);
@println("{}", *first);
```

```silver error="cannot assign to 'n' because it is borrowed"
struct Holder { &i64 r; }
i32 main() {
    i64 n = 1;
    Holder h = { .r = &n };
    &Holder p = &h;
    n = 2;
    return i32.low_bits(*p.r);
}
```

**`borrow.reborrow`** Using a `&mut` is a use of what it refers to. Storing or passing
one, as in `y = x` or `f(x)`, borrows `*x` again. While the new borrow is in use, `x` cannot
be used, and afterwards it can. Taking a `&mut` out of an element, as in `y = v[0]`,
borrows all of `v`. Pointing `x` at something else does not affect the views
that were taken through it before.

```silver error="cannot borrow 'x' as mutable because it is already borrowed as shared"
import std.mem.vec;
Vec<i64> v;
v.push(1);
&mut Vec<i64> x = &mut v;
&i64 first = x.get_ref(0);
x.push(2);
@println("{}", *first);
```

```silver prints="3"
void bump(&mut i64 n) { *n += 1; }
i32 main() {
    i64 n = 1;
    &mut i64 x = &mut n;
    bump(x);
    bump(x);
    @println("{}", *x);
    return 0;
}
```

Tests: `borrow_local_reference*`, `mutable_reference_twice`

**`borrow.place`** Borrows of different fields of one variable do not conflict. All
elements of an array or a collection count as one, whatever their indexes. So while an
element is borrowed, no element can be changed.

```silver error="cannot borrow 'rows' as mutable because it is already borrowed as shared"
import std.mem.vec;
Vec<i64> rows[2] = { Vec<i64>.new(), Vec<i64>.new() };
rows[0].push(1);
&i64 first = rows[0].get_ref(0);
rows[0].push(2);
@println("{}", *first);
```

Tests: `element_changed_while_borrowed`

**`borrow.shared-read`** Nothing can be written through a `&T`, or through a view made
from one. That includes what a `&mut` refers to, if the `&mut` is found through the `&T`. A call that moves such a view to another place does not change that.

```silver error="cannot write through a shared reference"
i32 a = 5;
&i32 r = &a;
*r = 1;
```

**`borrow.result`** The result of a call borrows what the function's body can return.
That is each argument that some `return` can pass on: the argument itself, a view into
it, or a view that it holds. The caller keeps those borrowed while it uses the result,
and no others, so a change to a body can make a caller an error. This applies to every
result that can hold a view, such as a `str`, a struct with a reference in it or an
`Optional<&T>`.

```silver error="cannot assign to 'b' because it is borrowed"
&i32 larger(&i32 x, &i32 y) {
    if (*x > *y) { return x; }
    return y;
}
i32 main() {
    i32 a = 1;
    i32 b = 2;
    &i32 r = larger(&a, &b);
    b = 3;
    return *r;
}
```

```silver prints="1"
&i64 first(&i64 a, &i64 b) { return a; }
i32 main() {
    i64 x = 1;
    i64 y = 2;
    &i64 r = first(&x, &y);
    y = 5;
    @println("{}", *r);
    return 0;
}
```

Tests: `borrow_result_*`, `str_borrows*`

**`borrow.result-unknown`** If the compiler cannot see the body, as for a function
pointer, a method of a trait bound or a C function, the result borrows every argument
that could give it a view.

```silver error="cannot borrow 'b' as mutable because it is already borrowed as shared"
import std.string;
str first(&String a, &String b) { return a.to_str(); }
i32 main() {
    String a = String.from_str("a");
    String b = String.from_str("b");
    str(&String, &String) f = first;
    str text = f(&a, &b);
    b.push_str("c");
    @println("{}", text);
    return 0;
}
```

**`borrow.stored`** A call can store what one argument holds, or the argument itself, in a
place that a `&mut` or raw pointer argument leads to. That place then holds the borrow, as
if the caller had stored it. The compiler follows this through the bodies of the functions
that the call runs, and of the destructors that run there. If it cannot see a body, as for a
function pointer or a method of a trait bound, the call is taken to store anything it could.

```silver error="reference to a block-local value escapes its scope"
struct Pair { &i64 a; &i64 b; }
impl Pair { void link(&mut self) { self.a = self.b; } }
i32 main() {
    i64 n = 1;
    Pair p = { .a = &n, .b = &n };
    {
        i64 m = 2;
        p.b = &m;
        p.link();
        p.b = &n;
    }
    return i32.low_bits(*p.a);
}
```

A copy of a `&T`, or of a slice, that is read from a field behind a reference parameter
borrows what it refers to. It does not borrow the parameter, unless it could refer to an
element or a payload that the parameter owns:

```silver run
struct Holder { &i64 r; }
void swap_refs(&mut Holder a, &mut Holder b) {
    &i64 t = a.r;
    a.r = b.r;
    b.r = t;
}
i32 main() {
    i64 n = 1;
    i64 m = 0;
    Holder a = { .r = &n };
    Holder b = { .r = &m };
    swap_refs(&mut a, &mut b);
    b.r = &m;
    return i32.low_bits(*a.r);
}
```

Tests: `call_stores_view*`

**`borrow.lifetime`** Silver has no lifetime names. A `'a` in a parameter list
(`<'a, T>`), a reference (`&'a T`) or a `where` clause is an error that names the
replacement: write the reference without it, and `borrow.result` decides what a call
borrows.

```silver error="lifetime names were removed"
&i32 same<'a>(&'a i32 x) { return x; }
```

Tests: `retired_lifetime`

**`borrow.raw`** Raw pointers do not borrow, and neither does a struct for a raw pointer
in one of its fields. The compiler does not check that the value they point to is alive
(`safe.ops`).

Tests: `raw_field_views_ok`, `borrow_*`, `view_*`, `shared_ref_*`

## Initialization

**`init.before-use`** `T x;` declares a variable without a value. It must be assigned on
every path before it is read, borrowed as `&` or moved. Writing through a reference or
pointer reads it. `a && b` runs `b` only if `a` holds, so `if (init(&x) && x > 0)` can
read `x`.

```silver error="use of uninitialized value 's'"
import std.string;
String s;
String t = move s;
```

```silver error="use of uninitialized value 'r'"
&i32 r;
@println("{}", *r);
```

**`init.in-place`** Calling a `*self` or `&mut self` method on a variable without a value
can initialize it. That is what makes `Vec<i64> v; v.push(1);` valid. So can lending it
as `&mut x` or a slice, or taking its address as a `T*` or an integer. The storage
starts as zero bytes, which is what such a borrow finds in it.

**`init.partial`** Assigning a part of a variable, such as a field or `a[0]`,
initializes it. The parts not assigned are zero bytes.

**`init.no-zero`** Zero bytes are not a value of a reference, of an enum without a variant
numbered 0, or of a type that has to hold one of these. `init.in-place` applies to such a
type only through a raw pointer, and every path has to assign each such part by itself
before it is read. Writing `a[i]` with a computed `i` does not count. A global, a
`static`, `{}` or an array initializer that would leave one of them zero is an
error.

```silver error="use of uninitialized value 'v.at'"
struct View { &i32 at; i32 size; }
i32 main() {
    View v;
    v.size = 1;
    return *v.at;
}
```

```silver error="'shared' needs an initializer"
&i32 shared;
i32 main() { return *shared; }
```

Tests: `uninitialized_*`
