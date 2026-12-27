# Lambdas that say what they capture

The adopted design. The maintainer decided on 2026-12-27: the form of the declaration, a
capture list that can move, copy and borrow, an error for a local that is not in it, and
that globals need no capture.

This is a plan. [The spec](../spec/README.md) says what programs do today, and each rule
moves there in the PR that implements it.

## The form

```silver
i64 step = 5;
i64 add(i64) = (x) [copy step] => { return x + step; };
i64 nine = add(4);
```

- `i64 add(i64)` declares the name, the result and the parameter types.
- `(x)` names the parameters. `[copy step]` lists the captures. Without captures the
  list is left out.
- The body is a block or an expression: `(x) [copy step] => x + step`.

An argument has no declaration, so it is only the right side:

```silver
i64 total = v.iter().map((x) [copy step] => x + step).sum();
```

The form also declares a function pointer: `i64 op(i64) = double;` replaces
`i64(i64) op = double;`. The type itself is still written `i64(i64)`, as in `F{i64(i64)}`.

## Captures

### 1. A lambda owns what it copies or moves

`copy x` copies the value when the lambda is made. `move x` moves it in, and `x`
cannot be used afterwards, also if its type copies. The lambda drops what it owns.

So a capture lives exactly as long as the lambda, and the lambda can outlive the block
it was made in. Two things still have to be checked:

- **What a capture refers to.** An owned struct that holds a `&i64` still borrows that
  number. The lambda carries every borrow that its captures carry, through structs,
  reborrows, other lambdas and lazy iterator adapters.
- **What a result refers to.** A capture dies with the lambda, so this is an error:

```silver
&i64 bad() {
    i64 n = 1;
    &i64 read() = () [move n] => { return &n; };
    return read(); // n is inside the lambda, which ends here
}
```

If the compiler cannot tell where a reference comes from, it may not leave the function.

### 2. A borrow is written down

`[&x]` borrows `x`, and `[&mut x]` borrows it to change it:

```silver
i64 seen = 0;
v.iter().for_each((x) [&mut seen] => { seen += x; });
```

While the lambda can still run, `x` cannot be moved, dropped or changed outside, and with
`[&mut x]` it cannot be read there either. The lambda cannot outlive `x`. Inside the body the name means
the variable itself, so `seen += x` needs no `*`.

A reference is a value too. One that already exists can be captured with `copy`, or with
`move` if it is a `&mut`, and it keeps its borrow. The borrow checker follows a captured
reference today. It loses one inside a captured struct, which is a bug to fix first
([#331](https://github.com/CierCier/silver/issues/331)).

### 3. A copy is read-only

```silver
i64 seen = 0;
v.iter().for_each((x) [copy seen] => { seen += x; }); // error
```

This would change the copy and leave `seen` at 0. The error names `[&mut seen]`, or
`[move seen]` for a lambda that keeps its own count. Read-only also rules out a method
that changes the copy, and `&mut seen`.

### 4. `copy` needs a type that copies

`copy name` with a `String` is an error. A copy that allocates should be visible:
clone it first, and move the clone.

## What the compiler says

A name that exists outside but is not captured:

```text
error: no identifier `step` in scope
  help: it is a local of the enclosing function; capture it: [copy step]
```

The advice follows from the rest of the function:

| Used after the lambda is made | Type copies | Advice |
| --- | --- | --- |
| No | Either | `move x` |
| Yes | Yes | `copy x` |
| Yes, and the lambda only reads it | No | `&x`, or clone it first |
| Yes, and the lambda changes it | Either | `&mut x` |
| Yes, and the lambda consumes it | No | Clone it first, and move the clone |

- In a loop, a variable from outside the loop counts as used after: the next round needs it.
- A use in a `defer` counts as well.
- `&x` is never the advice for a lambda that leaves the block of `x`.

Two more errors: a capture that the body does not use, and a name that is listed twice.

## What needs no capture

Globals, functions, types, constants known at compile time, and type parameters of the
enclosing function. They exist for the whole run. A lambda inside a lambda captures
from the outer one, which has to list the name as well.

## What has to be fixed first

- **A captured struct with a reference inside.** The lambda forgets the borrow, and
  this compiles today ([#331](https://github.com/CierCier/silver/issues/331)):

```silver
struct H { &i64 r; }
i64 n = 1;
H h = { .r = &n };
let f = () => *h.r;
n = 2;          // must be an error, as it is without the lambda
i64 seen = f();
```

- **A `str` that points into a `String`.** The borrow checker does not follow it
  ([#329](https://github.com/CierCier/silver/issues/329)).

## What can still go wrong

- **A raw pointer.** Capturing one is as unsafe as storing one. Using it in the body
  already needs what `safe.ops` asks for.
- **A lambda that moves a capture out** can run once. It is still an error where a
  callable may run many times.
- **A lambda on another thread.** Its captures have to be allowed to cross threads, like
  the arguments of `launch`.

## What breaks

Silver has 134 lambdas in its 695 files, and 84 capture nothing. Of the other 50, 23
only read values that copy, 12 move something in, 8 read something large by reference
and 7 change a variable outside. So about a third would use `&x` or `&mut x`.

A lambda without the list that uses a local is an error, so no program changes its
meaning (`C2`).

## Later

- Returning a lambda that captures. Owning the captures makes it safe, but the
  function needs a way to write the result type. A function pointer has no room for them.
- `launch` with a lambda, and lambdas in generic functions, which are errors today.
