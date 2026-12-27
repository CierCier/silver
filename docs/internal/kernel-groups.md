# Draft: workgroup kernels (`D38`)

Status: **draft for the maintainer's decision.** Nothing here is implemented. After
approval, the rules move to [Compute kernels](../spec/kernels.md), and this file is
deleted.

Items marked **[n]** go beyond the current spec text or change it. They match the
[decisions](#decisions) at the end. Everything else is already decided by
`kernel.group`, `kernel.local`, `kernel.uniformity` and `kernel.accum`.

## The model

A `Kernel<D>` function runs once per element. A `Group<D, S>` function runs once per
**workgroup**, a block of `S` neighboring elements. Its body has two levels:

- **Group scope** runs once per workgroup.
- A **phase**, `for l in g.lanes() { ... }`, runs once per lane of the workgroup, in no
  particular order. The next statement starts after every lane has finished.

Lanes share memory through `Local`. There is no barrier to write, so none can be
missing or misplaced.

```silver
#[kernel]
void matmul_tiled<T{Copy, Numeric}, const i64 S>(
    Group<2, { S, S }> g, Input<T, 2> a, Input<T, 2> b, Output<T, 2> c
) {
    Local<T, 2, { S, S }> ta;
    Local<T, 2, { S, S }> tb;
    Local<T, 2, { S, S }> acc;
    acc.fill((T)0);
    for (i64 j = 0; j < a.dim(1); j += S) {          // group scope
        for l in g.lanes() {                         // phase 1: load two tiles
            i64[2] at_a = { g.origin(0) + l.row(), j + l.col() };
            i64[2] at_b = { j + l.row(), g.origin(1) + l.col() };
            ta[l] = a.contains(at_a) ? a[at_a] : (T)0;
            tb[l] = b.contains(at_b) ? b[at_b] : (T)0;
        }
        for l in g.lanes() {                         // phase 2: multiply them
            T sum = acc[l];
            for (i64 t = 0; t < S; t += 1) {
                sum += ta[{ l.row(), t }] * tb[{ t, l.col() }];
            }
            acc[l] = sum;
        }
    }
    for l in g.items() { c[l] = acc[l]; }            // only lanes inside the grid
}
```

The caller writes the workgroup size, because no tensor argument implies it:

```silver
matmul_tiled<f32, 16>(&dev, &a, &b, &mut c);
```

Silver takes either all generic arguments or none, and const parameters have no
defaults. This draft does not change that. A std wrapper can pick the size.

## API

### `Group<D, S>`: the first parameter

`D` is the rank and `S` is an `i64[D]` of lanes per axis. Both can be const-generic.

| Member | Meaning |
| --- | --- |
| `g.position`, `g.axis(d)`, `g.row()`, `g.col()`, `g.depth()` | The workgroup's coordinate among the workgroups |
| `g.index()` | Its row-major index among the workgroups |
| `g.shape`, `g.count()` | Workgroups per axis, and in total |
| `g.extent(d)`, `g.lane_count()` | Lanes along an axis (`S[d]`), and in total |
| `g.origin(d)` | Grid coordinate of the workgroup's first lane (`g.axis(d) * S[d]`) |
| `g.grid_position(l)` **[1]** | Grid coordinate of lane `l`, as `i64[D]` |
| `for l in g.lanes()` | A phase over every lane |
| `for l in g.items()` | A phase over the lanes inside the grid |

### `Lane<D, S>`: the loop variable of a phase

| Member | Meaning |
| --- | --- |
| `l.position`, `l.axis(d)`, `l.row()`, `l.col()`, `l.depth()` | Coordinate inside the workgroup |
| `l.index()` | Row-major index inside the workgroup |

`view[l]` always means the lane's own element of that view.

### Views

| View | In a phase | At group scope |
| --- | --- | --- |
| `Input<T, R>` | `src[pos]`; `src[l]` when `R == D` **[1]** | `src[pos]` |
| `Output<T, D>` | `dst[l]` read and write, only in `items()` | shape only |
| `GroupOutput<T, D>` | shape only | `dst[g] = value`, write only |
| `Accum<T, R>` | `add`, `min`, `max`: once per lane | the same: once per workgroup **[5]** |
| `Local<T, R, E>` | see below | see below |

`src[l]` reads at `g.grid_position(l)`. In `lanes()` that can be outside the tensor,
which traps like any other bad index.

### `Local<T, R, E>`: memory shared by one workgroup

```silver
Local<f32, 2, { S, S }> tile;
```

It is declared at the top level of the kernel body, without a value. `T` is kernel data
(`kernel.data`), `R` the rank and `E` the elements per axis. `E` can differ from the
workgroup's `S` **[2]**. A `Local` has no useful contents until the kernel writes them.

| Use | Where | Needs |
| --- | --- | --- |
| `tile[l]`, `tile[l] = v`, `tile[l] += v` | phase | `R == D` and `E == S` |
| `tile[pos]` (read) | phase or group scope | |
| `tile.add(pos, v)`, `.min(pos, v)`, `.max(pos, v)` **[3]** | phase | an `Accum` element type |
| `tile.fill(v)` **[2]** | group scope | |
| `tile.sum()`, `tile.min()`, `tile.max()` | group scope | an `Accum` element type |
| `tile.len()`, `tile.dim(d)`, `tile.ndim()` | anywhere | |

The collectives take no arguments and return a `T` that group scope can use.

## Rules

Each rule becomes an entry in the spec, with a passing and a failing example.

**`kernel.group`** A `#[kernel]` may take `Group<D, S>` as its first parameter in
place of `Kernel<D>`. Its body runs once per workgroup. It returns `void` and has at least
one `Output`, `GroupOutput` or `Accum` parameter.

**`kernel.group-grid`** The kernel's outputs decide how many workgroups run **[6]**:

| Parameters | Workgroups per axis | Grid |
| --- | --- | --- |
| Any `Output` | the `Output` shape divided by `S`, rounded up | the `Output` shape |
| No `Output`, any `GroupOutput` | the `GroupOutput` shape | that shape times `S` |
| Only `Accum` | the shape of the rank-`D` `Input`s divided by `S`, rounded up | that shape |

Every `GroupOutput` has one element per workgroup. Any other shape returns
`KernelError.ShapeMismatch`. `try_<name>` returns the number of workgroups.

**`kernel.group-limit`** Each extent in `S` is at least 1. A workgroup has at most 1,024
lanes and its `Local`s take at most 48 KiB, including up to 256 bytes that the compiler
needs for collectives. More is a compile-time error **[7]**.

**`kernel.phase`** `for l in g.lanes()` and `for l in g.items()` are statements at group
scope. They cannot nest, and `lanes()` and `items()` have no other use. Every lane of
a phase finishes before the next statement of group scope starts.

**`kernel.phase-exit`** `continue` ends the lane's part of the phase. `return`, and a
`break` that would leave the phase, are errors. Loops inside the phase can use both
`break` and `continue`.

**`kernel.phase-capture`** A phase can read the variables of group scope but not change
them, directly or through a borrow. Their types must be kernel data (`kernel.data`), so
a phase cannot reach group-scope variables through a pointer, reference or slice.

**`kernel.uniformity`** Every value at group scope is the same for all lanes. The
compiler proves this for each condition, loop bound and `match` value that encloses
a phase or a collective, and rejects the kernel if it cannot. Uniform values are
uniform parameters, `Group` members, view shapes, elements of an `Input` or `Local` read
at group scope **[4]**, collectives, and anything computed from these.

**`kernel.local`** A `Local` is declared at the top level of a `Group` kernel's body. It
cannot be copied, borrowed, returned, passed to a function or accessed as raw memory.

**`kernel.local-init`** A `Local` must be written completely before it is read. `fill`
does this, and so does a `lanes()` phase that assigns `tile[l]` on every path. `items()`
does not, because it can skip lanes. A lane can also read a `tile[l]` that it has
already written in the same phase.

**`kernel.local-use`** Within one phase, each `Local` is used in one way **[8]**:

1. **own**: only `tile[l]`, read or written
2. **gather**: only reads, at any position, including `tile[l]`
3. **accumulate**: only one of `add`, `min` or `max` **[3]**

So no lane can read an element while another writes it.

**`kernel.group-output`** `dst[g] = value` at group scope writes the workgroup's own
element. A `GroupOutput` cannot be read, and takes no other index.

**`kernel.collective`** `sum()`, `min()` and `max()` combine every element of an
initialized `Local`. Integer sums wrap. The order of floating-point additions is
unspecified. NaN and signed zeros behave as in `kernel.accum`.

`kernel.no-escape`, `kernel.no-lambda`, `kernel.device`, `kernel.trap` and
`kernel.alias` apply to `Group`, `Lane` and `GroupOutput` as they do to `Kernel` and
`Output`.

## More examples

**One value per workgroup, then one total.** Contended atomics drop from one per
element to one per workgroup:

```silver
#[kernel]
void total<const i64 W>(Group<1, { W }> g, Input<f64, 1> src, Accum<f64, 1> out) {
    Local<f64, 1, { W }> part;
    part.fill(0.0);
    for l in g.items() { part[l] = src[l]; }
    out.add({ 0 }, part.sum());
}
```

**Histogram.** It needs decisions 2 and 3, because the bins differ in number from
the lanes and any lane can hit any bin:

```silver
#[kernel]
void histogram<const i64 W, const i64 B>(
    Group<1, { W }> g, Input<i32, 1> src, Accum<i64, 1> bins
) {
    Local<i64, 1, { B }> mine;
    mine.fill(0);
    for l in g.items() { mine.add({ src[l] }, 1); }
    for l in g.lanes() {
        for (i64 b = l.index(); b < B; b += g.lane_count()) { bins.add({ b }, mine[{ b }]); }
    }
}
```

**Rejected:**

| Code | Message |
| --- | --- |
| `i64 n = 0; for l in g.lanes() { n += 1; }` | `'n' belongs to the whole workgroup, so a phase cannot change it; use a Local` |
| `for l in g.lanes() { for m in g.lanes() { } }` | `phases cannot nest` |
| `for l in g.lanes() { return; }` | `a phase cannot return; use 'continue' to end this lane's part` |
| `for l in g.lanes() { t[l] = t[{ 0 }]; }` | `'t' is written at [l] and read at other positions in one phase; split it into two phases` |
| `Local<f32, 1, { W }> t; f32 x = t.sum();` | `'t' is read before every element is written; call t.fill(value) or write t[l] in a lanes() phase` |
| `for l in g.lanes() { dst[l] = 1.0; }` | `'dst' can only be written in items(), because lanes() can leave the grid` |
| `Group<1, { 2048 }> g` | `a workgroup has at most 1024 lanes, and this one has 2048` |

## Lowering

This part is not spec text. It records how the design reaches good machine code.

**CUDA**
- One block per workgroup, one thread per lane. The entry declares its exact block size
  (`reqntid`).
- Each `Local` is its own shared-memory variable, so LLVM can tell them apart.
- A barrier goes only where two phases conflict on a `Local`: a write followed by
  another lane's read, or the reverse. Phases that share nothing get none.
- Collectives combine values with warp shuffles, then once across warps through shared
  memory.
- Group-scope `Accum` and `GroupOutput` writes run on one lane.

**CPU**
- One worker runs a whole workgroup. A phase is a loop with the last axis innermost, so
  it can vectorize. A `Local` is an array on the worker's stack.
- The threshold for using several threads counts lanes, not workgroups.

**What users control:** the workgroup size and shape, what is shared and how it is
laid out, where phases split, and how lanes combine results. Warp width stays hidden,
because it differs between devices and means nothing on a CPU.

## Delivery

| PR | Contents |
| --- | --- |
| 1 | `Group`, `Lane`, phases, `Local` (own and gather), `fill`, `GroupOutput`, every check, CPU and CUDA |
| 2 | Collectives and `Local` accumulation |
| 3 | `std.kernel.reduce` and `linalg` on workgroups, only where a benchmark shows a gain |

Each PR carries its spec rules, SYNTAX.md text, language server support and a safety
test for each rejection. PR 1 removes `Group`, `Local` and `GroupOutput` from `D38`, and PR
2 removes the rest.

Benchmarks: matmul at 256, 1,024 and 2,048; sums of 1M, 16M and 64M; histograms of
256 and 65,536 bins. Each compares with today's flat kernel, on CPU and CUDA.

## Left out

- Hand-written barriers, warp operations and atomics that return a value
- A `Group` kernel that returns its element
- Shared-memory sizes chosen at run time
- Smaller limits for Vulkan devices, which belong to `D40` and
  `KernelError.Unsupported`

## Decisions

| # | Question | Recommendation | Alternative |
| --- | --- | --- | --- |
| 1 | Can a lane read its own input as `src[l]`? | Yes, and add `g.grid_position(l)`. It matches `src[k]` and `dst[l]`, and works for any rank | Write `src[{ g.origin(0) + l.row(), ... }]` each time |
| 2 | Can a `Local` have a different size from its workgroup? | Yes, with `fill` to initialize it | Same size only. Lookup tables and histograms would not fit |
| 3 | Can lanes accumulate into a `Local`? | Yes, with `add`, `min` and `max` as on `Accum` | Leave it out. Histograms keep contending on global memory |
| 4 | Can `if (src[{ i }] > 0)` at group scope enclose a phase? | Yes. The value is the same for every lane. The current text does not list it | Reject it, although copying it to a variable first would be allowed |
| 5 | What does `out.add(...)` do at group scope? | It adds once per workgroup | Allow it only in phases |
| 6 | What sets the number of workgroups, and what does `try_f` return? | The table in `kernel.group-grid`, and the number of workgroups | Return the number of elements |
| 7 | What are the size limits? | 1,024 lanes and 48 KiB, checked when compiling for any device | 256 lanes and 16 KiB, which more Vulkan devices support |
| 8 | Can a phase that only reads a `Local` mix `t[l]` and `t[pos]`? | Yes. Without writes there is no race. The current text can be read as forbidding it | Reject it |
