# Compute kernels

A `#[kernel]` function is an SPMD (Single Program, Multiple Data) compute kernel
that executes one body across every coordinate of an `N`-dimensional index space
(grid) on CPU or GPU, using the types in `std.kernel`. Writes follow an
owner-computes model: each invocation may gather from any coordinate of an
`Input` view, and writes only to its own coordinate of an `Output` view. An
`Accum` view takes order-independent updates at any coordinate.

## Declarations and signatures

**`kernel.item`** `#[kernel]` applies only to a top-level, non-variadic function
and takes no arguments. Two `#[kernel]` functions in the same module cannot have
the same name: kernels cannot be overloaded.

```silver error="#[kernel] takes no arguments"
import std.kernel;
#[kernel(1)]
f32 bad(Kernel<1> k, Input<f32, 1> src) { return src[k]; }
i32 main() { return 0; }
```

Tests: `kernel_item_*`

**`kernel.rank`** Every `Kernel<D>`, `Tensor<T, D>`, `Input<T, D>`,
`Output<T, D>` and `Accum<T, D>` has rank `D >= 1`. A rank of `0` or less is an error. Scalar
results use a one-element vector `Tensor<T, 1>`.

```silver error="rank must be at least 1"
import std.kernel;
i32 main() {
    let t = Tensor<f32, 0>.zeros({});
    return 0;
}
```

Tests: `kernel_rank_*`

**`kernel.signature`** A `#[kernel]` function's first parameter must be
`Kernel<D>`. Every other parameter is an `Input<T, R>` of any rank `R >= 1`, an
`Output<T, D>` whose rank matches `Kernel<D>`, an `Accum<T, R>` of any rank
`R >= 1`, or a uniform value (`kernel.data`). Passing `Tensor<T, D>` as a kernel parameter is an error.
Parameter names starting with `__agk_` are reserved.

```silver error="first parameter must be Kernel<D>"
import std.kernel;
#[kernel]
f32 bad(Input<f32, 1> src) { return 0.0; }
i32 main() { return 0; }
```

Tests: `kernel_signature_*`

**`kernel.form`** A kernel returns an element value, or returns `void` and writes
to one or more `Output<T, D>` or `Accum<T, R>` parameters. A value-returning
kernel cannot have an `Output` parameter but may have `Accum` parameters. It
returns a valid kernel data type (`kernel.data`)—not `Tensor`, `Input`, `Output`
or `Accum`. A kernel without an `Output` parameter must have at least one `Input`
parameter of rank `D` to define its grid.

```silver error="either returns its element or writes to Output<T, D>"
import std.kernel;
#[kernel]
f32 both(Kernel<1> k, Input<f32, 1> src, Output<f32, 1> dst) {
    dst[k] = src[k];
    return src[k];
}
i32 main() { return 0; }
```

Tests: `kernel_form_*`

**`kernel.generic`** A `#[kernel]` function may declare type parameters, const
parameters, or both, including type-only generics with a fixed rank. Type and
rank arguments are inferred from the caller's tensors and uniforms.

```silver prints="6 10"
import std.kernel;
#[kernel]
f32 scale<const i64 D>(Kernel<D> k, Input<f32, D> src, f32 gain) {
    return src[k] * gain;
}
#[kernel]
T scale1d<T{Copy}>(Kernel<1> k, Input<T, 1> src, T gain) {
    return src[k] * gain;
}
i32 main() {
    let dev = Device.cpu();
    let x = Tensor<f32, 2>.full({ 2, 2 }, 3.0);
    let y = scale(&dev, &x, 2.0);
    let v = Tensor<i64, 1>.full({ 2 }, 5);
    let w = scale1d(&dev, &v, 2);
    @println("{} {}", y[{ 1, 1 }], w[0]);
    return 0;
}
```

**`kernel.dispatch`** A `#[kernel]` function named `f` defines two callable host
functions in its module: `f` and `try_f`. Both take `&Device` first, followed by
the remaining parameters in declaration order: each `Input<T, R>` becomes
`&Tensor<T, R>`, each `Output<T, D>` or `Accum<T, D>` becomes
`&mut Tensor<T, D>`, and each uniform keeps its type. A `void` kernel's `try_f` returns
`Result<i64, KernelError>` (the invocation count) and `f` returns `void`. A
value-returning kernel's `try_f` returns `Result<Tensor<T, D>, KernelError>` and
`f` returns `Tensor<T, D>`. On failure, `f` prints the error and each tensor's
shape to stderr and traps (`safe.trap`). Neither `f` nor `try_f` may collide
with another declaration of the same signature (`decl.unique`).

```silver prints="4"
import std.kernel;
#[kernel]
void fill_one(Kernel<1> k, Output<i32, 1> dst, i32 v) {
    dst[k] = v;
}
i32 main() {
    let dev = Device.cpu();
    let out = Tensor<i32, 1>.zeros({ 4 });
    let count = try_fill_one(&dev, &mut out, 7).unwrap();
    @println("{}", count);
    return out[3] == 7 ? 0 : 1;
}
```

## Kernel data and grid position

**`kernel.data`** Every `Tensor` element type, `Input` or `Output` element type,
uniform parameter type, and value-returning kernel result type must be
recursively pointer-free and `Copy` (`own.copy`, `generic.copy`). Raw pointers,
references, slices, `str`, `void`, function pointers, `Task<T>`, types that
implement `Drop`, and structs or enums containing any of these are errors. The
element type is checked wherever the program names the `Tensor` or view type, in
host code as well as in a kernel.

```silver error="tensor elements must be pointer-free"
import std.kernel;
i32 main() {
    let t = Tensor<i32*, 1>.zeros({ 1 });
    return 0;
}
```

```silver error="cannot be pointers, references, slices, or functions"
import std.kernel;
#[kernel]
f32 bad(Kernel<1> k, Input<f32, 1> src, f32* ptr) {
    return src[k];
}
i32 main() { return 0; }
```

Tests: `kernel_data_*`

**`kernel.position`** `Kernel<D>` carries the invocation's coordinates
(`.position`) and the grid's axis lengths (`.shape`), both `i64[D]`, in
row-major order. Its coordinate methods (`axis`, `row`, `col`, `depth`, their
`_f32` and `_f64` variants, `norm_f32`, `norm_f64`, `u`, `v`, `u_f64`, `v_f64`,
`index` and `count`) trap when given an axis outside `[0, D)` or when
normalizing along an axis of length `0`.

```silver prints="1 2 5"
import std.kernel;
#[kernel]
i64 cell_id(Kernel<2> k, Input<i64, 2> src) {
    return k.index();
}
i32 main() {
    let dev = Device.cpu();
    let x = Tensor<i64, 2>.zeros({ 2, 3 });
    let y = cell_id(&dev, &x);
    @println("{} {} {}", y[{ 0, 1 }], y[{ 0, 2 }], y[{ 1, 2 }]);
    return 0;
}
```

## Owner-computes execution and data-race freedom

**`kernel.access`** Inside a kernel body, an `Input` parameter supports gather
reads by indexing (`src[k]`, `src[pos]`), `.get(pos)`, `.at(k)`,
`.contains(pos)`, `.len()`, `.dim(axis)`, `.ndim()`, and reading `.shape`. An
`Output` parameter allows `.len()`, `.dim(axis)`, `.ndim()`, reading `.shape`,
and reading or writing only at the invocation's own coordinate (`dst[k]`,
`dst[k] = v`, compound assignment `dst[k] += v`, `.get(k)`, `.set(k, v)`).

**`kernel.own-write`** Writes follow an owner-computes discipline (no scatter):
every write to or read from an `Output` parameter must pass the kernel's
original `Kernel<D>` parameter. Indexing an `Output` with any other coordinate
or expression is an error. Writing to an `Input` parameter is an error.

```silver error="must write through invocation parameter"
import std.kernel;
#[kernel]
void race(Kernel<1> k, Output<f32, 1> dst) {
    dst[{ 0 }] = 1.0;
}
i32 main() { return 0; }
```

Tests: `kernel_own_write_*`

**`kernel.no-escape`** Neither the `Kernel<D>` parameter nor any `Input`,
`Output` or `Accum` parameter may be mutated, shadowed by a local binding or pattern,
borrowed (`&` or `&mut`), sliced, accessed through `.data`, called with methods
on its projections (such as `.shape` or `.position`), or copied or passed out as
a view to another function. A helper function called from a kernel cannot
redirect writes of an `Output` away from the invocation's own position.

```silver error="cannot access raw '.data'"
import std.kernel;
#[kernel]
f32 leak_ptr(Kernel<1> k, Input<f32, 1> src) {
    return src.data[0];
}
i32 main() { return 0; }
```

Tests: `kernel_no_escape_*`

**`kernel.no-lambda`** A `#[kernel]` body cannot contain lambdas.

```silver error="cannot contain lambdas"
import std.kernel;
#[kernel]
i32 bad(Kernel<1> k, Input<i32, 1> src) {
    let f = (i32 x) => x + 1;
    return f(src[k]);
}
i32 main() { return 0; }
```

Tests: `kernel_no_lambda`

## Portable device code and math

**`kernel.device`** Every `#[kernel]` function is checked for device portability
at compile time, including in CPU-only programs. A kernel and any function it
calls cannot access mutable globals, thread-local globals, or external
uninitialized globals; cannot use host inline assembly, indirect calls, or
exception handling; and cannot call host-only external functions. Non-generic
helper functions in other modules that satisfy these rules may be called from a
kernel in both cached and uncached builds.

```silver error="mutable global"
import std.kernel;
i32 counter = 0;
#[kernel]
i32 bad(Kernel<1> k, Input<i32, 1> src) {
    return src[k] + counter;
}
i32 main() {
    let dev = Device.cpu();
    let x = Tensor<i32, 1>.zeros({ 2 });
    let y = bad(&dev, &x);
    return y[0];
}
```

Tests: `kernel_device_*`

**`kernel.math`** The `f32` and `f64` functions in `std.math` (arithmetic,
remainders, rounding, powers and logarithms, trigonometry, inverse trigonometry,
hyperbolic functions, and floating-point classification predicates `is_nan`,
`is_inf`, `is_finite`) are valid inside `#[kernel]` functions on both CPU and
GPU. CPU execution calls the host math library and GPU execution uses
self-contained device implementations; transcendental results may differ in the
last few ULPs between devices.

```silver prints="3"
import std.kernel;
import std.math;
#[kernel]
f64 root(Kernel<1> k, Input<f64, 1> src) {
    return sqrt(src[k]);
}
i32 main() {
    let dev = Device.cpu();
    let x = Tensor<f64, 1>.full({ 2 }, 9.0);
    let y = root(&dev, &x);
    @println("{}", y[0]);
    return 0;
}
```

**`kernel.trap`** Calling `abort()`, reading outside an `Input` or `Output`
shape, or requesting an invalid axis traps (`safe.trap`). On CPU, an
out-of-bounds tensor access prints the index and shape before aborting; on GPU,
a device trap fails the launch with `KernelError.Device`.

```silver trap
import std.kernel;
#[kernel]
f32 oob(Kernel<1> k, Input<f32, 1> src) {
    return src[{ 99 }];
}
i32 main() {
    let dev = Device.cpu_serial();
    let x = Tensor<f32, 1>.zeros({ 4 });
    let y = oob(&dev, &x);
    return y[0] == 0.0 ? 0 : 1;
}
```

**`kernel.arg-limit`** A kernel's combined argument block (grid, views, uniforms
and invocation count, including alignment padding) must fit within 4,096 bytes
for GPU execution. Exceeding this limit is a compile-time error for `#[kernel]`
functions and returns `KernelError.InvalidSize` from `Device.run`.

Tests: `kernel_arg_limit`

## Execution, memory coherence and errors

**`kernel.grid`** For a `void` kernel, every `Output` argument must have the
same shape. For a kernel without an `Output` parameter, every `Input` argument
of rank `D` must have the same shape. A mismatch returns `KernelError.ShapeMismatch` before
running any invocation. An empty grid (element count `0`) succeeds after shape
and aliasing checks and returns `Ok(0)` (or an empty `Tensor<T, D>`).

```silver prints="mismatch"
import std.kernel;
#[kernel]
f32 add_same(Kernel<1> k, Input<f32, 1> a, Input<f32, 1> b) {
    return a[k] + b[k];
}
i32 main() {
    let dev = Device.cpu();
    let a = Tensor<f32, 1>.zeros({ 4 });
    let b = Tensor<f32, 1>.zeros({ 5 });
    match try_add_same(&dev, &a, &b) {
        Err(err) : match err {
            ShapeMismatch : @println("mismatch"),
            _ : @println("other"),
        },
        Ok(_ok) : @println("ok"),
    }
    return 0;
}
```

**`kernel.alias`** One launch cannot bind the same underlying tensor buffer as
two `Output` or `Accum` arguments, or as an `Input` and either of them. In safe code,
`borrow.exclusive` rejects overlapping borrows statically; when aliased
references reach a launch through raw pointers or `Device.run`, the launch
returns `KernelError.AliasedBuffer` without modifying any buffer. Binding one
tensor to multiple `Input` parameters is valid.

```silver prints="aliased"
import std.kernel;
#[kernel]
void copy_one(Kernel<1> k, Input<f32, 1> src, Output<f32, 1> dst) {
    dst[k] = src[k];
}
i32 main() {
    let dev = Device.cpu();
    let a = Tensor<f32, 1>.full({ 4 }, 1.0);
    Tensor<f32, 1>* p = &a;
    match try_copy_one(&dev, &*p, &mut *p) {
        Err(err) : match err {
            AliasedBuffer : @println("aliased"),
            _ : @println("other"),
        },
        Ok(_ok) : @println("ok"),
    }
    return 0;
}
```

**`kernel.residency`** Each `Tensor<T, D>` tracks host and device coherence with
`KernelBufState`:

- `Zero`: logically all zero; host and device storage allocate lazily, and GPU
  reads zero-fill on device without a PCIe upload.
- `HostDirty`: host memory is authoritative; GPU launches upload before running.
- `Synced`: host and current device agree; an unallocated host copy represents
  implicit zeros and needs no download.
- `DeviceDirty`: device memory is authoritative; subsequent launches on the same
  device reuse device memory with zero host transfers.
- `Poisoned`: a failed launch may have partially overwritten device-only data;
  fallible reads and partial writes (`Tensor.sync()`, `try_<name>`,
  `Device.run`) return `KernelError.Poisoned`, and aborting host accessors
  (`t[...]`, `get`, `set`, `flat_get`, `flat_set`, `input`, `output`, and plain
  `<name>`) trap (`safe.trap`), until a proven full overwrite replaces every
  element.

Dropping a `DeviceDirty` tensor frees its device memory without downloading.

**`kernel.full-overwrite`** A value-returning kernel's output is always a full
overwrite. An `Output` parameter is a full overwrite when every execution path
through the kernel writes `dst[k]` without reading `dst[k]` and without
returning early beforehand. Full-overwrite outputs skip uploading or
zero-filling on GPU, skip downloading stale `DeviceDirty` bytes on CPU, and
recover `Poisoned` buffers. Staging allocates replacement device buffers before
evicting prior authoritative copies so a failed allocation or transfer leaves
existing data intact.

**`kernel.device-handle`** `Device` is a move-only handle (`Drop`) and is not
`Send` (`thread.send`). `Device.cpu()`, `Device.cpu_serial()` and
`Device.cpu_threads(n)` run on the host CPU (single-threaded on WASI). A GPU
`Device` enforces owner-thread affinity (`KernelError.WrongThread`) and records
sticky fatal device faults on the handle.

Tests: `kernel_device_not_send`

**`kernel.tensor-send`** `Tensor<T, D>` is `Send` when `T` is `Send`
(`thread.send`). An owned tensor may move across `launch` threads with
synchronized residency state, a shared `&Tensor<T, D>` may be read concurrently
across threads, and dropping a GPU-resident tensor on a foreign thread releases
its device memory safely without blocking behind unrelated launches.

```silver prints="6"
import std.kernel;
f32 sum_on_worker(Tensor<f32, 1> t) {
    return t[0] + t[1] + t[2];
}
i32 main() {
    let t = Tensor<f32, 1>.full({ 3 }, 2.0);
    let task = launch sum_on_worker(move t);
    @println("{}", wait task);
    return 0;
}
```

Tests: `kernel_tensor_send_*`

**`kernel.cuda-portability`** `std.kernel.cuda` compiles on every target. On
targets without a supported CUDA driver, `CudaDevice.count()` returns `0`,
`CudaDevice.open(n)` returns `KernelError.Device`, and `CudaDevice.auto()` and
`CudaDevice.open_or_cpu(n)` fall back to `Device.cpu()`.

**`kernel.internal-macros`** `@kernel_module()` and `@kernel_entry(...)` are
compiler-internal primitives reserved for `#[kernel]` lowering and are not part
of the public user API. User code cannot call them directly.

```silver error="compiler-internal"
str m = @kernel_module();
```

Tests: `kernel_internal_macro_*`

## Hierarchical SPMD, shared memory and accumulators

**`kernel.group`** A `#[kernel]` may take `Group<D, { S0, ... }>` as its first
parameter in place of `Kernel<D>` to express hierarchical SPMD over workgroups
of static or const-generic extent `{ S0, ... }` (each extent `>= 1`, total lanes
within target limits). A `Group` kernel iterates all lanes of the workgroup with
`for l in g.lanes() { ... }` and only lanes inside the output grid with
`for l in g.items() { ... }`. Output elements are written at `dst[l]` inside
`items()`, while `GroupOutput<T, D>` receives one value per workgroup via
`dst[g] = value` at group scope.

**`kernel.local`** Inside a `Group` kernel, `Local<T, D, { S0, ... }>` declares
workgroup-local shared memory of element type `T{Copy}` and static or
const-generic extent. Phases (`lanes()` and `items()`) cannot nest, cannot exit
early with `return` or `break`, and cannot mutate variables declared outside
the phase. Within one phase, a `Local` is either accessed exclusively at `[l]`
or read via gather, and every `Local` must be proven initialized by a `lanes()`
phase before any gather read. Implicit workgroup barriers separate consecutive
phases and guard any phase that overwrites a `Local` read at group scope. Group
collectives (`sum`, `min`, `max` on `Local`) reduce across all lanes without
exposing hardware warp width; lowering uses native subgroup/warp shuffles and
shared memory where available.

**`kernel.uniformity`** Group-scope control flow (`if`, `while`, `for`, `match`)
enclosing any phase, collective, or implicit barrier must depend only on
group-uniform values (uniform parameters, `Group` coordinates and extents,
`Input`/`Output` shapes, and group-scope locals). The compiler checks uniformity
statically and rejects divergent group control flow at compile time.

**`kernel.accum`** `Accum<T, D>` is an accumulating view. Its element type is
`i32`, `i64`, `u32`, `u64`, `f32` or `f64`. `add(pos, value)`, `min(pos, value)`
and `max(pos, value)` update the element at any in-bounds position (a position
outside the shape traps, `kernel.trap`) and return `void`. It also has `.len()`,
`.dim(axis)`, `.ndim()` and `.shape`, but its elements cannot be read. A launch
accumulates into the tensor's existing contents.

Concurrent updates never lose one another. A kernel applies only one of `add`,
`min` and `max` to each `Accum`, so the result does not depend on the order of the
invocations, with one exception: the order of floating-point additions is
unspecified, and their rounding may differ between runs and devices. Integer
additions wrap (`expr.arith`). For `min` and `max`, a NaN on either side gives
NaN, and `-0.0` is less than `0.0`.

```silver prints="[3, 1, 2]"
import std.kernel;
#[kernel]
void histogram(Kernel<1> k, Input<i32, 1> src, Accum<i64, 1> bins) {
    bins.add({ src[k] }, 1);
}
i32 main() {
    let dev = Device.cpu();
    let src = Tensor<i32, 1>.zeros({ 6 });
    src[1] = 2;
    src[3] = 1;
    src[4] = 2;
    let bins = Tensor<i64, 1>.zeros({ 3 });
    histogram(&dev, &src, &mut bins);
    @println("{}", bins);
    return 0;
}
```

```silver error="takes one kind of update"
import std.kernel;
#[kernel]
void mixed(Kernel<1> k, Input<i32, 1> src, Accum<i32, 1> out) {
    out.add({ 0 }, src[k]);
    out.max({ 0 }, src[k]);
}
i32 main() { return 0; }
```

Tests: `kernel_accum_*`

## Asynchronous queues and compute backends

**`kernel.queue`** Launches through `&Device` remain synchronous. Calling
`queue()` on a `Device` creates an opt-in, move-only, in-order `Queue`
borrowing `&Device` whose `device()` view accepts ordinary `<name>` and
`try_<name>` calls without separate generated wrappers. On a queued device,
`try_<name>` returns `Ok` once pre-launch checks (shapes, aliasing,
capabilities, allocation) succeed and work is enqueued; device execution faults
surface on `finish()` (and host reads of pending outputs wait for the last
writer first). Dropping a `Tensor` while in flight defers releasing device
memory until pending launches retire; dropping a `Queue` waits for pending work
and poisons outputs if an unreported fault occurred.

**`kernel.backends`** Device code is embedded in a backend-neutral binary
`KernelModule` / `KernelImage` table carrying per-target images (such as PTX and
per-entry Vulkan SPIR-V) and required capability flags. A backend that cannot
run a kernel's required capabilities (for example `f64` on a device lacking
`shaderFloat64`) returns `KernelError.Unsupported(str)`. `std.kernel.gpu`
provides automatic discovery (`GpuDevice.auto()`, `GpuDevice.open()`,
`GpuDevice.list()`), preferring native CUDA over Vulkan compute over CPU,
skipping software rasterizers and devices lacking required capabilities, and
deduplicating devices by hardware UUID.
