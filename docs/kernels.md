# Compute Kernels (`std.kernel`, `std.kernel.cuda`)

Silver supports rank-generic SPMD compute kernels written with `#[kernel]` and executed on either multi-threaded CPU (`std.kernel`) or NVIDIA CUDA GPUs (`std.kernel.cuda`).

The normative language rules are in the [compute kernel specification](spec/kernels.md) (with current compiler deviations in [open questions](spec/open-questions.md)). This guide covers usage and the standard-library API.

> [!NOTE]
> `#[kernel]` lowering and NVPTX PTX code generation run in the compiler's LLVM backend (`bootstrap/stage0/agc/src/codegen`).

## Writing a kernel

Mark a top-level function with `#[kernel]`. It computes one element, and calling it computes them all:

```silver
import std.kernel;
import std.math;

#[kernel]
f32 scale_sqrt<const i64 D>(Kernel<D> k, Input<f32, D> src, f32 gain) {
    return sqrtf(src[k] * gain);
}

i32 main() {
    let dev = Device.cpu();
    let src = Tensor<f32, 2>.full({ 2, 3 }, 8.0);
    src[{ 1, 2 }] = 2.0;
    let dst = scale_sqrt(&dev, &src, 2.0);
    @println("{}", dst);
    // [[4, 4, 4],
    //  [4, 4, 2]]
    return 0;
}
```

The first parameter must be `Kernel<D>`, the position of the element in a grid of rank `D`. The others may appear in any order: `Input<T, D>` views of any rank, and uniforms, which are pointer-free `Copy` values.

A caller passes `&Device`, then a `&Tensor` for each `Input` and the uniforms, in declaration order. Type and rank parameters are inferred. Kernels cannot be overloaded, so each needs its own name.

### Position in the grid

`src[k]` and `dst[k]` address the current element. `k` also gives its coordinates:

| Call | Meaning |
| --- | --- |
| `k.axis(d)` | Coordinate along axis `d`. |
| `k.row()`, `k.col()`, `k.depth()` | Coordinates along axes 0, 1 and 2. |
| `k.norm_f32(d)` | Coordinate along axis `d` divided by its length, in `[0, 1)`. |
| `k.u()`, `k.v()` | Horizontal and vertical `norm_f32`: axes 1 and 0. In a 1D grid, both are axis 0. |
| `k.index()`, `k.count()` | Row-major index of the element, and number of elements. |
| `k.position`, `k.shape` | The coordinates and the axis lengths as `i64[D]`. |

`axis`, `row`, `col` and `depth` have `_f32` and `_f64` variants. The `f64` forms of the others are `norm_f64`, `u_f64` and `v_f64`. Asking for an axis that the grid does not have aborts, so `k.col()` needs a grid of rank 2 or more.

### Returning an element or writing outputs

A kernel either returns its element or writes to `Output` parameters.

- **It returns an element.** The call returns a new `Tensor<T, D>`. Its shape is that of the inputs of rank `D`, which must all have the same shape. At least one is required.
- **It is `void` and has `Output<T, D>` parameters.** The caller passes `&mut Tensor` for each, and their shape is the grid. Use this form when the result has another shape than the inputs, when there are several outputs, or to update a tensor in place.

```silver
#[kernel]
void matmul(Kernel<2> k, Input<f32, 2> a, Input<f32, 2> b, Output<f32, 2> c) {
    f32 sum = 0.0;
    for (i64 j = 0; j < a.dim(1); j += 1) {
        sum += a[{ k.row(), j }] * b[{ j, k.col() }];
    }
    c[k] = sum;
}
```

### Accumulating at any position

An `Accum<T, D>` parameter takes updates at positions other than `k`, such as the bins of a histogram. The caller passes `&mut Tensor`, and the launch adds to what the tensor already holds.

```silver
#[kernel]
void histogram(Kernel<1> k, Input<u32, 1> src, Accum<i64, 1> bins, Accum<u32, 1> largest) {
    bins.add({ src[k] % 256 }, 1);
    largest.max({ 0 }, src[k]);
}
```

`add`, `min` and `max` are the updates, and each `Accum` takes one kind per kernel. Elements are `i32`, `i64`, `u32`, `u64`, `f32` or `f64`, and a kernel cannot read them. Without an `Output`, the grid is the shape of the inputs of rank `D`. A kernel that returns its element can have an `Accum` too.

Results do not depend on scheduling, except that a floating-point sum may round differently from run to run. On a CPU, each worker accumulates into its own copy when the tensor has at most a quarter as many elements as the worker has invocations, and the copies are merged at the end. Larger tensors, and GPUs, use atomic updates. On a GPU, many invocations updating the same few elements wait for each other, and floating-point `min` and `max` are slower than the other updates.

### Failed launches

Each kernel gets two host functions:

| Call | Returns | On failure |
| --- | --- | --- |
| `scale_sqrt(&dev, &src, 2.0)` | `Tensor<f32, D>`, or `void` for a `void` kernel | Prints the error and every tensor's shape, then aborts. |
| `try_scale_sqrt(&dev, &src, 2.0)` | `Result<Tensor<f32, D>, KernelError>`, or `Result<i64, KernelError>` with the number of invocations | Returns the error. |

```
kernel 'add' failed: the tensors that define the grid have different shapes
  Input x: { 4, 4 }
  Input y: { 4, 5 }
```

When an invocation reads outside an `Input`, a CPU device prints the index and shape. A GPU can only report that the launch failed, so run the kernel on `Device.cpu()` to find the index.

### Parallel-safety and device rules

The compiler enforces race-freedom and device portability statically:

- **Invocation-owned writes.** `dst[k] = value` (desugared to `dst.set(k, value)`), every compound assignment such as `dst[k] += value`, and `dst[k]` / `dst.get(k)` must pass the original invocation parameter `k`. `k` cannot be mutated, shadowed, borrowed, sliced, or called with user-defined methods.
- **No raw view escape.** `Input` supports `src[k]` (current position), `src[pos]` / `src.get(pos)`, `src.at(k)`, `src.contains(pos)`, `src.len()`, `src.dim(axis)`, and `src.ndim()`. `Accum` supports `add`, `min`, `max` and the shape methods. `Input`, `Output` and `Accum` cannot access `.data`, be passed to helper functions, be copied into locals, have their elements addressed (`&src[k]`, `&dst[k]`), or have their `.shape` mutated or sliced.
- **Pointer-free data.** Tensor element types `T` and uniform parameters must be recursively pointer-free, non-`Drop` `Copy` types (no raw pointers, references, slices, `str`, function pointers, or owning containers).
- **Pure device code.** Device validation runs at compile time for every `#[kernel]` function (including CPU-only programs). Kernels cannot reference mutable globals, thread-local globals, host inline assembly, indirect function calls, or host-only external functions. Calls to `abort()` lower to PTX `trap;`. Pure non-generic helper functions and methods imported from other modules link into device code in both cached and `--no-cache` builds.
- **GPU target.** Emitted PTX targets `sm_75` (PTX 6.3, Turing and newer GPUs via `libcuda` JIT).
- **Parameter budget.** The combined kernel argument block (`__kernel_args_*` plus the 8-byte invocation count) must fit within 4,096 bytes.
- **Generics.** Rank-generic (`<const i64 D>`), type-only generic (`<T{Copy}>`), and type+rank generic (`<T{Copy}, const i64 D>`) kernels specialize across single-file and cached `.agm` builds.

### Device math

Import `std.math` and use the same functions as on the host. The compiler emits
intrinsics and self-contained device functions into PTX. Compiling them
requires neither the CUDA toolkit nor a separate libdevice installation.
CPU execution uses the host math library. Transcendental results can differ
in the last few bits between devices.

The following functions take `f64`. Append `f` for the `f32` version, as in
`expf` or `atan2f`.

| Group | Functions |
| --- | --- |
| Arithmetic | `sqrt`, `cbrt`, `hypot`, `fabs`, `copysign`, `fma`, `fmin`, `fmax` |
| Remainders | `fmod`, `remainder` |
| Rounding | `floor`, `ceil`, `trunc`, `round`, `rint`, `lrint`, `lround` |
| Powers and logarithms | `exp`, `exp2`, `expm1`, `pow`, `log`, `log2`, `log10`, `log1p` |
| Trigonometry | `sin`, `cos`, `tan` |
| Inverse trigonometry | `asin`, `acos`, `atan`, `atan2` |
| Hyperbolic | `sinh`, `cosh`, `tanh`, `asinh`, `acosh`, `atanh` |

`fmod` truncates the quotient toward zero. `remainder` rounds it to the
nearest integer, breaking ties toward even. For example, `fmod(7.0, 2.0)`
returns `1.0` and `remainder(7.0, 2.0)` returns `-1.0`.

`sin`, `cos` and `tan` take angles in radians. Both precisions support the
full range of finite inputs. Infinite inputs return NaN.

## Running on CPU

`Device` is a move-only handle (`impl Drop for Device`).

- `Device.cpu()` runs across available logical CPU cores for grids of at least 256 elements (inline for smaller grids).
- `Device.cpu_serial()` runs on the calling thread.
- `Device.cpu_threads(n)` runs with up to `n` workers (`n <= 0` clamps to `1`, capped at 32 workers and bounded by the runtime thread registry, with automatic inline fallback if spawning fails).

WASI has no threads, so on `wasm32-wasip1` every CPU device runs on the calling thread.

```silver
let dev = Device.cpu();
let src = Tensor<f32, 2>.zeros({ 64, 64 });
src[{ 1, 2 }] = 9.0;
let dst = scale_sqrt(&dev, &src, 4.0);
```

## Running on CUDA GPUs (`std.kernel.cuda`)

On Linux with glibc, `std.kernel.cuda` loads `libcuda.so.1` with `dlmopen`
and tries `/run/opengl-driver/lib/libcuda.so.1` as a fallback on NixOS.
One isolated driver namespace stays loaded for the process lifetime. Devices
still release their contexts, modules and buffers on teardown. Programs run
without a CUDA toolkit or driver installed. If the driver is missing,
`CudaDevice.count()` returns `0` and `CudaDevice.open(0)` returns `KernelError.Device`.

```silver
import std.kernel;
import std.kernel.cuda;

i32 main() {
    let dev = CudaDevice.auto();
    let src = Tensor<f32, 2>.zeros({ 64, 64 });
    src[{ 0, 0 }] = 4.0;

    // Stage 1 uploads `src`, runs on GPU, and keeps `mid` in VRAM.
    let mid = scale_sqrt(&dev, &src, 2.0);
    // Stage 2 reads `mid` directly from VRAM (0 uploads, 0 downloads).
    let dst = scale_sqrt(&dev, &mid, 1.0);
    // First host read downloads `dst`; unread `mid` frees VRAM on drop without downloading.
    f32 out = dst[{ 0, 0 }];
    return out > 0.0 ? 0 : 1;
}
```

### `CudaDevice` API

On Linux, `--leak-check` checks Silver allocations during CUDA execution.
The checker excludes allocations on the calling thread during driver loading,
initialization and PTX module loading, when glibc retains loader metadata.
It does not track driver-internal allocations or VRAM.

| Method | Description |
| --- | --- |
| `CudaDevice.count()` | Number of CUDA-capable GPUs, or `0` if unavailable. |
| `CudaDevice.open(ordinal)` | Opens GPU `ordinal` on the calling thread (`Result<CudaDevice, KernelError>`). |
| `CudaDevice.open_or_cpu(ordinal)` | Opens GPU `ordinal`, falling back to `Device.cpu()` on any error. |
| `CudaDevice.auto()` | Opens GPU `0` or falls back to `Device.cpu()`. |
| `cuda.device()` | Borrows `&Device` tied to `cuda`'s lifetime. |
| `cuda.into_device()` | Consumes `cuda` and returns an owning move-only `Device`. |
| `cuda.name()` | Device name (`String`). |
| `cuda.total_memory()` | Total VRAM in bytes (`i64`). |

A `CudaDevice` enforces owner-thread affinity on launches and transfers (`KernelError.WrongThread`), pushes/pops its primary context cleanly around every driver call, and uses atomic reference counting with a deferred foreign-thread free queue so resident tensors safely release VRAM even if they outlive the device or drop on another thread (foreign drops queue their device pointer without touching `libcuda`; the owner drains the queue on its next allocation, free, or launch, or the final dropper drains it during teardown).

Multiple threads may each open and use their own `CudaDevice` concurrently, including several handles to the same GPU. Because Silver `launch` threads share glibc TLS, `std.kernel.cuda` serializes its driver calls process-wide: a launch holds the driver lock until the GPU finishes, so launches from different threads run one after another, and waiting threads spin. Dropping a tensor on a foreign thread does not wait for that lock, unless the drop releases the last reference to its device and therefore runs the final teardown.

## MinCopy residency model

Each `Tensor<T, D>` tracks coherence with `KernelBufState`:

| State | Meaning |
| --- | --- |
| `Zero` | Logically all zero. Host reads keep `Zero`; GPU reads zero-fill on device without a PCIe upload. |
| `HostDirty` | Host memory is authoritative; GPU launch uploads before running. |
| `Synced` | Host and current device agree. An unallocated host copy represents zeros and needs no download. |
| `DeviceDirty` | Device memory is authoritative; subsequent GPU launches reuse VRAM with zero transfers. |
| `Poisoned` | A failed launch may have partially overwritten device-only contents. Reads and partial writes return `KernelError.Poisoned` until a proven full-overwrite launch replaces every element. |

The result of a kernel that returns its element is always marked `full_overwrite`. An `Output` is marked so when the compiler proves that the kernel unconditionally executes `dst[k] = expr;` at top level before any possible early return and never reads `dst[k]`:

- On GPU, `full_overwrite` outputs skip both PCIe upload and device zero-fill.
- On CPU, `full_overwrite` outputs skip downloading stale `DeviceDirty` bytes from the GPU.
- `Device.run` stages allocations in two passes so a failed transfer or allocation never discards an existing authoritative copy.

## Working with tensors on the host

| Task | Calls |
| --- | --- |
| Create | `Tensor<T, D>.zeros(shape)`, `.full(shape, value)`, `.from_slice(shape, slice)`, `t.zeros_like()` |
| Create a 1D range | The functions `arange_f32(start, stop, step)`, without `stop`, and `linspace_f32(start, stop, count)`, with both ends. Both have `_f64` variants. |
| Read and write | `t[i]` for vectors, `t[{ i, j }]`, `t[{ i, j }] = v`, `t[{ i, j }] += v`, `flat_get(i)`, `flat_set(i, v)`, `fill(v)` |
| Inspect | `shape()`, `dim(axis)`, `ndim()`, `len()`, `contains(position)` |
| Print | `@println("{}", t)` prints nested rows. Above 1,000 elements, it shows the first and last three of each long axis. |
| Transfer | `sync()` downloads now and returns the error. `uploads()`, `downloads()`, `dev_zeros()` and `residency()` show what has moved. |

Reading or printing a tensor that is current only on the GPU downloads it first. `dev.kind()` is `"CPU"` or `"GPU"`.

## Tensor transforms and reductions

`reshape(move x, { 2, 3 })` consumes a tensor and reuses its row-major storage,
including its device allocation. The new shape must have the same element count.
`flatten(move x)` does the same for a one-dimensional result.

```silver
import std.kernel;
import std.kernel.cuda;
import std.kernel.reduce;
import std.kernel.transform;

i32 main() {
    let dev = CudaDevice.auto();
    let x = reshape(arange_f32(1.0, 7.0, 1.0), { 2, 3 });
    let rows = sum_axis(&dev, &x, 1);       // [[6], [15]]
    let repeated = broadcast_to(&dev, &rows, { 2, 3 });
    let total = sum(&dev, &repeated);
    return total[0] == 63.0 ? 0 : 1;
}
```

The functions in `std.kernel.transform` return independent, contiguous tensors.
They run on the selected device. Invalid shapes, axes and ranges abort.

| Call | Result |
| --- | --- |
| `tensor_copy(&dev, &x)` | A copy with the same shape and values |
| `transpose(&dev, &x)` | The last two axes swapped, preserving any leading batch axes |
| `slice_axis(&dev, &x, axis, start, stop)` | Elements from `start` inclusive to `stop` exclusive |
| `broadcast_to(&dev, &x, shape)` | Trailing axes match or expand from length one. New leading axes repeat the input. |

`std.kernel.reduce` provides `sum`, `min`, `max` and `mean` for tensors of rank
one or higher. Each returns a one-element vector. Their `_axis` forms take a
zero-based axis and keep that dimension at length one. Results stay on the
selected device until host access. An empty sum is zero. Other reductions
abort when the reduced dimension is empty.

Mean accepts `f32` and `f64`. All operations retain the input element type,
including the accumulator. Min and max propagate NaNs. Parallel passes group
terms differently from a sequential loop, so floating-point sums can round
differently.

## Element-wise arithmetic and linear algebra

Use `std.kernel.arithmetic` for element-wise operations and `std.kernel.linalg`
for products. Both inputs have the same numeric element type. Operations
borrow their inputs and return a new tensor on the selected device.

```silver
import std.kernel;
import std.kernel.arithmetic;
import std.kernel.linalg;

i32 main() {
    let dev = Device.cpu();
    let x = reshape(arange_f32(1.0, 7.0, 1.0), { 2, 3 });
    let w = arange_f32(1.0, 4.0, 1.0);
    let scores = matmul(&dev, &x, &w);       // [14, 32]
    let half = scale(&dev, &scores, 0.5);
    let shifted = add_scalar(&dev, &half, 1.0);
    return shifted[0] == 8.0 && shifted[1] == 17.0 ? 0 : 1;
}
```

| Tensor operands | Scalar right operand | Calculation |
| --- | --- | --- |
| `add` | `add_scalar` | a + b |
| `sub` | `sub_scalar` | a − b |
| `mul` | `scale` | a × b |
| `div` | `div_scalar` | a / b |

Tensor operands broadcast directly in the kernel. Align axes from the right.
Missing axes and axes of length one expand to the other length, including
zero. For example, multiplying shapes `{2, 1}` and `{3}` produces `{2, 3}`.
Incompatible dimensions abort. Integer division truncates toward zero.
A zero integer divisor aborts on CPU or fails the GPU launch. Floating-point
division follows IEEE 754.

`dot(&dev, &x, &y)` takes equal-length vectors and returns a one-element
tensor. `matmul(&dev, &a, &b)` contracts the last axis of the left operand
with the second-to-last axis of the right operand, or its only axis for a
vector. These lengths must match exactly. Leading batch axes broadcast.

| Left | Right | Result |
| --- | --- | --- |
| `{K}` | `{K}` | `{1}` |
| `{M, K}` | `{K}` | `{M}` |
| `{K}` | `{K, N}` | `{N}` |
| `{M, K}` | `{K, N}` | `{M, N}` |
| `{2, 1, M, K}` | `{3, K, N}` | `{2, 3, M, N}` |

Products accumulate in the input type. A contracted length of zero gives
zeros. `dot` uses parallel reduction passes, while `matmul` computes one
output per invocation. Floating-point results can differ in the last bits.

## Error handling (`KernelError`)

The `try_` form of a kernel, `Device.run`, `Tensor.sync`, and `CudaDevice.open` return `Result<_, KernelError>`. The plain form of a kernel and host accessors (`Tensor.new`, `t[...]`, `Tensor.get`, `Tensor.set`, `Tensor.input`, `Tensor.output`) abort on failure (call `Tensor.sync()` first to handle download errors without aborting).

- `KernelError.ShapeMismatch`: the outputs of one launch, or the inputs that give a kernel returning its element its grid, have different shapes.
- `KernelError.InvalidSize(str)`: negative size, negative or out-of-`i32` device ordinal, or argument block over 4,096 bytes.
- `KernelError.NoDeviceCode`: launch descriptor has empty PTX module (or built for a 32-bit host).
- `KernelError.WrongThread`: GPU device used from a thread other than the one that opened it.
- `KernelError.AliasedBuffer`: one tensor buffer bound as both input and output, or twice as output.
- `KernelError.Poisoned`: read or partial write attempted on a buffer invalidated by a failed launch.
- `KernelError.Device(str)`: driver or backend error, including GPU ordinals `>= CudaDevice.count()` and fatal GPU `trap;` faults. Each `CudaDevice` handle tracks its own sticky fault flag after a fatal execution error; note that the underlying CUDA primary context fault itself is process-wide per NVIDIA driver semantics.
