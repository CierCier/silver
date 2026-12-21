# Data-Parallel Kernels (`std.kernel`, `std.kernel.cuda`)

Silver supports rank-generic data-parallel kernels written with `#[kernel]` and executed on either multi-threaded CPU (`std.kernel`) or NVIDIA CUDA GPUs (`std.kernel.cuda`).

> [!NOTE]
> `#[kernel]` lowering and NVPTX PTX code generation currently run in stage0 (`bootstrap/stage0/agc`). Stage1 support is not implemented yet.

## Writing a kernel

Mark a top-level `void` function with `#[kernel]`. The first parameter must be `Kernel<D>`. The remaining parameters may appear in any order and consist of one or more `Output<T, D>` parameters (matching rank `D`), zero or more `Input<T, D>` parameters (any rank), and zero or more pointer-free `Copy` uniform parameters.

```silver
import std.kernel;
import std.math;

#[kernel]
void scale_sqrt<const i64 D>(
    Kernel<D> k,
    Input<f32, D> src,
    Output<f32, D> dst,
    f32 gain
) {
    dst[k] = sqrtf(src[k] * gain);
}
```

Stage0 lowers `scale_sqrt` into a host/GPU dispatcher of the same name:

```silver
Result<i64, KernelError> scale_sqrt<const i64 D>(
    &Device dev,
    &Tensor<f32, D> src,
    &mut Tensor<f32, D> dst,
    f32 gain
)
```

### Parallel-safety and device rules

The compiler enforces race-freedom and device portability statically:

- **Invocation-owned writes.** `dst[k] = value` (desugared to `dst.set(k, value)`), compound assignments `dst[k] += / -= / *= / /= value`, and `dst[k]` / `dst.get(k)` must pass the original invocation parameter `k`. `k` cannot be mutated, shadowed, borrowed, sliced, or called with user-defined methods (supported read-only methods: `k.index()`, `k.count()`, `k.axis(d)`, `k.row()`, `k.col()`, `k.depth()`, float variants `axis_f32`/`f64`, `row_f32`/`f64`, `col_f32`/`f64`, `depth_f32`/`f64`, normalized `[0, 1)` coordinates `norm_f32`/`f64`, `u()`, `v()`, `u_f64()`, `v_f64()`, plus `k.position` and `k.shape`).
- **No raw view escape.** `Input` supports `src[k]` (current position), `src[pos]` / `src.get(pos)`, `src.at(k)`, `src.contains(pos)`, `src.len()`, `src.dim(axis)`, and `src.ndim()`. `Input` and `Output` cannot access `.data`, be passed to helper functions, be copied into locals, have their elements addressed (`&src[k]`, `&dst[k]`), or have their `.shape` mutated or sliced.
- **Pointer-free data.** Tensor element types `T` and uniform parameters must be recursively pointer-free, non-`Drop` `Copy` types (no raw pointers, references, slices, `str`, function pointers, or owning containers).
- **Pure device code.** Device validation runs at compile time for every `#[kernel]` function (including CPU-only programs). Kernels cannot reference mutable globals, thread-local globals, host inline assembly, indirect function calls, or host-only external functions. Calls to `abort()` lower to PTX `trap;`. Pure `std.math` helpers (`sqrt`, `sqrtf`, `fabs`, `fabsf`, `floor`, `floorf`, `ceil`, `ceilf`, `trunc`, `truncf`, `round`, `roundf`, `fmin`, `fminf`, `fmax`, `fmaxf`, `copysign`, `copysignf`) lower to native LLVM/NVPTX intrinsics. Non-kernel helper functions called by a kernel must live in the same module (or build with `--no-cache`).
- **GPU target.** Emitted PTX targets `sm_75` (PTX 6.3, Turing and newer GPUs via `libcuda` JIT).
- **Parameter budget.** The combined kernel argument block (`__kernel_args_*` plus the 8-byte invocation count) must fit within 4,096 bytes.
- **Generics.** Rank-generic kernels (`<const i64 D>`) and type+rank generic kernels (`<T{Copy}, const i64 D>`) specialize across single-file and cached `.agm` builds.

## Running on CPU

`Device` is a move-only handle (`impl Drop for Device`).

- `Device.cpu()` runs across available logical CPU cores for grids of at least 256 elements (inline for smaller grids).
- `Device.cpu_serial()` runs on the calling thread.
- `Device.cpu_threads(n)` runs with up to `n` workers (`n <= 0` clamps to `1`, capped at 32 workers and bounded by the runtime thread registry, with automatic inline fallback if spawning fails).

```silver
Device dev = Device.cpu();
Tensor<f32, 2> src = Tensor<f32, 2>.new({ 64, 64 });
Tensor<f32, 2> dst = Tensor<f32, 2>.new({ 64, 64 });
src.set({ 1, 2 }, 9.0);
Result<i64, KernelError> n = scale_sqrt(&dev, &src, &mut dst, 4.0);
```

## Running on CUDA GPUs (`std.kernel.cuda`)

`std.kernel.cuda` loads `libcuda.so.1` dynamically at runtime via `dlopen` (with a `/run/opengl-driver/lib/libcuda.so.1` fallback on NixOS). Programs importing `std.kernel.cuda` link and run without a CUDA toolkit or driver installed; `CudaDevice.count()` returns `0` and `CudaDevice.open(0)` returns `KernelError.Device` when no driver is present.

```silver
import std.kernel;
import std.kernel.cuda;

i32 main() {
    Device dev = CudaDevice.auto();
    Tensor<f32, 2> src = Tensor<f32, 2>.zeros({ 64, 64 });
    Tensor<f32, 2> mid = Tensor<f32, 2>.zeros({ 64, 64 });
    Tensor<f32, 2> dst = Tensor<f32, 2>.zeros({ 64, 64 });
    src.set({ 0, 0 }, 4.0);

    // Stage 1 uploads `src`, runs on GPU, and keeps `mid` in VRAM.
    scale_sqrt(&dev, &src, &mut mid, 2.0).unwrap();
    // Stage 2 reads `mid` directly from VRAM (0 uploads, 0 downloads).
    scale_sqrt(&dev, &mid, &mut dst, 1.0).unwrap();
    // First host read downloads `dst`; unread `mid` frees VRAM on drop without downloading.
    f32 out = dst.get({ 0, 0 });
    return out > 0.0 ? 0 : 1;
}
```

### `CudaDevice` API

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
| `Synced` | Host and current device hold identical bytes. |
| `DeviceDirty` | Device memory is authoritative; subsequent GPU launches reuse VRAM with zero transfers. |
| `Poisoned` | A failed launch may have partially overwritten device-only contents. Reads and partial writes return `KernelError.Poisoned` until a proven full-overwrite launch replaces every element. |

When the compiler proves a kernel unconditionally executes `dst.set(k, expr);` at top level before any possible early return and never reads `dst.get(k)`, the output is marked `full_overwrite`:

- On GPU, `full_overwrite` outputs skip both PCIe upload and device zero-fill.
- On CPU, `full_overwrite` outputs skip downloading stale `DeviceDirty` bytes from the GPU.
- `Device.run` stages allocations in two passes so a failed transfer or allocation never discards an existing authoritative copy.

Telemetry and construction helpers on `Tensor<T, D>` include `zeros(shape)`, `full(shape, value)`, `from_slice(shape, slice)`, `fill(value)`, `dim(axis)`, `ndim()`, `flat_get(i)`, `flat_set(i, val)`, `uploads()`, `downloads()`, `dev_zeros()`, `residency()`, and `sync()`, plus top-level `arange_f32`/`f64` and `linspace_f32`/`f64` 1D constructors and `dev.kind()` (`"CPU"` or `"GPU"`).

## Error handling (`KernelError`)

Generated `#[kernel]` dispatchers, `Device.run`, `Tensor.sync`, and `CudaDevice.open` return `Result<_, KernelError>`. Low-level host convenience helpers (`Tensor.new`, `Tensor.get`, `Tensor.set`, `Tensor.input`, `Tensor.output`) abort on invalid shapes, out-of-bounds indices, or unrecovered device sync failures (call `Tensor.sync()` first to handle download errors without aborting).

- `KernelError.ShapeMismatch`: output tensors in one launch have different shapes.
- `KernelError.InvalidSize(str)`: negative size, negative or out-of-`i32` device ordinal, or argument block over 4,096 bytes.
- `KernelError.NoDeviceCode`: launch descriptor has empty PTX module (or built for a 32-bit host).
- `KernelError.WrongThread`: GPU device used from a thread other than the one that opened it.
- `KernelError.AliasedBuffer`: one tensor buffer bound as both input and output, or twice as output.
- `KernelError.Poisoned`: read or partial write attempted on a buffer invalidated by a failed launch.
- `KernelError.Device(str)`: driver or backend error, including GPU ordinals `>= CudaDevice.count()` and fatal GPU `trap;` faults. Each `CudaDevice` handle tracks its own sticky fault flag after a fatal execution error; note that the underlying CUDA primary context fault itself is process-wide per NVIDIA driver semantics.
