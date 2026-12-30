//! End-to-end tests for `std.kernel` structures, MinCopy residency, parallel
//! CPU execution, bounds, ownership, and backend dispatch on stage0.

use std::path::{Path, PathBuf};
use std::process::{Command, Output};

fn checkout() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("../../..")
}

fn text(bytes: &[u8]) -> std::borrow::Cow<'_, str> {
    String::from_utf8_lossy(bytes)
}

#[track_caller]
fn assert_success(output: &Output, case: &str) {
    assert!(
        output.status.success(),
        "{case}: status={:?}\nstdout: {}\nstderr: {}",
        output.status,
        text(&output.stdout),
        text(&output.stderr)
    );
}

struct KernelProject {
    root: PathBuf,
    compiler: PathBuf,
}

impl KernelProject {
    fn new(name: &str) -> Self {
        let root = std::env::temp_dir().join(format!("agc-kernel-{name}-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&root);
        std::fs::create_dir_all(&root).unwrap();
        Self {
            root,
            compiler: PathBuf::from(env!("CARGO_BIN_EXE_agc")),
        }
    }

    fn write(&self, relative: &str, text: &str) {
        let path = self.root.join(relative);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, text).unwrap();
    }

    /// The compiler with `args`, run from the project and importing std from this checkout.
    fn agc(&self, args: &[&str]) -> Output {
        Command::new(&self.compiler)
            .current_dir(&self.root)
            .args(args)
            .arg("-I")
            .arg(checkout())
            .output()
            .unwrap()
    }

    fn build(&self, extra: &[&str]) -> (Output, PathBuf) {
        let bin = self.root.join("app");
        let _ = std::fs::remove_file(&bin);
        let args = ["build", "main.ag", "--no-cache", "--no-progress", "-o", "app"];
        (self.agc(&[&args[..], extra].concat()), bin)
    }

    /// Runs the program that `build` left.
    fn run(&self, args: &[&str]) -> Output {
        Command::new(self.root.join("app")).args(args).output().unwrap()
    }

    /// `main.ag` set to `source` must fail to build and say `expected`.
    #[track_caller]
    fn rejects(&self, source: &str, expected: &str, case: &str) {
        self.write("main.ag", source);
        let (output, _) = self.build(&[]);
        let stderr = text(&output.stderr);
        assert!(
            !output.status.success() && stderr.contains(expected),
            "case `{case}`:\nexpected `{expected}`, got status={:?}\n{stderr}",
            output.status
        );
    }

    fn build_and_run(&self, source: &str, build_args: &[&str], run_args: &[&str]) -> Output {
        self.write("main.ag", source);
        let (build, _) = self.build(build_args);
        assert_success(&build, "build failed");
        self.run(run_args)
    }
}

impl Drop for KernelProject {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.root);
    }
}

#[test]
fn std_kernel_mincopy_parallel_cpu_and_cleanup() {
    let project = KernelProject::new("core");
    let source = r#"
import std.kernel;
import std.ops;
import std.slice;
import std.string;
import std.mem.alloc;
import std.mem.memory;

struct MockGpu {
    i64 allocs;
    i64 frees;
    i64 uploads;
    i64 downloads;
    i64 memsets;
    i64 launches;
    i64 retains;
    i64 releases;
    bool fail_submit;
    bool fail_alloc;
    i64 fail_alloc_at;
    i64 alloc_attempts;
    bool fail_download;
    i64 mode;
}

Result<i64, KernelError> mock_alloc(void* raw, i64 bytes) {
    MockGpu* g = (MockGpu*)raw;
    g.alloc_attempts += 1;
    if (g.fail_alloc || (g.fail_alloc_at > 0 && g.alloc_attempts == g.fail_alloc_at)) {
        return Result<i64, KernelError>.Err(KernelError.Device("SIMULATED_OOM"));
    }
    g.allocs += 1;
    void* p = (void*)alloc_uninit_n<u8>(bytes);
    return Result<i64, KernelError>.Ok((i64)p);
}

void mock_free(void* raw, i64 dev_ptr) {
    MockGpu* g = (MockGpu*)raw;
    g.frees += 1;
    free((void*)dev_ptr);
}

Result<i64, KernelError> mock_memset_zero(void* raw, i64 dev_ptr, i64 bytes) {
    MockGpu* g = (MockGpu*)raw;
    g.memsets += 1;
    silver_rt_memset((u8*)dev_ptr, (u8)0, bytes);
    return Result<i64, KernelError>.Ok((i64)0);
}

Result<i64, KernelError> mock_upload(void* raw, i64 dev_ptr, const void* src, i64 bytes) {
    MockGpu* g = (MockGpu*)raw;
    g.uploads += 1;
    silver_rt_memcpy((u8*)dev_ptr, (u8*)src, bytes);
    return Result<i64, KernelError>.Ok((i64)0);
}

Result<i64, KernelError> mock_download(void* raw, void* dst, i64 dev_ptr, i64 bytes) {
    MockGpu* g = (MockGpu*)raw;
    if (g.fail_download) {
        return Result<i64, KernelError>.Err(KernelError.Device("SIMULATED_DOWNLOAD_FAIL"));
    }
    g.downloads += 1;
    silver_rt_memcpy((u8*)dst, (u8*)dev_ptr, bytes);
    return Result<i64, KernelError>.Ok((i64)0);
}

struct TwoBufArgs {
    f32* a;
    f32* b;
    f32 factor;
}

void mock_noop_retain(void* raw) {
    MockGpu* g = (MockGpu*)raw;
    g.retains += 1;
}

void mock_noop_release(void* raw) {
    MockGpu* g = (MockGpu*)raw;
    g.releases += 1;
}

Result<i64, KernelError> mock_submit(void* raw, KernelLaunch* job) {
    MockGpu* g = (MockGpu*)raw;
    g.launches += 1;
    job.launched = true;
    TwoBufArgs* args = (TwoBufArgs*)job.args;
    if (g.fail_submit) {
        // Simulate partial corruption before returning an error.
        if (args != (TwoBufArgs*)0 && args.b != (f32*)0 && job.count > 0) {
            args.b[0] = 9999.0;
        }
        return Result<i64, KernelError>.Err(KernelError.Device("SIMULATED_LAUNCH_FAIL"));
    }
    if (g.mode == 1) {
        // Full overwrite: b[i] = a[i] * factor
        for (i64 i = 0; i < job.count; i += 1) {
            args.b[i] = args.a[i] * args.factor;
        }
    } else if (g.mode == 2) {
        // Read-modify-write: b[i] = b[i] + a[i]
        for (i64 i = 0; i < job.count; i += 1) {
            args.b[i] = args.b[i] + args.a[i];
        }
    } else if (g.mode == 3) {
        // Conditional partial write: only index 0 modified
        if (job.count > 0) {
            args.b[0] = args.a[0] + 50.0;
        }
    }
    return Result<i64, KernelError>.Ok(job.count);
}

KernelBackend make_backend(MockGpu* g) {
    KernelBackend b;
    b.ctx = (void*)g;
    b.alloc_buf = mock_alloc;
    b.free_buf = mock_free;
    b.memset_zero = mock_memset_zero;
    b.upload = mock_upload;
    b.download = mock_download;
    b.submit = mock_submit;
    b.retain = mock_noop_retain;
    b.release = mock_noop_release;
    return b;
}

i64 error_tag(KernelError err) {
    return match err {
        ShapeMismatch : 1,
        InvalidSize(msg) : 2,
        NoDeviceCode : 3,
        WrongThread : 4,
        AliasedBuffer : 5,
        Poisoned : 6,
        Device(msg) : 7,
    };
}

i64 state_tag(KernelBufState s) {
    return match s {
        Zero : 0,
        HostDirty : 1,
        Synced : 2,
        DeviceDirty : 3,
        Poisoned : 4,
    };
}

struct ParallelCtx {
    Input<i64, 2> src;
    Output<i64, 2> dst;
    Kernel<2> grid;
}

void parallel_worker(void* raw, i64 start, i64 end) {
    ParallelCtx* c = (ParallelCtx*)raw;
    for (i64 i = start; i < end; i += 1) {
        Kernel<2> k = c.grid.at(i);
        c.dst.set(k, c.src.get(k.position) * 3 + k.position[0] + k.position[1]);
    }
}

struct ShapeWrap {
    i64[2] dims;
}

i64 copy_array_forms(i64[2] shape) {
    i64[2] copy = shape;
    ShapeWrap w = { .dims = shape };
    return copy[0] * 10 + copy[1] + w.dims[0] * 100 + w.dims[1];
}

i32 main() {
    if (copy_array_forms({ 3, 4 }) != 338) { return 1; }

    // 1. Fresh Zero tensor read on host stays Zero (does not become HostDirty).
    Tensor<f32, 1> z = Tensor<f32, 1>.new({ 4 });
    if (z.get({ 0 }) != 0.0) { return 2; }
    if (state_tag(z.residency()) != 0) { return 3; }

    // 2. MinCopy 3-stage GPU pipeline: src -> mid (dropped unread!) -> dst.
    MockGpu gpu_a_state;
    gpu_a_state.allocs = 0;
    gpu_a_state.frees = 0;
    gpu_a_state.uploads = 0;
    gpu_a_state.downloads = 0;
    gpu_a_state.memsets = 0;
    gpu_a_state.launches = 0;
    gpu_a_state.retains = 0;
    gpu_a_state.releases = 0;
    gpu_a_state.fail_submit = false;
    gpu_a_state.fail_alloc = false;
    gpu_a_state.fail_alloc_at = 0;
    gpu_a_state.alloc_attempts = 0;
    gpu_a_state.fail_download = false;
    gpu_a_state.mode = 1;
    KernelBackend backend_a = make_backend(&gpu_a_state);
    Device dev_a = Device.borrowed_backend(&backend_a);

    {
        Tensor<f32, 1> src = Tensor<f32, 1>.new({ 4 });
        for (i64 i = 0; i < 4; i += 1) {
            src.set({ i }, (f32)(i + 1));
        }
        Tensor<f32, 1> mid = Tensor<f32, 1>.new({ 4 });
        Tensor<f32, 1> dst = Tensor<f32, 1>.new({ 4 });

        // Stage 1: mid = src * 2 (full_overwrite=true -> 0 upload/memset for mid).
        TwoBufArgs args1;
        args1.a = (f32*)0;
        args1.b = (f32*)0;
        args1.factor = 2.0;
        KernelBuffer bufs1[2];
        bufs1[0].buf = src.kernel_buf();
        bufs1[0].slot = (void**)&args1.a;
        bufs1[0].output = false;
        bufs1[0].full_overwrite = false;
        bufs1[1].buf = mid.kernel_buf();
        bufs1[1].slot = (void**)&args1.b;
        bufs1[1].output = true;
        bufs1[1].full_overwrite = true;
        KernelLaunch job1;
        job1.module = ".version 8.0";
        job1.entry = "scale";
        job1.args = (void*)&args1;
        job1.args_bytes = @size(TwoBufArgs);
        job1.count = 4;
        job1.buffers = &bufs1[0];
        job1.buffer_count = 2;
        Result<i64, KernelError> r1 = dev_a.run(&job1);
        if (!r1.is_ok() || r1.unwrap() != 4) { return 4; }
        if (src.uploads() != 1 || src.downloads() != 0) { return 5; }
        if (mid.uploads() != 0 || mid.downloads() != 0 || mid.dev_zeros() != 0) { return 6; }
        if (state_tag(mid.residency()) != 3) { return 7; }

        // Stage 2: dst = mid * 3 (mid stays on GPU: 0 upload, 0 download!).
        args1.factor = 3.0;
        bufs1[0].buf = mid.kernel_buf();
        bufs1[1].buf = dst.kernel_buf();
        Result<i64, KernelError> r2 = dev_a.run(&job1);
        if (!r2.is_ok() || r2.unwrap() != 4) { return 8; }
        if (mid.uploads() != 0 || mid.downloads() != 0) { return 9; }
        if (dst.uploads() != 0 || dst.downloads() != 0) { return 10; }

        // Stage 3: GPU read of `z` (still Zero despite host read!) -> memset_zero, 0 upload!
        gpu_a_state.mode = 2;
        bufs1[0].buf = z.kernel_buf();
        bufs1[1].buf = dst.kernel_buf();
        bufs1[1].full_overwrite = false;
        Result<i64, KernelError> r3 = dev_a.run(&job1);
        if (!r3.is_ok()) { return 11; }
        if (z.dev_zeros() != 1 || z.uploads() != 0) { return 12; }

        // Read dst on host: single download, then 0 copies for subsequent reads.
        Result<i64, KernelError> sy = dst.sync();
        if (!sy.is_ok()) { return 13; }
        if (dst.downloads() != 1 || state_tag(dst.residency()) != 2) { return 14; }
        if (dst.get({ 0 }) != 6.0 || dst.get({ 3 }) != 24.0) { return 15; }
        if (dst.downloads() != 1) { return 16; }

        // A device read cannot make an untouched zero input depend on a download.
        Tensor<f32, 1> lazy = Tensor<f32, 1>.zeros({ 4 });
        Tensor<f32, 1> scratch = Tensor<f32, 1>.zeros({ 4 });
        bufs1[0].buf = lazy.kernel_buf();
        bufs1[1].buf = scratch.kernel_buf();
        if (dev_a.run(&job1).is_err() || dev_a.run(&job1).is_err()) { return 70; }
        if (lazy.dev_zeros() != 1 || lazy.uploads() != 0) { return 71; }
        gpu_a_state.fail_download = true;
        if (lazy.sync().is_err() || lazy.get({ 0 }) != 0.0) { return 72; }
        gpu_a_state.fail_download = false;

        // Conditional output (full_overwrite=false) preserves pre-existing host elements.
        Tensor<f32, 1> partial = Tensor<f32, 1>.new({ 4 });
        partial.set({ 1 }, 77.0);
        gpu_a_state.mode = 3;
        bufs1[0].buf = src.kernel_buf();
        bufs1[1].buf = partial.kernel_buf();
        bufs1[1].full_overwrite = false;
        Result<i64, KernelError> r4 = dev_a.run(&job1);
        if (!r4.is_ok()) { return 17; }
        if (partial.uploads() != 1) { return 18; }
        if (partial.get({ 0 }) != 51.0 || partial.get({ 1 }) != 77.0) { return 19; }

        // Cross-device migration GPU A -> GPU B.
        MockGpu gpu_b_state;
        gpu_b_state.allocs = 0;
        gpu_b_state.frees = 0;
        gpu_b_state.uploads = 0;
        gpu_b_state.downloads = 0;
        gpu_b_state.memsets = 0;
        gpu_b_state.launches = 0;
        gpu_b_state.retains = 0;
        gpu_b_state.releases = 0;
        gpu_b_state.fail_submit = false;
        gpu_b_state.fail_alloc = false;
        gpu_b_state.fail_alloc_at = 0;
        gpu_b_state.alloc_attempts = 0;
        gpu_b_state.fail_download = false;
        gpu_b_state.mode = 1;
        KernelBackend backend_b = make_backend(&gpu_b_state);
        Device dev_b = Device.borrowed_backend(&backend_b);

        // `mid` is DeviceDirty on A: migrate to B as input, write into `dst_b`.
        Tensor<f32, 1> dst_b = Tensor<f32, 1>.new({ 4 });
        args1.factor = 5.0;
        bufs1[0].buf = mid.kernel_buf();
        bufs1[1].buf = dst_b.kernel_buf();
        bufs1[1].full_overwrite = true;
        Result<i64, KernelError> r5 = dev_b.run(&job1);
        if (!r5.is_ok()) { return 20; }
        // `mid` downloaded once from A and uploaded once to B.
        if (mid.downloads() != 1 || mid.uploads() != 1) { return 21; }
        if (dst_b.get({ 0 }) != 10.0 || dst_b.get({ 3 }) != 40.0) { return 22; }

        // CPU full-overwrite download elision: `dst_b` is Synced, make it DeviceDirty on B first.
        Result<i64, KernelError> r5b = dev_b.run(&job1);
        if (!r5b.is_ok() || state_tag(dst_b.residency()) != 3) { return 23; }
        i64 dl_before = dst_b.downloads();
        Result<Output<f32, 1>, KernelError> co = dst_b.cpu_output(true);
        if (!co.is_ok() || dst_b.downloads() != dl_before) { return 24; }
        if (state_tag(dst_b.residency()) != 1) { return 25; }

        // Failed submit with partial sentinel write reverts Synced output to HostDirty
        // (preserving clean host copy) and poisons DeviceDirty output until full overwrite.
        gpu_a_state.fail_submit = true;
        bufs1[0].buf = src.kernel_buf();
        bufs1[1].buf = dst.kernel_buf();
        bufs1[1].full_overwrite = false;
        Result<i64, KernelError> rf = dev_a.run(&job1);
        if (!rf.is_err() || error_tag(rf.unwrap_err()) != 7) { return 26; }
        if (state_tag(dst.residency()) != 1) { return 27; }
        // Clean host copy of `dst` is untouched (not 9999.0!).
        if (dst.get({ 0 }) == 9999.0) { return 40; }

        // Now poison a DeviceDirty output (with no clean host copy).
        Tensor<f32, 1> pois = Tensor<f32, 1>.new({ 4 });
        gpu_a_state.fail_submit = false;
        gpu_a_state.mode = 1;
        args1.factor = 5.0;
        bufs1[0].buf = src.kernel_buf();
        bufs1[1].buf = pois.kernel_buf();
        bufs1[1].full_overwrite = true;
        if (!dev_a.run(&job1).is_ok() || state_tag(pois.residency()) != 3) { return 41; }
        // Fail a partial write on DeviceDirty `pois`: must transition to Poisoned.
        gpu_a_state.fail_submit = true;
        bufs1[1].full_overwrite = false;
        Result<i64, KernelError> rp = dev_a.run(&job1);
        if (!rp.is_err() || state_tag(pois.residency()) != 4) { return 42; }
        // Reading or syncing a Poisoned tensor must fail with KernelError.Poisoned.
        Result<i64, KernelError> ps = pois.sync();
        if (!ps.is_err() || error_tag(ps.unwrap_err()) != 6) { return 43; }
        // Non-full-overwrite launch using Poisoned buffer must fail with Poisoned.
        gpu_a_state.fail_submit = false;
        Result<i64, KernelError> p2 = dev_a.run(&job1);
        if (!p2.is_err() || error_tag(p2.unwrap_err()) != 6) { return 44; }
        // A proven full_overwrite launch recovers the Poisoned buffer!
        bufs1[1].full_overwrite = true;
        Result<i64, KernelError> prec = dev_a.run(&job1);
        if (!prec.is_ok() || state_tag(pois.residency()) != 3) { return 45; }
        if (pois.get({ 0 }) != 5.0) { return 46; }

        // Full-overwrite cross-device migration (A -> B) Pass-2 staged rollback:
        // Input (`mid`) is already resident on B so Pass 1 succeeds; two
        // DeviceDirty outputs (`mig1`, `mig2`) migrate from A -> B, and B fails
        // on the SECOND staged allocation. B must free `mig1`'s staged buffer,
        // leave both `mig1` and `mig2` DeviceDirty on A with original data, and
        // leave argument slots untouched.
        Tensor<f32, 1> mig1 = Tensor<f32, 1>.new({ 4 });
        Tensor<f32, 1> mig2 = Tensor<f32, 1>.new({ 4 });
        bufs1[0].buf = src.kernel_buf();
        bufs1[1].buf = mig1.kernel_buf();
        bufs1[1].full_overwrite = true;
        args1.factor = 7.0;
        if (!dev_a.run(&job1).is_ok() || state_tag(mig1.residency()) != 3) { return 47; }
        bufs1[1].buf = mig2.kernel_buf();
        args1.factor = 9.0;
        if (!dev_a.run(&job1).is_ok() || state_tag(mig2.residency()) != 3) { return 48; }

        f32* slot_in = (f32*)0;
        TwoBufArgs rargs;
        rargs.a = (f32*)0;
        rargs.b = (f32*)0;
        rargs.factor = 1.0;
        KernelBuffer[3] rbufs;
        rbufs[0].buf = mid.kernel_buf();
        rbufs[0].slot = (void**)&slot_in;
        rbufs[0].output = false;
        rbufs[0].full_overwrite = false;
        rbufs[1].buf = mig1.kernel_buf();
        rbufs[1].slot = (void**)&rargs.a;
        rbufs[1].output = true;
        rbufs[1].full_overwrite = true;
        rbufs[2].buf = mig2.kernel_buf();
        rbufs[2].slot = (void**)&rargs.b;
        rbufs[2].output = true;
        rbufs[2].full_overwrite = true;
        KernelLaunch rjob;
        rjob.module = ".version 8.0";
        rjob.entry = "rollback_test";
        rjob.args = (void*)&rargs;
        rjob.args_bytes = @size(TwoBufArgs);
        rjob.count = 4;
        rjob.buffers = &rbufs[0];
        rjob.buffer_count = 3;

        i64 b_live_before = gpu_b_state.allocs - gpu_b_state.frees;
        gpu_b_state.fail_alloc_at = gpu_b_state.alloc_attempts + 2;
        Result<i64, KernelError> r_oom = dev_b.run(&rjob);
        gpu_b_state.fail_alloc_at = 0;
        if (!r_oom.is_err() || error_tag(r_oom.unwrap_err()) != 7) { return 49; }
        // Staged allocation for `mig1` on B was rolled back and freed!
        if (gpu_b_state.allocs - gpu_b_state.frees != b_live_before) { return 50; }
        // Argument slots were never patched!
        if (slot_in != (f32*)0 || rargs.a != (f32*)0 || rargs.b != (f32*)0) { return 51; }
        // Both `mig1` and `mig2` remain DeviceDirty on A with original data!
        if (state_tag(mig1.residency()) != 3 || state_tag(mig2.residency()) != 3) { return 52; }

        // Cross-device submission failure AFTER Pass-2 staging succeeds:
        // `mock_submit` writes sentinel 9999.0 into the staged B buffer (`rargs.b`),
        // both staged allocations on B are freed, their slots are cleared,
        // and `mig1` + `mig2` stay DeviceDirty on A with original values!
        gpu_b_state.fail_submit = true;
        Result<i64, KernelError> r_sub_fail = dev_b.run(&rjob);
        gpu_b_state.fail_submit = false;
        if (!r_sub_fail.is_err() || error_tag(r_sub_fail.unwrap_err()) != 7) { return 55; }
        if (gpu_b_state.allocs - gpu_b_state.frees != b_live_before) { return 56; }
        if (rargs.a != (f32*)0 || rargs.b != (f32*)0) { return 57; }
        if (state_tag(mig1.residency()) != 3 || state_tag(mig2.residency()) != 3) { return 58; }

        if (mig1.get({ 0 }) != 7.0 || mig1.get({ 3 }) != 28.0) { return 53; }
        if (mig2.get({ 0 }) != 9.0 || mig2.get({ 3 }) != 36.0) { return 54; }

        // Owned backend handles acquire balanced retain/release pairs even if
        // constructed multiple times for the same backend.
        {
            Device ow1 = Device.owned_backend(&backend_b);
            Device ow2 = Device.owned_backend(&backend_b);
            if (gpu_b_state.retains != 2 || gpu_b_state.releases != 0) { return 59; }
        }
        if (gpu_b_state.retains != 2 || gpu_b_state.releases != 2) { return 60; }

        // Aliasing preflight: duplicate input+output rejected; duplicate read-only allowed.
        bufs1[0].buf = src.kernel_buf();
        bufs1[1].buf = src.kernel_buf();
        bufs1[1].output = true;
        Result<i64, KernelError> ra = dev_a.run(&job1);
        if (!ra.is_err() || error_tag(ra.unwrap_err()) != 5) { return 28; }
        bufs1[1].output = false;
        gpu_a_state.mode = 0;
        Result<i64, KernelError> rdup = dev_a.run(&job1);
        if (!rdup.is_ok()) { return 29; }

        // Drop all tensors in this block: `mid` and `dst_b` live on B (2 allocs + 1 rolled-back alloc).
        if (gpu_b_state.allocs - gpu_b_state.frees != 2) { return 30; }
    }
    // z is still live on A (1 alloc); all other A allocations were freed.
    if (gpu_a_state.allocs != gpu_a_state.frees + 1) { return 31; }

    // 3. Parallel CPU execution over 32x32 = 1024 elements with 4 workers.
    Tensor<i64, 2> psrc = Tensor<i64, 2>.new({ 32, 32 });
    Tensor<i64, 2> pdst = Tensor<i64, 2>.new({ 32, 32 });
    for (i64 r = 0; r < 32; r += 1) {
        for (i64 c = 0; c < 32; c += 1) {
            psrc.set({ r, c }, r * 32 + c);
        }
    }
    ParallelCtx pctx;
    pctx.src = psrc.input();
    pctx.dst = pdst.output();
    pctx.grid = Kernel<2>.grid(pdst.shape());
    kernel_cpu_parallel(pctx.grid.count(), 4, (void*)&pctx, parallel_worker);
    for (i64 r = 0; r < 32; r += 1) {
        for (i64 c = 0; c < 32; c += 1) {
            i64 expected = (r * 32 + c) * 3 + r + c;
            if (pdst.get({ r, c }) != expected) { return 32; }
        }
    }

    // 4. Display formatting of KernelError variants.
    String formatted = String.new();
    KernelError d_err = KernelError.AliasedBuffer;
    formatted.push_display(&d_err);
    if (formatted != "kernel launch aliases an output buffer") { return 33; }

    // 5. Device.cpu() rejects direct Device.run().
    Device cpu = Device.cpu();
    if (!cpu.is_cpu()) { return 34; }
    KernelLaunch dummy;
    dummy.module = ".version 8.0";
    dummy.entry = "e";
    dummy.args = (void*)0;
    dummy.args_bytes = 0;
    dummy.count = 1;
    dummy.buffers = (KernelBuffer*)0;
    dummy.buffer_count = 0;
    Result<i64, KernelError> rcpu = cpu.run(&dummy);
    if (!rcpu.is_err() || error_tag(rcpu.unwrap_err()) != 7) { return 35; }

    return 0;
}
"#;
    let run = project.build_and_run(source, &["--leak-check"], &[]);
    assert_success(&run, "kernel core");
}

#[test]
fn std_kernel_rejects_non_copy_and_shared_output_writes() {
    let project = KernelProject::new("compile-fail");
    for (body, expected) in [
        (
            "Tensor<String, 1> t = Tensor<String, 1>.new({ 2 }); return (i32)t.len();",
            "is not Copy",
        ),
        (
            "Input<String, 1> inp; return (i32)inp.len();",
            "is not Copy",
        ),
        (
            "Output<String, 1> out; return (i32)out.len();",
            "is not Copy",
        ),
        (
            "void bad(&Output<f32, 1> o, Kernel<1> k) { o.set(k, (f32)1.0); }\n\
             Tensor<f32, 1> t = Tensor<f32, 1>.new({ 2 });\n\
             Output<f32, 1> o = t.output();\n\
             bad(&o, Kernel<1>.grid({ 2 })); return 0;",
            "cannot write through a shared reference",
        ),
    ] {
        let source = if body.starts_with("void bad") {
            let (helper, rest) = body.split_once('\n').unwrap();
            format!("import std.kernel;\nimport std.string;\n{helper}\ni32 main() {{ {rest} }}\n")
        } else {
            format!("import std.kernel;\nimport std.string;\ni32 main() {{ {body} }}\n")
        };
        project.rejects(&source, expected, body);
    }
}

#[test]
fn tensor_transforms_and_reductions_keep_intermediates_resident() {
    let project = KernelProject::new("numerics");
    let source = r#"
import std.kernel;
import std.kernel.reduce;
import std.kernel.cuda;
import std.kernel.transform;
import std.args;
import std.math;

struct Pick {}
struct Selected { i64 value; }
i32 pick_free(i64 _i, i32 _x, i32 _y) { return 1; }
Selected pick_free(i64[1] i, i64 x, i64 y) {
    Selected result = { .value = i[0] + x + y };
    return result;
}
impl Pick {
    i32 pick(i64 _i, i32 _x, i32 _y) { return 1; }
    Selected pick(i64[1] i, i64 x, i64 y) {
        Selected result = { .value = i[0] + x + y };
        return result;
    }
}

i32 verify(&Device dev, bool gpu) {
    // The brace match takes precedence over two scalar conversions.
    i32 p = 2;
    i32 q = 3;
    Selected selected = Pick.pick({0}, p, q);
    if (selected.value != 5) { return 14; }
    Selected other = pick_free({1}, p, q);
    if (other.value != 6) { return 16; }
    let a = arange_f32(0.0, 390.0, 1.0);
    a[3] += 2.0;
    if (!(a[3] == 5.0 && a[{2}] == 2.0)) { return 1; }
    a[{3}] -= 2.0;
    let x = reshape(move a, { 3, 130 });
    let y = sum_axis(dev, &x, 1);
    if (gpu && (y.uploads() != 0 || y.downloads() != 0)) { return 2; }
    let v = flatten(move y);
    let z = sum(dev, &v);
    if (gpu && (v.uploads() != 0 || v.downloads() != 0)) { return 3; }
    if (!(z.len() == 1 && z[0] == 75855.0 && v[1] == 25285.0)) { return 4; }
    let rows = mean_axis(dev, &x, 1);
    let cols = max_axis(dev, &x, 0);
    let low = min_axis(dev, &x, 1);
    if (!(rows.dim(1) == 1 && rows[{2,0}] == 324.5
        && cols[{0,1}] == 261.0 && low[{1,0}] == 130.0)) { return 5; }
    let avg = mean(dev, &x);
    let peak = max(dev, &x);
    let base = min(dev, &x);
    if (!(avg[0] == 194.5 && peak[0] == 389.0 && base[0] == 0.0)) { return 6; }
    let ints = Tensor<i64, 1>.full({ 8193 }, (i64)-3);
    let total = sum(dev, &ints);
    if (total[0] != -24579) { return 7; }
    let empty = Tensor<f64, 2>.zeros({ 2, 0 });
    let zeros = sum_axis(dev, &empty, 1);
    if (!(zeros.len() == 2 && zeros[{1,0}] == 0.0)) { return 8; }
    let expanded = broadcast_to(dev, &rows, { 3, 4 });
    let swapped = transpose(dev, &expanded);
    let tail = slice_axis(dev, &swapped, 1, 1, 3);
    let copy = tensor_copy(dev, &tail);
    if (gpu && (expanded.downloads() != 0 || swapped.downloads() != 0 || tail.downloads() != 0)) { return 9; }
    copy[{0, 0}] = -1.0;
    if (!(tail[{0, 0}] == 194.5 && copy[{3, 1}] == 324.5)) { return 10; }
    let repeated = broadcast_to(dev, &v, { 2, 3 });
    if (!(repeated[{1, 2}] == v[2])) { return 11; }
    let values = Tensor<f64, 2>.full({ 2, 65 }, -3.5);
    values[{1, 64}] = sqrt(-1.0);
    let lowest = min(dev, &values);
    let highest = max_axis(dev, &values, 1);
    f64 nan = 0.0 / 0.0;
    if (lowest[0] != nan || highest[{1,0}] != nan) { return 12; }
    if (!(highest[{0,0}] == -3.5)) { return 13; }
    let signed = Tensor<i128, 1>.full({ 2 }, (i128)-3);
    let unsigned = Tensor<u128, 1>.full({ 2 }, (u128)4);
    let sx = sum(dev, &signed);
    let ux = sum(dev, &unsigned);
    if (sx[0] != (i128)-6 || ux[0] != (u128)8) { return 15; }
    return 0;
}
i32 main() {
    i32 cpu = verify(&Device.cpu(), false);
    if (cpu != 0) { return cpu; }
    if (silver_argc() > 1 && CudaDevice.count() > 0) {
        let cuda = CudaDevice.open(0).unwrap();
        return verify(cuda.device(), true);
    }
    return 0;
}
"#;
    for (flags, args) in [(&["--leak-check"][..], &[][..]), (&["-O2", "--leak-check"], &["cuda"])] {
        let run = project.build_and_run(source, flags, args);
        assert!(run.status.success(), "{flags:?}: {run:?}");
    }
}

#[test]
fn tensor_arithmetic_and_matmul_broadcast_on_device() {
    let project = KernelProject::new("arithmetic");
    let source = r#"
import std.kernel;
import std.kernel.arithmetic;
import std.kernel.linalg;
import std.kernel.cuda;
import std.kernel.transform;

i32 verify(&Device dev, bool gpu) {
    let a = reshape(arange_f32(1.0, 7.0, 1.0), { 2, 3 });
    let b = arange_f32(1.0, 4.0, 1.0);
    let col = reshape(arange_f32(2.0, 4.0, 1.0), { 2, 1 });
    let outer = mul(dev, &col, &b);
    let diff = sub(dev, &b, &outer);
    let shifted = add(dev, &diff, &a);
    let ratios = div(dev, &outer, &col);
    let twice = scale(dev, &ratios, 2.0);
    let plus = add_scalar(dev, &twice, 3.0);
    let minus = sub_scalar(dev, &plus, 1.0);
    let half = div_scalar(dev, &minus, 2.0);
    if (gpu && (outer.downloads() != 0 || diff.downloads() != 0 || ratios.downloads() != 0
        || plus.downloads() != 0 || minus.downloads() != 0 || half.uploads() != 0)) { return 1; }
    if (shifted[{1,0}] != 2.0 || shifted[{1,2}] != 0.0 || half[{1,2}] != 4.0) { return 2; }
    let at = transpose(dev, &a);
    let gram = matmul(dev, &a, &at);
    let mv = matmul(dev, &a, &b);
    let vm = matmul(dev, &b, &at);
    let vv = matmul(dev, &b, &b);
    let inner = dot(dev, &mv, &vm);
    if (gpu && (at.downloads() != 0 || mv.downloads() != 0 || vm.downloads() != 0
        || inner.uploads() != 0 || inner.downloads() != 0)) { return 3; }
    if (gram[{0,1}] != 32.0 || gram[{1,1}] != 77.0 || mv[0] != 14.0 || vm[1] != 32.0
        || vv.len() != 1 || vv[0] != 14.0 || inner[0] != 1220.0) { return 4; }
    let lhs = reshape(arange_f64(1.0, 9.0, 1.0), { 2, 1, 2, 2 });
    let rhs = reshape(arange_f64(1.0, 7.0, 1.0), { 3, 2, 1 });
    let batch = matmul(dev, &lhs, &rhs);
    if (batch.dim(0) != 2 || batch.dim(1) != 3 || batch.dim(2) != 2 || batch.dim(3) != 1
        || batch[{0,0,0,0}] != 5.0 || batch[{1,2,1,0}] != 83.0) { return 5; }
    let v = arange_f64(1.0, 3.0, 1.0);
    let rows = matmul(dev, &lhs, &v);
    let cols = matmul(dev, &v, &rhs);
    if (rows[{1,0,1}] != 23.0 || cols[{2,0}] != 17.0) { return 6; }
    let x = Tensor<i32, 2>.zeros({ 2, 0 });
    let y = Tensor<i32, 2>.zeros({ 0, 3 });
    let z = matmul(dev, &x, &y);
    let one = Tensor<i32, 1>.full({ 1 }, 1);
    let empty = add(dev, &x, &one);
    if (z.len() != 6 || z[{1,2}] != 0 || empty.len() != 0) { return 7; }
    let ints = Tensor<i32, 1>.full({ 3 }, -7);
    let quotient = div_scalar(dev, &ints, 2);
    if (quotient[0] != -3) { return 8; }
    let inf = div_scalar(dev, &b, 0.0);
    if (!(inf[0] > 0.0 && inf[0] + inf[0] == inf[0])) { return 9; }
    return 0;
}
i32 main() {
    i32 status = verify(&Device.cpu(), false);
    if (status != 0) { return status; }
    if (CudaDevice.count() == 0) { return 99; }
    let cuda = CudaDevice.open(0).unwrap();
    return verify(cuda.device(), true);
}
"#;
    let run = project.build_and_run(source, &["-O2", "--leak-check"], &[]);
    if run.status.code() == Some(99) {
        eprintln!("SKIP: CUDA unavailable, verified tensor arithmetic on CPU only");
        return;
    }
    assert!(run.status.success(), "{run:?}");
}

#[test]
fn std_kernel_aborts_on_invalid_shapes_and_out_of_bounds() {
    let project = KernelProject::new("aborts");
    let source = r#"
import std.kernel;
import std.args;
import std.kernel.reduce;
import std.kernel.transform;
import std.kernel.arithmetic;
import std.kernel.linalg;

i32 main() {
    i64 which = 0;
    if (silver_argc() > 1) {
        i8** argv = silver_argv();
        for (i64 i = 0; argv[1][i] != 0; i += 1) {
            which = which * 10 + (i64)(argv[1][i] - (i8)'0');
        }
    }
    // Cases return 0, so only an abort makes one fail.
    if (which == 1) {
        Kernel<2> g = Kernel<2>.grid({ -1, 2 });
        g.count();
        return 0;
    }
    if (which == 2) {
        Kernel<2> g = Kernel<2>.grid({ 0, 2 });
        Kernel<2> k = g.at(0);
        k.index();
        return 0;
    }
    if (which == 3) {
        Kernel<2> g = Kernel<2>.grid({ 2, 2 });
        Kernel<2> k = g.at(4);
        k.index();
        return 0;
    }
    if (which == 4) {
        Tensor<f32, 1> t = Tensor<f32, 1>.new({ -1 });
        t.len();
        return 0;
    }
    if (which == 5) {
        Tensor<f32, 2> t = Tensor<f32, 2>.new({ 2, 2 });
        t.get({ 2, 0 });
        return 0;
    }
    if (which == 6) {
        // Forged Kernel from a larger grid must not write past Output's shape.
        Tensor<f32, 2> t = Tensor<f32, 2>.new({ 2, 2 });
        Output<f32, 2> o = t.output();
        Kernel<2> big = Kernel<2>.grid({ 4, 4 }).at(15);
        o.set(big, 1.0);
        return 0;
    }
    if (which == 7) {
        // Shape product overflow aborts instead of wrapping.
        Kernel<2> g = Kernel<2>.grid({ 4000000000, 4000000000 });
        g.count();
        return 0;
    }
    let v = Tensor<f32, 1>.zeros({ 0 });
    if (which == 8) { let bad = reshape(move v, { 1, 2 }); return 0; }
    if (which == 9) { let bad = mean(&Device.cpu(), &v); }
    if (which == 10) { let bad = min_axis(&Device.cpu(), &v, 0); }
    if (which == 11) { let bad = broadcast_to(&Device.cpu(), &v, { 3 }); }
    if (which == 12) { let bad = slice_axis(&Device.cpu(), &v, 0, 0, 1); }
    if (which == 13) { let bad = sum_axis(&Device.cpu(), &v, 1); }
    let a = Tensor<f32, 2>.zeros({ 2, 3 });
    let b = Tensor<f32, 1>.zeros({ 2 });
    if (which == 14) { let bad = add(&Device.cpu(), &a, &b); }
    if (which == 15) { let bad = matmul(&Device.cpu(), &a, &b); }
    if (which == 16) { let bad = dot(&Device.cpu(), &b, &v); }
    if (which == 17) {
        let x = Tensor<i32, 1>.full({ 1 }, 7);
        let bad = div_scalar(&Device.cpu_serial(), &x, 0);
    }
    if (which == 18) {
        let x = Tensor<f32, 3>.zeros({ 2, 1, 2 });
        let y = Tensor<f32, 3>.zeros({ 3, 2, 1 });
        let bad = matmul(&Device.cpu(), &x, &y);
    }
    return 0;
}
"#;
    project.write("main.ag", source);
    let (build, _) = project.build(&[]);
    assert_success(&build, "build failed");
    for case in 1..=18 {
        let run = project.run(&[&case.to_string()]);
        assert!(
            !run.status.success(),
            "case {case} unexpectedly succeeded (status={:?})",
            run.status
        );
    }
}

#[test]
fn kernel_attribute_lowers_cpu_gpu_mincopy_and_generics() {
    let project = KernelProject::new("attr-e2e");
    let source = r#"
import std.kernel;
import std.mem.alloc;
import std.mem.memory;

// Opus #1 regression: a global named `T` must NOT shadow the type parameter `T`
// inside `Tensor<T, D>`'s `@size(T)` / `@align(T)` expressions!
const i64 T = 99;

struct CpuAlignedElem {
    i128 tag;
    f32 val;
}

// Index sugar + compound assignment + axis/dim/at helpers.
#[kernel]
void sugar_saxpy(Kernel<1> k, Input<f32, 1> x, Output<f32, 1> y, f32 a) {
    y[k] += a * x[k];
}

#[kernel]
void sugar_bits(Kernel<1> k, Output<i64, 1> y) {
    y[k] %= 32;
    y[k] <<= 2;
    y[k] ^= 5;
    y[k] |= 2;
    y[k] &= 51;
    y[k] >>= 2;
}

#[kernel]
void sugar_matmul(Kernel<2> k, Input<f32, 2> a, Input<f32, 2> b, Output<f32, 2> c) {
    f32 sum = 0.0;
    for (i64 j = 0; j < a.dim(1); j += 1) {
        sum += a[{ k.row(), j }] * b[{ j, k.col() }];
    }
    c[k] = sum;
}

#[kernel]
void sugar_coords(Kernel<2> k, Output<f32, 2> dst) {
    dst[k] = k.row_f32() * 10.0 + k.col_f32() + k.u() + k.v();
}

#[kernel]
void saxpy_1d(Kernel<1> k, Input<f32, 1> x, Output<f32, 1> y, f32 a) {
    y.set(k, a * x.get(k.position) + y.get(k));
}

#[kernel]
void scale<const i64 D>(Kernel<D> k, Input<f32, D> src, Output<f32, D> dst, f32 gain) {
    dst.set(k, src.get(k.position) * gain);
}

#[kernel]
void copy_t<T{Copy}, const i64 D>(Kernel<D> k, Input<T, D> src, Output<T, D> dst) {
    dst.set(k, src.get(k.position));
}

#[kernel]
void cond_write<const i64 D>(Kernel<D> k, Output<f32, D> dst, f32 val) {
    if (k.index() == 0) {
        dst.set(k, val);
    }
}

#[kernel]
void branch_full_write(Kernel<1> k, Output<f32, 1> dst) {
    if (k.row() == 0) {
        dst[k] = 1.0;
    } else {
        dst[k] = 2.0;
    }
}

#[kernel]
void early_ret_after_write(Kernel<1> k, Output<f32, 1> dst) {
    if (k.row() == 0) {
        dst[k] = 3.0;
        return;
    }
    dst[k] = 4.0;
}

#[kernel]
void match_full_write(Kernel<1> k, Output<f32, 1> dst) {
    match k.row() {
        0 : dst[k] = 5.0,
        _ : dst[k] = 6.0,
    }
}

#[kernel]
void match_partial_write(Kernel<1> k, Output<f32, 1> dst) {
    match k.row() {
        0 : dst[k] = 7.0,
        _ : {},
    }
}

#[kernel]
void split_scale<const i64 D>(
    Kernel<D> k,
    Input<f32, D> src,
    Output<f32, D> lo,
    Output<f32, D> hi,
    f32 factor
) {
    f32 v = src.get(k.position);
    lo.set(k, v * factor);
    hi.set(k, v + factor);
}

#[kernel]
void add_inputs(Kernel<1> k, Input<f32, 1> a, Input<f32, 1> b, Output<f32, 1> out) {
    out.set(k, a.get(k.position) + b.get(k.position));
}

// Finding 3 regression: nested returning match inside an array initializer
// before a top-level set must NOT be classified as full_overwrite.
#[kernel]
void nested_early_ret(Kernel<1> k, Output<f32, 1> dst, f32 val) {
    i64[1] probe = { match k.index() { 0 : 1, _ : { return; } } };
    dst.set(k, val + (f32)probe[0]);
}

// Finding 4 regression: full-overwrite output listed BEFORE an input must NOT
// discard DeviceDirty output contents if the input download fails.
#[kernel]
void ov_first(Kernel<1> k, Output<f32, 1> dst, Input<f32, 1> src) {
    dst.set(k, src.get(k.position));
}

// Finding 8 regression: user parameter names matching old generated names.
#[kernel]
void param_collision(
    Kernel<1> k,
    Input<f32, 1> __grid,
    Output<f32, 1> __args,
    f32 __count,
    f32 __dev
) {
    __args.set(k, __grid.get(k.position) + __count + __dev);
}

// Uneven grid (103 invocations across 4 workers) visited-once kernel.
#[kernel]
void bump_once(Kernel<1> k, Output<i64, 1> hits) {
    hits.set(k, hits.get(k) + 1);
}

struct AttrMockGpu {
    i64 allocs;
    i64 frees;
    i64 uploads;
    i64 downloads;
    i64 memsets;
    i64 launches;
    bool fail_download;
    bool saw_ptx;
    bool saw_entry;
    bool saw_static;
}

Result<i64, KernelError> attr_mock_alloc(void* ctx, i64 bytes) {
    AttrMockGpu* m = (AttrMockGpu*)ctx;
    m.allocs = m.allocs + 1;
    void* p = malloc(bytes);
    if (p == (void*)0) {
        return Result<i64, KernelError>.Err(KernelError.Device("oom"));
    }
    return Result<i64, KernelError>.Ok((i64)p);
}

void attr_mock_free(void* ctx, i64 dev_ptr) {
    AttrMockGpu* m = (AttrMockGpu*)ctx;
    m.frees = m.frees + 1;
    free((void*)dev_ptr);
}

Result<i64, KernelError> attr_mock_zero(void* ctx, i64 dev_ptr, i64 bytes) {
    AttrMockGpu* m = (AttrMockGpu*)ctx;
    m.memsets = m.memsets + 1;
    silver_rt_memset((u8*)dev_ptr, (u8)0, bytes);
    return Result<i64, KernelError>.Ok((i64)0);
}

Result<i64, KernelError> attr_mock_upload(void* ctx, i64 dev_ptr, const void* src, i64 bytes) {
    AttrMockGpu* m = (AttrMockGpu*)ctx;
    m.uploads = m.uploads + 1;
    silver_rt_memcpy((u8*)dev_ptr, (u8*)src, bytes);
    return Result<i64, KernelError>.Ok((i64)0);
}

Result<i64, KernelError> attr_mock_download(void* ctx, void* dst, i64 dev_ptr, i64 bytes) {
    AttrMockGpu* m = (AttrMockGpu*)ctx;
    if (m.fail_download) {
        return Result<i64, KernelError>.Err(KernelError.Device("download_fail"));
    }
    m.downloads = m.downloads + 1;
    silver_rt_memcpy((u8*)dst, (u8*)dev_ptr, bytes);
    return Result<i64, KernelError>.Ok((i64)0);
}

struct SeedArgs {
    f32* dst;
    f32 base_val;
}

void attr_mock_noop_retain(void* ctx) {
    void* _unused = ctx;
}

void attr_mock_noop_release(void* ctx) {
    void* _unused = ctx;
}

Result<i64, KernelError> attr_mock_submit(void* ctx, KernelLaunch* job) {
    AttrMockGpu* m = (AttrMockGpu*)ctx;
    m.launches = m.launches + 1;
    m.saw_static = job.static_module;
    job.launched = true;
    if (strlen(job.module) > 16 && job.module[0] == (u8)'/' && job.module[1] == (u8)'/') {
        m.saw_ptx = true;
    }
    if (strlen(job.entry) > 0) {
        m.saw_entry = true;
    }
    if (strlen(job.entry) == 4 && job.entry[0] == (u8)'s' && job.entry[1] == (u8)'e') {
        SeedArgs* a = (SeedArgs*)job.args;
        for (i64 i = 0; i < job.count; i += 1) {
            a.dst[i] = a.base_val + (f32)i * 10.0;
        }
    }
    return Result<i64, KernelError>.Ok(job.count);
}

i64 attr_err_tag(KernelError e) {
    return match e {
        ShapeMismatch : 1,
        InvalidSize(msg) : 2,
        NoDeviceCode : 3,
        WrongThread : 4,
        AliasedBuffer : 5,
        Poisoned : 6,
        Device(msg) : 7,
    };
}

i64 attr_state_tag(KernelBufState s) {
    return match s {
        Zero : 0,
        HostDirty : 1,
        Synced : 2,
        DeviceDirty : 3,
        Poisoned : 4,
    };
}

i32 main() {
    Device cpu = Device.cpu();
    Device serial = Device.cpu_serial();
    Device par4 = Device.cpu_threads(4);

    // 1. Non-generic 1D RMW kernel (saxpy_1d) preserves initial y, and
    //    `Tensor<CpuAlignedElem, 1>` sizes/aligns correctly even with global `const i64 T = 99`.
    Tensor<CpuAlignedElem, 1> aligned_cpu = Tensor<CpuAlignedElem, 1>.new({ 8 });
    if (aligned_cpu.bytes() != 8 * @size(CpuAlignedElem) || aligned_cpu.bytes() != 256) { return 43; }
    if (aligned_cpu.kernel_buf().align != @align(CpuAlignedElem) || aligned_cpu.kernel_buf().align != 16) { return 44; }

    Tensor<f32, 1> x = Tensor<f32, 1>.new({ 4 });
    Tensor<f32, 1> y = Tensor<f32, 1>.new({ 4 });
    x.set({ 0 }, 1.0); x.set({ 1 }, 2.0); x.set({ 2 }, 3.0); x.set({ 3 }, 4.0);
    y.set({ 0 }, 10.0); y.set({ 1 }, 20.0); y.set({ 2 }, 30.0); y.set({ 3 }, 40.0);
    Result<i64, KernelError> r0 = try_saxpy_1d(&serial, &x, &mut y, 2.0);
    if (!r0.is_ok() || r0.unwrap() != 4) { return 1; }
    if (y.get({ 0 }) != 12.0 || y.get({ 3 }) != 48.0) { return 2; }

    // 1b. NumPy-style Tensor constructors (zeros, full, fill, from_slice, dim, ndim)
    //     and [] index sugar + compound assignment (+=).
    Tensor<f32, 1> sy = Tensor<f32, 1>.full({ 4 }, 10.0);
    if (sy.dim(0) != 4 || sy.ndim() != 1 || sy.get({ 2 }) != 10.0) { return 45; }
    if (try_sugar_saxpy(&serial, &x, &mut sy, 3.0).is_err()) { return 46; }
    if (sy.get({ 0 }) != 13.0 || sy.get({ 3 }) != 22.0) { return 47; }
    Tensor<i64, 1> bits = Tensor<i64, 1>.full({ 2 }, 45);
    sugar_bits(&serial, &mut bits);
    if (bits[{ 0 }] != 12 || bits[{ 1 }] != 12) { return 60; }
    f32[4] raw_a = { 1.0, 2.0, 3.0, 4.0 };
    f32[4] raw_b = { 5.0, 6.0, 7.0, 8.0 };
    Tensor<f32, 2> ma = Tensor<f32, 2>.from_slice({ 2, 2 }, raw_a[:]);
    Tensor<f32, 2> mb = Tensor<f32, 2>.from_slice({ 2, 2 }, raw_b[:]);
    Tensor<f32, 2> mc = Tensor<f32, 2>.zeros({ 2, 2 });
    if (ma.dim(0) != 2 || ma.dim(1) != 2 || ma.ndim() != 2) { return 48; }
    if (try_sugar_matmul(&serial, &ma, &mb, &mut mc).is_err()) { return 49; }
    if (mc.get({ 0, 0 }) != 19.0 || mc.get({ 1, 1 }) != 50.0) { return 50; }
    mc.fill(7.5);
    if (mc.get({ 0, 1 }) != 7.5 || mc.get({ 1, 0 }) != 7.5) { return 51; }

    // 1c. Zero-cast float/normalized coords, arange/linspace, flat_get/flat_set, Device.kind.
    Tensor<f32, 1> ar = arange_f32(1.0, 5.0, 1.0);
    if (ar.len() != 4 || ar.flat_get(0) != 1.0 || ar.flat_get(3) != 4.0) { return 52; }
    ar.flat_set(2, 9.5);
    if (ar.get({ 2 }) != 9.5) { return 53; }
    Tensor<f32, 1> ls = linspace_f32(0.0, 1.0, 5);
    if (ls.len() != 5 || ls.flat_get(0) != 0.0 || ls.flat_get(2) != 0.5 || ls.flat_get(4) != 1.0) { return 54; }
    Tensor<f64, 1> ar64 = arange_f64(0.0, 3.0, 1.5);
    if (ar64.len() != 2 || ar64.flat_get(1) != 1.5) { return 55; }
    Tensor<f64, 1> ls64 = linspace_f64(2.0, 6.0, 3);
    if (ls64.len() != 3 || ls64.flat_get(1) != 4.0 || ls64.flat_get(2) != 6.0) { return 56; }
    // The distance between the ends is past the largest finite value.
    f64 huge64 = 1.0;
    f32 huge32 = 1.0;
    for (i64 i = 0; i < 1023; i += 1) { huge64 *= 2.0; }
    for (i64 i = 0; i < 127; i += 1) { huge32 *= 2.0; }
    Tensor<f64, 1> far64 = linspace_f64(-huge64, huge64, 3);
    if (far64.flat_get(0) != -huge64 || far64.flat_get(1) != 0.0) { return 60; }
    Tensor<f32, 1> far32 = linspace_f32(-huge32, huge32, 3);
    if (far32.flat_get(0) != -huge32 || far32.flat_get(1) != 0.0) { return 61; }
    f64 tiny64 = 1.0;
    f32 tiny32 = 1.0;
    for (i64 i = 0; i < 1074; i += 1) { tiny64 *= 0.5; }
    for (i64 i = 0; i < 149; i += 1) { tiny32 *= 0.5; }
    Tensor<f64, 1> near64 = linspace_f64(tiny64, 3.0 * tiny64, 3);
    Tensor<f32, 1> near32 = linspace_f32(tiny32, 3.0 * tiny32, 3);
    if (tiny64 == 0.0 || near64.flat_get(1) != 2.0 * tiny64) { return 62; }
    if (tiny32 == 0.0 || near32.flat_get(1) != 2.0 * tiny32) { return 63; }
    Tensor<f32, 2> cf = Tensor<f32, 2>.zeros({ 2, 4 });
    if (try_sugar_coords(&serial, &mut cf).is_err()) { return 57; }
    // At (row=1, col=2) in 2x4: 1*10 + 2 + 2/4 + 1/2 = 13.0
    if (cf.get({ 1, 2 }) != 13.0) { return 58; }
    if (strlen(serial.kind()) != 3) { return 59; }

    // 2. Rank-generic scale<D> across D=1, D=2 (32x32 parallel 4 threads), D=3.
    Tensor<f32, 1> s1 = Tensor<f32, 1>.new({ 4 });
    Tensor<f32, 1> d1 = Tensor<f32, 1>.new({ 4 });
    s1.set({ 2 }, 5.0);
    Result<i64, KernelError> r1 = try_scale(&cpu, &s1, &mut d1, 3.0);
    if (!r1.is_ok() || r1.unwrap() != 4 || d1.get({ 2 }) != 15.0) { return 3; }

    Tensor<f32, 2> s2 = Tensor<f32, 2>.new({ 32, 32 });
    Tensor<f32, 2> d2 = Tensor<f32, 2>.new({ 32, 32 });
    i64 row = 0;
    while (row < 32) {
        i64 col = 0;
        while (col < 32) {
            s2.set({ row, col }, (f32)(row * 32 + col));
            col = col + 1;
        }
        row = row + 1;
    }
    Result<i64, KernelError> r2 = try_scale(&par4, &s2, &mut d2, 2.0);
    if (!r2.is_ok() || r2.unwrap() != 1024) { return 4; }
    row = 0;
    while (row < 32) {
        i64 col = 0;
        while (col < 32) {
            if (d2.get({ row, col }) != (f32)((row * 32 + col) * 2)) { return 5; }
            col = col + 1;
        }
        row = row + 1;
    }

    Tensor<f32, 3> s3 = Tensor<f32, 3>.new({ 2, 3, 4 });
    Tensor<f32, 3> d3 = Tensor<f32, 3>.new({ 2, 3, 4 });
    s3.set({ 1, 2, 3 }, 7.0);
    Result<i64, KernelError> r3 = try_scale(&cpu, &s3, &mut d3, 4.0);
    if (!r3.is_ok() || r3.unwrap() != 24 || d3.get({ 1, 2, 3 }) != 28.0) { return 6; }

    // 3. Type+rank generic copy_t<T, D> on i64(1D) and f32(2D).
    Tensor<i64, 1> ci = Tensor<i64, 1>.new({ 3 });
    Tensor<i64, 1> co = Tensor<i64, 1>.new({ 3 });
    ci.set({ 1 }, 99);
    Result<i64, KernelError> rc1 = try_copy_t(&cpu, &ci, &mut co);
    if (!rc1.is_ok() || co.get({ 1 }) != 99) { return 7; }

    // 4. Multi-output kernel + shape mismatch + empty matching shapes.
    Tensor<f32, 2> lo = Tensor<f32, 2>.new({ 2, 2 });
    Tensor<f32, 2> hi = Tensor<f32, 2>.new({ 2, 2 });
    Tensor<f32, 2> src2 = Tensor<f32, 2>.new({ 2, 2 });
    src2.set({ 1, 1 }, 6.0);
    Result<i64, KernelError> rm = try_split_scale(&par4, &src2, &mut lo, &mut hi, 3.0);
    if (!rm.is_ok() || lo.get({ 1, 1 }) != 18.0 || hi.get({ 1, 1 }) != 9.0) { return 8; }

    Tensor<f32, 2> bad_hi = Tensor<f32, 2>.new({ 2, 3 });
    Result<i64, KernelError> rbad = try_split_scale(&cpu, &src2, &mut lo, &mut bad_hi, 3.0);
    if (rbad.is_ok() || attr_err_tag(rbad.unwrap_err()) != 1) { return 9; }

    Tensor<f32, 2> ez0 = Tensor<f32, 2>.new({ 0, 4 });
    Tensor<f32, 2> ez1 = Tensor<f32, 2>.new({ 0, 5 });
    Tensor<f32, 2> ez2 = Tensor<f32, 2>.new({ 0, 4 });
    Result<i64, KernelError> re_bad = try_split_scale(&cpu, &ez0, &mut ez2, &mut ez1, 2.0);
    if (re_bad.is_ok() || attr_err_tag(re_bad.unwrap_err()) != 1) { return 10; }
    Result<i64, KernelError> re_ok = try_scale(&cpu, &ez0, &mut ez2, 2.0);
    if (!re_ok.is_ok() || re_ok.unwrap() != 0) { return 11; }

    // 5. Duplicate read-only input is allowed.
    Tensor<f32, 1> dup_out = Tensor<f32, 1>.new({ 4 });
    Result<i64, KernelError> rdup = try_add_inputs(&cpu, &x, &x, &mut dup_out);
    if (!rdup.is_ok() || dup_out.get({ 2 }) != 6.0) { return 12; }

    // 6. Strict full_overwrite vs partial write on DeviceDirty tensors + NoDeviceCode on GPU.
    AttrMockGpu mg;
    mg.allocs = 0; mg.frees = 0; mg.uploads = 0; mg.downloads = 0;
    mg.memsets = 0; mg.launches = 0; mg.fail_download = false;
    mg.saw_ptx = false; mg.saw_entry = false; mg.saw_static = false;
    KernelBackend backend;
    backend.ctx = (void*)&mg;
    backend.alloc_buf = attr_mock_alloc;
    backend.free_buf = attr_mock_free;
    backend.memset_zero = attr_mock_zero;
    backend.upload = attr_mock_upload;
    backend.download = attr_mock_download;
    backend.submit = attr_mock_submit;
    backend.retain = attr_mock_noop_retain;
    backend.release = attr_mock_noop_release;
    Device gpu = Device.borrowed_backend(&backend);

    {
        // Calling a #[kernel] on a custom GPU now delivers embedded NVPTX PTX
        // and non-empty entry symbol, uploading input and eliding full-overwrite output upload!
        Tensor<f32, 1> g_in = Tensor<f32, 1>.new({ 4 });
        Tensor<f32, 1> g_out = Tensor<f32, 1>.new({ 4 });
        g_in.set({ 0 }, 2.0);
        g_out.set({ 0 }, 999.0);
        Result<i64, KernelError> r_gpu = try_scale(&gpu, &g_in, &mut g_out, 2.0);
        if (!r_gpu.is_ok() || r_gpu.unwrap() != 4) { return 13; }
        if (!mg.saw_ptx || !mg.saw_entry || !mg.saw_static) { return 14; }
        if (g_in.uploads() != 1 || g_out.uploads() != 0 || g_out.dev_zeros() != 0) { return 41; }

        // Empty module descriptor still cleanly returns KernelError.NoDeviceCode.
        KernelLaunch empty_mod;
        empty_mod.module = "";
        empty_mod.entry = "seed";
        empty_mod.args = (void*)0;
        empty_mod.args_bytes = 0;
        empty_mod.count = 4;
        empty_mod.buffers = (KernelBuffer*)0;
        empty_mod.buffer_count = 0;
        Result<i64, KernelError> r_nod = gpu.run(&empty_mod);
        if (!r_nod.is_err() || attr_err_tag(r_nod.unwrap_err()) != 3) { return 42; }
        empty_mod.module = (str)0;
        Result<i64, KernelError> r_null = gpu.run(&empty_mod);
        if (!r_null.is_err() || attr_err_tag(r_null.unwrap_err()) != 3) { return 96; }
        empty_mod.module = "ptx";
        empty_mod.entry = (str)0;
        Result<i64, KernelError> r_entry = gpu.run(&empty_mod);
        if (!r_entry.is_err() || attr_err_tag(r_entry.unwrap_err()) != 7) { return 97; }

        // Seed two tensors directly on the mock GPU so both are DeviceDirty.
        Tensor<f32, 1> dirty_full = Tensor<f32, 1>.new({ 4 });
        Tensor<f32, 1> dirty_cond = Tensor<f32, 1>.new({ 4 });
        SeedArgs sa;
        sa.dst = (f32*)0;
        sa.base_val = 10.0;
        KernelBuffer[1] sb;
        sb[0].buf = dirty_full.kernel_buf();
        sb[0].slot = (void**)&sa.dst;
        sb[0].output = true;
        sb[0].full_overwrite = true;
        KernelLaunch sj;
        sj.module = "ptx";
        sj.entry = "seed";
        sj.args = (void*)&sa;
        sj.args_bytes = @size(SeedArgs);
        sj.count = 4;
        sj.buffers = &sb[0];
        sj.buffer_count = 1;
        sj.static_module = true;
        if (gpu.run(&sj).is_err()) { return 15; }
        // `run` never lets a caller-owned module pass as static text.
        if (mg.saw_static) { return 45; }
        if (attr_state_tag(dirty_full.residency()) != 3) { return 16; }

        sb[0].buf = dirty_cond.kernel_buf();
        if (gpu.run(&sj).is_err()) { return 17; }
        if (attr_state_tag(dirty_cond.residency()) != 3) { return 18; }

        // Running full-overwrite `scale` on CPU MUST elide the GPU download!
        Result<i64, KernelError> c1 = try_scale(&cpu, &s1, &mut dirty_full, 10.0);
        if (!c1.is_ok()) { return 19; }
        if (dirty_full.downloads() != 0 || dirty_full.get({ 2 }) != 50.0) { return 20; }

        // Running partial `cond_write` on CPU MUST download first and preserve [1..3]!
        Result<i64, KernelError> c2 = try_cond_write(&cpu, &mut dirty_cond, 77.0);
        if (!c2.is_ok()) { return 21; }
        if (dirty_cond.downloads() != 1) { return 22; }
        if (dirty_cond.get({ 0 }) != 77.0 || dirty_cond.get({ 1 }) != 20.0 || dirty_cond.get({ 3 }) != 40.0) {
            return 23;
        }

        // `kernel.full-overwrite` (D31): exhaustive if/else, early return after
        // write, and exhaustive match elide GPU downloads; partial match downloads.
        Tensor<f32, 1> dirty_br = Tensor<f32, 1>.new({ 4 });
        sb[0].buf = dirty_br.kernel_buf();
        if (gpu.run(&sj).is_err()) { return 46; }
        if (try_branch_full_write(&cpu, &mut dirty_br).is_err()) { return 47; }
        if (dirty_br.downloads() != 0 || dirty_br.get({ 0 }) != 1.0 || dirty_br.get({ 3 }) != 2.0) { return 48; }

        Tensor<f32, 1> dirty_er = Tensor<f32, 1>.new({ 4 });
        sb[0].buf = dirty_er.kernel_buf();
        if (gpu.run(&sj).is_err()) { return 49; }
        if (try_early_ret_after_write(&cpu, &mut dirty_er).is_err()) { return 50; }
        if (dirty_er.downloads() != 0 || dirty_er.get({ 0 }) != 3.0 || dirty_er.get({ 2 }) != 4.0) { return 51; }

        Tensor<f32, 1> dirty_mf = Tensor<f32, 1>.new({ 4 });
        sb[0].buf = dirty_mf.kernel_buf();
        if (gpu.run(&sj).is_err()) { return 52; }
        if (try_match_full_write(&cpu, &mut dirty_mf).is_err()) { return 53; }
        if (dirty_mf.downloads() != 0 || dirty_mf.get({ 0 }) != 5.0 || dirty_mf.get({ 1 }) != 6.0) { return 54; }

        Tensor<f32, 1> dirty_mp = Tensor<f32, 1>.new({ 4 });
        sb[0].buf = dirty_mp.kernel_buf();
        if (gpu.run(&sj).is_err()) { return 55; }
        if (try_match_partial_write(&cpu, &mut dirty_mp).is_err()) { return 56; }
        if (dirty_mp.downloads() != 1 || dirty_mp.get({ 0 }) != 7.0 || dirty_mp.get({ 1 }) != 20.0) { return 57; }

        // Finding 3: nested returning match inside array initializer MUST NOT be full_overwrite!
        Tensor<f32, 1> dirty_nested = Tensor<f32, 1>.new({ 4 });
        sb[0].buf = dirty_nested.kernel_buf();
        if (gpu.run(&sj).is_err()) { return 25; }
        Result<i64, KernelError> c3 = try_nested_early_ret(&cpu, &mut dirty_nested, 90.0);
        if (!c3.is_ok()) { return 26; }
        if (dirty_nested.downloads() != 1) { return 27; }
        if (dirty_nested.get({ 0 }) != 91.0 || dirty_nested.get({ 1 }) != 20.0 || dirty_nested.get({ 3 }) != 40.0) {
            return 28;
        }

        // Finding 4: full-overwrite output listed before input MUST stay DeviceDirty
        // with intact GPU data if input download fails!
        Tensor<f32, 1> ov_dst = Tensor<f32, 1>.new({ 4 });
        Tensor<f32, 1> bad_src = Tensor<f32, 1>.new({ 4 });
        sa.base_val = 100.0;
        sb[0].buf = ov_dst.kernel_buf();
        if (gpu.run(&sj).is_err()) { return 29; }
        sa.base_val = 1.0;
        sb[0].buf = bad_src.kernel_buf();
        if (gpu.run(&sj).is_err()) { return 30; }
        mg.fail_download = true;
        Result<i64, KernelError> c4 = try_ov_first(&cpu, &mut ov_dst, &bad_src);
        if (!c4.is_err() || attr_err_tag(c4.unwrap_err()) != 7) { return 31; }
        mg.fail_download = false;
        if (attr_state_tag(ov_dst.residency()) != 3) { return 32; }
        if (ov_dst.get({ 0 }) != 100.0 || ov_dst.get({ 2 }) != 120.0) { return 33; }

        // Zero-length generated dispatch on GPU: zero backend callbacks for both
        // matching empty shapes and mismatched empty shapes.
        i64 pre_allocs = mg.allocs;
        i64 pre_launches = mg.launches;
        Result<i64, KernelError> g_ez_ok = try_scale(&gpu, &ez0, &mut ez2, 2.0);
        if (!g_ez_ok.is_ok() || g_ez_ok.unwrap() != 0) { return 34; }
        Result<i64, KernelError> g_ez_bad = try_split_scale(&gpu, &ez0, &mut ez2, &mut ez1, 2.0);
        if (!g_ez_bad.is_err() || attr_err_tag(g_ez_bad.unwrap_err()) != 1) { return 35; }
        if (mg.allocs != pre_allocs || mg.launches != pre_launches) { return 36; }
    }
    if (mg.allocs != mg.frees) { return 24; }

    // 7. Finding 8: user parameter names `__grid`, `__args`, `__count`, `__dev` compile & run.
    Tensor<f32, 1> col_out = Tensor<f32, 1>.new({ 4 });
    Result<i64, KernelError> rcol = try_param_collision(&cpu, &x, &mut col_out, 5.0, 2.0);
    if (!rcol.is_ok() || col_out.get({ 2 }) != 10.0) { return 37; }

    // 8. Uneven grid (103 invocations across 4 workers): every element visited exactly once.
    Tensor<i64, 1> hits = Tensor<i64, 1>.new({ 103 });
    Result<i64, KernelError> r103 = try_bump_once(&par4, &mut hits);
    if (!r103.is_ok() || r103.unwrap() != 103) { return 38; }
    for (i64 i = 0; i < 103; i += 1) {
        if (hits.get({ i }) != 1) { return 39; }
    }

    return 0;
}
"#;
    let run = project.build_and_run(source, &["--leak-check"], &[]);
    assert_success(&run, "attr e2e");
}

#[test]
fn kernel_attribute_imported_generic_from_compiled_module() {
    let project = KernelProject::new("attr-mod");
    project.write(
        "klib.ag",
        r#"
import std.kernel;

#[kernel]
void mod_scale<const i64 D>(Kernel<D> k, Input<f32, D> src, Output<f32, D> dst, f32 gain) {
    dst.set(k, src.get(k.position) * gain);
}

#[kernel]
void mod_inc1d(Kernel<1> k, Output<f32, 1> dst, f32 delta) {
    dst.set(k, dst.get(k) + delta);
}

#[kernel]
T mod_axpy<T{Copy}, const i64 D>(Kernel<D> k, T a, Input<T, D> x, Input<T, D> y) {
    return a * x[k] + y[k];
}

#[kernel]
f32 mod_square(Kernel<1> k, Input<f32, 1> x) {
    return x[k] * x[k];
}

#[kernel]
T mod_scale1d<T{Copy}>(Kernel<1> k, Input<T, 1> src, T gain) {
    return src[k] * gain;
}

#[kernel]
void mod_fill1d<T{Copy}>(Kernel<1> k, Output<T, 1> dst, T value) {
    dst[k] = value;
}

#[kernel]
void mod_tag1d<T{Copy}>(Kernel<1> k, Output<i32, 1> dst, T _tag) {
    dst[k] = 9;
}

T first_elem<T{Copy}>(&Tensor<T, 1> x) {
    return x[0];
}
"#,
    );
    project.write(
        "main.ag",
        r#"
import std.kernel;
import klib;

i32 main() {
    Device dev = Device.cpu_threads(2);
    Tensor<f32, 2> src = Tensor<f32, 2>.new({ 3, 4 });
    Tensor<f32, 2> dst = Tensor<f32, 2>.new({ 3, 4 });
    src.set({ 2, 3 }, 5.0);
    Result<i64, KernelError> r1 = try_mod_scale(&dev, &src, &mut dst, 4.0);
    if (!r1.is_ok() || r1.unwrap() != 12 || dst.get({ 2, 3 }) != 20.0) { return 1; }

    Tensor<f32, 1> v = Tensor<f32, 1>.new({ 4 });
    v.set({ 1 }, 10.0);
    Result<i64, KernelError> r2 = try_mod_inc1d(&dev, &mut v, 2.5);
    if (!r2.is_ok() || v.get({ 1 }) != 12.5) { return 2; }

    mod_scale(&dev, &src, &mut dst, 2.0);
    if (dst.get({ 2, 3 }) != 10.0) { return 3; }
    mod_inc1d(&dev, &mut v, 0.5);
    Tensor<f32, 1> squared = mod_square(&dev, &v);
    if (squared.get({ 1 }) != 169.0) { return 4; }
    if (try_mod_square(&dev, &v).unwrap().get({ 1 }) != 169.0) { return 5; }
    Tensor<f32, 2> sum = mod_axpy(&dev, 3.0, &src, &dst);
    if (sum.get({ 2, 3 }) != 25.0) { return 6; }
    let again = mod_square(&dev, &mod_square(&dev, &v));
    if (again[{ 1 }] != 28561.0) { return 7; }

    // `kernel.generic` (D27): type-only generic kernels and generic helpers over fixed-rank tensors.
    let f_scaled = mod_scale1d(&dev, &v, 2.0);
    if (f_scaled[1] != 26.0) { return 8; }
    let i_in = Tensor<i64, 1>.full({ 4 }, 7);
    let i_scaled = mod_scale1d<i64>(&dev, &i_in, 3);
    if (first_elem(&i_scaled) != 21) { return 9; }
    let filled = Tensor<i64, 1>.zeros({ 4 });
    mod_fill1d(&dev, &mut filled, 42);
    if (filled[3] != 42) { return 10; }
    let tagged = Tensor<i32, 1>.zeros({ 4 });
    mod_tag1d(&dev, &mut tagged, 1.5);
    if (tagged[2] != 9) { return 11; }
    return 0;
}
"#,
    );
    // Build with module cache enabled so `klib` is compiled as a separate unit
    // and `main` imports `mod_scale` from its `.agm` template.
    let build = project.agc(&["build", "main.ag", "--cache-dir", "cache", "--no-progress", "-o", "app"]);
    assert_success(&build, "cached module build failed");
    let run = project.run(&[]);
    assert_success(&run, "imported module kernel failed");

    // Finding 9 regression: a public generic `#[kernel]` calling a private
    // const-generic helper must be rejected by cached-module private-use checking.
    let priv_proj = KernelProject::new("attr-mod-priv");
    priv_proj.write(
        "kpriv.ag",
        r#"
import std.kernel;

private i64 secret_rank<const i64 D>() {
    return D;
}

#[kernel]
void leaky_kernel<const i64 D>(Kernel<D> k, Output<f32, D> dst) {
    dst.set(k, (f32)secret_rank<D>());
}

#[kernel]
f32 leaky_value<const i64 D>(Kernel<D> k, Input<f32, D> src) {
    return src[k] + (f32)secret_rank<D>();
}
"#,
    );
    priv_proj.write(
        "main.ag",
        r#"
import std.kernel;
import kpriv;

i32 main() {
    Device dev = Device.cpu_serial();
    Tensor<f32, 1> dst = Tensor<f32, 1>.new({ 2 });
    Result<i64, KernelError> r = try_leaky_kernel(&dev, &mut dst);
    return r.is_ok() ? 0 : 1;
}
"#,
    );
    let priv_build = priv_proj.agc(&["build", "main.ag", "--cache-dir", "cache", "--no-progress", "-o", "app"]);
    let priv_stderr = text(&priv_build.stderr);
    assert!(
        !priv_build.status.success() && priv_stderr.matches("uses private template 'secret_rank'").count() == 2,
        "expected private dependency rejection for public generic #[kernel], got status={:?}\n{priv_stderr}",
        priv_build.status
    );
}

#[test]
fn kernel_attribute_rejects_invalid_definitions() {
    let project = KernelProject::new("attr-fail");
    for (decl, expected) in [
        (
            "#[kernel(1)]\nvoid bad(Kernel<1> k, Output<f32, 1> o) { o.set(k, 1.0); }",
            "takes no arguments",
        ),
        (
            "#[kernel]\nstruct Bad { i64 x; }",
            "only be applied to top-level functions",
        ),
        (
            "#[kernel]\ni32 bad(Kernel<1> k, Output<f32, 1> o) { o.set(k, 1.0); return 0; }",
            "either returns its element or writes to Output<T, D> parameters",
        ),
        (
            "#[kernel]\nvoid bad(Output<f32, 1> o) { }",
            "first parameter must be Kernel<D>",
        ),
        (
            "#[kernel]\nvoid bad(Kernel<1> k, Input<f32, 1> x) { }",
            "must return its element",
        ),
        (
            "#[kernel]\nf32 bad(Kernel<2> k, Input<f32, 1> x) { return x.get({ 0 }); }",
            "takes its grid from an Input<T, D> of rank D",
        ),
        (
            "#[kernel]\nTensor<f32, 1> bad(Kernel<1> k, Input<f32, 1> x) { return Tensor<f32, 1>.zeros({ 1 }); }",
            "returns one element",
        ),
        (
            "#[kernel]\nvoid bad(Kernel<1> k, Tensor<f32, 1> x, Output<f32, 1> o) { o[k] = x[k]; }",
            "take Input<T, D> to read a tensor",
        ),
        (
            "#[kernel]\nvoid bad(Kernel<2> k, Output<f32, 1> o) { }",
            "Output rank must match Kernel<D>",
        ),
        (
            "#[kernel]\nvoid bad(Kernel<1> k, Output<f32, 1> o, i32* p) { o.set(k, 1.0); }",
            "cannot be pointers, references, slices, or functions",
        ),
        (
            "#[kernel]\nvoid bad(Kernel<1> k, Output<f32, 1> o, &i32 p) { o.set(k, 1.0); }",
            "cannot be pointers, references, slices, or functions",
        ),
        (
            "#[kernel]\nvoid bad(Kernel<1> k, Output<f32, 1> o) { k = Kernel<1>.grid({ 1 }).at(0); o.set(k, 1.0); }",
            "cannot be modified",
        ),
        (
            "#[kernel]\nvoid bad(Kernel<1> k, Output<f32, 1> o) { k.position[0] = 0; o.set(k, 1.0); }",
            "cannot be modified",
        ),
        (
            "#[kernel]\nvoid bad(Kernel<1> k, Output<f32, 1> o) { __agk_own_k.position[0] = 0; o[k] = 1.0; }",
            "__agk_own_k",
        ),
        (
            "#[kernel]\nvoid bad(Kernel<1> k, Output<f32, 1> o) { __agk_own_o.shape[0] = 0; o[k] = 1.0; }",
            "__agk_own_o",
        ),
        (
            "#[kernel]\nvoid bad(Kernel<1> k, Input<f32, 1> x, Output<f32, 1> o) { f32* p = x.data; o.set(k, p[0]); }",
            "cannot access raw '.data'",
        ),
        (
            "#[kernel]\nvoid bad(Kernel<1> k, Output<f32, 1> o) { o.set(Kernel<1>.grid({ 1 }).at(0), 1.0); }",
            "must write through invocation parameter",
        ),
        (
            "void helper(Output<f32, 1> o) {}\n#[kernel]\nvoid bad(Kernel<1> k, Output<f32, 1> o) { helper(o); }",
            "can only be used with",
        ),
        (
            "#[kernel]\nvoid bad(Kernel<1> k, Output<f32, 1> o) { Output<f32, 1> o2 = o; o2.set(k, 1.0); }",
            "can only be used with",
        ),
        (
            "void helper(Input<f32, 1> x) {}\n#[kernel]\nvoid bad(Kernel<1> k, Input<f32, 1> x, Output<f32, 1> o) { helper(x); o.set(k, 1.0); }",
            "can only be used with",
        ),
        (
            "#[kernel]\nvoid bad(Kernel<1> k, Output<f32, 1> o) { Kernel<1> k = Kernel<1>.grid({ 1 }).at(0); o.set(k, 1.0); }",
            "cannot shadow kernel invocation or view parameter",
        ),
        (
            "#[kernel]\nvoid bad(Kernel<1> k, Output<f32, 1> o) { o.shape[0] = 99; o.set(k, 1.0); }",
            "cannot be modified",
        ),
        (
            "import std.string;\n#[kernel]\nvoid bad(Kernel<1> k, Output<f32, 1> o, String s) { o.set(k, 1.0); }",
            "is not Copy",
        ),
        // Finding 1: raw address-taking of protected roots (`&k.position[0]`, `&o.shape[0]`).
        (
            "#[kernel]\nvoid bad(Kernel<1> k, Output<f32, 1> o) { i64* p = &k.position[0]; p[0] = 0; o.set(k, 1.0); }",
            "cannot take address of or borrow parameter 'k'",
        ),
        (
            "#[kernel]\nvoid bad(Kernel<1> k, Output<f32, 1> o) { i64* p = &o.shape[0]; p[0] = 99; o.set(k, 1.0); }",
            "cannot take address of or borrow parameter 'o'",
        ),
        // Finding 2: lambdas inside #[kernel] bodies (shadowing / view capture).
        (
            "#[kernel]\nvoid bad(Kernel<1> k, Output<f32, 1> o) { let w = (Kernel<1> k) => { o.set(k, 1.0); }; w(Kernel<1>.grid({ 1 }).at(0)); }",
            "bodies cannot contain lambdas",
        ),
        // Finding 7: pointer-bearing structs and pointer elements (direct and generic).
        (
            "struct PtrBox { i64* p; }\n#[kernel]\nvoid bad(Kernel<1> k, Output<f32, 1> o, PtrBox b) { o.set(k, 1.0); }",
            "raw pointer types cannot be passed as kernel elements or uniforms",
        ),
        (
            "#[kernel]\nvoid bad(Kernel<1> k, Input<i64*, 1> x, Output<f32, 1> o) { o.set(k, 1.0); }",
            "raw pointer types cannot be passed as kernel elements or uniforms",
        ),
        (
            "struct PtrBox { i64* p; }\n#[kernel]\nvoid bad<T{Copy}, const i64 D>(Kernel<D> k, Input<T, D> x, Output<f32, D> o) { o.set(k, 1.0); }\nvoid trigger() { Device d = Device.cpu(); Tensor<PtrBox, 1> a = Tensor<PtrBox, 1>.new({ 1 }); Tensor<f32, 1> b = Tensor<f32, 1>.new({ 1 }); bad(&d, &a, &mut b); }",
            "raw pointer types cannot be passed as kernel elements or uniforms",
        ),
        // Finding 8: reserved `__agk_` parameter prefix.
        (
            "#[kernel]\nvoid bad(Kernel<1> k, Output<f32, 1> __agk_x) { __agk_x.set(k, 1.0); }",
            "reserved by the compiler",
        ),
        // `kernel.internal-macros`: `@kernel_entry` and `@kernel_module` are compiler-internal.
        (
            "void dummy(i64 x) {}\nstr bad_entry() { return @kernel_entry(dummy(1)); }",
            "compiler-internal",
        ),
        (
            "str bad_mod() { return @kernel_module(); }",
            "compiler-internal",
        ),
        // Re-check blocker 1: slice escape and projection method calls on protected roots.
        (
            "#[kernel]\nvoid bad(Kernel<1> k, Output<f32, 1> o) { Slice<i64> pos = k.position[:]; pos.data[0] = 0; o.set(k, 1.0); }",
            "cannot slice protected parameter 'k'",
        ),
        (
            "#[kernel]\nvoid bad(Kernel<1> k, Output<f32, 1> o) { Slice<i64> sh = o.shape[:]; sh.data[0] = 99; o.set(k, 1.0); }",
            "cannot slice protected parameter 'o'",
        ),
        (
            "import std.slice;\n#[kernel]\nvoid bad(Kernel<1> k, Output<f32, 1> o) { Slice<i64> pos = k.position.as_slice(); pos.data[0] = 0; o.set(k, 1.0); }",
            "cannot call method '.as_slice' on projection of parameter 'k'",
        ),
        // Re-check blocker 2: uniform struct named `Input__const_*` must NOT be mistaken for a view.
        (
            "struct Input__const_Fake { i64* data; }\n#[kernel]\nvoid bad(Kernel<1> k, Output<f32, 1> o, Input__const_Fake u) { o.set(k, 1.0); }",
            "raw pointer types cannot be passed as kernel elements or uniforms",
        ),
        // Final sign-off blocker: user-defined mutable method on `Kernel<D>` parameter `k`.
        (
            "impl<const i64 D> Kernel<D> { void redirect(&mut self) { self.position[0] = 0; } }\n#[kernel]\nvoid bad(Kernel<1> k, Output<f32, 1> o) { k.redirect(); o.set(k, 1.0); }",
            "unsupported method '.redirect' on invocation parameter 'k'",
        ),
        // Device is move-only (implements Drop) and cannot be used after move.
        (
            "void bad() { Device a = Device.cpu(); Device b = move a; Device c = move a; }",
            "moved",
        ),
        // Index sugar safety checks: read-only Input, non-k Output write, address-of element, postfix++.
        (
            "#[kernel]\nvoid bad(Kernel<1> k, Input<f32, 1> x, Output<f32, 1> o) { x[k] = 1.0; o[k] = 1.0; }",
            "cannot write to read-only Input parameter 'x'",
        ),
        (
            "#[kernel]\nvoid bad(Kernel<1> k, Input<f32, 1> x, Output<f32, 1> o) { x[k] += 1.0; o[k] = 1.0; }",
            "cannot write to read-only Input parameter 'x'",
        ),
        (
            "#[kernel]\nvoid bad(Kernel<1> k, Output<f32, 1> o) { o[Kernel<1>.grid({ 1 }).at(0)] = 1.0; }",
            "must write through invocation parameter 'k'",
        ),
        (
            "#[kernel]\nvoid bad(Kernel<1> k, Output<f32, 1> o) { f32* p = &o[k]; o[k] = *p; }",
            "cannot take address of or borrow parameter 'o'",
        ),
        (
            "#[kernel]\nvoid bad(Kernel<1> k, Input<f32, 1> x, Output<f32, 1> o) { f32* p = &x[k]; o[k] = *p; }",
            "cannot take address of or borrow parameter 'x'",
        ),
        (
            "#[kernel]\nvoid bad(Kernel<1> k, Output<f32, 1> o) { o[k]++; }",
            "cannot be modified",
        ),
        (
            "#[kernel]\nf32 bad(Kernel<1> k, Input<f32, 1> x) { if (x[k] > 0.0) { return 1.0; } }",
            "function `bad` may exit without returning a value",
        ),
        (
            "#[kernel]\nf32 bad(Kernel<1> k, Input<f32, 1> x) { return x[k]; }\n#[kernel]\nf32 bad(Kernel<2> k, Input<f32, 2> x) { return x[k]; }",
            "'bad' is already defined; kernels cannot be overloaded",
        ),
        (
            "i32 bad(i32 x) { return x; }\n#[kernel]\nf32 bad(Kernel<1> k, Input<f32, 1> x) { return x[k]; }",
            "conflicts with another function named 'bad'",
        ),
        (
            "i32 try_bad(i32 x) { return x; }\n#[kernel]\nf32 bad(Kernel<1> k, Input<f32, 1> x) { return x[k]; }",
            "generates 'try_bad', which conflicts with existing function 'try_bad'",
        ),
        (
            "#[kernel]\nf32 bad(Kernel<1> k, Input<f32, 1> x) { return x[k]; }\n#[kernel]\nf32 try_bad(Kernel<1> k, Input<f32, 1> x) { return x[k]; }",
            "conflicts with 'try_bad' generated for #[kernel] 'bad'",
        ),
        (
            "#[kernel]\nf32 try_bad(Kernel<1> k, Input<f32, 1> x) { return x[k]; }\n#[kernel]\nf32 bad(Kernel<1> k, Input<f32, 1> x) { return x[k]; }",
            "generates 'try_bad', which conflicts with #[kernel] 'try_bad'",
        ),
        (
            "struct Kernel<const i64 D> { i64 x; }\n#[kernel]\nf32 bad(Kernel<1> k, Input<f32, 1> x) { return x[k]; }",
            "cannot use local type 'Kernel' in place of std.kernel.Kernel",
        ),
        (
            "struct Input<T, const i64 D> { T x; }\n#[kernel]\nf32 bad(Kernel<1> k, Input<f32, 1> x) { return x[k]; }",
            "cannot use local type 'Input' in place of std.kernel.Input",
        ),
    ] {
        let source = format!("import std.kernel;\n{decl}\ni32 main() {{ return 0; }}\n");
        project.rejects(&source, expected, decl);
    }
}

const PTX_DUMP_BACKEND: &str = r#"
Result<i64, KernelError> ptx_alloc(void* _ctx, i64 _bytes) { return Result<i64, KernelError>.Ok((i64)1); }
void ptx_free(void* _ctx, i64 _ptr) {}
Result<i64, KernelError> ptx_zero(void* _ctx, i64 _ptr, i64 _bytes) { return Result<i64, KernelError>.Ok((i64)0); }
Result<i64, KernelError> ptx_htod(void* _ctx, i64 _ptr, const void* _src, i64 _bytes) { return Result<i64, KernelError>.Ok((i64)0); }
Result<i64, KernelError> ptx_dtoh(void* _ctx, void* _dst, i64 _ptr, i64 _bytes) { return Result<i64, KernelError>.Ok((i64)0); }
Result<i64, KernelError> ptx_submit(void* _ctx, KernelLaunch* job) { println(job.module); return Result<i64, KernelError>.Ok(job.count); }
void ptx_noop(void* _ctx) {}
KernelBackend ptx_backend() {
    KernelBackend b;
    b.ctx = (void*)0; b.alloc_buf = ptx_alloc; b.free_buf = ptx_free;
    b.memset_zero = ptx_zero; b.upload = ptx_htod; b.download = ptx_dtoh;
    b.submit = ptx_submit; b.retain = ptx_noop; b.release = ptx_noop;
    return b;
}
"#;

#[test]
fn nvptx_codegen_emits_valid_ptx_and_rejects_host_ops() {
    // 1. Positive PTX check: 1D/2D/3D kernels, pure libm math, nested 16-byte
    //    aligned i128 uniform, and no unresolved `.extern .func`.
    let project = KernelProject::new("nvptx-ptx");
    let source = format!(r#"
import std.kernel;
import std.math;
import std.io;
import std.result;
{PTX_DUMP_BACKEND}
struct AlignedUniform {{
    i128 wide;
    f32 scale;
}}

#[kernel]
void math_k<const i64 D>(
    Kernel<D> k,
    Input<f32, D> src,
    Output<f32, D> dst,
    AlignedUniform u
) {{
    f32 v = sqrtf(fabsf(src.get(k.position))) * u.scale + (f32)(i64)u.wide;
    dst.set(k, floorf(v));
}}

// Opus #2 regression: ternary signum folds to `llvm.scmp.*` under O2 and must
// pass post-opt NVPTX validation without unresolved `.extern .func`.
#[kernel]
void signum_k(Kernel<1> k, Input<i64, 1> src, Output<i64, 1> dst) {{
    i64 x = src.get(k.position);
    i64 s = x > 0 ? 1 : (x < 0 ? -1 : 0);
    dst.set(k, s);
}}

i32 main() {{
    Device cpu = Device.cpu_serial();
    Tensor<f32, 2> s = Tensor<f32, 2>.new({{ 2, 2 }});
    Tensor<f32, 2> d = Tensor<f32, 2>.new({{ 2, 2 }});
    AlignedUniform u;
    u.wide = (i128)3;
    u.scale = 2.0;
    s.set({{ 1, 1 }}, -9.0);
    Result<i64, KernelError> r = try_math_k(&cpu, &s, &mut d, u);
    if (!r.is_ok() || d.get({{ 1, 1 }}) != 9.0) {{ return 1; }}
    Tensor<i64, 1> si = Tensor<i64, 1>.new({{ 3 }});
    Tensor<i64, 1> so = Tensor<i64, 1>.new({{ 3 }});
    si.set({{ 0 }}, -5); si.set({{ 1 }}, 0); si.set({{ 2 }}, 7);
    if (try_signum_k(&cpu, &si, &mut so).is_err()) {{ return 2; }}
    if (so.get({{ 0 }}) != -1 || so.get({{ 1 }}) != 0 || so.get({{ 2 }}) != 1) {{ return 3; }}
    // Regression: f32 ternary/match arms mixed with unsuffixed float literal (f64).
    f32 tf1 = true ? sqrtf(16.0) : 0.0;
    f32 tf2 = false ? 0.0 : sqrtf(16.0);
    f32 mf1 = match 1 {{ 0 : 0.0, _ : sqrtf(16.0) }};
    if (tf1 != 4.0 || tf2 != 4.0 || mf1 != 4.0) {{ return 4; }}
    KernelBackend pb = ptx_backend();
    Device pdev = Device.borrowed_backend(&pb);
    if (try_math_k(&pdev, &s, &mut d, u).is_err()) {{ return 5; }}
    return 0;
}}
"#);
    let run = project.build_and_run(&source, &["-g"], &[]);
    assert_success(&run, "nvptx ptx build/run failed");
    let ptx = text(&run.stdout);
    assert!(ptx.contains(".version "), "missing .version in PTX:\n{ptx}");
    assert!(
        ptx.contains(".target sm_75"),
        "missing .target sm_75 in PTX:\n{ptx}"
    );
    assert!(
        ptx.contains(".address_size 64"),
        "missing .address_size 64 in PTX:\n{ptx}"
    );
    assert!(
        ptx.contains(".visible .entry __kernel_entry_math_k"),
        "missing .visible .entry for math_k in PTX:\n{ptx}"
    );
    assert!(
        ptx.contains(".param .align 16 .b8 "),
        "expected 16-byte aligned byval parameter for i128 uniform in PTX:\n{ptx}"
    );
    assert!(
        !ptx.contains(".extern .func"),
        "unexpected .extern .func in PTX:\n{ptx}"
    );

    // 2. Compile-fail checks: NVPTX rejects mutable globals, unsupported extern
    //    calls, inline host asm, and oversized (>4096B) parameter packs.
    let fail_proj = KernelProject::new("nvptx-fail");
    for (decl, expected) in [
        (
            "i64 g_mut = 0;\n#[kernel]\nvoid bad(Kernel<1> k, Output<f32, 1> o) { g_mut = 1; o.set(k, 1.0); }",
            "mutable global",
        ),
        (
            "extern \"C\" { i32 host_only_fn(i32 x); }\n#[kernel]\nvoid bad(Kernel<1> k, Output<f32, 1> o) { o.set(k, (f32)host_only_fn(1)); }",
            "unsupported host or external function",
        ),
        (
            "struct Huge { i64[600] data; }\n#[kernel]\nvoid bad(Kernel<1> k, Output<f32, 1> o, Huge h) { o.set(k, (f32)h.data[0]); }",
            "exceeds the 4096-byte CUDA parameter limit",
        ),
        (
            "i64 host_asm() { asm(\"nop\"); return 7; }\n#[kernel]\nvoid bad(Kernel<1> k, Output<f32, 1> o) { o.set(k, (f32)host_asm()); }",
            "host inline assembly unsupported on GPU",
        ),
        (
            "extern \"C\" { i32 sqrtf(i32 x); }\n#[kernel]\nvoid bad(Kernel<1> k, Output<f32, 1> o) { o.set(k, (f32)sqrtf(4)); }",
            "unsupported host or external function",
        ),
    ] {
        let src = format!("import std.kernel;\n{decl}\ni32 main() {{ return 0; }}\n");
        fail_proj.rejects(&src, expected, decl);
    }

    // 3. User-defined `sqrtf` must NOT be hijacked into `llvm.sqrt.f32`.
    let user_sym_proj = KernelProject::new("nvptx-user-sym");
    let user_sym_src = format!(r#"
import std.kernel;
import std.io;
import std.result;
{PTX_DUMP_BACKEND}
f32 sqrtf(f32 x) {{
    return x + 100.0;
}}

#[kernel]
void custom_sqrt(Kernel<1> k, Input<f32, 1> src, Output<f32, 1> dst) {{
    dst.set(k, sqrtf(src.get(k.position)));
}}

i32 main() {{
    Device cpu = Device.cpu_serial();
    Tensor<f32, 1> s = Tensor<f32, 1>.new({{ 2 }});
    Tensor<f32, 1> d = Tensor<f32, 1>.new({{ 2 }});
    s.set({{ 0 }}, 9.0);
    if (try_custom_sqrt(&cpu, &s, &mut d).is_err()) {{ return 1; }}
    if (d.get({{ 0 }}) != 109.0) {{ return 2; }}
    KernelBackend pb = ptx_backend();
    Device pdev = Device.borrowed_backend(&pb);
    if (try_custom_sqrt(&pdev, &s, &mut d).is_err()) {{ return 3; }}
    return 0;
}}
"#);
    let user_run = user_sym_proj.build_and_run(&user_sym_src, &[], &[]);
    assert_success(&user_run, "user-defined sqrtf build/run failed");
    let user_ptx = text(&user_run.stdout);
    assert!(
        !user_ptx.contains("sqrt.rn.f32") && !user_ptx.contains("sqrt.approx.f32"),
        "user-defined sqrtf was unexpectedly rewritten to hardware sqrt:\n{user_ptx}"
    );
}

// CUDA isolation must preserve libc ownership even on hosts without a GPU.
#[cfg(all(target_os = "linux", target_env = "gnu"))]
#[test]
fn cuda_loading_preserves_libc_allocation_ownership() {
    let project = KernelProject::new("libc-allocator");
    let source = r#"
import std.kernel.cuda;
import std.mem.alloc;
#[link("c")]
extern "C" { i8* strdup(str s); }
i32 main() {
    i8* first = strdup("before");
    i64 count = CudaDevice.count();
    for (i64 i = 0; i < 20; i += 1) {
        if (CudaDevice.count() != count) { return 1; }
    }
    free(first);
    free(strdup("after"));
    return 0;
}
"#;
    let run = project.build_and_run(source, &["--leak-check"], &[]);
    assert!(run.status.success(), "{run:?}");
}

#[test]
fn std_kernel_cuda_end_to_end_on_gpu() {
    // 1. Main GPU suite: links cleanly on CPU-only hosts too; when a CUDA GPU
    //    is present (e.g. RTX 4050), runs full MinCopy, 2D/3D/uneven grids,
    //    16-byte aligned i128 uniform, multi-output, PTX caching, wrong-thread
    //    rejection, foreign-thread tensor drop, tensor-outlives-device, and
    //    concurrent multi-handle tests.
    let project = KernelProject::new("cuda-e2e");
    let source = r#"
import std.atomic;
import std.kernel;
import std.kernel.cuda;
import std.math;
import std.thread;

struct WideParam {
    i128 bias;
    f32 scale;
}

struct AlignedElem {
    i128 tag;
    f32 val;
}

#[kernel]
void map_aligned(Kernel<1> k, Input<AlignedElem, 1> src, Output<AlignedElem, 1> dst) {
    AlignedElem e = src.get(k.position);
    AlignedElem out;
    out.tag = e.tag + (i128)k.index();
    out.val = e.val * 2.0 + 1.0;
    dst.set(k, out);
}

#[kernel]
void scale<const i64 D>(Kernel<D> k, Input<f32, D> src, Output<f32, D> dst, f32 gain) {
    dst.set(k, src.get(k.position) * gain);
}

#[kernel]
void add_sqrt<const i64 D>(Kernel<D> k, Input<f32, D> src, Output<f32, D> dst, f32 bias) {
    dst.set(k, sqrtf(src.get(k.position) + bias));
}

#[kernel]
void split_wide(
    Kernel<1> k,
    Input<f32, 1> src,
    Output<f32, 1> lo,
    Output<f32, 1> hi,
    WideParam p
) {
    f32 v = src.get(k.position);
    lo.set(k, v * p.scale);
    hi.set(k, v + (f32)(i64)p.bias);
}

#[kernel]
void cond_zero(Kernel<1> k, Output<f32, 1> dst, f32 val) {
    if (k.index() == 0) {
        dst.set(k, val);
    }
}

i64 err_tag(KernelError e) {
    return match e {
        ShapeMismatch : 1,
        InvalidSize(msg) : 2,
        NoDeviceCode : 3,
        WrongThread : 4,
        AliasedBuffer : 5,
        Poisoned : 6,
        Device(msg) : 7,
    };
}

#[safe]
struct WrongThreadArg {
    Device* dev;
    Tensor<f32, 1>* src;
    Tensor<f32, 1>* dst;
}

i64 wrong_thread_worker(WrongThreadArg arg) {
    Result<i64, KernelError> r = try_scale<1>(&*arg.dev, &*arg.src, &mut *arg.dst, 2.0);
    if (r.is_ok()) {
        return 0;
    }
    return err_tag(r.unwrap_err());
}

i64 foreign_drop_worker(Tensor<f32, 1> tensor) {
    return tensor.len();
}

#[kernel]
void fill(Kernel<1> k, Output<f32, 1> dst, f32 val) {
    dst.set(k, val);
}

// One allocate, launch, download, verify and free cycle plus device queries.
// `seed` differs per thread and iteration so crossed results are detected.
// Stores the f32 with bits 0x3F800000 through the pointer in the argument block.
const str CONST_PTX = ".version 7.0\n.target sm_50\n.address_size 64\n.visible .entry put(.param .align 8 .b8 args[8], .param .b64 count) { .reg .b64 %d; .reg .b32 %v; ld.param.b64 %d, [args]; cvta.to.global.u64 %d, %d; mov.b32 %v, 0x3F800000; st.global.b32 [%d], %v; ret; }\n";

Result<i64, KernelError> run_const_ptx(&Device dev, str module, &mut Tensor<f32, 1> out) {
    f32* slot = (f32*)0;
    KernelBuffer[1] bufs;
    bufs[0].buf = out.kernel_buf();
    bufs[0].slot = (void**)&slot;
    bufs[0].output = true;
    bufs[0].full_overwrite = true;
    KernelLaunch job;
    job.module = module;
    job.entry = "put";
    job.args = (void*)&slot;
    job.args_bytes = 8;
    job.count = 1;
    job.buffers = &bufs[0];
    job.buffer_count = 1;
    return dev.run(&job);
}

i64 drive_once(&CudaDevice gpu, i64 seed) {
    Tensor<f32, 1> src = Tensor<f32, 1>.new({ 1024 });
    Tensor<f32, 1> mid = Tensor<f32, 1>.new({ 1024 });
    Tensor<f32, 1> dst = Tensor<f32, 1>.new({ 1024 });
    for (i64 i = 0; i < 1024; i += 1) {
        src.set({ i }, (f32)(seed + i));
    }
    if (try_scale(gpu.device(), &src, &mut mid, 2.0).is_err()) { return 1; }
    if (try_scale(gpu.device(), &mid, &mut dst, 0.5).is_err()) { return 2; }
    for (i64 i = 0; i < 1024; i += 1) {
        if (mid.get({ i }) != (f32)((seed + i) * 2)) { return 3; }
        if (dst.get({ i }) != (f32)(seed + i)) { return 4; }
    }
    if (gpu.total_memory() <= 0) { return 5; }
    String name = gpu.name();
    if (name.len() == 0 || name == "unknown CUDA device") { return 6; }
    return 0;
}

i64 concurrent_worker(&AtomicI64 done) {
    defer done.set((i64)1);
    // Reopening makes open and teardown overlap the main thread's launches too.
    for (i64 round = 0; round < 4; round += 1) {
        Result<CudaDevice, KernelError> opened = CudaDevice.open(0);
        if (opened.is_err()) { return 10; }
        CudaDevice own = opened.unwrap();
        for (i64 i = 0; i < 50; i += 1) {
            i64 code = drive_once(&own, 100000 + round * 5000 + i);
            if (code != 0) { return code; }
        }
    }
    return 0;
}

i32 main() {
    // Negative and out-of-range ordinals fail cleanly regardless of GPU presence.
    Result<CudaDevice, KernelError> neg = CudaDevice.open(-1);
    if (!neg.is_err() || err_tag(neg.unwrap_err()) != 2) { return 1; }
    Result<CudaDevice, KernelError> oob = CudaDevice.open(999);
    if (!oob.is_err() || err_tag(oob.unwrap_err()) != 7) { return 2; }

    if (CudaDevice.count() < 1) {
        // CPU-only host: CudaDevice.open(0) must return KernelError.Device cleanly.
        Result<CudaDevice, KernelError> none = CudaDevice.open(0);
        if (!none.is_err() || err_tag(none.unwrap_err()) != 7) { return 3; }
        return 0;
    }

    Result<CudaDevice, KernelError> opened = CudaDevice.open(0);
    if (opened.is_err()) { return 4; }
    CudaDevice cuda = opened.unwrap();
    if (cuda.total_memory() <= 0 || cuda.name().len() == 0) { return 5; }

    Device cpu = Device.cpu_threads(4);

    // 1. 2-stage MinCopy pipeline over 64x64 = 4096 elements.
    Tensor<f32, 2> src2 = Tensor<f32, 2>.new({ 64, 64 });
    Tensor<f32, 2> mid2 = Tensor<f32, 2>.new({ 64, 64 });
    Tensor<f32, 2> dst2 = Tensor<f32, 2>.new({ 64, 64 });
    for (i64 r = 0; r < 64; r += 1) {
        for (i64 c = 0; c < 64; c += 1) {
            src2.set({ r, c }, (f32)(r * 64 + c));
        }
    }
    if (try_scale(cuda.device(), &src2, &mut mid2, 2.0).is_err()) { return 6; }
    if (try_add_sqrt(cuda.device(), &mid2, &mut dst2, 1.0).is_err()) { return 7; }
    // Repeated launch exercises content-verified PTX module cache hit.
    if (try_add_sqrt(cuda.device(), &mid2, &mut dst2, 1.0).is_err()) { return 8; }
    if (src2.uploads() != 1 || mid2.uploads() != 0 || mid2.downloads() != 0 || dst2.uploads() != 0) {
        return 9;
    }
    Tensor<f32, 2> ref_m = Tensor<f32, 2>.new({ 64, 64 });
    Tensor<f32, 2> ref_d = Tensor<f32, 2>.new({ 64, 64 });
    if (try_scale(&cpu, &src2, &mut ref_m, 2.0).is_err()) { return 10; }
    if (try_add_sqrt(&cpu, &ref_m, &mut ref_d, 1.0).is_err()) { return 11; }
    for (i64 r = 0; r < 64; r += 1) {
        for (i64 c = 0; c < 64; c += 1) {
            f32 diff = dst2.get({ r, c }) - ref_d.get({ r, c });
            if (diff < 0.0) { diff = -diff; }
            if (!(diff <= 0.0001)) { return 12; }
        }
    }
    if (dst2.downloads() != 1 || mid2.downloads() != 0) { return 13; }

    // 2. 3D grid (8x8x8 = 512) and uneven 1D grid (10003 elements across 40 blocks).
    Tensor<f32, 3> s3 = Tensor<f32, 3>.new({ 8, 8, 8 });
    Tensor<f32, 3> d3 = Tensor<f32, 3>.new({ 8, 8, 8 });
    s3.set({ 5, 6, 7 }, 11.0);
    if (try_scale(cuda.device(), &s3, &mut d3, 3.0).is_err()) { return 14; }
    if (d3.get({ 5, 6, 7 }) != 33.0 || d3.get({ 0, 0, 0 }) != 0.0) { return 15; }

    Tensor<f32, 1> s10k = Tensor<f32, 1>.new({ 10003 });
    Tensor<f32, 1> lo10k = Tensor<f32, 1>.new({ 10003 });
    Tensor<f32, 1> hi10k = Tensor<f32, 1>.new({ 10003 });
    for (i64 i = 0; i < 10003; i += 1) {
        s10k.set({ i }, (f32)(i % 97));
    }
    WideParam wp;
    wp.bias = (i128)7;
    wp.scale = 2.5;
    if (try_split_wide(cuda.device(), &s10k, &mut lo10k, &mut hi10k, wp).is_err()) { return 16; }
    for (i64 i = 0; i < 10003; i += 1) {
        f32 v = (f32)(i % 97);
        if (lo10k.get({ i }) != v * 2.5 || hi10k.get({ i }) != v + 7.0) { return 17; }
    }

    // 3. Conditional partial write preserves prefilled host elements on GPU.
    Tensor<f32, 1> part = Tensor<f32, 1>.new({ 16 });
    part.set({ 7 }, 55.0);
    if (try_cond_zero(cuda.device(), &mut part, 12.0).is_err()) { return 18; }
    if (part.uploads() != 1 || part.get({ 0 }) != 12.0 || part.get({ 7 }) != 55.0) { return 19; }

    // A hand-built launch may reuse one buffer for different modules of equal
    // length; the cache must go by content, not by address.
    String ptx = String.from_str(CONST_PTX);
    Tensor<f32, 1> one = Tensor<f32, 1>.new({ 1 });
    if (run_const_ptx(cuda.device(), ptx.to_str(), &mut one).is_err()) { return 60; }
    if (one.get({ 0 }) != 1.0) { return 61; }
    i64 bits = 0;
    while (ptx.data[bits] != (u8)'F') { bits += 1; }
    ptx.data[bits - 1] = (u8)'4';
    ptx.data[bits] = (u8)'0';
    ptx.data[bits + 1] = (u8)'0';
    if (run_const_ptx(cuda.device(), ptx.to_str(), &mut one).is_err()) { return 62; }
    if (one.get({ 0 }) != 2.0) { return 63; }

    // 4. Owned Device via `into_device()` and tensor outliving its device.
    Tensor<f32, 1> survivor = Tensor<f32, 1>.new({ 8 });
    {
        Device owned_gpu = CudaDevice.open(0).unwrap().into_device();
        Tensor<f32, 1> tmp_in = Tensor<f32, 1>.new({ 8 });
        tmp_in.set({ 4 }, 9.0);
        if (try_scale(&owned_gpu, &tmp_in, &mut survivor, 5.0).is_err()) { return 20; }
    }
    if (survivor.get({ 4 }) != 45.0) { return 21; }

    // 5. Wrong-thread launch rejected with KernelError.WrongThread AND
    //    leaves the warmed DeviceDirty output unpoisoned with original data.
    Tensor<f32, 1> wt_in = Tensor<f32, 1>.new({ 4 });
    Tensor<f32, 1> wt_out = Tensor<f32, 1>.new({ 4 });
    wt_in.set({ 0 }, 3.0);
    // Warm up on owner thread first so buffers exist before wrong-thread call.
    if (try_scale(cuda.device(), &wt_in, &mut wt_out, 2.0).is_err()) { return 22; }
    WrongThreadArg wta;
    wta.dev = (Device*)cuda.device();
    wta.src = &wt_in;
    wta.dst = &wt_out;
    Task<i64> wt_task = launch wrong_thread_worker(wta);
    i64 wt_code = wait wt_task;
    if (wt_code != 4) { return 23; }
    if (wt_out.get({ 0 }) != 6.0) { return 26; }

    // 6. Foreign-thread FINAL teardown: open a separate CudaDevice, produce one
    //    surviving tensor (caching PTX in that CudaState), drop the CudaDevice
    //    and input on the main thread, then move the sole surviving tensor to a
    //    worker thread so the worker runs final module/context teardown.
    Tensor<f32, 1> final_surv = Tensor<f32, 1>.new({ 8 });
    {
        CudaDevice isolated = CudaDevice.open(0).unwrap();
        Tensor<f32, 1> f_in = Tensor<f32, 1>.new({ 8 });
        f_in.set({ 1 }, 4.0);
        if (try_scale(isolated.device(), &f_in, &mut final_surv, 3.0).is_err()) { return 24; }
    }
    Task<i64> fd_task = launch foreign_drop_worker(move final_surv);
    if (wait fd_task != 8) { return 25; }

    // 7. Padded 16-byte-aligned aggregate tensor element round-trip on GPU.
    Tensor<AlignedElem, 1> a_in = Tensor<AlignedElem, 1>.new({ 8 });
    Tensor<AlignedElem, 1> a_out = Tensor<AlignedElem, 1>.new({ 8 });
    if (a_in.bytes() != 8 * @size(AlignedElem) || s3.bytes() != 512 * @size(f32)) { return 29; }
    if (a_in.kernel_buf().align != @align(AlignedElem) || a_in.kernel_buf().align != 16) { return 30; }
    for (i64 i = 0; i < 8; i += 1) {
        AlignedElem e;
        e.tag = (i128)(1000 + i * 10);
        e.val = (f32)i;
        a_in.set({ i }, e);
    }
    if (try_map_aligned(cuda.device(), &a_in, &mut a_out).is_err()) { return 27; }
    for (i64 i = 0; i < 8; i += 1) {
        AlignedElem got = a_out.get({ i });
        if (got.tag != (i128)(1000 + i * 11) || got.val != (f32)i * 2.0 + 1.0) { return 28; }
    }

    // 8. Two threads drive their own CudaDevice handles concurrently. The main
    //    thread keeps launching for the worker's whole lifetime.
    AtomicI64 worker_done = AtomicI64.new((i64)0);
    i64 main_code = 0;
    Task<i64> cc_task = launch concurrent_worker(&worker_done);
    for (i64 i = 0; main_code == 0 && (i < 50 || worker_done.get() == 0); i += 1) {
        main_code = drive_once(&cuda, i % 5000);
    }
    i64 worker_code = wait cc_task;
    if (worker_code != 0) { return (i32)(40 + worker_code); }
    if (main_code != 0) { return (i32)(60 + main_code); }

    // 9. Live foreign-thread drops drained by the owner. The rounds together
    //    allocate more than all of VRAM, so an undrained queue runs out of memory.
    i64 big_len = 64 * 1024 * 1024;
    i64 rounds = cuda.total_memory() / (big_len * 4) + 1;
    for (i64 i = 0; i < rounds; i += 1) {
        Tensor<f32, 1> big = Tensor<f32, 1>.new({ big_len });
        if (try_fill(cuda.device(), &mut big, 1.0).is_err()) { return 31; }
        Task<i64> live_task = launch foreign_drop_worker(move big);
        if (wait live_task != big_len) { return 32; }
    }
    if (drive_once(&cuda, 7) != 0) { return 33; }

    // 10. Runtime argument-pack budget accounts for alignment padding + 8-byte count.
    u8[4096] big_args;
    KernelLaunch over_budget;
    over_budget.module = ".version 8.0";
    over_budget.entry = "dummy";
    over_budget.args = (void*)&big_args[0];
    over_budget.args_bytes = 4089;
    over_budget.count = 1;
    over_budget.buffers = (KernelBuffer*)0;
    over_budget.buffer_count = 0;
    Result<i64, KernelError> r_over = cuda.device().run(&over_budget);
    if (!r_over.is_err() || err_tag(r_over.unwrap_err()) != 2) { return 34; }

    return 0;
}
"#;
    // Exercise driver initialization and teardown with Silver's allocator
    // guards active. libcuda must resolve its own libc allocation functions.
    let run = project.build_and_run(source, &["--leak-check"], &[]);
    assert_success(&run, "cuda e2e");

    // 2. Cached multi-module GPU test: both a non-generic kernel defined in
    //    `klib.ag` and a generic kernel imported from `klib.agm` execute on GPU.
    let mod_proj = KernelProject::new("cuda-mod");
    mod_proj.write(
        "klib.ag",
        r#"
import std.kernel;

#[kernel]
void mod_scale<const i64 D>(Kernel<D> k, Input<f32, D> src, Output<f32, D> dst, f32 gain) {
    dst.set(k, src.get(k.position) * gain);
}

#[kernel]
void mod_inc1d(Kernel<1> k, Output<f32, 1> dst, f32 delta) {
    dst.set(k, dst.get(k) + delta);
}
"#,
    );
    mod_proj.write(
        "main.ag",
        r#"
import std.kernel;
import std.kernel.cuda;
import klib;

i32 main() {
    if (CudaDevice.count() < 1) { return 0; }
    CudaDevice cuda = CudaDevice.open(0).unwrap();
    Tensor<f32, 2> s = Tensor<f32, 2>.new({ 4, 4 });
    Tensor<f32, 2> d = Tensor<f32, 2>.new({ 4, 4 });
    s.set({ 3, 2 }, 5.0);
    if (try_mod_scale(cuda.device(), &s, &mut d, 4.0).is_err()) { return 1; }
    if (d.get({ 3, 2 }) != 20.0) { return 2; }

    Tensor<f32, 1> v = Tensor<f32, 1>.new({ 8 });
    v.set({ 6 }, 10.0);
    if (try_mod_inc1d(cuda.device(), &mut v, 2.5).is_err()) { return 3; }
    if (v.get({ 6 }) != 12.5) { return 4; }
    return 0;
}
"#,
    );
    let args = ["build", "main.ag", "--cache-dir", "cache", "--leak-check", "--no-progress", "-o", "app"];
    let mod_build = mod_proj.agc(&args);
    assert_success(&mod_build, "cuda cached module build failed");
    let mod_run = mod_proj.run(&[]);
    assert_success(&mod_run, "cuda cached module run failed");

    // 3. Isolated child-process GPU trap test: out-of-bounds kernel read traps
    //    via PTX `trap;`, fails the launch, poisons the DeviceDirty output, and
    //    marks the CUDA context terminally faulted for subsequent launches.
    let trap_proj = KernelProject::new("cuda-trap");
    let trap_src = r#"
import std.args;
import std.kernel;
import std.kernel.cuda;

#[kernel]
void oob_read(Kernel<1> k, Input<f32, 1> src, Output<f32, 1> dst) {
    dst.set(k, src.get({ 999 }));
}

#[kernel]
void ok_write(Kernel<1> k, Output<f32, 1> dst) {
    dst.set(k, 1.0);
}

i64 err_tag(KernelError e) {
    return match e {
        ShapeMismatch : 1,
        InvalidSize(msg) : 2,
        NoDeviceCode : 3,
        WrongThread : 4,
        AliasedBuffer : 5,
        Poisoned : 6,
        Device(msg) : 7,
    };
}

i32 main() {
    if (CudaDevice.count() < 1) {
        @println("no gpu");
        return 0;
    }
    CudaDevice cuda = CudaDevice.open(0).unwrap();
    Tensor<f32, 1> src = Tensor<f32, 1>.new({ 4 });
    Tensor<f32, 1> dst = Tensor<f32, 1>.new({ 4 });
    // Seed dst as DeviceDirty first so the trap poisons it.
    if (try_ok_write(cuda.device(), &mut dst).is_err()) { return 1; }
    if (args().len() > 1) {
        oob_read(cuda.device(), &src, &mut dst);
    }
    Result<i64, KernelError> r_trap = try_oob_read(cuda.device(), &src, &mut dst);
    if (!r_trap.is_err() || err_tag(r_trap.unwrap_err()) != 7) { return 2; }
    // Output must now be Poisoned.
    Result<i64, KernelError> r_sync = dst.sync();
    if (!r_sync.is_err() || err_tag(r_sync.unwrap_err()) != 6) { return 3; }
    // Subsequent launch on the faulted CUDA context must fail terminally.
    Tensor<f32, 1> fresh = Tensor<f32, 1>.new({ 4 });
    Result<i64, KernelError> r_after = try_ok_write(cuda.device(), &mut fresh);
    if (!r_after.is_err() || err_tag(r_after.unwrap_err()) != 7) { return 4; }
    return 0;
}
"#;
    let trap_run = trap_proj.build_and_run(trap_src, &[], &[]);
    assert_success(&trap_run, "cuda isolated trap test failed");

    // The plain call reports the same trap and aborts.
    if !text(&trap_run.stdout).contains("no gpu") {
        let loud = trap_proj.run(&["loud"]);
        let stderr = text(&loud.stderr);
        assert!(!loud.status.success(), "{stderr}");
        for expected in [
            "kernel 'oob_read' failed: kernel device error: CUDA_ERROR_",
            "Device.cpu() reports the index",
            "Input src: { 4 }",
            "Output dst: { 4 }",
        ] {
            assert!(stderr.contains(expected), "missing {expected:?}:\n{stderr}");
        }
    }
}

#[test]
fn kernels_that_return_their_element_build_the_result_tensor() {
    let project = KernelProject::new("value");
    let source = r#"
import std.args;
import std.kernel;
import std.result;

#[kernel]
T axpy<T{Copy}, const i64 D>(Kernel<D> k, T a, Input<T, D> x, Input<T, D> y) {
    if (a == a) {
        return a * x[k] + y[k];
    }
    return y[k];
}

#[kernel]
f32 row_mean(Kernel<1> k, Input<f32, 1> scale, Input<f32, 2> rows) {
    f32 total = 0.0;
    for (i64 i = 0; i < rows.dim(1); i += 1) {
        total += rows[{ k.row(), i }];
    }
    return scale[k] * total;
}

#[kernel]
bool positive(Kernel<1> k, Input<i64, 1> x) {
    return x[k] > 0;
}

#[kernel]
void first(Kernel<1> k, Input<f32, 1> x, Output<f32, 1> a, Output<f32, 1> b) {
    a[k] = x[k];
    b[k] = x[k];
}

struct Pair { i32 a; i32 b; }

bool is_shape_mismatch(KernelError e) {
    return match e {
        ShapeMismatch : true,
        InvalidSize(msg) : false,
        NoDeviceCode : false,
        WrongThread : false,
        AliasedBuffer : false,
        Poisoned : false,
        Device(msg) : false,
    };
}

i32 main() {
    let argv = args();
    str mode = argv.len() > 1 ? argv.get_ref(1).to_str() : "";
    let dev = Device.cpu();
    let x = Tensor<f32, 2>.full({ 2, 3 }, 2.0);
    let y = x.zeros_like();
    y[{ 1, 2 }] = 1.0;
    i64[2] corner = { 1, 2 };
    y[corner] += 0.5;
    y[{ 1, 2 }] *= 2.0;
    if (y[corner] != 3.0) { return 1; }

    // Every argument is inferred, including a literal for the element type.
    let z = axpy(&dev, 3.0, &x, &y);
    if (z[{ 0, 0 }] != 6.0 || z[corner] != 9.0) { return 2; }
    let ints = Tensor<i64, 1>.full({ 4 }, 5);
    ints[{ 3 }] = -2;
    if (axpy(&dev, -1, &ints, &ints)[{ 0 }] != 0) { return 3; }
    if (!positive(&dev, &ints)[{ 0 }] || positive(&dev, &ints)[{ 3 }]) { return 4; }

    // Only inputs of the grid's rank take part in the shape check.
    let scale = Tensor<f32, 1>.full({ 2 }, 0.5);
    if (row_mean(&dev, &scale, &x)[{ 1 }] != 3.0) { return 5; }

    let wide = Tensor<f32, 2>.zeros({ 2, 4 });
    let bad = try_axpy(&dev, 1.0, &x, &wide);
    if (!bad.is_err() || !is_shape_mismatch(bad.unwrap_err())) { return 6; }
    let good = try_axpy(&dev, 1.0, &x, &y);
    if (!good.is_ok() || good.unwrap()[corner] != 5.0) { return 7; }
    let empty = Tensor<f32, 2>.zeros({ 0, 3 });
    if (axpy(&dev, 1.0, &empty, &empty).len() != 0) { return 8; }

    if (mode == "print") {
        @println("{}", z);
        @println("{} {}", ints, empty);
        @println("{}", Tensor<i32, 3>.zeros({ 2, 1, 2 }));
        let big = Tensor<i32, 2>.zeros({ 40, 30 });
        big[{ 39, 29 }] = 7;
        @println("{}", big);
        // A tensor of an element type that does not print still compiles.
        @println("{}", Tensor<Pair, 1>.zeros({ 2 }).len());
    } else if (mode == "value") {
        axpy(&dev, 1.0, &x, &wide);
    } else if (mode == "void") {
        let a = Tensor<f32, 1>.zeros({ 4 });
        let b = Tensor<f32, 1>.zeros({ 5 });
        first(&dev, &scale, &mut a, &mut b);
    } else if (mode == "index") {
        return x[{ 2, 0 }] == 0.0 ? 0 : 1;
    }
    return 0;
}
"#;
    let ok = project.build_and_run(source, &["--leak-check"], &[]);
    assert_success(&ok, "ok");
    let run = |mode: &str| project.run(&[mode]);

    let printed = run("print");
    assert!(printed.status.success());
    let row = " [0, 0, 0, ..., 0, 0, 0],\n";
    assert_eq!(
        text(&printed.stdout),
        format!(
            "[[6, 6, 6],\n [6, 6, 9]]\n\
             [5, 5, 5, -2] []\n\
             [[[0, 0]],\n [[0, 0]]]\n\
             [{}{row}{row} ...,\n{row}{row} [0, 0, 0, ..., 0, 0, 7]]\n\
             2\n",
            &row[1..]
        )
    );

    for (mode, expected) in [
        (
            "value",
            &[
                "kernel 'axpy' failed: the tensors that define the grid have different shapes",
                "  Input x: { 2, 3 }\n  Input y: { 2, 4 }\n",
            ][..],
        ),
        (
            "void",
            &[
                "kernel 'first' failed:",
                "  Input x: { 2 }\n  Output a: { 4 }\n  Output b: { 5 }\n",
                "first at main.ag:",
            ],
        ),
        ("index", &["index { 2, 0 } is out of bounds for shape { 2, 3 }"]),
    ] {
        let failed = run(mode);
        let stderr = text(&failed.stderr);
        assert!(!failed.status.success(), "'{mode}' did not abort:\n{stderr}");
        for text in expected {
            assert!(stderr.contains(text), "'{mode}' lacks {text:?}:\n{stderr}");
        }
    }
}

#[test]
fn diagnostics_spell_const_generic_types_as_in_the_source() {
    let project = KernelProject::new("spelling");
    project.write(
        "main.ag",
        r#"
import std.kernel;
#[kernel]
f32 dbl(Kernel<2> k, Input<f32, 2> x) { return x[k] * 2.0; }
i32 main() {
    let flat = Tensor<f32, 1>.zeros({ 4 });
    dbl(&Device.cpu(), &flat);
    return 0;
}
"#,
    );
    let (build, _) = project.build(&[]);
    let stderr = text(&build.stderr);
    assert!(!build.status.success());
    assert!(
        stderr.contains("Tensor<f32, 1>") && stderr.contains("dbl(&Device, &Tensor<f32, 2>)"),
        "{stderr}"
    );
    assert!(!stderr.contains("__const_"), "{stderr}");
}

#[test]
fn cpu_workers_step_through_the_whole_grid() {
    let project = KernelProject::new("grid-walk");
    let source = r#"
import std.args;
import std.kernel;

#[kernel]
void place<const i64 D>(Kernel<D> k, Output<i64, D> out) {
    i64 code = 0;
    for (i64 d = 0; d < D; d += 1) { code = code * 1000 + k.axis(d); }
    out[k] = code * 1000 + k.index();
}

#[kernel]
f32 shifted(Kernel<1> k, Input<f32, 1> x) { return x[{ k.row() + 1 }]; }

bool walks<const i64 D>(&Device dev, i64[D] shape) {
    Kernel<D> grid = Kernel<D>.grid(shape);
    Tensor<i64, D> got = Tensor<i64, D>.zeros(shape);
    place(dev, &mut got);
    for (i64 i = 0; i < grid.count(); i += 1) {
        Kernel<D> k = grid.at(i);
        i64 code = 0;
        for (i64 d = 0; d < D; d += 1) { code = code * 1000 + k.position[d]; }
        if (k.index() != i || got[k.position] != code * 1000 + i) { return false; }
    }
    return true;
}

i32 main() {
    if (args().len() > 1) {
        Tensor<f32, 1> x = Tensor<f32, 1>.zeros({ 8 });
        Tensor<f32, 1> _y = shifted(Device.cpu_serial(), &x);
        return 0;
    }
    // With 5 workers some chunks start in the middle of a row.
    i64[3] threads = { 1, 5, 64 };
    for (i64 t = 0; t < 3; t += 1) {
        Device dev = Device.cpu_threads(threads[t]);
        if (!walks<1>(&dev, { 13 })) { return 1; }
        if (!walks<2>(&dev, { 7, 3 })) { return 2; }
        if (!walks<2>(&dev, { 6, 1 })) { return 3; }
        if (!walks<3>(&dev, { 3, 5, 7 })) { return 4; }
        if (!walks<4>(&dev, { 1, 9, 1, 2 })) { return 5; }
        if (!walks<3>(&dev, { 4, 0, 2 })) { return 6; }
    }
    return 0;
}
"#;
    for level in ["-O0", "-O1", "-O2", "-O3"] {
        let run = project.build_and_run(source, &[level], &[]);
        assert_success(&run, level);
        let bad = project.run(&["bad"]);
        let stderr = text(&bad.stderr);
        assert!(!bad.status.success(), "{level}: read past the end succeeded");
        assert!(
            stderr.contains("index { 8 } is out of bounds for shape { 8 }"),
            "{level}: {stderr}"
        );
        let worker = stderr.lines().find(|line| line.contains("__silver_lambda_"));
        assert!(
            worker.is_some_and(|frame| frame.contains(" at main.ag:")),
            "{level}: {stderr}"
        );
    }
}

/// Backtrace tables are added after a first emit, which must not leave LLVM's
/// rewritten IR for the second one.
#[test]
fn kernels_compile_for_wasi_without_threads() {
    let project = KernelProject::new("wasi");
    project.write(
        "main.ag",
        "import std.kernel;\n\
         #[kernel]\nf32 twice(Kernel<1> k, Input<f32, 1> x) { return x[k] * 2.0; }\n\
         i32 main() {\n    let x = Tensor<f32, 1>.full({ 300 }, 3.0);\n    \
         let y = twice(&Device.cpu(), &x);\n    return y[{ 299 }] == 6.0 ? 0 : 1;\n}\n",
    );
    // `-c`, because linking needs a wasm-ld.
    let (build, _) = project.build(&["--target", "wasm32-wasip1", "-c"]);
    assert_success(&build, "build");

    // It gets no device code, but its kernels obey the same rules.
    project.write(
        "main.ag",
        "import std.kernel;\ni64 counter = 0;\n\
         #[kernel]\nvoid count(Kernel<1> k, Output<f32, 1> o) { counter += 1; o[k] = 1.0; }\n\
         i32 main() { return 0; }\n",
    );
    let (build, _) = project.build(&["--target", "wasm32-wasip1", "-c"]);
    let stderr = text(&build.stderr);
    assert!(
        !build.status.success() && stderr.contains("cannot access mutable global 'counter'"),
        "{stderr}"
    );

    // `kernel.cuda-portability`: `std.kernel.cuda` compiles cleanly on non-Linux targets.
    project.write(
        "main.ag",
        "import std.kernel;\nimport std.kernel.cuda;\n\
         #[kernel]\nf32 twice(Kernel<1> k, Input<f32, 1> x) { return x[k] * 2.0; }\n\
         i32 main() {\n\
             if (CudaDevice.count() != 0) { return 1; }\n\
             if (!CudaDevice.open(0).is_err()) { return 2; }\n\
             let dev = CudaDevice.auto();\n\
             let x = Tensor<f32, 1>.full({ 4 }, 3.0);\n\
             let y = twice(&dev, &x);\n\
             return y[0] == 6.0 ? 0 : 3;\n\
         }\n",
    );
    for target in ["wasm32-wasip1", "x86_64-pc-windows-msvc"] {
        let (build, _) = project.build(&["--target", target, "-c"]);
        assert_success(&build, target);
    }
}

#[test]
fn ternary_arms_convert_to_the_checked_type() {
    let project = KernelProject::new("ternary-arms");
    let source = r#"
f64 real(bool first, f64 a, f32 b) { return first ? a : b; }
i64 signed(bool first, i32 a, i64 b) { return first ? a : b; }
i64 unsigned(bool first, i64 a, u32 b) { return first ? a : b; }

i32 main() {
    f32 half = 0.5;
    if (real(true, 16777217.0, half) != 16777217.0) { return 1; }
    if (real(false, 1.0, half) != 0.5) { return 2; }
    if (signed(false, 1, 8589934592) != 8589934592) { return 3; }
    if (signed(true, -1, 0) != -1) { return 4; }
    if (unsigned(false, 1, 4294967295) != 4294967295) { return 5; }
    f32 literal = true ? half : 0.25;
    return literal == 0.5 ? 0 : 6;
}
"#;
    let run = project.build_and_run(source, &[], &[]);
    assert_success(&run, "run");
}

/// Each helper changes its caller's `k` or output shape through a borrow that
/// the call does not show.
#[test]
fn helpers_cannot_move_an_output_write() {
    let project = KernelProject::new("owned-writes");
    let source = r#"
import std.kernel;

impl Kernel<1> {
    i64 index(&mut self, i64 to) { self.position[0] = to; return to; }
}
void reset(&mut i64 first) { *first = 0; }

#[kernel]
void by_position(Kernel<1> k, Output<i64, 1> out) {
    i64 at = k.row();
    reset(k.position);
    out[k] = at;
}

#[kernel]
void by_overload(Kernel<1> k, Output<i64, 1> out) {
    i64 at = k.row();
    k.index(0);
    out[k] = 1;
    out[k] += at;
}

#[kernel]
void by_shape(Kernel<2> k, Output<i64, 2> out) {
    i64 at = k.index();
    reset(out.shape);
    out[k] = at;
}

i32 main() {
    Tensor<i64, 1> a = Tensor<i64, 1>.full({ 300 }, -1);
    Tensor<i64, 1> b = Tensor<i64, 1>.full({ 300 }, -1);
    Tensor<i64, 2> c = Tensor<i64, 2>.full({ 20, 20 }, -1);
    by_position(&Device.cpu(), &mut a);
    by_overload(&Device.cpu(), &mut b);
    by_shape(&Device.cpu(), &mut c);
    for (i64 i = 0; i < 300; i += 1) {
        if (a[{ i }] != i) { return 1; }
        if (b[{ i }] != i + 1) { return 2; }
    }
    for (i64 i = 0; i < 400; i += 1) {
        if (c.flat_get(i) != i) { return 3; }
    }
    return 0;
}
"#;
    let run = project.build_and_run(source, &[], &[]);
    assert_success(&run, "run");
}

#[test]
#[cfg(target_os = "linux")] // `-fsanitize` needs a Linux host.
fn optimized_sanitized_kernels_keep_their_locals_apart() {
    let project = KernelProject::new("sanitized");
    let source = r#"
import std.kernel;

#[kernel]
void row_starts(Kernel<2> k, Output<i64, 2> out) {
    i64 here = k.index();
    Kernel<2> start = k;
    start.position[1] = 0;
    out[k] = here * 100 + start.index();
}

i32 main() {
    Tensor<i64, 2> got = Tensor<i64, 2>.zeros({ 97, 53 });
    row_starts(Device.cpu_serial(), &mut got);
    return got[{ 96, 52 }] == 519088 ? 0 : 1;
}
"#;
    for level in ["-O0", "-O1", "-O2"] {
        let run = project.build_and_run(source, &[level, "-fsanitize=address"], &[]);
        assert_success(&run, level);
    }
}

#[test]
fn nvptx_device_math_ptx_boundaries_and_user_symbols() {
    // 1. Core f32 device math lowers to pure FP32 IEEE-754 PTX (no `.f64`, no
    //    `.extern .func`, no low-precision `.approx.`).
    let project = KernelProject::new("nvptx-math-ptx");
    let source = format!(r#"
import std.kernel;
import std.math;
import std.io;
import std.result;
{PTX_DUMP_BACKEND}
#[kernel]
f32 core_f32(Kernel<1> k, Input<f32, 1> x, Input<f32, 1> y) {{
    return expf(x[k]) + logf(y[k]) + exp2f(x[k]) + log2f(y[k]) + powf(y[k], x[k]);
}}

i32 main() {{
    let dev = Device.cpu_serial();
    let x = Tensor<f32, 1>.full({{ 4 }}, 1.5);
    let y = Tensor<f32, 1>.full({{ 4 }}, 2.0);
    let out = core_f32(&dev, &x, &y);
    f32 expected = expf(1.5) + logf(2.0) + exp2f(1.5) + log2f(2.0) + powf(2.0, 1.5);
    if (out[{{ 0 }}] != expected) {{ return 1; }}
    KernelBackend pb = ptx_backend();
    Device pdev = Device.borrowed_backend(&pb);
    if (try_core_f32(&pdev, &x, &y).is_err()) {{ return 2; }}
    return 0;
}}
"#);
    let run = project.build_and_run(&source, &[], &[]);
    assert_success(&run, "nvptx math ptx build/run failed");
    let ptx = text(&run.stdout);
    assert!(
        !ptx.contains(".extern .func"),
        "unexpected .extern .func in device math PTX:\n{ptx}"
    );
    assert!(
        !ptx.contains(".approx."),
        "unexpected low-precision .approx. instruction in device math PTX:\n{ptx}"
    );
    assert!(
        !ptx.contains(".f64"),
        "core f32 device math unexpectedly emitted FP64 instructions:\n{ptx}"
    );
    assert!(
        ptx.contains("fma.rn.f32"),
        "expected hardware fma.rn.f32 in core f32 device math PTX:\n{ptx}"
    );

    // 2. User-defined `expf` must NOT be hijacked into device math.
    let user_proj = KernelProject::new("nvptx-math-user-expf");
    let user_src = format!(r#"
import std.kernel;
import std.io;
import std.result;
{PTX_DUMP_BACKEND}
f32 expf(f32 x) {{
    return x + 42.0;
}}

#[kernel]
f32 custom_exp(Kernel<1> k, Input<f32, 1> src) {{
    return expf(src[k]);
}}

i32 main() {{
    let s = Tensor<f32, 1>.full({{ 2 }}, 3.0);
    let d = custom_exp(Device.cpu_serial(), &s);
    if (d[{{ 0 }}] != 45.0) {{ return 1; }}
    KernelBackend pb = ptx_backend();
    Device pdev = Device.borrowed_backend(&pb);
    if (try_custom_exp(&pdev, &s).is_err()) {{ return 2; }}
    return 0;
}}
"#);
    let user_run = user_proj.build_and_run(&user_src, &[], &[]);
    assert_success(&user_run, "user-defined expf failed");
    let user_ptx = text(&user_run.stdout);
    assert!(
        !user_ptx.contains("__agk_math_expf"),
        "user-defined expf was unexpectedly replaced by device math:\n{user_ptx}"
    );

    // 3. Double-precision trig (`sin`, `cos`, `tan`) lowers to self-contained
    //    IEEE-754 FP64 PTX (no `.extern .func`, no `.approx.`, uses `fma.rn.f64`).
    let trig64_proj = KernelProject::new("nvptx-math-trig64-ptx");
    let trig64_src = format!(r#"
import std.kernel;
import std.math;
import std.io;
import std.result;
{PTX_DUMP_BACKEND}
#[kernel]
f64 trig_f64(Kernel<1> k, Input<f64, 1> x) {{
    return sin(x[k]) + cos(x[k]) + tan(x[k]);
}}

i32 main() {{
    let dev = Device.cpu_serial();
    let x = Tensor<f64, 1>.full({{ 4 }}, 0.75);
    let out = trig_f64(&dev, &x);
    f64 expected = sin(0.75) + cos(0.75) + tan(0.75);
    if (out[{{ 0 }}] != expected) {{ return 1; }}
    KernelBackend pb = ptx_backend();
    Device pdev = Device.borrowed_backend(&pb);
    if (try_trig_f64(&pdev, &x).is_err()) {{ return 2; }}
    return 0;
}}
"#);
    let trig64_run = trig64_proj.build_and_run(&trig64_src, &[], &[]);
    assert_success(&trig64_run, "nvptx f64 trig ptx build/run failed");
    let trig64_ptx = text(&trig64_run.stdout);
    assert!(
        !trig64_ptx.contains(".extern .func"),
        "unexpected .extern .func in f64 trig PTX:\n{trig64_ptx}"
    );
    assert!(
        !trig64_ptx.contains(".approx."),
        "unexpected low-precision .approx. instruction in f64 trig PTX:\n{trig64_ptx}"
    );
    assert!(
        trig64_ptx.contains("fma.rn.f64"),
        "expected hardware fma.rn.f64 in f64 trig PTX:\n{trig64_ptx}"
    );

    // 4. Wrong signatures and unsupported libm functions stay rejected at
    //    compile time (never silently approximated).
    let fail_proj = KernelProject::new("nvptx-math-reject");
    for (decl, expected) in [
        (
            "extern \"C\" { i32 expf(i32 x); }\n#[kernel]\nvoid bad(Kernel<1> k, Output<f32, 1> o) { o[k] = (f32)expf(2); }",
            "unsupported host or external function 'expf' on GPU",
        ),
        (
            "extern \"C\" { f64 erf(f64 x); }\n#[kernel]\nf64 bad(Kernel<1> k, Input<f64, 1> x) { return erf(x[k]); }",
            "unsupported host or external function 'erf' on GPU",
        ),
    ] {
        let src = format!("import std.kernel;\n{decl}\ni32 main() {{ return 0; }}\n");
        fail_proj.rejects(&src, expected, decl);
    }
}

#[test]
fn nvptx_device_math_gpu_accuracy_and_special_values() {
    let project = KernelProject::new("nvptx-math-gpu");
    let source = r#"
import std.kernel;
import std.kernel.cuda;
import std.math;
import std.io;

u32 f32_bits(f32 x) { f32 v = x; return *(u32*)&v; }
f32 f32_from_bits(u32 b) { u32 v = b; return *(f32*)&v; }
u64 f64_bits(f64 x) { f64 v = x; return *(u64*)&v; }
f64 f64_from_bits(u64 b) { u64 v = b; return *(f64*)&v; }
bool f32_is_nan(f32 x) { return (f32_bits(x) & (u32)0x7fffffff) > (u32)0x7f800000; }
bool f64_is_nan(f64 x) { return (f64_bits(x) & (u64)0x7fffffffffffffff) > (u64)0x7ff0000000000000; }

i64 f32_ulp_diff(f32 a, f32 b) {
    u32 ba = f32_bits(a);
    u32 bb = f32_bits(b);
    i64 ia = (ba & (u32)0x80000000) != (u32)0 ? -(i64)(ba & (u32)0x7fffffff) : (i64)ba;
    i64 ib = (bb & (u32)0x80000000) != (u32)0 ? -(i64)(bb & (u32)0x7fffffff) : (i64)bb;
    i64 d = ia - ib;
    return d < 0 ? -d : d;
}

i64 f64_ulp_diff(f64 a, f64 b) {
    u64 ba = f64_bits(a);
    u64 bb = f64_bits(b);
    u64 mask = (u64)0x7fffffffffffffff;
    bool sa = (ba >> 63) != (u64)0;
    bool sb = (bb >> 63) != (u64)0;
    u64 ma = ba & mask;
    u64 mb = bb & mask;
    if (sa == sb) {
        u64 d = ma >= mb ? ma - mb : mb - ma;
        return d > (u64)9000000000000000000 ? 9000000000000000000 : (i64)d;
    }
    u64 d = ma + mb;
    return d > (u64)9000000000000000000 ? 9000000000000000000 : (i64)d;
}

#[kernel] f32 k_fmaf(Kernel<1> k, Input<f32, 1> x) { return fmaf(x[k], x[k], -1.0); }
#[kernel] f64 k_fma(Kernel<1> k, Input<f64, 1> x) { return fma(x[k], x[k], -1.0); }
#[kernel] f32 k_expf(Kernel<1> k, Input<f32, 1> x) { return expf(x[k]); }
#[kernel] f32 k_exp2f(Kernel<1> k, Input<f32, 1> x) { return exp2f(x[k]); }
#[kernel] f32 k_expm1f(Kernel<1> k, Input<f32, 1> x) { return expm1f(x[k]); }
#[kernel] f32 k_logf(Kernel<1> k, Input<f32, 1> x) { return logf(x[k]); }
#[kernel] f32 k_log2f(Kernel<1> k, Input<f32, 1> x) { return log2f(x[k]); }
#[kernel] f32 k_log10f(Kernel<1> k, Input<f32, 1> x) { return log10f(x[k]); }
#[kernel] f32 k_log1pf(Kernel<1> k, Input<f32, 1> x) { return log1pf(x[k]); }
#[kernel] f32 k_powf(Kernel<1> k, Input<f32, 1> x, Input<f32, 1> y) { return powf(x[k], y[k]); }
#[kernel] f32 k_tanhf(Kernel<1> k, Input<f32, 1> x) { return tanhf(x[k]); }
#[kernel] f32 k_sinhf(Kernel<1> k, Input<f32, 1> x) { return sinhf(x[k]); }
#[kernel] f32 k_coshf(Kernel<1> k, Input<f32, 1> x) { return coshf(x[k]); }
#[kernel] f32 k_asinhf(Kernel<1> k, Input<f32, 1> x) { return asinhf(x[k]); }
#[kernel] f32 k_acoshf(Kernel<1> k, Input<f32, 1> x) { return acoshf(x[k]); }
#[kernel] f32 k_atanhf(Kernel<1> k, Input<f32, 1> x) { return atanhf(x[k]); }
#[kernel] f32 k_cbrtf(Kernel<1> k, Input<f32, 1> x) { return cbrtf(x[k]); }
#[kernel] f32 k_hypotf(Kernel<1> k, Input<f32, 1> x, Input<f32, 1> y) { return hypotf(x[k], y[k]); }
#[kernel] f32 k_fmodf(Kernel<1> k, Input<f32, 1> x, Input<f32, 1> y) { return fmodf(x[k], y[k]); }
#[kernel] f32 k_remainderf(Kernel<1> k, Input<f32, 1> x, Input<f32, 1> y) { return remainderf(x[k], y[k]); }
#[kernel] f32 k_atanf(Kernel<1> k, Input<f32, 1> x) { return atanf(x[k]); }
#[kernel] f32 k_atan2f(Kernel<1> k, Input<f32, 1> y, Input<f32, 1> x) { return atan2f(y[k], x[k]); }
#[kernel] f32 k_asinf(Kernel<1> k, Input<f32, 1> x) { return asinf(x[k]); }
#[kernel] f32 k_acosf(Kernel<1> k, Input<f32, 1> x) { return acosf(x[k]); }
#[kernel] f32 k_sinf(Kernel<1> k, Input<f32, 1> x) { return sinf(x[k]); }
#[kernel] f32 k_cosf(Kernel<1> k, Input<f32, 1> x) { return cosf(x[k]); }
#[kernel] f32 k_tanf(Kernel<1> k, Input<f32, 1> x) { return tanf(x[k]); }
#[kernel] f32 k_rintf(Kernel<1> k, Input<f32, 1> x) { return rintf(x[k]); }
#[kernel] i64 k_lrintf(Kernel<1> k, Input<f32, 1> x) { return lrintf(x[k]); }
#[kernel] i64 k_lroundf(Kernel<1> k, Input<f32, 1> x) { return lroundf(x[k]); }

#[kernel] f64 k_exp(Kernel<1> k, Input<f64, 1> x) { return exp(x[k]); }
#[kernel] f64 k_exp2(Kernel<1> k, Input<f64, 1> x) { return exp2(x[k]); }
#[kernel] f64 k_expm1(Kernel<1> k, Input<f64, 1> x) { return expm1(x[k]); }
#[kernel] f64 k_log(Kernel<1> k, Input<f64, 1> x) { return log(x[k]); }
#[kernel] f64 k_log2(Kernel<1> k, Input<f64, 1> x) { return log2(x[k]); }
#[kernel] f64 k_log10(Kernel<1> k, Input<f64, 1> x) { return log10(x[k]); }
#[kernel] f64 k_log1p(Kernel<1> k, Input<f64, 1> x) { return log1p(x[k]); }
#[kernel] f64 k_pow(Kernel<1> k, Input<f64, 1> x, Input<f64, 1> y) { return pow(x[k], y[k]); }
#[kernel] f64 k_tanh(Kernel<1> k, Input<f64, 1> x) { return tanh(x[k]); }
#[kernel] f64 k_sinh(Kernel<1> k, Input<f64, 1> x) { return sinh(x[k]); }
#[kernel] f64 k_cosh(Kernel<1> k, Input<f64, 1> x) { return cosh(x[k]); }
#[kernel] f64 k_asinh(Kernel<1> k, Input<f64, 1> x) { return asinh(x[k]); }
#[kernel] f64 k_acosh(Kernel<1> k, Input<f64, 1> x) { return acosh(x[k]); }
#[kernel] f64 k_atanh(Kernel<1> k, Input<f64, 1> x) { return atanh(x[k]); }
#[kernel] f64 k_cbrt(Kernel<1> k, Input<f64, 1> x) { return cbrt(x[k]); }
#[kernel] f64 k_hypot(Kernel<1> k, Input<f64, 1> x, Input<f64, 1> y) { return hypot(x[k], y[k]); }
#[kernel] f64 k_fmod(Kernel<1> k, Input<f64, 1> x, Input<f64, 1> y) { return fmod(x[k], y[k]); }
#[kernel] f64 k_remainder(Kernel<1> k, Input<f64, 1> x, Input<f64, 1> y) { return remainder(x[k], y[k]); }
#[kernel] f64 k_atan(Kernel<1> k, Input<f64, 1> x) { return atan(x[k]); }
#[kernel] f64 k_atan2(Kernel<1> k, Input<f64, 1> y, Input<f64, 1> x) { return atan2(y[k], x[k]); }
#[kernel] f64 k_asin(Kernel<1> k, Input<f64, 1> x) { return asin(x[k]); }
#[kernel] f64 k_acos(Kernel<1> k, Input<f64, 1> x) { return acos(x[k]); }
#[kernel] f64 k_sin(Kernel<1> k, Input<f64, 1> x) { return sin(x[k]); }
#[kernel] f64 k_cos(Kernel<1> k, Input<f64, 1> x) { return cos(x[k]); }
#[kernel] f64 k_tan(Kernel<1> k, Input<f64, 1> x) { return tan(x[k]); }
#[kernel] f64 k_rint(Kernel<1> k, Input<f64, 1> x) { return rint(x[k]); }
#[kernel] i64 k_lrint(Kernel<1> k, Input<f64, 1> x) { return lrint(x[k]); }
#[kernel] i64 k_lround(Kernel<1> k, Input<f64, 1> x) { return lround(x[k]); }

bool verify_f32(str name, &Tensor<f32, 1> cpu, &Tensor<f32, 1> gpu, i64 tol) {
    i64 n = cpu.len();
    for (i64 i = 0; i < n; i += 1) {
        f32 c = cpu[{ i }];
        f32 g = gpu[{ i }];
        bool cn = f32_is_nan(c);
        bool gn = f32_is_nan(g);
        if (cn != gn) {
            @println("[{}] NaN mismatch at {}", name, i);
            return false;
        }
        if (cn) { continue; }
        u32 bc = f32_bits(c);
        u32 bg = f32_bits(g);
        if (c == 0.0 && g == 0.0) {
            if (bc != bg) {
                @println("[{}] signed-zero mismatch at {}", name, i);
                return false;
            }
            continue;
        }
        bool ci = (bc & (u32)0x7fffffff) == (u32)0x7f800000;
        bool gi = (bg & (u32)0x7fffffff) == (u32)0x7f800000;
        if (ci || gi) {
            if (bc != bg) {
                @println("[{}] Inf mismatch at {}", name, i);
                return false;
            }
            continue;
        }
        i64 u = f32_ulp_diff(c, g);
        if (u > tol) {
            @println("[{}] ULP {} > {} at {} (cpu={} gpu={})", name, u, tol, i, c, g);
            return false;
        }
    }
    return true;
}

bool verify_f64(str name, &Tensor<f64, 1> cpu, &Tensor<f64, 1> gpu, i64 tol) {
    i64 n = cpu.len();
    for (i64 i = 0; i < n; i += 1) {
        f64 c = cpu[{ i }];
        f64 g = gpu[{ i }];
        bool cn = f64_is_nan(c);
        bool gn = f64_is_nan(g);
        if (cn != gn) {
            @println("[{}] NaN mismatch at {}", name, i);
            return false;
        }
        if (cn) { continue; }
        u64 bc = f64_bits(c);
        u64 bg = f64_bits(g);
        if (c == 0.0 && g == 0.0) {
            if (bc != bg) {
                @println("[{}] signed-zero mismatch at {}", name, i);
                return false;
            }
            continue;
        }
        bool ci = (bc & (u64)0x7fffffffffffffff) == (u64)0x7ff0000000000000;
        bool gi = (bg & (u64)0x7fffffffffffffff) == (u64)0x7ff0000000000000;
        if (ci || gi) {
            if (bc != bg) {
                @println("[{}] Inf mismatch at {}", name, i);
                return false;
            }
            continue;
        }
        i64 u = f64_ulp_diff(c, g);
        if (u > tol) {
            @println("[{}] ULP {} > {} at {} (cpu={} gpu={})", name, u, tol, i, c, g);
            return false;
        }
    }
    return true;
}

i32 main() {
    let cpu = Device.cpu();

    // f32 vector: IEEE-754 specials, subnormals, overflow/underflow boundaries,
    // Kahan worst-case trig, Cody-Waite/Payne-Hanek crossover, and dense sweeps.
    i64 N32 = 1024;
    Tensor<f32, 1> x32 = Tensor<f32, 1>.zeros({ N32 });
    u32[38] sp32 = {
        (u32)0x00000000, (u32)0x80000000, (u32)0x7f800000, (u32)0xff800000,
        (u32)0x7fc00000, (u32)0x00000001, (u32)0x80000001, (u32)0x007fffff,
        (u32)0x00800000, (u32)0x7f7fffff, (u32)0xff7fffff, (u32)0x3f800000,
        (u32)0xbf800000, (u32)0x3f7fffff, (u32)0x3f800001, (u32)0x3f3504f3,
        (u32)0x3fb504f3, (u32)0x42b17217, (u32)0x42b17218, (u32)0xc2ce8ed0,
        (u32)0xc2cff1b5, (u32)0x42ffffff, (u32)0x43000000, (u32)0xc3150000,
        (u32)0xc3160000, (u32)0x42b2d4fc, (u32)0x42b2d4fd, (u32)0x34000000,
        (u32)0xb4000000, (u32)0x4b490fdb, (u32)0x56393033, (u32)0x79849b40,
        (u32)0x46000000, (u32)0x46000001, (u32)0x3ed413cd, (u32)0x401a827a,
        (u32)0x3f000000, (u32)0xbf000000
    };
    i64 idx = 0;
    for (i64 i = 0; i < 38; i += 1) { x32[{ idx }] = f32_from_bits(sp32[i]); idx += 1; }
    for (i64 i = 0; i < 400; i += 1) { x32[{ idx }] = -105.0 + (f32)i * (210.0 / 399.0); idx += 1; }
    for (i64 i = 0; i < 400; i += 1) { x32[{ idx }] = -2.0 + (f32)i * (4.0 / 399.0); idx += 1; }
    u32 rng = (u32)0x2468ace1;
    while (idx < N32) {
        rng = rng * (u32)1664525 + (u32)1013904223;
        x32[{ idx }] = f32_from_bits(rng);
        idx += 1;
    }

    // CPU smoke check even on hosts without a CUDA GPU.
    let cpu_expf = k_expf(&cpu, &x32);
    if (f32_ulp_diff(cpu_expf[{ 11 }], expf(1.0)) != 0) { return 1; }

    if (CudaDevice.count() < 1) { return 99; }
    CudaDevice cuda = CudaDevice.open(0).unwrap();
    let gpu = cuda.device();

    if (!verify_f32("fmaf", &k_fmaf(&cpu, &x32), &k_fmaf(gpu, &x32), 0)) { return 86; }
    if (!verify_f32("expf", &cpu_expf, &k_expf(gpu, &x32), 1)) { return 2; }
    if (!verify_f32("exp2f", &k_exp2f(&cpu, &x32), &k_exp2f(gpu, &x32), 1)) { return 3; }
    if (!verify_f32("expm1f", &k_expm1f(&cpu, &x32), &k_expm1f(gpu, &x32), 1)) { return 4; }
    if (!verify_f32("logf", &k_logf(&cpu, &x32), &k_logf(gpu, &x32), 1)) { return 5; }
    if (!verify_f32("log2f", &k_log2f(&cpu, &x32), &k_log2f(gpu, &x32), 1)) { return 6; }
    if (!verify_f32("log10f", &k_log10f(&cpu, &x32), &k_log10f(gpu, &x32), 1)) { return 7; }
    if (!verify_f32("log1pf", &k_log1pf(&cpu, &x32), &k_log1pf(gpu, &x32), 1)) { return 8; }
    if (!verify_f32("tanhf", &k_tanhf(&cpu, &x32), &k_tanhf(gpu, &x32), 2)) { return 9; }
    if (!verify_f32("sinhf", &k_sinhf(&cpu, &x32), &k_sinhf(gpu, &x32), 2)) { return 10; }
    if (!verify_f32("coshf", &k_coshf(&cpu, &x32), &k_coshf(gpu, &x32), 2)) { return 11; }
    if (!verify_f32("asinhf", &k_asinhf(&cpu, &x32), &k_asinhf(gpu, &x32), 2)) { return 12; }
    if (!verify_f32("acoshf", &k_acoshf(&cpu, &x32), &k_acoshf(gpu, &x32), 2)) { return 13; }
    if (!verify_f32("atanhf", &k_atanhf(&cpu, &x32), &k_atanhf(gpu, &x32), 2)) { return 14; }
    if (!verify_f32("cbrtf", &k_cbrtf(&cpu, &x32), &k_cbrtf(gpu, &x32), 1)) { return 15; }
    if (!verify_f32("atanf", &k_atanf(&cpu, &x32), &k_atanf(gpu, &x32), 2)) { return 16; }
    if (!verify_f32("asinf", &k_asinf(&cpu, &x32), &k_asinf(gpu, &x32), 2)) { return 17; }
    if (!verify_f32("acosf", &k_acosf(&cpu, &x32), &k_acosf(gpu, &x32), 2)) { return 18; }
    if (!verify_f32("sinf", &k_sinf(&cpu, &x32), &k_sinf(gpu, &x32), 2)) { return 19; }
    if (!verify_f32("cosf", &k_cosf(&cpu, &x32), &k_cosf(gpu, &x32), 2)) { return 20; }
    if (!verify_f32("tanf", &k_tanf(&cpu, &x32), &k_tanf(gpu, &x32), 2)) { return 21; }
    if (!verify_f32("rintf", &k_rintf(&cpu, &x32), &k_rintf(gpu, &x32), 0)) { return 22; }

    // Binary f32: full IEEE-754 special matrix + adversarial powf cases.
    f32[16] b32 = {
        0.0, -0.0, 1.0, -1.0, 2.0, -2.0, 0.5, -0.5, 3.0, -3.0,
        f32_from_bits((u32)0x3f800001), f32_from_bits((u32)0x00000001),
        f32_from_bits((u32)0x7f7fffff), f32_from_bits((u32)0x7f800000),
        f32_from_bits((u32)0xff800000), f32_from_bits((u32)0x7fc00000)
    };
    Tensor<f32, 1> bx32 = Tensor<f32, 1>.zeros({ 270 });
    Tensor<f32, 1> by32 = Tensor<f32, 1>.zeros({ 270 });
    i64 bi = 0;
    for (i64 i = 0; i < 16; i += 1) {
        for (i64 j = 0; j < 16; j += 1) {
            bx32[{ bi }] = b32[i];
            by32[{ bi }] = b32[j];
            bi += 1;
        }
    }
    // Adversarial double-float cancellation & odd/even large-exponent powf cases.
    bx32[{ 256 }] = f32_from_bits((u32)0x3f800001); by32[{ 256 }] = 10000000.0;
    bx32[{ 257 }] = f32_from_bits((u32)0x3f7fffff); by32[{ 257 }] = 100000000.0;
    bx32[{ 258 }] = 2.0;  by32[{ 258 }] = -149.0;
    bx32[{ 259 }] = 2.0;  by32[{ 259 }] = -150.0;
    bx32[{ 260 }] = -2.0; by32[{ 260 }] = 16777215.0;
    bx32[{ 261 }] = -2.0; by32[{ 261 }] = 16777216.0;
    bx32[{ 262 }] = -0.5; by32[{ 262 }] = 16777215.0;
    bx32[{ 263 }] = -0.5; by32[{ 263 }] = 16777216.0;
    bx32[{ 264 }] = -1.0; by32[{ 264 }] = 16777215.0;
    bx32[{ 265 }] = -1.0; by32[{ 265 }] = 16777216.0;
    bx32[{ 266 }] = 3.25; by32[{ 266 }] = -2.75;
    bx32[{ 267 }] = 0.37; by32[{ 267 }] = 11.4;
    bx32[{ 268 }] = f32_from_bits((u32)0x00000001); by32[{ 268 }] = 0.5;
    bx32[{ 269 }] = f32_from_bits((u32)0x7f7fffff); by32[{ 269 }] = -0.5;
    if (!verify_f32("powf", &k_powf(&cpu, &bx32, &by32), &k_powf(gpu, &bx32, &by32), 1)) { return 23; }
    if (!verify_f32("hypotf", &k_hypotf(&cpu, &bx32, &by32), &k_hypotf(gpu, &bx32, &by32), 1)) { return 24; }
    if (!verify_f32("atan2f", &k_atan2f(&cpu, &bx32, &by32), &k_atan2f(gpu, &bx32, &by32), 2)) { return 25; }
    bx32[0] = 7.0; by32[0] = 2.0;
    bx32[1] = 5.0; by32[1] = 2.0;
    by32[269] = f32_from_bits((u32)3);
    if (!verify_f32("fmodf", &k_fmodf(&cpu, &bx32, &by32), &k_fmodf(gpu, &bx32, &by32), 0)) { return 61; }
    if (!verify_f32("remainderf", &k_remainderf(&cpu, &bx32, &by32), &k_remainderf(gpu, &bx32, &by32), 0)) { return 62; }

    // f64 vector & checks
    i64 N64 = 512;
    Tensor<f64, 1> x64 = Tensor<f64, 1>.zeros({ N64 });
    u64[22] sp64 = {
        (u64)0x0000000000000000, (u64)0x8000000000000000, (u64)0x7ff0000000000000,
        (u64)0xfff0000000000000, (u64)0x7ff8000000000000, (u64)0x0000000000000001,
        (u64)0x8000000000000001, (u64)0x000fffffffffffff, (u64)0x0010000000000000,
        (u64)0x7fefffffffffffff, (u64)0xffefffffffffffff, (u64)0x3ff0000000000000,
        (u64)0xbff0000000000000, (u64)0x3fefffffffffffff, (u64)0x3ff0000000000001,
        (u64)0x40862e42fefa39ef, (u64)0x40862e42fefa39f0, (u64)0x408fffffffffffff,
        (u64)0x4090000000000000, (u64)0xc090c80000000000, (u64)0x3fe0000000000000,
        (u64)0xbfe0000000000000
    };
    i64 i6 = 0;
    for (i64 i = 0; i < 22; i += 1) { x64[{ i6 }] = f64_from_bits(sp64[i]); i6 += 1; }
    for (i64 i = 0; i < 245; i += 1) { x64[{ i6 }] = -750.0 + (f64)i * (1500.0 / 244.0); i6 += 1; }
    for (i64 i = 0; i < 245; i += 1) { x64[{ i6 }] = -2.0 + (f64)i * (4.0 / 244.0); i6 += 1; }

    if (!verify_f64("fma", &k_fma(&cpu, &x64), &k_fma(gpu, &x64), 0)) { return 87; }
    if (!verify_f64("exp", &k_exp(&cpu, &x64), &k_exp(gpu, &x64), 1)) { return 26; }
    if (!verify_f64("exp2", &k_exp2(&cpu, &x64), &k_exp2(gpu, &x64), 1)) { return 27; }
    if (!verify_f64("expm1", &k_expm1(&cpu, &x64), &k_expm1(gpu, &x64), 1)) { return 28; }
    if (!verify_f64("log", &k_log(&cpu, &x64), &k_log(gpu, &x64), 1)) { return 29; }
    if (!verify_f64("log2", &k_log2(&cpu, &x64), &k_log2(gpu, &x64), 1)) { return 30; }
    if (!verify_f64("log10", &k_log10(&cpu, &x64), &k_log10(gpu, &x64), 1)) { return 31; }
    if (!verify_f64("log1p", &k_log1p(&cpu, &x64), &k_log1p(gpu, &x64), 1)) { return 32; }
    if (!verify_f64("tanh", &k_tanh(&cpu, &x64), &k_tanh(gpu, &x64), 2)) { return 33; }
    if (!verify_f64("sinh", &k_sinh(&cpu, &x64), &k_sinh(gpu, &x64), 2)) { return 34; }
    if (!verify_f64("cosh", &k_cosh(&cpu, &x64), &k_cosh(gpu, &x64), 2)) { return 35; }
    if (!verify_f64("asinh", &k_asinh(&cpu, &x64), &k_asinh(gpu, &x64), 2)) { return 36; }
    if (!verify_f64("acosh", &k_acosh(&cpu, &x64), &k_acosh(gpu, &x64), 2)) { return 37; }
    if (!verify_f64("atanh", &k_atanh(&cpu, &x64), &k_atanh(gpu, &x64), 2)) { return 38; }
    if (!verify_f64("cbrt", &k_cbrt(&cpu, &x64), &k_cbrt(gpu, &x64), 2)) { return 39; }
    if (!verify_f64("atan", &k_atan(&cpu, &x64), &k_atan(gpu, &x64), 2)) { return 40; }
    if (!verify_f64("asin", &k_asin(&cpu, &x64), &k_asin(gpu, &x64), 2)) { return 41; }
    if (!verify_f64("acos", &k_acos(&cpu, &x64), &k_acos(gpu, &x64), 2)) { return 42; }
    if (!verify_f64("sin", &k_sin(&cpu, &x64), &k_sin(gpu, &x64), 1)) { return 65; }
    if (!verify_f64("cos", &k_cos(&cpu, &x64), &k_cos(gpu, &x64), 1)) { return 66; }
    if (!verify_f64("tan", &k_tan(&cpu, &x64), &k_tan(gpu, &x64), 1)) { return 67; }
    if (!verify_f64("rint", &k_rint(&cpu, &x64), &k_rint(gpu, &x64), 0)) { return 43; }

    // Dedicated f64 trig vector: IEEE-754 specials, subnormals, quadrant edges,
    // Cody-Waite/Payne-Hanek crossover at 2^20, huge powers up to 2^1023/DBL_MAX,
    // dense sweeps, and full-exponent pseudo-random sweep checked at <= 1 ULP vs CPU libm.
    i64 NT64 = 1024;
    Tensor<f64, 1> t64 = Tensor<f64, 1>.zeros({ NT64 });
    u64[41] trig_sp64 = {
        (u64)0x0000000000000000, (u64)0x8000000000000000,
        (u64)0x7ff0000000000000, (u64)0xfff0000000000000, (u64)0x7ff8000000000000,
        (u64)0x0000000000000001, (u64)0x8000000000000001,
        (u64)0x000fffffffffffff, (u64)0x0010000000000000,
        (u64)0x3e40000000000000, (u64)0xbe40000000000000,
        (u64)0x3fe921fb54442d17, (u64)0x3fe921fb54442d18, (u64)0x3fe921fb54442d19,
        (u64)0x3ff921fb54442d17, (u64)0x3ff921fb54442d18, (u64)0x3ff921fb54442d19,
        (u64)0x400921fb54442d18, (u64)0xc00921fb54442d18,
        (u64)0x40816d0fc2ed4544, (u64)0x4103f0be944cf159, (u64)0x412fffff538b89f6,
        (u64)0x412fffffffffffff, (u64)0x4130000000000000, (u64)0x4130000000000001,
        (u64)0xc12fffffffffffff, (u64)0xc130000000000000, (u64)0xc130000000000001,
        (u64)0x4330000000000000, (u64)0x43d921fb54442d18, (u64)0x4630000000000000,
        (u64)0x52c6293d08564883, (u64)0x5f30000000000000,
        (u64)0x7506ac5b262ca1fe, (u64)0x7506ac5b262ca200,
        (u64)0x7e70000000000000, (u64)0x7fe0000000000000,
        (u64)0x7feffffffffffffe, (u64)0x7fefffffffffffff,
        (u64)0xffeffffffffffffe, (u64)0xffefffffffffffff
    };
    i64 ti = 0;
    for (i64 i = 0; i < 41; i += 1) { t64[{ ti }] = f64_from_bits(trig_sp64[i]); ti += 1; }
    for (i64 i = 0; i < 300; i += 1) { t64[{ ti }] = -10.0 + (f64)i * (20.0 / 299.0); ti += 1; }
    for (i64 i = 0; i < 80; i += 1) { t64[{ ti }] = 1048570.0 + (f64)i * (12.0 / 79.0); ti += 1; }
    u64 rng64 = (u64)0x9e3779b97f4a7c15;
    while (ti < NT64) {
        rng64 = rng64 * (u64)6364136223846793005 + (u64)1442695040888963407;
        t64[{ ti }] = f64_from_bits(rng64);
        ti += 1;
    }
    if (!verify_f64("sin_full", &k_sin(&cpu, &t64), &k_sin(gpu, &t64), 1)) { return 68; }
    if (!verify_f64("cos_full", &k_cos(&cpu, &t64), &k_cos(gpu, &t64), 1)) { return 69; }
    if (!verify_f64("tan_full", &k_tan(&cpu, &t64), &k_tan(gpu, &t64), 1)) { return 70; }

    // Extreme huge-argument cancellation (Kahan/Ng 61-bit & 58-bit worst cases,
    // 2^1023, and DBL_MAX): checked at 0 ULP directly against 500-digit exact
    // references (host glibc 2.42 libm is 2-14 ULP off on the 58-61 bit cases).
    Tensor<f64, 1> kh = Tensor<f64, 1>.zeros({ 5 });
    kh[{ 0 }] = f64_from_bits((u64)0x7506ac5b262ca1ff); // +6381956970095103 * 2^797
    kh[{ 1 }] = f64_from_bits((u64)0xf506ac5b262ca1ff); // -6381956970095103 * 2^797
    kh[{ 2 }] = f64_from_bits((u64)0x7536ac5b262ca1ff); // +6381956970095103 * 2^800
    kh[{ 3 }] = f64_from_bits((u64)0x7fe0000000000000); // 2^1023
    kh[{ 4 }] = f64_from_bits((u64)0x7fefffffffffffff); // DBL_MAX
    let gs_kh = k_sin(gpu, &kh);
    let gc_kh = k_cos(gpu, &kh);
    let gt_kh = k_tan(gpu, &kh);
    if (f64_bits(gs_kh[{ 0 }]) != (u64)0x3ff0000000000000) { return 71; }
    if (f64_bits(gc_kh[{ 0 }]) != (u64)0xbc214ae72e6ba22f) { return 72; }
    if (f64_bits(gt_kh[{ 0 }]) != (u64)0xc3bd9ba9a7975636) { return 73; }
    if (f64_bits(gs_kh[{ 1 }]) != (u64)0xbff0000000000000) { return 74; }
    if (f64_bits(gc_kh[{ 1 }]) != (u64)0xbc214ae72e6ba22f) { return 75; }
    if (f64_bits(gt_kh[{ 1 }]) != (u64)0x43bd9ba9a7975636) { return 76; }
    if (f64_bits(gs_kh[{ 2 }]) != (u64)0x3c514ae72e6ba22f) { return 77; }
    if (f64_bits(gc_kh[{ 2 }]) != (u64)0x3ff0000000000000) { return 78; }
    if (f64_bits(gt_kh[{ 2 }]) != (u64)0x3c514ae72e6ba22f) { return 79; }
    if (f64_bits(gs_kh[{ 3 }]) != (u64)0x3fe205248cbdb760) { return 80; }
    if (f64_bits(gc_kh[{ 3 }]) != (u64)0xbfea719f26c232bf) { return 81; }
    if (f64_bits(gt_kh[{ 3 }]) != (u64)0xbfe5ce6b4c0d02a3) { return 82; }
    if (f64_bits(gs_kh[{ 4 }]) != (u64)0x3f7452fc98b34e97) { return 83; }
    if (f64_bits(gc_kh[{ 4 }]) != (u64)0xbfefffe62ecfab75) { return 84; }
    if (f64_bits(gt_kh[{ 4 }]) != (u64)0xbf74530cfe729484) { return 85; }

    f64[12] b64 = {
        0.0, -0.0, 1.0, -1.0, 2.0, -2.0, 0.5, -0.5,
        f64_from_bits((u64)0x3ff0000000000001), f64_from_bits((u64)0x7ff0000000000000),
        f64_from_bits((u64)0xfff0000000000000), f64_from_bits((u64)0x7ff8000000000000)
    };
    Tensor<f64, 1> bx64 = Tensor<f64, 1>.zeros({ 151 });
    Tensor<f64, 1> by64 = Tensor<f64, 1>.zeros({ 151 });
    i64 b6 = 0;
    for (i64 i = 0; i < 12; i += 1) {
        for (i64 j = 0; j < 12; j += 1) {
            bx64[{ b6 }] = b64[i];
            by64[{ b6 }] = b64[j];
            b6 += 1;
        }
    }
    bx64[{ 144 }] = f64_from_bits((u64)0x3ff0000000000001); by64[{ 144 }] = 1000000000000000.0;
    bx64[{ 145 }] = 2.0; by64[{ 145 }] = -1074.0;
    bx64[{ 146 }] = -1.0; by64[{ 146 }] = 9007199254740991.0;
    bx64[{ 147 }] = -1.0; by64[{ 147 }] = 9007199254740992.0;
    bx64[{ 148 }] = f64_from_bits((u64)0x7fefffffffffffff); by64[{ 148 }] = 1.0;
    bx64[{ 149 }] = 3.25; by64[{ 149 }] = -7.5;
    bx64[150] = 1.4084196810577205; by64[150] = 976.9039573680225;
    let powers = k_pow(gpu, &bx64, &by64);
    if (!verify_f64("pow", &k_pow(&cpu, &bx64, &by64), &powers, 2)) { return 44; }
    // High-precision reference evaluated at the exact binary64 inputs.
    if (f64_ulp_diff(powers[150], f64_from_bits((u64)0x5e19634575348b94)) > 2) { return 86; }
    if (!verify_f64("hypot", &k_hypot(&cpu, &bx64, &by64), &k_hypot(gpu, &bx64, &by64), 1)) { return 45; }
    if (!verify_f64("atan2", &k_atan2(&cpu, &bx64, &by64), &k_atan2(gpu, &bx64, &by64), 1)) { return 46; }
    bx64[144] = -7.0; by64[144] = 2.0;
    bx64[145] = 5.0; by64[145] = -2.0;
    by64[148] = f64_from_bits((u64)3);
    if (!verify_f64("fmod", &k_fmod(&cpu, &bx64, &by64), &k_fmod(gpu, &bx64, &by64), 0)) { return 63; }
    if (!verify_f64("remainder", &k_remainder(&cpu, &bx64, &by64), &k_remainder(gpu, &bx64, &by64), 0)) { return 64; }

    // lrint/lround f32 + f64 exact match
    Tensor<f32, 1> r32 = Tensor<f32, 1>.zeros({ 6 });
    r32[{ 0 }] = -2.5; r32[{ 1 }] = -1.5; r32[{ 2 }] = -0.5;
    r32[{ 3 }] = 0.5;  r32[{ 4 }] = 1.5;  r32[{ 5 }] = 2.5;
    let clr32 = k_lrintf(&cpu, &r32); let glr32 = k_lrintf(gpu, &r32);
    let clo32 = k_lroundf(&cpu, &r32); let glo32 = k_lroundf(gpu, &r32);
    Tensor<f64, 1> r64 = Tensor<f64, 1>.zeros({ 6 });
    r64[{ 0 }] = -2.5; r64[{ 1 }] = -1.5; r64[{ 2 }] = -0.5;
    r64[{ 3 }] = 0.5;  r64[{ 4 }] = 1.5;  r64[{ 5 }] = 2.5;
    let clr64 = k_lrint(&cpu, &r64); let glr64 = k_lrint(gpu, &r64);
    let clo64 = k_lround(&cpu, &r64); let glo64 = k_lround(gpu, &r64);
    for (i64 i = 0; i < 6; i += 1) {
        if (clr32[{ i }] != glr32[{ i }] || clo32[{ i }] != glo32[{ i }]) { return 47; }
        if (clr64[{ i }] != glr64[{ i }] || clo64[{ i }] != glo64[{ i }]) { return 48; }
    }
    return 0;
}
"#;
    project.write("main.ag", source);
    let (build, bin) = project.build(&["--leak-check"]);
    assert_success(&build, "build");
    // Exercise lazy loading of the JIT compiler even on a warm driver cache.
    let run = Command::new(bin).env("CUDA_CACHE_DISABLE", "1").output().unwrap();
    if run.status.code() == Some(99) {
        eprintln!("SKIP: CUDA device unavailable, GPU math accuracy was not checked");
        return;
    }
    assert_success(&run, "nvptx device math GPU accuracy test");
}

#[test]
fn const_safe_struct_checks_specialized_type_arguments() {
    // 1. Imported #[safe] const-generic Tensor<i32*, 1> must still fail Send
    //    checking in both cached and uncached builds.
    let ptr_src = r#"
import std.kernel;
void eat(Tensor<i32*, 1> _t) {}
i32 main() {
    let t = Tensor<i32*, 1>.zeros({ 4 });
    let task = launch eat(move t);
    wait task;
    return 0;
}
"#;
    for cached in [false, true] {
        let project = KernelProject::new("tensor_send_ptr");
        project.write("main.ag", ptr_src);
        let build = if cached {
            project.agc(&["build", "main.ag", "--no-progress", "-o", "app"])
        } else {
            project.build(&[]).0
        };
        assert!(
            !build.status.success(),
            "Tensor<i32*, 1> must not be Send (cached={cached})"
        );
        let err = String::from_utf8_lossy(&build.stderr);
        assert!(
            err.contains("is not Send"),
            "expected 'is not Send' diagnostic (cached={cached}), got: {err}"
        );
    }

    // 2. Local #[safe] const-generic struct rejects non-Send T and accepts Send T.
    let local_bad = KernelProject::new("const_safe_local_bad");
    local_bad.write(
        "main.ag",
        r#"
#[safe]
struct SafeSlot<T, const i64 N> {
    void* raw;
}
void eat(SafeSlot<i32*, 2> _s) {}
i32 main() {
    SafeSlot<i32*, 2> s = { .raw = (void*)0 };
    let task = launch eat(move s);
    wait task;
    return 0;
}
"#,
    );
    let (build, _) = local_bad.build(&[]);
    assert!(!build.status.success(), "SafeSlot<i32*, 2> must not be Send");
    assert!(
        String::from_utf8_lossy(&build.stderr).contains("is not Send"),
        "expected 'is not Send', got: {}",
        String::from_utf8_lossy(&build.stderr)
    );

    let local_ok = KernelProject::new("const_safe_local_ok");
    local_ok.write(
        "main.ag",
        r#"
#[safe]
struct SafeSlot<T, const i64 N> {
    void* raw;
}
i64 eat(SafeSlot<i32, 2> _s) { return 7; }
i32 main() {
    SafeSlot<i32, 2> s = { .raw = (void*)0 };
    let task = launch eat(move s);
    return (wait task == 7) ? 0 : 1;
}
"#,
    );
    let (build, bin) = local_ok.build(&["--leak-check"]);
    assert_success(&build, "build SafeSlot<i32, 2>");
    assert_success(&Command::new(bin).output().unwrap(), "run SafeSlot<i32, 2>");

    // 3. Concurrent launches on two distinct backends sharing two `&Tensor` inputs
    //    in opposite parameter orders verify ascending-order pinning and safe
    //    cross-device migration without UAF, deadlock, or leaks.
    let concurrent = KernelProject::new("tensor_send_concurrent_backends");
    concurrent.write(
        "main.ag",
        r#"
import std.kernel;
import std.mem.alloc;
import std.mem.memory;
import std.result;

struct MockCtx {
    i64 tag;
}

Result<i64, KernelError> mock_alloc(void* _ctx, i64 bytes) {
    void* p = (void*)silver_rt_alloc_zeroed(bytes, 8);
    if (p == (void*)0) {
        return Result<i64, KernelError>.Err(KernelError.Device("oom"));
    }
    return Result<i64, KernelError>.Ok((i64)p);
}

void mock_free(void* _ctx, i64 ptr) {
    if (ptr != 0) {
        free((void*)ptr);
    }
}

Result<i64, KernelError> mock_zero(void* _ctx, i64 ptr, i64 bytes) {
    u8* dst = (u8*)ptr;
    for (i64 i = 0; i < bytes; i += 1) {
        dst[i] = (u8)0;
    }
    return Result<i64, KernelError>.Ok((i64)0);
}

Result<i64, KernelError> mock_upload(void* _ctx, i64 dst, const void* src, i64 bytes) {
    silver_rt_memcpy((u8*)dst, (u8*)src, bytes);
    return Result<i64, KernelError>.Ok((i64)0);
}

Result<i64, KernelError> mock_download(void* _ctx, void* dst, i64 src, i64 bytes) {
    silver_rt_memcpy((u8*)dst, (u8*)src, bytes);
    return Result<i64, KernelError>.Ok((i64)0);
}

Result<i64, KernelError> mock_submit(void* _ctx, KernelLaunch* job) {
    job.launched = true;
    i64** args = (i64**)job.args;
    i64* a = args[0];
    i64* b = args[1];
    i64* out = args[2];
    for (i64 i = 0; i < job.count; i += 1) {
        out[i] = a[i] + b[i];
    }
    return Result<i64, KernelError>.Ok(job.count);
}

void mock_noop(void* _ctx) {}

KernelBackend make_backend(MockCtx* ctx) {
    KernelBackend b;
    b.ctx = (void*)ctx;
    b.alloc_buf = mock_alloc;
    b.free_buf = mock_free;
    b.memset_zero = mock_zero;
    b.upload = mock_upload;
    b.download = mock_download;
    b.submit = mock_submit;
    b.retain = mock_noop;
    b.release = mock_noop;
    return b;
}

// Read-only while the workers run.
#[safe]
struct SharedBackend {
    KernelBackend* raw;
}

i64 run_worker(&Tensor<i64, 1> first, &Tensor<i64, 1> second, SharedBackend backend) {
    Device dev = Device.borrowed_backend(backend.raw);
    Tensor<i64, 1> out = Tensor<i64, 1>.zeros({ 64 });
    for (i64 iter = 0; iter < 40; iter += 1) {
        void*[3] slots = { (void*)0, (void*)0, (void*)0 };
        KernelBuffer[3] bufs;
        bufs[0].buf = first.kernel_buf();
        bufs[0].slot = &slots[0];
        bufs[0].output = false;
        bufs[0].full_overwrite = false;
        bufs[1].buf = second.kernel_buf();
        bufs[1].slot = &slots[1];
        bufs[1].output = false;
        bufs[1].full_overwrite = false;
        bufs[2].buf = out.kernel_buf();
        bufs[2].slot = &slots[2];
        bufs[2].output = true;
        bufs[2].full_overwrite = true;
        KernelLaunch job;
        job.module = ".version 8.0";
        job.static_module = false;
        job.entry = "sum";
        job.args = (void*)&slots[0];
        job.args_bytes = 24;
        job.count = 64;
        job.buffers = &bufs[0];
        job.buffer_count = 3;
        job.launched = false;
        if (dev.run(&job).is_err()) {
            return 1;
        }
        if (out[0] != 15 || out[63] != 15) {
            return 2;
        }
    }
    return 0;
}

i32 main() {
    // The tensors free their device memory through the backend that used them
    // last, so both backends outlive them.
    MockCtx ctx1 = { .tag = 1 };
    MockCtx ctx2 = { .tag = 2 };
    KernelBackend backend1 = make_backend(&ctx1);
    KernelBackend backend2 = make_backend(&ctx2);
    SharedBackend shared1 = { .raw = &backend1 };
    SharedBackend shared2 = { .raw = &backend2 };
    let a = Tensor<i64, 1>.full({ 64 }, 10);
    let b = Tensor<i64, 1>.full({ 64 }, 5);
    // Opposite argument order exercises ascending-address lock ordering.
    let t1 = launch run_worker(&a, &b, move shared1);
    let t2 = launch run_worker(&b, &a, move shared2);
    if (wait t1 != 0 || wait t2 != 0) {
        return 1;
    }
    return 0;
}
"#,
    );
    let (build, bin) = concurrent.build(&["--leak-check"]);
    assert_success(&build, "build concurrent backends test");
    assert_success(
        &Command::new(bin).output().unwrap(),
        "run concurrent backends test",
    );
}

#[test]
fn kernel_calls_imported_non_generic_helpers_in_cached_builds() {
    // 1. Transitive cached cross-module non-generic helpers, methods,
    //    imported constant arrays, libm math inside an imported helper,
    //    and abort() lowering to PTX trap.
    let project = KernelProject::new("cached-cross-mod-helpers");
    project.write(
        "leaf.ag",
        r#"
import std.math;
import std.mem.memory;

const f32[4] LEAF_WEIGHTS = { 1.0, 2.0, 3.0, 4.0 };

f32 leaf_scale(f32 x, i64 idx) {
    if (idx < 0 || idx >= 4) {
        abort();
    }
    return sqrtf(x) * LEAF_WEIGHTS[idx];
}
"#,
    );
    project.write(
        "mid.ag",
        r#"
import leaf;

struct Vec2 {
    f32 x;
    f32 y;
}

impl Vec2 {
    f32 combine(&self, i64 idx) {
        return leaf_scale(self.x, idx) + self.y;
    }
}

f32 mid_eval(f32 x, f32 y, i64 idx) {
    Vec2 v = { .x = x, .y = y };
    return v.combine(idx);
}
"#,
    );
    project.write(
        "main.ag",
        r#"
import std.kernel;
import std.kernel.cuda;
import mid;

#[kernel]
f32 compute(Kernel<1> k, Input<f32, 1> src) {
    i64 i = k.axis(0);
    return mid_eval(src[k], 1.5, i % 4);
}

i32 main() {
    let x = Tensor<f32, 1>.zeros({ 4 });
    x[0] = 4.0;
    x[1] = 9.0;
    x[2] = 16.0;
    x[3] = 25.0;

    let cpu = Device.cpu();
    let cpu_out = compute(&cpu, &x);
    // sqrt(4)*1+1.5 = 3.5, sqrt(9)*2+1.5 = 7.5, sqrt(16)*3+1.5 = 13.5, sqrt(25)*4+1.5 = 21.5
    if (cpu_out[0] != 3.5 || cpu_out[1] != 7.5 || cpu_out[2] != 13.5 || cpu_out[3] != 21.5) {
        return 1;
    }

    if (CudaDevice.count() > 0) {
        let cuda = CudaDevice.open(0).unwrap();
        let gpu_out = compute(cuda.device(), &x);
        if (gpu_out[0] != 3.5 || gpu_out[1] != 7.5 || gpu_out[2] != 13.5 || gpu_out[3] != 21.5) {
            return 2;
        }
    }
    return 0;
}
"#,
    );
    // First cached build compiles leaf.ag and mid.ag into .agm+.o; second build
    // exercises warm cache hits.
    for pass in ["cold-cache", "warm-cache"] {
        let build = project.agc(&["build", "main.ag", "--no-progress", "-o", "app"]);
        assert_success(&build, &format!("cached build ({pass})"));
        let run = project.run(&[]);
        assert_success(&run, &format!("run cached cross-mod helpers ({pass})"));
    }

    // 2. Imported non-generic helper touching a mutable global must still fail
    //    device validation in cached builds.
    let bad_global = KernelProject::new("cached-helper-mutable-global");
    bad_global.write(
        "bad_mod.ag",
        r#"
i32 counter = 1;
i32 read_counter() {
    counter += 1;
    return counter;
}
"#,
    );
    bad_global.write(
        "main.ag",
        r#"
import std.kernel;
import bad_mod;
#[kernel]
i32 bad(Kernel<1> k, Input<i32, 1> src) {
    return src[k] + read_counter();
}
i32 main() {
    let dev = Device.cpu();
    let x = Tensor<i32, 1>.zeros({ 2 });
    let y = bad(&dev, &x);
    return y[0];
}
"#,
    );
    let build = bad_global.agc(&["build", "main.ag", "--no-progress", "-o", "app"]);
    assert!(
        !build.status.success(),
        "cached helper accessing mutable global must be rejected"
    );
    let err = text(&build.stderr);
    assert!(
        err.contains("mutable global"),
        "expected mutable global diagnostic, got: {err}"
    );

    // 3. Imported non-generic helper calling a host-only extern must still fail
    //    device validation in cached builds.
    let bad_extern = KernelProject::new("cached-helper-host-extern");
    bad_extern.write(
        "host_mod.ag",
        r#"
extern "C" i32 puts(str s);
i32 noisy(i32 x) {
    puts("hi");
    return x;
}
"#,
    );
    bad_extern.write(
        "main.ag",
        r#"
import std.kernel;
import host_mod;
#[kernel]
i32 bad(Kernel<1> k, Input<i32, 1> src) {
    return noisy(src[k]);
}
i32 main() {
    let dev = Device.cpu();
    let x = Tensor<i32, 1>.zeros({ 2 });
    let y = bad(&dev, &x);
    return y[0];
}
"#,
    );
    let build = bad_extern.agc(&["build", "main.ag", "--no-progress", "-o", "app"]);
    assert!(
        !build.status.success(),
        "cached helper calling host extern must be rejected"
    );
    let err = text(&build.stderr);
    assert!(
        err.contains("unsupported host or external function"),
        "expected unsupported external function diagnostic, got: {err}"
    );
}

#[test]
fn kernel_math_float_classification_predicates() {
    let project = KernelProject::new("math-float-predicates");
    project.write(
        "main.ag",
        r#"
import std.kernel;
import std.kernel.cuda;
import std.math;

#[kernel]
i32 classify_f64(Kernel<1> k, Input<f64, 1> src) {
    f64 v = src[k];
    i32 bits = 0;
    if (is_nan(v)) { bits = bits | 1; }
    if (is_inf(v)) { bits = bits | 2; }
    if (is_finite(v)) { bits = bits | 4; }
    return bits;
}

#[kernel]
i32 classify_f32(Kernel<1> k, Input<f32, 1> src) {
    f32 v = src[k];
    i32 bits = 0;
    if (is_nan(v)) { bits = bits | 1; }
    if (is_inf(v)) { bits = bits | 2; }
    if (is_finite(v)) { bits = bits | 4; }
    return bits;
}

i32 check_results(&Tensor<i32, 1> out) {
    // 0: 0.0 (finite=4), 1: -0.0 (finite=4), 2: 1.5 (finite=4),
    // 3: subnormal (finite=4), 4: +inf (inf=2), 5: -inf (inf=2),
    // 6: +nan (nan=1), 7: -nan (nan=1)
    if (out[0] != 4 || out[1] != 4 || out[2] != 4 || out[3] != 4) { return 1; }
    if (out[4] != 2 || out[5] != 2) { return 2; }
    if (out[6] != 1 || out[7] != 1) { return 3; }
    return 0;
}

i32 main() {
    // Host literal & typed checks
    f64 z64 = 0.0;
    f64 p_inf64 = 1.0 / z64;
    f64 n_inf64 = -1.0 / z64;
    f64 nan64 = z64 / z64;
    f64 n_nan64 = -nan64;

    if (is_nan(0.0) || is_inf(0.0) || !is_finite(0.0)) { return 10; }
    if (!is_nan(nan64) || is_inf(nan64) || is_finite(nan64)) { return 11; }
    if (!is_nan(n_nan64) || is_inf(n_nan64) || is_finite(n_nan64)) { return 12; }
    if (is_nan(p_inf64) || !is_inf(p_inf64) || is_finite(p_inf64)) { return 13; }
    if (is_nan(n_inf64) || !is_inf(n_inf64) || is_finite(n_inf64)) { return 14; }
    f64 sub64 = exp(-715.0);
    f64 big64 = exp(700.0);
    if (!is_finite(-0.0) || !is_finite(sub64) || !is_finite(big64)) { return 15; }

    f32 z32 = 0.0;
    f32 p_inf32 = (f32)1.0 / z32;
    f32 n_inf32 = (f32)(-1.0) / z32;
    f32 nan32 = z32 / z32;
    f32 n_nan32 = -nan32;
    f32 sub32 = expf((f32)(-95.0));
    f32 big32 = expf((f32)85.0);

    if (!is_nan(nan32) || is_inf(nan32) || is_finite(nan32)) { return 20; }
    if (!is_nan(n_nan32) || is_inf(n_nan32) || is_finite(n_nan32)) { return 21; }
    if (is_nan(p_inf32) || !is_inf(p_inf32) || is_finite(p_inf32)) { return 22; }
    if (is_nan(n_inf32) || !is_inf(n_inf32) || is_finite(n_inf32)) { return 23; }
    if (!is_finite((f32)(-0.0)) || !is_finite(sub32) || !is_finite(big32)) { return 24; }

    let x64 = Tensor<f64, 1>.zeros({ 8 });
    x64[0] = 0.0;
    x64[1] = -0.0;
    x64[2] = 1.5;
    x64[3] = sub64;
    x64[4] = p_inf64;
    x64[5] = n_inf64;
    x64[6] = nan64;
    x64[7] = n_nan64;

    let x32 = Tensor<f32, 1>.zeros({ 8 });
    x32[0] = (f32)0.0;
    x32[1] = (f32)(-0.0);
    x32[2] = (f32)1.5;
    x32[3] = sub32;
    x32[4] = p_inf32;
    x32[5] = n_inf32;
    x32[6] = nan32;
    x32[7] = n_nan32;

    let cpu = Device.cpu();
    let cpu64 = classify_f64(&cpu, &x64);
    let cpu32 = classify_f32(&cpu, &x32);
    if (check_results(&cpu64) != 0) { return 30; }
    if (check_results(&cpu32) != 0) { return 31; }

    if (CudaDevice.count() > 0) {
        let cuda = CudaDevice.open(0).unwrap();
        let gpu64 = classify_f64(cuda.device(), &x64);
        let gpu32 = classify_f32(cuda.device(), &x32);
        if (check_results(&gpu64) != 0) { return 40; }
        if (check_results(&gpu32) != 0) { return 41; }
    }
    return 0;
}
"#,
    );

    // Uncached -O0
    let (build, _) = project.build(&[]);
    assert_success(&build, "uncached -O0 build failed");
    let run = project.run(&[]);
    assert_success(&run, "uncached -O0 run failed");

    // Cached -O2 (verifies LLVM optimization preserves IEEE NaN/Inf classification)
    let build_opt = project.agc(&["build", "main.ag", "-O2", "--no-progress", "-o", "app"]);
    assert_success(&build_opt, "cached -O2 build failed");
    let run_opt = project.run(&[]);
    assert_success(&run_opt, "cached -O2 run failed");
}

#[test]
fn accumulators_keep_every_concurrent_update() {
    let project = KernelProject::new("accum");
    // The kernels live in their own module, so cached builds specialize them
    // from its interface.
    project.write(
        "accums.ag",
        r#"
import std.kernel;

#[kernel]
void histogram(Kernel<1> k, Input<u32, 1> src, Accum<i64, 1> bins) {
    bins.add({ src[k] }, 1);
}

#[kernel]
void total<T{Copy, Accumulate}, const i64 D>(Kernel<D> k, Input<T, D> src, Accum<T, 1> to) {
    to.add({ 0 }, src[k]);
}

#[kernel]
void extent<T{Copy, Accumulate}>(Kernel<1> k, Input<T, 1> src, Accum<T, 1> low, Accum<T, 1> high) {
    low.min({ 0 }, src[k]);
    high.max({ 0 }, src[k]);
}

#[kernel]
f32 doubled(Kernel<2> k, Input<f32, 2> src, Accum<f64, 2> rows) {
    rows.add({ k.row(), 0 }, src[k]);
    return src[k] * 2.0;
}

#[kernel]
void pairs(Kernel<1> k, Input<i64, 1> a, Input<i64, 1> b, Accum<i64, 1> to) {
    to.add({ 0 }, a[k] * b[k]);
}
"#,
    );
    project.write(
        "main.ag",
        r#"
import std.kernel;
import std.kernel.cuda;
import accums;

bool one<T{Copy, Numeric}>(&Tensor<T, 1> t, T expected) { return t[0] == expected; }

// Every value but `odd` repeats, so workers contend for the single element.
bool extremes<T{Copy, Accumulate, Numeric}>(&Device dev, T most, T odd, T start, T low, T high) {
    let src = Tensor<T, 1>.full({ 5000 }, most);
    src[4321] = odd;
    let lowest = Tensor<T, 1>.full({ 1 }, start);
    let highest = Tensor<T, 1>.full({ 1 }, start);
    extent(dev, &src, &mut lowest, &mut highest);
    return one(&lowest, low) && one(&highest, high);
}

i32 check(&Device dev) {
    // Few bins (private copies on a CPU) and more bins than invocations.
    i64 sizes[2] = { 7, 20000 };
    for (i64 s = 0; s < 2; s += 1) {
        let src = Tensor<u32, 1>.zeros({ 10000 });
        for (i64 i = 0; i < 10000; i += 1) { src[i] = (u32)(i % 7); }
        let bins = Tensor<i64, 1>.zeros({ sizes[s] });
        bins[6] = 5;
        histogram(dev, &src, &mut bins);
        histogram(dev, &src, &mut bins);
        // A GPU keeps the bins resident between launches.
        if (!dev.is_cpu() && (bins.uploads() != 1 || bins.downloads() != 0)) { return 1; }
        i64 seen = 0;
        for (i64 b = 0; b < sizes[s]; b += 1) { seen += bins[b]; }
        if (seen != 20005 || bins[0] != 2858 || bins[6] != 2861) { return 2; }
    }

    let ones = Tensor<i32, 2>.full({ 100, 100 }, -3);
    let sum = Tensor<i32, 1>.full({ 1 }, 7);
    total(dev, &ones, &mut sum);
    if (sum[0] != -29993) { return 3; }
    // Integer sums wrap.
    let big = Tensor<u32, 1>.full({ 1200 }, (u32)4000000000);
    let wrapped = Tensor<u32, 1>.zeros({ 1 });
    total(dev, &big, &mut wrapped);
    if (wrapped[0] != (u32)2521530368) { return 4; }
    let halves = Tensor<f32, 1>.full({ 4096 }, (f32)0.5);
    let half_sum = Tensor<f32, 1>.zeros({ 1 });
    total(dev, &halves, &mut half_sum);
    if (half_sum[0] != (f32)2048.0) { return 5; }

    f64 zero = 0.0;
    f64 nan = zero / zero;
    f64 inf = 1.0 / zero;
    if (!extremes<i32>(dev, -5, 7, 1, -5, 7)) { return 10; }
    if (!extremes<i64>(dev, -5000000000, 7, 1, -5000000000, 7)) { return 11; }
    if (!extremes<u32>(dev, 5, (u32)4294967295, 6, 5, (u32)4294967295)) { return 12; }
    if (!extremes<u64>(dev, 5, (u64)18446744073709551615, 6, 5, (u64)18446744073709551615)) { return 13; }
    if (!extremes<f32>(dev, (f32)1.5, (f32)-2.25, (f32)0.5, (f32)-2.25, (f32)1.5)) { return 14; }
    if (!extremes<f64>(dev, 1.5, -inf, 0.5, -inf, 1.5)) { return 15; }
    // NaN wins from either side, once or repeatedly.
    if (!extremes<f64>(dev, 1.0, nan, 0.0, nan, nan)) { return 16; }
    if (!extremes<f64>(dev, 1.0, 2.0, nan, nan, nan)) { return 17; }
    if (!extremes<f32>(dev, (f32)1.0, (f32)nan, (f32)0.0, (f32)nan, (f32)nan)) { return 18; }
    // The zeros are ordered, although they compare equal.
    let zeros = Tensor<f64, 1>.zeros({ 5000 });
    zeros[17] = -0.0;
    let low = Tensor<f64, 1>.zeros({ 1 });
    let high = Tensor<f64, 1>.full({ 1 }, -0.0);
    extent(dev, &zeros, &mut low, &mut high);
    if (1.0 / low[0] != -inf || 1.0 / high[0] != inf) { return 19; }

    // Alongside a returned element.
    let grid = Tensor<f32, 2>.full({ 3, 1000 }, (f32)0.25);
    let rows = Tensor<f64, 2>.zeros({ 3, 1 });
    let twice = doubled(dev, &grid, &mut rows);
    if (twice[{ 2, 999 }] != (f32)0.5 || rows[{ 0, 0 }] != 250.0 || rows[{ 2, 0 }] != 250.0) { return 20; }

    // Without an output, the inputs define the grid.
    let a = Tensor<i64, 1>.full({ 600 }, 2);
    let b = Tensor<i64, 1>.full({ 600 }, 3);
    let c = Tensor<i64, 1>.full({ 601 }, 3);
    let dot = Tensor<i64, 1>.zeros({ 1 });
    if (try_pairs(dev, &a, &b, &mut dot).unwrap() != 600 || dot[0] != 3600) { return 21; }
    match try_pairs(dev, &a, &c, &mut dot) {
        Err(e): match e { ShapeMismatch: {}, _: { return 22; }, },
        Ok(_n): { return 23; },
    };
    Tensor<i64, 1>* alias = &a;
    match try_pairs(dev, &a, &b, &mut *alias) {
        Err(e): match e { AliasedBuffer: {}, _: { return 24; }, },
        Ok(_n): { return 25; },
    };
    let none = Tensor<i64, 1>.zeros({ 0 });
    if (try_pairs(dev, &none, &none, &mut dot).unwrap() != 0 || dot[0] != 3600) { return 26; }
    return 0;
}

i32 main() {
    let serial = Device.cpu_serial();
    i32 failed = check(&serial);
    if (failed != 0) { return failed; }
    let threads = Device.cpu_threads(8);
    failed = check(&threads);
    if (failed != 0) { return 50 + failed; }
    if (CudaDevice.count() > 0) {
        let cuda = CudaDevice.open(0).unwrap();
        failed = check(cuda.device());
        if (failed != 0) { return 100 + failed; }
    }
    return 0;
}
"#,
    );

    let (build, _) = project.build(&["--leak-check"]);
    assert_success(&build, "uncached accumulator build failed");
    assert_success(&project.run(&[]), "uncached accumulators failed");

    let build = project.agc(&["build", "main.ag", "-O2", "--no-progress", "-o", "app"]);
    assert_success(&build, "cached -O2 accumulator build failed");
    assert_success(&project.run(&[]), "cached -O2 accumulators failed");

    // Every update except a floating-point `min` or `max` is one instruction.
    let app = std::fs::read(project.root.join("app")).unwrap();
    let app = String::from_utf8_lossy(&app);
    for instruction in ["atom.global.add.u64", "atom.global.add.f32", "atom.global.min.s32", "atom.global.max.u64"] {
        assert!(app.contains(instruction), "PTX lacks {instruction}");
    }
}
