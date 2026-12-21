//! End-to-end tests for `std.kernel` structures, bounds, ownership, and
//! backend dispatch on stage0.

use std::path::{Path, PathBuf};
use std::process::{Command, Output};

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

    fn build(&self, extra: &[&str]) -> (Output, PathBuf) {
        let bin = self.root.join("app");
        let _ = std::fs::remove_file(&bin);
        let checkout = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../..");
        let output = Command::new(&self.compiler)
            .current_dir(&self.root)
            .args(["build", "main.ag", "--no-cache", "--no-progress", "-o"])
            .arg(&bin)
            .arg("-I")
            .arg(&checkout)
            .args(extra)
            .output()
            .unwrap();
        (output, bin)
    }

    fn build_and_run(&self, source: &str, build_args: &[&str], run_args: &[&str]) -> Output {
        self.write("main.ag", source);
        let (build, bin) = self.build(build_args);
        assert!(
            build.status.success(),
            "build failed:\n{}",
            String::from_utf8_lossy(&build.stderr)
        );
        Command::new(&bin).args(run_args).output().unwrap()
    }
}

impl Drop for KernelProject {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.root);
    }
}

#[test]
fn std_kernel_types_dispatch_and_cleanup() {
    let project = KernelProject::new("core");
    let source = r#"
import std.kernel;
import std.ops;
import std.slice;
import std.string;

struct MockCtx {
    i64 calls;
    i64 last_count;
    i64 last_args_bytes;
    i64 last_buffers;
    str last_entry;
}

Result<i64, KernelError> mock_submit(void* raw_ctx, KernelLaunch* job) {
    MockCtx* ctx = (MockCtx*)raw_ctx;
    ctx.calls += 1;
    ctx.last_count = job.count;
    ctx.last_args_bytes = job.args_bytes;
    ctx.last_buffers = job.buffer_count;
    ctx.last_entry = job.entry;
    return Result.ok(job.count);
}

i64 error_tag(KernelError err) {
    return match err {
        ShapeMismatch : 1,
        InvalidSize(msg) : 2,
        NoDeviceCode : 3,
        WrongThread : 4,
        Device(msg) : 5,
    };
}

void write_scaled<const i64 D>(Kernel<D> k, Input<f32, D> src, Output<f32, D> dst, f32 gain) {
    dst.set(k, src.get(k.position) * gain);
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
    // Array value assignment, typed local init, and struct field init.
    if (copy_array_forms({ 3, 4 }) != 338) { return 1; }

    // 1D, 2D, 3D tensors, views, and grid round-trip.
    Tensor<i64, 1> v = Tensor<i64, 1>.new({ 4 });
    if (v.len() != 4 || v.bytes() != 32) { return 2; }
    if (!v.contains({ 3 }) || v.contains({ -1 }) || v.contains({ 4 })) { return 3; }
    v.set({ 2 }, 77);
    if (v.get({ 2 }) != 77 || v.get({ 0 }) != 0) { return 4; }

    Tensor<f32, 2> src = Tensor<f32, 2>.new({ 2, 3 });
    Tensor<f32, 2> dst = Tensor<f32, 2>.new({ 2, 3 });
    if (!kernel_shapes_equal(src.shape, dst.shape)) { return 5; }
    if (kernel_shapes_equal<2>({ 2, 3 }, { 3, 2 })) { return 6; }

    Kernel<2> grid = Kernel<2>.grid(dst.shape);
    if (grid.count() != 6) { return 7; }
    for (i64 i = 0; i < grid.count(); i += 1) {
        Kernel<2> k = grid.at(i);
        if (k.index() != i) { return 8; }
        src.set(k.position, (f32)(i + 1));
    }
    Input<f32, 2> iv = src.input();
    Output<f32, 2> ov = dst.output();
    if (iv.len() != 6 || ov.len() != 6) { return 9; }
    if (!iv.contains({ 1, 2 }) || iv.contains({ 2, 0 })) { return 10; }
    for (i64 i = 0; i < grid.count(); i += 1) {
        Kernel<2> k = grid.at(i);
        write_scaled(k, iv, ov, 2.0);
        if (ov.get(k) != (f32)((i + 1) * 2)) { return 11; }
    }
    if (dst.get({ 1, 2 }) != 12.0) { return 12; }

    // 3D row-major indexing.
    Tensor<i32, 3> cube = Tensor<i32, 3>.new({ 2, 3, 4 });
    Kernel<3> g3 = Kernel<3>.grid({ 2, 3, 4 });
    if (g3.count() != 24) { return 13; }
    Kernel<3> k3 = g3.at(19);
    // 19 = 1*(3*4) + 1*4 + 3 -> { 1, 1, 3 }
    if (k3.position[0] != 1 || k3.position[1] != 1 || k3.position[2] != 3 || k3.index() != 19) {
        return 14;
    }
    cube.set({ 1, 1, 3 }, 91);
    if (cube.get({ 1, 1, 3 }) != 91) { return 15; }

    // Zero-length axis: allocates sentinel, drops cleanly, count is 0.
    Tensor<f32, 2> empty = Tensor<f32, 2>.new({ 0, 4 });
    if (empty.len() != 0 || empty.bytes() != 0 || empty.contains({ 0, 0 })) { return 16; }
    Kernel<2> empty_grid = Kernel<2>.grid({ 0, 4 });
    if (empty_grid.count() != 0) { return 17; }

    // Device.cpu and Device.run boundary validation.
    Device cpu = Device.cpu();
    if (!cpu.is_cpu()) { return 18; }
    KernelLaunch job;
    job.module = ".version 8.0";
    job.entry = "scale_entry";
    job.args = (void*)0;
    job.args_bytes = 0;
    job.count = 6;
    job.buffers = (KernelBuffer*)0;
    job.buffer_count = 0;
    Result<i64, KernelError> r_cpu = cpu.run(&job);
    if (!r_cpu.is_err() || error_tag(r_cpu.unwrap_err()) != 5) { return 19; }

    MockCtx ctx;
    ctx.calls = 0;
    KernelBackend backend;
    backend.ctx = (void*)&ctx;
    backend.submit = mock_submit;
    Device gpu;
    gpu.backend = &backend;
    if (gpu.is_cpu()) { return 20; }

    // Null job.
    Result<i64, KernelError> r_null = gpu.run((KernelLaunch*)0);
    if (!r_null.is_err() || error_tag(r_null.unwrap_err()) != 5) { return 21; }

    // Negative count.
    job.count = -1;
    Result<i64, KernelError> r_neg = gpu.run(&job);
    if (!r_neg.is_err() || error_tag(r_neg.unwrap_err()) != 2) { return 22; }

    // Null buffer table with positive buffer_count.
    job.count = 6;
    job.buffer_count = 1;
    Result<i64, KernelError> r_buf = gpu.run(&job);
    if (!r_buf.is_err() || error_tag(r_buf.unwrap_err()) != 5) { return 23; }
    job.buffer_count = 0;

    // Null args with positive args_bytes.
    job.args_bytes = 8;
    Result<i64, KernelError> r_args = gpu.run(&job);
    if (!r_args.is_err() || error_tag(r_args.unwrap_err()) != 5) { return 24; }
    job.args_bytes = 0;

    // Empty grid succeeds without invoking backend.
    job.count = 0;
    Result<i64, KernelError> r_zero = gpu.run(&job);
    if (!r_zero.is_ok() || r_zero.unwrap() != 0 || ctx.calls != 0) { return 25; }

    // Missing device code.
    job.count = 6;
    job.module = "";
    Result<i64, KernelError> r_mod = gpu.run(&job);
    if (!r_mod.is_err() || error_tag(r_mod.unwrap_err()) != 3) { return 26; }

    // Empty entry name.
    job.module = ".version 8.0";
    job.entry = "";
    Result<i64, KernelError> r_ent = gpu.run(&job);
    if (!r_ent.is_err() || error_tag(r_ent.unwrap_err()) != 5) { return 27; }

    // Display formatting of KernelError variants.
    String formatted = String.new();
    KernelError d_err = KernelError.Device("CUDA_ERROR_OUT_OF_MEMORY");
    formatted.push_display(&d_err);
    if (formatted != "kernel device error: CUDA_ERROR_OUT_OF_MEMORY") { return 30; }

    // Valid launch reaches the backend with intact fields.
    i64 dummy_arg = 42;
    KernelBuffer buf_desc;
    buf_desc.slot = (void**)0;
    buf_desc.bytes = 24;
    buf_desc.output = true;
    job.entry = "scale_entry";
    job.args = (void*)&dummy_arg;
    job.args_bytes = 8;
    job.buffers = &buf_desc;
    job.buffer_count = 1;
    Result<i64, KernelError> r_ok = gpu.run(&job);
    if (!r_ok.is_ok() || r_ok.unwrap() != 6) { return 28; }
    if (ctx.calls != 1 || ctx.last_count != 6 || ctx.last_args_bytes != 8 || ctx.last_buffers != 1) {
        return 29;
    }

    return 0;
}
"#;
    let run = project.build_and_run(source, &["--leak-check"], &[]);
    assert!(
        run.status.success(),
        "exit={:?} stdout={} stderr={}",
        run.status.code(),
        String::from_utf8_lossy(&run.stdout),
        String::from_utf8_lossy(&run.stderr)
    );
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
            "expected one of: set(&mut",
        ),
    ] {
        let source = if body.starts_with("void bad") {
            let (helper, rest) = body.split_once('\n').unwrap();
            format!("import std.kernel;\nimport std.string;\n{helper}\ni32 main() {{ {rest} }}\n")
        } else {
            format!("import std.kernel;\nimport std.string;\ni32 main() {{ {body} }}\n")
        };
        project.write("main.ag", &source);
        let (output, _) = project.build(&[]);
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            !output.status.success() && stderr.contains(expected),
            "case `{body}`: {stderr}"
        );
    }
}

#[test]
fn std_kernel_aborts_on_invalid_shapes_and_out_of_bounds() {
    let project = KernelProject::new("aborts");
    let source = r#"
import std.kernel;
import std.args;

i32 main() {
    i64 which = 0;
    if (silver_argc() > 1) {
        i8** argv = silver_argv();
        which = (i64)(argv[1][0] - (i8)'0');
    }
    if (which == 1) {
        Kernel<2> g = Kernel<2>.grid({ -1, 2 });
        return (i32)g.count();
    }
    if (which == 2) {
        Kernel<2> g = Kernel<2>.grid({ 0, 2 });
        Kernel<2> k = g.at(0);
        return (i32)k.index();
    }
    if (which == 3) {
        Kernel<2> g = Kernel<2>.grid({ 2, 2 });
        Kernel<2> k = g.at(4);
        return (i32)k.index();
    }
    if (which == 4) {
        Tensor<f32, 1> t = Tensor<f32, 1>.new({ -1 });
        return (i32)t.len();
    }
    if (which == 5) {
        Tensor<f32, 2> t = Tensor<f32, 2>.new({ 2, 2 });
        return (i32)t.get({ 2, 0 });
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
        return (i32)g.count();
    }
    return 0;
}
"#;
    project.write("main.ag", source);
    let (build, bin) = project.build(&[]);
    assert!(
        build.status.success(),
        "build failed:\n{}",
        String::from_utf8_lossy(&build.stderr)
    );
    for case in ["1", "2", "3", "4", "5", "6", "7"] {
        let run = Command::new(&bin).arg(case).output().unwrap();
        assert!(
            !run.status.success(),
            "case {case} unexpectedly succeeded (status={:?})",
            run.status
        );
    }
}
