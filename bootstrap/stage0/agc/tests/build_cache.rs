//! A cached build must equal a fresh build. These tests change one build
//! input at a time and check that the next cached build is not reused from
//! the whole-build manifest and produces the same object and diagnostics as a
//! build with an empty cache. (`--no-cache` is no oracle: it inlines modules
//! that cached builds compile as separate units.)

use std::path::{Path, PathBuf};
use std::process::{Command, Output};

fn checkout() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("../../..")
}

fn text(bytes: &[u8]) -> std::borrow::Cow<'_, str> {
    String::from_utf8_lossy(bytes)
}

/// A command for `compiler` run from `project`.
fn agc(project: &Project, args: &[&str]) -> Command {
    let mut command = Command::new(&project.compiler);
    // Without it, a Silver installed on this machine supplies `std`.
    command.env("SILVER_SYSROOT", checkout()).current_dir(&project.root).args(args);
    command
}

/// Checks that the program at `bin` exits with `code`.
#[track_caller]
fn assert_exit(bin: &Path, code: i32, case: &str) {
    assert_eq!(Command::new(bin).status().unwrap().code(), Some(code), "{case}");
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

struct Project {
    root: PathBuf,
    compiler: PathBuf,
}

struct Build {
    success: bool,
    stderr: String,
    object: Option<Vec<u8>>,
}

impl Build {
    /// A reused build runs no frontend phase, so `--profile` reports none.
    fn reused(&self) -> bool {
        self.success && !self.stderr.contains("type check")
    }

    /// Diagnostics without the `--profile` report.
    fn diagnostics(&self) -> &str {
        // The report starts with an empty line, then the colored title.
        match self.stderr.find("=== Compiler Profile Report ===") {
            Some(title) => &self.stderr[..self.stderr[..title].rfind('\n').unwrap_or(0)],
            None => &self.stderr,
        }
    }
}

impl Project {
    fn new(name: &str) -> Self {
        let root = std::env::temp_dir().join(format!("agc-manifest-{name}-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&root);
        std::fs::create_dir_all(&root).unwrap();
        let project = Self { root, compiler: PathBuf::from(env!("CARGO_BIN_EXE_agc")) };
        project.write("helper.ag", "i32 helper_value() {\n    return 4;\n}\n");
        project.write(
            "main.ag",
            "import helper;\n\ni32 main() {\n    i32 unused = 3;\n    return helper_value();\n}\n",
        );
        project
    }

    fn path(&self, relative: &str) -> PathBuf {
        self.root.join(relative)
    }

    fn write(&self, relative: &str, text: &str) {
        let path = self.path(relative);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, text).unwrap();
    }

    fn compile(&self, compiler: &Path, cache: &[&str], args: &[&str]) -> Build {
        let output_path = self.path("out.o");
        let _ = std::fs::remove_file(&output_path);
        // Import std from this checkout, not an installed copy (none on a
        // fresh Windows box, possibly stale elsewhere). A project-local
        // `std/` still wins: the project root is searched first.
        let output = Command::new(compiler)
            .current_dir(&self.root)
            .args(["build", "main.ag", "-c", "-o", "out.o", "--no-progress", "--profile"])
            .arg("-I")
            .arg(checkout())
            .args(cache)
            .args(args)
            .output()
            .unwrap();
        Build {
            success: output.status.success(),
            stderr: text(&output.stderr).into_owned(),
            object: std::fs::read(&output_path).ok(),
        }
    }

    fn program(&self, name: &str) -> PathBuf {
        self.path(name).with_extension(std::env::consts::EXE_EXTENSION)
    }

    /// Builds `main.ag` with `args` into the program `name`, replacing an old one.
    fn link(&self, args: &[&str], name: &str) -> (Output, PathBuf) {
        let bin = self.program(name);
        let _ = std::fs::remove_file(&bin);
        let mut command = agc(self, &["build", "main.ag"]);
        command.args(args).arg("-I").arg(checkout()).arg("-o").arg(&bin);
        (command.output().unwrap(), bin)
    }

    fn cached_with(&self, compiler: &Path, args: &[&str]) -> Build {
        self.compile(compiler, &["--cache-dir", "cache"], args)
    }

    fn cached(&self, args: &[&str]) -> Build {
        self.cached_with(&self.compiler, args)
    }

    fn fresh(&self, args: &[&str]) -> Build {
        let _ = std::fs::remove_dir_all(self.path("fresh-cache"));
        self.compile(&self.compiler, &["--cache-dir", "fresh-cache"], args)
    }

    /// Builds with `args` after a change: the manifest must not be reused and
    /// the result must equal a fresh build.
    fn assert_rebuilt_like_fresh(&self, args: &[&str]) {
        let cached = self.cached(args);
        let fresh = self.fresh(args);
        assert!(!cached.reused(), "stale manifest reused:\n{}", cached.stderr);
        assert_eq!(cached.success, fresh.success, "{}\n---\n{}", cached.stderr, fresh.stderr);
        assert!(cached.object == fresh.object, "cached object differs from a fresh build");
        assert_eq!(cached.diagnostics(), fresh.diagnostics());
    }

    /// Populates the cache and checks that an unchanged rebuild is reused.
    fn warm(&self, args: &[&str]) {
        let first = self.cached(args);
        assert!(first.success, "{}", first.stderr);
        let second = self.cached(args);
        assert!(second.reused(), "unchanged build was not reused:\n{}", second.stderr);
        assert!(second.object == first.object, "reused object differs");
    }
}

impl Drop for Project {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.root);
    }
}

#[test]
fn imported_main_is_checked_from_source_and_module() {
    let p = Project::new("imported-main");
    p.write("helper.ag", "void main() {}\n");
    p.write("main.ag", "import helper;\n");
    let check = || {
        let build = p.compile(&p.compiler, &["--no-cache"], &[]);
        assert!(
            !build.success && build.stderr.contains("defined as `i32 main()`"),
            "{}",
            build.stderr
        );
    };
    check();
    let emit = ["build", "helper.ag", "--emit=module", "--no-cache", "-o", "helper.agm"];
    assert_success(&agc(&p, &emit).output().unwrap(), "module");
    std::fs::remove_file(p.path("helper.ag")).unwrap();
    check();
}

#[test]
fn const_templates_survive_source_removal_and_cache_reuse() {
    let p = Project::new("const-templates");
    p.write(
        "helper.ag",
        r#"
struct Block<T, const i64 N> { T data[N]; }
i64 length<T, const i64 N>(&Block<T, N> _a) { return N; }
i64 extent<const i64 N>() { return N; }
const i64 NEG = -2;
// The consumer folds `@cfg` in the template text as its producer did.
i64 target_extent<const i64 N>(i64 _input) {
    if (@cfg(os.plan9)) { return extent<_input>(); }
    return extent<N>();
}
impl i32[2] {
    i64 pick(&self, i32 a) { return 3; }
    i64 pick(&self, i64 a, i64 b) { return 4; }
}
f64 scale<const f64 Gain>(f64 x) { return x * Gain; }
str label<const str Name>() { return Name; }
i64 area<const [i64, i64] Shape>() {
    let [w, h] = Shape;
    return w * h;
}
"#,
    );
    let emit = ["build", "helper.ag", "--emit=module", "--no-cache", "-o", "helper.agm"];
    let module = agc(&p, &emit).output().unwrap();
    assert_success(&module, "module");
    std::fs::remove_file(p.path("helper.ag")).unwrap();
    let consumer = r#"
import helper;
i32 main() {
    Block<i32, 3> a = { .data = { 1, 2, 3 } };
    i32 c[2] = { 1, 2 };
    return length(&a) == 3 && extent<2 + 3>() == 5 && extent<NEG>() == -2 && scale<0.5>(8.0) == 4.0
        && c.pick(i32(0)) == 3 && c.pick(1, 2) == 4 && target_extent<4>(1) == 4
        && area<[3, 4]>() == 12 && label<"hi">()[0] == 'h' ? 0 : 1;
}
"#;
    p.write("main.ag", consumer);
    p.warm(&[]);
    // The checks run, not only compile.
    let (build, bin) = p.link(&["--no-cache"], "consumer");
    assert_success(&build, "build");
    assert_exit(&bin, 0, "consumer");
    p.write("main.ag", &consumer.replace("2 + 3", "2 + 4"));
    p.assert_rebuilt_like_fresh(&[]);
}

#[test]
fn source_dependencies_publish_const_templates() {
    let p = Project::new("const-source-dependency");
    p.write(
        "helper.ag",
        "struct Block<T, const i64 N> { T data[N]; }\n\
         i64 length<T, const i64 N>(&Block<T, N> _a) { return N; }\n\
         impl i32[3] { i64 tag(&self) { return 5; } }\n\
         impl i32*[3] { i64 tag(&self) { return 6; } }\n\
         trait Marker { i64 mark(&self); }\n\
         struct S { i64 x; }\n\
         impl Marker for S { i64 mark(&self) { return 1; } }\n",
    );
    // `marked` is bounded by an impl that only the module artifact carries.
    p.write(
        "main.ag",
        "import helper;\n\
         i64 marked<T{Marker}, const i64 N>(&T v) { return v.mark() + N; }\n\
         i32 main() {\n\
             Block<i32, 3> a = { .data = { 1, 2, 3 } };\n\
             i32 x = 0;\n\
             i32* p[3] = { &x, &x, &x };\n\
             S s = { .x = 0 };\n\
             return length(&a) == 3 && a.data.tag() == 5 && p.tag() == 6 && marked<S, 2>(&s) == 3 ? 0 : 1;\n\
         }\n",
    );
    p.warm(&[]);
    // Without the cache `helper` is inlined as source, so tree shaking must
    // keep the array impls that `main` calls.
    let (build, bin) = p.link(&["--no-cache"], "inlined");
    assert_success(&build, "build");
    assert_exit(&bin, 0, "inlined build");
}

#[test]
fn modules_reject_public_templates_that_need_private_ones() {
    let p = Project::new("const-private-dependency");
    // Neither a member nor a parameter or local named like a private
    // template is a use of it.
    let helper = "private i64 width<const i64 N>() { return N; }\n\
                  struct Pad { i64 width; }\n\
                  i64 padded<const i64 N>(Pad p) { return p.width + N; }\n\
                  i64 shifted<const i64 N>(i64 width) { i64 w = width; return w + N; }\n\
                  i64 local<const i64 N>() { i64 width = 2; return width + N; }\n\
                  i64 nested<const i64 N>() { if (N == 0) { i64 width = 2; return width; } return N; }\n\
                  i64 looped<const i64 N>() { i64 t = 0; for (i64 width = 0; width < N; width += 1) { t += width; } return t; }\n\
                  i64 bound<const i64 N>() { let [width, _rest] = [N, 0]; return width; }\n";
    p.write("helper.ag", helper);
    p.write(
        "main.ag",
        "import helper;\ni32 main() { Pad p = { .width = 1 }; return padded<2>(p) == 3 ? 0 : 1; }\n",
    );
    let emit = |p: &Project| {
        agc(p, &["build", "helper.ag", "--emit=module", "--no-cache", "-o", "helper.agm"])
            .output()
            .unwrap()
    };
    let module = emit(&p);
    assert_success(&module, "module");
    assert!(p.fresh(&[]).success);

    p.write(
        "helper.ag",
        &format!(
            "{helper}private i64 inner<const i64 N>() {{ return N + 1; }}\n\
             i64 outer<const i64 N>() {{ return inner<N>(); }}\n"
        ),
    );
    let expected = "uses private template 'inner'";
    let module = emit(&p);
    let stderr = text(&module.stderr);
    assert!(!module.status.success() && stderr.contains(expected), "{stderr}");
    // A source dependency publishes the same interface.
    let build = p.fresh(&[]);
    assert!(!build.success && build.stderr.contains(expected), "{}", build.stderr);

    // A binding hides the template only within its scope, and an explicit
    // `width<N>()` always names the template.
    for uses in [
        "i64 scoped<const i64 N>() { if (N == 0) { i64 width = 2; return width; } return width<N>(); }",
        "i64 counted<const i64 N>() { for (i64 width = 0; width < 1; width += 1) { } return width<N>(); }",
        "i64 early<const i64 N>() { let width = width<N>(); return width; }",
        "enum Maybe { Full(i64); Empty; }\n\
         i64 arm<const i64 N>(Maybe m) { if let Full(width) = m { return width; } return width<N>(); }",
        "trait Has { i64 has(&self); }\n\
         impl<T, const i64 N> Has for Array<T, N> { i64 has(&self) { return width<N>(); } }",
    ] {
        p.write("helper.ag", &format!("{helper}{uses}\n"));
        let module = emit(&p);
        let stderr = text(&module.stderr);
        assert!(
            !module.status.success() && stderr.contains("uses private template 'width'"),
            "{uses}: {stderr}"
        );
    }
}

#[test]
fn const_array_specializations_execute_with_and_without_optimization() {
    let project = Project::new("const-arrays");
    project.write(
        "main.ag",
        r#"
import std.slice;

impl<T, const i64 N> AsSlice<T> for Array<T, N> {
    Slice<T> as_slice(&self) { return self[:]; }
}

// A by-value receiver, and owners whose sanitized names would collide.
impl i32[3] {
    i64 first(self) { return i64(self[0]); }
    i64 head(&self) { return i64(self[0]); }
    i64 tag(&self) { return 1; }
}
impl i32*[3] { i64 tag(&self) { return 2; } }

i32 g_drops = 0;
struct Counted { i32 v; }
impl Drop for Counted { void drop(*self) { g_drops += 1; } }
impl Counted[2] {
    i32 head(&self) { return self[0].v; }
    i32 raw(*self) { return (*self)[0].v; }
    i32 take(self) { return self[0].v; }
}

// The ternary moves the chosen array into the receiver, which drops it,
// whichever receiver form the method takes.
i32 moved_receiver(i32 n) {
    Counted c[2] = { { .v = 1 }, { .v = 2 } };
    Counted d[2] = { { .v = 3 }, { .v = 4 } };
    return (n > 100 ? move c : move d).head();
}
i32 moved_raw_receiver(i32 n) {
    Counted c[2] = { { .v = 1 }, { .v = 2 } };
    Counted d[2] = { { .v = 3 }, { .v = 4 } };
    return (n > 100 ? move c : move d).raw();
}
i32 moved_value_receiver(i32 n) {
    Counted c[2] = { { .v = 1 }, { .v = 2 } };
    Counted d[2] = { { .v = 3 }, { .v = 4 } };
    return (n > 100 ? move c : move d).take();
}
// A returned array is a temporary that owns its elements as well.
Counted[2] make_counted() { Counted c[2] = { { .v = 5 }, { .v = 6 } }; return c; }
i32 returned_raw_receiver() { return make_counted().raw(); }

i64 length<S{AsSlice<i32>}>(&S a) { return a.as_slice().len(); }
i64 count(&Array<i32> a) { return a.len(); }
i64 extent<const i64 N>() { return N; }
i64 dot<const i64 N>(&i32[N] a, &Array<i32, N> b) {
    i64 sum = 0;
    for (i64 i = 0; i < N; i += 1) { sum += i64(a[i]) * b[i]; }
    return sum;
}

i32 main() {
    i32 n = 3;
    Array<i32, n> a = { 1, 2, 3 };
    i32 b[3] = { 4, 5, 6 };
    i32[2][3] grid = { { 1, 2, 3 }, { 4, 5, 6 } };
    i64 before = extent<n>();
    n *= 2;
    if (before != 3 || extent<n>() != 6) { return 1; }
    if (dot(&a, &b) != 32 || dot(&b, &a) != 32) { return 2; }
    if (length(&a) != 3 || count(&grid[1]) != 3) { return 3; }
    i32* p[3] = { &n, &n, &n };
    if (b.first() != 4 || b.tag() != 1 || p.tag() != 2) { return 5; }
    // A ternary yields the address of the chosen array, not a spilled pointer.
    if ((n > 100 ? a : b).head() != 4) { return 6; }
    if (moved_receiver(n) != 3 || g_drops != 4) { return 7; }
    if (moved_raw_receiver(n) != 3 || g_drops != 8) { return 8; }
    if (moved_value_receiver(n) != 3 || g_drops != 12) { return 9; }
    if (returned_raw_receiver() != 5 || g_drops != 14) { return 11; }
    if ((n > 100 ? a : b).first() != 4) { return 10; }
    return a.iter().sum() == 6 && grid.len() == 2 ? 0 : 4;
}
"#,
    );
    for opt in ["-O0", "-O2"] {
        let (build, bin) = project.link(&["--no-cache", opt], "arrays");
        assert_success(&build, "build");
        assert_exit(&bin, 0, opt);
    }
}

#[test]
fn generic_pointer_return_keeps_the_pointee_escaped() {
    let project = Project::new("generic-pointer-escape");
    project.write(
        "main.ag",
        r#"
T* relay<T>(T* p) { return p; }
i64 extent<const i64 N>() { return N; }
i32 main() {
    i64 n = 0;
    i64* p = relay<i64>(&mut n);
    n = 3;
    *p = 4;
    return i32.low_bits(extent<n>());
}
"#,
    );
    let build = project.cached(&[]);
    assert!(
        !build.success && build.stderr.contains("value is unknown at this use"),
        "{}",
        build.stderr
    );
}

#[test]
fn bounded_array_impls_apply_only_where_their_bounds_hold() {
    let project = Project::new("const-impl-bounds");
    let program = |main: &str| {
        format!(
            "trait Marker {{ i64 mark(&self); }}\n\
             trait HasLength {{ i64 length(&self); }}\n\
             struct S {{ i64 v; }}\n\
             impl Marker for S {{ i64 mark(&self) {{ return self.v; }} }}\n\
             type Number = i32;\n\
             impl<T{{Marker}}, const i64 N> HasLength for Array<T, N> {{\n\
                 i64 length(&self) {{ i32 scratch[1 / N]; return N + self[0].mark(); }}\n\
             }}\n\
             i64 measure<T{{HasLength}}>(&T v) {{ return v.length(); }}\n\
             i32 main() {{ {main} }}\n"
        )
    };
    let build = |project: &Project| project.link(&["--no-cache"], "bounds");
    let runs = |source: &str, code: i32, case: &str| {
        project.write("main.ag", source);
        let (output, bin) = build(&project);
        assert_success(&output, case);
        assert_exit(&bin, code, case);
    };
    let fails = |source: &str, expected: &str| {
        project.write("main.ag", source);
        let (output, _) = build(&project);
        let stderr = text(&output.stderr);
        assert!(!output.status.success() && stderr.contains(expected), "{expected}: {stderr}");
    };
    // An `i32[3]` that never uses the impl does not need `i32{Marker}`,
    // and an `i32[0]` does not lower the impl's `1 / N`.
    let unused = program(
        "S s[2] = { { .v = 5 }, { .v = 6 } }; i32 plain[3] = { 1, 2, 3 }; i32 empty[0]; \
             return i32.low_bits(measure(&s)) + plain[0];",
    );
    runs(&unused, 8, "unused impl");
    // Using it does, also through an alias of `i32`.
    let aliased = program("Number plain[3] = { 1, 2, 3 }; return i32.low_bits(measure(&plain));");
    fails(&aliased, "does not implement `HasLength`");
    // An impl that applies reports its body's error.
    let empty = program("S none[0]; return i32.low_bits(measure(&none));");
    fails(&empty, "division or remainder by zero");
    // A bound reads the specialized array as `Self`.
    runs(
        "trait Pairs<U> { i64 pair(&self); }\n\
         trait Has { i64 has(&self); }\n\
         impl Pairs<i32[3]> for i32 { i64 pair(&self) { return 1; } }\n\
         impl<T{Pairs<Self>}, const i64 N> Has for Array<T, N> { i64 has(&self) { return N; } }\n\
         i64 measure<T{Has}>(&T v) { return v.has(); }\n\
         i32 main() { i32 a[3] = { 1, 2, 3 }; return i32.low_bits(measure(&a)); }\n",
        3,
        "Self bound",
    );
    // So does a `where` clause.
    let gated = |body: &str| {
        format!(
            "trait Gate {{ }}\n\
             trait Gated {{ i64 size(&self); }}\n\
             impl Gate for i32[2] {{ }}\n\
             impl<T, const i64 N> Gated for Array<T, N> where Self{{Gate}} {{ i64 size(&self) {{ return N; }} }}\n\
             i64 measure<T{{Gated}}>(&T v) {{ return v.size(); }}\n\
             i32 main() {{ {body} }}\n"
        )
    };
    runs(&gated("i32 a[2] = { 1, 2 }; return i32.low_bits(measure(&a));"), 2, "where clause");
    fails(
        &gated("i32 b[3] = { 1, 2, 3 }; return i32.low_bits(measure(&b));"),
        "does not implement `Gated`",
    );
    // An alias names the same type as its target, whichever side of a bound
    // or impl spells it, and in the bounds the body needs too. A type
    // parameter hides an alias of its name.
    for (implemented, bound) in [("i32", "Number"), ("Number", "Number"), ("Number", "i32")] {
        project.write(
            "main.ag",
            &format!(
                "trait Pairs<U> {{ i64 pair(&self); }}\n\
                 trait Has {{ i64 has(&self); }}\n\
                 type Number = i32;\n\
                 impl Pairs<{implemented}> for i32 {{ i64 pair(&self) {{ return 1; }} }}\n\
                 struct Needs<T{{Pairs<{bound}>}}, const i64 K> {{ T v[K]; }}\n\
                 impl<T{{Pairs<{bound}>}}, const i64 N> Has for Array<T, N> {{ i64 has(&self) {{ Needs<T, N>* p; return N; }} }}\n\
                 i64 measure<T{{Has}}>(&T v) {{ return v.has(); }}\n\
                 i64 pick<T{{Pairs<Number>}}, Number>(&T v) {{ return 4; }}\n\
                 i32 main() {{ Number a[3] = {{ 1, 2, 3 }}; return i32.low_bits(measure(&a) + pick<i32, i32>(&a[0])); }}\n"
            ),
        );
        let (output, bin) = build(&project);
        let case = format!("{implemented}/{bound}");
        assert_success(&output, &case);
        assert_exit(&bin, 7, &case);
    }

    // An inherited default and the bounds the body needs wait on the impl's
    // own bounds too; an independent use still checks its bounds.
    let nested = |body: &str| {
        format!(
            "trait Gate {{ }}\n\
             trait Other {{ }}\n\
             trait Has {{ i64 has(&self); }}\n\
             struct S {{ i64 v; }}\n\
             impl Gate for S {{ }}\n\
             i64 extent<const i64 N>() {{ return N; }}\n\
             trait Deep {{ i64 deep(&self) {{ return extent<(1 / 0)>(); }} }}\n\
             impl<T{{Gate}}, const i64 N> Deep for Array<T, N> {{ }}\n\
             struct Needs<T{{Other}}, const i64 K> {{ T v[K]; }}\n\
             impl<T{{Gate}}, const i64 N> Has for Array<T, N> {{ i64 has(&self) {{ Needs<T, N>* p; return N; }} }}\n\
             i32 main() {{ {body} }}\n"
        )
    };
    runs(&nested("i32 a[2] = { 1, 2 }; return a[0] + 6;"), 7, "gated default");
    fails(
        &nested("S b[1] = { { .v = 1 } }; return i32.low_bits(b.deep());"),
        "division or remainder by zero",
    );
    fails(
        &nested("i32 a[2] = { 1, 2 }; Needs<i32, 2>* q; return a[0];"),
        "does not implement `Other`",
    );
    // A losing overload that names the same specialization is rolled back
    // without dropping its bounds.
    fails(
        "trait Gate { }\n\
         trait Other { }\n\
         trait Has { i64 has(&self); }\n\
         struct Needs<T{Other}, const i64 K> { T v; }\n\
         impl Gate for i32 { }\n\
         impl<T{Gate}, const i64 N> Has for Array<T, N> { i64 has(&self) { Needs<T, N>* p; return N; } }\n\
         i32 foo<const i64 N>(Needs<i32, N>* p) { return 3; }\n\
         i32 foo<const i64 N>(i32 p) { return 5; }\n\
         i32 inner<const i64 N>() { i32 a = foo<N>(1); Needs<i32, N>* q; return a; }\n\
         i32 main() { i32 a[2] = { 1, 2 }; return inner<2>() + a[0]; }\n",
        "does not implement `Other`",
    );

    // Destructors belong to structs and enums; an array impl of Drop would
    // make every primitive look owned. A generic array impl is rejected
    // once, not for each array type.
    for (owner, item) in [
        ("Array<P, 2>", "impl Drop for P[2] { void drop(&mut self) { } }"),
        ("Array<T, N>", "impl<T, const i64 N> Drop for Array<T, N> { void drop(&mut self) { } }"),
        ("T", "impl<T> Drop for T { void drop(&mut self) { } }"),
        ("Foo", "trait Foo { }\nimpl Drop for Foo { void drop(&mut self) { } }"),
    ] {
        project.write(
            "main.ag",
            &format!(
                "struct P {{ i64 v; }}\n{item}\n\
                 i32 main() {{ i64 a = 3; i64 b = a; return i32.low_bits(a + b); }}\n"
            ),
        );
        let (output, _) = build(&project);
        let stderr = text(&output.stderr);
        let expected = format!("Drop can only be implemented for a struct or enum, not '{owner}'");
        assert!(
            !output.status.success()
                && stderr.matches(&expected).count() == 1
                && !stderr.contains("use of moved value"),
            "{item}: {stderr}"
        );
    }
}

#[test]
fn reused_build_replays_warnings_and_matches_fresh_output() {
    let project = Project::new("replay");
    let first = project.cached(&[]);
    let reused = project.cached(&[]);
    assert!(reused.reused(), "{}", reused.stderr);
    assert!(first.diagnostics().contains("unused variable 'unused'"));
    assert_eq!(reused.diagnostics(), first.diagnostics());
    assert!(reused.object == project.fresh(&[]).object, "reused object differs from a fresh build");
}

#[test]
fn an_unknown_import_alias_warns_at_the_alias_and_on_reuse() {
    // `helper` reaches a cached build as an artifact, whose exports the
    // selection is checked against.
    let project = Project::new("alias-warning");
    project.write(
        "main.ag",
        "import helper { helper_value as value, missing as other };\n\n\
         i32 main() {\n    return value();\n}\n",
    );
    let first = project.cached(&[]);
    assert!(first.success, "{}", first.stderr);
    let warning = "selective import alias `other` names no export `missing`";
    assert!(first.diagnostics().contains(warning), "{}", first.stderr);
    assert!(first.diagnostics().contains("main.ag:1:"), "{}", first.stderr);
    let reused = project.cached(&[]);
    assert!(reused.reused(), "{}", reused.stderr);
    assert_eq!(reused.diagnostics(), first.diagnostics());
}

#[test]
fn a_native_build_and_one_for_the_host_triple_keep_their_own_cache() {
    // A native build derives the host's `cpu.*` cfg keys and a build that
    // names the host's triple does not, so they compile differently.
    let project = Project::new("native-target");
    project.warm(&[]);
    let host = agc::target::host_triple();
    project.assert_rebuilt_like_fresh(&["--target", &host]);
    let again = project.cached(&[]);
    assert!(again.reused(), "the native build lost its manifest:\n{}", again.stderr);
}

#[test]
fn a_dependency_module_can_assert_in_debug_and_release() {
    // Configuration expands `@assert` before imports are found, so the
    // import of its failure handler follows the expansion: a debug build
    // calls it, and a release build has nothing left to import.
    let project = Project::new("assert-module");
    project.write(
        "helper.ag",
        "i32 helper_value() {\n    i32 n = 4;\n    @assert(n == 4, \"four\");\n    return n;\n}\n",
    );
    for opt in [&[][..], &["-O2"][..]] {
        for cache in [&["--cache-dir", "cache"][..], &["--no-cache"][..]] {
            let case = format!("{opt:?} {cache:?}");
            let (build, program) =
                project.link(&[&["--no-progress"], opt, cache].concat(), "program");
            assert_success(&build, &case);
            assert_exit(&program, 4, &case);
        }
    }
}

#[test]
fn a_dependency_module_can_use_a_result_without_importing_it() {
    // `std.result`, which the use imports, needs modules of its own.
    let project = Project::new("result-module");
    project.write(
        "helper.ag",
        "enum Fault { Odd; }\n\
         Result<i64, Fault> half(i64 n) { if (n % 2 == 1) { return Err(Fault.Odd); } return Ok(n / 2); }\n",
    );
    project.write(
        "main.ag",
        "import helper;\ni32 main() { return half(8).unwrap() == 4 && half(3).is_err() ? 0 : 1; }\n",
    );
    for cache in [&["--cache-dir", "cache"][..], &["--no-cache"][..]] {
        let (build, program) = project.link(&[&["--no-progress"], cache].concat(), "program");
        assert_success(&build, &format!("{cache:?}"));
        assert_exit(&program, 0, &format!("{cache:?}"));
    }
}

#[cfg(target_os = "linux")]
#[test]
fn a_compiler_whose_file_is_replaced_finishes_its_build() {
    let project = Project::new("replaced-compiler");
    let compiler = project.path("agc-replaced");
    std::fs::copy(&project.compiler, &compiler).unwrap();
    let running = Command::new(&compiler)
        .args(["build", "main.ag", "--cache-dir", "cache", "--no-progress", "-o", "program", "-I"])
        .arg(checkout())
        .current_dir(&project.root)
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::piped())
        .spawn()
        .unwrap();
    std::fs::remove_file(&compiler).unwrap();
    assert_success(&running.wait_with_output().unwrap(), "removed while it runs");
}

#[test]
fn a_module_publishes_the_gated_impls_its_own_build_kept() {
    // The flags of the module's build decide, not those of its importer.
    let p = Project::new("cfg-copied-default");
    p.write(
        "tell.ag",
        "trait Tell { i64 tell(&self); i64 twice(&self) { return self.tell() * 2; } }\n\
         struct Q<T> { T a; }\n\
         if (@cfg(feature)) {\n\
             impl<T> Tell for Q<T> { i64 tell(&self) { return 1; } }\n\
         } else {\n\
             impl<T> Tell for Q<T> { i64 tell(&self) { return 5; } }\n\
         }\n",
    );
    let emit =
        ["build", "tell.ag", "--emit=module", "--no-cache", "--cfg", "feature", "-o", "tell.agm"];
    assert_success(&agc(&p, &emit).output().unwrap(), "module");
    std::fs::remove_file(p.path("tell.ag")).unwrap();
    p.write(
        "main.ag",
        "import tell;\ni32 main() { Q<i64> q = { .a = 1 }; return i32.low_bits(q.twice()); }\n",
    );
    for cfg in [&[][..], &["--cfg", "feature"][..]] {
        let output = agc(&p, &[&["check", "main.ag", "--no-cache"], cfg].concat())
            .arg("-I")
            .arg(checkout())
            .output()
            .unwrap();
        assert_success(&output, &format!("{cfg:?}"));
    }
    let interface = text(&std::fs::read(p.path("tell.agm")).unwrap()).into_owned();
    assert!(interface.contains("return 1;") && !interface.contains("return 5;"), "{interface}");
}

#[test]
fn imported_file_edit_invalidates() {
    let project = Project::new("import-edit");
    project.warm(&[]);
    project.write("helper.ag", "i32 helper_value() {\n    return 5;\n}\n");
    project.assert_rebuilt_like_fresh(&[]);
}

#[test]
fn stdlib_edit_invalidates() {
    let project = Project::new("std-edit");
    // A std tree next to the input takes precedence over the installed one.
    let std_source = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../../std");
    copy_dir(&std_source, &project.path("std"));
    project.warm(&[]);
    let cpu = project.path("std/cpu.ag");
    let mut text = std::fs::read_to_string(&cpu).unwrap();
    text.push_str("\ni32 manifest_probe() {\n    return 1;\n}\n");
    std::fs::write(&cpu, text).unwrap();
    project.assert_rebuilt_like_fresh(&[]);
}

#[test]
fn added_and_removed_import_files_invalidate() {
    let project = Project::new("import-set");
    // `lib.helper` resolves through the include dir until a file next to the
    // input shadows it.
    std::fs::remove_file(project.path("helper.ag")).unwrap();
    project.write("inc/lib/helper.ag", "i32 helper_value() {\n    return 4;\n}\n");
    project.write("main.ag", "import lib.helper;\n\ni32 main() {\n    return helper_value();\n}\n");
    let args = ["-I", "inc"];
    project.warm(&args);

    project.write("lib/helper.ag", "i32 helper_value() {\n    return 6;\n}\n");
    project.assert_rebuilt_like_fresh(&args);

    project.warm(&args);
    std::fs::remove_file(project.path("lib/helper.ag")).unwrap();
    project.assert_rebuilt_like_fresh(&args);

    project.warm(&args);
    std::fs::remove_file(project.path("inc/lib/helper.ag")).unwrap();
    let removed = project.cached(&args);
    assert!(!removed.success, "build with a missing import succeeded");
}

#[test]
fn a_cfg_rejected_import_is_never_read() {
    // Each file is configured right after it is parsed, so neither the build
    // graph nor import lowering reads a file that only a rejected import
    // names.
    let project = Project::new("cfg-import");
    project.write("broken.ag", "i32 broken( {\n");
    project.write("broken_branch.ag", "i32 broken_branch( {\n");
    project.write(
        "main.ag",
        "if (@cfg(never_set)) {\n    import broken;\n} else if (@cfg(never_set)) {\n    import broken_branch;\n}\n\
         i32 main() {\n    return 3;\n}\n",
    );
    for cache in [&["--cache-dir", "cache"][..], &["--no-cache"][..]] {
        let (build, program) = project.link(&[&["--no-progress"], cache].concat(), "program");
        assert_success(&build, &format!("{cache:?}"));
        assert!(!text(&build.stderr).contains("broken"), "{}", text(&build.stderr));
        assert_exit(&program, 3, &format!("{cache:?}"));
    }
    let (build, _) =
        project.link(&["--no-progress", "--no-cache", "--cfg", "never_set"], "program");
    assert!(!build.status.success(), "the enabled import names a file that does not parse");
}

#[test]
fn imported_macros_expand_from_the_module_artifact() {
    // A cached build sees `helper` only through its artifact, so the macros
    // must travel with it, fold `@cfg` before expanding in imported templates,
    // and keep distinct source spans per macro fragment.
    let project = Project::new("macros");
    project.write(
        "helper.ag",
        "macro i64 twice(i64 value) { return value + value; }\n\
         macro i64 cfg_bias(i64 value) {\n\
             i64 out = value + 1;\n\
             if (@cfg(extra_bias)) { out = value + 3; }\n\
             return out;\n\
         }\n\
         macro i64 bad_second(i64 value) { return missing_macro_sym + value; }\n\
         i64 doubled(i64 n) { return @twice(n); }\n\
         i64 generic_doubled<T>(T _n) { return @twice(@size(T)); }\n\
         i64 generic_biased<T>(T _n) { return @cfg_bias(@size(T)); }\n",
    );
    project.write(
        "main.ag",
        "import helper;\n\
         i32 main() {\n\
             return i32.low_bits(doubled(4) + @twice(1) + generic_doubled<i32>(5) + generic_biased<i32>(2));\n\
         }\n",
    );
    project.warm(&[]);

    for (extra, expected) in [(&[][..], 23), (&["--cfg", "extra_bias"][..], 25)] {
        let args = [&["--no-progress", "--cache-dir", "cache"], extra].concat();
        let (build, program) = project.link(&args, "program");
        assert_success(&build, &format!("{extra:?}"));
        assert_exit(&program, expected, &format!("{extra:?}"));
    }

    // An error inside a later macro from the module artifact must point at
    // that macro's own source fragment, not the first macro's text.
    project.write(
        "main.ag",
        "import helper;\n\
         i32 main() { return i32.low_bits(@bad_second(1)); }\n",
    );
    let (fail, _) = project.link(&["--no-progress", "--cache-dir", "cache"], "program");
    let stderr = text(&fail.stderr);
    assert!(
        !fail.status.success()
            && stderr.contains("missing_macro_sym")
            && !stderr.contains("value + value"),
        "{stderr}"
    );
}

/// Replaces `from`, which must occur, in the module interface at `path`.
#[track_caller]
fn edit_interface(path: &Path, from: &str, to: &str) {
    let bytes = std::fs::read(path).unwrap();
    let (header, body) = bytes.split_at(6);
    let body = std::str::from_utf8(body).unwrap();
    assert!(body.contains(from), "{from} is not in the interface");
    std::fs::write(path, [header, body.replace(from, to).as_bytes()].concat()).unwrap();
}

#[test]
fn an_invalid_published_declaration_fails_the_import() {
    let p = Project::new("invalid-template");
    p.write(
        "helper.ag",
        "macro i64 twice(i64 value) { return value + value; }\n\
         struct Block<T, const i64 N> { T data[N]; }\n\
         i64 same<T>(T _n) { return @size(T); }\n\
         i64 doubled<T>(T _n) { return @twice(@size(T)); }\n\
         i64 plain() { return 1; }\n",
    );
    let emit = ["build", "helper.ag", "--emit=module", "--no-cache", "-o", "helper.agm"];
    assert_success(&agc(&p, &emit).output().unwrap(), "module");
    std::fs::remove_file(p.path("helper.ag")).unwrap();
    let interface = p.path("helper.agm");
    let valid = std::fs::read(&interface).unwrap();
    let check = |main: &str| {
        p.write("main.ag", main);
        let output =
            agc(&p, &["check", "main.ag", "--no-cache", "-I"]).arg(checkout()).output().unwrap();
        (output.status.success(), text(&output.stderr).into_owned())
    };
    // The error does not depend on whether the program uses the declaration.
    let uses =
        "import helper;\ni32 main() { return i32.low_bits(same<i32>(4) + doubled<i32>(2)); }\n";
    let unused = "import helper;\ni32 main() { return i32.low_bits(plain()); }\n";
    for main in [uses, unused] {
        let (success, stderr) = check(main);
        assert!(success, "{stderr}");
    }

    // An impl cannot copy a default method that its trait does not have.
    let (success, stderr) = {
        let source = "trait Tell { i64 tell(&self); i64 twice(&self) { return self.tell() * 2; } }\n\
                      struct Q<T> { T a; }\nimpl<T> Tell for Q<T> { i64 tell(&self) { return 1; } }\n";
        p.write("tell.ag", source);
        let emit = ["build", "tell.ag", "--emit=module", "--no-cache", "-o", "tell.agm"];
        assert_success(&agc(&p, &emit).output().unwrap(), "tell");
        std::fs::remove_file(p.path("tell.ag")).unwrap();
        assert!(check("import tell;\ni32 main() { return 0; }\n").0);
        edit_interface(
            &p.path("tell.agm"),
            "i64 twice(&self) { return self.tell() * 2; }",
            "i64 twice(&self);",
        );
        check("import tell;\ni32 main() { return 0; }\n")
    };
    assert!(
        !success && stderr.contains("copies a default method") && stderr.contains("tell.agm"),
        "{stderr}"
    );

    let same = "i64 same<T>(T _n) { return @size(T); }";
    let broken_same = "i64 same<T>(T _n) { return @size(T); ";
    for (from, to, reason) in [
        (same, broken_same, "`i64 same<T>(T _n) { return @size(T);`"),
        (same, "", "one declaration"),
        (same, "// i64 same<T>(T _n);", "one declaration"),
        (same, "i64 same<T>(T _n) { return 1; } i64 more<T>(T n) { return 1; }", "one declaration"),
        ("value + value; }", "value + value; ", "unterminated macro body"),
        ("T data[N]; }", "T data[N]; ", "struct Block<T, const i64 N>"),
    ] {
        std::fs::write(&interface, &valid).unwrap();
        edit_interface(&interface, from, to);
        for main in [uses, unused] {
            let (success, stderr) = check(main);
            assert!(!success, "accepted {to:?}");
            // It names the import, the file, the declaration and what to do.
            for part in ["main.ag:1:8", "helper.agm", reason, "rebuild the module"] {
                assert!(stderr.contains(part), "{to:?}: no {part:?} in {stderr}");
            }
        }
    }

    // A macro that no longer fits its use in a template is not left unexpanded.
    std::fs::write(&interface, &valid).unwrap();
    edit_interface(&interface, "@twice(@size(T))", "@twice(@size(T), 1)");
    for main in [uses, unused] {
        let (success, stderr) = check(main);
        assert!(
            !success && stderr.contains("twice") && !stderr.contains("unknown builtin"),
            "{stderr}"
        );
        assert!(
            stderr.contains("main.ag:1:8") && stderr.contains("cannot import `helper`"),
            "{stderr}"
        );
    }
}

#[test]
fn an_invalid_declaration_in_a_cached_interface_is_compiled_again() {
    let p = Project::new("invalid-cached-template");
    p.write("helper.ag", "i64 same<T>(T _n) { return @size(T); }\n");
    p.write("main.ag", "import helper;\ni32 main() { return i32.low_bits(same<i32>(4)); }\n");
    p.warm(&[]);
    let interfaces = files_with_extension(&p.path("cache"), "agm");
    let is_helper = |path: &&PathBuf| text(&std::fs::read(path).unwrap()).contains("i64 same<T>");
    let interface = interfaces.iter().find(is_helper).expect("a cached interface");
    edit_interface(interface, "return @size(T); }", "return @size(T); ");
    p.assert_rebuilt_like_fresh(&[]);
    assert!(text(&std::fs::read(interface).unwrap()).contains("return @size(T); }"));
}

/// Every file with `extension` below `dir`.
fn files_with_extension(dir: &Path, extension: &str) -> Vec<PathBuf> {
    let mut found = Vec::new();
    for entry in std::fs::read_dir(dir).unwrap() {
        let path = entry.unwrap().path();
        if path.is_dir() {
            found.extend(files_with_extension(&path, extension));
        } else if path.extension().is_some_and(|found| found == extension) {
            found.push(path);
        }
    }
    found
}

#[test]
fn cached_modules_keep_private_declarations_out_of_reach() {
    let p = Project::new("private-declarations");
    p.write("helper.ag", include_str!("../../../../tests/safety/modules/visibility.ag"));
    p.write("main.ag", "import helper; i32 main() { Vault v = make_vault(); return v.read(); }");
    for flags in [&["--no-cache"][..], &["--cache-dir", "cache"]] {
        let (build, bin) = p.link(flags, "program");
        assert_success(&build, "public method");
        assert_exit(&bin, 42, "private implementation");
    }
    for expr in
        ["double_secret(1)", "secret_number", "v.read_code()", "v.code", "renamed_secret(1)"]
    {
        p.write("main.ag", &format!(
            "import helper {{ double_secret as renamed_secret }}; i32 main() {{ Vault v = make_vault(); return {expr}; }}"
        ));
        let build = p.cached(&[]);
        assert!(!build.success && build.stderr.contains(expr), "{expr}: {}", build.stderr);
    }
}

/// An importer cannot name `Hidden`, and still has to know what `Wrapper` holds.
#[test]
fn a_packed_struct_cannot_hold_a_private_aligned_one() {
    let p = Project::new("private-align");
    p.write(
        "helper.ag",
        "#[align(16)] private struct Hidden { u8 a; }\n\
         private struct Middle<T> { T held; }\n\
         private enum Choice { None; Some(Hidden); }\n\
         struct Wrapper { private Hidden hidden; }\n\
         struct Deep { private Middle<Hidden> middle; }\n\
         struct Chosen { private Choice choice; }\n\
         struct Plain { private Middle<u8> middle; }\n",
    );
    p.write(
        "main.ag",
        "import helper;\n\
         #[packed] struct P { u8 tag; Wrapper value; }\n\
         #[packed] struct Q { u8 tag; Deep value; }\n\
         #[packed] struct R { u8 tag; Chosen value; }\n\
         #[packed] struct Fine { u8 tag; Plain value; }\n\
         i32 main() { return 0; }\n",
    );
    let check = |case: &str| {
        let output = agc(&p, &["check", "main.ag", "--no-cache"]).output().unwrap();
        let stderr = text(&output.stderr);
        assert!(!output.status.success(), "{case}: {stderr}");
        for (packed, field) in [("P", "Wrapper"), ("Q", "Deep"), ("R", "Chosen")] {
            let message = format!("packed struct '{packed}' cannot hold {field}");
            assert!(stderr.contains(&message), "{case}: {stderr}");
        }
        assert!(!stderr.contains("'Fine"), "{case}: {stderr}");
    };
    check("source");
    let emit = ["build", "helper.ag", "--emit=module", "--no-cache", "-o", "helper.agm"];
    assert_success(&agc(&p, &emit).output().unwrap(), "module");
    std::fs::remove_file(p.path("helper.ag")).unwrap();
    check("module");

    // Each module and the importer can have a type called `Hidden`.
    p.write(
        "other.ag",
        "private struct Hidden { u8 a; }\nstruct Other { private Hidden hidden; }\n",
    );
    let emit = ["build", "other.ag", "--emit=module", "--no-cache", "-o", "other.agm"];
    assert_success(&agc(&p, &emit).output().unwrap(), "other module");
    std::fs::remove_file(p.path("other.ag")).unwrap();
    let main = std::fs::read_to_string(p.path("main.ag")).unwrap();
    let fine =
        "struct Hidden { u8 a; }\n#[packed] struct Fine2 { u8 tag; Other value; Hidden own; }\n";
    p.write("main.ag", &format!("import other;\n{main}{fine}"));
    check("same names");
}

/// Private packed generic structs inside compiled modules are still checked
/// when an importer instantiates a public wrapper or generic function, and
/// private templates with the same name in different modules stay separate.
#[test]
fn a_private_packed_template_cannot_hold_an_aligned_struct() {
    let p = Project::new("private-packed-template");
    p.write(
        "helper.ag",
        "#[packed] private struct P<T> { u8 tag; T held; }\n\
         struct Wrapper<T> { private P<T> inner; }\n\
         void touch<T>(T x) { P<T> p = { .tag = 1, .held = x }; }\n\
         void pass<T>(T x) {}\n",
    );
    p.write(
        "other.ag",
        "private struct P<T> { u8 tag; T held; }\n\
         struct Other<T> { private P<T> inner; }\n",
    );
    for name in ["helper", "other"] {
        let ag = format!("{name}.ag");
        let agm = format!("{name}.agm");
        let emit = ["build", ag.as_str(), "--emit=module", "--no-cache", "-o", agm.as_str()];
        assert_success(&agc(&p, &emit).output().unwrap(), name);
        std::fs::remove_file(p.path(&ag)).unwrap();
    }

    // Other's private `P` and the importer's own `P` are not packed, so
    // instantiating them with `Aligned` — or passing them to `helper.pass` —
    // must succeed.
    p.write(
        "main.ag",
        "import other;\n\
         import helper;\n\
         #[align(16)] struct Aligned { u8 a; }\n\
         struct P<T> { u8 tag; T held; }\n\
         i32 main() {\n\
             Other<Aligned>* o = null;\n\
             Wrapper<u8>* w = null;\n\
             P<Aligned> own = { .tag = 1, .held = { .a = 2 } };\n\
             pass(own);\n\
             if (o != null || w != null) { return 1; }\n\
             return 0;\n\
         }\n",
    );
    let ok = agc(&p, &["check", "main.ag", "--no-cache"]).output().unwrap();
    assert_success(&ok, "non-packed same-name templates");

    // Instantiating `helper`'s `Wrapper<Aligned>` instantiates `helper`'s
    // private packed `P<Aligned>` and must be rejected.
    p.write(
        "bad_wrap.ag",
        "import other;\n\
         import helper;\n\
         #[align(16)] struct Aligned { u8 a; }\n\
         struct P<T> { u8 tag; T held; }\n\
         i32 main() {\n\
             Wrapper<Aligned>* w = null;\n\
             if (w != null) { return 1; }\n\
             return 0;\n\
         }\n",
    );
    let bad_wrap = agc(&p, &["check", "bad_wrap.ag", "--no-cache"]).output().unwrap();
    let stderr = text(&bad_wrap.stderr);
    assert!(!bad_wrap.status.success(), "bad_wrap should fail: {stderr}");
    assert!(stderr.contains("packed struct 'P' cannot hold Aligned"), "{stderr}");

    // Calling `helper.touch(aligned)` instantiates `helper`'s private packed
    // `P<Aligned>` inside the function body and must also be rejected.
    p.write(
        "bad_fn.ag",
        "import other;\n\
         import helper;\n\
         #[align(16)] struct Aligned { u8 a; }\n\
         struct P<T> { u8 tag; T held; }\n\
         i32 main() {\n\
             Aligned a = { .a = 1 };\n\
             touch(a);\n\
             return 0;\n\
         }\n",
    );
    let bad_fn = agc(&p, &["check", "bad_fn.ag", "--no-cache"]).output().unwrap();
    let stderr = text(&bad_fn.stderr);
    assert!(!bad_fn.status.success(), "bad_fn should fail: {stderr}");
    assert!(stderr.contains("packed struct 'P' cannot hold Aligned"), "{stderr}");
}

#[test]
fn a_module_preserves_private_field_visibility() {
    let p = Project::new("private-field");
    p.write("helper.ag", "struct Vault { private i32 code; }\n");
    let emit = ["build", "helper.ag", "--emit=module", "--no-cache", "-o", "helper.agm"];
    assert_success(&agc(&p, &emit).output().unwrap(), "module");
    std::fs::remove_file(p.path("helper.ag")).unwrap();
    p.write("main.ag", "import helper; i32 read(&Vault v) { return v.code; }\n");
    let output = agc(&p, &["check", "main.ag", "--no-cache"]).output().unwrap();
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        !output.status.success() && stderr.contains("field 'code' on 'Vault' is private"),
        "{stderr}"
    );
}

#[test]
fn compiled_modules_link_private_template_helpers_and_overloads() {
    let p = Project::new("private-template-helpers");
    p.write(
        "helper.ag",
        "private i32 hidden(i32 n) { return n + 1; }\n\
         i32 exposed<T>(T _unused, i32 n) { return hidden(n); }\n\
         i32 pick(i32 x) { return x + 10; }\n\
         private i32 pick(i64 x) { return i32.low_bits(x) + 100; }\n",
    );
    let emit = ["build", "helper.ag", "--emit=module", "--no-cache", "-o", "helper.agm"];
    assert_success(&agc(&p, &emit).output().unwrap(), "emit module");
    std::fs::remove_file(p.path("helper.ag")).unwrap();
    p.write(
        "main.ag",
        "import helper;\n\
         i32 main() {\n\
             i32 a = 2;\n\
             return exposed<i64>(0, 1) + pick(a);\n\
         }\n",
    );
    let (build, bin) = p.link(&["--no-cache"], "program");
    assert_success(&build, "link agm consumer");
    assert_exit(&bin, 14, "private template helper and overloaded export");

    p.write("main.ag", "import helper; i32 main() { return hidden(1); }\n");
    let output = agc(&p, &["check", "main.ag", "--no-cache"]).output().unwrap();
    assert!(!output.status.success(), "direct call to private helper must fail");
}

#[test]
fn merged_private_extern_declarations_stay_accessible_in_each_file() {
    let p = Project::new("merged-private-extern");
    p.write(
        "left.ag",
        "private extern \"C\" i32 shared_c_helper(i32 x);\n\
         i32 left_call(i32 x) { return shared_c_helper(x); }\n",
    );
    p.write(
        "right.ag",
        "private extern \"C\" i32 shared_c_helper(i32 x);\n\
         i32 right_call(i32 x) { return shared_c_helper(x); }\n",
    );
    p.write(
        "main.ag",
        "import left;\n\
         import right;\n\
         #[link_name(\"shared_c_helper\")]\n\
         i32 provide_helper(i32 x) { return x + 1; }\n\
         i32 main() { return left_call(2) + right_call(3); }\n",
    );
    for flags in [&["--no-cache"][..], &["--cache-dir", "cache"]] {
        let (build, bin) = p.link(flags, "program");
        assert_success(&build, "merged private extern");
        assert_exit(&bin, 7, "both wrappers call their own private extern");
    }
    p.write("main.ag", "import left; import right; i32 main() { return shared_c_helper(1); }\n");
    let output = agc(&p, &["check", "main.ag", "--no-cache"]).output().unwrap();
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        !output.status.success() && stderr.contains("function 'shared_c_helper' is private"),
        "{stderr}"
    );
}

#[test]
fn a_module_publishes_only_what_its_source_declares() {
    // The module makes an instance of its own impl and lowers a lambda, both
    // with spans inside its source.
    let p = Project::new("published-declarations");
    p.write(
        "helper.ag",
        "struct Box<T> { T value; }\n\
         impl<T{Copy}> Box<T> { T get(&self) { return self.value; } }\n\
         i64 apply<F{i64(i64)}>(F f) { return f(4); }\n\
         i64 own() { Box<i64> b = { .value = 3 }; i64 k = b.get(); return apply((i64 x) [copy k] => x + k); }\n",
    );
    p.write(
        "main.ag",
        "import helper;\ni32 main() { Box<i32> b = { .value = 2 }; return i32.low_bits(own()) + b.get(); }\n",
    );
    let emit = ["build", "helper.ag", "--emit=module", "--no-cache", "-o", "helper.agm"];
    assert_success(&agc(&p, &emit).output().unwrap(), "module");
    let interface = std::fs::read(p.path("helper.agm")).unwrap();
    let interface = agc::module_artifact::ModuleArtifact::from_bytes(&interface).unwrap();
    let starts: Vec<_> = interface
        .generic_templates
        .iter()
        .map(|text| text.split(['(', '{']).next().unwrap())
        .collect();
    assert_eq!(starts, ["struct Box<T> ", "impl<T", "i64 apply<F"]);
    std::fs::remove_file(p.path("helper.agm")).unwrap();
    for cache in [&["--no-cache"][..], &["--cache-dir", "cache"]] {
        let (build, bin) = p.link(cache, "program");
        assert_success(&build, &format!("{cache:?}"));
        assert_exit(&bin, 9, &format!("{cache:?}"));
    }
}

#[test]
fn an_interface_names_the_symbols_of_method_instances() {
    let p = Project::new("instance-symbols");
    p.write(
        "helper.ag",
        "struct S { i64 v; }\n\
         impl S { T same<T{Copy}>(&self, T n) { return n; } i64 get(&self) { return self.v; } }\n\
         i64 used() { S s = { .v = 1 }; i64 n = 4; return s.same(n) + s.get(); }\n",
    );
    for (emit, out) in [("--emit=module", "helper.agm"), ("--emit=obj", "helper.o")] {
        let built =
            agc(&p, &["build", "helper.ag", emit, "--no-cache", "-o", out]).output().unwrap();
        assert_success(&built, emit);
    }
    let interface = std::fs::read(p.path("helper.agm")).unwrap();
    let interface = agc::module_artifact::ModuleArtifact::from_bytes(&interface).unwrap();
    let object = std::fs::read(p.path("helper.o")).unwrap();
    let methods: Vec<_> =
        interface.exports.iter().filter(|export| export.name.starts_with("S::")).collect();
    assert_eq!(methods.len(), 2, "{methods:?}");
    for method in methods {
        let symbol = method.link_name.as_ref().unwrap();
        assert!(
            object.windows(symbol.len()).any(|name| name == symbol.as_bytes()),
            "no symbol {symbol}"
        );
    }
}

#[test]
fn an_interface_with_unreadable_decisions_is_rejected() {
    use agc::module_artifact::ModuleArtifact;
    let p = Project::new("unreadable-decisions");
    p.write(
        "helper.ag",
        "struct S { i64 v; }\n\
         impl S { T same<T{Copy}>(&self, T n) { return n; } }\n\
         T call<T{Copy}>(&S s, T n) { return s.same(n); }\n",
    );
    let emit = ["build", "helper.ag", "--emit=module", "--no-cache", "-o", "helper.agm"];
    assert_success(&agc(&p, &emit).output().unwrap(), "module");
    let interface = std::fs::read(p.path("helper.agm")).unwrap();
    ModuleArtifact::from_bytes(&interface).expect("a valid interface");
    let start = interface.iter().position(|byte| *byte == b'{').unwrap();
    for table in ["types", "methods"] {
        let mut read: serde_json::Value = serde_json::from_slice(&interface[start..]).unwrap();
        let entries = read["template_facts"][table].as_array_mut().unwrap();
        assert!(!entries.is_empty(), "{table}");
        entries.clear();
        let mut broken = interface[..start].to_vec();
        serde_json::to_writer(&mut broken, &read).unwrap();
        let error = ModuleArtifact::from_bytes(&broken).unwrap_err();
        assert!(error.contains("cannot be read"), "{error}");
    }
}

#[test]
fn published_bodies_are_read_with_the_type_names_of_their_module() {
    // Whether `Name*[2] p;` declares `p` depends on `Name` being a type, which
    // a declaration cut out of its module does not show.
    let p = Project::new("template-type-names");
    p.write("shapes.ag", "struct Shape { i64 sides; }\n");
    p.write(
        "helper.ag",
        "import shapes { Shape };\n\
         struct Foo { i64 x; }\n\
         private struct Hidden { i64 x; }\n\
         i64 same<T>(T _n) { return @size(T); }\n\
         i64 local<T>(T _n) { Foo a = { .x = 5 }; Foo*[2] p; p[1] = &a; return p[1].x + @size(T); }\n\
         i64 suffix<T>(T _n) { Foo a = { .x = 5 }; Foo* p[2]; p[1] = &a; return p[1].x + @size(T); }\n\
         i64 imported<T>(T _n) { Shape a = { .sides = 4 }; Shape*[2] p; p[1] = &a; return p[1].sides + @size(T); }\n\
         i64 parameter<T>(T n) { T*[2] p; p[1] = &n; return p[1] == &n ? 4 : 0; }\n\
         i64 sized<const i64 N>() { Foo a = { .x = N }; Foo*[2] p; p[1] = &a; return p[1].x; }\n\
         i64 tick() { return 1; }\n\
         i64 product<T>(T _v, i64 n) { n * tick(); return n; }\n\
         struct Later<n> { n value; }\n",
    );
    p.write(
        "main.ag",
        "import helper;\n\
         i32 main() {\n\
             return i32.low_bits(local<i32>(1) + suffix<i32>(2) + imported<i32>(3) + parameter<i32>(4) + sized<6>()\n\
                 + product<i32>(1, 5));\n\
         }\n",
    );
    for cache in [&["--no-cache"][..], &["--cache-dir", "cache"], &["--cache-dir", "cache"]] {
        let (build, bin) = p.link(cache, "program");
        assert_success(&build, &format!("{cache:?}"));
        assert_exit(&bin, 41, &format!("{cache:?}"));
    }
}

#[test]
fn pointer_owner_methods_run_from_source_and_the_module_artifact() {
    // `impl S*` takes `self` as `S*` and `&self` as `&S*`. Borrowing `self`
    // must take the address of the `S*` slot, and later overloads must stay
    // reachable through the module artifact while direct `impl S` exports win.
    let project = Project::new("pointer-owner");
    project.write(
        "helper.ag",
        "struct S { i32 x; }\n\
         impl S {\n    \
         i64 tag(&self) { return 3; }\n\
         }\n\
         impl S* {\n    \
         i64 value(self) { return 9; }\n    \
         S* get(&self) { return *self; }\n    \
         i32 read_via_self(&self) { return (*self).x; }\n    \
         i64 pick(self) { return 10; }\n    \
         i64 pick(self, i64 n) { return 20 + n; }\n    \
         void set(self, i32 v) { self.x = v; }\n\
         }\n",
    );
    project.write(
        "main.ag",
        "import helper;\n\
         i32 main() {\n    \
         S s = { .x = 1 };\n    S* p = &s;\n    p.set(4);\n    \
         S* got = p.get();\n    \
         S* rval = (&s).get();\n    \
         return i32.low_bits(p.value() + i64(got.x) + i64(rval.x) + i64(p.read_via_self()) + p.pick() + p.pick(5) + p.tag());\n}\n",
    );
    // The cache compiles `helper` as its own unit; without it, `helper` is
    // inlined as source.
    for cache in [&["--cache-dir", "cache"][..], &["--no-cache"]] {
        let (build, program) = project.link(&[&["--no-progress"], cache].concat(), "program");
        assert_success(&build, &format!("{cache:?}"));
        // 9 + 4 + 4 + 4 + 10 + 25 + 3 = 59
        assert_exit(&program, 59, &format!("{cache:?}"));
    }
}

#[test]
fn imported_destructors_run_from_source_and_the_module_artifact() {
    let project = Project::new("imported-drop");
    project.write(
        "helper.ag",
        "import std.mem;\n\
         struct Loud { i32* log; i32 id; }\n\
         impl Drop for Loud { void drop(*self) { *self.log = *self.log * 10 + self.id; } }\n\
         void eat(Loud _l) {}\n\
         impl Loud { void done(self) {} void take(*self, Loud _l) {} }\n\
         Loud loud(i32* log, i32 id) { Loud l = { .log = log, .id = id }; return move l; }\n",
    );
    project.write(
        "main.ag",
        "import helper;\n\
         struct Holder { Loud inner; }\n\
         i32 main() {\n    \
         i32 log = 0;\n    \
         {\n        \
         Loud local = loud(&log, 1);\n        \
         Holder holder = { .inner = loud(&log, 2) };\n    \
         }\n    \
         if (log != 21) { return 1; }\n    \
         log = 0;\n    \
         {\n        \
         Loud a = loud(&log, 1);\n        \
         eat(move a);\n        \
         Loud b = loud(&log, 2);\n        \
         b.done();\n        \
         Loud c = loud(&log, 3);\n        \
         Loud d = loud(&log, 4);\n        \
         c.take(move d);\n    \
         }\n    \
         if (log != 1243) { return 2; }\n    \
         return 0;\n}\n",
    );
    for cache in [&["--cache-dir", "cache"][..], &["--no-cache"]] {
        let (build, program) = project.link(&[&["--no-progress"], cache].concat(), "program");
        assert_success(&build, &format!("{cache:?}"));
        // The later local is dropped first, and an owned argument once.
        assert_exit(&program, 0, &format!("{cache:?}"));
    }
}

#[test]
fn imported_casts_run_from_source_and_the_module_artifact() {
    let project = Project::new("imported-cast");
    project.write(
        "helper.ag",
        r#"import std.mem;
i64 dropped;
i64 hundred(i64 n) { return n * 100; }
struct Owner { i64 id; }
impl Drop for Owner { void drop(*self) { dropped = dropped * 10 + self.id; } }
impl Owner { cast i64(Owner self) { return hundred(self.id); } }
struct Step { i64 n; }
impl Step {
    cast Step(Step self) { return { .n = self.n + 1 }; }
    cast [i64, i64](Step self) { return [self.n, 1]; }
    cast Result<Step, i64>(str text) { return i64(text).is_ok() ? Ok({ .n = 1 }) : Err(text.len); }
    cast Result<Self, i64>(i64 number) { return number > 9 ? Err(number) : Ok({ .n = number }); }
    cast [u8, u8](Step self) { return [u8(2), u8(2)]; }
}
i64 two<T>(T _value) { return 2; }
struct Wrap<T> { T value; i64 n; }
impl<T> Wrap<T> { i64 count(&self) { return self.n; } }
impl<T> Wrap<T> {
    cast i64(Wrap<T> self) { T value = self.value; return self.count() * two(value); }
    cast T(Wrap<T> self) { return self.value; }
}
impl<U> Wrap<U> { cast bool(Wrap<U> self) { return self.n > 0; } }
trait Named { i64 name(&self); }
impl Named for Step { i64 name(&self) { return self.n; } }
impl<T{Named}> Wrap<T> {
    cast [i64, i64](Wrap<T> self) { return [self.label(), self.n]; }
    i64 label(&self) { return self.value.name() * 10; }
}
struct Bare<T> { T value; }
impl<T> Wrap<T> {
    cast Result<Wrap<T>, bool>(Bare<T> bare) { i64 size = two(bare.value); return Ok({ .value = bare.value, .n = size }); }
}
T recast<T>(T value) { return T(value); }
i64 nested<T>(T value) { Wrap<T> inner = { .value = value, .n = 3 }; return i64(recast(inner)); }
Owner owner(i64 id) { return { .id = id }; }
i64 log() { return dropped; }
"#,
    );
    project.write(
        "main.ag",
        r#"import helper;
type Wide = [i64, i64];
type Narrow = [u8, u8];
i64 number(i64 n) { return n; }
i64 wide([i64, i64] pair) { return pair[0] + pair[1]; }
i64 narrow([u8, u8] pair) { return pair[0] + pair[1]; }
i64 viewed(&Owner view) { return number(i64(*view)) + i64(view); }
i32 main() {
    {
        Owner first = owner(1);
        if (viewed(&first) != 200 || i64(first) != 100) { return 1; }
        if (i64(owner(2)) != 200 || number(i64(owner(3))) != 300) { return 2; }
        if (log() != 0) { return 3; }
    }
    if (log() != 321) { return 4; }
    Step step = { .n = 5 };
    Step next = Step(step);
    if (next.n != 6 || wide(Wide(step)) != 6 || narrow(Narrow(step)) != 4) { return 5; }
    Wrap<f64> wrap = { .value = 1.5, .n = 4 };
    if (i64(wrap) != 8 || number(i64(wrap)) != 8 || f64(wrap) != 1.5) { return 6; }
    Wrap<Step> named = { .value = step, .n = 2 };
    [i64, i64] parts = Wide(named);
    if (!bool(wrap) || parts[0] != 50 || parts[1] != 2 || named.label() != 50) { return 8; }
    if (recast(wrap).n != 4 || nested(u16(1)) != 6) { return 7; }
    if (Step(8).unwrap().n != 8 || Step(10).unwrap_err() != 10) { return 9; }
    if (Step("5").unwrap().n != 1 || Step("five").unwrap_err() != 4) { return 10; }
    Bare<f64> bare = { .value = 2.5 };
    if (Wrap<f64>(bare).unwrap().n != 2 || Wrap<f64>(bare).unwrap().value != 2.5) { return 11; }
    return 0;
}
"#,
    );
    for cache in [&["--cache-dir", "cache"][..], &["--no-cache"]] {
        let (build, program) = project.link(&[&["--no-progress"], cache].concat(), "program");
        assert_success(&build, &format!("{cache:?}"));
        assert_exit(&program, 0, &format!("{cache:?}"));
    }
}

#[test]
fn an_imported_generic_type_has_the_methods_of_all_its_impls() {
    let project = Project::new("imported-impls");
    project.write(
        "helper.ag",
        r#"import std.mem;
i64 dropped;
i64 log() { return dropped; }
struct Part<T> { T value; }
impl<T> Part<T> { i64 unused(&self) { return 0; } }
impl<T> Part<T> { i64 seven(&self) { return 7; } }
impl<T> Drop for Part<T> { void drop(*self) { dropped = dropped + 1; } }
struct Whole<T> { Part<T> part; }
impl<T> Whole<T> {
    cast i64(Whole<T> self) { return self.part.seven(); }
    i64 far(&self) { return self.part.seven() + 1; }
    i64 near(&self) { return self.sibling(); }
}
impl<T> Whole<T> { i64 sibling(&self) { return 9; } }
"#,
    );
    project.write(
        "main.ag",
        r#"import helper;
i32 main() {
    {
        Whole<i32> whole = { .part = { .value = 1 } };
        if (i64(whole) != 7 || whole.far() != 8 || whole.near() != 9) { return 1; }
        Part<i64> part = { .value = 1 };
        if (log() != 0) { return 2; }
    }
    return log() == 2 ? 0 : 3;
}
"#,
    );
    for cache in [&["--cache-dir", "cache"][..], &["--no-cache"]] {
        let (build, program) = project.link(&[&["--no-progress"], cache].concat(), "program");
        assert_success(&build, &format!("{cache:?}"));
        assert_exit(&program, 0, &format!("{cache:?}"));
    }
}

#[test]
fn an_imported_generic_type_gets_only_the_methods_that_apply_and_are_called() {
    let project = Project::new("imported-methods");
    project.write(
        "helper.ag",
        r#"import std.io;
i64 dropped;
i64 log() { return dropped; }
trait Named { i64 name(&self); }
struct Item { i64 n; }
impl Named for Item { i64 name(&self) { return self.n; } }
struct Plain { i32 a; }
struct Box<T> { T value; }
impl<T{Named}> Drop for Box<T> { void drop(*self) { dropped = dropped + self.value.name(); } }
impl<T{Named}> Display for Box<T> { void fmt(&self, &mut BufWriter out) { out.write_str("named"); } }
struct Pair<T> { T a; }
impl<T> Display for Box<Pair<T>> { void fmt(&self, &mut BufWriter out) { out.write_str("pair"); } }
trait Peek { i64 peek(*self); }
impl<T> Peek for Box<T>* { i64 peek(*self) { return 7; } }
i64 look<T>(Box<T>* target) { return target.peek(); }
// Only for `Box<Item>`: `Item` is no type parameter.
impl Box<Item> { i64 pick(&self, i64 _n) { return self.value.n; } }
impl<T> Box<T> {
    i64 direct(&self) { return self.pick(true); }
    i64 chained(&self) { return self.me().pick(true); }
    i64 stored(&self) { let me = self.me(); return me.pick(true); }
    i64 static_pick(&self) { return Box<T>.of(1); }
    i64 nested(&self) { let me = self.me(); i64 a = me.helped(true); i64 b = 6; return a + b; }
    i64 summed(&self) { return self.me().sum(1, 2, 3); }
    i64 widened(&self, i32 n) { return self.wide(n) + 10 * self.wide(true); }
}
i64 five<T>(&T _v) { i64 five = 5; return five; }
impl<T> Box<T> {
    T of(&self, i32 _n) { return self.value + self.value; }
    i64 helped(&self, bool _b) { i64 five = five<T>(&self.value); return five; }
    i64 sum(&self, i64... all) {
        i64 total = 0;
        for (i64 i = 0; i < i64(all.len); i = i + 1) { total = total + all[i]; }
        return total;
    }
}
impl<T> Box<T> {
    i64 of(i32 _n) { return 7; }
    &Box<T> me(&self) { return self; }
    // Has no instance for a type without `+`.
    T pick(&self, i32 _n) { return self.value + self.value; }
    i64 pick(&self, bool _b) { return 5; }
    i64 wide(&self, i64 n) { return n; }
    i64 wide(&self, bool _b) { return 3; }
}
"#,
    );
    // Instantiates the same methods as the main module.
    project.write(
        "other.ag",
        r#"import helper;
i64 other() { Box<Plain> plain = { .value = { .a = 1 } }; return plain.nested() + plain.summed(); }
"#,
    );
    project.write(
        "main.ag",
        r#"import std.io;
import helper;
import other;
i32 main() {
    {
        Box<Item> item = { .value = { .n = 3 } };
        Box<i32> number = { .value = 1 };
        Box<Plain> plain = { .value = { .a = 1 } };
        Box<Pair<i32>> pair = { .value = { .a = 1 } };
        @println("{} {} {}", item, number, pair);
        if (look<i32>(&number) != 7) { return 5; }
        if (item.direct() != 5 || item.pick(i64(1)) != 3) { return 4; }
        if (plain.direct() != 5 || plain.chained() != 5 || plain.stored() != 5) { return 1; }
        if (plain.widened(4) != 34) { return 2; }
        if (plain.static_pick() != 7 || plain.nested() != 11 || plain.summed() != 6 || other() != 17) { return 6; }
    }
    return log() == 3 ? 0 : 3;
}
"#,
    );
    for cache in [&["--cache-dir", "cache"][..], &["--no-cache"]] {
        let (build, program) = project.link(&[&["--no-progress"], cache].concat(), "program");
        assert_success(&build, &format!("{cache:?}"));
        let run = Command::new(&program).output().expect("run program");
        assert_success(&run, &format!("{cache:?}"));
        assert_eq!(
            String::from_utf8_lossy(&run.stdout),
            "named Box { value: 1 } pair\n",
            "{cache:?}"
        );
    }
}

#[test]
fn a_generic_body_calls_the_chosen_overload_of_an_imported_function() {
    let project = Project::new("imported-overload");
    project.write(
        "helper.ag",
        r#"i64 pick<T>(T _v, i32 _tag) { return 100 + @size(T); }
i64 pick<T>(T _v, bool _tag) { return 200 + @size(T); }
type Number = i64;
i64 aliased<T>(T _v, Number* _n) { return 300 + @size(T); }
i64 aliased<T>(T _v, Number _n) { return 400 + @size(T); }
i64 count<T>(T _v) { return 1; }
i32 count<T, U>(T _v) { return 2; }
i64 counted<T>(T v) { return 10 * count<T>(v) + count<T, bool>(v); }
struct Far<T> { T v; }
impl<T> Far<T> {
    i64 both(&self) { return 1000 * pick(self.v, true) + pick<T>(self.v, 1); }
}
"#,
    );
    project.write(
        "main.ag",
        r#"import helper;
struct Wrap<T> { T v; }
impl<T> Wrap<T> { i64 both(&self) { return 1000 * pick(self.v, true) + pick<T>(self.v, 1); } }
i32 main() {
    Wrap<i32> small = { .v = 1 };
    Wrap<i64> wide = { .v = 1 };
    if (aliased<i32>(1, &wide.v) != 304 || aliased(small.v, wide.v) != 404) { return 2; }
    Far<i32> far = { .v = 1 };
    if (far.both() != 204104 || count<i32, bool>(1) != 2 || count<i32>(1) != 1) { return 3; }
    if (counted<u8>(1) != 12) { return 4; }
    return small.both() == 204104 && wide.both() == 208108 && pick(small.v, 1) == 104 ? 0 : 1;
}
"#,
    );
    for cache in [&["--cache-dir", "cache"][..], &["--no-cache"]] {
        let (build, program) = project.link(&[&["--no-progress"], cache].concat(), "program");
        assert_success(&build, &format!("{cache:?}"));
        assert_exit(&program, 0, &format!("{cache:?}"));
    }
}

/// An importer binds the type parameters of what it calls as the module itself
/// does: from arguments, expected types and defaults, and never by name.
#[test]
fn imported_generics_keep_their_type_arguments_and_defaults() {
    let project = Project::new("imported-bindings");
    project.write(
        "helper.ag",
        r#"struct Tag<T> { i64 n; }
struct Box<T, D = i32> { T value; }
impl<T, D> Box<T, D> { i64 tag(&self) { return @size(D); } }
impl<T> Tag<T> { Tag<T> make() { return { .n = @size(T) }; } }
Tag<T> blank<T>() { return { .n = @size(T) }; }
Tag<T> returned<T>() { return blank(); }
Tag<U> renamed<U>() { return blank(); }
i64 width<T>() { return @size(T); }
i64 widths<A, B>() { return 10 * width<A>() + width<B>(); }
Box<T> direct<T>(T x) { return { .value = x }; }
Box<T> nested<T>(T x) { return direct(x); }
Box<T> declared<T>(T x) { Box<T> box = { .value = x }; return box; }
type Word = i64;
struct Source { i64 n; }
impl Source { Tag<U> tagged<U>(&self) { return { .n = @size(U) + self.n }; }
    i64 size<U>(&self, U _x) { return @size(U) + self.n; }
    Word plain(&self) { return self.n; }
    Word more(&self, Word n) { return self.n + n; }
    i64 count(&self) { return 7; }
    i64 count<U>(&self, U _x) { return 70 + @size(U); }
    i64 through_plain<U>(&self, U _x) { return 100 * self.plain() + @size(U); }
    i64 through_generic(&self) { return self.size(i64(1)) + self.count(u8(1)); }
}
"#,
    );
    let main = r#"import helper;
Tag<T> relay<T>() { return blank(); }
Tag<U> relay_renamed<U>() { return returned(); }
Box<T> forward<T>(T x) { Box<T> box = nested(x); return box; }
i32 main() {
    Tag<i32> small = relay();
    Tag<i64> large = relay_renamed();
    Tag<i16> middle = renamed();
    if (small.n != 4 || large.n != 8 || middle.n != 2) { return 1; }
    if (widths<i32, i64>() != 48 || widths<i64, i32>() != 84) { return 2; }
    Box<i32, i32> full = nested(7);
    if (full.value != 7 || direct(7).tag() != 4 || declared(7).value != 7 || forward(i64(7)).value != 7) { return 3; }
    Source source = { .n = 1 };
    Tag<i32> from_method = source.tagged();
    Tag<i16> from_static = Tag.make();
    if (from_method.n != 5 || from_static.n != 2) { return 4; }
    return source.size(i64(3)) == 9 && source.size(u8(3)) == 2 && source.plain() == 1 && source.count() == 7
        && source.count(i32(1)) == 74 && source.through_plain(i16(1)) == 102 && source.through_generic() == 80
        && source.more(2) == 3 ? 0 : 5;
}
"#;
    let open = r#"import helper;
i64 relay<T>() { let tag = blank(); return tag.n; }
i32 main() { Source source = { .n = 1 }; let open = source.tagged(); return i32.low_bits(relay<i32>() + open.n); }
"#;
    for cache in [&["--cache-dir", "cache"][..], &["--no-cache"]] {
        let args = [&["--no-progress"], cache].concat();
        project.write("main.ag", main);
        for round in ["first", "second"] {
            let (build, program) = project.link(&args, "program");
            assert_success(&build, &format!("{cache:?} {round}"));
            assert_exit(&program, 0, &format!("{cache:?} {round}"));
        }
        project.write("main.ag", open);
        let (build, _) = project.link(&args, "program");
        assert!(!build.status.success(), "{cache:?}");
        let errors = text(&build.stderr);
        for message in [
            "cannot infer type parameter `T` of `blank`",
            "cannot infer type parameter `U` of `tagged`",
        ] {
            assert!(errors.contains(message), "{cache:?}: {errors}");
        }
    }
}

#[test]
fn an_imported_generic_body_calls_what_the_checker_chose() {
    let project = Project::new("imported-choice");
    project.write(
        "helper.ag",
        r#"import std.io;
import std.mem.vec;
import std.ops;
macro choose(v, tag) { return pick(v, tag); }
i64 pick<T>(T _v, bool _b) { return 200; }
i64 pick<T>(T _v, i64 n) { return 100 + n; }
i64 pick(bool _v, str _s) { return 500; }
i64 near<T>(T _v, i64 _n) { return 1; }
i64 near<T>(T _v, i32 _n) { return 2; }
i64 size<T>(T _a, T _b) { return @size(T); }
T same<T>(T v) { return v; }
i32 three() { return 3; }
i64 arguments<T>(T v, i32 n, &i32 r, i32* p) {
    i64 calls = pick(v, n) + pick(v, 5) + pick(v, three()) + pick(v, same<i32>(4));
    i64 values = pick(v, r + 1) + pick(v, p[0]) + pick(v, *p) + pick(v, n > 1 ? n : 2) + pick(v, n < 3);
    return calls * 1000 + values;
}
i64 closest<T>(T v, i32 a, i64 b) { return 10 * near(v, a) + near(v, b); }
i64 literals<T>(T v, i32 n) { return 10 * size(5, 6) + size(1, n) + pick(true, "x"); }
// Each use of the macro means its own overload.
i64 expanded<T>(T v) { return 1000 * @choose(v, true) + @choose(@choose(v, 1), @choose(v, three()) > 0); }
struct Value { i64 n; }
impl Add<Value> for Value {
    Value __add(self, Value other) { Value sum = { .n = self.n + other.n }; return sum; }
}
T twice<T>(T v, i32 _n) { return v + v; }
T twice<T>(T v, bool _b) { return v; }
Vec<T> filled<T>(T v, i32 n) {
    Vec<T> all = Vec<T>.new();
    for i in 0..n { all.push(v); }
    return move all;
}
Vec<T> filled<T>(T _v, bool _b) { return Vec<T>.new(); }
// `+` and the index resolve methods at the place of the calls.
i64 operators<T>(T _v, Value value) {
    Value sum = twice(value, i32(1));
    return 10 * sum.n + filled(i64(7), three())[2];
}
struct Box<T> { T v; }
impl<T> Box<T> {
    &Box<T> me(&self) { return self; }
    // Only code generation instantiates what the result of `me` calls.
    i64 lazy(&self) { return self.me().late(three()); }
    i64 result(&self) { return same(self.me()).late(true); }
}
impl<T> Box<T> {
    i64 late(&self, i32 n) {
        @println("{}", pick(self.v, three()));
        return pick(self.v, n) + size(1, 2);
    }
    i64 late(&self, bool _b) { return 7; }
    i64 macros(&self) { return 1000 * @choose(self.v, true) + @choose(self.v, three()); }
}
"#,
    );
    project.write(
        "main.ag",
        r#"import std.io;
import helper;
i32 main() {
    i32 n = 7;
    Box<u8> box = { .v = 1 };
    @println("{} {}", arguments<u8>(1, 7, &n, &n), closest<u8>(1, 1, 1));
    // Declares an instance that `lazy` must not take for its own.
    i64 other = pick<u8>(1, true);
    i64 lazy = box.lazy();
    @println("{} {} {} {}", literals<u8>(1, 1), other, lazy, box.result());
    Value value = { .n = 4 };
    @println("{} {} {}", expanded<u8>(1), box.macros(), operators<u8>(1, value));
    return 0;
}
"#,
    );
    for cache in [&["--cache-dir", "cache"][..], &["--no-cache"]] {
        let (build, program) = project.link(&[&["--no-progress"], cache].concat(), "program");
        assert_success(&build, &format!("{cache:?}"));
        let run = Command::new(&program).output().expect("run program");
        assert_success(&run, &format!("{cache:?}"));
        assert_eq!(
            String::from_utf8_lossy(&run.stdout),
            "419629 21\n103\n544 200 107 7\n200200 200103 87\n",
            "{cache:?}"
        );
    }
}

#[test]
fn an_imported_generic_body_means_what_its_module_checked() {
    let project = Project::new("imported-bodies");
    project.write(
        "helper.ag",
        r#"import std.mem.vec;
import std.slice;
import std.string;
macro doubled(v) { let twice = v + v; return twice; }
i64 looped<T>(&Vec<T> v) {
    i64 n = 0;
    for _x in *v {
        // The literals are `i32`, then `i64`.
        for p in [1, 2] { n += p; }
        for q in [6000000000, 5000000000] { n += q; }
    }
    return n;
}
i64 consumed<T>(Vec<T> v) {
    i64 n = 0;
    for _x in move v { n += 1; }
    return n;
}
Vec<String> words() {
    Vec<String> all = Vec<String>.new();
    all.push(String.from_str("abc"));
    all.push(String.from_str("d"));
    return move all;
}
i64 strings<T>(T _v) {
    i64 length = 0;
    for s in words() { length += s.len(); }
    return length * 10 + consumed(words());
}
Optional<T> wrap<T>(T v, bool some) {
    if (some) { return Some(v); }
    return None;
}
Result<T, Error> check<T>(T v, bool ok) {
    if (ok) { return Ok(v); }
    return Err(3, "no");
}
i64 matched<T>(T v) {
    i64 some = match wrap(v, true) { Some(_x) : 1, None : 0, } + match wrap(v, false) { Some(_x) : 0, None : 2, };
    return some * 10 + match check(v, false) { Ok(_x) : 0, Err(e) : e.code, };
}
i64 views<T>(T _v) {
    i32[2] a = {1, 2};
    Slice<i32> s = a[:];
    Optional<&Slice<i32>> none = None;
    Optional<&Slice<i32>> some = Some(&s);
    return match none { Some(_x) : 0, None : 10, } + match some { Some(x) : i64(x.len()), None : 0, };
}
i64 inferred<T>(T v) {
    let big = 4294967296;
    let some = wrap(v, true);
    return big + match some { Some(_x) : 1, None : 0, } + @doubled(2147483648) + @doubled(1);
}
struct never { i64 n; }
never same(never v) { return v; }
struct Meters { i64 n; }
impl Meters { cast i64(Meters self) { return self.n; } }
struct Trip<T> { T id; Meters length; }
impl<T> Trip<T> {
    i64 far(&self) {
        i64 n = i64(self.length);
        [i64, i64] pair = [i64(self.length), 5];
        return n * 10 + pair[0];
    }
}
"#,
    );
    project.write(
        "main.ag",
        r#"import std.io;
import std.mem.vec;
import helper;
i32 main() {
    Vec<u8> bytes = Vec<u8>.new();
    bytes.push(1);
    bytes.push(2);
    Trip<u8> trip = { .id = 1, .length = { .n = 4 } };
    @println("{} {}", looped(&bytes), strings<u8>(1));
    never named = { .n = 9 };
    @println("{} {} {} {} {}", same(named).n, matched<u8>(1), views<u8>(1), inferred<u8>(1), trip.far());
    return 0;
}
"#,
    );
    for cache in [&["--cache-dir", "cache"][..], &["--no-cache"]] {
        let (build, program) = project.link(&[&["--no-progress"], cache].concat(), "program");
        assert_success(&build, &format!("{cache:?}"));
        let run = Command::new(&program).output().expect("run program");
        assert_success(&run, &format!("{cache:?}"));
        assert_eq!(
            String::from_utf8_lossy(&run.stdout),
            "22000000006 42\n9 33 12 8589934595 44\n",
            "{cache:?}"
        );
    }
}

#[test]
fn imported_generic_bodies_call_methods_with_their_type_arguments() {
    let project = Project::new("imported-method-arguments");
    project.write(
        "deep.ag",
        r#"import std.io;
import std.ops;
trait Tell { i64 tell<U>(&self, U x); }
struct Meter { i64 n; }
impl Meter {
    i64 size<U>(&self, U _x) { return @size(U) + self.n; }
    private i64 hidden<U>(&self, U _x) { return @size(U) + 1000; }
    i64 shown<U>(&self, U x) { return self.hidden(x); }
    Meter __mul<U>(&self, U _x) { return { .n = @size(U) }; }
}
impl Tell for Meter { i64 tell<U>(&self, U x) { return 100 + self.size(x); } }
struct Tag<T> { i64 n; }
impl<T> Tag<T> {
    Tag<T> make() { return { .n = @size(T) }; }
    Tag<T> wider(&self) { Tag<T> other = Tag.make(); return { .n = self.n + other.n }; }
    i64 with<U>(&self, U _x) { return self.n * 10 + @size(U); }
}
struct Loud<T> { T value; }
impl<T{Tell}> Drop for Loud<T> { void drop(*self) { u8 one = 1; @println("drop {}", self.value.tell(one)); } }
"#,
    );
    project.write(
        "helper.ag",
        r#"import deep;
import std.mem.vec;
import std.iter;
macro sized(m, x) { return m.size(x) + m.size(1); }
i64 relay<T>(&Meter m, T x) { return m.size(x) * 100 + m.shown(x); }
i64 built<T>() { Tag<T> tag = Tag.make(); return tag.wider().n; }
i64 mixed<T, U>(T _t, U u) { Tag<T> tag = Tag.make(); return tag.wider().with(u); }
i64 told<P{Tell}, U>(&P p, U u) { return p.tell(u) * 3; }
i64 told_on<P{Tell}, U>(&P p, U u) { return told(p, u); }
i64 expanded<T>(&Meter m, T x) { return @sized(m, x) * 1000 + @sized(m, @sized(m, x)); }
i64 times<T>(&Meter m, T x) { Meter n = *m * x; return n.n; }
void loud<P{Copy, Tell}>(P p) { Loud<P> held = { .value = p }; }
i64 counted<T{Copy}>(T x) { Vec<T> all = Vec.new(); all.push(x); all.push(x); i64 n = 0; for _v in all.iter() { n += 1; } return n; }
struct Pair<A, B> { A a; B b; }
impl<A{Copy}, B{Copy}> Pair<A, B> {
    Pair<B, A> swap(&self) { return { .a = self.b, .b = self.a }; }
    i64 id<C>(&self, C c) { Tag<C> tag = Tag.make(); return @size(A) * 100 + @size(B) * 10 + tag.with(c); }
    i64 swapped<C>(&self, C c) { return self.swap().id(c); }
}
"#,
    );
    let main = r#"import std.io;
import deep;
import helper;
struct T { i64 a; i64 b; i64 c; }
impl Tell for T { i64 tell<U>(&self, U _x) { return 7000 + @size(U); } }
i64 local<T{Copy}, U{Copy}>(T x, U y) { Pair<T, U> pair = { .a = x, .b = y }; return pair.swapped(y); }
i32 main() {
    Meter m = { .n = 0 };
    i16 small = 1;
    T own = { .a = 1, .b = 2, .c = 3 };
    @println("{} {}", relay(&m, small), relay(&m, own));
    @println("{} {} {}", built<i16>(), built<T>(), mixed(small, own));
    @println("{} {} {}", told(&m, small), told_on(&m, own), told_on(&own, small));
    @println("{} {}", expanded(&m, small), times(&m, small));
    loud(m);
    loud(own);
    @println("{} {}", counted(small), local(small, own));
    return 0;
}
"#;
    let expected = "1202 3424\n4 48 64\n306 372 21006\n6012 2\ndrop 101\ndrop 7001\n2 2684\n";
    // The second cached build reads the modules that the first one made.
    let cached = &["--cache-dir", "cache"][..];
    for (case, cache, end) in
        [("cold", cached, ""), ("warm", cached, "// again\n"), ("no cache", &["--no-cache"], "")]
    {
        project.write("main.ag", &format!("{main}{end}"));
        let (build, program) = project.link(&[&["--no-progress"], cache].concat(), "program");
        assert_success(&build, case);
        let run = Command::new(&program).output().expect("run program");
        assert_success(&run, case);
        assert_eq!(String::from_utf8_lossy(&run.stdout), expected, "{case}");
    }
}

/// Two declarations with one signature stay apart where the importer makes the
/// instances, and where it adds one of the two.
#[test]
fn imported_methods_of_one_signature_stay_apart() {
    let project = Project::new("imported-same-signature");
    project.write(
        "deep.ag",
        r#"struct S<T> { T v; }
impl<T> S<T> { i64 f(&self, T _x) { return 1; } i64 f(&self, i64 _x) { return 2; } i64 g(&self, T x) { return self.f(x); } i64 h(&self, i64 x) { return self.f(x); } i64 name(&self, i64 _x) { return 1; } }
trait Named { i64 name(&self); }
i64 inner<T{Named}>(&T x) { return x.name(); }
i64 deep_h() { S<i64> s = { .v = 1 }; return s.h(1); }
"#,
    );
    project.write(
        "main.ag",
        r#"import deep;
impl<T> Named for S<T> { i64 name(&self) { return 2; } }
i64 outer<U>(U u) { S<U> a = { .v = move u }; return inner(&a) * 10 + a.g_or(); }
impl<T> S<T> { i64 g_or(&self) { return 5; } }
i32 main() { S<i64> s = { .v = 1 }; i64 one = 1; @println("{} {} {} {}", s.g(1), s.h(1), deep_h(), outer(one)); return 0; }
"#,
    );
    for cache in [&["--cache-dir", "cache"][..], &["--no-cache"]] {
        let (build, program) = project.link(&[&["--no-progress"], cache].concat(), "program");
        assert_success(&build, &format!("{cache:?}"));
        let run = Command::new(&program).output().expect("run program");
        assert_success(&run, &format!("{cache:?}"));
        assert_eq!(String::from_utf8_lossy(&run.stdout), "1 2 2 25\n", "{cache:?}");
    }
}

#[test]
fn a_bound_call_keeps_its_trait_when_the_importer_adds_an_inherent_method() {
    let project = Project::new("imported-bound-conflict");
    project.write(
        "deep.ag",
        r#"trait Named { i64 name(&self); }
struct S<T> { T v; }
impl<T> Named for S<T> { i64 name(&self) { return 2; } }
i64 inner<T{Named}>(&T x) { return x.name(); }
"#,
    );
    let main = "import deep;
i32 main() { S<i64> s = { .v = 1 }; return i32.low_bits(inner(&s)); }
";
    project.write("main.ag", main);
    let (build, program) = project.link(&["--cache-dir", "cache"], "program");
    assert_success(&build, "before adding a competing method");
    assert_exit(&program, 2, "before adding a competing method");

    // Adding an inherent `name` on `S<T>` does not break calls through `T{Named}`.
    project
        .write("main.ag", &format!("{main}impl<T> S<T> {{ i64 name(&self) {{ return 1; }} }}\n"));
    for cache in [&["--cache-dir", "cache"][..], &["--no-cache"]] {
        let (build, program) = project.link(cache, "program");
        assert_success(&build, &format!("{cache:?}"));
        assert_exit(&program, 2, &format!("{cache:?}"));
    }

    // A direct concrete call `s.name()` is still ambiguous unless qualified.
    project.write(
        "main.ag",
        "import deep;\nimpl<T> S<T> { i64 name(&self) { return 1; } }\n\
         i32 main() { S<i64> s = { .v = 1 }; return i32.low_bits(s.name()); }\n",
    );
    for cache in [&["--cache-dir", "cache"][..], &["--no-cache"]] {
        let (build, _) = project.link(cache, "program");
        let errors = text(&build.stderr);
        assert!(
            !build.status.success() && errors.contains("ambiguous overload for 'name'"),
            "{cache:?}: {errors}"
        );
    }
}

#[test]
fn default_methods_run_from_source_and_the_module_artifact() {
    let project = Project::new("trait-defaults");
    project.write(
        "deep.ag",
        r#"trait Tell { i64 tell(&self); i64 twice(&self) { return self.tell() * 2; } }
struct Q<T> { T a; }
impl<T> Tell for Q<T> { i64 tell(&self) { return 1; } }
i64 go<T>(T x) { Q<T> q = { .a = move x }; return q.twice(); }
private trait Hidden { i64 seen(&self); i64 hidden(&self) { return self.seen() + 5; } }
impl<T> Hidden for Q<T> { i64 seen(&self) { return 2; } }
i64 peek<T>(T x) { Q<T> q = { .a = move x }; return q.hidden(); }
struct Plain { i64 n; }
impl Tell for Plain { i64 tell(&self) { return self.n; } }
i64 told<T{Tell}>(&T x) { return x.twice(); }
"#,
    );
    // An impl in the importer takes the defaults too.
    project.write(
        "main.ag",
        r#"import deep;
struct Mine { i64 n; }
impl Tell for Mine { i64 tell(&self) { return self.n; } }
i32 main() {
    if (go(1) != 2 || peek(1) != 7) { return 1; }
    Q<bool> q = { .a = true };
    if (q.twice() != 2 || told(&q) != 2) { return 2; }
    Plain plain = { .n = 3 };
    if (plain.twice() != 6 || told(&plain) != 6) { return 3; }
    Mine mine = { .n = 4 };
    if (mine.twice() != 8 || told(&mine) != 8) { return 4; }
    return 0;
}
"#,
    );
    for cache in [&["--cache-dir", "cache"][..], &["--no-cache"]] {
        let (build, program) = project.link(&[&["--no-progress"], cache].concat(), "program");
        assert_success(&build, &format!("{cache:?}"));
        assert_exit(&program, 0, &format!("{cache:?}"));
    }
}

#[test]
fn imported_default_methods_mean_what_their_module_checked() {
    // Every impl has its own copy of a default, so the checker can decide
    // differently about one place in the trait.
    let project = Project::new("trait-default-facts");
    project.write(
        "deep.ag",
        r#"import std.iter;
macro doubled(x) { return x * 2; }
i64 pick<T>(T _x, i32 _y) { return 1; }
i64 pick<T>(T _x, bool _y) { return 2; }
i64 size<T>(T _x) { return @size(T); }
trait Mark { i64 mark(&self); }
struct Marked { i64 n; }
impl Mark for Marked { i64 mark(&self) { return self.n; } }
trait Source<U> {
    type Item;
    U key(&self);
    Item item(&self);
    i64 chosen(&self) { return pick(1, self.key()); }
    i64 key_size(&self) { return size(self.key()); }
    i64 looped(&self) { i64 total = 0; for n in 0..4 { total = total + n; } return @doubled(total); }
    Optional<Item> found(&self) { let item = self.item(); return Some(item); }
    i64 sized<T>(&self, T other) { return size(self.item()) * 10 + size(other); }
}
// Only an impl whose `Rating` is marked gets `rated`.
trait Rated { type Rating; Rating rating(&self); i64 rated(&self) where Rating{Mark} { return self.rating().mark(); } }
struct A<T> { T a; }
struct B<T> { T b; }
impl<T{Copy}> Source<i32> for A<T> { type Item = T; i32 key(&self) { return 1; } T item(&self) { return self.a; } }
impl<T{Copy}> Source<bool> for B<T> { type Item = Marked; bool key(&self) { return true; } Marked item(&self) { return { .n = 7 }; } }
impl<T{Copy}> Rated for A<T> { type Rating = i64; i64 rating(&self) { return 1; } }
impl<T{Copy}> Rated for B<T> { type Rating = Marked; Marked rating(&self) { return { .n = 7 }; } }
i64 through_a<T{Copy}>(T x) { A<T> a = { .a = x }; return a.chosen() * 100 + a.key_size(); }
i64 through_b<T{Copy}>(T x) { B<T> b = { .b = x }; return b.chosen() * 100 + b.key_size() + b.rated(); }
i64 rest<T{Copy}>(T x) { A<T> a = { .a = x }; return a.looped() * 100 + a.sized(i16(1)); }
"#,
    );
    project.write(
        "main.ag",
        r#"import deep;
i32 main() {
    if (through_a(1) != 104) { return 1; }
    if (through_b(1) != 208) { return 2; }
    if (rest(u8(1)) != 1212 || rest(1.5) != 1282) { return 3; }
    A<i64> a = { .a = 5 };
    B<u8> b = { .b = 1 };
    if (a.chosen() != 1 || b.chosen() != 2) { return 4; }
    if (a.key_size() != 4 || b.key_size() != 1 || b.rated() != 7) { return 5; }
    if (a.sized(true) != 81 || b.looped() != 12) { return 6; }
    i64 found = match a.found() { Some(n) : n, None : 0 };
    if (found != 5) { return 7; }
    return 0;
}
"#,
    );
    for cache in [&["--cache-dir", "cache"][..], &["--no-cache"]] {
        let (build, program) = project.link(&[&["--no-progress"], cache].concat(), "program");
        assert_success(&build, &format!("{cache:?}"));
        assert_exit(&program, 0, &format!("{cache:?}"));
    }
}

#[test]
fn impls_take_the_defaults_of_a_trait_in_another_module() {
    let project = Project::new("foreign-trait-defaults");
    // Whether `Unit*[2] p;` declares `p` depends on the types of `base`.
    project.write(
        "base.ag",
        r#"struct Unit { i64 n; }
i64 same<T>(T _x, i64 n) { return n; }
trait Tell {
    i64 tell(&self);
    i64 twice(&self) { Unit u = { .n = self.tell() }; Unit*[2] p; p[1] = &u; return same(true, p[1].n) * 2; }
}
"#,
    );
    project.write(
        "deep.ag",
        r#"import base;
import std.iter;
struct Q<T> { T a; }
impl<T> Tell for Q<T> { i64 tell(&self) { return 1; } }
i64 go<T>(T x) { Q<T> q = { .a = move x }; return q.twice(); }
struct Fixed<const i64 N> { i64 v; }
impl<const i64 N> Tell for Fixed<N> { i64 tell(&self) { return N; } }
struct Repeat<T> { T value; i64 left; }
impl<T{Copy}> Iterator for Repeat<T> {
    type Item = T;
    Optional<T> next(&mut self) {
        if (self.left == 0) { return None; }
        self.left = self.left - 1;
        return Some(self.value);
    }
}
Repeat<T> repeat<T{Copy}>(T value, i64 left) { return { .value = value, .left = left }; }
i64 counted<T{Copy}>(T value) { return i64(repeat(value, 3).count()); }
"#,
    );
    project.write(
        "main.ag",
        r#"import deep;
i32 main() {
    if (go(1) != 2) { return 1; }
    Q<bool> q = { .a = true };
    if (q.twice() != 2) { return 2; }
    Fixed<4> fixed = { .v = 0 };
    if (fixed.twice() != 8) { return 3; }
    if (counted(1) != 3 || repeat(true, 5).count() != 5) { return 4; }
    i64 base = 2;
    if (repeat(i64(1), 3).map((i64 x) [copy base] => x + base).fold(i64(0), (i64 a, i64 x) => a + x) != 9) { return 5; }
    return 0;
}
"#,
    );
    for cache in [&["--cache-dir", "cache"][..], &["--no-cache"]] {
        let (build, program) = project.link(&[&["--no-progress"], cache].concat(), "program");
        assert_success(&build, &format!("{cache:?}"));
        assert_exit(&program, 0, &format!("{cache:?}"));
    }
    // `deep` has an object of its own, whose interface needs neither source.
    for module in ["base", "deep"] {
        let (source, interface) = (format!("{module}.ag"), format!("{module}.agm"));
        let mut emit =
            agc(&project, &["build", &source, "--emit=module", "--no-cache", "-o", &interface]);
        assert_success(&emit.arg("-I").arg(checkout()).output().unwrap(), module);
        std::fs::remove_file(project.path(&source)).unwrap();
    }
    let (build, program) = project.link(&["--no-progress", "--no-cache"], "program");
    assert_success(&build, "interfaces");
    assert_exit(&program, 0, "interfaces");
}

#[test]
fn an_imported_type_replaces_the_automatic_import() {
    let project = Project::new("imported-optional");
    project.write("custom.ag", "struct Optional { i64 value; }\n");
    project.write(
        "main.ag",
        "import custom;\n\
         enum Slot { Full(Optional); Empty; }\n\
         i64 get(Optional o) { return o.value; }\n\
         i32 main() {\n    \
         Optional o = { .value = 3 };\n    \
         Slot slot = Slot.Full(o);\n    \
         return match slot { Full(held) : i32.low_bits(get(held)), Empty : 1, };\n}\n",
    );
    for cache in [&["--cache-dir", "cache"][..], &["--no-cache"]] {
        let (build, program) = project.link(&[&["--no-progress"], cache].concat(), "program");
        assert_success(&build, &format!("{cache:?}"));
        assert_exit(&program, 3, &format!("{cache:?}"));
    }
}

#[test]
fn imported_trait_bounds_resolve_from_the_module_artifact() {
    // A cached build compiles `helper` as its own unit, so `main` sees its
    // traits only through the module artifact. `own_params` is checked but
    // never instantiated: instantiating it hits #198.
    let project = Project::new("trait-bounds");
    project.write(
        "helper.ag",
        "trait Parent<Y> { Y get(&self); }\n\
         trait Child<X> = Parent<X> { i64 cid(&self); }\n\
         trait Items { type Item; Item next_item(&self); }\n\
         trait Wrap<X> = Items<Item = X> { i64 wrap(&self); }\n\
         trait Pair = Child<i64> + Wrap<i64>;\n\
         trait Echo { U echo<U>(&self, U value); }\n",
    );
    project.write(
        "main.ag",
        "import helper;\n\
         struct S { i64 x; }\n\
         impl Parent<i64> for S { i64 get(&self) { return self.x; } }\n\
         impl Child<i64> for S { i64 cid(&self) { return 1; } }\n\
         impl Items for S { type Item = i64; i64 next_item(&self) { return 2; } }\n\
         impl Wrap<i64> for S { i64 wrap(&self) { return 3; } }\n\
         i64 inherited<T{Child<i64>}>(&T v) { return v.get() + v.cid(); }\n\
         i64 bound_item<T{Wrap<i64>}>(&T v) { return v.next_item() + v.wrap(); }\n\
         i64 through_alias<T{Pair}>(&T v) { return v.get() + v.wrap(); }\n\
         i64 own_params<T{Echo}>(&T v) {\n    \
         bool b = v.echo(true);\n    i64 n = v.echo(5);\n    return n;\n}\n\
         i32 main() {\n    S s = { .x = 4 };\n    \
         return i32.low_bits(inherited(&s) + bound_item(&s) + through_alias(&s));\n}\n",
    );
    let build = project.cached(&[]);
    assert!(build.success, "{}", build.stderr);

    // An imported alias is still never implemented directly.
    project.write(
        "main.ag",
        "import helper;\nstruct S { i64 x; }\nimpl Pair for S { }\ni32 main() { return 0; }\n",
    );
    let build = project.cached(&[]);
    assert!(!build.success);
    assert!(
        build.stderr.contains("`Pair` is a trait alias and cannot be implemented directly"),
        "{}",
        build.stderr
    );
}

#[test]
fn imported_const_generic_values_specialize_from_the_module_artifact() {
    // `left` and `right` each compile their own copy of `Buf<i64, 3>`, and
    // `main` never spells the type: it only has their signatures and fields.
    let project = Project::new("const-values");
    project.write(
        "base.ag",
        "import std.mem.alloc;\n\
         struct Buf<T, const i64 N> { T* data; }\n\
         impl<T{Copy}, const i64 N> Buf<T, N> {\n    \
         Buf<T, N> filled(T v) {\n        \
         Buf<T, N> b;\n        b.data = alloc_n<T>(N);\n        \
         for (i64 i = 0; i < N; i += 1) { b.data[i] = v; }\n        return b;\n    }\n    \
         T last(&self) { return self.data[N - 1]; }\n    \
         T last(&self, T extra) { return self.data[N - 1] + extra; }\n}\n\
         impl<T{Copy}, const i64 N> Drop for Buf<T, N> {\n    \
         void drop(*self) { @println(\"drop {}\", self.data[0]); free(Ptr<void>(self.data)); }\n}\n",
    );
    project.write(
        "left.ag",
        "import base;\n\
         struct Net { Buf<i64, 3> weights; }\n\
         impl Net { Buf<i64, 3> forward(&self, i64 x) {\n    \
         return Buf<i64, 3>.filled(self.weights.last() * x);\n} }\n\
         Net net() { Net n; n.weights = Buf<i64, 3>.filled(2); return n; }\n",
    );
    project.write(
        "right.ag",
        "import base;\n\
         Buf<i64, 3> nines() { return Buf<i64, 3>.filled(9); }\n\
         i64 last_of(&Buf<i64, 3> b) { return b.last(); }\n",
    );
    let library = "import base;\nimport left;\nimport right;\n\
                   i64 size<T, const i64 N>(&Buf<T, N> _b) { return N; }\n";
    let program = format!(
        "{library}i32 main() {{\n    \
         let n = net();\n    let out = n.forward(5);\n    let r = nines();\n    \
         @println(\"{{}} {{}} {{}}\", size(&n.weights), size(&out), size(&r));\n    \
         @println(\"{{}} {{}} {{}}\", n.weights.last(), out.last(1), last_of(&r));\n    \
         return 0;\n}}\n"
    );
    for cache in [&["--cache-dir", "cache"][..], &["--no-cache"]] {
        project.write("main.ag", &program);
        let mut command = agc(&project, &["run", "main.ag", "--no-progress"]);
        let run = command.args(cache).arg("-I").arg(checkout()).output().unwrap();
        let stdout = text(&run.stdout);
        assert_success(&run, &format!("{cache:?}"));
        assert_eq!(
            stdout.lines().collect::<Vec<_>>(),
            ["3 3 3", "2 11 9", "drop 9", "drop 10", "drop 2"],
            "{cache:?}: {}",
            text(&run.stderr)
        );

        project
            .write("main.ag", &format!("{library}i32 main() {{ i32 n = nines(); return n; }}\n"));
        let rejected = project.compile(&project.compiler, cache, &[]);
        assert!(!rejected.success);
        assert!(rejected.stderr.contains("found Buf<i64, 3>"), "{cache:?}: {}", rejected.stderr);
    }
}

#[test]
fn changed_flags_and_target_invalidate() {
    let project = Project::new("flags");
    project.warm(&[]);
    project.assert_rebuilt_like_fresh(&["-O2"]);
    project.assert_rebuilt_like_fresh(&["--cfg", "manifest_probe"]);
    project.assert_rebuilt_like_fresh(&["--target", "aarch64-unknown-linux-gnu"]);
    // The first configuration is still cached under its own key.
    assert!(project.cached(&[]).reused());
}

#[test]
fn new_compiler_build_invalidates() {
    let project = Project::new("compiler");
    let compiler = project.path("bin/agc");
    std::fs::create_dir_all(compiler.parent().unwrap()).unwrap();
    std::fs::copy(&project.compiler, &compiler).unwrap();
    let first = project.cached_with(&compiler, &[]);
    assert!(first.success, "{}", first.stderr);
    assert!(project.cached_with(&compiler, &[]).reused());
    let objects_before = std::fs::read_dir(project.path("cache/obj")).unwrap().count();

    // A rebuilt binary at the same path gets a new modification time.
    let later = std::time::SystemTime::now() + std::time::Duration::from_secs(5);
    std::fs::File::options().write(true).open(&compiler).unwrap().set_modified(later).unwrap();
    let rebuilt = project.cached_with(&compiler, &[]);
    assert!(rebuilt.success, "{}", rebuilt.stderr);
    assert!(!rebuilt.reused(), "manifest of another compiler build reused");
    // Module and root objects are keyed by the binary too, so none is reused.
    let objects_after = std::fs::read_dir(project.path("cache/obj")).unwrap().count();
    assert_eq!(objects_after, 2 * objects_before);
    assert!(rebuilt.object == first.object, "rebuilt object differs");
}

fn copy_dir(from: &Path, to: &Path) {
    std::fs::create_dir_all(to).unwrap();
    for entry in std::fs::read_dir(from).unwrap() {
        let entry = entry.unwrap();
        let target = to.join(entry.file_name());
        if entry.file_type().unwrap().is_dir() {
            copy_dir(&entry.path(), &target);
        } else {
            std::fs::copy(entry.path(), target).unwrap();
        }
    }
}

/// An importer of a compiled module sees no bodies, so the module says which of
/// its functions leave one argument's view in another place.
#[test]
fn a_cached_function_keeps_the_borrow_that_it_stores() {
    let p = Project::new("view-flows");
    p.write(
        "helper.ag",
        "struct Pair { &i64 a; &i64 b; i64 uses; }\n\
         impl Pair {\n\
             void link(&mut self) { self.a = self.b; }\n\
             void use(&mut self) { self.uses += 1; }\n\
         }\n\
         void link_pair(&mut Pair p) { p.link(); }\n\
         void use_pair(&mut Pair p) { p.use(); }\n",
    );
    let main = |call: &str| {
        format!(
            "import helper;\n\n\
             i32 main() {{\n\
                 i64 n = 1;\n\
                 Pair p = {{ .a = &n, .b = &n, .uses = 0 }};\n\
                 {{ i64 m = 2; p.b = &m; {call}; p.b = &n; }}\n\
                 return i32.low_bits(*p.a) - 1;\n\
             }}\n"
        )
    };
    for mode in [&["--cache-dir", "cache"][..], &["--no-cache"]] {
        for call in ["p.link()", "link_pair(&mut p)"] {
            p.write("main.ag", &main(call));
            let (build, _) = p.link(mode, "stores");
            let errors = text(&build.stderr);
            assert!(!build.status.success(), "{mode:?} {call} builds");
            assert!(
                errors.contains("reference to a block-local value escapes its scope"),
                "{mode:?} {call}: {errors}"
            );
        }
        for call in ["p.use()", "use_pair(&mut p)"] {
            p.write("main.ag", &main(call));
            let (build, bin) = p.link(mode, "uses");
            assert_success(&build, call);
            assert_exit(&bin, 0, call);
        }
    }
}

#[test]
fn templates_use_macros_of_a_module_that_the_importer_does_not_name() {
    let project = Project::new("third-module-macros");
    project.write(
        "base.ag",
        "i64 tag<T>(T _value) { return 1; }\nmacro twice(x) { return x + x; }\n\
         macro tagged(x) { return @twice(x) + tag(x); }\n",
    );
    project.write(
        "mid.ag",
        "import base;\ni64 score<T>(T _kind, i64 value) { return @tagged(value); }\n\
         trait Tell { i64 tell(&self); i64 told(&self) { return @twice(self.tell()); } }\n\
         struct Q<T> { T a; }\nimpl<T> Tell for Q<T> { i64 tell(&self) { return 3; } }\n",
    );
    project.write(
        "main.ag",
        "import mid;\ni32 main() { Q<bool> q = { .a = true }; return i32.low_bits(score(true, 4) * 10 + q.told()); }\n",
    );
    for cache in [&["--cache-dir", "cache"][..], &["--cache-dir", "cache"], &["--no-cache"]] {
        let (build, program) = project.link(cache, "program");
        assert_success(&build, &format!("{cache:?}"));
        assert_exit(&program, 96, &format!("{cache:?}"));
    }
}

#[test]
fn an_imported_enum_prints_its_display_tags() {
    let project = Project::new("imported-display-tags");
    project.write(
        "failure.ag",
        r#"enum Failure { At(i64) "display:bad byte at {}"; TooLong; }
enum Slot<T> { Full(T) "display:slot holds {}"; Free; }
enum block<T, const i64 N> { empty; first(T) "display:first {}"; }
Failure late() { return Failure.At(17); }
"#,
    );
    project.write(
        "main.ag",
        r#"import failure;
import std.display;
String show<T{Display}>(T value) { return @format("[{}]", value); }
i32 main() {
    Slot<i64> full = Slot<i64>.Full(8);
    String text = @format("{}, {}, {}, {}", late(), Failure.TooLong, full, show(Failure.At(9)));
    if (!text.equals("bad byte at 17, TooLong, slot holds 8, [bad byte at 9]")) { return 1; }
    block<i64, 4> first = block<i64, 4>.first(8);
    block<i64, 4> empty = block<i64, 4>.empty;
    String lower = @format("{}, {}", first, empty);
    if (!lower.equals("first 8, empty")) { return 2; }
    return 0;
}
"#,
    );
    for cache in [&["--cache-dir", "cache"][..], &["--cache-dir", "cache"], &["--no-cache"]] {
        let (build, program) = project.link(&[&["--no-progress"], cache].concat(), "program");
        assert_success(&build, &format!("{cache:?}"));
        assert_exit(&program, 0, &format!("{cache:?}"));
    }
}

/// The module and its importer each lay out the struct, so a value that one
/// makes and the other reads shows whether the two layouts agree.
#[test]
fn an_imported_struct_keeps_its_alignment() {
    let project = Project::new("struct-align");
    project.write(
        "shapes.ag",
        "struct Point { i32 x; i32 y; }\n\
         #[align(16)]\nstruct Aligned { u8 a; Point b; }\n\
         #[align(32)]\nstruct Cell<T> { T held; }\n\
         struct Outer { u8 tag; Aligned inner; Cell<u8> cell; u8 end; }\n\
         enum Shape { Dot; At(u8, Aligned); }\n\
         Aligned shared[2] = { { .a = 1, .b = { .x = 2, .y = 3 } }, { .a = 4, .b = { .x = 5, .y = 6 } } };\n\
         Outer make(i32 n) {\n    \
         return { .tag = 1, .inner = { .a = 2, .b = { .x = n, .y = 4 } }, .cell = { .held = 5 }, .end = 6 };\n}\n\
         i64 end_of(Outer outer) { return i64(outer.end) + i64(outer.cell.held) + i64(outer.inner.b.x); }\n\
         Shape shape(i32 n) { return Shape.At(7, make(n).inner); }\n\
         i64 sizes() { return @size(Aligned) * 1000 + @size(Outer) + @align(Outer) + @size(Shape); }\n",
    );
    project.write(
        "main.ag",
        "import shapes;\n\
         i64 size_of<T>() { return @size(T); }\n\
         i64 align_of<T>() { return @align(T); }\n\
         i32 main() {\n    \
         u8 before = 1;\n    Outer outer = make(9);\n    u8 between = 2;\n    Aligned local = shared[1];\n    \
         i64 base = i64(&outer);\n    \
         @println(\"{} {} {} {}\", @size(Aligned), @align(Aligned), size_of<Cell<u8>>(), align_of<Cell<u8>>());\n    \
         @println(\"{} {}\", @size(Outer), @align(Outer));\n    \
         @println(\"{}\", sizes() == @size(Aligned) * 1000 + @size(Outer) + @align(Outer) + @size(Shape));\n    \
         @println(\"{} {} {}\", i64(&outer.inner) - base, i64(&outer.cell) - base, i64(&outer.end) - base);\n    \
         @println(\"{} {} {}\", base % 32, i64(&local) % 16, i64(&shared[1]) % 16);\n    \
         @println(\"{} {} {}\", outer.inner.b.x, end_of(outer), local.b.y);\n    \
         match (shape(8)) { Dot : @println(\"dot\"), At(n, inner) : @println(\"{} {}\", n, inner.b.x), }\n    \
         return i32(before + between) - 3;\n}\n",
    );
    for args in [&["--cache-dir", "cache"][..], &["--cache-dir", "cache", "-O2"], &["--no-cache"]] {
        // The second build reads the published interface.
        for _ in 0..2 {
            let (build, bin) = project.link(args, "main");
            assert_success(&build, &format!("{args:?}"));
            let run = Command::new(&bin).output().unwrap();
            assert_success(&run, &format!("{args:?}"));
            assert_eq!(
                text(&run.stdout).lines().collect::<Vec<_>>(),
                ["16 16 32 32", "96 32", "true", "16 32 64", "0 0 0", "9 20 6", "7 8"],
                "{args:?}"
            );
        }
    }
}

#[test]
fn imported_domain_casts_match_source_and_binary_modules() {
    let project = Project::new("imported-domain-casts");
    project.write(
        "helper.ag",
        r#"enum Tone { Low = 1; High = 2; }
struct Glyph { u8 byte; }
impl Glyph {
    cast char(Glyph self) { return self.byte; }
    cast Tone(Glyph self) { return self.byte > 65 ? Tone.High : Tone.Low; }
}
"#,
    );
    project.write(
        "main.ag",
        r#"import helper;
i32 main() {
    Glyph g = { .byte = 66 };
    char ch = char(g);
    Tone tone = Tone(g);
    if (ch != 'B' || tone != Tone.High) { return 1; }
    return 0;
}
"#,
    );
    // Run twice with the cache so the second build imports helper from its binary `.agm`.
    for _ in 0..2 {
        let (build, program) = project.link(&["--no-progress", "--cache-dir", "cache"], "ok");
        assert_success(&build, "imported user cast to char/enum");
        assert_exit(&program, 0, "imported user cast to char/enum");
    }
}

#[test]
fn imported_trait_bound_and_qualified_calls_disambiguate() {
    let project = Project::new("imported-trait-disambig");
    project.write(
        "helper.ag",
        r#"trait Named { i64 name(&self); }
trait Other { i64 name(&self); }
trait Convert<R> { R convert(&self); }
struct S { i64 n; }
impl S { i64 name(&self) { return 10 + self.n; } }
impl Named for S { i64 name(&self) { return 20 + self.n; } }
impl Other for S { i64 name(&self) { return 30 + self.n; } }
impl Convert<i64> for S { i64 convert(&self) { return self.n * 2; } }
impl Convert<f64> for S { f64 convert(&self) { return f64(self.n) + 0.5; } }
"#,
    );
    project.write(
        "main.ag",
        r#"import helper;
i64 via_named<T{Named}>(&T x) { return x.name(); }
i64 via_other<T{Other}>(&T x) { return x.name(); }
i64 pick_both<T{Named, Other}>(&T x) { return Named.name(x) * 100 + Other.name(x); }
i32 main() {
    S s = { .n = 4 };
    if (via_named(&s) != 24 || via_other(&s) != 34) { return 1; }
    if (Named.name(&s) != 24 || Other.name(&s) != 34) { return 2; }
    if (pick_both(&s) != 2434) { return 3; }
    if (Convert<i64>.convert(&s) != 8 || Convert<f64>.convert(&s) != 4.5) { return 4; }
    return 0;
}
"#,
    );
    // Run twice with the cache so the second build links against the binary `.agm`.
    for args in [
        &["--no-progress", "--cache-dir", "cache"][..],
        &["--no-progress", "--cache-dir", "cache"],
        &["--no-progress", "--no-cache"],
    ] {
        let (build, program) = project.link(args, "program");
        assert_success(&build, &format!("{args:?}"));
        assert_exit(&program, 0, &format!("{args:?}"));
    }
}

#[test]
fn codegen_audits_run_even_on_a_warm_build() {
    let project = Project::new("audit-gates");
    project.write(
        "main.ag",
        "
import std.mem.drop;
enum Shape { Round(f64); Flat; }
struct Plain { u8 tag; Shape shape; u8 end; }
void cleanup<T>(T* _item) {}
struct Holder<T> { T item; }
impl<T> Holder<T> {
    void release(*self) { cleanup<T>(&self.item); }
}
impl<T> Drop for Holder<T> {
    void drop(*self) { self.release(); }
}
i32 main() {
    Plain p = { .tag = 1, .shape = Shape.Flat, .end = 5 };
    Holder<i32> first = { .item = 1 };
    Holder<i32> second = { .item = 2 };
    return first.item + second.item + i32(p.end);
}
",
    );
    project.warm(&[]);
    let run = |key: &str, mode: &str| {
        let mut command = agc(
            &project,
            &[
                "build",
                "main.ag",
                "-c",
                "-o",
                "out.o",
                "--no-progress",
                "--cache-dir",
                "cache",
                "-I",
            ],
        );
        command.arg(checkout()).env(key, mode).output().unwrap()
    };
    let layout = run("SILVER_LAYOUT_AUDIT", "warn");
    assert_success(&layout, "layout warning");
    let report = text(&layout.stderr);
    // TypeContext currently registers only the backing integer of a payload enum.
    for difference in [
        "Shape size: semantic=1, LLVM=16",
        "Shape alignment: semantic=1, LLVM=8",
        "Plain end offset: semantic=2, LLVM=24",
    ] {
        assert!(report.contains(difference), "{report}");
    }
    let late = run("SILVER_LATE_AUDIT", "count");
    assert_success(&late, "count instances");
    let report = text(&late.stderr);
    let instance = format!("Holder__i32_{}__drop", agc::mangling::signature_hash("i32"));
    assert_eq!(report.matches(&format!("Drop {instance}")).count(), 1, "{report}");
    assert!(report.contains("late audit: 1 instance (methods=0, free=0, Drop=1)"), "{report}");
    for (key, detail) in
        [("SILVER_LAYOUT_AUDIT", "Plain end offset"), ("SILVER_LATE_AUDIT", instance.as_str())]
    {
        let output = run(key, "error");
        assert!(!output.status.success() && text(&output.stderr).contains(detail), "{output:?}");
    }
    let normal = project.cached(&[]);
    assert!(normal.reused() && !normal.stderr.contains("audit:"), "{}", normal.stderr);
}
