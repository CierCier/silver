//! What the compiler tells a debugger.

use std::path::Path;
use std::process::Command;

const PROGRAM: &str = "\
enum Level { Low = -3; High = 3; }
enum Shape { Round(f64); Flat; }
#[packed]
struct Header { u8 tag; Level in_header; i64 id; }
struct Plain { u8 tag; Shape shape; Level in_plain; u8 end; }
i64 f(Header h, Plain p) { return h.id + i64(p.end); }
i32 main() {
    Header h = { .tag = 7, .in_header = Level.Low, .id = 99 };
    Plain p = { .tag = 1, .shape = Shape.Flat, .in_plain = Level.High, .end = 5 };
    return f(h, p) == 104 ? 0 : 1;
}
";

/// A field is where the program stores it, in a packed struct and after a field
/// that debug info has no type for.
#[test]
fn struct_fields_have_their_offsets() {
    let root = std::env::temp_dir().join(format!("agc-debug-info-{}", std::process::id()));
    std::fs::create_dir_all(&root).unwrap();
    std::fs::write(root.join("main.ag"), PROGRAM).unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_agc"))
        .current_dir(&root)
        .args(["-g", "--emit-llvm", "-o", "main.ll", "main.ag", "-I"])
        .arg(Path::new(env!("CARGO_MANIFEST_DIR")).join("../../.."))
        .output()
        .unwrap();
    assert!(output.status.success(), "{}", String::from_utf8_lossy(&output.stderr));
    let ir = std::fs::read_to_string(root.join("main.ll")).unwrap();
    std::fs::remove_dir_all(&root).unwrap();

    // The payload of `Shape` starts at 8 and it takes 16 bytes.
    for (field, byte) in [("in_header", 1), ("id", 2), ("in_plain", 24), ("end", 25)] {
        let member = ir
            .lines()
            .find(|line| {
                line.contains("DW_TAG_member") && line.contains(&format!("name: \"{field}\""))
            })
            .unwrap_or_else(|| panic!("no debug info for `{field}`"));
        let offset = member.split("offset: ").nth(1).and_then(|rest| rest.split([',', ')']).next());
        assert_eq!(offset, Some((byte * 8).to_string().as_str()), "{member}");
    }
}
