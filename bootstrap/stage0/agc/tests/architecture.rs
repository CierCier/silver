//! Each exception identifies a particular existing use. Deleting a use
//! requires deleting its exception too. Scan new Rust modules automatically.

use std::fs;
use std::path::Path;

fn sources(path: &Path, visit: &mut dyn FnMut(&str, &str)) {
    if path.is_dir() {
        for entry in fs::read_dir(path).unwrap() {
            sources(&entry.unwrap().path(), visit);
        }
    } else if path.extension().is_some_and(|ext| ext == "rs") && !path.ends_with("tests.rs") {
        let src = fs::read_to_string(path).unwrap();
        let relative = path.strip_prefix("src").unwrap().to_str().unwrap().replace('\\', "/");
        visit(&relative, &src);
    }
}

/// Drop test-only items (including inline modules), keeping later production
/// items in the same file. Use rustfmt's indentation for the closing brace.
fn production(src: &str) -> impl Iterator<Item = &str> {
    let mut test_indent = None;
    src.lines().filter_map(move |line| {
        let code = line.trim_start();
        let indent = line.len() - code.len();
        if code == "#[cfg(test)]" {
            test_indent = Some(indent);
        }
        if let Some(level) = test_indent {
            if indent == level && (code == "}" || code.ends_with(';')) {
                test_indent = None;
            }
            return None;
        }
        let code = code.split_once("//").map_or(code, |(code, _)| code).trim();
        (!code.is_empty()).then_some(code)
    })
}

fn frontend(visit: &mut dyn FnMut(&str, &str)) {
    for path in
        ["lexer.rs", "parser", "frontend.rs", "module_loader.rs", "module_artifact.rs", "semantic"]
    {
        sources(&Path::new("src").join(path), visit);
    }
}

fn mask_vfs_calls(line: &str) -> String {
    let bytes = line.as_bytes();
    let mut out = String::with_capacity(line.len());
    let mut i = 0;
    while i < bytes.len() {
        let at_word_start =
            i == 0 || (!bytes[i - 1].is_ascii_alphanumeric() && bytes[i - 1] != b'_');
        if at_word_start && let Some(rest) = line[i..].strip_prefix("vfs.") {
            let method =
                ["is_file(", "is_dir(", "exists("].into_iter().find(|m| rest.starts_with(m));
            if let Some(method) = method {
                out.push_str("vfs_checked(");
                i += "vfs.".len() + method.len();
                continue;
            }
        }
        let ch = line[i..].chars().next().unwrap();
        out.push(ch);
        i += ch.len_utf8();
    }
    out
}

fn check_uses(files: impl FnOnce(&mut dyn FnMut(&str, &str)), patterns: &[&str], allowed: &[&str]) {
    let mut found = Vec::new();
    files(&mut |path, src| {
        let mut function = "";
        for line in production(src) {
            if let Some((_, signature)) = line.split_once("fn ") {
                function = signature.split(['(', '<', ' ']).next().unwrap();
            }
            let masked = mask_vfs_calls(line);
            let compact: String = masked.split_whitespace().collect();
            for pattern in patterns {
                for (index, _) in compact.match_indices(pattern) {
                    // Include the exact callee so replacing one forbidden call
                    // with another in the same function cannot spend its exception.
                    let suffix = compact[index + pattern.len()..]
                        .split(|c: char| !c.is_alphanumeric() && c != '_' && c != ':')
                        .next()
                        .unwrap();
                    found.push(format!("{path} {function} {pattern}{suffix}"));
                }
            }
        }
    });
    found.sort();
    let mut expected = allowed.to_vec();
    expected.sort();
    assert_eq!(found, expected, "remove stale exceptions and keep new uses out");
}

fn fs_import_violations(src: &str) -> Vec<String> {
    let mut violations = Vec::new();
    let mut current: Option<String> = None;
    for line in production(src) {
        let trimmed = line.trim();
        let starts_use = trimmed.starts_with("use ")
            || trimmed.starts_with("pub use ")
            || trimmed.starts_with("pub(crate) use ")
            || trimmed.starts_with("pub(super) use ");
        if let Some(stmt) = current.as_mut() {
            stmt.push(' ');
            stmt.push_str(trimmed);
        } else if starts_use {
            current = Some(trimmed.to_string());
        } else {
            continue;
        }
        if current.as_ref().is_some_and(|stmt| stmt.contains(';')) {
            let stmt = current.take().unwrap();
            let compact: String = stmt.split_whitespace().collect();
            let has_std_fs = compact.contains("std::fs")
                || (compact.contains("std::{") && {
                    let after_brace = compact.split_once("std::{").map_or("", |(_, rest)| rest);
                    after_brace.split([',', '{', '}', ';']).any(|seg| {
                        seg == "fs" || seg.starts_with("fs::") || seg.starts_with("fsas")
                    })
                });
            if has_std_fs {
                violations.push(stmt);
            }
        }
    }
    violations
}

#[test]
fn frontend_reads_go_through_build_record() {
    check_uses(
        frontend,
        &["std::fs", "std::{fs", ".is_file", ".exists", ".is_dir", ".canonicalize", ".metadata"],
        &[
            "module_loader.rs canonical_or_self std::fs::canonicalize",
            "module_loader.rs ensure_submodule_built std::fs::metadata",
            "module_loader.rs ensure_submodule_built .is_file",
            "module_loader.rs find_agsm_binary .is_file",
            "module_loader.rs add_sysroot_candidates .is_dir",
            "module_loader.rs add_sysroot_candidates .is_dir",
            "parser/import_hook.rs mark_file_seen std::fs::canonicalize",
        ],
    );
    let mut bad_imports = Vec::new();
    frontend(&mut |path, src| {
        for stmt in fs_import_violations(src) {
            bad_imports.push(format!("{path}: {stmt}"));
        }
    });
    assert!(
        bad_imports.is_empty(),
        "frontend modules must not import std::fs:\n{}",
        bad_imports.join("\n")
    );
}

#[test]
fn fs_guard_detects_multiline_and_single_line_imports() {
    let single = "use std::fs;\nfn f() {}\n";
    let multiline = "use std::{\n    fs,\n    path::Path,\n};\nfn f() {}\n";
    let nested = "use std::{\n    path::Path,\n    fs::read_to_string,\n};\nfn f() {}\n";
    let clean = "use std::{\n    path::Path,\n    collections::VecDeque,\n};\nfn f() {}\n";
    assert_eq!(fs_import_violations(single).len(), 1);
    assert_eq!(fs_import_violations(multiline).len(), 1);
    assert_eq!(fs_import_violations(nested).len(), 1);
    assert!(fs_import_violations(clean).is_empty());
}

#[test]
fn no_new_overload_resolution_in_codegen() {
    check_uses(
        |visit| sources(Path::new("src/codegen/llvm_ir"), visit),
        &["overload_rank", "select_method_overload"],
        &[
            "codegen/llvm_ir/call.rs overload_rank overload_rank",
            "codegen/llvm_ir/call.rs resolve_free_function_symbol overload_rank",
            "codegen/llvm_ir/call.rs select_method_overload select_method_overload",
            "codegen/llvm_ir/call.rs select_method_overload select_method_overload_among",
            "codegen/llvm_ir/call.rs select_method_overload_among select_method_overload_among",
            "codegen/llvm_ir/call.rs select_method_overload_among overload_rank",
            "codegen/llvm_ir/call.rs called_method select_method_overload",
            "codegen/llvm_ir/symbols.rs method_call_return_type select_method_overload_among",
        ],
    );
}

#[test]
fn frontend_diagnostics_come_from_the_catalog() {
    let mut violations = Vec::new();
    frontend(&mut |path, src| {
        if path.starts_with("semantic/") && path != "semantic/analyzer.rs" || path == "frontend.rs"
        {
            return;
        }
        for line in production(src) {
            // Prose anywhere catches local variables and multiline arguments.
            // The exceptions are profiler labels, signatures and debug output.
            let line = line.replace("'\"'", "").replace("\\\"", "");
            for literal in line.split('"').skip(1).step_by(2) {
                if literal.split_whitespace().count() < 2 {
                    continue;
                }
                let allowed = match path {
                    "lexer.rs" => {
                        matches!(literal, "{}..{} @{}:{}" | " file {}" | " expansion {}")
                    }
                    "module_artifact.rs" => {
                        matches!(
                            literal,
                            "fn({}) -> {}"
                                | "type {ty}"
                                | "enum[{} variants]"
                                | "trait[{} items]"
                                | "codegen context threading; a config struct would hide more than it clarifies"
                                | "an import calls `set_active_cfg` before it reads templates"
                        )
                    }
                    "parser/import_hook.rs" => matches!(
                        literal,
                        "import {module_path} (already imported)"
                            | "import {module_path} (cache hit: {})"
                            | "import {} (already imported)"
                            | "import {}"
                            | "read {label}"
                            | "parse {label}"
                    ),
                    _ => false,
                };
                if !allowed && !line.contains("unreachable!(") {
                    violations.push(format!("{path}: {line}"));
                }
            }
        }
        let compact = production(src).flat_map(str::split_whitespace).collect::<String>();
        for sink in [
            ".error(",
            ".error_at(",
            ".string_error(",
            ".ident(",
            ".require_ty(",
            ".bracket(",
            ".expect(&Token::",
            "Diagnostic::error(",
            "Diagnostic::warning(",
            "import_error(",
            "Diagnostic::unlocated(",
            "eprintln!(",
            "message=",
            "message:Some(",
            "emit_diagnostic(",
            "message:",
            "Err(",
        ] {
            for (index, _) in compact.match_indices(sink) {
                let rest = &compact[index + sink.len()..];
                let message = if matches!(
                    sink,
                    ".error_at("
                        | ".string_error("
                        | ".bracket("
                        | ".expect(&Token::"
                        | "Diagnostic::error("
                        | "Diagnostic::warning("
                        | "import_error("
                ) {
                    rest.split_once(',').map_or("", |(_, message)| message)
                } else {
                    rest
                };
                if message.starts_with('"')
                    || message.starts_with("r#\"")
                    || message.starts_with("r\"")
                    || message.starts_with("format!(\"")
                {
                    violations.push(format!(
                        "{path}: {sink}{}",
                        message.chars().take(48).collect::<String>()
                    ));
                }
            }
        }
    });
    assert!(violations.is_empty(), "use diagnostics::messages:\n{}", violations.join("\n"));
}
