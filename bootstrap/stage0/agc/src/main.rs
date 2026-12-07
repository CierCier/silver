//! Silver compiler driver binary: argument normalization and entry point.
//!
//! The CLI definition ([`agc::driver::Cli`]) and the compile pipeline live in
//! the `agc` library; this binary only adjusts argv for clap compatibility
//! and hands off to `agc::driver::run`.

use std::{env, ffi::OsString};

use agc::driver::{parse_cli, run};

// The frontend clones and drops AST nodes at a high rate; glibc malloc spent
// about a third of an -O0 build in malloc/free/consolidate.
#[global_allocator]
static GLOBAL: mimalloc::MiMalloc = mimalloc::MiMalloc;

fn normalize_argv_for_clap(argv: Vec<OsString>) -> Vec<OsString> {
    if argv.len() < 2 {
        return argv;
    }

    let mut out: Vec<OsString> = Vec::new();
    out.push(argv[0].clone());

    let command_index = find_command_index(&argv);
    let mut i = 1;
    let mut is_run = false;

    // Check if a command appears after leading options. The command is
    // rewritten into the hidden flag consumed by the existing Cli parser.
    if let Some(command_index) = command_index {
        // Normalize leading option names only; copy their values verbatim so
        // `--run-arg -fsanitize=x run ...` forwards `-fsanitize=x` unchanged.
        // The value-skipping rule matches `find_command_index`.
        let mut j = 1;
        while j < command_index {
            let leading = argv[j].to_str().unwrap_or("");
            push_normalized_option(&mut out, &argv[j]);
            let takes_value = command_scan_option_requires_value(leading)
                || (command_scan_option_has_optional_value(leading)
                    && command_scan_optional_value_is_present(&argv, j));
            if takes_value && j + 1 < command_index {
                out.push(argv[j + 1].clone());
                j += 2;
            } else {
                j += 1;
            }
        }
        let cmd = argv[command_index].to_str().unwrap_or("");
        if cmd == "init" {
            i = command_index + 1;
            out.push(OsString::from("--init"));
        } else if cmd == "run" || cmd == "r" {
            is_run = true;
            out.push(OsString::from("--run"));
            i = command_index + 1;
        } else if cmd == "check" || cmd == "c" {
            out.push(OsString::from("--check"));
            i = command_index + 1;
        } else if cmd == "clean" {
            out.push(OsString::from("--clean"));
            i = command_index + 1;
        } else if cmd == "cache" {
            i = command_index + 1;
            let sub = if i < argv.len() {
                argv[i].to_str().unwrap_or("")
            } else {
                "info"
            };
            if sub == "clean" {
                out.push(OsString::from("--clean"));
                i += 1;
            } else if sub == "prune" {
                out.push(OsString::from("--cache-prune"));
                i += 1;
                if i < argv.len() {
                    let next = argv[i].to_str().unwrap_or("");
                    if !next.starts_with('-') {
                        out.push(argv[i].clone());
                        i += 1;
                    }
                }
            } else {
                out.push(OsString::from("--cache-info"));
                if sub == "info" || sub == "stats" {
                    i += 1;
                }
            }
        } else if cmd == "test" || cmd == "t" {
            out.push(OsString::from("--test"));
            i = command_index + 1;
        } else if cmd == "build" || cmd == "b" {
            i = command_index + 1;
        }
    }

    let mut seen_input_file = false;
    let mut in_trailing_args = false;
    let mut pending_option_value = false;

    while i < argv.len() {
        let arg = &argv[i];
        let arg_str = arg.to_str().unwrap_or("");

        if is_run && arg_str == "--" {
            in_trailing_args = true;
            i += 1;
            continue;
        }

        if in_trailing_args {
            out.push(OsString::from("--run-arg"));
            out.push(arg.clone());
            i += 1;
            continue;
        }

        if pending_option_value {
            out.push(arg.clone());
            pending_option_value = false;
            i += 1;
            continue;
        }

        if arg_str == "-###" || arg_str == "--###" {
            out.push(OsString::from("--dry-run"));
        } else if arg_str == "-g0" {
            // clap shorts are single characters; expose clang-style -g0.
            out.push(OsString::from("--g0"));
        } else if arg_str == "-nc" {
            out.push(OsString::from("--no-cache"));
        } else if let Some(val) = arg_str.strip_prefix("-fsanitize=") {
            out.push(OsString::from(format!("--sanitize={val}")));
        } else if let Some(val) = arg_str.strip_prefix("-fno-sanitize=") {
            out.push(OsString::from(format!("--no-sanitize={val}")));
        } else if arg_str == "-fsanitize" {
            out.push(OsString::from("--sanitize"));
            pending_option_value = true;
        } else if arg_str == "-fno-sanitize" {
            out.push(OsString::from("--no-sanitize"));
            pending_option_value = true;
        } else if is_run && run_option_requires_value(arg_str) {
            out.push(arg.clone());
            pending_option_value = true;
        } else if is_run && run_option_has_optional_value(arg_str) {
            out.push(arg.clone());
            pending_option_value = argv
                .get(i + 1)
                .and_then(|value| value.to_str())
                .is_some_and(|value| !value.starts_with('-'));
        } else if is_run && !arg_str.starts_with('-') {
            if !seen_input_file {
                seen_input_file = true;
                out.push(arg.clone());
            } else {
                // Trailing positional argument in run mode: forward as run-arg
                out.push(OsString::from("--run-arg"));
                out.push(arg.clone());
            }
        } else {
            out.push(arg.clone());
        }
        i += 1;
    }

    out
}

fn find_command_index(argv: &[OsString]) -> Option<usize> {
    let mut i = 1;
    while i < argv.len() {
        let arg = argv[i].to_str().unwrap_or("");
        if arg == "--" {
            return None;
        }
        if arg.starts_with('-') {
            if command_scan_option_requires_value(arg) {
                i = i.saturating_add(2);
            } else if command_scan_option_has_optional_value(arg)
                && command_scan_optional_value_is_present(argv, i)
            {
                i = i.saturating_add(2);
            } else {
                i += 1;
            }
            continue;
        }
        return is_command_name(arg).then_some(i);
    }
    None
}

fn is_command_name(arg: &str) -> bool {
    matches!(
        arg,
        "init" | "build" | "b" | "run" | "r" | "check" | "c" | "clean" | "test" | "t" | "cache"
    )
}

fn command_scan_option_requires_value(arg: &str) -> bool {
    matches!(
        arg,
        "-o"
            | "--output"
            | "-I"
            | "--root"
            | "--name"
            | "-D"
            | "-L"
            | "-l"
            | "-W"
            | "--target"
            | "--sysroot"
            | "--cfg"
            | "--sanitize"
            | "-fsanitize"
            | "--no-sanitize"
            | "-fno-sanitize"
            | "--cache-dir"
            | "-j"
            | "--jobs"
            | "--emit"
            | "--run-arg"
    )
}

fn command_scan_option_has_optional_value(arg: &str) -> bool {
    matches!(arg, "-O" | "--bin" | "--lib")
}

fn command_scan_optional_value_is_present(argv: &[OsString], index: usize) -> bool {
    let option = argv[index].to_str().unwrap_or("");
    argv.get(index + 1)
        .and_then(|value| value.to_str())
        .is_some_and(|value| {
            // Command-first forms (`run --bin NAME`) disambiguate command-like target names.
            !value.starts_with('-') && (option != "-O" || !is_command_name(value))
        })
}

fn run_option_requires_value(arg: &str) -> bool {
    matches!(
        arg,
        "-o"
            | "--output"
            | "-I"
            | "--root"
            | "-D"
            | "-L"
            | "-l"
            | "-W"
            | "--target"
            | "--sysroot"
            | "--cfg"
            | "--sanitize"
            | "-fsanitize"
            | "--no-sanitize"
            | "-fno-sanitize"
            | "--cache-dir"
            | "-j"
            | "--jobs"
            | "--emit"
            | "--run-arg"
    )
}

fn run_option_has_optional_value(arg: &str) -> bool {
    matches!(arg, "-O" | "--bin" | "--lib")
}

fn push_normalized_option(out: &mut Vec<OsString>, arg: &OsString) {
    let arg_str = arg.to_str().unwrap_or("");
    if let Some(val) = arg_str.strip_prefix("-fsanitize=") {
        out.push(OsString::from(format!("--sanitize={val}")));
    } else if let Some(val) = arg_str.strip_prefix("-fno-sanitize=") {
        out.push(OsString::from(format!("--no-sanitize={val}")));
    } else if arg_str == "-fsanitize" {
        out.push(OsString::from("--sanitize"));
    } else if arg_str == "-fno-sanitize" {
        out.push(OsString::from("--no-sanitize"));
    } else if arg_str == "-g0" {
        out.push(OsString::from("--g0"));
    } else if arg_str == "-nc" {
        out.push(OsString::from("--no-cache"));
    } else {
        out.push(arg.clone());
    }
}

fn main() {
    let argv = normalize_argv_for_clap(env::args_os().collect());
    let cli = parse_cli(argv);
    run(cli);
}

#[cfg(test)]
mod tests {
    use super::*;

    fn normalized(args: &[&str]) -> Vec<String> {
        normalize_argv_for_clap(args.iter().map(OsString::from).collect())
            .into_iter()
            .map(|arg| arg.into_string().unwrap())
            .collect()
    }

    #[test]
    fn leading_option_values_are_not_rewritten() {
        assert_eq!(
            normalized(&["agc", "--run-arg", "-fsanitize=example", "run", "main.ag"]),
            ["agc", "--run-arg", "-fsanitize=example", "--run", "main.ag"]
        );
        assert_eq!(
            normalized(&["agc", "-fsanitize=address", "run", "main.ag"]),
            ["agc", "--sanitize=address", "--run", "main.ag"]
        );
    }
}
