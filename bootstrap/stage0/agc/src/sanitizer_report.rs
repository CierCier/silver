//! AddressSanitizer and LeakSanitizer reports, read back as findings about
//! Silver source. Shared by `agc run` and the language server.

use std::io::{BufRead, BufReader, IsTerminal, Read, Write};
use std::process::{Command, ExitStatus, Stdio};
use std::sync::mpsc;
use std::time::Duration;

/// Asks for the raw report after the formatted one.
pub const RAW_REPORT_VARIABLE: &str = "SILVER_SANITIZER_RAW";
/// The line between the formatted report and the raw one.
pub const RAW_REPORT_HEADER: &str = "--- Raw Sanitizer Output ---";
/// Tells the runtime's own report hook that the driver formats reports.
const DRIVER_VARIABLE: &str = "SILVER_ASAN_DRIVER";
/// A longer report is passed through as it is.
const MAX_REPORT_BYTES: usize = 1 << 20;
/// How long output is still read after the program exits. A descendant that
/// keeps the pipe open cannot hold up the run.
const DRAIN_TIME: Duration = Duration::from_millis(250);
const BANNER: &str = "================";
const RUNTIME_FILES: [&str; 4] =
    ["std/mem/alloc.ag", "std/mem/memory.ag", "std/rt/sanitizer.ag", "std/sys/entry.ag"];
const MAX_UNDERLINE: usize = 60;

/// A place a report names.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Site {
    pub file: String,
    pub line: usize,
    /// 0 when the report has no column.
    pub column: usize,
    pub function: String,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Finding {
    /// `heap-use-after-free`, or `memory-leak` for LeakSanitizer.
    pub kind: String,
    /// `READ of size 4`.
    pub operation: String,
    pub variable: Option<String>,
    pub site: Option<Site>,
    pub freed: Option<Site>,
    pub allocated: Option<Site>,
}

pub fn has_report(text: &str) -> bool {
    [
        "ERROR: AddressSanitizer:",
        "ERROR: LeakSanitizer:",
        "SUMMARY: AddressSanitizer:",
        "Direct leak of ",
    ]
    .iter()
    .any(|marker| text.contains(marker))
}

fn after<'a>(text: &'a str, marker: &str) -> Option<&'a str> {
    text.split_once(marker).map(|(_, rest)| rest)
}

fn until<'a>(text: &'a str, ends: &[&str]) -> &'a str {
    let end = ends.iter().filter_map(|end| text.find(end)).min().unwrap_or(text.len());
    &text[..end]
}

/// `#1 0x4011f6 in read_at /tmp/a b/uaf.ag:3:12`, or with the path in
/// parentheses. Paths can contain spaces.
fn frame(line: &str) -> Option<Site> {
    let frame = after(line, "#")?;
    let (before, position) = frame.split_once(".ag:")?;
    let (function, path) = match before.split_once(" in ") {
        Some((_, named)) => {
            let (function, path) = named.split_once(' ').unwrap_or(("", named));
            (function, path.trim_start().trim_start_matches('('))
        }
        None => match before.split_once('(') {
            Some((_, path)) => ("", path),
            // The frame's number and address.
            None => ("", before.splitn(3, ' ').nth(2)?.trim_start()),
        },
    };
    let mut numbers = position.split(|c: char| !c.is_ascii_digit() && c != ':').next()?.split(':');
    let mut number = || numbers.next().and_then(|digits| digits.parse().ok());
    let line = number().filter(|line| *line > 0)?;
    (!path.is_empty()).then(|| Site {
        file: format!("{path}.ag"),
        line,
        column: number().unwrap_or(0),
        function: if function == "__silver_main" { "main" } else { function }.to_string(),
    })
}

/// The first frame of `stack` in the user's code, else the first in Silver.
fn site(stack: &str) -> Option<Site> {
    let is_runtime = |site: &Site| RUNTIME_FILES.iter().any(|file| site.file.contains(file));
    let mut frames = stack.lines().filter_map(frame);
    let first = frames.next()?;
    if !is_runtime(&first) {
        return Some(first);
    }
    Some(frames.find(|site| !is_runtime(site)).unwrap_or(first))
}

pub fn findings(report: &str) -> Vec<Finding> {
    let mut found = Vec::new();
    if let Some(fault) = after(report, "ERROR: AddressSanitizer: ") {
        let kind = until(fault, &["\n", "(", " on "]).trim_end().to_string();
        let operation = ["WRITE of size ", "READ of size "]
            .iter()
            .find_map(|access| fault.find(access))
            .map(|at| until(&fault[at..], &["\n", " at "]).to_string())
            .unwrap_or_default();
        let variable = match fault.split_once("' <== Memory access") {
            Some((before, _)) => before.rsplit_once('\'').map(|(_, name)| name),
            // Neighbors come first; the compiler's own have a dot in front.
            None => fault
                .split("global variable '")
                .skip(1)
                .map(|rest| until(rest, &["'", "\n"]))
                .find(|name| !name.starts_with('.')),
        };
        let stack = |marker: &str, ends: &[&str]| {
            after(fault, marker).and_then(|rest| site(until(rest, ends)))
        };
        const SUMMARY: &str = "SUMMARY: ";
        const FREED: &str = "freed by thread ";
        const ALLOCATED: &str = "allocated by thread ";
        found.push(Finding {
            kind,
            operation,
            variable: variable.map(str::to_string),
            site: site(until(fault, &[FREED, ALLOCATED, SUMMARY])),
            freed: stack(FREED, &[ALLOCATED, SUMMARY]),
            allocated: stack(ALLOCATED, &[SUMMARY]),
        });
    }
    const LEAK: &str = "Direct leak of ";
    for leak in report.split(LEAK).skip(1) {
        let (operation, stack) = leak.split_once('\n').unwrap_or((leak, ""));
        found.push(Finding {
            kind: "memory-leak".to_string(),
            operation: format!("{LEAK}{}", operation.trim_end().trim_end_matches(':')),
            variable: None,
            site: site(until(stack, &["Indirect leak of ", "SUMMARY: "])),
            freed: None,
            allocated: None,
        });
    }
    found
}

fn source_line(site: &Site) -> String {
    let text = std::fs::read_to_string(&site.file).unwrap_or_default();
    text.lines().nth(site.line - 1).unwrap_or_default().to_string()
}

impl Finding {
    pub fn is_leak(&self) -> bool {
        self.kind == "memory-leak"
    }

    /// What went wrong, and how Silver code avoids it.
    pub fn advice(&self) -> (String, &'static str) {
        let source = self.site.as_ref().map(source_line).unwrap_or_default();
        let mentions = |words: &[&str]| words.iter().any(|word| source.contains(word));
        let is = |kind: &str| self.kind.contains(kind);
        let variable = self.variable.as_ref().map(|name| format!(" '{name}'")).unwrap_or_default();
        if is("stack-buffer-overflow") {
            let review = format!(
                "Out-of-bounds access on stack buffer{variable}. Writing or reading past a fixed \
                 stack array corrupts neighboring stack storage."
            );
            let fix = if mentions(&["["]) {
                "Guard the index (`if (idx >= 0 && idx < len)`) before indexing, or wrap the array in `Slice<T>` / `Vec<T>` for bounds-checked access."
            } else {
                "Ensure the byte length fits within `@size` of the stack variable."
            };
            return (review, fix);
        }
        if is("global-buffer-overflow") {
            return (
                format!("Out-of-bounds access on global variable{variable}."),
                "Check the index against the global array's declared length before indexing.",
            );
        }
        let (review, fix) = if is("heap-buffer-overflow") {
            (
                "Out-of-bounds access on a heap allocation: a raw pointer access crossed into the ASAN redzone.",
                if mentions(&["memcpy", "memset", "memmove"]) {
                    "Check that the copy/fill byte length does not exceed the allocated byte size (`@size(T) * count`)."
                } else {
                    "Use `Vec<T>` / `Slice<T>` for bounds-checked indexing, or verify `index >= 0 && index < capacity` before raw pointer indexing."
                },
            )
        } else if is("heap-use-after-free") {
            (
                "Dangling heap pointer access: this memory was already released by `free()` or a `Drop` destructor.",
                "Own heap buffers through `Box<T>`, `Vec<T>`, or `Arc<T>` instead of keeping raw pointers across frees/reallocations, or clear `ptr = null;` after `free()`.",
            )
        } else if is("stack-use-after-return") || is("stack-use-after-scope") {
            (
                "A pointer outlived the stack frame or block scope of the local variable it pointed to.",
                "Return the value by value (`move`), allocate it on the heap via `Box<T>.new(...)`, or take a caller-owned `&mut T` reference.",
            )
        } else if is("double-free") {
            (
                "The same heap allocation was freed more than once.",
                "Set `ptr = null;` right after `free(ptr);`, or let a single `defer free(ptr);` / `Box<T>` own cleanup. Struct fields drop automatically after `Drop.drop`.",
            )
        } else if is("not malloc") {
            (
                "`free()` was called on a pointer that did not come from `alloc`/`malloc` (such as a stack address, global, or interior pointer).",
                "Only pass the exact base pointer returned by `alloc`/`malloc` to `free()`.",
            )
        } else if self.is_leak() {
            (
                "Heap memory allocated here was no longer reachable at program exit and was never freed.",
                if mentions(&["alloc"]) {
                    "Pair the allocation with `defer free(ptr);`, or wrap it in an owning RAII type (`Box<T>`, `Vec<T>`, `String`)."
                } else {
                    "Ensure the owning value's `Drop` impl releases its heap allocation, or free the pointer on every exit path."
                },
            )
        } else if is("SEGV") {
            (
                "Invalid memory access (most often dereferencing a null or uninitialized raw pointer).",
                "Check `if (ptr != null)` before dereferencing, or represent nullable values with `Optional<T>`.",
            )
        } else {
            (
                "AddressSanitizer detected a runtime memory safety error at this location.",
                "Check pointer validity, lifetimes, and buffer bounds at the highlighted line.",
            )
        };
        (review.to_string(), fix)
    }
}

/// ANSI styles, or nothing.
struct Paint {
    is_colored: bool,
}

impl Paint {
    fn paint(&self, style: &str, text: &str) -> String {
        if self.is_colored { format!("\x1b[{style}m{text}\x1b[0m") } else { text.to_string() }
    }
}

const RED: &str = "1;31";
const CYAN: &str = "1;36";

/// The line `site` names with its neighbors, and `label` below it.
fn snippet(out: &mut String, site: &Site, label: &str, paint: &Paint) {
    let Ok(text) = std::fs::read_to_string(&site.file) else { return };
    let first = site.line.saturating_sub(2);
    for (index, line) in text.lines().enumerate().skip(first).take(3) {
        let number = index + 1;
        if number > site.line + 1 {
            break;
        }
        if number != site.line {
            *out += &(paint.paint("2", &format!("    {number} | {line}")) + "\n");
            continue;
        }
        let indent = line.len() - line.trim_start().len();
        let start = match site.column {
            2.. if site.column <= line.len() => site.column - 1,
            _ => indent,
        };
        let width = line.len().saturating_sub(start).clamp(1, MAX_UNDERLINE);
        let underline = format!("^{} {label}", "~".repeat(width - 1));
        *out += &format!("{}{line}\n", paint.paint(RED, &format!("  > {number} | ")));
        *out += &format!("      | {}{}\n", " ".repeat(start), paint.paint(RED, &underline));
    }
}

pub fn render(findings: &[Finding], is_colored: bool) -> String {
    let paint = Paint { is_colored };
    let mut out = String::new();
    for finding in findings {
        let (sanitizer, code, label) = if finding.is_leak() {
            ("LeakSanitizer", "error[lsan]: ", "leaked allocation originates here")
        } else {
            ("AddressSanitizer", "error[asan]: ", "invalid memory access here")
        };
        out += &format!(
            "\n{}\n",
            paint.paint(CYAN, &format!("=== Silver Sanitizer Review ({sanitizer}) ==="))
        );
        out += &paint.paint(RED, code);
        out += &finding.kind;
        if !finding.operation.is_empty() {
            out += &format!(" ({})", finding.operation);
        }
        out.push('\n');
        if let Some(site) = &finding.site {
            out += &format!("{}{}:{}", paint.paint("1;34", " --> "), site.file, site.line);
            if site.column > 0 {
                out += &format!(":{}", site.column);
            }
            if !site.function.is_empty() {
                out += &format!(" in `{}`", site.function);
            }
            out.push('\n');
            snippet(&mut out, site, label, &paint);
        }
        let notes = [
            (&finding.freed, "note: previously freed at ", "memory freed here"),
            (&finding.allocated, "note: allocated at ", "memory allocated here"),
        ];
        for (site, title, label) in notes {
            if let Some(site) = site {
                out += &format!("{}{}:{}\n", paint.paint(CYAN, title), site.file, site.line);
                snippet(&mut out, site, label, &paint);
            }
        }
        let (review, fix) = finding.advice();
        out += &format!("{}{review}\n", paint.paint("1;33", "review: "));
        out += &format!("{}{fix}\n", paint.paint("1;32", "fix:    "));
    }
    out
}

/// Runs a sanitized program and formats the report it ends with. Its other
/// output passes through as it arrives.
pub fn run(mut command: Command, is_verbose: bool) -> std::io::Result<ExitStatus> {
    let mut child = command.env(DRIVER_VARIABLE, "1").stderr(Stdio::piped()).spawn()?;
    let (sender, receiver) = mpsc::channel();
    if let Some(stderr) = child.stderr.take() {
        std::thread::spawn(move || forward(stderr, &sender));
    }
    let status = child.wait()?;
    let mut report = Vec::new();
    while let Ok(bytes) = receiver.recv_timeout(DRAIN_TIME) {
        report.extend(bytes);
    }
    let report = String::from_utf8_lossy(&report);
    let mut stderr = std::io::stderr().lock();
    let findings = findings(&report);
    if findings.is_empty() {
        write!(stderr, "{report}")?;
        return Ok(status);
    }
    write!(stderr, "{}", render(&findings, stderr.is_terminal()))?;
    if is_verbose || std::env::var_os(RAW_REPORT_VARIABLE).is_some() {
        write!(stderr, "\n{RAW_REPORT_HEADER}\n{report}")?;
    }
    Ok(status)
}

/// Copies ordinary lines to stderr, and sends a report to `held`.
fn forward(output: impl Read, held: &mpsc::Sender<Vec<u8>>) {
    let mut output = BufReader::new(output);
    let mut held_bytes = 0;
    let mut line = Vec::new();
    while output.read_until(b'\n', &mut line).is_ok_and(|count| count > 0) {
        let text = String::from_utf8_lossy(&line);
        let is_report = held_bytes > 0 || text.starts_with(BANNER) || has_report(&text);
        if is_report && held_bytes + line.len() <= MAX_REPORT_BYTES {
            held_bytes += line.len();
            if held.send(std::mem::take(&mut line)).is_err() {
                return;
            }
        } else {
            let _ = std::io::stderr().write_all(&line);
        }
        line.clear();
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const REPORT: &str = "\
=================================================================
==7==ERROR: AddressSanitizer: heap-use-after-free on address 0x502 at pc 0x40 bp 0x7f sp 0x7f
READ of size 4 at 0x502000000010 thread T0
    #0 0x4011f5 in read_at /tmp/silver project/uaf.ag:3:12
    #1 0x401230 in __silver_main /tmp/silver project/uaf.ag:9

0x502000000010 is located 0 bytes inside of 4-byte region
freed by thread T0 here:
    #0 0x7f1 in free (/usr/lib/libasan.so.8+0xdc)
    #1 0x401 in free /opt/std/mem/alloc.ag:40
    #2 0x402 in __silver_main /tmp/silver project/uaf.ag:8

previously allocated by thread T0 here:
    #0 0x7f2 in malloc (/usr/lib/libasan.so.8+0xdd)
    #1 0x403 in __silver_main (/tmp/silver project/uaf.ag:6)

SUMMARY: AddressSanitizer: heap-use-after-free /tmp/silver project/uaf.ag:3 in read_at
";

    #[test]
    fn a_fault_names_the_access_the_free_and_the_allocation() {
        let found = findings(REPORT);
        assert_eq!(found.len(), 1);
        let finding = &found[0];
        assert_eq!(finding.kind, "heap-use-after-free");
        assert_eq!(finding.operation, "READ of size 4");
        let at = |site: &Option<Site>| {
            let site = site.as_ref().unwrap();
            (site.file.clone(), site.line, site.column, site.function.clone())
        };
        let file = "/tmp/silver project/uaf.ag".to_string();
        assert_eq!(at(&finding.site), (file.clone(), 3, 12, "read_at".to_string()));
        // The allocator's own frame is skipped.
        assert_eq!(at(&finding.freed), (file.clone(), 8, 0, "main".to_string()));
        assert_eq!(at(&finding.allocated), (file, 6, 0, "main".to_string()));
    }

    #[test]
    fn each_direct_leak_is_a_finding() {
        let leak = |size: u32, line: u32| {
            format!(
                "Direct leak of {size} byte(s) in 1 object(s) allocated from:\n    #0 0x1 in f /a.ag:{line}\n\n"
            )
        };
        let report = format!(
            "==7==ERROR: LeakSanitizer: detected memory leaks\n\n{}{}Indirect leak of 4 byte(s)\n    #0 0x1 in g /a.ag:9\n",
            leak(64, 3),
            leak(8, 5),
        );
        let found = findings(&report);
        let lines: Vec<usize> =
            found.iter().filter_map(|leak| Some(leak.site.as_ref()?.line)).collect();
        assert_eq!(lines, [3, 5]);
        assert!(
            render(&found, false)
                .contains("memory-leak (Direct leak of 64 byte(s) in 1 object(s) allocated from)")
        );
    }

    #[test]
    fn a_program_that_prints_no_report_has_no_findings() {
        assert!(findings("warning: a.ag:3 #0 looks odd\n").is_empty());
    }
}
