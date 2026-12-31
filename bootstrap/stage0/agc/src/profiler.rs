//! `--profile`: time and resident memory of each compiler phase.

use std::cell::RefCell;
use std::fs;
use std::time::Instant;

use owo_colors::OwoColorize;

struct Phase {
    name: String,
    /// 0 is a top-level phase; deeper ones are its parts.
    depth: usize,
    start: Instant,
    memory_before_kb: u64,
    /// Elapsed milliseconds and memory at the end; `None` while running.
    end: Option<(f64, u64)>,
    /// A phase that was not needed (a duplicate import), shown without figures.
    skipped: bool,
}

#[derive(Default)]
struct Profiler {
    enabled: bool,
    verbose: bool,
    /// In the order the phases started, which is the report's order.
    phases: Vec<Phase>,
    /// Indices of the running phases, outermost first.
    running: Vec<usize>,
}

thread_local! {
    static CURRENT: RefCell<Profiler> = RefCell::default();
}

/// Turns profiling of this thread on or off, discarding earlier phases.
/// `verbose` asks for per-file detail.
pub fn install(enabled: bool, verbose: bool) {
    CURRENT.set(Profiler { enabled, verbose, ..Profiler::default() });
}

/// True when verbose profiling is active (`--profile --verbose`).
pub fn verbose() -> bool {
    CURRENT.with_borrow(|p| p.verbose)
}

fn resident_memory_kb() -> u64 {
    let status = fs::read_to_string("/proc/self/status").unwrap_or_default();
    let resident = status.lines().find_map(|line| line.strip_prefix("VmRSS:"));
    resident.and_then(|rest| rest.split_whitespace().next()?.parse().ok()).unwrap_or(0)
}

impl Profiler {
    fn push(&mut self, name: &str, skipped: bool) {
        let memory_before_kb = resident_memory_kb();
        self.phases.push(Phase {
            name: name.to_string(),
            depth: self.running.len(),
            start: Instant::now(),
            memory_before_kb,
            end: skipped.then_some((0.0, memory_before_kb)),
            skipped,
        });
    }
}

pub fn begin_phase(name: &str) {
    CURRENT.with_borrow_mut(|p| {
        if p.enabled {
            p.push(name, false);
            p.running.push(p.phases.len() - 1);
        }
    });
}

pub fn end_phase(name: &str) {
    CURRENT.with_borrow_mut(|p| {
        // A mismatched name closes the innermost phase.
        let at = p
            .running
            .iter()
            .rposition(|&i| p.phases[i].name == name)
            .or(p.running.len().checked_sub(1));
        if let Some(at) = at {
            let phase = &mut p.phases[p.running.remove(at)];
            phase.end = Some((phase.start.elapsed().as_secs_f64() * 1000.0, resident_memory_kb()));
        }
    });
}

/// Runs `work` as phase `name`.
pub fn phase<T>(name: &str, work: impl FnOnce() -> T) -> T {
    begin_phase(name);
    let result = work();
    end_phase(name);
    result
}

/// Records a phase that was skipped.
pub fn skip_phase(name: &str) {
    CURRENT.with_borrow_mut(|p| {
        if p.enabled {
            p.push(name, true);
        }
    });
}

/// Each phase's name, prefixed with its branch of the phase tree.
fn tree_names(phases: &[&Phase]) -> Vec<String> {
    // Whether a later sibling of each open ancestor still needs a rail.
    let mut rails: Vec<bool> = Vec::new();
    let mut names = Vec::new();
    for (index, phase) in phases.iter().enumerate() {
        if phase.depth == 0 {
            rails.clear();
            names.push(phase.name.clone());
            continue;
        }
        let next = phases[index + 1..].iter().find(|later| later.depth <= phase.depth);
        let more = next.is_some_and(|later| later.depth == phase.depth);
        rails.truncate(phase.depth - 1);
        let indent: String = rails.iter().map(|&rail| if rail { "│   " } else { "    " }).collect();
        let branch = if more { "├── " } else { "└── " };
        names.push(format!("{indent}{branch}{}", phase.name));
        rails.push(more);
    }
    names
}

pub fn print_report() {
    CURRENT.with_borrow(|p| {
        let phases: Vec<&Phase> = p.phases.iter().filter(|phase| phase.end.is_some()).collect();
        if phases.is_empty() {
            return;
        }
        let names = tree_names(&phases);
        let width = names.iter().map(String::len).max().unwrap_or(24).max(24);
        let rule = "─".repeat(width + 1 + 10 + 1 + 13 + 1 + 13 + 1 + 13);
        eprintln!("\n{}", "=== Compiler Profile Report ===".bright_cyan().bold());
        eprintln!(
            "{:<width$} {:>10} {:>13} {:>13} {:>13}",
            "Phase", "Time (ms)", "Mem Before", "Mem After", "Delta (KB)"
        );
        eprintln!("{}", rule.bright_black());

        let (mut total_ms, mut net_kb, mut peak_kb) = (0.0, 0, 0);
        for (phase, name) in phases.iter().zip(names) {
            let Some((elapsed_ms, after)) = phase.end else { continue };
            let before = phase.memory_before_kb;
            let delta = after as i64 - before as i64;
            peak_kb = peak_kb.max(after);
            if phase.depth == 0 {
                total_ms += elapsed_ms;
                net_kb += delta;
            }
            let line = if phase.skipped {
                format!("{name:<width$} {:<10} {:<10} {:<10} {:<10}", "SKIPPED", "-", "-", "-")
            } else {
                let delta = format!("{delta:+}");
                format!("{name:<width$} {elapsed_ms:>10.2} {before:>10} KB {after:>10} KB {delta:>10} KB")
            };
            // Nested phases are dimmed to keep the top-level stages readable.
            if phase.depth > 0 {
                eprintln!("{}", line.bright_black());
            } else {
                eprintln!("{line}");
            }
        }

        eprintln!("{}", rule.bright_black());
        eprintln!("{:<width$} {total_ms:>10.2} {:>34} {peak_kb:>10} KB", "Total", "");
        eprintln!("{:<width$} {:>36} {:>10} KB", "", "", format!("net: {net_kb:+}"));
        eprintln!();
    });
}
