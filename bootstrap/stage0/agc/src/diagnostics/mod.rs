pub mod messages;

use std::borrow::Cow;
use std::sync::RwLock;

use owo_colors::OwoColorize;
use rustc_hash::{FxBuildHasher, FxHashMap};

use crate::lexer::{Span, source_file};
use crate::semantic::kernels::KERNEL_BODY_PREFIXES;

/// Source spelling of each const-generic instance, so that messages name
/// `Tensor<f32, 2>` rather than its symbol. The symbol encodes the arguments,
/// so entries stay valid across builds in one process.
static INSTANCES: RwLock<FxHashMap<String, String>> =
    RwLock::new(FxHashMap::with_hasher(FxBuildHasher));

pub(crate) const INSTANCE_MARK: &str = "__const_";

pub(crate) fn name_instance(symbol: &str, spelling: String) {
    let mut instances = INSTANCES.write().unwrap_or_else(|e| e.into_inner());
    instances.entry(symbol.to_owned()).or_insert(spelling);
}

/// `message` with the names that lowering generated spelled as in the source:
/// const-generic instances and the functions that hold a kernel's body.
pub(crate) fn readable(message: &str) -> Cow<'_, str> {
    if !message.contains("__") {
        return Cow::Borrowed(message);
    }
    let instances = INSTANCES.read().unwrap_or_else(|e| e.into_inner());
    let word = |c: char| c.is_alphanumeric() || c == '_';
    let mut out = String::with_capacity(message.len());
    let mut rest = message;
    while let Some(start) = rest.find(word) {
        let len = rest[start..].find(|c| !word(c)).unwrap_or(rest.len() - start);
        let (before, tail) = rest.split_at(start);
        let (name, after) = tail.split_at(len);
        out.push_str(before);
        let name = instances.get(name).map_or(name, String::as_str);
        let kernel = KERNEL_BODY_PREFIXES.iter().find_map(|p| name.strip_prefix(p));
        out.push_str(kernel.unwrap_or(name));
        rest = after;
    }
    out.push_str(rest);
    Cow::Owned(out)
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Severity {
    Error,
    Warning,
    Note,
}

/// One problem found in a program. `span` is `None` for a problem with no
/// source location, such as an incompatible precompiled module.
#[derive(Debug, Clone)]
pub struct Diagnostic {
    pub severity: Severity,
    pub span: Option<Span>,
    pub message: String,
    /// A second location that explains the first.
    pub note: Option<(Span, String)>,
}

impl Diagnostic {
    pub fn error(span: Span, message: impl Into<String>) -> Self {
        Self::new(Severity::Error, Some(span), message.into())
    }

    pub fn warning(span: Span, message: impl Into<String>) -> Self {
        Self::new(Severity::Warning, Some(span), message.into())
    }

    pub fn unlocated(message: impl Into<String>) -> Self {
        Self::new(Severity::Error, None, message.into())
    }

    fn new(severity: Severity, span: Option<Span>, message: String) -> Self {
        Self { severity, span, message, note: None }
    }

    /// Adds the note when both parts are present.
    pub fn with_note(mut self, span: Option<Span>, message: Option<String>) -> Self {
        self.note = span.zip(message);
        self
    }

    pub fn is_error(&self) -> bool {
        self.severity == Severity::Error
    }

    pub fn render(&self) -> String {
        let Some(span) = self.span else {
            return format!("agc: {}: {}", "error".red().bold(), self.message);
        };
        let (note_span, note) = match &self.note {
            Some((span, note)) => (Some(*span), Some(note.as_str())),
            None => (None, None),
        };
        render_with_note(span, &self.message, self.severity, note_span, note)
    }
}

/// Render a diagnostic for `span`. The span carries its own file id and
/// 1-based line/column, so the correct source file is looked up through the
/// source registry — errors in imported modules render against their own
/// file rather than the top-level input.
pub fn render(span: Span, message: &str, severity: Severity) -> String {
    let message = readable(message);
    let (path, line_text, line, col) = match source_file(span.file) {
        Some(file) if span.start_line > 0 => {
            let line_text = file
                .text
                .lines()
                .nth(span.start_line as usize - 1)
                .unwrap_or("");
            (
                file.path,
                line_text.to_string(),
                span.start_line,
                span.start_col,
            )
        }
        _ => (
            String::from("memory"),
            String::new(),
            span.start_line,
            span.start_col,
        ),
    };

    let header = match severity {
        Severity::Error => {
            if line > 0 {
                format!(
                    "{}: {}: {}",
                    "error".red().bold(),
                    format!("{path}:{line}:{col}").bold(),
                    message.bold()
                )
            } else {
                format!("{}: {}", "error".red().bold(), message.bold())
            }
        }
        Severity::Warning => {
            if line > 0 {
                format!(
                    "{}: {}: {}",
                    "warn".yellow().bold(),
                    format!("{path}:{line}:{col}").bold(),
                    message.bold()
                )
            } else {
                format!("{}: {}", "warn".yellow().bold(), message.bold())
            }
        }
        Severity::Note => {
            if line > 0 {
                format!(
                    "{}: {}: {}",
                    "note".cyan().bold(),
                    format!("{path}:{line}:{col}").bold(),
                    message
                )
            } else {
                format!("{}: {}", "note".cyan().bold(), message)
            }
        }
    };

    // No source text (synthetic span or unregistered file): header only.
    if line_text.is_empty() {
        return header;
    }

    let col_idx = col.saturating_sub(1) as usize;
    let span_len = span.end.saturating_sub(span.start);
    let span_chars = span_len.max(1);

    let mut rendered_line = String::new();
    let mut underline = String::new();

    let mut char_count = 0usize;
    for (char_idx, ch) in line_text.chars().enumerate() {
        char_count += 1;
        let is_in_span = char_idx >= col_idx && char_idx < col_idx + span_chars;
        let is_before_span = char_idx < col_idx;

        if ch == '\t' {
            rendered_line.push_str("    ");
            if is_before_span {
                underline.push_str("    ");
            } else if is_in_span {
                underline.push_str("^^^^");
            }
        } else {
            rendered_line.push(ch);
            if is_before_span {
                underline.push(' ');
            } else if is_in_span {
                underline.push('^');
            }
        }
    }

    // If span started past the line end, point at the end of the line.
    if col_idx >= char_count && !rendered_line.is_empty() {
        underline.clear();
        underline.push_str(&" ".repeat(rendered_line.chars().count().saturating_sub(1)));
        underline.push('^');
    }

    let line_num_width = line.to_string().len();
    let line_prefix = format!("{:>width$} | ", line, width = line_num_width);
    let underline = match severity {
        Severity::Error => underline.red().bold().to_string(),
        Severity::Warning => underline.yellow().bold().to_string(),
        Severity::Note => underline.cyan().bold().to_string(),
    };

    format!(
        "{header}\n{line_prefix}{rendered_line}\n{:>width$} | {underline}",
        "",
        width = line_num_width
    )
}

/// Render a diagnostic with an optional secondary note pointing to another span.
pub fn render_with_note(
    span: Span,
    message: &str,
    severity: Severity,
    note_span: Option<Span>,
    note_message: Option<&str>,
) -> String {
    let main_diag = render(span, message, severity);
    if let (Some(n_span), Some(n_msg)) = (note_span, note_message)
        && n_span.start_line > 0
    {
        return format!("{}\n{}", main_diag, render(n_span, n_msg, Severity::Note));
    }
    main_diag
}

/// Compute the Levenshtein edit distance between two strings.
pub fn levenshtein(a: &str, b: &str) -> usize {
    if a == b {
        return 0;
    }
    let a_len = a.chars().count();
    let b_len = b.chars().count();
    if a_len == 0 {
        return b_len;
    }
    if b_len == 0 {
        return a_len;
    }

    let b_chars: Vec<char> = b.chars().collect();
    let mut prev_row: Vec<usize> = (0..=b_len).collect();
    let mut curr_row: Vec<usize> = vec![0; b_len + 1];

    for (i, ca) in a.chars().enumerate() {
        curr_row[0] = i + 1;
        for (j, &cb) in b_chars.iter().enumerate() {
            let cost = if ca == cb { 0 } else { 1 };
            curr_row[j + 1] = (prev_row[j + 1] + 1)
                .min(curr_row[j] + 1)
                .min(prev_row[j] + cost);
        }
        prev_row.copy_from_slice(&curr_row);
    }
    prev_row[b_len]
}

/// Find the best matching candidate for `name` among `candidates`.
/// Returns `Some(best_match)` if a candidate is sufficiently close.
pub fn find_best_match<I, S>(name: &str, candidates: I) -> Option<String>
where
    I: IntoIterator<Item = S>,
    S: AsRef<str>,
{
    let name_len = name.chars().count();
    if name_len == 0 {
        return None;
    }
    // Allow edit distance scaled to name length.
    let max_dist = match name_len {
        0..=2 => 1,
        3..=5 => 2,
        6..=10 => 3,
        _ => (name_len / 3).max(3),
    };

    let name_lower = name.to_lowercase();
    let mut best_candidate: Option<String> = None;
    let mut best_dist = usize::MAX;

    for cand in candidates {
        let cand_str = cand.as_ref();
        if cand_str == name {
            continue;
        }
        let cand_lower = cand_str.to_lowercase();
        let dist = if name_lower == cand_lower {
            0
        } else {
            levenshtein(&name_lower, &cand_lower)
        };

        if dist <= max_dist && dist < best_dist {
            best_dist = dist;
            best_candidate = Some(cand_str.to_string());
        }
    }

    best_candidate
}

/// Helper that formats a typo suggestion suffix, e.g. `", did you mean 'len'?"`
pub fn suggestion_suffix<I, S>(name: &str, candidates: I) -> String
where
    I: IntoIterator<Item = S>,
    S: AsRef<str>,
{
    if let Some(best) = find_best_match(name, candidates) {
        format!(", did you mean '{}'?", best)
    } else {
        String::new()
    }
}
