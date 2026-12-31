//! The checker's findings as the protocol spells them.

use std::hash::{DefaultHasher, Hash, Hasher};
use std::path::{Path, PathBuf};

use agc::diagnostics::DiagnosticCode;
use serde_json::{Value, json};

use crate::analysis::{Analysis, Location, Problem};
use crate::client::Client;
use crate::workspace::Snapshot;

pub const SOURCE: &str = "silver";
/// `DiagnosticTag.Unnecessary`.
pub const UNNECESSARY: i32 = 1;

/// The findings in one file.
#[derive(Debug, Clone, Default)]
pub struct Report {
    /// Equal findings have equal ids, so a client can keep what it shows.
    pub id: String,
    pub items: Vec<Value>,
    /// Every file the check read.
    pub files: Vec<PathBuf>,
}

impl Report {
    /// The findings `analysis` of `path` has in `path` itself. An imported
    /// file has a report of its own.
    pub fn new(snapshot: &Snapshot, path: &Path, analysis: &Analysis, client: &Client) -> Self {
        let items: Vec<Value> = analysis
            .problems
            .iter()
            .filter(|problem| problem.location.path == path)
            .filter_map(|problem| item(snapshot, problem, client))
            .collect();
        Self::from_items(items, analysis.files.clone())
    }

    pub fn from_items(items: Vec<Value>, files: Vec<PathBuf>) -> Self {
        let mut hasher = DefaultHasher::new();
        for item in &items {
            item.to_string().hash(&mut hasher);
        }
        Self { id: format!("{:016x}", hasher.finish()), items, files }
    }

    pub fn has_errors(&self) -> bool {
        self.items.iter().any(|item| item["severity"] == 1)
    }
}

fn item(snapshot: &Snapshot, problem: &Problem, client: &Client) -> Option<Value> {
    let range = |location: &Location| {
        let file = snapshot.file(&location.path)?;
        Some(json!(file.text.range(visible(&file.text.content, location.span))))
    };
    let mut item = json!({
        "range": range(&problem.location)?,
        "severity": if problem.is_warning { 2 } else { 1 },
        "source": SOURCE,
        "message": problem.message,
    });
    if let Some(code) = &problem.code {
        item["code"] = json!(code.id());
    }
    if client.diagnostic_tags
        && problem.is_warning
        && matches!(
            problem.code,
            Some(DiagnosticCode::UnusedVariable | DiagnosticCode::UnusedParameter)
        )
    {
        item["tags"] = json!([UNNECESSARY]);
    }
    if let Some((location, message)) = &problem.note {
        if client.related_information
            && let (Some(uri), Some(range)) = (snapshot.url(&location.path), range(location))
        {
            item["relatedInformation"] =
                json!([{ "location": { "uri": uri, "range": range }, "message": message }]);
        } else {
            item["message"] = json!(format!("{}\nnote: {message}", problem.message));
        }
    }
    Some(item)
}

/// A span an editor can underline: never empty when there is text to mark.
fn visible(text: &str, (start, end): (usize, usize)) -> (usize, usize) {
    if start < end {
        return (start, end);
    }
    let next = text.get(start..).and_then(|rest| rest.chars().next());
    match next {
        Some(character) if !character.is_whitespace() => (start, start + character.len_utf8()),
        _ => (start, start),
    }
}
