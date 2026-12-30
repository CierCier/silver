//! `workspace/executeCommand`.

use lsp_types::{Range, Url};
use serde::Deserialize;
use serde_json::{Value, json};

use crate::actions::{EXTRACT_TITLE, extract_variable};
use crate::client::Client;
use crate::edits::workspace_edit;
use crate::requests::{Answer, Failure};
use crate::sanitizer;
use crate::workspace::{Cancel, Snapshot, path_of};

const EXTRACT: &str = "silver.extractVariable";
const OPEN: &str = "silver.openDocument";
const SANITIZE: &str = "silver.runSanitizer";
pub const COMMANDS: [&str; 3] = [EXTRACT, OPEN, SANITIZE];

#[derive(Deserialize)]
struct Command {
    command: String,
    #[serde(default)]
    arguments: Vec<Value>,
}

pub fn execute(
    snapshot: &Snapshot,
    client: &Client,
    params: Value,
    cancel: &Cancel,
) -> Result<Answer, Failure> {
    let command: Command = serde_json::from_value(params).map_err(|_| Failure::InvalidParams)?;
    let argument = |index: usize| command.arguments.get(index).cloned().unwrap_or_default();
    let url: Option<Url> = serde_json::from_value(argument(0)).ok();
    match command.command.as_str() {
        EXTRACT => {
            let url = url.ok_or(Failure::InvalidParams)?;
            let range: Range =
                serde_json::from_value(argument(1)).map_err(|_| Failure::InvalidParams)?;
            let name: Option<String> =
                serde_json::from_value(argument(2)).map_err(|_| Failure::InvalidParams)?;
            let file = snapshot.file_at(&url).ok_or(Failure::InvalidParams)?;
            let span = file.text.bytes(range).ok_or(Failure::InvalidParams)?;
            let Some(edits) = extract_variable(&file, span, name.as_deref()) else {
                let message = "select one whole expression that runs once, and a new name for it";
                return Err(Failure::Failed(message.to_string()));
            };
            let edit = workspace_edit(snapshot, client, vec![(file.path.clone(), edits)]);
            Ok(if client.applies_edits {
                Answer::Apply(json!({ "label": EXTRACT_TITLE, "edit": edit }))
            } else {
                Answer::Value(edit)
            })
        }
        OPEN => {
            let url = url.ok_or(Failure::InvalidParams)?;
            let mut shown = json!({ "uri": url, "takeFocus": true });
            if let Ok(selection) = serde_json::from_value::<Range>(argument(1)) {
                shown["selection"] = json!(selection);
            }
            Ok(if client.shows_documents {
                Answer::Show(shown)
            } else {
                Answer::Value(Value::Null)
            })
        }
        SANITIZE => {
            let path = path_of(&url.ok_or(Failure::InvalidParams)?);
            sanitizer::run(snapshot, &path, cancel).map(Answer::Sanitized)
        }
        _ => Err(Failure::InvalidParams),
    }
}
