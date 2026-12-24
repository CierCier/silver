//! Answers requests from a snapshot. Runs on a worker thread.

use lsp_types::{Position, Range, TextDocumentPositionParams, Url};
use serde::Deserialize;
use serde::de::DeserializeOwned;
use serde_json::{Value, json};

use std::sync::Arc;

use crate::client::Client;
use crate::resolve::Resolver;
use crate::sanitizer::Outcome;
use crate::text::Bytes;
use crate::workspace::{Cancel, Cancelled, Snapshot, SourceFile, path_of};
use crate::{actions, commands, completion, edits, features, format, hierarchy, tokens};

/// Why a request has no result.
#[derive(Debug)]
pub enum Failure {
    InvalidParams,
    /// The request names a version of the source that is gone.
    Modified,
    Cancelled,
    Failed(String),
    /// Something outside the server did not work.
    Internal(String),
    /// The request is valid, but what it asks for would be wrong.
    Refused(String),
}

impl From<Cancelled> for Failure {
    fn from(_: Cancelled) -> Self {
        Self::Cancelled
    }
}

pub enum Answer {
    Value(Value),
    /// Answered when the client has applied this edit.
    Apply(Value),
    /// Answered when the client has shown this document.
    Show(Value),
    /// Answered when the findings are published.
    Sanitized(Outcome),
}

/// Methods the server answers, and whether they report progress.
pub fn is_supported(client: &Client, method: &str) -> bool {
    let tokens = client.tokens.as_ref();
    match method {
        "textDocument/semanticTokens/full" => tokens.is_some_and(|tokens| tokens.full),
        "textDocument/semanticTokens/full/delta" => tokens.is_some_and(|tokens| tokens.delta),
        "textDocument/semanticTokens/range" => tokens.is_some_and(|tokens| tokens.range),
        "textDocument/codeAction" => client.code_action_literals,
        "textDocument/willSaveWaitUntil" => true,
        "workspace/willCreateFiles" => client.file_operations.contains(&"willCreate"),
        "workspace/willRenameFiles" => client.file_operations.contains(&"willRename"),
        "workspace/willDeleteFiles" => client.file_operations.contains(&"willDelete"),
        "textDocument/hover"
        | "textDocument/definition"
        | "textDocument/declaration"
        | "textDocument/typeDefinition"
        | "textDocument/implementation"
        | "textDocument/references"
        | "textDocument/documentHighlight"
        | "textDocument/linkedEditingRange"
        | "textDocument/prepareRename"
        | "textDocument/rename"
        | "textDocument/completion"
        | "completionItem/resolve"
        | "textDocument/inlineCompletion"
        | "textDocument/signatureHelp"
        | "textDocument/documentSymbol"
        | "workspace/symbol"
        | "textDocument/foldingRange"
        | "textDocument/selectionRange"
        | "textDocument/inlayHint"
        | "textDocument/codeLens"
        | "codeLens/resolve"
        | "textDocument/documentLink"
        | "textDocument/formatting"
        | "textDocument/rangeFormatting"
        | "textDocument/rangesFormatting"
        | "textDocument/onTypeFormatting"
        | "textDocument/prepareCallHierarchy"
        | "callHierarchy/incomingCalls"
        | "callHierarchy/outgoingCalls"
        | "textDocument/prepareTypeHierarchy"
        | "typeHierarchy/supertypes"
        | "typeHierarchy/subtypes"
        | "textDocument/moniker"
        | "workspace/executeCommand"
        | "client/registerCapability"
        | "client/unregisterCapability" => true,
        _ => false,
    }
}

/// Methods that look at the whole workspace.
pub fn reports_progress(method: &str) -> bool {
    matches!(
        method,
        "workspace/symbol"
            | "workspace/diagnostic"
            | "textDocument/diagnostic"
            | "textDocument/references"
            | "textDocument/implementation"
            | "textDocument/rename"
            | "textDocument/codeAction"
            | "textDocument/prepareCallHierarchy"
            | "callHierarchy/incomingCalls"
            | "callHierarchy/outgoingCalls"
            | "textDocument/prepareTypeHierarchy"
            | "typeHierarchy/supertypes"
            | "typeHierarchy/subtypes"
    )
}

fn parse<T: DeserializeOwned>(params: Value) -> Result<T, Failure> {
    serde_json::from_value(params).map_err(|_| Failure::InvalidParams)
}

#[derive(Deserialize)]
struct Document {
    uri: Url,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct InDocument<T> {
    text_document: Document,
    #[serde(flatten)]
    rest: T,
}

#[derive(Deserialize)]
struct Nothing {}

#[derive(Deserialize)]
struct WithRange {
    range: Range,
}

#[derive(Deserialize)]
struct WithItem {
    item: hierarchy::Item,
}

#[derive(Deserialize)]
struct Moved {
    files: Vec<MovedFile>,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct MovedFile {
    old_uri: Url,
    new_uri: Url,
}

#[derive(Deserialize)]
struct Registration {
    #[expect(dead_code, reason = "read to check that it is there")]
    id: String,
    #[expect(dead_code, reason = "read to check that it is there")]
    method: String,
}

/// The file and the byte offset a request points at.
fn at(snapshot: &Snapshot, params: Value) -> Result<Option<(Arc<SourceFile>, usize)>, Failure> {
    let params: TextDocumentPositionParams = parse(params)?;
    let Some(file) = snapshot.file_at(&params.text_document.uri) else {
        return Ok(None);
    };
    let offset = file.text.offset(params.position).ok_or(Failure::InvalidParams)?;
    Ok(Some((file, offset)))
}

fn span(file: &SourceFile, range: Range) -> Result<Bytes, Failure> {
    file.text.bytes(range).ok_or(Failure::InvalidParams)
}

fn options(params: &Value) -> Result<format::Options, Failure> {
    let options: format::Options = parse(params["options"].clone())?;
    if options.are_valid() { Ok(options) } else { Err(Failure::InvalidParams) }
}

/// One location alone, several as a list, none as `null`.
fn locations(found: Vec<lsp_types::Location>) -> Value {
    match found.as_slice() {
        [] => Value::Null,
        [only] => json!(only),
        _ => json!(found),
    }
}

fn list_or_null(found: Vec<Value>) -> Value {
    if found.is_empty() { Value::Null } else { json!(found) }
}

/// Runs `answer` with the resolver and offset, or gives `null` for a file the
/// server does not know.
fn resolved(
    snapshot: &Snapshot,
    params: Value,
    answer: impl FnOnce(&Resolver, usize) -> Result<Value, Failure>,
) -> Result<Value, Failure> {
    match at(snapshot, params)? {
        Some((file, offset)) => answer(&Resolver::new(snapshot, file), offset),
        None => Ok(Value::Null),
    }
}

pub fn answer(
    snapshot: &Snapshot,
    client: &Client,
    method: &str,
    params: Value,
    cancel: &Cancel,
) -> Result<Answer, Failure> {
    cancel.check()?;
    if reports_progress(method) {
        snapshot.wait_for_preload(cancel)?;
    }
    if method == "workspace/executeCommand" {
        return commands::execute(snapshot, client, params, cancel);
    }
    value(snapshot, client, method, params, cancel).map(Answer::Value)
}

fn value(
    snapshot: &Snapshot,
    client: &Client,
    method: &str,
    params: Value,
    cancel: &Cancel,
) -> Result<Value, Failure> {
    // Methods that name a document but no position.
    let document = |params: Value| -> Result<Option<Arc<SourceFile>>, Failure> {
        let params: InDocument<Nothing> = parse(params)?;
        let Nothing {} = params.rest;
        Ok(snapshot.file_at(&params.text_document.uri))
    };
    let ranged = |params: Value| -> Result<Option<(Arc<SourceFile>, Bytes)>, Failure> {
        let params: InDocument<WithRange> = parse(params)?;
        let Some(file) = snapshot.file_at(&params.text_document.uri) else {
            return Ok(None);
        };
        let span = span(&file, params.rest.range)?;
        Ok(Some((file, span)))
    };
    Ok(match method {
        "textDocument/hover" => resolved(snapshot, params, |resolver, offset| {
            Ok(json!(features::hover(resolver, client, offset)))
        })?,
        "textDocument/definition" => resolved(snapshot, params, |resolver, offset| {
            Ok(locations(features::definition(resolver, offset)))
        })?,
        "textDocument/declaration" => resolved(snapshot, params, |resolver, offset| {
            Ok(locations(features::declaration(resolver, offset)))
        })?,
        "textDocument/typeDefinition" => resolved(snapshot, params, |resolver, offset| {
            Ok(locations(features::type_definition(resolver, offset)))
        })?,
        "textDocument/implementation" => resolved(snapshot, params, |resolver, offset| {
            Ok(json!(features::implementations(resolver, offset, cancel)?))
        })?,
        "textDocument/references" => {
            let include = params["context"]["includeDeclaration"]
                .as_bool()
                .ok_or(Failure::InvalidParams)?;
            resolved(snapshot, params, |resolver, offset| {
                Ok(json!(features::find_references(resolver, offset, include, cancel)?))
            })?
        }
        "textDocument/documentHighlight" => resolved(snapshot, params, |resolver, offset| {
            Ok(json!(features::highlights(resolver, offset)))
        })?,
        "textDocument/linkedEditingRange" => resolved(snapshot, params, |resolver, offset| {
            let ranges = actions::linked_ranges(resolver, offset);
            Ok(ranges.map_or(Value::Null, |ranges| json!({ "ranges": ranges })))
        })?,
        "textDocument/prepareRename" => resolved(snapshot, params, |resolver, offset| {
            Ok(features::prepare_rename(resolver, offset))
        })?,
        "textDocument/rename" => {
            let new_name =
                params["newName"].as_str().ok_or(Failure::InvalidParams)?.to_string();
            resolved(snapshot, params, |resolver, offset| {
                let changes = features::rename(resolver, offset, &new_name, cancel)?;
                Ok(edits::workspace_edit(snapshot, client, changes))
            })?
        }
        "textDocument/moniker" => resolved(snapshot, params, |resolver, offset| {
            Ok(features::moniker(resolver, offset))
        })?,
        "textDocument/completion" => {
            let trigger = params["context"]["triggerCharacter"].as_str().map(str::to_string);
            match at(snapshot, params)? {
                Some((file, offset)) => {
                    completion::list(snapshot, client, &file, offset, trigger.as_deref(), cancel)?
                }
                None => json!({ "isIncomplete": false, "items": [] }),
            }
        }
        "completionItem/resolve" => completion::resolve(snapshot, client, params)?,
        "textDocument/inlineCompletion" => match at(snapshot, params)? {
            Some((file, offset)) => completion::inline(snapshot, client, &file, offset, cancel)?,
            None => json!({ "items": [] }),
        },
        "textDocument/signatureHelp" => match at(snapshot, params)? {
            Some((file, offset)) => json!(completion::signature_help(snapshot, client, &file, offset)),
            None => Value::Null,
        },
        "textDocument/documentSymbol" => {
            let path = parse::<Url>(params["textDocument"]["uri"].clone()).map(|url| path_of(&url))?;
            match document(params)? {
                Some(file) => features::document_symbols(snapshot, client, &file),
                // On disk but not UTF-8 text.
                None if path.is_file() => return Err(Failure::InvalidParams),
                None => json!([]),
            }
        }
        "workspace/symbol" => {
            let query = params["query"].as_str().ok_or(Failure::InvalidParams)?;
            json!(features::workspace_symbols(snapshot, query, cancel)?)
        }
        "textDocument/foldingRange" => match document(params)? {
            Some(file) => json!(features::folding_ranges(client, &file)),
            None => json!([]),
        },
        "textDocument/selectionRange" => selection(snapshot, params)?,
        "textDocument/inlayHint" => match ranged(params)? {
            Some((file, span)) => json!(features::inlay_hints(&Resolver::new(snapshot, file), span)),
            None => json!([]),
        },
        "textDocument/semanticTokens/full"
        | "textDocument/semanticTokens/full/delta"
        | "textDocument/semanticTokens/range" => {
            let tokens = client.tokens.as_ref().ok_or(Failure::InvalidParams)?;
            let found = if method.ends_with("/range") {
                ranged(params)?
            } else {
                document(params)?.map(|file| {
                    let whole = (0, file.text.content.len());
                    (file, whole)
                })
            };
            let data = found.map_or_else(Vec::new, |(file, span)| {
                tokens::encode(&Resolver::new(snapshot, file), &tokens.legend, span)
            });
            json!({ "data": data })
        }
        "textDocument/codeAction" => {
            let only = match &params["context"]["only"] {
                Value::Null => None,
                only => Some(parse::<Vec<String>>(only.clone())?),
            };
            let diagnostics = match &params["context"]["diagnostics"] {
                Value::Null => Vec::new(),
                diagnostics => parse(diagnostics.clone())?,
            };
            match ranged(params)? {
                Some((file, span)) => {
                    let resolver = Resolver::new(snapshot, file);
                    json!(actions::code_actions(&resolver, client, span, only.as_deref(), &diagnostics))
                }
                None => json!([]),
            }
        }
        "textDocument/codeLens" => match document(params)? {
            Some(file) => json!(features::code_lenses(snapshot, &file)),
            None => json!([]),
        },
        "codeLens/resolve" => features::resolve_lens(snapshot, params, cancel)?,
        "textDocument/documentLink" => match document(params)? {
            Some(file) => json!(features::document_links(snapshot, client, &file)),
            None => json!([]),
        },
        "textDocument/formatting" => {
            let options = options(&params)?;
            match document(params)? {
                Some(file) => json!(format::document_edits(&file.text, &options)),
                None => json!([]),
            }
        }
        "textDocument/willSaveWaitUntil" => {
            if !params["reason"].as_u64().is_some_and(|reason| (1..=3).contains(&reason)) {
                return Err(Failure::InvalidParams);
            }
            match document(params)? {
                Some(file) => json!(format::document_edits(&file.text, &format::Options::default())),
                None => json!([]),
            }
        }
        "textDocument/rangeFormatting" => {
            let options = options(&params)?;
            match ranged(params)? {
                Some((file, span)) => json!(format::range_edits(&file.text, &options, vec![span])),
                None => json!([]),
            }
        }
        "textDocument/rangesFormatting" => {
            let options = options(&params)?;
            let ranges: Vec<Range> = parse(params["ranges"].clone())?;
            match document(params)? {
                Some(file) => {
                    let ranges = ranges
                        .into_iter()
                        .map(|range| span(&file, range))
                        .collect::<Result<Vec<_>, _>>()?;
                    json!(format::range_edits(&file.text, &options, ranges))
                }
                None => json!([]),
            }
        }
        "textDocument/onTypeFormatting" => {
            let options = options(&params)?;
            match at(snapshot, params)? {
                Some((file, offset)) => json!(format::on_type_edits(&file.text, &options, offset)),
                None => json!([]),
            }
        }
        "textDocument/prepareCallHierarchy" => resolved(snapshot, params, |resolver, offset| {
            Ok(list_or_null(hierarchy::prepare_calls(resolver, offset)))
        })?,
        "textDocument/prepareTypeHierarchy" => resolved(snapshot, params, |resolver, offset| {
            Ok(list_or_null(hierarchy::prepare_types(resolver, offset)))
        })?,
        "callHierarchy/incomingCalls" => {
            json!(hierarchy::incoming(snapshot, &parse::<WithItem>(params)?.item, cancel)?)
        }
        "callHierarchy/outgoingCalls" => {
            json!(hierarchy::outgoing(snapshot, &parse::<WithItem>(params)?.item)?)
        }
        "typeHierarchy/supertypes" => {
            json!(hierarchy::supertypes(snapshot, &parse::<WithItem>(params)?.item, cancel)?)
        }
        "typeHierarchy/subtypes" => {
            json!(hierarchy::subtypes(snapshot, &parse::<WithItem>(params)?.item, cancel)?)
        }
        "workspace/willRenameFiles" => {
            let moves: Vec<(Url, Url)> = parse::<Moved>(params)?
                .files
                .into_iter()
                .map(|file| (file.old_uri, file.new_uri))
                .collect();
            let changes = edits::moved_imports(snapshot, &moves);
            if changes.is_empty() {
                Value::Null
            } else {
                edits::workspace_edit(snapshot, client, changes)
            }
        }
        "workspace/willCreateFiles" | "workspace/willDeleteFiles" => {
            parse::<Vec<Document>>(params["files"].clone())?;
            Value::Null
        }
        "client/registerCapability" => {
            parse::<Vec<Registration>>(params["registrations"].clone())?;
            Value::Null
        }
        "client/unregisterCapability" => {
            // The misspelling is the protocol's.
            parse::<Vec<Value>>(params["unregisterations"].clone())?;
            Value::Null
        }
        _ => return Err(Failure::InvalidParams),
    })
}

fn selection(snapshot: &Snapshot, params: Value) -> Result<Value, Failure> {
    #[derive(Deserialize)]
    struct Positions {
        positions: Vec<Position>,
    }
    let params: InDocument<Positions> = parse(params)?;
    let Some(file) = snapshot.file_at(&params.text_document.uri) else {
        return Ok(json!([]));
    };
    let offsets: Vec<usize> = params
        .rest
        .positions
        .into_iter()
        .map(|position| file.text.offset(position).ok_or(Failure::InvalidParams))
        .collect::<Result<_, _>>()?;
    let nested = offsets.into_iter().map(|offset| {
        let ranges = actions::selection_ranges(&file, offset);
        ranges.into_iter().rev().fold(Value::Null, |parent, range| {
            if parent.is_null() {
                json!({ "range": range })
            } else {
                json!({ "range": range, "parent": parent })
            }
        })
    });
    Ok(json!(nested.collect::<Vec<_>>()))
}
