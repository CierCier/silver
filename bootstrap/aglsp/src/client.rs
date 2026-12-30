//! What the client said it can do.

use lsp_types::{SemanticTokenModifier, SemanticTokenType};
use serde_json::{Value, json};

use crate::diagnostics::UNNECESSARY;
use crate::tokens::Legend;

#[derive(Debug, Clone, Default)]
pub struct Client {
    pub hover_markdown: bool,
    pub completion_markdown: bool,
    pub completion_snippets: bool,
    /// The client asks for these with `completionItem/resolve`.
    pub deferred_detail: bool,
    pub deferred_documentation: bool,
    pub signature_markdown: bool,
    pub signature_label_offsets: bool,
    pub hierarchical_symbols: bool,
    pub versioned_edits: bool,
    pub diagnostic_versions: bool,
    pub related_information: bool,
    /// The client can fade out unnecessary code.
    pub diagnostic_tags: bool,
    pub pulls_diagnostics: bool,
    pub code_action_literals: bool,
    pub link_tooltips: bool,
    pub folds_lines_only: bool,
    pub folding_limit: Option<usize>,
    pub file_operations: Vec<&'static str>,
    pub creates_progress: bool,
    pub server_status: bool,
    pub shows_documents: bool,
    pub applies_edits: bool,
    pub has_configuration: bool,
    pub has_folders: bool,
    /// Takes a `workspace/didChangeWatchedFiles` registration from the server.
    pub registers_watchers: bool,
    pub save_includes_text: bool,
    pub will_save: bool,
    pub will_save_wait_until: bool,
    pub telemetry: bool,
    pub refreshes: Vec<Refresh>,
    pub tokens: Option<TokenOptions>,
}

#[derive(Debug, Clone)]
pub struct TokenOptions {
    pub legend: Legend,
    pub full: bool,
    pub delta: bool,
    pub range: bool,
}

/// A result the client can be asked to request again.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Refresh {
    SemanticTokens,
    InlayHint,
    CodeLens,
    FoldingRange,
    Diagnostic,
}

impl Refresh {
    pub const ALL: [Self; 5] = [
        Self::SemanticTokens,
        Self::InlayHint,
        Self::CodeLens,
        Self::FoldingRange,
        Self::Diagnostic,
    ];

    fn capability(self) -> &'static str {
        match self {
            Self::SemanticTokens => "semanticTokens",
            Self::InlayHint => "inlayHint",
            Self::CodeLens => "codeLens",
            Self::FoldingRange => "foldingRange",
            Self::Diagnostic => "diagnostics",
        }
    }

    pub fn method(self) -> &'static str {
        match self {
            Self::SemanticTokens => "workspace/semanticTokens/refresh",
            Self::InlayHint => "workspace/inlayHint/refresh",
            Self::CodeLens => "workspace/codeLens/refresh",
            Self::FoldingRange => "workspace/foldingRange/refresh",
            Self::Diagnostic => "workspace/diagnostic/refresh",
        }
    }
}

const FILE_OPERATIONS: [&str; 6] =
    ["willCreate", "willRename", "willDelete", "didCreate", "didRename", "didDelete"];

fn prefers_markdown(formats: &Value) -> bool {
    formats
        .as_array()
        .into_iter()
        .flatten()
        .find_map(|format| match format.as_str() {
            Some("markdown") => Some(true),
            Some("plaintext") => Some(false),
            _ => None,
        })
        .unwrap_or(false)
}

fn strings(value: &Value) -> Option<Vec<&str>> {
    value.as_array()?.iter().map(Value::as_str).collect()
}

impl TokenOptions {
    /// `None` unless the client can show at least one kind of token.
    fn negotiate(capability: &Value) -> Option<Self> {
        if !strings(&capability["formats"])?.contains(&"relative") {
            return None;
        }
        let types = strings(&capability["tokenTypes"])?;
        let modifiers = strings(&capability["tokenModifiers"])?;
        let requests = &capability["requests"];
        let full = requests["full"] == true || requests["full"].is_object();
        let options = Self {
            legend: Legend::new(&types, &modifiers),
            full,
            delta: full && requests["full"]["delta"] == true,
            range: requests["range"] == true || requests["range"].is_object(),
        };
        ((options.full || options.range) && !options.legend.types.is_empty()).then_some(options)
    }
}

impl Client {
    pub fn from_params(params: &Value) -> Self {
        let capabilities = &params["capabilities"];
        let document = &capabilities["textDocument"];
        let workspace = &capabilities["workspace"];
        let window = &capabilities["window"];
        let item = &document["completion"]["completionItem"];
        let resolved = strings(&item["resolveSupport"]["properties"]).unwrap_or_default();
        let signature = &document["signatureHelp"]["signatureInformation"];
        let synchronization = &document["synchronization"];
        let tokens = TokenOptions::negotiate(&document["semanticTokens"]);
        let pulls_diagnostics = document["diagnostic"].is_object();
        let refreshes = Refresh::ALL
            .into_iter()
            .filter(|refresh| workspace[refresh.capability()]["refreshSupport"] == true)
            .filter(|refresh| match refresh {
                Refresh::SemanticTokens => tokens.is_some(),
                Refresh::Diagnostic => pulls_diagnostics,
                _ => true,
            })
            .collect();
        Self {
            hover_markdown: prefers_markdown(&document["hover"]["contentFormat"]),
            completion_markdown: prefers_markdown(&item["documentationFormat"]),
            completion_snippets: item["snippetSupport"] == true,
            deferred_detail: resolved.contains(&"detail"),
            deferred_documentation: resolved.contains(&"documentation"),
            signature_markdown: prefers_markdown(&signature["documentationFormat"]),
            signature_label_offsets: signature["parameterInformation"]["labelOffsetSupport"]
                == true,
            hierarchical_symbols: document["documentSymbol"]["hierarchicalDocumentSymbolSupport"]
                == true,
            versioned_edits: workspace["workspaceEdit"]["documentChanges"] == true,
            diagnostic_versions: document["publishDiagnostics"]["versionSupport"] == true,
            related_information: document["publishDiagnostics"]["relatedInformation"] == true,
            diagnostic_tags: ["publishDiagnostics", "diagnostic"].iter().any(|kind| {
                let tags = document[kind]["tagSupport"]["valueSet"].as_array();
                tags.is_some_and(|tags| tags.contains(&json!(UNNECESSARY)))
            }),
            pulls_diagnostics,
            code_action_literals:
                document["codeAction"]["codeActionLiteralSupport"]["codeActionKind"]["valueSet"]
                    .is_array(),
            link_tooltips: document["documentLink"]["tooltipSupport"] == true,
            folds_lines_only: document["foldingRange"]["lineFoldingOnly"] == true,
            folding_limit: document["foldingRange"]["rangeLimit"]
                .as_u64()
                .and_then(|limit| usize::try_from(limit).ok()),
            file_operations: FILE_OPERATIONS
                .into_iter()
                .filter(|operation| workspace["fileOperations"][operation] == true)
                .collect(),
            creates_progress: window["workDoneProgress"] == true,
            server_status: capabilities["experimental"]["serverStatusNotification"] == true,
            shows_documents: window["showDocument"]["support"] == true,
            applies_edits: workspace["applyEdit"] == true,
            has_configuration: workspace["configuration"] == true,
            has_folders: workspace["workspaceFolders"] == true,
            registers_watchers: workspace["didChangeWatchedFiles"]["dynamicRegistration"] == true,
            save_includes_text: document["save"]["includeText"] == true,
            will_save: synchronization["willSave"] == true,
            will_save_wait_until: synchronization["willSaveWaitUntil"] == true,
            telemetry: params["initializationOptions"]["telemetry"] == true,
            refreshes,
            tokens,
        }
    }

    fn file_operation_filters(operation: &str) -> Value {
        let sources = json!({ "scheme": "file", "pattern": { "glob": "**/*.ag" } });
        let folders = json!({ "scheme": "file", "pattern": { "glob": "**", "matches": "folder" } });
        let manifests = json!({ "scheme": "file", "pattern": { "glob": "**/silver.toml" } });
        match operation {
            "willCreate" => json!({ "filters": [sources] }),
            "willRename" | "willDelete" => json!({ "filters": [sources, folders] }),
            _ => json!({ "filters": [sources, manifests] }),
        }
    }

    /// The result of `initialize`.
    pub fn server_capabilities(&self) -> Value {
        let progress = json!({ "workDoneProgress": true });
        let mut capabilities = json!({
            "positionEncoding": "utf-16",
            "workspace": {
                "workspaceFolders": { "supported": true, "changeNotifications": true },
                "executeCommandProvider": { "commands": crate::commands::COMMANDS },
            },
            "textDocumentSync": {
                "openClose": true,
                "change": 2,
                "save": if self.save_includes_text { json!({ "includeText": true }) } else { json!(true) },
            },
            "executeCommandProvider": { "commands": crate::commands::COMMANDS },
            "hoverProvider": true,
            "documentSymbolProvider": true,
            "workspaceSymbolProvider": progress,
            "documentLinkProvider": { "resolveProvider": false },
            "monikerProvider": true,
            "definitionProvider": true,
            "declarationProvider": true,
            "typeDefinitionProvider": true,
            "implementationProvider": progress,
            "referencesProvider": progress,
            "documentHighlightProvider": true,
            "linkedEditingRangeProvider": true,
            "renameProvider": { "prepareProvider": true, "workDoneProgress": true },
            "callHierarchyProvider": progress,
            "typeHierarchyProvider": progress,
            "documentFormattingProvider": true,
            "documentRangeFormattingProvider": { "rangesSupport": true },
            "documentOnTypeFormattingProvider": {
                "firstTriggerCharacter": "\n",
                "moreTriggerCharacter": ["}", ";"],
            },
            "foldingRangeProvider": true,
            "selectionRangeProvider": true,
            "inlayHintProvider": true,
            "inlineCompletionProvider": true,
            "codeLensProvider": { "resolveProvider": true },
            "signatureHelpProvider": { "triggerCharacters": ["(", ","] },
            "completionProvider": {
                "resolveProvider": true,
                "triggerCharacters": [".", ":", " ", "{", ",", "@"],
            },
        });
        if self.will_save {
            capabilities["textDocumentSync"]["willSave"] = json!(true);
        }
        if self.will_save_wait_until {
            capabilities["textDocumentSync"]["willSaveWaitUntil"] = json!(true);
        }
        for operation in &self.file_operations {
            capabilities["workspace"]["fileOperations"][operation] =
                Self::file_operation_filters(operation);
        }
        if self.code_action_literals {
            capabilities["codeActionProvider"] = json!({
                "codeActionKinds": crate::actions::KINDS,
                "workDoneProgress": true,
            });
        }
        if self.pulls_diagnostics {
            capabilities["diagnosticProvider"] = json!({
                "identifier": crate::diagnostics::SOURCE,
                "interFileDependencies": true,
                "workspaceDiagnostics": true,
                "workDoneProgress": true,
            });
        }
        if let Some(tokens) = &self.tokens {
            let mut provider = json!({ "legend": tokens.legend });
            if tokens.full {
                provider["full"] =
                    if tokens.delta { json!({ "delta": true }) } else { json!(true) };
            }
            if tokens.range {
                provider["range"] = json!(true);
            }
            capabilities["semanticTokensProvider"] = provider;
        }
        json!({
            "capabilities": capabilities,
            "serverInfo": { "name": "aglsp", "version": env!("CARGO_PKG_VERSION") },
        })
    }
}

/// Token kinds in legend order.
pub static TOKEN_TYPES: [SemanticTokenType; 17] = [
    SemanticTokenType::NAMESPACE,
    SemanticTokenType::TYPE,
    SemanticTokenType::STRUCT,
    SemanticTokenType::ENUM,
    SemanticTokenType::ENUM_MEMBER,
    SemanticTokenType::TYPE_PARAMETER,
    SemanticTokenType::PARAMETER,
    SemanticTokenType::VARIABLE,
    SemanticTokenType::PROPERTY,
    SemanticTokenType::FUNCTION,
    SemanticTokenType::METHOD,
    SemanticTokenType::MACRO,
    SemanticTokenType::KEYWORD,
    SemanticTokenType::COMMENT,
    SemanticTokenType::STRING,
    SemanticTokenType::NUMBER,
    SemanticTokenType::OPERATOR,
];
pub static TOKEN_MODIFIERS: [SemanticTokenModifier; 3] = [
    SemanticTokenModifier::DECLARATION,
    SemanticTokenModifier::DEFINITION,
    SemanticTokenModifier::READONLY,
];
