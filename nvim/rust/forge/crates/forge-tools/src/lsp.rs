use crate::ControlToolDefinition;
pub mod rename;
pub mod request;
mod schema;
use serde_json::json;

pub const CALLS: &str = "lsp_calls";
pub const CONTEXT: &str = "lsp_context";
pub const DEFINITION: &str = "lsp_definition";
pub const DIAGNOSTICS: &str = "lsp_diagnostics";
pub const OVERVIEW: &str = "lsp_overview";
pub const PATHS: &str = "lsp_paths";
pub const REFERENCES: &str = "lsp_references";
pub const SYMBOL: &str = "lsp_rename_symbol";
pub const FILE: &str = "lsp_rename_file";
pub const SOURCE_SYMBOLS: &str = "lsp_source_symbols";
pub const STATUS: &str = "lsp_status";
pub const SYMBOLS: &str = "lsp_symbols";
pub const WORKSPACE_LIST: &str = "lsp_workspace_list";

/// Toolset name shared by every source-navigation tool; `toolsets` tests keep it in step.
pub(crate) const TOOLSET: &str = "lsp_*";

/// List source-navigation tools.
pub(crate) fn definitions() -> Vec<ControlToolDefinition> {
    let mut tools = vec![
        overview(),
        symbols(),
        source_symbols(),
        workspace_list(),
        definition(),
        context(),
        references(),
        calls(),
        paths(),
        diagnostics(),
        status(),
    ];
    tools.extend(rename());
    tools
}
/// Identify a source-navigation tool.
pub fn is_tool(name: &str) -> bool {
    if is_mutation(name) {
        return true;
    }
    [
        OVERVIEW,
        SYMBOLS,
        SOURCE_SYMBOLS,
        WORKSPACE_LIST,
        DEFINITION,
        CONTEXT,
        REFERENCES,
        CALLS,
        PATHS,
        DIAGNOSTICS,
        STATUS,
    ]
    .contains(&name)
}

/// Describe calls queries and their accepted inputs.
fn calls() -> ControlToolDefinition {
    let (mut properties, mut required) = schema::base_schema("calls");
    let fields = &mut properties;
    fields.insert(
        "direction".into(),
        json!({"type":"string","enum":["incoming","outgoing"]}),
    );
    required.push("direction");
    ControlToolDefinition {
        name: CALLS,
        description: "Find one level of incoming callers or outgoing callees. Returns a symbol tree with aligned \
                definition locations. The root is the selected symbol. Incoming children call the root. The root \
                calls outgoing children.",
        input_schema: json!({"type":"object","additionalProperties":false,"required":required,"properties":properties}),
    }
}

/// Describe context queries and their accepted inputs.
fn context() -> ControlToolDefinition {
    let (mut properties, required) = schema::base_schema("context");
    let fields = &mut properties;
    fields.insert("include".into(), json!({"type":"array","uniqueItems":true,"maxItems":4,"items":{"type":"string","enum":["references","callers","callees","implementations"]},"description":"Optional related signatures, at most five per relation, sharing the budget."}));
    fields.insert("start_line".into(), json!({"type":"integer","minimum":1,"description":"Continue at returned next_line, preserving the original target position."}));
    ControlToolDefinition {
        name: CONTEXT,
        description: "Read the containing declaration, source docs, and full body within token_budget. Optional \
                semantic relationships are signature summaries. Live unsaved source is included.",
        input_schema: json!({"type":"object","additionalProperties":false,"required":required,"properties":properties}),
    }
}

/// Describe definition queries and their accepted inputs.
fn definition() -> ControlToolDefinition {
    let (mut properties, required) = schema::base_schema("definition");
    let fields = &mut properties;
    fields.insert("kind".into(), json!({"type":"string","enum":["definition","type","implementation"],"default":"definition"}));
    ControlToolDefinition {
        name: DEFINITION,
        description: "Find a symbol's definition, its type declaration, or its implementations. Use a symbol name or \
                source position. Name lookup selects a declaration, while a position resolves that occurrence.",
        input_schema: json!({"type":"object","additionalProperties":false,"required":required,"properties":properties}),
    }
}

/// Describe diagnostics queries and their accepted inputs.
fn diagnostics() -> ControlToolDefinition {
    let (mut properties, required) = schema::base_schema("diagnostics");
    let fields = &mut properties;
    fields.insert("severity".into(), json!({"type":"string","enum":["all","error","warning","information","hint"],"default":"all"}));
    ControlToolDefinition {
        name: DIAGNOSTICS,
        description: "Use after edits for fast diagnostic checks. Refresh the named file, or changed files in the \
                selected workspace, then return all matching push and pull diagnostics from its language server. \
                Reports errors, warnings, information, and hints; request failures are explicit.",
        input_schema: json!({"type":"object","additionalProperties":false,"required":required,"properties":properties}),
    }
}

/// Describe overview queries and their accepted inputs.
fn overview() -> ControlToolDefinition {
    let (mut properties, required) = schema::base_schema("overview");
    let fields = &mut properties;
    fields.insert(
        "declaration_depth".into(),
        json!({"type":"integer","minimum":1,"maximum":8,"default":2}),
    );
    ControlToolDefinition {
        name: OVERVIEW,
        description: "Map public declarations, members, and methods under a directory. Tree-sitter supplies source \
                structure. Reuse returned positions with context and semantic tools.",
        input_schema: json!({"type":"object","additionalProperties":false,"required":required,"properties":properties}),
    }
}

/// Describe paths queries and their accepted inputs.
fn paths() -> ControlToolDefinition {
    let (mut properties, mut required) = schema::base_schema("paths");
    let fields = &mut properties;
    let target = json!({"type":"object","additionalProperties":false,"properties":{
                    "path":{"type":"string","minLength":1},
                    "symbol":{"type":"string","minLength":1},
                    "line":{"type":"integer","minimum":1},"column":{"type":"integer","minimum":1}
                },"description":"Use a symbol, optionally scoped to a file, or a file/line/column occurrence. A file/line/symbol selects a unique spelling on that line."});
    fields.remove("path");
    fields.insert("from".into(), target.clone());
    fields.insert("to".into(), target);
    fields.insert("max_depth".into(), json!({"type":"integer","minimum":1,"maximum":8,"default":5,"description":"Maximum call edges in a returned path."}));
    fields.insert(
        "max_paths".into(),
        json!({"type":"integer","minimum":1,"maximum":10,"default":3}),
    );
    fields.insert("max_requests".into(), json!({"type":"integer","minimum":2,"maximum":128,"default":64,"description":"Maximum native LSP requests for the entire search, including endpoint lookup."}));
    required.extend(["from", "to"]);
    ControlToolDefinition {
        name: PATHS,
        description: "Find bounded static call paths from one symbol to another. Returns complete aligned symbol trees. \
                Cycles are excluded. Partial searches are explicit. This does not prove runtime reachability.",
        input_schema: json!({"type":"object","additionalProperties":false,"required":required,"properties":properties}),
    }
}

/// Describe references queries and their accepted inputs.
fn references() -> ControlToolDefinition {
    let (mut properties, required) = schema::base_schema("references");
    let fields = &mut properties;
    fields.insert(
        "include_declaration".into(),
        json!({"type":"boolean","default":false}),
    );
    ControlToolDefinition {
        name: REFERENCES,
        description: "Find semantic uses, grouped by file and enclosing signature, with one source line before and \
                after each occurrence. Matching rows use >.",
        input_schema: json!({"type":"object","additionalProperties":false,"required":required,"properties":properties}),
    }
}

/// Describe symbol and resource renames without exposing arbitrary server commands.
fn rename() -> Vec<ControlToolDefinition> {
    let (mut fields, _) = schema::base_schema("definition");
    fields.remove("limit");
    fields.remove("offset");
    fields.remove("token_budget");
    fields.insert("new_name".into(), json!({"type":"string","minLength":1}));
    vec![
        ControlToolDefinition {
            name: SYMBOL,
            description: "Rename a symbol using its language server. Accepts the same exact target selectors as lsp_definition. Applies all returned text and file operations to disk. Requires existing write permission for every affected path; fails without prompting on denied access or unsaved affected buffers.",
            input_schema: json!({"type":"object","additionalProperties":false,"required":["workspace","new_name"],"properties":fields}),
        },
        ControlToolDefinition {
            name: FILE,
            description: "Move a file or directory and update references using language servers. Requires willRenameFiles support, a vacant destination, existing read/write permission on all affected paths, and clean affected buffers. No permission prompts or plain filesystem fallback.",
            input_schema: json!({"type":"object","additionalProperties":false,"required":["workspace","old_path","new_path"],"properties":{
                "workspace":schema::workspace_schema(),"old_path":{"type":"string","minLength":1},"new_path":{"type":"string","minLength":1}
            }}),
        },
    ]
}
/// Identify workspace-mutating LSP tools independently of read-only queries.
pub fn is_mutation(name: &str) -> bool {
    matches!(name, SYMBOL | FILE)
}
/// Describe source_symbols queries and their accepted inputs.
fn source_symbols() -> ControlToolDefinition {
    let (mut properties, required) = schema::base_schema("source_symbols");
    properties.remove("scope");
    let fields = &mut properties;
    fields.insert("query".into(), json!({"type":"string","minLength":1,"description":"Optional source declaration name filter."}));
    ControlToolDefinition {
        name: SOURCE_SYMBOLS,
        description: "Search parsed source declarations without starting an LSP.",
        input_schema: json!({"type":"object","additionalProperties":false,"required":required,"properties":properties}),
    }
}

/// Describe status queries and their accepted inputs.
fn status() -> ControlToolDefinition {
    let (properties, required) = schema::base_schema("status");

    ControlToolDefinition {
        name: STATUS,
        description: "Inspect project language servers, roots, readiness, and supported capabilities. Normal queries \
                already wait for initialization.",
        input_schema: json!({"type":"object","additionalProperties":false,"required":required,"properties":properties}),
    }
}

/// Describe symbols queries and their accepted inputs.
fn symbols() -> ControlToolDefinition {
    let (mut properties, mut required) = schema::base_schema("symbols");
    required.push("query");
    let fields = &mut properties;
    fields.insert("query".into(), json!({"type":"string","minLength":1,"description":"Symbol name query sent to the single selected workspace LSP."}));
    ControlToolDefinition {
        name: SYMBOLS,
        description: "Search one manifest-selected language server for symbols. Returns signatures, hierarchy, and reusable \
                identifier positions, without bodies.",
        input_schema: json!({"type":"object","additionalProperties":false,"required":required,"properties":properties}),
    }
}

/// Describe workspace_list queries and their accepted inputs.
fn workspace_list() -> ControlToolDefinition {
    let (properties, required) = schema::base_schema("workspace_list");

    ControlToolDefinition {
        name: WORKSPACE_LIST,
        description: "List authorized project directories and language keys (rust, typescript, lua) for workspace selection without starting language servers.",
        input_schema: json!({"type":"object","additionalProperties":false,"required":required,"properties":properties}),
    }
}

#[cfg(test)]
mod tests {
    /// Keep every semantic tool and both renames on the same public selector schema.
    #[test]
    fn every_semantic_schema_uses_project_selection() {
        for definition in super::definitions() {
            let selection = &definition.input_schema["properties"]["workspace"];
            if matches!(
                definition.name,
                "lsp_overview" | "lsp_source_symbols" | "lsp_workspace_list"
            ) {
                assert!(
                    selection.is_null(),
                    "{} unexpectedly accepts workspace",
                    definition.name
                );
            } else {
                assert_eq!(
                    selection,
                    &super::schema::workspace_schema(),
                    "{} has a different selector",
                    definition.name
                );
            }
        }
    }
}
