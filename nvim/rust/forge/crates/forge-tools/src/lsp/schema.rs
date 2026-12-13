use crate::schema::{Properties, Schema, choices, input_schema, integer, nonempty};

/// Describe the project selector shared by every semantic tool.
pub(super) fn workspace_schema() -> Schema {
    Schema::Generated(input_schema::<super::request::WorkspaceSelectionWire>())
}
/// Build common source-query fields; each tool adds its own options.
pub(super) fn base_schema(operation: &str) -> (Properties, Vec<&'static str>) {
    let position = matches!(operation, "definition" | "context" | "references" | "calls");
    let mut properties = Properties::from([(
        "path",
        nonempty().describe("Session-repository-relative or authorized absolute path; not relative to workspace.path."),
    )]);
    let fields = &mut properties;
    let required = if matches!(
        operation,
        "overview" | "source_symbols" | "workspace_list" | "context"
    ) {
        Vec::new()
    } else {
        vec!["workspace"]
    };
    if !matches!(operation, "overview" | "source_symbols" | "workspace_list") {
        fields.insert("workspace", workspace_schema());
    }
    if position {
        fields.insert(
            "line",
            integer(Some(1), None, None).describe("One-based source line from a tool result."),
        );
        fields.insert(
            "column",
            integer(Some(1), None, None)
                .describe("One-based Unicode code-point column of the symbol."),
        );
        fields.insert("symbol", nonempty().describe("Exact short or qualified name. With line, locate its spelling on that line. Ambiguity returns candidates."));
    }
    if operation != "status" {
        fields.insert(
            "token_budget",
            integer(Some(1), Some(8000), Some(2000))
                .describe("Estimated output tokens, not an exact model tokenizer count."),
        );
    }
    if !matches!(operation, "context" | "status" | "paths") {
        fields.insert(
            "limit",
            integer(Some(1), None, Some(20)).describe(
                "Requested maximum result count. Output budget and pagination still apply.",
            ),
        );
        fields.insert(
            "offset",
            integer(Some(0), None, Some(0))
                .describe("Use returned next_offset. Each page queries current source."),
        );
    }
    if matches!(operation, "overview" | "source_symbols") {
        fields.insert(
            "depth",
            integer(Some(0), Some(8), Some(2))
                .describe("Directory levels below path. Zero reads immediate files."),
        );
        fields.insert(
            "visibility",
            choices(
                &["all", "public", "internal", "private"],
                Some(if operation == "overview" {
                    "public"
                } else {
                    "all"
                }),
            ),
        );
    }
    if matches!(operation, "symbols" | "references" | "calls" | "paths") {
        fields.insert("scope", choices(&["workspace", "all"], Some("workspace")));
    }

    (properties, required)
}
