use crate::ControlToolDefinition;
use crate::schema::strict_object_input_schema;
use crate::schema::string_schema;
use serde_json::json;

pub const CAPTURE: &str = "plan_capture_file";
pub const COMPLETE: &str = "plan_complete";
pub const STATUS: &str = "plan_status";
pub const SUBMIT: &str = "plan_submit";

/// List the plan tools in presentation order.
pub(crate) fn definitions() -> Vec<ControlToolDefinition> {
    vec![submit(), complete(), status(), capture()]
}

/// Identify a tool owned by the plan family.
pub fn is_tool(name: &str) -> bool {
    [SUBMIT, COMPLETE, STATUS, CAPTURE].contains(&name)
}

/// Describe fixed-destination capture without exposing a caller-selected output path.
fn capture() -> ControlToolDefinition {
    ControlToolDefinition {
        name: CAPTURE,
        description: "Capture an existing repository-relative source or configuration file into the active planning directory's files/ tree at the same relative path. Supply only the source path, never a destination. Captures save trusted original source evidence; repeating capture preserves existing proposal edits and planned deletions. Call this before proposing any change to an existing file; never hand-write its proposal. Read the returned absolute proposal path, then edit it in place with your file-editing tool rather than shell commands. New repository files can be created directly under files/ without capture. Source proposals contain declarations, not executable bodies; configuration proposals contain complete contents.",
        input_schema: strict_object_input_schema(vec![("path", string_schema())], &["path"]),
    }
}

/// Describe the accepted plan's completion request.
fn complete() -> ControlToolDefinition {
    ControlToolDefinition {
        name: COMPLETE,
        description: "Submit the required implementation.md execution report. Call with no arguments first. If Harness returns plan deviations, fix them or retry with explanations grouping the current IDs by reason. End the turn after success.",
        input_schema: strict_object_input_schema(
            vec![(
                "explanations",
                serde_json::json!({
                    "type": "array",
                    "items": strict_object_input_schema(vec![
                        ("ids", serde_json::json!({"type":"array","items":string_schema(),"minItems":1})),
                        ("reason", string_schema()),
                    ], &["ids", "reason"])
                }),
            )],
            &[],
        ),
    }
}

/// Describe the plan_status tool and its accepted inputs.
fn status() -> ControlToolDefinition {
    ControlToolDefinition {
        name: STATUS,
        description: "Show the plan ID, editable directory, and proposal inventory. Supply plan_id.",
        input_schema: strict_object_input_schema(vec![("plan_id", string_schema())], &["plan_id"]),
    }
}

/// Describe the plan_submit tool and its accepted inputs.
fn submit() -> ControlToolDefinition {
    ControlToolDefinition {
        name: SUBMIT,
        description: "Submit the planning directory for review. Supply plan_id and an optional reason. An amendment to the accepted contract requires a nonblank reason. Harness validates the draft and freezes the submitted revision. End the turn after successful submission.",
        input_schema: strict_object_input_schema(
            vec![
                ("plan_id", string_schema()),
                ("reason", string_schema()),
                ("authoring_snapshot", string_schema()),
                (
                    "resolution_remaining",
                    json!({"type":"object","properties":{"secs":{"type":"integer","minimum":0},"nanos":{"type":"integer","minimum":0,"maximum":999999999}},"required":["secs","nanos"],"additionalProperties":false}),
                ),
                (
                    "expected_version",
                    json!({ "type": "integer", "minimum": 1 }),
                ),
            ],
            &["plan_id"],
        ),
    }
}
