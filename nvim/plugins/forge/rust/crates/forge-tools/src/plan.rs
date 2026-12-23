use crate::ControlToolDefinition;
use crate::schema::input_schema;
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};

pub const CAPTURE: &str = "plan_capture_file";
pub const COMPLETE: &str = "plan_complete";
pub const STATUS: &str = "plan_status";
pub const SUBMIT: &str = "plan_submit";

/// Identify plan operations a child may perform within the parent turn.
pub fn allows_child(name: &str) -> bool {
    matches!(name, STATUS | CAPTURE)
}

#[derive(Deserialize, Serialize, JsonSchema)]
#[schemars(deny_unknown_fields)]
pub struct Capture {
    pub path: String,
}

#[derive(Deserialize, Serialize, JsonSchema)]
#[schemars(deny_unknown_fields)]
pub struct Status {
    pub plan_id: String,
}

/// Request completion using the report in the active execution directory.
#[derive(Deserialize, Serialize, JsonSchema)]
#[schemars(deny_unknown_fields)]
pub struct Complete {}

#[derive(Deserialize, Serialize, JsonSchema)]
#[schemars(deny_unknown_fields)]
pub struct Submit {
    pub plan_id: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[schemars(with = "String")]
    pub reason: Option<String>,
}

#[derive(Deserialize, Serialize, JsonSchema)]
#[schemars(deny_unknown_fields)]
pub struct Replay {
    #[serde(flatten)]
    pub submission: Submit,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[schemars(with = "String")]
    pub authoring_snapshot: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[schemars(with = "ResolutionRemaining")]
    pub resolution_remaining: Option<std::time::Duration>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[schemars(with = "u64", range(min = 1))]
    pub expected_version: Option<u64>,
}

#[derive(JsonSchema, Serialize)]
#[schemars(deny_unknown_fields)]
struct ResolutionRemaining {
    secs: u64,
    #[schemars(range(max = 999_999_999))]
    nanos: u32,
}

/// Only Harness replay may set the trusted submission metadata.
#[derive(Clone, Copy)]
pub(crate) enum Submission {
    Replay,
    Provider,
}

/// List the plan tools in presentation order.
pub(crate) fn definitions(submission: Submission) -> Vec<ControlToolDefinition> {
    vec![submit(submission), complete(), status(), capture()]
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
        input_schema: input_schema::<Capture>(),
    }
}

/// Describe the accepted plan's completion request.
fn complete() -> ControlToolDefinition {
    ControlToolDefinition {
        name: COMPLETE,
        description: "Submit the required implementation.md execution report. Call with no arguments. Harness records differences from the accepted plan in the report. End the turn after success.",
        input_schema: input_schema::<Complete>(),
    }
}

/// Describe the plan_status tool and its accepted inputs.
fn status() -> ControlToolDefinition {
    ControlToolDefinition {
        name: STATUS,
        description: "Show the plan ID, planning directory and proposal files. Supply plan_id. Children can inspect the plan with ordinary file reads under docs/ and files/.",
        input_schema: input_schema::<Status>(),
    }
}

/// Describe the plan_submit tool and its accepted inputs.
fn submit(submission: Submission) -> ControlToolDefinition {
    ControlToolDefinition {
        name: SUBMIT,
        description: "Submit the planning directory for review. Supply plan_id and an optional reason. An amendment to the accepted contract requires a nonblank reason. Harness validates the draft and freezes the submitted revision. End the turn after successful submission.",
        input_schema: match submission {
            Submission::Provider => input_schema::<Submit>(),
            Submission::Replay => input_schema::<Replay>(),
        },
    }
}
