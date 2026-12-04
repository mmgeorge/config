use crate::tools::ControlToolDefinition;
use crate::tools::error::ToolContext;
use crate::tools::schema::strict_object_input_schema;
use crate::tools::schema::string_schema;

pub(super) const NAME: &str = "plan_complete";

/// Describe the accepted plan's completion request.
pub(super) fn definition() -> ControlToolDefinition {
    ControlToolDefinition {
        name: NAME,
        description: "Request completion of the accepted plan after implementation. Available only during Implement. Returns any semantic differences that still need to be resolved.",
        input_schema: strict_object_input_schema(vec![("summary", string_schema())], &["summary"]),
    }
}

/// Execute plan_complete within the current turn authority.
pub(super) async fn execute(
    runtime: &mut crate::tools::runtime::ControlToolRuntime,
    invocation: crate::tools::ControlToolInvocation,
    _output: crate::provider::ProviderCompletion,
) -> crate::tools::ToolResult<crate::tools::ControlToolResult> {
    let identity = serde_json::to_string(&invocation)?;
    runtime.require_running_execution()?;
    let execution = runtime
        .context
        .execution
        .as_ref()
        .context("plan completion requires an active Implement task")?;
    let summary = invocation.arguments["summary"]
        .as_str()
        .context("completion requires a summary")?;
    let scope = runtime
        .context
        .question_invocation
        .as_ref()
        .context("plan completion requires an authenticated invocation")?;
    let response = execution
        .send(
            scope,
            crate::plan::execution::ExecutionOperation::Complete {
                summary: summary.into(),
            },
        )
        .await?;
    runtime.terminal = true;
    let message = format!(
        "Conformance matched revision {}. End this turn so Harness can finalize.",
        response["revision"]
    );
    runtime.completion = Some((identity, message.clone()));
    Ok(crate::tools::ControlToolResult {
        invocation: None,
        message,
    })
}
