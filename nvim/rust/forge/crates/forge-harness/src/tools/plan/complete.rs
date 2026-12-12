use crate::tools::ControlToolDefinition;
use crate::tools::error::ToolContext;
use crate::tools::schema::strict_object_input_schema;
use crate::tools::schema::string_schema;

pub(super) const NAME: &str = "plan_complete";

/// Describe the accepted plan's completion request.
pub(super) fn definition() -> ControlToolDefinition {
    ControlToolDefinition {
        name: NAME,
        description: "Submit the required implementation.md execution report. Call with no arguments first. If Harness returns plan deviations, fix them or retry with explanations grouping the current IDs by reason. End the turn after success.",
        input_schema: strict_object_input_schema(
            vec![("explanations", serde_json::json!({
                "type": "array",
                "items": strict_object_input_schema(vec![
                    ("ids", serde_json::json!({"type":"array","items":string_schema(),"minItems":1})),
                    ("reason", string_schema()),
                ], &["ids", "reason"])
            }))],
            &[],
        ),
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
    let path = runtime.context.plan_authoring.as_ref()
        .and_then(|scope| scope.report_directory())
        .context("the execution has no report directory")?
        .join("implementation.md");
    super::capture::authorize(
        runtime,
        vec![forge_provider_api::permissions::PermissionTarget::Read {
            path: path.display().to_string(),
        }],
        "Read the implementation report",
    ).await?;
    let markdown = String::from_utf8(
        crate::plan::review_source::read_source(&path)
            .with_context(|| format!("Write the required report at {}", path.display()))?,
    ).map_err(anyhow::Error::from).context("implementation.md must be UTF-8")?;
    crate::tools::error::ensure!(!markdown.trim().is_empty(), "implementation.md is empty");
    let explanations = invocation.arguments.get("explanations")
        .map(|value| serde_json::from_value(value.clone()))
        .transpose()?.unwrap_or_default();
    let scope = runtime
        .context
        .question_invocation
        .as_ref()
        .context("plan completion requires an authenticated invocation")?;
    let response = execution
        .send(
            scope,
            crate::plan::execution::ExecutionOperation::Complete {
                markdown,
                explanations,
            },
        )
        .await?;
    if response["status"] == "explanations_required" {
        return Ok(crate::tools::ControlToolResult {
            invocation: None,
            message: response.to_string(),
        });
    }
    runtime.terminal = true;
    let message = format!(
        "Execution report received for revision {}. End this turn so Harness can finalize.",
        response["revision"]
    );
    runtime.completion = Some((identity, message.clone()));
    Ok(crate::tools::ControlToolResult {
        invocation: None,
        message,
    })
}
