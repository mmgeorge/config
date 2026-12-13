use crate::tools::error::ToolContext;
pub(super) use forge_tools::plan::COMPLETE as NAME;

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
    let path = runtime
        .context
        .plan_authoring
        .as_ref()
        .and_then(|scope| scope.report_directory())
        .context("the execution has no report directory")?
        .join("implementation.md");
    super::capture::authorize(
        runtime,
        vec![forge_provider_api::permissions::PermissionTarget::Read {
            path: path.display().to_string(),
        }],
        "Read the implementation report",
    )
    .await?;
    let markdown = String::from_utf8(
        crate::plan::review_source::read_source(&path)
            .with_context(|| format!("Write the required report at {}", path.display()))?,
    )
    .map_err(anyhow::Error::from)
    .context("implementation.md must be UTF-8")?;
    crate::tools::error::ensure!(!markdown.trim().is_empty(), "implementation.md is empty");
    let input: forge_tools::plan::Complete =
        crate::tools::invocation::decode_arguments(&invocation)?;
    let explanations = input
        .explanations
        .into_iter()
        .map(
            |explanation| crate::plan::implementation_report::Explanation {
                ids: explanation.ids,
                reason: explanation.reason,
            },
        )
        .collect();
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
