use crate::session::tools::error::ToolContext;
pub(super) use forge_tools::plan::COMPLETE as NAME;

/// Execute plan_complete within the current turn authority.
pub(super) async fn execute(
    runtime: &mut crate::session::tools::runtime::ControlToolRuntime,
    invocation: crate::session::tools::ControlToolInvocation,
    _output: crate::session::provider::ProviderCompletion,
) -> crate::session::tools::ToolResult<crate::session::tools::ControlToolResult> {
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
        None,
        vec![forge_provider_api::permissions::PermissionTarget::Read {
            path: path.display().to_string(),
        }],
        "Read the implementation report",
    )
    .await?;
    let markdown = String::from_utf8(
        crate::session::planning::review_source::read_source(&path)
            .with_context(|| format!("Write the required report at {}", path.display()))?,
    )
    .map_err(crate::error::HarnessError::from)
    .context("implementation.md must be UTF-8")?;
    crate::session::tools::error::ensure!(
        !markdown.trim().is_empty(),
        "implementation.md is empty"
    );
    let scope = runtime
        .context
        .question_invocation
        .as_ref()
        .context("plan completion requires an authenticated invocation")?;
    let response = execution
        .send(
            scope,
            crate::session::planning::execution::ExecutionOperation::Complete { markdown },
        )
        .await?;
    runtime.terminal = true;
    let message = format!(
        "Execution report received for revision {}. End this turn so Harness can finalize.",
        response.revision()
    );
    runtime.completion = Some((invocation, message.clone()));
    Ok(crate::session::tools::ControlToolResult {
        effect: None,
        message,
    })
}
