pub(super) use forge_tools::goals::COMPLETE as NAME;

/// Execute goals_complete within the current turn authority.
pub(super) async fn execute(
    runtime: &mut crate::session::tools::runtime::ControlToolRuntime,
    _invocation: crate::session::tools::ControlToolInvocation,
    output: crate::session::provider::ProviderCompletion,
) -> crate::session::tools::ToolResult<crate::session::tools::ControlToolResult> {
    let control = output.goal_control.ok_or_else(|| {
        crate::session::tools::ToolError::Rejected("goal control requires an admitted task".into())
    })?;
    crate::session::tools::error::ensure!(
        !control.message.trim().is_empty(),
        "goal control requires a nonempty summary"
    );
    runtime.terminal = true;
    Ok(crate::session::tools::ControlToolResult {
        effect: Some(crate::session::tools::runtime::ControlEffect::Goal(control)),
        message: "Completion requested. Finish this turn so Harness can resolve the request at exchange close.".into(),
    })
}

/// Decode the tool's replayable completion fields.
pub(super) fn record(
    invocation: &crate::session::tools::ControlToolInvocation,
    output: &mut crate::session::provider::ProviderCompletion,
) -> crate::session::tools::ToolResult<()> {
    let input: forge_tools::goals::Completion =
        crate::session::tools::invocation::decode_arguments(invocation)?;
    if let Some(permit) = &invocation.task_permit {
        output.goal_control = Some(crate::session::goals::GoalControl {
            request_id: format!(
                "goal:{}:{}",
                permit.revision().as_str(),
                invocation
                    .call_id
                    .as_ref()
                    .map(|id| id.as_str())
                    .unwrap_or("legacy")
            ),
            permit: permit.clone(),
            termination: crate::session::goals::GoalTermination::Complete,
            message: input.summary,
            refusal: None,
        });
    }
    Ok(())
}
