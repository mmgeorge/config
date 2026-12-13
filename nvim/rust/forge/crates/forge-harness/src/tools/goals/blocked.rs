pub(super) use forge_tools::goals::BLOCKED as NAME;

/// Execute goals_blocked within the current turn authority.
pub(super) async fn execute(
    runtime: &mut crate::tools::runtime::ControlToolRuntime,
    _invocation: crate::tools::ControlToolInvocation,
    output: crate::provider::ProviderCompletion,
) -> crate::tools::ToolResult<crate::tools::ControlToolResult> {
    let control = output.goal_control.ok_or_else(|| {
        crate::tools::ToolError::Rejected("goal control requires an admitted task".into())
    })?;
    crate::tools::error::ensure!(
        !control.message.trim().is_empty(),
        "goal control requires a nonempty reason"
    );
    runtime.terminal = true;
    Ok(crate::tools::ControlToolResult {
        effect: Some(crate::tools::runtime::ControlEffect::Goal(control)),
        message: "Blocking requested. Finish this turn so Harness can resolve the request at exchange close.".into(),
    })
}

/// Decode the tool's replayable completion fields.
pub(super) fn record(
    invocation: &crate::tools::ControlToolInvocation,
    output: &mut crate::provider::ProviderCompletion,
) -> crate::tools::ToolResult<()> {
    let input: forge_tools::goals::Blockage =
        crate::tools::invocation::decode_arguments(invocation)?;
    if let Some(permit) = &invocation.task_permit {
        output.goal_control = Some(crate::goal::GoalControl {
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
            termination: crate::goal::GoalTermination::Blocked,
            message: input.reason,
            refusal: None,
        });
    }
    Ok(())
}
