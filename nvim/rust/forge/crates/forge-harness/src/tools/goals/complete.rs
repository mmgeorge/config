pub(super) use forge_tools::goals::COMPLETE as NAME;

/// Execute goals_complete within the current turn authority.
pub(super) async fn execute(
    runtime: &mut crate::tools::runtime::ControlToolRuntime,
    invocation: crate::tools::ControlToolInvocation,
    _output: crate::provider::ProviderCompletion,
) -> crate::tools::ToolResult<crate::tools::ControlToolResult> {
    crate::tools::error::ensure!(
        invocation.arguments["summary"]
            .as_str()
            .is_some_and(|text| !text.trim().is_empty()),
        "goal control requires a nonempty summary"
    );
    runtime.terminal = true;
    Ok(crate::tools::ControlToolResult {
        invocation: Some(invocation),
        message: "Completion requested. Finish this turn so Harness can resolve the request at exchange close.".into(),
    })
}

/// Decode the tool's replayable completion fields.
pub(super) fn record(
    invocation: &crate::tools::ControlToolInvocation,
    output: &mut crate::provider::ProviderCompletion,
) -> crate::tools::ToolResult<()> {
    let input = <forge_tools::goals::Completion as serde::Deserialize>::deserialize(
        invocation.arguments.as_ref(),
    )?;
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
            termination: crate::goal::GoalTermination::Complete,
            message: input.summary,
            refusal: None,
        });
    }
    Ok(())
}
