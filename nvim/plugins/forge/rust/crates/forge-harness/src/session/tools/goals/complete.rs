pub(super) use forge_tools::goals::COMPLETE as NAME;

/// Execute goals_complete within the current turn authority.
pub(super) async fn execute(
    runtime: &mut crate::session::tools::runtime::ControlToolRuntime,
    invocation: crate::session::tools::ControlToolInvocation,
) -> crate::session::tools::ToolResult<crate::session::tools::ControlToolResult> {
    let input: forge_tools::goals::Completion =
        crate::session::tools::invocation::decode_arguments(&invocation)?;
    let control = super::catalog::terminal_control(
        invocation,
        crate::session::goals::GoalTermination::Complete,
        input.summary,
    )?;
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
