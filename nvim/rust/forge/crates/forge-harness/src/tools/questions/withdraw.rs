use crate::tools::error::ToolContext;
pub(super) use forge_tools::questions::WITHDRAW as NAME;

/// Withdraw a pending question under its recorded revision.
pub(super) async fn execute(
    runtime: &mut crate::tools::runtime::ControlToolRuntime,
    invocation: crate::tools::ControlToolInvocation,
    _output: crate::provider::ProviderCompletion,
) -> crate::tools::ToolResult<crate::tools::ControlToolResult> {
    if runtime.context.questions.is_some() {
        let reason = invocation.arguments["reason"]
            .as_str()
            .context("withdrawal reason required")?
            .into();
        return super::state::apply(
            runtime,
            invocation,
            crate::question::QuestionAction::Withdraw { reason },
        )
        .await;
    }

    Err(crate::tools::ToolError::MissingState(
        "question mutation owner is missing".into(),
    ))
}
