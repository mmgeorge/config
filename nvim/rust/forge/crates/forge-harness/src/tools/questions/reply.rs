use crate::tools::error::ToolContext;
pub(super) use forge_tools::questions::REPLY as NAME;

/// Reply to a clarification while leaving the question open.
pub(super) async fn execute(
    runtime: &mut crate::tools::runtime::ControlToolRuntime,
    invocation: crate::tools::ControlToolInvocation,
    _output: crate::provider::ProviderCompletion,
) -> crate::tools::ToolResult<crate::tools::ControlToolResult> {
    let action = crate::question::QuestionAction::Reply {
        message_id: invocation.arguments["message_id"]
            .as_str()
            .context("clarification message identity required")?
            .into(),
        text: invocation.arguments["text"]
            .as_str()
            .context("reply text required")?
            .into(),
    };
    super::state::apply(runtime, invocation, action).await
}
