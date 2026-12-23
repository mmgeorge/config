pub(super) use forge_tools::questions::REPLY as NAME;

/// Reply to a clarification while leaving the question open.
pub(super) async fn execute(
    runtime: &mut crate::session::tools::runtime::ControlToolRuntime,
    invocation: crate::session::tools::ControlToolInvocation,
    _output: crate::session::provider::ProviderCompletion,
) -> crate::session::tools::ToolResult<crate::session::tools::ControlToolResult> {
    let input: forge_tools::questions::Reply =
        crate::session::tools::invocation::decode_arguments(&invocation)?;
    super::state::apply(
        runtime,
        invocation,
        input.question_id,
        input.revision,
        crate::session::questions::QuestionAction::Reply {
            message_id: input.message_id,
            text: input.text,
        },
    )
    .await
}
