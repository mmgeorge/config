pub(super) use forge_tools::questions::REPLY as NAME;

/// Reply to a clarification while leaving the question open.
pub(super) async fn execute(
    runtime: &mut crate::tools::runtime::ControlToolRuntime,
    invocation: crate::tools::ControlToolInvocation,
    _output: crate::provider::ProviderCompletion,
) -> crate::tools::ToolResult<crate::tools::ControlToolResult> {
    let input: forge_tools::questions::Reply =
        crate::tools::invocation::decode_arguments(&invocation)?;
    super::state::apply(
        runtime,
        invocation,
        input.question_id,
        input.revision,
        crate::question::QuestionAction::Reply {
            message_id: input.message_id,
            text: input.text,
        },
    )
    .await
}
