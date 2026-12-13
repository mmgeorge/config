pub(super) use forge_tools::questions::WITHDRAW as NAME;

/// Withdraw a pending question under its recorded revision.
pub(super) async fn execute(
    runtime: &mut crate::tools::runtime::ControlToolRuntime,
    invocation: crate::tools::ControlToolInvocation,
    _output: crate::provider::ProviderCompletion,
) -> crate::tools::ToolResult<crate::tools::ControlToolResult> {
    if runtime.context.questions.is_none() {
        return Err(crate::tools::ToolError::MissingState(
            "question mutation owner is missing".into(),
        ));
    }
    let input: forge_tools::questions::Withdraw =
        crate::tools::invocation::decode_arguments(&invocation)?;
    super::state::apply(
        runtime,
        invocation,
        input.question_id,
        input.revision,
        crate::question::QuestionAction::Withdraw {
            reason: input.reason,
        },
    )
    .await
}
