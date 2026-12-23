pub(super) use forge_tools::questions::WITHDRAW as NAME;

/// Withdraw a pending question under its recorded revision.
pub(super) async fn execute(
    runtime: &mut crate::session::tools::runtime::ControlToolRuntime,
    invocation: crate::session::tools::ControlToolInvocation,
    _output: crate::session::provider::ProviderCompletion,
) -> crate::session::tools::ToolResult<crate::session::tools::ControlToolResult> {
    if runtime.context.questions.is_none() {
        return Err(crate::session::tools::ToolError::MissingState(
            "question mutation owner is missing".into(),
        ));
    }
    let input: forge_tools::questions::Withdraw =
        crate::session::tools::invocation::decode_arguments(&invocation)?;
    super::state::apply(
        runtime,
        invocation,
        input.question_id,
        input.revision,
        crate::session::questions::QuestionAction::Withdraw {
            reason: input.reason,
        },
    )
    .await
}
