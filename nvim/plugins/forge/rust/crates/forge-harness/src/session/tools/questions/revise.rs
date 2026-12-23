use crate::session::tools::error::ToolContext;
pub(super) use forge_tools::questions::REVISE as NAME;

/// Revise question text while retaining its answer-delivery behavior.
pub(super) async fn execute(
    runtime: &mut crate::session::tools::runtime::ControlToolRuntime,
    invocation: crate::session::tools::ControlToolInvocation,
    _output: crate::session::provider::ProviderCompletion,
) -> crate::session::tools::ToolResult<crate::session::tools::ControlToolResult> {
    let controller = runtime
        .context
        .questions
        .as_ref()
        .context("question revision requires a session question controller")?;
    let input: forge_tools::questions::Revise =
        crate::session::tools::invocation::decode_arguments(&invocation)?;
    let requirement = controller
        .snapshot()?
        .questions
        .iter()
        .find(|question| question.id.as_str() == input.question_id)
        .context("question does not belong to this session")?
        .requirement;
    let draft = crate::session::questions::QuestionDraft::from_input(input.draft, requirement);
    super::state::apply(
        runtime,
        invocation,
        input.question_id,
        input.revision,
        crate::session::questions::QuestionAction::Revise { draft },
    )
    .await
}
