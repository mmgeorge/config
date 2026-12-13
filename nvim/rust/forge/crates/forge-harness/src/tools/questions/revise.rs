use crate::tools::error::ToolContext;
pub(super) use forge_tools::questions::REVISE as NAME;

/// Revise question text while retaining its answer-delivery behavior.
pub(super) async fn execute(
    runtime: &mut crate::tools::runtime::ControlToolRuntime,
    invocation: crate::tools::ControlToolInvocation,
    _output: crate::provider::ProviderCompletion,
) -> crate::tools::ToolResult<crate::tools::ControlToolResult> {
    let controller = runtime
        .context
        .questions
        .as_ref()
        .context("question revision requires a session question controller")?;
    let mut draft: crate::question::QuestionDraft =
        serde_json::from_value(invocation.arguments["draft"].clone())?;
    draft.requirement = controller
        .snapshot()?
        .questions
        .iter()
        .find(|question| Some(question.id.as_str()) == invocation.arguments["question_id"].as_str())
        .context("question does not belong to this session")?
        .requirement;
    super::state::apply(
        runtime,
        invocation,
        crate::question::QuestionAction::Revise { draft },
    )
    .await
}
