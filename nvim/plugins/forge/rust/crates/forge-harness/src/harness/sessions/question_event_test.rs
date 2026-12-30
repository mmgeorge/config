use crate::session::timeline::SharedTimeline;
use {
  crate::session::questions::SessionQuestions,

};
use super::*;

/// Start a session that can process questions without a native provider.
pub(super) async fn question_session() -> Result<(tempfile::TempDir, Arc<SessionHandle>)> {
  let root = tempfile::tempdir()?;
  let live = crate::session::test::initialize(mock_session(root.path(), "question-events"))?;
  let handle = SessionHandle::start(live);
  Ok((root, handle))
}

/// Admit an unfinished root exchange to the session timeline used by question
/// intake.
pub(super) async fn fixture() -> Result<(tempfile::TempDir, Arc<SessionHandle>, String)> {
  let (root, handle) = question_session().await?;
  let session = handle.context.view.session_id();
  let exchange = crate::session::Exchange {
    finalization_error: None,
    collection: None,
    cancellation_requested: false,
    stop_unrecorded_provider_work: false,
    check_scope_id: None,
    input_message_id: None,
    provider_retry: None,
    agent_id: forge_provider_api::identity::primary_agent_id(session),
    id: "1".into(),
    session_id: session.into(),
    ordinal: 1,
    prompt: "Clarify the workspace".into(),
    opening: crate::session::ExchangeOpening::user_text("Clarify the workspace".into()),
    opening_access_label: None,
    approval_mode: None,
    phase: crate::session::ExchangePhase::Running,
    checkpoint_before: None,
    checkpoint_after: None,
    checkpoint_diff_text: None,
    provider_checkpoint_id: None,
    approval_resolution: Vec::new(),
    host_file_changes: Vec::new(),
    check_setup: false,
    turn: Vec::new(),
    turn_by_invocation: Default::default(),
    created_at_ms: 1,
    tool_counter: Default::default(),
    content_index: Default::default(),
    entry: Default::default(),
    node_list: Default::default(),
    metrics: Default::default(),
    comment: Vec::new(),
    closed_input_consumption: Vec::new(),
    awaiting_input: false,
    clock: crate::session::ExchangeClock::Paused { elapsed_ms: 0 },
  };
  let mut store = HistoryStore::open(&handle.context.view.data_root)?;
  store.save_exchange_opening(&exchange)?;
  let id = exchange.id.clone();
  handle
    .get::<SharedTimeline>()
    .update(|timeline| {
      timeline.update_live_with_questions(
        Some(&mut Arc::new(exchange)),
        crate::session::phase::SessionPhase::Idle,
        false,
        None,
      )
    })?;
  Ok((root, handle, id))
}

/// Build a tool context with the session's questions, event sender and task
/// access.
pub(super) fn context(
  handle: &Arc<SessionHandle>,
  exchange: &str,
) -> crate::session::tools::ToolContext {
  let mut context =
    crate::session::tools::ToolContext::inactive(crate::session::provider::PromptMode::Chat);
  context.bind_test_session(
    handle.context.view.session.clone(),
    handle.get::<crate::session::command_records::CommandRecords>(),
  );
  context.questions = Some(handle.get::<SessionQuestions>().clone());
  context.question_events = Some(handle.sender.question_events());
  context.question_exchange_id = Some(exchange.into());
  context
}

/// Capture immutable creation input before async intake so a replacement task
/// cannot retarget it.
pub(super) fn creation(
  context: &crate::session::tools::ToolContext,
  exchange: &str,
  operation: &str,
) -> Result<crate::session::QuestionCreation> {
  Ok(crate::session::QuestionCreation::new(
    crate::session::QuestionOperationId::new(operation.into())?,
    exchange.into(),
    None,
    vec![crate::session::questions::QuestionDraft {
      header: "Scope".into(),
      question: "Which scope?".into(),
      requirement: crate::session::questions::QuestionRequirement::Optional,
      options: Vec::new(),
    }],
    crate::session::QuestionCreationOrigin::Workflow,
    context.callback_permit().unwrap(),
  )?)
}

#[tokio::test]
async fn question_intake_rejects_a_callback_from_another_opening() -> Result<()> {
  use crate::session::QuestionEventError;

  let (_root, handle, exchange) = fixture().await?;
  let earlier_opening = Arc::default();
  let mut context = context(&handle, &exchange);
  context.bind_test_session(handle.context.view.session.clone(), &earlier_opening);
  let result = handle
    .sender
    .question_events()
    .begin_wait(creation(&context, &exchange, "earlier-wait")?)
    .await;
  assert!(matches!(result, Err(QuestionEventError::ForeignScope)));
  handle.finish_session_task().await?;
  Ok(())
}
