//! Dispatch an editor request to its running session.

use {
  crate::session::checks::CheckSupervisor,
  crate::session::input::SessionInputQueue,
  crate::session::name::SessionName,
  crate::session::provider::SessionProvider,
  crate::session::provider::approval::Approvals,

};
use {
  super::*,
  crate::{
    error::{Context, Result, ensure},
    history::{ReadStore, writer::HistoryWriter},
    protocol::{
      approval::{Resolution, Resolve},
      rollback::RestorePreview,
      session::{RecordPrompt, RecordedPrompt},
      settings::{DeleteCheck, ListMcp},
    },
    session::{
      capabilities::CapabilityMenu,
      checkpoints::RestoreJournal,
      checks::Catalog,
      provider::{self, McpDefinition, ProviderModel, SkillDefinition},
    },
  },
  forge_provider_api::catalog::{InstructionSelection, InstructionSource},
  serde::Deserialize,
  std::{path::Path, sync::Arc, time::Duration},
};

#[derive(Deserialize)]
struct PreviewPage {
  preview_id: String,
  #[serde(default, deserialize_with = "advisory")]
  offset: u64,
}

/// Execute an editor operation after its session and command identity are validated.
pub(super) async fn respond(
  handle: &Arc<SessionHandle>,
  registry: &SessionRegistry,
  syntax: &Arc<SourceAnalysis>,
  method: RuntimeMethod,
  mut request: Request,
  question: Option<QuestionPayload>,
  sink: &outbound::Sender,
  turn: crate::session::RequestTurn,
) -> Result<Option<CommandOutput>> {
  use {
    crate::{
      protocol::lsp::{Accepted, Analyze, Authorize, Respond},
      session::tasks::command::{SessionCommand, TaskRoute},
    },
    command::{CommandMessage::*, requested_action},
    RuntimeMethod::*,
  };
  let retain_active = || -> Result<()> {
    registry.retain_client_sink(sink);
    ensure!(!handle.input_stopping.load(Ordering::Acquire), SessionUnavailableError::Closing);
    Ok(())
  };
  let start_unordered = |turn| {
    drop(turn);
    retain_active()
  };
  let attach_read = |turn| {
    start_unordered(turn)?;
    handle.attach_input(sink)
  };
  if let Some(question) = question {
    retain_active()?;
    handle.attach_input(sink)?;
    return respond_question(handle, question, turn).await.map(Some);
  }
  let view = &handle.context.view;
  let session = view.session_id();
  let lsp = &registry.runtime.lsp;
  let mut review = None;
  let prepare_plan_task = |route, review: &mut _| -> Result<_> {
    *review = task_state::CapturedReview::capture(handle, &request)?;
    Ok(Task(SessionCommand::parse_request(&request, route)?))
  };
  let message = match method {
    SessionCommandApply => {
      let action = requested_action(&request).context("task action is required")?;
      let decoder = serde::de::value::StrDeserializer::<serde::de::value::Error>::new(action);
      let route = TaskRoute::deserialize(decoder)?;
      ensure!(!matches!(route, TaskRoute::Other), "unsupported session task action");
      Task(SessionCommand::parse_request(&request, route)?)
    },
    SessionTurnCancel => Stop(cancellation::decode_stop(&request)?),
    SessionTurnInterrupt => Interrupt(cancellation::decode_id(&request)?),
    SessionPermissionSet => {
      Configure(configuration::NativeConfiguration::decode(&request, ConfigurationAction::Permission)?)
    },
    SessionConfigure => {
      Configure(configuration::NativeConfiguration::decode(&request, ConfigurationAction::Configure)?)
    },
    SessionCheckEditingSet | SessionTuiTestToggle => {
      Local(configuration::decode_local(&request, method)?)
    },
    SessionCompact => Compact(compaction::decode_command(&request)?),
    SessionExchangeRollbackPrepare | SessionExchangeRollbackApply => {
      Rollback(rollback::RollbackRequest::decode(method, &request)?)
    },
    SessionExchangeRecovery => match requested_action(&request) {
      Some("continue") => Rollback(rollback::RollbackRequest::recover(&request, false)?),
      Some("undo") => Rollback(rollback::RollbackRequest::recover(&request, true)?),
      action => {
        attach_read(turn)?;
        ensure!(matches!(action, None | Some("status")), "unknown restore recovery action");
        let store = ReadStore::current(&view.data_root)?;
        return reply(RestoreJournal::status(&store.objects, session)?);
      },
    },
    SessionQuestionContinue => Continue(request.decode_params()?),
    SessionPlanEntityRename | SessionPlanTestDelete | SessionPlanCheckUpdate => {
      review = task_state::CapturedReview::capture(handle, &request)?;
      EditPlan(task_state::PlanEditMessage::decode(method, &request)?)
    },
    SessionPlanAccept => prepare_plan_task(TaskRoute::Execute, &mut review)?,
    SessionPlanChangesRequest => prepare_plan_task(TaskRoute::RequestChanges, &mut review)?,
    SessionPlanCancel => prepare_plan_task(TaskRoute::CancelPlan, &mut review)?,
    SessionInputApply => {
      registry.retain_client_sink(sink);
      return handle.input_request(request.take_params()?, sink, turn).await.map(Some);
    },
    SessionStateGet => {
      registry.retain_client_sink(sink);
      drop(turn);
      reconnect::respond(handle, request, sink).await?;
      return Ok(None);
    },
    SessionQuestionAnswer => {
      retain_active()?;
      handle.attach_input(sink)?;
      ensure!(request.params.get("target").is_some(), "unsupported session operation session.active.question.answer");
      return respond_plan_answer(handle, request, turn).await.map(Some);
    },
    SessionProviderUsageGet => {
      start_unordered(turn)?;
      return handle.provider_usage().await.map(Some);
    },
    SessionUsageBillingGet => {
      start_unordered(turn)?;
      return usage_breakdown::respond_billing(handle, session.to_owned(), request).await.map(Some);
    },
    SessionProviderContextGet => {
      start_unordered(turn)?;
      return context::respond(handle, request).await.map(Some);
    },
    SessionPlanFreshness => {
      start_unordered(turn)?;
      return task_state::respond_plan_freshness(handle, request.decode_params()?).await.map(Some);
    },
    SessionLspAuthorize => {
      start_unordered(turn)?;
      let Authorize { id, paths } = request.take_params()?;
      return reply(lsp.authorize(session, &id, paths).await?);
    },
    SessionLspAnalyze => {
      start_unordered(turn)?;
      let Analyze { id, path, source } = request.take_params()?;
      return reply(lsp.analyze(session, &id, &path, source, syntax).await?);
    },
    SessionLspRespond => {
      start_unordered(turn)?;
      lsp.respond(session, request.take_params::<Respond<Value>>()?)?;
      return reply(Accepted { accepted: true });
    },
    SessionInputGet => {
      attach_read(turn)?;
      return reply(handle.get::<SessionInputQueue>().snapshot()?);
    },
    SessionRename => {
      attach_read(turn)?;
      let renamed = handle.get::<SessionName>().rename(session, request.decode_params()?)?;
      return reply(view.session.to_record(renamed.details)?);
    },
    SessionExchangeRollbackPreview => {
      attach_read(turn)?;
      return reply(rollback_preview(&view.data_root, session, &request.decode_params()?)?);
    },
    SessionPromptHistoryRecord => {
      attach_read(turn)?;
      return reply(record_prompt(handle, session, request.decode_params()?)?);
    },
    SessionAgentHistoryList => {
      attach_read(turn)?;
      return reply(lock_session(handle).await?.agent_history()?);
    },
    SessionCheckList => {
      attach_read(turn)?;
      return reply(check_catalog(handle)?);
    },
    SessionCheckIgnoreSet => {
      attach_read(turn)?;
      return reply(handle.get::<CheckSupervisor>().set_definition_ignore(request.take_params()?)?);
    },
    SessionCheckDelete => {
      attach_read(turn)?;
      let check: DeleteCheck = request.take_params()?;
      let catalog = handle.get::<CheckSupervisor>().delete_definition(&check.check_id, &check.expected_revision)?;
      return reply(catalog);
    },
    SessionApprovalResolve => {
      attach_read(turn)?;
      let params: Resolve = request.take_params()?;
      handle.get::<Approvals>().resolve_for_session(session, &params.approval_id, &params.answer_list)?;
      return reply(Resolution { resolved: true });
    },
    SessionProviderModelList => {
      attach_read(turn)?;
      return reply(models(handle, &view.data_root, session).await?);
    },
    SessionProviderCapabilitiesGet => {
      attach_read(turn)?;
      return reply(capabilities(handle).await?);
    },
    SessionProviderSkillList => {
      attach_read(turn)?;
      return reply(skills(handle).await?);
    },
    SessionProviderInstructionsList => {
      attach_read(turn)?;
      return reply(instructions(handle, None).await?);
    },
    SessionProviderInstructionsSet => {
      attach_read(turn)?;
      return reply(instructions(handle, Some(request.take_params()?)).await?);
    },
    SessionProviderMcpList => {
      attach_read(turn)?;
      return reply(mcp_servers(handle, request).await?);
    },
    SessionProviderMockResponse => {
      attach_read(turn)?;
      let provider = handle.provider_handle();
      let control = provider
        .mock_response_control()
        .context("provider.mock_response requires the mock provider")?;
      return reply(control.apply_command(session, request.decode_params()?).await?);
    },
    SessionStop | SessionDelete
    | SessionNew | SessionResume | SessionFork | SessionPreview | SessionTranscriptGet
    | SessionPerformanceGet | SessionList | SessionPinSet | SessionArchiveSet
    | HostTraceStatus | HostTraceConfigure | SessionTraceClear
    | SessionUsageTokensGet | SessionUsageBreakdownGet | SessionForkTurnList
    | SettingsGet | SettingsUpdate | SettingsProviderSet
    | ProviderModelJumplistGet | ProviderModelJumplistSet | ProviderModelPinList
    | ProviderModelPinSet | AgentProfileGet | AgentProfileSave
    | PermissionsDocumentOpen | PermissionsDocumentSave | SessionPromptHistoryRecall
    | SessionPlanGet | SessionPlanList | SessionQuestionAnswerBatch | SessionExchangeList
    | SessionExchangeAnswerGet | ReviewThreadList | ReviewThreadUpdate
    | ThreadExchangeList | ThreadStatusGet | ThreadOpen
    | SettingsSkillSetEnabled | SettingsMcpSetEnabled => {
      attach_read(turn)?;
      crate::error::bail!("unsupported session operation {}", request.method);
    },
  };
  retain_active()?;
  handle.execute_runtime_command(message, review, method == SessionConfigure, syntax, sink, turn)
    .await
    .map(Some)
}

fn reply(value: impl serde::Serialize) -> Result<Option<CommandOutput>> {
  Ok(Some(CommandOutput::encode(value)?))
}

fn rollback_preview(data_root: &Path, session: &str, page: &PreviewPage) -> Result<RestorePreview> {
  let store = ReadStore::current(data_root)?;
  let preview = crate::session::checkpoints::RestorePreview::load(
    &store.objects,
    session,
    &page.preview_id,
  )?;
  Ok(RestorePreview::page(
    &preview.id,
    preview.path.len(),
    &preview.warning,
    page.offset as usize,
  ))
}

fn record_prompt(
  handle: &SessionHandle,
  session: &str,
  RecordPrompt(draft): RecordPrompt,
) -> Result<RecordedPrompt> {
  let view = &handle.context.view;
  let mut store = HistoryWriter::lease_for(&view.data_root)?;
  store.record_prompt_history(session, handle.get::<SessionInputQueue>().workspace(), &draft)?;
  Ok(RecordedPrompt { recorded: true })
}

fn check_catalog(handle: &SessionHandle) -> Result<Catalog> {
  let task = handle.context.view.session.task()?;
  let task_id = task.as_ref().map(|task| task.id.as_str());
  handle.get::<CheckSupervisor>().catalog(task_id)
}

async fn models(handle: &SessionHandle, data_root: &Path, session: &str) -> Result<Vec<ProviderModel>> {
  let catalog = handle.get::<SessionProvider>().catalog.read().await.clone();
  let selected = HistoryWriter::lease_for(data_root)?
    .load_session(session)?
    .context("model catalog session is missing")?
    .details;
  let mut models = tokio::time::timeout(
    Duration::from_secs(30),
    handle
      .provider_handle()
      .model_list(handle.provider_handle().query_context(&catalog).await?),
  )
  .await
  .context("model catalog exceeded 30 seconds")??;
  let preference = HistoryWriter::lease_for(data_root)?
    .load_preference(&selected.workspace, &selected.provider)?;
  provider::select_model_settings(&mut models, preference.as_ref());
  Ok(models)
}

async fn capabilities(handle: &SessionHandle) -> Result<CapabilityMenu> {
  let provider = handle.provider_handle();
  let thread = handle.get::<SessionProvider>().catalog.read().await.inspection_thread()?;
  let manifest = tokio::time::timeout(Duration::from_secs(30), provider.capability_report(&thread))
    .await
    .context("capability discovery exceeded 30 seconds")??;
  ensure!(
    Arc::ptr_eq(&provider, &handle.provider_handle()),
    "Provider changed while reading capabilities"
  );
  Ok(CapabilityMenu::compose(
    provider.descriptor().label.clone(),
    manifest,
    &handle.context.view.snapshot()?.permission_state,
  ))
}

async fn skills(handle: &SessionHandle) -> Result<Vec<SkillDefinition>> {
  let provider = handle.provider_handle();
  let catalog = handle.get::<SessionProvider>().catalog.read().await.clone();
  let context = provider.query_context(&catalog).await?;
  provider.reported_skills(context).await
}

async fn instructions(
  handle: &SessionHandle,
  selection: Option<InstructionSelection>,
) -> Result<Vec<InstructionSource>> {
  let catalog = handle.get::<SessionProvider>().catalog.read().await.clone();
  handle.provider_handle().instruction_catalog(&catalog, selection).await
}

async fn mcp_servers(handle: &SessionHandle, mut request: Request) -> Result<Vec<McpDefinition>> {
  if let Some(error) = handle
    .provider_startup_error
    .lock()
    .expect("provider startup state poisoned")
    .clone()
  {
    crate::error::bail!(error);
  }
  let params: ListMcp = request.take_params()?;
  let provider = handle.provider_handle();
  let catalog = handle.get::<SessionProvider>().catalog.read().await.clone();
  let context = provider.query_context(&catalog).await?;
  provider::mcp::snapshot(&provider, context, None, params.details).await
}
