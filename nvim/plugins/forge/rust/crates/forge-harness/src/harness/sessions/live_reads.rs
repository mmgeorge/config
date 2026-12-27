//! Answer session requests that run outside the session's update loop.

use {
  super::{SessionHandle, advisory, lock_session},
  crate::{
    error::{Context, Result, ensure},
    history::{ReadStore, writer::HistoryWriter},
    protocol::{
      RuntimeMethod,
      approval::{Resolution, Resolve},
      rollback::RestorePreview,
      session::{RecordPrompt, RecordedPrompt, RenameSession},
      settings::{DeleteCheck, ListMcp, SetCheckIgnored},
    },
    session::{
      AgentSnapshot, SessionInfo,
      capabilities::CapabilityMenu,
      checkpoints::RestoreJournal,
      checks::tools::Catalog,
      input::InputSnapshot,
      provider::{
        self, McpDefinition, ProviderModel, SkillDefinition,
        mock_response::{MockReply, MockResponseCommand, MockResponseControl},
      },
    },
  },
  forge_checkpoint::RestoreStatus,
  forge_protocol::{Message, message::Request, outbound::MessageSender},
  forge_provider_api::catalog::{InstructionSelection, InstructionSource},
  serde::Deserialize,
  std::{path::Path, sync::Arc, time::Duration},
};

enum LiveRead {
  Input(Message<(), InputSnapshot>),
  Rename(Message<RenameSession, SessionInfo>),
  RollbackPreview(Message<PreviewPage, RestorePreview>),
  RecoveryStatus(Message<(), Option<RestoreStatus>>),
  RecordPrompt(Message<RecordPrompt, RecordedPrompt>),
  AgentHistory(Message<(), AgentSnapshot>),
  CheckList(Message<(), Catalog>),
  CheckIgnore(Message<SetCheckIgnored, Catalog>),
  CheckDelete(Message<DeleteCheck, Catalog>),
  ResolveApproval(Message<Resolve, Resolution>),
  Models(Message<(), Vec<ProviderModel>>),
  Capabilities(Message<(), CapabilityMenu>),
  Skills(Message<(), Vec<SkillDefinition>>),
  Instructions(Message<Option<InstructionSelection>, Vec<InstructionSource>>),
  Mcp(Message<ListMcp, Vec<McpDefinition>>),
  MockResponse(Message<MockResponseCommand, MockReply>, MockResponseControl),
}

impl LiveRead {
  fn decode(
    handle: &SessionHandle,
    method: RuntimeMethod,
    mut request: Request,
    sink: &MessageSender,
  ) -> Result<Self> {
    use RuntimeMethod::*;
    let id = request.id;
    let sender = sink.clone();
    let message = match method {
      SessionInputGet => Self::Input(Message::new(id, None, (), sender)),
      SessionRename => Self::Rename(Message::new(id, None, request.decode_params()?, sender)),
      SessionExchangeRollbackPreview => {
        Self::RollbackPreview(Message::new(id, None, request.decode_params()?, sender))
      },
      SessionPromptHistoryRecord => {
        Self::RecordPrompt(Message::new(id, None, request.decode_params()?, sender))
      },
      SessionAgentHistoryList => Self::AgentHistory(Message::new(id, None, (), sender)),
      SessionCheckList => Self::CheckList(Message::new(id, None, (), sender)),
      SessionCheckIgnoreSet => {
        Self::CheckIgnore(Message::new(id, None, request.take_params()?, sender))
      },
      SessionCheckDelete => {
        Self::CheckDelete(Message::new(id, None, request.take_params()?, sender))
      },
      SessionApprovalResolve => {
        Self::ResolveApproval(Message::new(id, None, request.take_params()?, sender))
      },
      SessionProviderModelList => Self::Models(Message::new(id, None, (), sender)),
      SessionProviderCapabilitiesGet => Self::Capabilities(Message::new(id, None, (), sender)),
      SessionProviderSkillList => Self::Skills(Message::new(id, None, (), sender)),
      SessionProviderInstructionsList => Self::Instructions(Message::new(id, None, None, sender)),
      SessionExchangeRecovery => {
        let recovery: Recovery = request.decode_params().unwrap_or_default();
        ensure!(
          matches!(recovery.action.as_deref(), None | Some("status")),
          "unknown restore recovery action"
        );
        Self::RecoveryStatus(Message::new(id, None, (), sender))
      },
      SessionProviderInstructionsSet => {
        Self::Instructions(Message::new(id, None, Some(request.take_params()?), sender))
      },
      SessionProviderMcpList => {
        if let Some(error) = handle
          .provider_startup_error
          .lock()
          .expect("provider startup state poisoned")
          .clone()
        {
          crate::error::bail!(error);
        }
        Self::Mcp(Message::new(id, None, request.take_params()?, sender))
      },
      SessionProviderMockResponse => {
        let provider = handle.provider_handle();
        let control = provider
          .mock_response_control()
          .context("provider.mock_response requires the mock provider")?;
        let message = Message::new(id, None, request.decode_params()?, sender);
        Self::MockResponse(message, control)
      },
      _ => crate::error::bail!("unsupported session operation {}", request.method),
    };
    Ok(message)
  }

  async fn run(self, handle: &SessionHandle, data_root: &Path) -> Result<()> {
    let view = &handle.services.view;
    let session = view.session_id();
    match self {
      Self::Input(message) => message.reply(view.input.snapshot()?).await?,
      Self::Rename(message) => {
        let (params, reply) = message.into_parts();
        reply.send(handle.services.name.rename(session, params)?).await?;
      },
      Self::RollbackPreview(message) => {
        let page = message.request();
        let result = rollback_preview(&view.data_root, session, page)?;
        message.reply(result).await?;
      },
      Self::RecoveryStatus(message) => {
        let status = {
          let store = ReadStore::current(&view.data_root)?;
          RestoreJournal::status(&store.objects, session)?
        };
        message.reply(status).await?;
      },
      Self::RecordPrompt(message) => {
        {
          let RecordPrompt(draft) = message.request();
          let mut store = HistoryWriter::lease_for(&view.data_root)?;
          store.record_prompt_history(session, view.input.workspace(), draft)?;
        }
        message.reply(RecordedPrompt { recorded: true }).await?;
      },
      Self::AgentHistory(message) => {
        let agents = lock_session(handle).await?.agent_history()?;
        message.reply(agents).await?;
      },
      Self::CheckList(message) => {
        let task = handle.services.tasks.current()?;
        let task_id = task.as_ref().map(|task| task.id.as_str());
        message.reply(view.check_runner.catalog(task_id)?).await?;
      },
      Self::CheckIgnore(message) => {
        let (params, reply) = message.into_parts();
        reply.send(view.check_runner.set_definition_ignore(params)?).await?;
      },
      Self::CheckDelete(message) => {
        let check = message.request();
        let result = view.check_runner.delete_definition(&check.check_id, &check.expected_revision)?;
        message.reply(result).await?;
      },
      Self::ResolveApproval(message) => {
        let params = message.request();
        view.approvals.resolve_for_session(session, &params.approval_id, &params.answer_list)?;
        message.reply(Resolution { resolved: true }).await?;
      },
      Self::Models(message) => message.reply(models(handle, data_root, session).await?).await?,
      Self::Capabilities(message) => message.reply(capabilities(handle).await?).await?,
      Self::Skills(message) => {
        let provider = handle.provider_handle();
        let catalog = handle.services.provider.catalog.read().await.clone();
        let context = provider.query_context(&catalog).await?;
        message.reply(provider.reported_skills(context).await?).await?;
      },
      Self::Instructions(message) => {
        let (selection, reply) = message.into_parts();
        let catalog = handle.services.provider.catalog.read().await.clone();
        let result = handle.provider_handle().instruction_catalog(&catalog, selection).await?;
        reply.send(result).await?;
      },
      Self::Mcp(message) => {
        let (params, reply) = message.into_parts();
        let provider = handle.provider_handle();
        let catalog = handle.services.provider.catalog.read().await.clone();
        let context = provider.query_context(&catalog).await?;
        let servers = provider::mcp::snapshot(&provider, context, None, params.details).await?;
        reply.send(servers).await?;
      },
      Self::MockResponse(message, control) => {
        let (command, reply) = message.into_parts();
        reply.send(control.apply_command(session, command).await?).await?;
      },
    }
    Ok(())
  }
}

#[derive(Deserialize)]
struct PreviewPage {
  preview_id: String,
  #[serde(default, deserialize_with = "advisory")]
  offset: u64,
}

#[derive(Default, Deserialize)]
struct Recovery {
  action: Option<String>,
}

/// Reply after the caller resolves routes for queued commands and questions.
pub(super) async fn handle(
  handle: &SessionHandle,
  data_root: &Path,
  method: RuntimeMethod,
  request: Request,
  sink: &MessageSender,
) -> Result<()> {
  LiveRead::decode(handle, method, request, sink)?.run(handle, data_root).await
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

async fn models(handle: &SessionHandle, data_root: &Path, session: &str) -> Result<Vec<ProviderModel>> {
  let catalog = handle.services.provider.catalog.read().await.clone();
  let selected = HistoryWriter::lease_for(data_root)?
    .load_session(session)?
    .context("model catalog session is missing")?;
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
  let thread = handle.services.provider.catalog.read().await.inspection_thread()?;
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
    &handle.services.view.snapshot()?.permission_state,
  ))
}
