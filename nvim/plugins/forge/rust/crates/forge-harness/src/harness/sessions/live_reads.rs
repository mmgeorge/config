//! Answer session requests that run outside the session's update loop.

use {
  crate::session::checks::CheckSupervisor,
  crate::session::input::SessionInputQueue,
  crate::session::name::SessionName,
  crate::session::provider::SessionProvider,
  crate::session::provider::approval::Approvals,
  crate::session::tasks::SessionTasks,
};
use {
  super::{SessionHandle, advisory, lock_session},
  crate::{
    error::{Context, Result, ensure},
    history::{ReadStore, writer::HistoryWriter},
    protocol::{
      RuntimeMethod,
      approval::{Resolution, Resolve},
      rollback::RestorePreview,
      session::{RecordPrompt, RecordedPrompt},
      settings::{DeleteCheck, ListMcp},
    },
    session::{
      capabilities::CapabilityMenu,
      checkpoints::RestoreJournal,
      checks::tools::Catalog,
      provider::{self, McpDefinition, ProviderModel, SkillDefinition},
    },
  },
  forge_checkpoint::RestoreStatus,
  forge_protocol::{CommandOutput, message::Request},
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

#[derive(Default, Deserialize)]
struct Recovery {
  action: Option<String>,
}

/// Handle an operation outside the session's update loop.
pub(super) async fn handle(
  handle: &SessionHandle,
  data_root: &Path,
  method: RuntimeMethod,
  mut request: Request,
) -> Result<CommandOutput> {
  use RuntimeMethod::*;
  let view = &handle.view;
  let session = view.session_id();
  let output = match method {
    SessionInputGet => CommandOutput::encode(handle.get::<SessionInputQueue>().snapshot()?),
    SessionRename => {
      CommandOutput::encode(handle.get::<SessionName>().rename(session, request.decode_params()?)?)
    },
    SessionExchangeRollbackPreview => {
      CommandOutput::encode(rollback_preview(&view.data_root, session, &request.decode_params()?)?)
    },
    SessionExchangeRecovery => {
      CommandOutput::encode(recovery_status(&view.data_root, session, &request)?)
    },
    SessionPromptHistoryRecord => {
      CommandOutput::encode(record_prompt(handle, session, request.decode_params()?)?)
    },
    SessionAgentHistoryList => CommandOutput::encode(lock_session(handle).await?.agent_history()?),
    SessionCheckList => CommandOutput::encode(check_catalog(handle)?),
    SessionCheckIgnoreSet => {
      CommandOutput::encode(handle.get::<CheckSupervisor>().set_definition_ignore(request.take_params()?)?)
    },
    SessionCheckDelete => {
      let check: DeleteCheck = request.take_params()?;
      let catalog = handle.get::<CheckSupervisor>().delete_definition(&check.check_id, &check.expected_revision)?;
      CommandOutput::encode(catalog)
    },
    SessionApprovalResolve => {
      let params: Resolve = request.take_params()?;
      handle.get::<Approvals>().resolve_for_session(session, &params.approval_id, &params.answer_list)?;
      CommandOutput::encode(Resolution { resolved: true })
    },
    SessionProviderModelList => CommandOutput::encode(models(handle, data_root, session).await?),
    SessionProviderCapabilitiesGet => CommandOutput::encode(capabilities(handle).await?),
    SessionProviderSkillList => CommandOutput::encode(skills(handle).await?),
    SessionProviderInstructionsList => CommandOutput::encode(instructions(handle, None).await?),
    SessionProviderInstructionsSet => {
      CommandOutput::encode(instructions(handle, Some(request.take_params()?)).await?)
    },
    SessionProviderMcpList => CommandOutput::encode(mcp_servers(handle, request).await?),
    SessionProviderMockResponse => {
      let provider = handle.provider_handle();
      let control = provider
        .mock_response_control()
        .context("provider.mock_response requires the mock provider")?;
      CommandOutput::encode(control.apply_command(session, request.decode_params()?).await?)
    },
    _ => crate::error::bail!("unsupported session operation {}", request.method),
  };
  Ok(output?)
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

fn recovery_status(
  data_root: &Path,
  session: &str,
  request: &Request,
) -> Result<Option<RestoreStatus>> {
  let recovery: Recovery = request.decode_params().unwrap_or_default();
  ensure!(
    matches!(recovery.action.as_deref(), None | Some("status")),
    "unknown restore recovery action"
  );
  let store = ReadStore::current(data_root)?;
  Ok(RestoreJournal::status(&store.objects, session)?)
}

fn record_prompt(
  handle: &SessionHandle,
  session: &str,
  RecordPrompt(draft): RecordPrompt,
) -> Result<RecordedPrompt> {
  let view = &handle.view;
  let mut store = HistoryWriter::lease_for(&view.data_root)?;
  store.record_prompt_history(session, handle.get::<SessionInputQueue>().workspace(), &draft)?;
  Ok(RecordedPrompt { recorded: true })
}

fn check_catalog(handle: &SessionHandle) -> Result<Catalog> {
  let task = handle.get::<SessionTasks>().current()?;
  let task_id = task.as_ref().map(|task| task.id.as_str());
  handle.get::<CheckSupervisor>().catalog(task_id)
}

async fn models(handle: &SessionHandle, data_root: &Path, session: &str) -> Result<Vec<ProviderModel>> {
  let catalog = handle.get::<SessionProvider>().catalog.read().await.clone();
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
    &handle.view.snapshot()?.permission_state,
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
