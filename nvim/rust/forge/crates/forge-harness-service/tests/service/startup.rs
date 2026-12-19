//! Verify startup errors and shutdown at the native operation boundary.
use super::{Client, initialize, service, settled};
use forge_harness::error::{Context, Result};
use forge_harness::session::SessionStore;
use forge_provider_api::{
    ProviderError, ProviderFailure, ProviderFailureKind, ProviderOperation,
    provider::Provider,
    session::{BindingId, InputAcceptance, PromptRequest, SessionRequest},
};
use std::sync::{
    Arc, Mutex as StandardMutex,
    atomic::{AtomicUsize, Ordering},
};
use std::time::Duration;
use tokio::sync::Notify;

const MISSING_THREAD_MESSAGE: &str = "Thread missing-provider-thread is unavailable\nOwner α";

/// Refuse missing history or keep an opening provisional until shutdown collects it.
#[derive(Default)]
struct StartupProvider {
    entered: Notify,
    calls: AtomicUsize,
    request: StandardMutex<Vec<SessionRequest>>,
    provisional: bool,
    pending_open: StandardMutex<
        Option<(
            forge_provider_api::ThreadId,
            forge_provider_api::OperationId,
        )>,
    >,
    collected_open: AtomicUsize,
}

#[async_trait::async_trait]
impl Provider for StartupProvider {
    async fn model_list(
        &self,
        context: forge_provider_api::OperationContext,
        _: forge_provider_api::QueryContext,
    ) -> std::result::Result<Vec<forge_provider_api::ProviderModel>, ProviderError> {
        context.check_admission(ProviderOperation::ModelList)?;
        Ok(vec![forge_provider_api::ProviderModel {
            id: "fixture-model".into(),
            label: None,
            service_tiers: vec![forge_provider_api::ServiceTier::Ultrafast],
            reasoning: vec!["high".into()],
            default_reasoning: Some("high".into()),
            selected_reasoning: None,
            context_window: Vec::new(),
            default_context_window: None,
            selected_context_window: None,
            vision: false,
            description: None,
            is_default: true,
        }])
    }

    async fn thread_open(
        &self,
        context: forge_provider_api::OperationContext,
        request: SessionRequest,
    ) -> std::result::Result<forge_provider_api::OpenedSession, ProviderError> {
        if self.provisional {
            let mut pending = self.pending_open.lock().unwrap();
            let identity = (request.thread_id.clone(), context.id().clone());
            if let Some(original) = &*pending {
                assert_eq!(
                    original, &identity,
                    "retirement must observe the original open"
                );
                return Err(provisional_open_cancellation());
            }
            context.check_admission(ProviderOperation::ThreadOpen)?;
            *pending = Some(identity);
        }
        context.check_admission(ProviderOperation::ThreadOpen)?;
        self.calls.fetch_add(1, Ordering::AcqRel);
        self.request.lock().unwrap().push(request);
        if self.provisional {
            self.entered.notify_one();
            let _ = context.interrupted().await;
            return Err(provisional_open_cancellation());
        }
        Err(ProviderError::from_failure(
            ProviderFailure::new(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::SessionMissing,
            ),
            Some(MISSING_THREAD_MESSAGE.into()),
        ))
    }

    async fn turn_start(
        &self,
        context: forge_provider_api::OperationContext,
        _: &BindingId,
        _: PromptRequest,
    ) -> std::result::Result<InputAcceptance, ProviderError> {
        context.check_admission(ProviderOperation::TurnStart)?;
        Err(startup_failure(
            ProviderOperation::TurnStart,
            ProviderFailureKind::Rejected,
        ))
    }
    async fn thread_configure(
        &self,
        context: forge_provider_api::OperationContext,
        _: &BindingId,
        _: forge_provider_api::SessionConfiguration,
    ) -> std::result::Result<forge_provider_api::ConfiguredSession, ProviderError> {
        context.check_admission(ProviderOperation::ThreadConfigure)?;
        Err(startup_failure(
            ProviderOperation::ThreadConfigure,
            ProviderFailureKind::Rejected,
        ))
    }
    async fn thread_close(
        &self,
        context: forge_provider_api::OperationContext,
        _: &BindingId,
    ) -> std::result::Result<(), ProviderError> {
        context.check_admission(ProviderOperation::ThreadClose)
    }
    async fn thread_terminate_opening(
        &self,
        context: forge_provider_api::OperationContext,
        thread: &forge_provider_api::ThreadId,
        opening: &forge_provider_api::OperationId,
    ) -> std::result::Result<bool, ProviderError> {
        context.check_admission(ProviderOperation::ThreadClose)?;
        let Some((owner, original)) = self.pending_open.lock().unwrap().take() else {
            return Ok(false);
        };
        assert_eq!(&owner, thread);
        assert_eq!(&original, opening);
        self.collected_open.fetch_add(1, Ordering::AcqRel);
        Ok(true)
    }
    async fn turn_interrupt(
        &self,
        context: forge_provider_api::OperationContext,
        _: &BindingId,
        _: forge_provider_api::CancelRequest,
    ) -> std::result::Result<forge_provider_api::TurnInterruptResult, ProviderError> {
        context.check_admission(ProviderOperation::TurnInterrupt)?;
        Err(startup_failure(
            ProviderOperation::TurnInterrupt,
            ProviderFailureKind::Rejected,
        ))
    }
    async fn shutdown(
        &self,
        context: forge_provider_api::OperationContext,
    ) -> std::result::Result<(), ProviderError> {
        context.check_admission(ProviderOperation::Shutdown)
    }
}

fn startup_failure(operation: ProviderOperation, kind: ProviderFailureKind) -> ProviderError {
    ProviderError::failure(operation, kind)
}

fn provisional_open_cancellation() -> ProviderError {
    ProviderFailure::new(
        ProviderOperation::ThreadOpen,
        ProviderFailureKind::Cancelled,
    )
    .at_phase(
        forge_provider_api::ProviderPhase::Collection,
        forge_provider_api::FailureDisposition::Invalidated,
    )
    .into()
}

#[derive(serde::Deserialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
enum ProviderNotice {
    Error {
        text: String,
    },
    #[serde(other)]
    Other,
}

async fn startup_notice(client: &mut Client) -> Result<String> {
    loop {
        if let forge_protocol::message::Message::Event(event) = client.frame().await?
            && event.event == "provider_event"
            && let ProviderNotice::Error { text } = event.decode_payload()?
        {
            return Ok(text);
        }
    }
}

/// Establish real native history, then resume it with an adapter that cannot open it.
async fn resume(provisional: bool) -> Result<()> {
    let providers = crate::MockProvider::default();
    let root = tempfile::tempdir()?;
    let first = service();
    let mut client = Client::new(&first);
    let (session, store) = client.open_session(&root).await?;
    client
        .submit(&session, "original", "Keep this request")
        .await?;
    settled(&store, &session, 1).await?;
    let saved = store.load_session(&session)?.context("missing session")?;
    let retained = saved.provider_session_id.context("missing native thread")?;
    assert!(saved.provider_checkpoint_id.is_some());
    first.sessions.shutdown(Duration::from_secs(5)).await?;
    let native = Arc::new(StartupProvider {
        provisional,
        ..Default::default()
    });
    providers.session(native.clone());
    let host = crate::service_with(&providers);
    let mut client = Client::new(&host);
    let mut options = initialize(&root)?;
    options.session_id = Some(session.clone());
    client.open_with(options).await?;
    if provisional {
        native.entered.notified().await;
    } else {
        let text = startup_notice(&mut client).await?;
        assert_eq!(text.matches(MISSING_THREAD_MESSAGE).count(), 1, "{text}");
    }
    host.sessions.shutdown(Duration::from_secs(5)).await?;
    assert_eq!(
        native.collected_open.load(Ordering::Acquire),
        usize::from(provisional)
    );
    assert_eq!(native.calls.load(Ordering::Acquire), 1);
    assert_eq!(
        native.request.lock().unwrap()[0]
            .history
            .resume_id()
            .map(|id| id.as_str()),
        Some(retained.as_str())
    );
    let reopened = store
        .load_session(&session)?
        .context("lost saved history")?;
    assert_eq!(
        reopened.provider_session_id.as_deref(),
        Some(retained.as_str())
    );
    assert_eq!(
        reopened.provider_checkpoint_id,
        saved.provider_checkpoint_id
    );
    assert_eq!(reopened.name, saved.name);
    assert_eq!(
        store.list_exchange(&session)?[0].prompt,
        "Keep this request"
    );
    Ok(())
}

#[tokio::test]
async fn shutdown_collects_the_exact_provisional_resume() -> Result<()> {
    resume(true).await
}

#[tokio::test]
async fn missing_native_history_reports_the_cause_and_preserves_the_checkpoint() -> Result<()> {
    resume(false).await
}

#[tokio::test]
async fn provider_mcp_answer_takes_precedence_over_workspace_and_global_files() -> Result<()> {
    let providers = crate::MockProvider::default();
    let fixture = tempfile::tempdir()?;
    let root = fixture.path();
    let workspace = root.join("workspace");
    let global = root.join("mock/mcp.json");
    let local = workspace.join(".mock/mcp.json");
    for (path, command) in [(&global, "global-command"), (&local, "local-command")] {
        std::fs::create_dir_all(path.parent().unwrap())?;
        std::fs::write(
            path,
            super::persistence::local_mcp_config("unreported-mcp", command)?,
        )?;
    }
    let host = crate::service_with(&providers);
    let mut client = Client::new(&host);
    let (native, _turns) = forge_test::provider::held_provider(crate::descriptor());
    let (sent, mut received) = tokio::sync::mpsc::unbounded_channel();
    native.with_mcp_answer(|_| async {
        Ok(vec![super::persistence::reported_server("play-mcp")])
    });
    native.with_session_open(move |request| {
        let _ = sent.send(request.configuration.resources);
        async { Ok(()) }
    });
    providers.session(crate::with_models(native)?);
    let mut options = initialize(&fixture)?;
    options.workspace = workspace.to_str().context("invalid workspace path")?.into();
    options.config_dir = Some(root.to_str().context("invalid config path")?.into());
    options.client_id = "duplicate-mcp-fixture".into();
    let (session, _) = client.open_with(options).await?;
    let resources = received.recv().await.context("provider did not open")?;
    assert!(resources.mcp.is_empty());
    assert!(resources.mcp_overrides.is_empty());
    let catalog = client
        .rpc(
            Some(&session),
            forge_harness::protocol::settings::ListMcp::default(),
        )
        .await?;
    assert_eq!(catalog.len(), 1);
    assert_eq!(catalog[0].name, "play-mcp");
    assert_eq!(
        catalog[0].scope,
        Some(forge_provider_api::catalog::ResourceScope::Workspace)
    );
    host.sessions.shutdown(Duration::from_secs(5)).await
}
