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

/// Leave a saved conversation with no live owner for catalog and deletion tests.
pub(super) async fn saved_session(
    client: &mut Client,
    source: &str,
) -> Result<forge_harness::session::HarnessSession> {
    use forge_harness::protocol::session::{NewSessionRequest, StopSession};
    let session = open_attached(
        client,
        NewSessionRequest {
            source_session_id: Some(source.into()),
            name: Some("saved history".into()),
            ..Default::default()
        },
    )
    .await?;
    client.rpc(Some(&session.id), StopSession {}).await?;
    Ok(session)
}

/// Wait for the same readiness notification that releases the editor's initial input.
pub(super) async fn open_attached(
    client: &mut Client,
    request: forge_harness::protocol::session::NewSessionRequest,
) -> Result<forge_harness::session::HarnessSession> {
    use forge_harness::protocol::session::{NewSessionRequest, SessionSnapshot};
    #[derive(serde::Serialize)]
    struct Opening {
        #[serde(flatten)]
        request: NewSessionRequest,
        attachment: Attachment,
    }
    #[derive(serde::Deserialize)]
    struct Opened {
        #[serde(flatten)]
        snapshot: SessionSnapshot,
        attachment: Readiness,
    }
    impl forge_protocol::RpcRequest for Opening {
        const METHOD: &'static str = <NewSessionRequest as forge_protocol::RpcRequest>::METHOD;
        type Response = Opened;
    }
    let source = request.source_session_id.clone();
    let opened = client
        .rpc(
            source.as_deref(),
            Opening {
                request,
                attachment: Attachment {
                    editor_instance_id: "catalog-editor",
                    request_id: "catalog-switch",
                    document_id: forge_buffer::identity::DocumentId("catalog-document".into()),
                    view_id: forge_buffer::identity::ViewId("catalog-view".into()),
                    width: Default::default(),
                },
            },
        )
        .await?;
    if !opened.attachment.execution_ready {
        let ready = client
            .wait_for_event::<Readiness>(|name, _| name == "session_readiness")
            .await?;
        forge_harness::ensure!(
            ready.execution_ready,
            "session failed to open: {:?}",
            ready.error
        );
    }
    Ok(opened.snapshot.session)
}

#[derive(serde::Serialize)]
struct Attachment {
    editor_instance_id: &'static str,
    request_id: &'static str,
    document_id: forge_buffer::identity::DocumentId,
    view_id: forge_buffer::identity::ViewId,
    width: forge_buffer::width::WidthProfile,
}

/// Attach a new interactive owner while its native binding is still opening.
async fn attach_interactive(
    client: &mut Client,
    root: &tempfile::TempDir,
) -> Result<(String, forge_harness::storage::SqliteStore)> {
    let options = initialize(root)?;
    let data_root = std::path::PathBuf::from(&options.data_root);
    let opened = client.service.open_interactive_session(1, options).await?;
    let snapshot: forge_harness::protocol::session::SessionSnapshot = opened
        .decode_result()?
        .context("missing provisional session")?;
    let session = snapshot.session.id;
    let attachment = serde_json::to_value(Attachment {
        editor_instance_id: "garden-editor",
        request_id: "garden-open",
        document_id: forge_buffer::identity::DocumentId("garden-doc".into()),
        view_id: forge_buffer::identity::ViewId("garden-view".into()),
        width: Default::default(),
    })?;
    client
        .service
        .sessions
        .attach_initial(&session, opened, &attachment, &client.sink)
        .await?;
    client
        .response(1)
        .await?
        .decode_result::<forge_harness::protocol::session::SessionSnapshot>()?
        .context("missing attachment reply")?;
    #[expect(
        clippy::disallowed_methods,
        reason = "observe the provisional session through an independent history reader"
    )]
    let store = forge_harness::storage::SqliteStore::read_only(&data_root)?;
    Ok((session, store))
}

#[derive(serde::Deserialize)]
struct Readiness {
    execution_ready: bool,
    error: Option<String>,
}

/// Keep an admitted draft in memory until the binding can be committed.
async fn provisional_input(fail: bool, stop: bool) -> Result<()> {
    use forge_harness::protocol::input::{ApplyInput, CancelTurn, GetInput, InputIntent};
    let root = tempfile::tempdir()?;
    let providers = crate::MockProvider::default();
    let (native, mut turns) = forge_test::provider::recording_provider(crate::descriptor());
    let release = Arc::new(Notify::new());
    let entered = Arc::new(Notify::new());
    native.with_session_open({
        let release = release.clone();
        let entered = entered.clone();
        move |_| {
            let release = release.clone();
            let entered = entered.clone();
            async move {
                entered.notify_one();
                release.notified().await;
                if fail {
                    Err(startup_failure(
                        ProviderOperation::ThreadOpen,
                        ProviderFailureKind::Rejected,
                    ))
                } else {
                    Ok(())
                }
            }
        }
    });
    providers.session(crate::with_models(native)?);
    let host = crate::service_with(&providers);
    let mut client = Client::new(&host);
    let (session, store) = attach_interactive(&mut client, &root).await?;
    entered.notified().await;
    assert!(store.load_session(&session)?.is_none());
    let receipt = client
        .rpc(
            Some(&session),
            ApplyInput::submit("garden", "Water seedlings", InputIntent::Auto),
        )
        .await?;
    assert!(receipt.error.is_none());
    assert!(turns.try_recv().is_err());
    if stop {
        let stopped = client
            .rpc(
                Some(&session),
                CancelTurn {
                    operation_id: Some("stop-garden".into()),
                    restore_prompt_if_no_output: Some(true),
                },
            )
            .await?;
        assert_eq!(stopped.restored_drafts[0].text, "Water seedlings");
        assert!(stopped.input_suspended);
    }
    release.notify_one();
    let readiness = client
        .wait_for_event::<Readiness>(|name, _| name == "session_readiness")
        .await?;
    assert_eq!(readiness.execution_ready, !fail, "{:?}", readiness.error);
    if fail {
        assert!(store.load_session(&session)?.is_none());
        assert_eq!(
            client.rpc(Some(&session), GetInput {}).await?.messages[0].text,
            "Water seedlings"
        );
        assert!(turns.try_recv().is_err());
    } else if stop {
        assert!(turns.try_recv().is_err());
        assert!(store.list_exchange(&session)?.is_empty());
        let queue = client.rpc(Some(&session), GetInput {}).await?;
        let mut follow_up = ApplyInput::submit("flowers", "Plant flowers", InputIntent::Auto);
        follow_up.operation.control_revision = queue.control_revision;
        follow_up.operation.after_control = queue.control_operation_id;
        let resumed = client.rpc(Some(&session), follow_up).await?;
        assert!(resumed.error.is_none());
        let turn = turns.recv().await.context("new input was not delivered")?;
        assert_eq!(turn.input.label(), "Plant flowers");
        assert_eq!(
            settled(&store, &session, 1).await?[0].prompt,
            "Plant flowers"
        );
    } else {
        let turn = turns
            .recv()
            .await
            .context("admitted input was not delivered")?;
        assert_eq!(turn.input.label(), "Water seedlings");
        let saved = store
            .load_session(&session)?
            .context("committed session missing")?;
        assert!(saved.provider_session_id.is_some());
        assert_eq!(
            settled(&store, &session, 1).await?[0].prompt,
            "Water seedlings"
        );
        assert!(turns.try_recv().is_err());
    }
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn failed_interactive_open_preserves_the_live_draft_without_a_session_row() -> Result<()> {
    provisional_input(true, false).await
}

#[tokio::test]
async fn successful_interactive_open_releases_the_live_draft_after_session_commit() -> Result<()> {
    provisional_input(false, false).await
}

#[tokio::test]
async fn stop_before_interactive_open_restores_the_draft_without_dispatch() -> Result<()> {
    provisional_input(false, true).await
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
    native.with_mcp_answer(|_| async { Ok(vec![super::persistence::reported_server("play-mcp")]) });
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
