//! Verify startup errors and shutdown at the native operation boundary.
use super::{Client, initialize, service, settled};
use forge_harness::error::{Context, Result};
use forge_harness::protocol::session::{Attachment, InitializeSession, SessionSnapshot};
use forge_provider_api::{
    ProviderError, ProviderErrorKind, ProviderOperation, ProviderOperationError,
    provider::Provider,
    session::{BindingId, PromptRequest, SessionRequest},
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
            ProviderOperationError::new(
                ProviderOperation::ThreadOpen,
                ProviderErrorKind::SessionMissing,
            ),
            Some(MISSING_THREAD_MESSAGE.into()),
        ))
    }

    async fn turn_start(
        &self,
        context: forge_provider_api::OperationContext,
        _: &BindingId,
        _: PromptRequest,
    ) -> std::result::Result<(), ProviderError> {
        context.check_admission(ProviderOperation::TurnStart)?;
        Err(startup_failure(
            ProviderOperation::TurnStart,
            ProviderErrorKind::Rejected,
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
            ProviderErrorKind::Rejected,
        ))
    }
    async fn thread_close(
        &self,
        context: forge_provider_api::OperationContext,
        _: &BindingId,
    ) -> std::result::Result<(), ProviderError> {
        context.check_admission(ProviderOperation::ThreadClose)
    }
    async fn terminate(
        &self,
        _: forge_provider_api::OperationContext,
    ) -> std::result::Result<(), ProviderError> {
        panic!("graceful shutdown collects the pending open")
    }
    async fn turn_interrupt(
        &self,
        context: forge_provider_api::OperationContext,
        _: &BindingId,
        _: forge_provider_api::CancelRequest,
    ) -> std::result::Result<forge_provider_api::EventSequence, ProviderError> {
        context.check_admission(ProviderOperation::TurnInterrupt)?;
        Err(startup_failure(
            ProviderOperation::TurnInterrupt,
            ProviderErrorKind::Rejected,
        ))
    }
    async fn shutdown(
        &self,
        context: forge_provider_api::OperationContext,
    ) -> std::result::Result<(), ProviderError> {
        context.check_admission(ProviderOperation::Shutdown)?;
        if self.pending_open.lock().unwrap().take().is_some() {
            self.collected_open.fetch_add(1, Ordering::AcqRel);
        }
        Ok(())
    }
}

fn startup_failure(operation: ProviderOperation, kind: ProviderErrorKind) -> ProviderError {
    ProviderError::failure(operation, kind)
}

fn provisional_open_cancellation() -> ProviderError {
    ProviderOperationError::new(ProviderOperation::ThreadOpen, ProviderErrorKind::Cancelled)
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

/// A provider that never started leaves nothing running, so it must not block deletion.
#[tokio::test]
async fn deleting_a_session_whose_provider_failed_to_start_succeeds_at_once() -> Result<()> {
    use forge_harness::protocol::session::{DeleteSession, NewSessionRequest};

    let (native, _prompts) = forge_test::provider::recording_provider(crate::descriptor());
    let opens = AtomicUsize::new(0);
    native.with_session_open(move |_| {
        std::future::ready(match opens.fetch_add(1, Ordering::AcqRel) {
            0 => Ok(()),
            _ => Err(startup_failure(
                ProviderOperation::ThreadOpen,
                ProviderErrorKind::Initialization,
            )),
        })
    });
    let providers = crate::MockProvider::default();
    providers.session(crate::with_models(native));
    let mut test = forge_test::SessionFixture::builder()
        .provider(providers)
        .open()
        .await?;
    let created = test
        .client
        .rpc(Some(&test.session), NewSessionRequest::default())
        .await?;
    let session_id = created.session.id;
    startup_notice(&mut test.client).await?;

    let request = DeleteSession {
        session_id: session_id.clone(),
    };
    test.client.rpc(Some(&test.session), request).await?;
    assert!(test.store.load_session(&session_id)?.is_none());
    test.shutdown().await
}

/// Leave a saved conversation with no live owner for catalog and deletion tests.
pub(super) async fn saved_session(
    client: &mut Client,
    source: &str,
) -> Result<forge_harness::session::SessionInfo> {
    use forge_harness::protocol::session::NewSessionRequest;
    use forge_test::protocol::session::StopSession;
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
) -> Result<forge_harness::session::SessionInfo> {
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
                    editor_instance_id: "catalog-editor".into(),
                    request_id: "catalog-switch".into(),
                    document_id: forge_buffer::identity::DocumentId("catalog-document".into()),
                    view_id: forge_buffer::identity::ViewId("catalog-view".into()),
                    width: Default::default(),
                    viewport_rows: None,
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

/// Attach a new interactive owner while its native binding is still opening.
async fn attach_interactive(
    client: &mut Client,
    root: &tempfile::TempDir,
) -> Result<(String, forge_harness::history::HistoryStore)> {
    let options = initialize(root)?;
    let data_root = std::path::PathBuf::from(&options.data_root);
    let opened = client
        .initialize(InitializeSession {
            services_only: false,
            use_saved_provider: false,
            attachment: Some(Attachment {
                editor_instance_id: "garden-editor".into(),
                request_id: "garden-open".into(),
                document_id: forge_buffer::identity::DocumentId("garden-doc".into()),
                view_id: forge_buffer::identity::ViewId("garden-view".into()),
                width: Default::default(),
                viewport_rows: None,
            }),
            initialize: options,
        })
        .await?;
    let snapshot: SessionSnapshot = opened
        .decode_result()?
        .context("missing provisional session")?;
    let session = snapshot.session.id;
    #[expect(
        clippy::disallowed_methods,
        reason = "observe the provisional session through an independent history reader"
    )]
    let store = forge_harness::history::HistoryStore::read_only(&data_root)?;
    Ok((session, store))
}

#[derive(serde::Deserialize)]
struct Readiness {
    execution_ready: bool,
    error: Option<String>,
}

/// Keep an admitted draft in memory until the binding can be committed.
async fn provisional_input(fail: bool, stop: bool) -> Result<()> {
    use forge_harness::protocol::input::{ApplyInput, CancelTurn};
    use forge_test::protocol::input::GetInput;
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
                        ProviderErrorKind::Rejected,
                    ))
                } else {
                    Ok(())
                }
            }
        }
    });
    providers.session(crate::with_models(native));
    let host = crate::service_with(&providers);
    let mut client = Client::new(&host);
    let (session, store) = attach_interactive(&mut client, &root).await?;
    entered.notified().await;
    assert!(store.load_session(&session)?.is_none());
    let receipt = client
        .rpc(
            Some(&session),
            ApplyInput::submit("garden", "Water seedlings")?,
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
        let mut follow_up = ApplyInput::submit("flowers", "Plant flowers")?;
        follow_up.operation.pause_revision = queue.pause_revision;
        follow_up.operation.after_pause = queue.pause_operation_id;
        let resumed = client.rpc(Some(&session), follow_up).await?;
        assert!(resumed.error.is_none());
        let turn = turns
            .recv()
            .await
            .context("new input did not reach the provider")?;
        assert_eq!(turn.input.label(), "Plant flowers");
        assert_eq!(
            settled(&store, &session, 1).await?[0].prompt,
            "Plant flowers"
        );
    } else {
        let turn = turns
            .recv()
            .await
            .context("admitted input did not reach the provider")?;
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
async fn stop_before_interactive_open_restores_the_unsent_draft() -> Result<()> {
    provisional_input(false, true).await
}
