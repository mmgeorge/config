use super::*;
use crate::provider::ScopeOwner;
use crate::provider::test_support::ProviderTestSession;
use crate::storage::test::retain_resume_checkpoint;
use forge_provider_api::{
    ProviderError, ProviderFailure, ProviderFailureKind, ProviderOperation,
    events::{self, ProviderEventSink},
    provider::Provider,
    session::{BindingId, InputAcceptance, PromptRequest, SessionBinding, SessionRequest},
    terminal::TerminalInventory,
};
use std::{
    collections::HashMap,
    sync::{
        Arc, Mutex as StandardMutex,
        atomic::{AtomicBool, AtomicUsize, Ordering},
    },
};
use tokio::sync::Mutex;

const MISSING_THREAD_MESSAGE: &str = "Thread missing-provider-thread is unavailable\nOwner α";

struct StartupProvider {
    entered: Notify,
    release: tokio::sync::Semaphore,
    calls: AtomicUsize,
    request: StandardMutex<Vec<SessionRequest>>,
    fail: bool,
    starting: AtomicBool,
    sinks: Mutex<HashMap<BindingId, ProviderEventSink>>,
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
        self.request.lock().unwrap().push(request.clone());
        self.starting.store(true, Ordering::Release);
        self.entered.notify_one();
        tokio::select! {
            permit = self.release.acquire() => permit.map_err(|_| ProviderError::Cancelled)?.forget(),
            interruption = context.interrupted() => {
                if self.provisional {
                    return Err(provisional_open_cancellation());
                }
                self.starting.store(false, Ordering::Release);
                return Err(interruption.failure(ProviderOperation::ThreadOpen, forge_provider_api::ProviderPhase::Preparation, forge_provider_api::FailureDisposition::Unchanged));
            }
        }
        if let Err(error) = context.check_admission(ProviderOperation::ThreadOpen) {
            self.starting.store(false, Ordering::Release);
            return Err(error);
        }
        if request
            .history
            .resume_id()
            .is_some_and(|id| id.as_str() == "missing-provider-thread")
        {
            self.starting.store(false, Ordering::Release);
            return Err(ProviderError::from_failure(
                ProviderFailure::new(
                    ProviderOperation::ThreadOpen,
                    ProviderFailureKind::SessionMissing,
                ),
                Some(MISSING_THREAD_MESSAGE.into()),
            ));
        }
        if self.fail {
            self.starting.store(false, Ordering::Release);
            return Err(startup_failure(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::Initialization,
            ));
        }
        let binding_id = BindingId::new(uuid::Uuid::new_v4().to_string()).map_err(|_| {
            startup_failure(ProviderOperation::ThreadOpen, ProviderFailureKind::Unknown)
        })?;
        let scope = forge_provider_api::EventScope::Binding {
            thread_id: forge_provider_api::ThreadId::from(request.owner().clone()),
        };
        let (sink, stream) = events::channel(binding_id.clone(), scope);
        self.sinks.lock().await.insert(binding_id.clone(), sink);
        self.starting.store(false, Ordering::Release);
        Ok(forge_provider_api::OpenedSession {
            capabilities: forge_provider_api::capability::CapabilityManifest::from_descriptor(
                self.descriptor(),
            ),
            events: stream,
            binding: SessionBinding {
                thread_id: request.thread_id.clone(),
                id: binding_id,
                provider_session_id: Some(request.history.resume_id().cloned().unwrap_or_else(
                    || {
                        "prepared-provider-thread"
                            .to_owned()
                            .try_into()
                            .expect("fixture provider ID is valid")
                    },
                )),
            },
        })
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
        binding: &BindingId,
    ) -> std::result::Result<(), ProviderError> {
        context.check_admission(ProviderOperation::ThreadClose)?;
        self.sinks.lock().await.remove(binding);
        Ok(())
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
        self.starting.store(false, Ordering::Release);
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
        context.check_admission(ProviderOperation::Shutdown)?;
        self.sinks.lock().await.clear();
        Ok(())
    }
    async fn terminal_list(
        &self,
        context: forge_provider_api::OperationContext,
        _: &BindingId,
    ) -> std::result::Result<TerminalInventory, ProviderError> {
        context.check_admission(ProviderOperation::TerminalList)?;
        Ok(TerminalInventory {
            terminal: Vec::new(),
            complete: !(self.starting.load(Ordering::Acquire)),
        })
    }
}

impl StartupProvider {
    fn descriptor(&self) -> forge_provider_api::ProviderDescriptor {
        forge_provider_fixtures::catalog()
            .descriptor(
                &forge_provider_fixtures::catalog()
                    .nonselectable_id()
                    .expect("registry fixture identity"),
            )
            .expect("registry fixture descriptor")
    }

    fn new(fail: bool, permits: usize) -> Self {
        Self {
            entered: Notify::new(),
            release: tokio::sync::Semaphore::new(permits),
            calls: AtomicUsize::new(0),
            request: StandardMutex::new(Vec::new()),
            fail,
            starting: AtomicBool::new(false),
            sinks: Mutex::new(HashMap::new()),
            provisional: false,
            pending_open: StandardMutex::new(None),
            collected_open: AtomicUsize::new(0),
        }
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

/// Publish a fixture provider into the controller and its broker before startup runs.
async fn install_startup_provider(
    controller: &Arc<SessionController>,
    provider: &Arc<StartupProvider>,
) -> Result<ProviderTestSession> {
    let provider_fixture = ProviderTestSession::from_registered(
        forge_provider_api::registry::RegisteredProvider::new(
            provider.descriptor(),
            provider.clone(),
            None,
        ),
    )?;
    *controller.provider.write().unwrap() = provider_fixture.provider_handle();
    controller
        .broker
        .lock()
        .await
        .set_provider_for_test(provider_fixture.provider_handle());
    Ok(provider_fixture)
}

/// Read the first startup error sent to the editor.
async fn startup_notice(output: &mut forge_protocol::outbound::MessageReceiver) -> Result<String> {
    let text = loop {
        let frame = output.recv().await?.expect("startup notification");
        let bytes = frame.bytes();
        let body = bytes
            .splitn(2, |byte| *byte == b'{')
            .nth(1)
            .expect("JSON frame");
        let value: serde_json::Value = serde_json::from_slice(&[b"{", body].concat())?;
        if value["event"] == "provider_event" && value["payload"]["kind"] == "error" {
            break value["payload"]["text"]
                .as_str()
                .expect("error text")
                .to_owned();
        }
    };
    Ok(text)
}

/// Compare the cached startup failure with the event published to the editor.
async fn assert_startup_failure(controller: &Arc<SessionController>) -> Result<()> {
    let (sink, mut output) = forge_protocol::outbound::channel();
    controller.start_provider(&sink).await;
    controller
        .provider_startup
        .lock()
        .await
        .as_mut()
        .unwrap()
        .await?;
    let cached = controller.provider_startup_error.lock().unwrap().clone();
    let published = startup_notice(&mut output).await?;
    assert_eq!(cached.as_deref(), Some(published.as_str()));
    assert_eq!(published.matches(MISSING_THREAD_MESSAGE).count(), 1);
    Ok(())
}

#[tokio::test]
async fn provider_error_message_startup_diagnostic_retains_missing_saved_history() -> Result<()> {
    provider_startup_retains_saved_history_case(None, true).await
}

/// Report both selected MCP sources before starting a provider for an empty session.
#[tokio::test]
async fn startup_diagnostic_reports_duplicate_mcp_sources() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let root = fixture.path();
    let data = root.join("data");
    let workspace = root.join("workspace");
    let global = root
        .join("rulesync-global")
        .join(".rulesync")
        .join("mcp.json");
    let local = workspace.join(".rulesync").join("mcp.json");
    for (path, command) in [(&global, "global-command"), (&local, "local-command")] {
        std::fs::create_dir_all(path.parent().unwrap())?;
        std::fs::write(
            path,
            serde_json::to_vec(&json!({
                "mcpServers": {"play-mcp": {"command": command}}
            }))?,
        )?;
    }
    let diff = forge_diff::engine::DiffEngine::new(forge_diff::cache::CacheLimits::default(), 1);
    let syntax = forge_syntax::syntax::SourceAnalysis::new(diff.analysis_pool());
    let service = SessionFixture::new(Arc::new(RepositoryStore::default()), diff, syntax);
    let response = service
        .open_session(
            1,
            serde_json::from_value(json!({
                "workspace":workspace, "data_root":data, "config_dir":root,
                "client_id":"duplicate-mcp-fixture", "provider":{"kind":"mock","command":[]},
            }))?,
        )
        .await?;
    let id = response
        .result()
        .and_then(|value| value.pointer("/session/id"))
        .and_then(serde_json::Value::as_str)
        .expect("fixture opened a session");
    let controller = service.registry().await?.resolve(id).await?;
    let native = Arc::new(StartupProvider::new(false, 1));
    let mut descriptor = native.descriptor();
    descriptor.capability.integration.resource_target = Some("copilotcli".into());
    let permission_store = Arc::new(std::sync::RwLock::new(
        crate::permissions::store::PermissionStore::load(root.join("permissions.json"), root)?,
    ));
    let provider = Arc::new(crate::provider::Provider::new(
        forge_provider_fixtures::catalog(),
        forge_provider_api::registry::RegisteredProvider::new(descriptor, native.clone(), None),
        Arc::new(crate::provider::approval::PermissionCoordinator::new(
            permission_store,
        )),
        Arc::new(crate::trace::open(&data)?),
        data,
    ));
    *controller.provider.write().unwrap() = provider.clone();
    controller
        .broker
        .lock()
        .await
        .set_provider_for_test(provider);
    let (sink, mut output) = forge_protocol::outbound::channel();
    controller.start_provider(&sink).await;
    let text = startup_notice(&mut output).await?;
    assert_eq!(native.calls.load(Ordering::Acquire), 0);
    for expected in [
        "play-mcp",
        global.to_str().unwrap(),
        local.to_str().unwrap(),
        "Disable one",
    ] {
        assert!(text.contains(expected), "{text}");
    }
    Ok(())
}

#[tokio::test(start_paused = true)]
async fn service_shutdown_collects_the_exact_provisional_provider_open() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let data_root = fixture.path().join("data");
    let mut parameters = json!({
        "workspace":fixture.path(), "data_root":data_root,
        "client_id":"shutdown-open-fixture", "provider":{"kind":"mock","command":[]},
    });
    let broker = HarnessBroker::initialize(
        forge_provider_fixtures::catalog(),
        serde_json::from_value(parameters.clone())?,
    )?;
    let session = broker.snapshot()?.session.id;
    drop(broker);
    {
        let mut store = SqliteStore::open(&data_root)?;
        let mut retained = store.acquire_session_lease(&session, "shutdown-open-fixture")?;
        retained.provider_session_id = Some("retained-native-thread".into());
        store.save_owned_session(&retained, "shutdown-open-fixture")?;
        retain_resume_checkpoint(&data_root, &session, "retained-native-checkpoint")?;
    }
    let diff = forge_diff::engine::DiffEngine::new(forge_diff::cache::CacheLimits::default(), 1);
    let syntax = forge_syntax::syntax::SourceAnalysis::new(diff.analysis_pool());
    let service = SessionFixture::new(Arc::new(RepositoryStore::default()), diff, syntax);
    parameters["session_id"] = json!(&session);
    let opened = service
        .open_session(1, serde_json::from_value(parameters)?)
        .await?;
    assert!(opened.error().is_none(), "{:?}", opened.error());
    let registry = service.registry().await?;
    let controller = registry.resolve(&session).await?;
    let mut provider = StartupProvider::new(false, 0);
    provider.provisional = true;
    let provider = Arc::new(provider);
    let _provider_fixture = install_startup_provider(&controller, &provider).await?;
    let (sink, _output) = forge_protocol::outbound::channel();
    service.start_provider_session(&session, &sink).await?;
    provider.entered.notified().await;
    assert!(provider.starting.load(Ordering::Acquire));
    assert_eq!(
        provider.request.lock().unwrap()[0]
            .history
            .resume_id()
            .map(|id| id.as_str()),
        Some("retained-native-thread")
    );

    service.shutdown(Duration::from_secs(2)).await?;
    assert_eq!(provider.collected_open.load(Ordering::Acquire), 1);
    assert_eq!(provider.calls.load(Ordering::Acquire), 1);
    assert!(controller.exchange_task.lock().await.is_none());
    assert!(service.registry().await.is_err());
    let mut store = SqliteStore::open(&data_root)?;
    let reopened = store.acquire_session_lease(&session, "after-shutdown")?;
    assert_eq!(
        reopened.provider_session_id.as_deref(),
        Some("retained-native-thread")
    );
    assert_eq!(
        reopened.provider_checkpoint_id.as_deref(),
        Some("retained-native-checkpoint")
    );
    Ok(())
}

/// Run one saved-identity variant, each in its own test so it reports independently and stays
/// within the per-test time limit.
async fn provider_startup_retains_saved_history_case(
    checkpoint: Option<&str>,
    has_exchange: bool,
) -> Result<()> {
    use crate::exchange::{Exchange, ExchangeOutcome, ExchangeState};

    {
        let fixture = tempfile::tempdir()?;
        let parameters = json!({
            "workspace":fixture.path(), "data_root":fixture.path().join("data"),
            "client_id":"resume-fixture", "provider":{"kind":"mock","command":[]},
        });
        let broker = HarnessBroker::initialize(
            forge_provider_fixtures::catalog(),
            serde_json::from_value(parameters.clone())?,
        )?;
        let session_id = broker.snapshot()?.session.id;
        drop(broker);
        let data_root = fixture.path().join("data");
        let mut store = SqliteStore::open(&data_root)?;
        let mut session = store.acquire_session_lease(&session_id, "resume-fixture")?;
        session.provider_session_id = Some("missing-provider-thread".into());
        store.save_owned_session(&session, "resume-fixture")?;
        if let Some(checkpoint) = checkpoint {
            retain_resume_checkpoint(&data_root, &session.id, checkpoint)?;
        }
        store.rename_owned_session(
            &session.id,
            "resume-fixture",
            "Renamed before the first exchange",
            None,
            session.updated_at_ms + 1,
        )?;
        let exchange_id = if has_exchange {
            let mut exchange: Exchange = serde_json::from_value(json!({
                "id":"failed-exchange","session_id":session.id,"agent_id":session.primary_agent_id,
                "ordinal":1,"prompt":"Keep this request","kind":"chat","state":"running",
                "disposition":"current","turn":[],"node_list":[],"created_at_ms":1,
                "awaiting_input":false,"duration_ms":0,"metrics":{},"comment":[],
                "attributed_matches_checkpoint":false
            }))?;
            {
                store.save_allocated_exchange_opening(&mut exchange, None, None)?;
            }
            exchange.finish(ExchangeOutcome::Failed, 2)?;
            {
                store.save_event_exchange_close(&exchange)?;
            }
            Some(exchange.id)
        } else {
            None
        };
        drop(store);
        let broker = HarnessBroker::initialize(
            forge_provider_fixtures::catalog(),
            serde_json::from_value(parameters)?,
        )?;
        let controller = SessionController::new(broker).await?;
        let provider = Arc::new(StartupProvider::new(false, 2));
        let _provider_fixture = install_startup_provider(&controller, &provider).await?;
        assert_startup_failure(&controller).await?;
        assert!(!controller.provider_ready().await);
        assert_eq!(provider.calls.load(Ordering::Acquire), 1);
        let reader = SqliteStore::read_only(&controller.data_root)?;
        let persisted = reader
            .load_session(&session.id)?
            .context("missing session")?;
        let expected = (checkpoint.is_some() || has_exchange).then_some("missing-provider-thread");
        assert_eq!(persisted.provider_session_id.as_deref(), expected);
        assert_eq!(
            controller
                .catalog_request
                .read()
                .await
                .provider_session_id
                .as_ref()
                .map(|id| id.as_str()),
            expected
        );
        assert_eq!(persisted.name, "Renamed before the first exchange");
        if let Some(exchange_id) = exchange_id {
            let original = reader
                .load_exchange(&exchange_id)?
                .context("missing saved exchange")?;
            assert_eq!(original.state(), ExchangeState::Failed);
            assert_eq!(original.prompt, "Keep this request");
        }
        controller.finish_exchange_owner().await?;
    }
    Ok(())
}

/// Open the conversation before input and retain that same binding for the first prompt.
#[tokio::test]
async fn provider_startup_opens_without_a_prompt_and_first_input_reuses_binding() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let data_root = Arc::new(tempfile::tempdir()?);
    crate::checks::configure_fixture(fixture.path());
    let descriptor = forge_provider_fixtures::catalog()
        .descriptor(
            &forge_provider_fixtures::catalog()
                .nonselectable_id()
                .expect("mock fixture identity"),
        )
        .expect("mock fixture descriptor");
    let native = crate::provider::test_support::EventFixtureProvider::new(
        descriptor,
        |request, _, start, _| async move {
            start.observed(1).await?;
            Ok(crate::provider::test_support::native_result(
                &request,
                forge_provider_api::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                },
            ))
        },
    );
    native.with_models(vec![serde_json::from_value(json!({
        "id":"mock-model", "reasoning":["low","medium","high"],
        "context_window":[], "vision":false, "is_default":true,
    }))?]);
    let opens = Arc::new(AtomicUsize::new(0));
    native.with_session_open({
        let opens = opens.clone();
        move |_| {
            opens.fetch_add(1, Ordering::AcqRel);
            async { Ok(()) }
        }
    });
    let provider_fixture = ProviderTestSession::from_native_in(native, data_root.clone())?;
    let parameters = json!({
        "workspace":fixture.path(), "data_root":data_root.path(),
        "client_id":"interactive-open-fixture", "provider":{"kind":"mock","command":[]},
    });
    let mut broker = HarnessBroker::initialize(
        forge_provider_fixtures::catalog(),
        serde_json::from_value(parameters)?,
    )?;
    broker.set_provider_for_test(provider_fixture.provider_handle());
    let id = broker.snapshot()?.session.id;
    let preview = broker
        .dispatch(Request {
            id: 1,
            method: "session.preview".into(),
            params: json!({"session_id": id}),
        })
        .await;
    assert!(preview.response.error().is_none());
    assert_eq!(opens.load(Ordering::Acquire), 0);
    let controller = SessionController::new(broker).await?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<(), anyhow::Error>(())
    });
    controller.start_provider(&sink).await;
    controller
        .provider_startup
        .lock()
        .await
        .as_mut()
        .unwrap()
        .await?;
    assert!(controller.provider_ready().await);
    let catalog = controller.catalog_request.read().await.clone();
    let opened = controller.provider_handle().query_context(&catalog).await?;
    assert!(matches!(
        opened,
        forge_provider_api::QueryContext::Binding(_)
    ));
    let session = controller.observer.session_id().to_owned();
    assert!(
        SqliteStore::read_only(&controller.data_root)?
            .list_exchange(&session)?
            .is_empty()
    );
    controller.attach_input(&sink).await?;
    super::prompt::apply(
        &controller,
        forge_protocol::message::Request {
            id: 1,
            method: "session.active.prompt.submit".into(),
            params: json!({"operation_id":"first-input","text":"Open the conversation"}),
        },
        &sink,
    )
    .await?;
    let retained = async {
        loop {
            let store = SqliteStore::read_only(&controller.data_root)?;
            if store
                .list_exchange(&session)?
                .iter()
                .any(|exchange| exchange.is_finished())
                && let Some(history) = store
                    .load_session(&session)?
                    .and_then(|session| session.provider_session_id)
            {
                return Ok::<_, anyhow::Error>(history);
            }
            tokio::task::yield_now().await;
        }
    }
    .await?;
    assert_eq!(opens.load(Ordering::Acquire), 1);
    assert_eq!(
        controller.provider_handle().query_context(&catalog).await?,
        opened
    );
    assert_eq!(
        controller
            .observer
            .snapshot()?
            .session
            .provider_session_id
            .as_deref(),
        Some(retained.as_str())
    );
    controller.input_stopping.store(true, Ordering::Release);
    controller.coordinator.submissions.changed.notify_one();
    controller.finish_exchange_owner().await?;
    provider_fixture.provider_handle().shutdown().await?;
    controller.finish_session_events().await?;
    reader.abort();
    Ok(())
}
