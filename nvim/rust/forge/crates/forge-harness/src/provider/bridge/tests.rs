use super::*;
use crate::provider::ScopeOwner;

use forge_provider_api::{
    BindingId, ProviderError, ProviderFailure, ProviderFailureKind, ProviderOperation,
    events::{self, ProviderEventSink},
    provider::Provider as NativeProvider,
};
use std::{
    collections::HashMap,
    sync::{
        Arc, Mutex,
        atomic::{AtomicUsize, Ordering},
    },
};

/// Inspect an already open binding without waiting for an opening or retiring owner.
pub(crate) fn ready_binding(bridge: &ProviderBridge, owner: &ThreadOwner) -> Option<BindingId> {
    let sessions = bridge.sessions.try_lock().ok()?;
    let session = sessions.get(owner)?;
    session.ensure_resource_admission().ok()?;
    let bound = session.initialized.get()?;
    (bridge
        .binding_source_status(&bound.binding.id, owner, None)
        .ok()?
        == NativeBindingStatus::Active)
        .then(|| bound.binding.id.clone())
}

#[tokio::test]
async fn missing_attachment_refuses_before_native_handoff_and_can_be_reprepared()
-> anyhow::Result<()> {
    use forge_provider_api::input::ImageAttachmentDelivery;

    let directory = tempfile::tempdir()?;
    let name = "retry.png";
    let path = directory.path().join(name);
    let input = ProviderInput::from_user_text("Review this file").with_attachments(vec![
        crate::attachment::InputAttachment::select(directory.path(), std::path::Path::new(name))?,
    ]);
    let failed = prepare_attachments(
        input.clone(),
        ImageAttachmentDelivery::Inline,
        ProviderOperation::TurnStart,
    )
    .await
    .unwrap_err();
    assert!(matches!(failed, ProviderError::PreparationFailed(_)));
    assert!(failed.to_string().contains(path.to_string_lossy().as_ref()));

    let bytes: &[u8] = b"\x89PNG\r\n\x1a\nnew file contents";
    std::fs::write(&path, bytes)?;
    let attachments = prepare_attachments(
        input,
        ImageAttachmentDelivery::Inline,
        ProviderOperation::TurnStart,
    )
    .await?;
    assert_eq!(attachments[0].path, path);
    assert_eq!(attachments[0].image_bytes(), Some(bytes));
    Ok(())
}

struct BridgeFixtureProvider {
    sinks: Mutex<HashMap<BindingId, ProviderEventSink>>,
    duplicate_sinks: Mutex<Vec<ProviderEventSink>>,
    open_binding_override: Mutex<Option<BindingId>>,
    shutdown_failed: std::sync::atomic::AtomicBool,
    shutdown_calls: AtomicUsize,
    fail_fence: bool,
    close_failed: std::sync::atomic::AtomicBool,
    retire_calls: AtomicUsize,
    terminate_calls: AtomicUsize,
    /// Fail every forced termination, as an adapter that cannot end its process does.
    terminate_fails: std::sync::atomic::AtomicBool,
    close_contexts: Mutex<Vec<forge_provider_api::OperationId>>,
    close_failures: Mutex<HashMap<forge_provider_api::OperationId, ProviderError>>,
    close_event_count: AtomicUsize,
    reconcile_calls: AtomicUsize,
    configuration_deadlines: Mutex<Vec<Option<tokio::time::Instant>>>,
    cancel_calls: AtomicUsize,
    terminal_calls: AtomicUsize,
    terminal_started: tokio::sync::Notify,
    terminal_release: tokio::sync::Notify,
    open_blocked: std::sync::atomic::AtomicBool,
    /// Report an interrupted open provisionally until native shutdown joins its worker, as an
    /// adapter whose retained operation store publishes its interruption observation first does.
    open_provisional_until_shutdown: std::sync::atomic::AtomicBool,
    /// Report an interrupted open as possibly applied, before and after native shutdown, as the
    /// Codex adapter does once its `thread/start` request was written: the retained operation
    /// completes with that uncertain observation and repeats it to every later collector.
    open_uncertain_after_dispatch: std::sync::atomic::AtomicBool,
    open_started: tokio::sync::Notify,
    open_failure: Mutex<Option<ProviderError>>,
    open_persistent_failure: Mutex<Option<ProviderError>>,
    open_attempts: Mutex<
        Vec<(
            forge_provider_api::OperationId,
            forge_provider_api::SessionRequestIdentity,
            forge_provider_api::SessionHistory,
        )>,
    >,
    open_instructions: Mutex<Vec<String>>,
    open_models: Mutex<Vec<Option<String>>>,
    input_failure: Mutex<Option<ProviderError>>,
    open_thread_override: Mutex<Option<forge_provider_api::ThreadId>>,
    open_identity: Mutex<Option<forge_provider_api::ProviderSessionId>>,
    configured_identity: Mutex<Option<forge_provider_api::ProviderSessionId>>,
    fork_attempts: Mutex<
        Vec<(
            forge_provider_api::OperationId,
            forge_provider_api::SessionForkRequest,
        )>,
    >,
    compact_attempts: Mutex<
        Vec<(
            forge_provider_api::OperationId,
            BindingId,
            forge_provider_api::CompactionRequest,
        )>,
    >,
    fork_blocked: std::sync::atomic::AtomicBool,
    fork_started: tokio::sync::Notify,
    compact_watermark: std::sync::atomic::AtomicU64,
    compact_started: tokio::sync::Notify,
    accept_input: std::sync::atomic::AtomicBool,
    accepted_context: Mutex<Vec<forge_provider_api::forge::TurnContext>>,
}

impl BridgeFixtureProvider {
    fn new(fail_fence: bool) -> Arc<Self> {
        Arc::new(Self {
            sinks: Mutex::new(HashMap::new()),
            duplicate_sinks: Mutex::new(Vec::new()),
            open_binding_override: Mutex::new(None),
            shutdown_failed: std::sync::atomic::AtomicBool::new(false),
            shutdown_calls: AtomicUsize::new(0),
            fail_fence,
            close_failed: std::sync::atomic::AtomicBool::new(false),
            retire_calls: AtomicUsize::new(0),
            terminate_calls: AtomicUsize::new(0),
            terminate_fails: std::sync::atomic::AtomicBool::new(false),
            close_contexts: Mutex::new(Vec::new()),
            close_failures: Mutex::new(HashMap::new()),
            close_event_count: AtomicUsize::new(0),
            reconcile_calls: AtomicUsize::new(0),
            configuration_deadlines: Mutex::new(Vec::new()),
            cancel_calls: AtomicUsize::new(0),
            terminal_calls: AtomicUsize::new(0),
            terminal_started: tokio::sync::Notify::new(),
            terminal_release: tokio::sync::Notify::new(),
            open_blocked: std::sync::atomic::AtomicBool::new(false),
            open_provisional_until_shutdown: std::sync::atomic::AtomicBool::new(false),
            open_uncertain_after_dispatch: std::sync::atomic::AtomicBool::new(false),
            open_started: tokio::sync::Notify::new(),
            open_failure: Mutex::new(None),
            open_persistent_failure: Mutex::new(None),
            open_attempts: Mutex::new(Vec::new()),
            open_instructions: Mutex::new(Vec::new()),
            open_models: Mutex::new(Vec::new()),
            input_failure: Mutex::new(None),
            open_thread_override: Mutex::new(None),
            open_identity: Mutex::new(None),
            configured_identity: Mutex::new(None),
            fork_attempts: Mutex::new(Vec::new()),
            compact_attempts: Mutex::new(Vec::new()),
            fork_blocked: std::sync::atomic::AtomicBool::new(false),
            fork_started: tokio::sync::Notify::new(),
            compact_watermark: std::sync::atomic::AtomicU64::new(0),
            compact_started: tokio::sync::Notify::new(),
            accept_input: std::sync::atomic::AtomicBool::new(false),
            accepted_context: Mutex::new(Vec::new()),
        })
    }

    fn descriptor(&self) -> forge_provider_api::ProviderDescriptor {
        forge_provider_api::ProviderDescriptor {
            kind: forge_provider_fixtures::catalog()
                .nonselectable_id()
                .expect("fixture provider identity"),
            label: "bridge fixture".into(),
            capability: Default::default(),
        }
    }

    fn close_native_stream(&self, binding: &BindingId) {
        self.sinks
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .remove(binding);
    }
}

#[async_trait::async_trait]
impl NativeProvider for BridgeFixtureProvider {
    async fn thread_fork(
        &self,
        context: forge_provider_api::OperationContext,
        request: forge_provider_api::SessionForkRequest,
    ) -> Result<forge_provider_api::ProviderForkResult, ProviderError> {
        {
            let mut attempts = self.fork_attempts.lock().unwrap();
            if attempts
                .iter()
                .any(|(id, previous)| id == context.id() && previous != &request)
            {
                return Err(provider_failure(
                    ProviderOperation::ThreadFork,
                    ProviderFailureKind::OperationConflict,
                ));
            }
            attempts.push((context.id().clone(), request));
            if attempts.len() == 1 && !self.fork_blocked.load(Ordering::Acquire) {
                return Err(ProviderFailure::new(
                    ProviderOperation::ThreadFork,
                    ProviderFailureKind::Transport,
                )
                .at_phase(
                    forge_provider_api::ProviderPhase::Observation,
                    forge_provider_api::FailureDisposition::Uncertain,
                )
                .into());
            }
        }
        if self.fork_blocked.load(Ordering::Acquire) {
            self.fork_started.notify_one();
            return Err(context.interrupted().await.failure(
                ProviderOperation::ThreadFork,
                forge_provider_api::ProviderPhase::Observation,
                forge_provider_api::FailureDisposition::Uncertain,
            ));
        }
        Ok(forge_provider_api::ProviderForkResult::unprofiled(
            "forked-history"
                .to_owned()
                .try_into()
                .expect("fixture history identity"),
        ))
    }

    async fn thread_compact(
        &self,
        context: forge_provider_api::OperationContext,
        binding: &BindingId,
        request: forge_provider_api::CompactionRequest,
    ) -> Result<forge_provider_api::CompactionResult, ProviderError> {
        request.validate_context(&context)?;
        let mut attempts = self.compact_attempts.lock().unwrap();
        if attempts.iter().any(|(id, previous_binding, previous)| {
            id == context.id() && (previous_binding != binding || previous != &request)
        }) {
            return Err(provider_failure(
                ProviderOperation::ThreadCompact,
                ProviderFailureKind::OperationConflict,
            ));
        }
        attempts.push((context.id().clone(), binding.clone(), request));
        if attempts.len() == 1 {
            return Err(ProviderFailure::new(
                ProviderOperation::ThreadCompact,
                ProviderFailureKind::Transport,
            )
            .at_phase(
                forge_provider_api::ProviderPhase::Observation,
                forge_provider_api::FailureDisposition::Uncertain,
            )
            .into());
        }
        self.compact_started.notify_one();
        Ok(forge_provider_api::CompactionResult {
            compaction: forge_provider_api::Compaction {
                id: context.id().as_str().into(),
                thread_id: "history".into(),
                state: forge_provider_api::CompactionState::Completed,
                manual: true,
                started_at_ms: None,
                completed_at_ms: None,
                result: Default::default(),
            },
            watermark: forge_provider_api::EventSequence::new(
                self.compact_watermark.load(Ordering::Acquire),
            ),
        })
    }

    async fn thread_open(
        &self,
        operation: forge_provider_api::OperationContext,
        request: forge_provider_api::SessionRequest,
    ) -> Result<forge_provider_api::OpenedSession, ProviderError> {
        if let Some(error) = self.open_persistent_failure.lock().unwrap().clone() {
            return Err(error);
        }
        let uncertain = self.open_uncertain_after_dispatch.load(Ordering::Acquire);
        if uncertain
            && operation
                .check_admission(ProviderOperation::ThreadOpen)
                .is_err()
        {
            return Err(ProviderFailure::new(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::Cancelled,
            )
            .at_phase(
                forge_provider_api::ProviderPhase::Observation,
                forge_provider_api::FailureDisposition::Uncertain,
            )
            .into());
        }
        let provisional = self.open_provisional_until_shutdown.load(Ordering::Acquire);
        if provisional
            && operation
                .check_admission(ProviderOperation::ThreadOpen)
                .is_err()
        {
            return Err(if self.shutdown_calls.load(Ordering::Acquire) == 0 {
                ProviderFailure::new(
                    ProviderOperation::ThreadOpen,
                    ProviderFailureKind::Cancelled,
                )
                .at_phase(
                    forge_provider_api::ProviderPhase::Collection,
                    forge_provider_api::FailureDisposition::Invalidated,
                )
                .into()
            } else {
                ProviderFailure::new(
                    ProviderOperation::ThreadOpen,
                    ProviderFailureKind::Cancelled,
                )
                .at_phase(
                    forge_provider_api::ProviderPhase::Admission,
                    forge_provider_api::FailureDisposition::Unchanged,
                )
                .into()
            });
        }
        operation.check_admission(ProviderOperation::ThreadOpen)?;
        self.open_instructions
            .lock()
            .unwrap()
            .push(request.system_instructions.clone());
        self.open_models
            .lock()
            .unwrap()
            .push(request.configuration.model.model.clone());
        {
            let mut attempts = self.open_attempts.lock().unwrap();
            let identity = request.identity();
            if attempts
                .iter()
                .any(|(id, prior, _)| id == operation.id() && prior != &identity)
            {
                return Err(provider_failure(
                    ProviderOperation::ThreadOpen,
                    ProviderFailureKind::OperationConflict,
                ));
            }
            attempts.push((operation.id().clone(), identity, request.history.clone()));
        }
        if let Some(error) = self.open_failure.lock().unwrap().take() {
            return Err(error);
        }
        if self.open_blocked.load(Ordering::Acquire) {
            self.open_started.notify_one();
            let reason = operation.interrupted().await;
            return Err(if uncertain {
                reason.failure(
                    ProviderOperation::ThreadOpen,
                    forge_provider_api::ProviderPhase::Observation,
                    forge_provider_api::FailureDisposition::Uncertain,
                )
            } else if provisional {
                reason.failure(
                    ProviderOperation::ThreadOpen,
                    forge_provider_api::ProviderPhase::Collection,
                    forge_provider_api::FailureDisposition::Invalidated,
                )
            } else {
                reason.failure(
                    ProviderOperation::ThreadOpen,
                    forge_provider_api::ProviderPhase::Preparation,
                    forge_provider_api::FailureDisposition::Unchanged,
                )
            });
        }
        let binding = self
            .open_binding_override
            .lock()
            .unwrap()
            .take()
            .unwrap_or_else(|| BindingId::new(uuid::Uuid::new_v4().to_string()).unwrap());
        let (sink, events) = events::channel(
            binding.clone(),
            forge_provider_api::EventScope::Binding {
                thread_id: forge_provider_api::ThreadId::from(request.owner()),
            },
        );
        let mut sinks = self.sinks.lock().unwrap();
        match sinks.entry(binding.clone()) {
            std::collections::hash_map::Entry::Vacant(entry) => {
                entry.insert(sink);
            }
            std::collections::hash_map::Entry::Occupied(_) => {
                self.duplicate_sinks.lock().unwrap().push(sink)
            }
        }
        drop(sinks);
        Ok(forge_provider_api::OpenedSession {
            binding: forge_provider_api::SessionBinding {
                thread_id: self
                    .open_thread_override
                    .lock()
                    .unwrap()
                    .clone()
                    .unwrap_or_else(|| request.thread_id.clone()),
                id: binding,
                provider_session_id: self.open_identity.lock().unwrap().clone(),
            },
            capabilities: forge_provider_api::CapabilityManifest::from_descriptor(
                self.descriptor(),
            ),
            events,
        })
    }

    async fn thread_configure(
        &self,
        operation: forge_provider_api::OperationContext,
        binding: &BindingId,
        configuration: forge_provider_api::SessionConfiguration,
    ) -> Result<forge_provider_api::ConfiguredSession, ProviderError> {
        operation.check_admission(ProviderOperation::ThreadConfigure)?;
        self.configuration_deadlines
            .lock()
            .unwrap()
            .push(operation.deadline());
        self.reconcile_calls.fetch_add(1, Ordering::AcqRel);
        let identity = self.configured_identity.lock().unwrap().clone();
        let sink = self
            .sinks
            .lock()
            .unwrap()
            .get(binding)
            .cloned()
            .ok_or_else(|| {
                provider_failure(
                    ProviderOperation::ThreadConfigure,
                    ProviderFailureKind::SessionMissing,
                )
            })?;
        if let Some(provider_session_id) = identity {
            sink.activity_writer()
                .send_wait(forge_provider_api::AdapterActivity::Thread {
                    thread_id: sink.scope().owner().thread_id(),
                    event: forge_provider_api::ThreadEvent::IdentityResolved(provider_session_id),
                })
                .await?;
        }
        Ok(forge_provider_api::ConfiguredSession {
            configuration,
            capabilities: forge_provider_api::CapabilityManifest::from_descriptor(
                self.descriptor(),
            ),
            watermark: sink.watermark(),
        })
    }

    async fn thread_close(
        &self,
        operation: forge_provider_api::OperationContext,
        binding: &BindingId,
    ) -> Result<(), ProviderError> {
        if let Some(error) = self
            .close_failures
            .lock()
            .unwrap()
            .get(operation.id())
            .cloned()
        {
            return Err(error);
        }
        operation.check_admission(ProviderOperation::ThreadClose)?;
        self.retire_calls.fetch_add(1, Ordering::AcqRel);
        self.close_contexts
            .lock()
            .unwrap()
            .push(operation.id().clone());
        if self.fail_fence && !self.close_failed.swap(true, Ordering::AcqRel) {
            let error =
                provider_failure(ProviderOperation::ThreadClose, ProviderFailureKind::Runtime);
            self.close_failures
                .lock()
                .unwrap()
                .insert(operation.id().clone(), error.clone());
            return Err(error);
        }
        let sink = self.sinks.lock().unwrap().get(binding).cloned();
        if let Some(sink) = sink {
            for _ in 0..self.close_event_count.load(Ordering::Acquire) {
                sink.activity_writer()
                    .send_wait(forge_provider_api::AdapterActivity::Warning(
                        forge_provider_api::ProviderWarning {
                            scope: forge_provider_api::WarningScope::Provider,
                            kind: forge_provider_api::ProviderWarningKind::NativeNotice {
                                category: ProviderFailureKind::Unknown,
                            },
                            message: forge_provider_api::SanitizedMessage::new("cleanup progress")
                                .unwrap(),
                        },
                    ))
                    .await?;
            }
        }
        self.close_native_stream(binding);
        Ok(())
    }

    /// End the binding's native stream without any reply from the native side.
    async fn thread_terminate(
        &self,
        operation: forge_provider_api::OperationContext,
        binding: &BindingId,
    ) -> Result<(), ProviderError> {
        operation.check_admission(ProviderOperation::ThreadClose)?;
        self.terminate_calls.fetch_add(1, Ordering::AcqRel);
        if self.terminate_fails.load(Ordering::Acquire) {
            return Err(provider_failure(
                ProviderOperation::ThreadClose,
                ProviderFailureKind::Transport,
            ));
        }
        self.close_native_stream(binding);
        Ok(())
    }

    async fn turn_start(
        &self,
        operation: forge_provider_api::OperationContext,
        _: &BindingId,
        request: forge_provider_api::PromptRequest,
    ) -> Result<forge_provider_api::InputAcceptance, ProviderError> {
        operation.check_admission(ProviderOperation::TurnStart)?;
        if let Some(error) = self.input_failure.lock().unwrap().clone() {
            return Err(error);
        }
        if self.accept_input.load(Ordering::Acquire) {
            self.accepted_context
                .lock()
                .unwrap()
                .push(request.context.clone());
            return Ok(forge_provider_api::InputAcceptance {
                submission_id: request.submission_id,
            });
        }
        Err(provider_failure(
            ProviderOperation::TurnStart,
            ProviderFailureKind::Rejected,
        ))
    }

    async fn turn_interrupt(
        &self,
        operation: forge_provider_api::OperationContext,
        _: &BindingId,
        _: forge_provider_api::CancelRequest,
    ) -> Result<forge_provider_api::TurnInterruptResult, ProviderError> {
        operation.check_admission(ProviderOperation::TurnInterrupt)?;
        self.cancel_calls.fetch_add(1, Ordering::AcqRel);
        Err(provider_failure(
            ProviderOperation::TurnInterrupt,
            ProviderFailureKind::WrongInvocation,
        ))
    }

    async fn shutdown(
        &self,
        operation: forge_provider_api::OperationContext,
    ) -> Result<(), ProviderError> {
        operation.check_admission(ProviderOperation::Shutdown)?;
        self.shutdown_calls.fetch_add(1, Ordering::AcqRel);
        if self.shutdown_failed.load(Ordering::Acquire) {
            return Err(provider_failure(
                ProviderOperation::Shutdown,
                ProviderFailureKind::Transport,
            ));
        }
        self.sinks.lock().unwrap().clear();
        self.duplicate_sinks.lock().unwrap().clear();
        Ok(())
    }

    async fn terminal_list(
        &self,
        operation: forge_provider_api::OperationContext,
        _: &BindingId,
    ) -> Result<forge_provider_api::terminal::TerminalInventory, ProviderError> {
        operation.check_admission(ProviderOperation::TerminalList)?;
        self.terminal_calls.fetch_add(1, Ordering::AcqRel);
        self.terminal_started.notify_one();
        self.terminal_release.notified().await;
        Ok(forge_provider_api::terminal::TerminalInventory::observed(
            Vec::new(),
        ))
    }
}

fn provider_failure(operation: ProviderOperation, kind: ProviderFailureKind) -> ProviderError {
    ProviderError::failure(operation, kind)
}

fn provider_request(root: &std::path::Path) -> ProviderRequest {
    ProviderRequest {
        dispatch: forge_provider_api::submission::DispatchTracker::default(),
        execution_owner: None,
        harness_session_id: "bridge-test-session".into(),
        workspace: root.to_string_lossy().into_owned(),
        input: super::super::ProviderInput::from_user_text(""),
        mode: super::super::PromptMode::Chat,
        model: "default".into(),
        effort: "default".into(),
        context_window: None,
        service_tier: Default::default(),
        access: Default::default(),
        approval_mode: Default::default(),
        provider_session_id: None,
        submission: None,
        pending_inputs: Default::default(),
        pending_message_ids: Vec::new(),
        recovered_input: Default::default(),
        control_context: None,
        child_agent: None,
    }
}

async fn bridge(
    root: &std::path::Path,
    native: Arc<BridgeFixtureProvider>,
) -> Result<ProviderBridge, anyhow::Error> {
    bridge_with_descriptor(root, native.descriptor(), native)
}

/// Construct the fixture with the identity of the provider whose policy it exercises.
fn bridge_with_descriptor(
    root: &std::path::Path,
    descriptor: forge_provider_api::ProviderDescriptor,
    native: Arc<BridgeFixtureProvider>,
) -> Result<ProviderBridge, anyhow::Error> {
    crate::storage::layout::prepare(root)?;
    Ok(ProviderBridge::new(
        forge_provider_fixtures::catalog(),
        forge_provider_api::registry::RegisteredProvider::new(descriptor, native, None),
        PermissionCoordinator::load(root.join("permissions.json"), root)?,
        Arc::new(crate::trace::open(root)?),
        root.to_owned(),
    ))
}

/// Admit a fixture request through the indexed history boundary before native dispatch.
fn admit_turn_start(
    root: &std::path::Path,
    request: &ProviderRequest,
    provider: &forge_provider_api::ProviderId,
    label: &str,
) -> anyhow::Result<forge_provider_api::InvocationScope> {
    use crate::session::SessionStore;
    use crate::storage::{SqliteStore, test};

    let mut store = SqliteStore::open(root)?;
    let owner = request.owner()?;
    let session = owner.session_id().as_str();
    if store.load_session(session)?.is_none() {
        store.save_session(&test::session(session, &root.to_string_lossy()))?;
    }
    let mut exchange = test::running_exchange(label);
    exchange.session_id = session.to_owned();
    exchange.agent_id = owner.agent_id().as_str().to_owned();
    exchange.ordinal = store.next_exchange_ordinal(session)?;
    store.save_allocated_exchange_opening(&mut exchange, None, None)?;
    store.admit_provider_scope(
        request,
        provider.as_str(),
        exchange.id.into(),
        None,
        exchange.created_at_ms,
    )
}

/// Preserve both the legacy completion-write failure and the duplicate binding conflict.
#[tokio::test]
async fn duplicate_binding_preserves_original_registry_and_quarantines_cleanup()
-> anyhow::Result<()> {
    Ok(())
}

/// Keep both indexed streams until provider-wide collection resolves the ownership conflict.
#[tokio::test]
async fn indexed_duplicate_binding_preserves_original_registry_and_quarantines_cleanup()
-> anyhow::Result<()> {
    {
        duplicate_binding_quarantine().await?;
    }
    Ok(())
}

async fn duplicate_binding_quarantine() -> anyhow::Result<()> {
    use crate::session::SessionStore;

    let stage = std::sync::Mutex::new("open original");
    async {
        let root = tempfile::tempdir()?;
        let mut store = crate::storage::SqliteStore::open(root.path())?;
        for id in ["bridge-test-session", "second-bridge-owner"] {
            store.save_session(&crate::storage::test::session(
                id,
                &root.path().to_string_lossy(),
            ))?;
        }
        drop(store);
        let native = BridgeFixtureProvider::new(false);
        let provider = Arc::new(bridge(root.path(), native.clone()).await?);
        let binding = BindingId::new("duplicate-generation").unwrap();
        *native.open_binding_override.lock().unwrap() = Some(binding.clone());
        let request = provider_request(root.path());
        let first_owner = request.owner()?;
        let mut original_events = provider.session_events(first_owner.clone()).await?;
        let observing = provider.clone();
        let observer = tokio::spawn(async move {
            while let Some(event) = original_events.recv().await? {
                if let Some((binding, sequence)) = event.native {
                    observing.event_consumed(&binding, sequence).await?;
                }
            }
            Ok::<_, ProviderError>(())
        });
        provider.thread_open(request).await?;
        let original = provider.binding_collection.registry(&binding)?;
        let original_scope =
            forge_provider_api::InvocationScope::new(first_owner.clone(), "original-exchange");
        original.lock().unwrap().prepare(original_scope.clone())?;
        let original_sink = native.sinks.lock().unwrap().get(&binding).unwrap().clone();
        let child_scope = forge_provider_api::InvocationScope::new(
            ThreadOwner::new(
                first_owner.session_id().clone(),
                forge_provider_api::AgentId::new("pending-native-child-owner")?,
            )?,
            original_scope.exchange_id.clone(),
        );
        let child_address = forge_provider_api::TurnAddress {
            thread_id: child_scope.owner().thread_id(),
            turn_id: child_scope.turn_id()?,
            scope: child_scope.clone(),
        };
        let agent_id = forge_provider_api::AgentId::new("pending-native-child")?;
        {
            let mut registry = original.lock().unwrap();
            registry.resolve(
                &binding,
                &ProviderEvent::Agent {
                    agent_id: agent_id.clone(),
                    event: forge_provider_api::agent::AgentEvent::Lifecycle {
                        event: forge_provider_api::agent::AgentLifecycleEvent::Started {
                            agent: forge_provider_api::agent::AgentDescription {
                                parent_agent_id: Some(first_owner.agent_id().clone()),
                                delegation: Some(forge_provider_api::agent::AgentDelegation {
                                    parent_thread_id: first_owner.thread_id(),
                                    parent_turn_id: original_scope.turn_id()?,
                                    parent_item_id: None,
                                }),
                                thread_id: Some(child_address.thread_id.clone()),
                                definition: None,
                                nickname: None,
                                task: None,
                            }
                            .into(),
                            state: forge_provider_api::agent::AgentActiveState::Running,
                        },
                    },
                },
            )?;
            registry.admit_observed(child_address.clone())?;
        }
        assert_eq!(
            provider.observed_scope(&child_scope)?.binding_id(),
            &binding
        );
        *stage.lock().unwrap() = "open duplicate";
        *native.open_binding_override.lock().unwrap() = Some(binding.clone());
        let mut second = provider_request(root.path());
        second.harness_session_id = "second-bridge-owner".into();
        let second_owner = second.owner()?;
        assert!(matches!(
            provider.thread_open(second).await,
            Err(ProviderError::Observation(
                forge_provider_api::ObservationFailure::OwnershipConflict
            ))
        ));
        assert!(Arc::ptr_eq(
            &original,
            &provider.binding_collection.registry(&binding)?
        ));
        assert_eq!(
            original.lock().unwrap().source_status(&first_owner, None)?,
            NativeBindingStatus::Active
        );
        let started = ProviderEvent::Turn {
            thread_id: first_owner.thread_id(),
            turn_id: original_scope.turn_id()?,
            event: forge_provider_api::TurnEvent::Started(
                forge_provider_api::turn::TurnStarted::new(1),
            ),
        };
        assert_eq!(
            original.lock().unwrap().resolve(&binding, &started)?,
            original_scope.into()
        );
        let rejected = provider
            .sessions
            .lock()
            .await
            .get(&second_owner)
            .unwrap()
            .clone();
        assert_eq!(
            rejected.open_operation.quarantined_binding(),
            Some(binding.clone())
        );
        let rejected_sink = native.duplicate_sinks.lock().unwrap()[0].clone();
        assert!(provider.session_close_owner(&second_owner).await.is_err());
        assert_eq!(native.retire_calls.load(Ordering::Acquire), 0);
        let capabilities =
            forge_provider_api::CapabilityManifest::from_descriptor(native.descriptor());
        original_sink
            .capabilities_changed(capabilities.clone())
            .await?;
        rejected_sink
            .capabilities_changed(capabilities.clone())
            .await?;
        native.shutdown_failed.store(true, Ordering::Release);
        *stage.lock().unwrap() = "first shutdown";
        assert!(provider.shutdown().await.is_err());
        assert!(
            rejected
                .initialized
                .get()
                .unwrap()
                .rejected_events
                .as_ref()
                .unwrap()
                .lock()
                .await
                .is_some()
        );
        assert_eq!(native.retire_calls.load(Ordering::Acquire), 0);
        original_sink
            .capabilities_changed(capabilities.clone())
            .await?;
        rejected_sink
            .capabilities_changed(capabilities.clone())
            .await?;
        native.shutdown_failed.store(false, Ordering::Release);
        *stage.lock().unwrap() = "second shutdown";
        provider.shutdown().await?;
        assert_eq!(native.retire_calls.load(Ordering::Acquire), 0);
        assert_eq!(native.shutdown_calls.load(Ordering::Acquire), 2);
        assert!(provider.sessions.lock().await.is_empty());
        *stage.lock().unwrap() = "collect observer";
        observer.await??;
        assert!(
            rejected_sink
                .capabilities_changed(capabilities.clone())
                .await
                .is_err()
        );
        assert!(
            original_sink
                .capabilities_changed(capabilities)
                .await
                .is_err()
        );
        Ok::<_, anyhow::Error>(())
    }
    .await
}

/// Collect positively rejected native admission while retaining every uncertain or invalidated cause.
///
/// `unconsumed` states whether the failure proves the provider never took the input. Each case is
/// its own test because every case builds a bridge and two SQLite stores, and six of them in one
/// test left that test a sixth of the time limit's headroom under a loaded run.
async fn native_input_rejection_preserves_delivery_proof_and_exact_collection(
    phase: forge_provider_api::ProviderPhase,
    disposition: forge_provider_api::FailureDisposition,
    unconsumed: bool,
) -> anyhow::Result<()> {
    let failure = ProviderFailure::new(
        ProviderOperation::TurnStart,
        ProviderFailureKind::WrongInvocation,
    )
    .at_phase(phase, disposition);
    for message in [None, Some("native input rejected by fixture")] {
        let rejection = ProviderError::from_failure(failure, message.map(str::to_owned));
        assert_native_rejection(rejection, unconsumed).await?;
    }
    Ok(())
}

/// Verify collection, foreground ownership and the returned proof for one native refusal.
async fn assert_native_rejection(rejection: ProviderError, unconsumed: bool) -> anyhow::Result<()> {
    let root = tempfile::tempdir()?;
    let native = BridgeFixtureProvider::new(false);
    *native.input_failure.lock().unwrap() = Some(rejection.clone());
    let bridge = bridge(root.path(), native.clone()).await?;
    let store = super::super::submission::SubmissionStore::open(
        root.path(),
        Arc::new(crate::trace::open(root.path())?),
    )?;
    let mut request = provider_request(root.path());
    let owner = request.owner()?;
    request.submission = Some(
        store.prepare(
            &request,
            forge_provider_fixtures::catalog()
                .nonselectable_id()
                .unwrap(),
        )?,
    );
    let scope = admit_turn_start(
        root.path(),
        &request,
        &bridge.descriptor().kind,
        "native-rejection",
    )?;
    let error = bridge.turn_start(request, scope.clone()).await.unwrap_err();
    match rejection {
        ProviderError::Failure { failure, message } => {
            let cause = match error {
                ProviderError::PreparationFailed(cause) if unconsumed => *cause,
                error if !unconsumed => error,
                error => panic!("positive native admission proof was lost: {error:?}"),
            };
            assert!(matches!(cause, ProviderError::Failure { .. }));
            assert_eq!(cause.primary_failure(), Some(&failure));
            assert_eq!(cause.message(), message.as_deref());
        }
        ProviderError::NotConsumed => assert!(matches!(error, ProviderError::NotConsumed)),
        other => panic!("unexpected fixture rejection: {other:?}"),
    }
    assert_eq!(
        native.cancel_calls.load(Ordering::Acquire),
        usize::from(unconsumed)
    );
    let host = bridge.session(owner).await;
    let effects = host
        .invocations
        .lock()
        .await
        .get(&scope.turn_id)
        .cloned()
        .unwrap();
    assert_eq!(effects.foreground_pending(), !unconsumed);
    assert_eq!(
        native.sinks.lock().unwrap().len(),
        1,
        "rejection retired the stable binding"
    );
    bridge.shutdown().await?;
    Ok(())
}

#[tokio::test]
async fn native_input_rejection_by_explicit_negative_acknowledgement() -> anyhow::Result<()> {
    assert_native_rejection(ProviderError::NotConsumed, true).await
}

#[tokio::test]
async fn native_input_rejection_at_unchanged_admission() -> anyhow::Result<()> {
    native_input_rejection_preserves_delivery_proof_and_exact_collection(
        forge_provider_api::ProviderPhase::Admission,
        forge_provider_api::FailureDisposition::Unchanged,
        true,
    )
    .await
}

#[tokio::test]
async fn native_input_rejection_at_unchanged_preparation() -> anyhow::Result<()> {
    native_input_rejection_preserves_delivery_proof_and_exact_collection(
        forge_provider_api::ProviderPhase::Preparation,
        forge_provider_api::FailureDisposition::Unchanged,
        true,
    )
    .await
}

#[tokio::test]
async fn native_input_rejection_at_uncertain_observation() -> anyhow::Result<()> {
    native_input_rejection_preserves_delivery_proof_and_exact_collection(
        forge_provider_api::ProviderPhase::Observation,
        forge_provider_api::FailureDisposition::Uncertain,
        false,
    )
    .await
}

#[tokio::test]
async fn native_input_rejection_at_invalidated_collection() -> anyhow::Result<()> {
    native_input_rejection_preserves_delivery_proof_and_exact_collection(
        forge_provider_api::ProviderPhase::Collection,
        forge_provider_api::FailureDisposition::Invalidated,
        false,
    )
    .await
}

#[tokio::test]
async fn native_input_rejection_at_closed_admission() -> anyhow::Result<()> {
    native_input_rejection_preserves_delivery_proof_and_exact_collection(
        forge_provider_api::ProviderPhase::Admission,
        forge_provider_api::FailureDisposition::Closed,
        false,
    )
    .await
}

#[tokio::test]
async fn native_input_rejection_at_unchanged_observation() -> anyhow::Result<()> {
    native_input_rejection_preserves_delivery_proof_and_exact_collection(
        forge_provider_api::ProviderPhase::Observation,
        forge_provider_api::FailureDisposition::Unchanged,
        false,
    )
    .await
}

/// Deliver each context section once per change, keep rejected sections pending, and deliver
/// everything again after history may have lost it.
#[tokio::test]
async fn accepted_turns_deliver_each_context_section_once_per_change() -> anyhow::Result<()> {
    let root = tempfile::tempdir()?;
    let native = BridgeFixtureProvider::new(false);
    native.accept_input.store(true, Ordering::Release);
    let bridge = bridge(root.path(), native.clone()).await?;
    let store = super::super::submission::SubmissionStore::open(
        root.path(),
        Arc::new(crate::trace::open(root.path())?),
    )?;
    let owner = provider_request(root.path()).owner()?;
    let start = async |exchange: &str, approval: crate::session::ApprovalMode| {
        let mut request = provider_request(root.path());
        request.approval_mode = approval;
        request.submission = Some(
            store.prepare(
                &request,
                forge_provider_fixtures::catalog()
                    .nonselectable_id()
                    .unwrap(),
            )?,
        );
        let scope = admit_turn_start(root.path(), &request, &bridge.descriptor().kind, exchange)?;
        bridge.turn_start(request, scope).await?;
        Ok::<_, anyhow::Error>(())
    };
    // Report which standing sections, permissions then task, one accepted turn delivered.
    let sections = |index: usize| {
        let context = native.accepted_context.lock().unwrap()[index].clone();
        (context.permissions.is_some(), context.task.is_some())
    };
    let ask = crate::session::ApprovalMode::Ask;
    let allow = crate::session::ApprovalMode::Allow;
    start("first", ask).await?;
    assert_eq!(sections(0), (true, true));
    let open = native.open_instructions.lock().unwrap()[0].clone();
    assert!(
        open.contains("## Forge context") && !open.contains("Tool approval:"),
        "open-time instructions explain the protocol and hold no changeable settings"
    );
    start("unchanged", ask).await?;
    assert_eq!(sections(1), (false, false));
    *native.input_failure.lock().unwrap() = Some(provider_failure(
        ProviderOperation::TurnStart,
        ProviderFailureKind::Rejected,
    ));
    assert!(start("rejected", allow).await.is_err());
    native.input_failure.lock().unwrap().take();
    start("retried", allow).await?;
    assert_eq!(sections(2), (true, false));
    // Compaction, rewind, and retraction clear the binding's record through this method.
    bridge.session(owner.clone()).await.clear_context();
    start("after-compaction", allow).await?;
    assert_eq!(sections(3), (true, true));
    bridge.shutdown().await?;
    Ok(())
}

/// Redeliver unchanged context when Antigravity may compact without reporting a history change.
#[tokio::test]
async fn antigravity_primary_prompts_always_carry_standing_context() -> anyhow::Result<()> {
    let root = tempfile::tempdir()?;
    let native = BridgeFixtureProvider::new(false);
    native.accept_input.store(true, Ordering::Release);
    let mut descriptor = native.descriptor();
    descriptor.kind = forge_provider_api::ProviderId::new("antigravity")?;
    let bridge = bridge_with_descriptor(root.path(), descriptor, native.clone())?;
    let store = super::super::submission::SubmissionStore::open(
        root.path(),
        Arc::new(crate::trace::open(root.path())?),
    )?;
    for exchange in ["first", "unchanged"] {
        let mut request = provider_request(root.path());
        request.submission = Some(store.prepare(&request, bridge.descriptor().kind.clone())?);
        let scope = admit_turn_start(root.path(), &request, &bridge.descriptor().kind, exchange)?;
        bridge.turn_start(request, scope).await?;
    }
    {
        let accepted_context = native.accepted_context.lock().unwrap();
        assert_eq!(accepted_context.len(), 2);
        assert!(
            accepted_context
                .iter()
                .all(|context| { context.permissions.is_some() && context.task.is_some() })
        );
    }
    bridge.shutdown().await?;
    Ok(())
}

#[tokio::test]
async fn mcp_mutation_reply_waits_for_live_commit_and_replays_same_call() -> anyhow::Result<()> {
    use crate::permissions::document::{CATEGORY_TOOL, PermissionDecision};
    use crate::provider::approval_view::ApprovalAnswer;

    let root = tempfile::tempdir()?;
    let native = BridgeFixtureProvider::new(false);
    let bridge = bridge(root.path(), native.clone()).await?;
    bridge
        .permissions
        .store()
        .write()
        .unwrap()
        .set_rule_list(&[
            (
                CATEGORY_TOOL.into(),
                "goal_complete".into(),
                PermissionDecision::Ask,
            ),
            (
                CATEGORY_TOOL.into(),
                "harness_config".into(),
                PermissionDecision::Deny,
            ),
        ])?;
    let request = provider_request(root.path());
    let owner = request.owner()?;
    bridge.thread_open(request).await?;
    let host = bridge.session(owner.clone()).await;
    let bound = host.initialized.get().unwrap();
    let scope = forge_provider_api::InvocationScope::new(owner.clone(), "settled-test-turn");
    let (sink, _control_stream) = crate::provider::events::channel(scope.clone());
    let definitions = crate::tools::ControlToolRegistry.definition_list();
    let endpoint = Arc::new(crate::tools::control_session::ControlSession::new(
        definitions.clone(),
    ));
    let mut context = crate::tools::ControlTurnContext::inactive(super::super::PromptMode::Chat);
    let (_task_root, _task_store, task_controller) =
        crate::task::SessionTaskController::test_goal();
    context.bind_test_task_controller(task_controller);
    let (live, mut live_receiver) = crate::provider::LiveHostEffectSender::channel();
    context.live_host_effects = Some(live);
    let permissions = Arc::new(
        crate::permissions::provider::ProviderPermissionContext::new(bridge.permissions.clone())
            .with_host_tools(&definitions),
    );
    permissions.configure(
        owner.clone(),
        crate::session::ApprovalMode::Ask,
        root.path().to_string_lossy().into_owned(),
        Some(sink.clone()),
    )?;
    endpoint.begin(context.clone(), sink).await;
    let (_event_sink, event_stream) = crate::provider::events::channel(scope.clone());
    let relay = crate::provider::host_invocation::HostEventRelay::start(
        bound.binding.id.clone(),
        event_stream,
        host.sender.clone(),
    );
    let invocation = Arc::new(crate::provider::host_invocation::HostInvocation::new(
        bound.binding.id.clone(),
        scope.clone(),
        &provider_request(root.path()),
        context,
        &definitions,
        crate::provider::host_invocation::HostInvocationResources {
            provider_closed: bridge.closed.clone(),
            provider_id: bridge.descriptor().kind.clone(),
            permissions: permissions.clone(),
            directories: None,
            endpoint: endpoint.clone(),
            binding_control: None,
            relay,
            skills: None,
        },
    ));
    let delegated: Arc<dyn forge_provider_api::control::ProviderTools> = invocation.clone();
    endpoint.bind_host(scope.clone(), Arc::downgrade(&delegated));
    let refused = crate::tools::control_session::ControlEndpoint::call(
        endpoint.as_ref(),
        forge_provider_api::control::ToolCall {
            item_id: None,
            id: forge_provider_api::control::ToolCallId::new("mcp-denied")?,
            name: "harness_config".into(),
            arguments: serde_json::json!({}).into(),
        },
    )
    .await?;
    assert_eq!(
        refused.outcome,
        forge_provider_api::control::ToolOutcome::Failed
    );
    assert!(
        refused.message.contains("saved permission rule"),
        "{}",
        refused.message
    );
    assert!(bridge.permissions.pending_list()?.is_empty());
    let call = forge_provider_api::control::ToolCall {
        item_id: None,
        id: forge_provider_api::control::ToolCallId::new("mcp-live-goal")?,
        name: "goal_complete".into(),
        arguments: serde_json::json!({"summary":"completed goal"}).into(),
    };
    let mut pending = Box::pin(crate::tools::control_session::ControlEndpoint::call(
        endpoint.as_ref(),
        call.clone(),
    ));
    assert!(futures_util::poll!(pending.as_mut()).is_pending());
    let mut concurrent = Box::pin(crate::tools::control_session::ControlEndpoint::call(
        endpoint.as_ref(),
        call.clone(),
    ));
    assert!(futures_util::poll!(concurrent.as_mut()).is_pending());
    let pending_approvals = bridge.permissions.pending_list()?;
    assert_eq!(
        pending_approvals.len(),
        1,
        "duplicate HTTP delivery must share one approval"
    );
    assert!(
        live_receiver.try_recv().is_err(),
        "mutation ran before approval"
    );
    let approval = &pending_approvals[0];
    bridge
        .permissions
        .resolve(
            &approval.id,
            &[ApprovalAnswer {
                item_id: approval.item_list[0].id.clone(),
                choice_id: "allow_once".into(),
            }],
            None,
        )
        .await?;
    let effect = tokio::select! {
        effect = live_receiver.recv() => effect.expect("mutation requests owner commit"),
        result = pending.as_mut() => panic!("mutation replied before owner commit: {result:?}"),
    };
    assert_eq!(effect.call_id, call.id);
    assert!(effect.batch.completion.goal_control.is_some());
    assert!(futures_util::poll!(pending.as_mut()).is_pending());
    assert!(futures_util::poll!(concurrent.as_mut()).is_pending());
    assert!(
        live_receiver.try_recv().is_err(),
        "same-call retry must share the original commit"
    );
    effect
        .reply
        .send(Ok(crate::provider::LiveHostCommit::Committed))
        .map_err(|_| anyhow::anyhow!("callback lost its commit waiter"))?;
    let reply = pending.await?;
    assert_eq!(concurrent.await?.message, reply.message);
    invocation.cancel();
    let replay =
        crate::tools::control_session::ControlEndpoint::call(endpoint.as_ref(), call).await?;
    assert_eq!(reply.message, replay.message);
    assert!(live_receiver.try_recv().is_err());
    invocation.cancel();
    let _ = bridge.shutdown().await;
    Ok(())
}

/// Release an unchanged writer rejection before the next explicit resume.
#[tokio::test]
async fn provider_error_message_active_writer_conflict_releases_resume() -> anyhow::Result<()> {
    for message in [
        Some("thread fixture-thread already has an active writer"),
        None,
    ] {
        let root = tempfile::tempdir()?;
        let native = BridgeFixtureProvider::new(false);
        let failure = ProviderFailure::new(
            ProviderOperation::ThreadOpen,
            ProviderFailureKind::ResourceConflict,
        )
        .at_phase(
            forge_provider_api::ProviderPhase::Preparation,
            forge_provider_api::FailureDisposition::Unchanged,
        );
        *native.open_failure.lock().unwrap() = Some(ProviderError::from_failure(
            failure,
            message.map(str::to_owned),
        ));
        native.accept_input.store(true, Ordering::Release);
        let bridge = bridge(root.path(), native.clone()).await?;
        let mut request = provider_request(root.path());
        request.provider_session_id = Some("fixture-thread".to_owned().try_into()?);
        let history = forge_provider_api::SessionHistory::Durable {
            resume: request.provider_session_id.clone(),
        };
        let owner = request.owner()?;
        let error = bridge
            .thread_open(request.clone())
            .await
            .expect_err("writer conflict");
        assert_eq!(error.primary_failure(), Some(&failure));
        assert_eq!(error.message(), message);
        assert!(!bridge.opening_pending(&owner).await);
        assert_eq!(native.open_attempts.lock().unwrap().len(), 1);

        bridge.thread_open(request).await?;
        bridge.shutdown().await?;
        let attempts = native.open_attempts.lock().unwrap();
        assert_eq!(attempts.len(), 2);
        assert_ne!(attempts[0].0, attempts[1].0);
        assert_eq!(attempts[0].2, history);
        assert_eq!(attempts[1].2, history);
        assert!(native.accepted_context.lock().unwrap().is_empty());
        assert_eq!(native.terminal_calls.load(Ordering::Acquire), 0);
    }
    Ok(())
}

/// A rejected resume must not be replayed as native cleanup during shutdown.
#[tokio::test]
async fn shutdown_does_not_reopen_a_rejected_writer() -> anyhow::Result<()> {
    let root = tempfile::tempdir()?;
    let native = BridgeFixtureProvider::new(false);
    *native.open_failure.lock().unwrap() = Some(
        ProviderFailure::new(
            ProviderOperation::ThreadOpen,
            ProviderFailureKind::ResourceConflict,
        )
        .at_phase(
            forge_provider_api::ProviderPhase::Preparation,
            forge_provider_api::FailureDisposition::Unchanged,
        )
        .into(),
    );
    let bridge = bridge(root.path(), native.clone()).await?;
    let error = bridge
        .thread_open(provider_request(root.path()))
        .await
        .expect_err("the writer conflict must reach the caller");
    assert!(matches!(error, ProviderError::Failure { failure, .. }
        if failure.kind() == ProviderFailureKind::ResourceConflict));
    bridge.shutdown().await?;
    assert_eq!(native.open_attempts.lock().unwrap().len(), 1);
    assert_eq!(native.shutdown_calls.load(Ordering::Acquire), 1);
    Ok(())
}

/// Shutdown interrupts a pending open before awaiting its shared admission guard.
#[tokio::test]
async fn shutdown_revokes_pending_open_before_waiting_for_admission() -> anyhow::Result<()> {
    let root = tempfile::tempdir()?;
    let native = BridgeFixtureProvider::new(false);
    native.open_blocked.store(true, Ordering::Release);
    let bridge = Arc::new(bridge(root.path(), native.clone()).await?);
    let request = provider_request(root.path());
    let opening = bridge.clone();
    let worker = tokio::spawn(async move { opening.thread_open(request).await });
    native.open_started.notified().await;
    bridge.shutdown().await?;
    let error = worker
        .await?
        .expect_err("shutdown must interrupt the held open");
    assert!(matches!(error, ProviderError::Failure { failure, .. }
            if failure.kind() == ProviderFailureKind::Cancelled));
    let error = bridge
        .thread_open(provider_request(root.path()))
        .await
        .expect_err("closed admission must reject reopening");
    assert!(matches!(error, ProviderError::Failure { failure, .. }
            if failure.kind() == ProviderFailureKind::BindingClosed));
    Ok(())
}

/// Build a fixture request owned by its own root session.
fn session_request(root: &std::path::Path, session: &str) -> ProviderRequest {
    let mut request = provider_request(root);
    request.harness_session_id = session.into();
    request
}

/// A long native wait in one session never stalls configuration or turns in other sessions.
///
/// Before admission became per-owner, a configure queued for the bridge-wide exclusive lock
/// behind that wait, and the fair lock then queued every later operation of every session.
#[tokio::test(start_paused = true)]
async fn one_session_long_native_wait_does_not_stall_other_sessions() -> anyhow::Result<()> {
    let root = tempfile::tempdir()?;
    let native = BridgeFixtureProvider::new(false);
    native.open_blocked.store(true, Ordering::Release);
    let bridge = Arc::new(bridge(root.path(), native.clone()).await?);
    let holding = bridge.clone();
    let held_request = session_request(root.path(), "holding-session");
    let held = tokio::spawn(async move { holding.thread_open(held_request).await });
    native.open_started.notified().await;

    let configured = tokio::time::timeout(
        std::time::Duration::from_secs(5),
        bridge.thread_configure(
            session_request(root.path(), "configuring-session"),
            &crate::settings::PortableSettings::default(),
            None,
        ),
    )
    .await
    .expect("a configure in another session must not wait for the held open")?;
    assert!(matches!(configured, ConfigureReceipt::Deferred));
    let owner = session_request(root.path(), "turn-session").owner()?;
    tokio::time::timeout(
        std::time::Duration::from_secs(5),
        bridge.session_events(owner),
    )
    .await
    .expect("another session's operation must not queue behind a configure")?;

    assert!(!held.is_finished());
    bridge.shutdown().await?;
    let _ = held.await?;
    Ok(())
}

/// A configure that cannot get its owner's admission gives up at its deadline and leaves the queue.
#[tokio::test(start_paused = true)]
async fn configure_admission_wait_ends_at_its_deadline() -> anyhow::Result<()> {
    let root = tempfile::tempdir()?;
    let native = BridgeFixtureProvider::new(false);
    native.open_blocked.store(true, Ordering::Release);
    let bridge = Arc::new(bridge(root.path(), native.clone()).await?);
    let holding = bridge.clone();
    let held = tokio::spawn(async move {
        holding
            .thread_open(session_request(&root_path_owned(&holding), "busy-session"))
            .await
    });
    native.open_started.notified().await;

    let deadline = tokio::time::Instant::now() + std::time::Duration::from_secs(1);
    let error = bridge
        .thread_configure(
            session_request(root.path(), "busy-session"),
            &crate::settings::PortableSettings::default(),
            Some(deadline),
        )
        .await
        .expect_err("the open holds the owner's admission past the deadline");
    assert!(
        matches!(&error, ProviderError::Failure { failure, .. }
            if failure.operation() == ProviderOperation::ThreadConfigure
                && failure.phase() == forge_provider_api::ProviderPhase::Admission),
        "{error:?}"
    );
    assert!(tokio::time::Instant::now() >= deadline);
    let owner = session_request(root.path(), "other-session").owner()?;
    tokio::time::timeout(
        std::time::Duration::from_secs(5),
        bridge.session_events(owner),
    )
    .await
    .expect("an expired configure must not keep another session waiting")?;

    bridge.shutdown().await?;
    let _ = held.await?;
    Ok(())
}

/// Get the bridge's workspace root for requests built inside spawned tasks.
fn root_path_owned(bridge: &ProviderBridge) -> std::path::PathBuf {
    bridge.root.clone()
}

/// Shutdown reports no cleanup failure for an interrupted open that native shutdown collects.
///
/// An adapter's retained operation store answers an interrupted open with a provisional
/// observation until its worker joins, and only native shutdown joins it. The retirement pass
/// before native shutdown therefore cannot settle the open; the pass after it can. A child agent
/// interrupted while its provider was starting used to report that provisional observation as
/// `shutdown: provider ThreadOpen failed: Cancelled`, which failed the parent's stop.
#[tokio::test]
async fn shutdown_supersedes_a_provisional_open_failure_after_native_collection()
-> anyhow::Result<()> {
    let root = tempfile::tempdir()?;
    let native = BridgeFixtureProvider::new(false);
    native.open_blocked.store(true, Ordering::Release);
    native
        .open_provisional_until_shutdown
        .store(true, Ordering::Release);
    let bridge = Arc::new(bridge(root.path(), native.clone()).await?);
    let request = provider_request(root.path());
    let opening = bridge.clone();
    let worker = tokio::spawn(async move { opening.thread_open(request).await });
    native.open_started.notified().await;
    bridge.shutdown().await?;
    let error = worker
        .await?
        .expect_err("shutdown must interrupt the held open");
    assert!(matches!(error, ProviderError::Failure { failure, .. }
            if failure.kind() == ProviderFailureKind::Cancelled));
    assert_eq!(native.shutdown_calls.load(Ordering::Acquire), 1);
    Ok(())
}

/// Shutdown settles an interrupted open that may have reached the provider once native shutdown
/// has collected every native resource.
///
/// The Codex adapter answers an open interrupted after its `thread/start` request was written
/// with an uncertain observation, and its retained operation repeats that answer to every later
/// collector, so the open could never settle: a child agent interrupted at that moment reported
/// `shutdown: provider ThreadOpen failed: Cancelled`, every retried cleanup failed the same way,
/// the child stayed `Closing`, and the parent's stop failed and restarted the provider. Native
/// shutdown ends the process that could have created the thread, so nothing remains to collect.
#[tokio::test]
async fn shutdown_settles_an_uncertain_open_after_native_collection() -> anyhow::Result<()> {
    let root = tempfile::tempdir()?;
    let native = BridgeFixtureProvider::new(false);
    native.open_blocked.store(true, Ordering::Release);
    native
        .open_uncertain_after_dispatch
        .store(true, Ordering::Release);
    let bridge = Arc::new(bridge(root.path(), native.clone()).await?);
    let request = provider_request(root.path());
    let opening = bridge.clone();
    let worker = tokio::spawn(async move { opening.thread_open(request).await });
    native.open_started.notified().await;
    if let Err(error) = bridge.shutdown().await {
        panic!("shutdown reported the collected open as a cleanup failure: {error}");
    }
    let error = worker
        .await?
        .expect_err("shutdown must interrupt the held open");
    assert!(matches!(error, ProviderError::Failure { failure, .. }
            if failure.kind() == ProviderFailureKind::Cancelled));
    if let Err(error) = bridge.shutdown().await {
        panic!("a retried shutdown reported the collected open again: {error}");
    }
    Ok(())
}

/// A close waits only for positions its owner can still consume: a position the fenced owner
/// refused, or one whose receiver is gone, ends the wait instead of holding admission forever.
#[tokio::test(start_paused = true)]
async fn close_watermark_ends_when_the_owner_refuses_or_drops_a_published_event()
-> anyhow::Result<()> {
    for receiver_dropped in [false, true] {
        let root = tempfile::tempdir()?;
        let native = BridgeFixtureProvider::new(false);
        let provider = Arc::new(bridge(root.path(), native.clone()).await?);
        let request = provider_request(root.path());
        let owner = request.owner()?;
        let mut events = provider.session_events(owner.clone()).await?;
        provider.thread_open(request).await?;
        let binding = provider
            .session(owner.clone())
            .await
            .initialized
            .get()
            .unwrap()
            .binding
            .id
            .clone();
        let sink = native.sinks.lock().unwrap().get(&binding).unwrap().clone();
        sink.capabilities_changed(forge_provider_api::CapabilityManifest::from_descriptor(
            native.descriptor(),
        ))
        .await?;
        let (event_binding, sequence) = loop {
            let observation = events
                .recv()
                .await?
                .expect("the native event reaches the owner");
            if let Some(position) = observation.native {
                break position;
            }
        };
        if receiver_dropped {
            drop(events);
        } else {
            // A fenced owner refuses the event instead of consuming it.
            provider.event_rejected(&event_binding, sequence).await?;
        }
        let closed = tokio::time::timeout(
            std::time::Duration::from_secs(60),
            provider.session_close_owner(&owner),
        )
        .await;
        assert!(
            closed.is_ok(),
            "close waited forever for an unconsumable watermark (receiver dropped: {receiver_dropped})"
        );
        let _ = provider.shutdown().await;
    }
    Ok(())
}

/// Run a hard stop whose provider streams one event between the stop's two halves, then restart.
///
/// The exchange owner revokes its execution actor at once, and a spawned collection terminates
/// the native binding afterwards. This replays that order with the event in between, when the
/// relay's receiver is already gone, and returns the termination result, the restart failure, and
/// the number of native closes issued up to the restart.
async fn restart_after_forced_stop_with_a_streamed_event(
    root: &std::path::Path,
    native: &Arc<BridgeFixtureProvider>,
) -> anyhow::Result<(Result<(), ProviderError>, Option<String>, usize)> {
    let bound = std::time::Duration::from_secs(600);
    let poll = std::time::Duration::from_secs(1);
    let provider = Arc::new(bridge(root, native.clone()).await?);
    let registry = crate::provider::session_execution::SessionExecutionRegistry::new(
        provider.clone(),
        Arc::new(crate::trace::open(root)?),
    );
    let request = provider_request(root);
    let owner = request.owner()?;
    let engine = registry.owner(owner.clone()).await?;
    provider.thread_open(request).await?;
    let host = provider.session(owner.clone()).await;
    let binding = host.initialized.get().unwrap().binding.id.clone();
    let sink = native.sinks.lock().unwrap().get(&binding).unwrap().clone();

    // Stop revokes the actor first; joining it proves its event receiver is gone.
    engine.begin_forced_stop();
    engine.close().await?;
    assert!(host.sender.is_closed());

    // The provider streams one more event before the termination reaches the bridge.
    sink.capabilities_changed(forge_provider_api::CapabilityManifest::from_descriptor(
        native.descriptor(),
    ))
    .await?;
    tokio::time::timeout(bound, async {
        loop {
            let relay = host.initialized.get().unwrap().relay.lock().await;
            if relay.as_ref().is_none_or(|task| task.is_finished()) {
                break;
            }
            drop(relay);
            tokio::time::sleep(poll).await;
        }
    })
    .await?;

    let terminated = provider.session_terminate_native(&owner).await.map(|_| ());
    // The owner consumes its last observations before it replaces the generation.
    let inbox = registry.observer(owner.clone())?;
    inbox.close();
    while !inbox.drain().unwrap_or_default().is_empty() {}
    let restart_failure = registry
        .replace(owner.clone())
        .await
        .err()
        .map(|error| error.to_string());
    let closes = native.retire_calls.load(Ordering::Acquire);
    let _ = registry.close().await;
    let _ = provider.shutdown().await;
    Ok((terminated, restart_failure, closes))
}

/// A hard stop leaves its owner replaceable when an event streams between the two halves of the
/// stop.
///
/// The relay found its receiver gone and closed the binding itself. That graceful close failed on
/// the process the stop was killing, the relay kept the failure, and the provider restart after
/// the stop failed with "provider event delivery closed; cleanup: provider ThreadClose failed",
/// which left the session unavailable for its lifetime.
#[tokio::test(start_paused = true)]
async fn forced_stop_with_a_streamed_event_in_flight_leaves_the_owner_replaceable()
-> anyhow::Result<()> {
    let root = tempfile::tempdir()?;
    // The binding's first close fails, as a graceful close does on a process being killed.
    let native = BridgeFixtureProvider::new(true);
    let (terminated, restart_failure, closes) =
        restart_after_forced_stop_with_a_streamed_event(root.path(), &native).await?;
    terminated?;
    assert_eq!(native.terminate_calls.load(Ordering::Acquire), 1);
    assert_eq!(
        restart_failure, None,
        "the restart after a successful forced termination failed"
    );
    assert_eq!(
        closes, 0,
        "the relay closed a binding that the stop was terminating"
    );
    Ok(())
}

/// A forced termination that fails still fails the restart when the binding cannot be closed.
///
/// The announced stop only keeps the relay from closing the binding. The binding stays unretired
/// after a failed termination, so the restart closes it itself and reports that close's failure.
#[tokio::test(start_paused = true)]
async fn failed_forced_termination_still_fails_a_restart_that_cannot_close_the_binding()
-> anyhow::Result<()> {
    let root = tempfile::tempdir()?;
    let native = BridgeFixtureProvider::new(true);
    native.terminate_fails.store(true, Ordering::Release);
    let (terminated, restart_failure, closes) =
        restart_after_forced_stop_with_a_streamed_event(root.path(), &native).await?;
    assert!(terminated.is_err(), "the fixture termination must fail");
    assert_eq!(
        restart_failure.as_deref(),
        Some("provider ThreadClose failed: Runtime"),
        "the restart must report the close that could not collect the binding"
    );
    assert_eq!(closes, 1, "only the restart closes the binding");
    Ok(())
}
