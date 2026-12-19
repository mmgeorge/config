//! Wire the provider contract to binding state and operation owners.

pub(crate) mod callbacks;
mod catalog;
mod close;
mod compact;
mod configure;
mod fork;
mod history;
mod interrupt;
mod open;
mod operation;
mod profile;
mod prompt;
mod retract;
mod steer;
mod terminal;
mod todos;
mod turn;
mod usage;

use self::callbacks::{CallbackRouter, NativeCallbackRouter};
use crate::handle::CopilotSession;
use crate::runtime::CopilotRuntime;
use crate::sessions::CopilotSessions;
use crate::turn::CopilotTurnEvent;
use async_trait::async_trait;
use forge_provider_api::catalog::{InstructionSource, McpQuery, QueryContext};
use forge_provider_api::events::{self, ProviderEventSink, ProviderEventStream};
use forge_provider_api::session::{
    BindingId, InputAcceptance, PromptRequest, SessionBinding, SessionRequest, SteeringAcceptance,
    SteeringRequest,
};
use forge_provider_api::usage::{NativeUsageBreakdown, ProviderUsage};
use forge_provider_api::{
    CancelRequest, CompactionResult, ConfiguredSession, InputRetractOutcome, InputRetractRequest,
    OpenedSession, OperationContext, ProviderError, ProviderFailure, ProviderFailureKind,
    ProviderOperation, SessionConfiguration, SessionForkRequest, TurnInterruptResult,
};
use forge_provider_runtime::error::failure;
use std::collections::{HashMap, HashSet};
use std::path::PathBuf;
use std::sync::Arc;
use std::sync::atomic::Ordering;
use tokio::sync::{Mutex, RwLock};

/// Keep every operation payload and result typed while enforcing one provider-wide identity space.
struct Operations {
    identities: Arc<forge_provider_api::retained_operation::IdentityRegistry>,
    open: forge_provider_api::retained_operation::Store<
        forge_provider_api::SessionRequestIdentity,
        OpenedSession,
    >,
    configure: forge_provider_api::retained_operation::Store<
        (BindingId, SessionConfiguration),
        ConfiguredSession,
    >,
    fork: forge_provider_api::retained_operation::Store<
        SessionForkRequest,
        forge_provider_api::ProviderForkResult,
    >,
    compact: forge_provider_api::retained_operation::Store<
        (BindingId, forge_provider_api::CompactionRequest),
        CompactionResult,
    >,
    close: forge_provider_api::retained_operation::Store<BindingId, ()>,
    cancel: forge_provider_api::retained_operation::Store<
        (BindingId, CancelRequest),
        TurnInterruptResult,
    >,
    submit: forge_provider_api::retained_operation::Store<
        (BindingId, forge_provider_api::PromptRequestIdentity),
        InputAcceptance,
    >,
    steer: forge_provider_api::retained_operation::Store<
        (BindingId, forge_provider_api::SteeringRequestIdentity),
        SteeringAcceptance,
    >,
    retract: forge_provider_api::retained_operation::Store<
        (BindingId, InputRetractRequest),
        InputRetractOutcome,
    >,
    rewind: forge_provider_api::retained_operation::Store<
        (BindingId, forge_provider_api::ThreadRewindRequest),
        (),
    >,
    shutdown: forge_provider_api::retained_operation::Store<(), ()>,
    models: forge_provider_api::retained_operation::Store<
        QueryContext,
        Vec<forge_provider_api::ProviderModel>,
    >,
    agents: forge_provider_api::retained_operation::Store<
        QueryContext,
        Option<Vec<forge_provider_api::catalog::AgentDefinition>>,
    >,
    skills: forge_provider_api::retained_operation::Store<
        QueryContext,
        Vec<forge_provider_api::catalog::SkillDefinition>,
    >,
    mcp: forge_provider_api::retained_operation::Store<
        McpQuery,
        Vec<forge_provider_api::catalog::McpDefinition>,
    >,
    usage: forge_provider_api::retained_operation::Store<BindingId, Option<ProviderUsage>>,
    usage_breakdown: forge_provider_api::retained_operation::Store<
        (
            BindingId,
            Option<forge_provider_api::ProviderSessionId>,
            bool,
        ),
        Option<NativeUsageBreakdown>,
    >,
    todos: forge_provider_api::retained_operation::Store<BindingId, Vec<forge_provider_api::Todo>>,
    terminals: forge_provider_api::retained_operation::Store<
        BindingId,
        forge_provider_api::terminal::TerminalInventory,
    >,
    terminate: forge_provider_api::retained_operation::Store<
        (BindingId, forge_provider_api::terminal::TerminalId),
        (),
    >,
}

impl Operations {
    /// Create the provider-wide identity ledger before admitting native work.
    fn new() -> Self {
        let identities = Arc::new(forge_provider_api::retained_operation::IdentityRegistry::new());
        Self {
            open: forge_provider_api::retained_operation::Store::registered(identities.clone()),
            configure: forge_provider_api::retained_operation::Store::registered(
                identities.clone(),
            ),
            fork: forge_provider_api::retained_operation::Store::registered(identities.clone()),
            compact: forge_provider_api::retained_operation::Store::registered(identities.clone()),
            close: forge_provider_api::retained_operation::Store::registered(identities.clone()),
            cancel: forge_provider_api::retained_operation::Store::registered(identities.clone()),
            submit: forge_provider_api::retained_operation::Store::registered(identities.clone()),
            steer: forge_provider_api::retained_operation::Store::registered(identities.clone()),
            retract: forge_provider_api::retained_operation::Store::registered(identities.clone()),
            rewind: forge_provider_api::retained_operation::Store::registered(identities.clone()),
            shutdown: forge_provider_api::retained_operation::Store::registered(identities.clone()),
            models: forge_provider_api::retained_operation::Store::registered(identities.clone()),
            agents: forge_provider_api::retained_operation::Store::registered(identities.clone()),
            skills: forge_provider_api::retained_operation::Store::registered(identities.clone()),
            mcp: forge_provider_api::retained_operation::Store::registered(identities.clone()),
            usage: forge_provider_api::retained_operation::Store::registered(identities.clone()),
            usage_breakdown: forge_provider_api::retained_operation::Store::registered(
                identities.clone(),
            ),
            todos: forge_provider_api::retained_operation::Store::registered(identities.clone()),
            terminals: forge_provider_api::retained_operation::Store::registered(
                identities.clone(),
            ),
            terminate: forge_provider_api::retained_operation::Store::registered(
                identities.clone(),
            ),
            identities,
        }
    }

    /// Join retained operations after native producers have stopped, excluding the shutdown owner.
    async fn collect(
        &self,
        excluded: &forge_provider_api::OperationId,
    ) -> Result<(), ProviderError> {
        let mut failures = Vec::new();
        if let Err(error) = self.open.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.configure.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.fork.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.compact.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.close.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.cancel.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.submit.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.steer.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.retract.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.rewind.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.models.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.agents.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.skills.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.mcp.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.usage.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.todos.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.terminals.join_all_except(excluded).await {
            failures.push(error);
        }
        if let Err(error) = self.terminate.join_all_except(excluded).await {
            failures.push(error);
        }
        if failures.is_empty() {
            return Ok(());
        }
        let primary = failures.remove(0);
        Err(if failures.is_empty() {
            primary
        } else {
            ProviderError::Combined {
                primary: Box::new(primary),
                secondary: failures,
            }
        })
    }
}

/// Keep interruption cleanup scoped to the resource actually mutated by the operation.
#[derive(Clone)]
enum InterruptedResource {
    Observe,
    RetainNative,
    Binding(BindingId),
    Invocation {
        binding: BindingId,
        scope: forge_provider_api::InvocationScope,
    },
    Opening {
        owner: forge_provider_api::ThreadId,
        operation: forge_provider_api::OperationId,
    },
}

type CancelledInvocation = Result<Option<forge_provider_api::CoveredInput>, ProviderError>;

struct BindingState {
    binding: SessionBinding,
    name: Arc<forge_provider_runtime::thread_name::ThreadName>,
    open_operation: forge_provider_api::OperationId,
    owner: forge_provider_api::ThreadId,
    runtime: Arc<CopilotRuntime>,
    session: RwLock<Arc<CopilotSession>>,
    request: Mutex<SessionRequest>,
    reported_event_types: crate::events::decoder::ReportedEventTypes,
    sink: ProviderEventSink,
    stream: Mutex<Option<ProviderEventStream>>,
    turn: Arc<CopilotTurnEvent>,
    callbacks: Arc<CallbackRouter>,
    admission: Mutex<()>,
    active: Mutex<Option<ActiveExecution>>,
    closing: std::sync::atomic::AtomicBool,
    unsafe_history: std::sync::atomic::AtomicBool,
    settlements: Mutex<
        HashMap<
            forge_provider_api::InvocationScope,
            Result<forge_provider_api::CompletedTurn, ProviderError>,
        >,
    >,
    cancellations: Mutex<HashMap<forge_provider_api::InvocationScope, CancelledInvocation>>,
    settled: tokio::sync::Notify,
    retractions: Mutex<HashMap<forge_provider_api::OperationId, RetainedRetraction>>,
    retracted_inputs:
        Mutex<HashMap<forge_provider_api::SubmissionId, forge_provider_api::OperationId>>,
    inputs: Mutex<
        HashMap<
            forge_provider_api::SubmissionId,
            (
                forge_provider_api::InvocationScope,
                forge_provider_api::DeliveryAttemptId,
            ),
        >,
    >,
    unconsumed: Mutex<HashSet<forge_provider_api::SubmissionId>>,
    close_failure: Mutex<Option<ProviderError>>,
    compactions:
        Mutex<HashMap<forge_provider_api::OperationId, Result<CompactionResult, ProviderError>>>,
    terminals: Arc<Mutex<super::terminal::TerminalRegistry>>,
    terminals_collected: std::sync::atomic::AtomicBool,
    native_retired: std::sync::atomic::AtomicBool,
    history_deleted: std::sync::atomic::AtomicBool,
}

struct RetainedFork {
    context: OperationContext,
    request: SessionForkRequest,
    result: Result<forge_provider_api::ProviderForkResult, ProviderError>,
}

struct RetainedRetraction {
    context: OperationContext,
    request: InputRetractRequest,
    outcome: InputRetractOutcome,
}

impl RetainedRetraction {
    /// Replay only the entire original authorization, including the retained operation identity.
    fn replay(
        &self,
        context: &OperationContext,
        request: &InputRetractRequest,
    ) -> Result<InputRetractOutcome, ProviderError> {
        if self.context != *context || self.request != *request {
            return Err(failure(
                ProviderOperation::InputRetract,
                ProviderFailureKind::HistoryConflict,
            ));
        }
        Ok(self.outcome.clone())
    }
}

struct ActiveExecution {
    scope: forge_provider_api::InvocationScope,
    task: tokio::task::JoinHandle<Result<(), ProviderError>>,
}

impl BindingState {
    /// Reject native context mutation while its foreground owner is running.
    async fn require_native_idle(&self, operation: ProviderOperation) -> Result<(), ProviderError> {
        let foreground = self
            .active
            .lock()
            .await
            .as_ref()
            .is_some_and(|active| !active.task.is_finished());
        if foreground {
            return Err(failure(operation, ProviderFailureKind::ExecutionActive));
        }
        Ok(())
    }

    /// Fence a committed configuration whose confirmation or original operation authority was lost.
    fn invalidate_configuration(&self, fallback: ProviderFailureKind) -> ProviderError {
        self.closing.store(true, Ordering::Release);
        self.callbacks.close_admission();
        let kind = super::operation::current()
            .and_then(|operation| {
                operation
                    .context
                    .check_admission(ProviderOperation::ThreadConfigure)
                    .err()
            })
            .map(|cause| super::error::trace_failure_kind(&cause))
            .unwrap_or(fallback);
        ProviderError::from(
            ProviderFailure::new(ProviderOperation::ThreadConfigure, kind).at_phase(
                forge_provider_api::ProviderPhase::Observation,
                forge_provider_api::FailureDisposition::Invalidated,
            ),
        )
    }

    /// Recheck after each final await without reporting committed native writes as unchanged.
    fn confirm_configuration_health(&self, provider_closed: bool) -> Result<(), ProviderError> {
        if provider_closed
            || self.closing.load(Ordering::Acquire)
            || super::operation::current().is_some_and(|operation| {
                operation
                    .context
                    .check_admission(ProviderOperation::ThreadConfigure)
                    .is_err()
            })
        {
            return Err(self.invalidate_configuration(ProviderFailureKind::BindingClosed));
        }
        Ok(())
    }

    /// Join native execution while retaining ownership if the waiter is cancelled or times out.
    async fn collect_execution(&self) -> Result<Option<Result<(), ProviderError>>, ProviderError> {
        let mut active = self.active.lock().await;
        let Some(task) = active.as_mut() else {
            return Ok(None);
        };
        let result = (&mut task.task).await;
        active.take();
        result.map(Some).map_err(|error| {
            failure(
                ProviderOperation::TurnInterrupt,
                ProviderFailureKind::Runtime,
            )
            .with_source(error)
        })
    }
}

/// Own Copilot SDK sessions, callback routers, and normalized event streams.
#[derive(Clone)]
pub struct CopilotProvider {
    /// Read-only discovery and dedicated temporary generation share this runtime.
    runtime: Arc<CopilotRuntime>,
    generation_only: bool,
    binding_runtimes: Arc<Mutex<HashMap<forge_provider_api::ThreadId, Arc<CopilotRuntime>>>>,
    sessions: Arc<CopilotSessions>,
    bindings: Arc<Mutex<HashMap<BindingId, Arc<BindingState>>>>,
    owners: Arc<Mutex<HashMap<forge_provider_api::ThreadId, BindingId>>>,
    initialization_lock: Arc<Mutex<()>>,
    shutdown_lock: Arc<Mutex<()>>,
    operations: Arc<Operations>,
    pending_inputs: Arc<forge_provider_runtime::pending_input::PendingInputs>,
    closed_bindings: Arc<std::sync::Mutex<HashSet<BindingId>>>,
    closed: Arc<std::sync::atomic::AtomicBool>,
    forks: Arc<Mutex<HashMap<forge_provider_api::OperationId, RetainedFork>>>,
}

impl CopilotProvider {
    /// Create the native owner. Copilot discovers resources under its own configuration root.
    pub fn new(command: Vec<String>, _runtime_root: PathBuf) -> Result<Self, ProviderError> {
        Ok(Self {
            runtime: Arc::new(CopilotRuntime::new(command)),
            generation_only: false,
            binding_runtimes: Default::default(),
            sessions: Arc::new(CopilotSessions::new()),
            bindings: Arc::new(Mutex::new(HashMap::new())),
            owners: Arc::new(Mutex::new(HashMap::new())),
            initialization_lock: Arc::new(Mutex::new(())),
            shutdown_lock: Arc::new(Mutex::new(())),
            operations: Arc::new(Operations::new()),
            pending_inputs: Arc::new(forge_provider_runtime::pending_input::PendingInputs::new()),
            closed_bindings: Arc::new(std::sync::Mutex::new(HashSet::new())),
            closed: Arc::new(std::sync::atomic::AtomicBool::new(false)),
            forks: Arc::new(Mutex::new(HashMap::new())),
        })
    }

    /// Attach an externally launched Copilot SDK transport before opening its first session.
    ///
    /// Supply the owning thread for an interactive client, or `None` for discovery and
    /// persisted history. The caller owns the process and passes its private spill directory
    /// when it configured one. The first operation validates the runtime version.
    pub async fn attach_streams<R, W>(
        &self,
        thread: Option<&forge_provider_api::ThreadId>,
        reader: R,
        writer: W,
        workspace: PathBuf,
        spill_directory: Option<super::SpillDirectory>,
    ) -> Result<(), ProviderError>
    where
        R: tokio::io::AsyncRead + Unpin + Send + 'static,
        W: tokio::io::AsyncWrite + Unpin + Send + 'static,
    {
        let _shutdown = self.shutdown_lock.lock().await;
        let _admission = self.initialization_lock.lock().await;
        if self.closed.load(Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::Rejected,
            ));
        }
        let runtime = match thread {
            Some(thread) => self.binding_runtime(thread).await,
            None => self.runtime.clone(),
        };
        runtime
            .attach_streams(reader, writer, workspace, spill_directory)
            .await
    }

    pub(crate) fn generation_only(mut self, enabled: bool) -> Self {
        self.generation_only = enabled;
        self
    }

    async fn binding(
        &self,
        id: &BindingId,
        operation: ProviderOperation,
    ) -> Result<Arc<BindingState>, ProviderError> {
        let state = self.bindings.lock().await.get(id).cloned();
        if self
            .closed_bindings
            .lock()
            .expect("closed binding registry is not poisoned")
            .contains(id)
        {
            return Err(ProviderError::from(
                ProviderFailure::new(operation, ProviderFailureKind::BindingClosed).at_phase(
                    forge_provider_api::ProviderPhase::Admission,
                    forge_provider_api::FailureDisposition::Closed,
                ),
            ));
        }
        state.ok_or_else(|| failure(operation, ProviderFailureKind::SessionMissing))
    }

    /// Reserve one process owner before a binding opens, including provisional resources.
    ///
    /// A runtime that a stopped or failed open closed refuses every later open. Its entry
    /// leaves the cache only after the whole collection of that open succeeds, so a collection
    /// that failed part way once left the closed runtime here and the next open of the
    /// conversation was rejected at once. A closed entry is therefore replaced, and its
    /// shutdown finishes in the background.
    async fn binding_runtime(&self, owner: &forge_provider_api::ThreadId) -> Arc<CopilotRuntime> {
        let mut runtimes = self.binding_runtimes.lock().await;
        if let Some(closed) = runtimes
            .get(owner)
            .filter(|runtime| runtime.admission_closed())
            .cloned()
        {
            runtimes.remove(owner);
            tokio::spawn(async move {
                let _ = closed.shutdown().await;
            });
        }
        runtimes
            .entry(owner.clone())
            .or_insert_with(|| {
                if self.generation_only {
                    self.runtime.clone()
                } else {
                    Arc::new(self.runtime.cleanup_runtime())
                }
            })
            .clone()
    }

    /// Collect a failed process and its local work before permitting a replacement binding.
    async fn collect_failed_runtime(
        &self,
        runtime: &Arc<CopilotRuntime>,
    ) -> Result<(), ProviderError> {
        let _recovery = runtime.recovery.lock().await;
        let Some(failed) = runtime.failed_generation().await else {
            return Ok(());
        };
        self.sessions.fail_generation(&failed).await?;
        let retained = self
            .bindings
            .lock()
            .await
            .values()
            .filter(|state| Arc::ptr_eq(&state.runtime, runtime))
            .cloned()
            .collect::<Vec<_>>();
        let mut bindings = Vec::new();
        for state in retained {
            if state.session.read().await.belongs_to(&failed) {
                drop(self.pending_inputs.fence_binding(&state.binding.id));
                state
                    .sink
                    .fail(events::EventDeliveryError::Observation(failed.failure()));
                state.callbacks.retire_all(&state.binding.id).await?;
                bindings.push(state);
            }
        }
        let client = runtime.collect_failed_client(&failed).await?;
        let sessions = self.sessions.collect_failed_generation(&client).await?;
        for state in &bindings {
            // The failed native RPC generation is joined before waiting for preparation handoff.
            super::operation::wait(self.pending_inputs.cancel_binding(&state.binding.id))
                .await
                .map_err(|_| {
                    ProviderError::from(
                        ProviderFailure::new(
                            ProviderOperation::ThreadClose,
                            ProviderFailureKind::Timeout,
                        )
                        .at_phase(
                            forge_provider_api::ProviderPhase::Collection,
                            forge_provider_api::FailureDisposition::Invalidated,
                        ),
                    )
                })?;
            // The observer already published terminal failure; only collection itself can block recovery.
            let _terminal = state.collect_execution().await?;
            if let Some(shell) = state.callbacks.shell() {
                shell.start_close().await.await?;
            }
        }
        runtime.finish_recovery(sessions).await?;
        for state in bindings {
            self.closed_bindings
                .lock()
                .expect("closed binding registry is not poisoned")
                .insert(state.binding.id.clone());
            self.bindings.lock().await.remove(&state.binding.id);
            self.binding_runtimes.lock().await.remove(&state.owner);
            self.owners.lock().await.remove(&state.owner);
        }
        Ok(())
    }
}

#[async_trait]
impl forge_provider_api::provider::Provider for CopilotProvider {
    async fn capabilities(
        &self,
        binding: Option<&BindingId>,
    ) -> Result<forge_provider_api::CapabilityManifest, ProviderError> {
        let mut native_agents = false;
        if let Some(id) = binding {
            let state = self.binding(id, ProviderOperation::Inspect).await?;
            let request = state.request.lock().await;
            native_agents = profile::delegation_enabled(&request);
            drop(request);
            state.session.read().await.generation.ensure_healthy()?;
            if state.closing.load(Ordering::Acquire) {
                return Err(failure(
                    ProviderOperation::Inspect,
                    ProviderFailureKind::BindingClosed,
                ));
            }
        }
        let manifest = forge_provider_api::CapabilityManifest::from_descriptor(self.descriptor());
        Ok(forge_provider_copilot_definition::capability_report(manifest, binding, native_agents))
    }

    fn thread_rename(&self, binding: &BindingId, name: &str) {
        let Some(state) = self
            .bindings
            .try_lock()
            .ok()
            .and_then(|map| map.get(binding).cloned())
        else {
            return;
        };
        let target = Arc::downgrade(&state);
        state.name.request(name, move |name| async move {
            let Some(state) = target.upgrade() else {
                return;
            };
            let session = state.session.read().await.clone();
            if !state.closing.load(Ordering::Acquire) {
                let _ = crate::transport::request::typed(
                    "session.name.set",
                    session
                        .inner
                        .rpc()
                        .name()
                        .set(copilot_sdk::rpc::NameSetRequest { name }),
                )
                .await;
            }
        });
    }

    async fn thread_open(
        &self,
        context: OperationContext,
        request: SessionRequest,
    ) -> Result<OpenedSession, ProviderError> {
        self.open_thread(context, request).await
    }

    async fn thread_configure(
        &self,
        context: OperationContext,
        binding: &BindingId,
        configuration: SessionConfiguration,
    ) -> Result<ConfiguredSession, ProviderError> {
        let resource = InterruptedResource::Binding(binding.clone());
        let payload = (binding.clone(), configuration.clone());
        let provider = self.clone();
        let binding = binding.clone();
        self.observe(
            &self.operations.configure,
            context,
            ProviderOperation::ThreadConfigure,
            payload,
            resource,
            async move { provider.configure_binding(&binding, configuration).await },
        )
        .await
    }

    async fn thread_fork(
        &self,
        context: OperationContext,
        request: SessionForkRequest,
    ) -> Result<forge_provider_api::ProviderForkResult, ProviderError> {
        let resource = InterruptedResource::RetainNative;
        let payload = request.clone();
        let provider = self.clone();
        self.observe(
            &self.operations.fork,
            context,
            ProviderOperation::ThreadFork,
            payload,
            resource,
            async move { provider.fork_history(request).await },
        )
        .await
    }

    async fn thread_contains_checkpoint(
        &self,
        context: OperationContext,
        binding: &BindingId,
        history: &forge_provider_api::ProviderSessionId,
        checkpoint: &forge_provider_api::CheckpointId,
    ) -> Result<bool, ProviderError> {
        self.contains_checkpoint(context, binding, history, checkpoint)
            .await
    }

    async fn thread_compact(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: forge_provider_api::CompactionRequest,
    ) -> Result<CompactionResult, ProviderError> {
        let resource = InterruptedResource::Binding(binding.clone());
        let payload = (binding.clone(), request.clone());
        let provider = self.clone();
        let binding = binding.clone();
        self.observe(
            &self.operations.compact,
            context,
            ProviderOperation::ThreadCompact,
            payload,
            resource,
            async move { provider.compact_history(&binding, request).await },
        )
        .await
    }

    async fn thread_close(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<(), ProviderError> {
        let resource = InterruptedResource::RetainNative;
        let payload = binding.clone();
        let provider = self.clone();
        let binding = binding.clone();
        self.observe(
            &self.operations.close,
            context,
            ProviderOperation::ThreadClose,
            payload,
            resource,
            async move {
                {
                    super::operation::dispatch()?;
                    provider.close_binding(&binding).await
                }
            },
        )
        .await
    }

    async fn thread_terminate(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<(), ProviderError> {
        context.check_admission(ProviderOperation::ThreadClose)?;
        self.terminate_binding(binding).await
    }

    async fn thread_terminate_opening(
        &self,
        context: OperationContext,
        thread: &forge_provider_api::ThreadId,
        opening: &forge_provider_api::OperationId,
    ) -> Result<bool, ProviderError> {
        context.check_admission(ProviderOperation::ThreadClose)?;
        let runtime = self.binding_runtimes.lock().await.get(thread).cloned();
        if let Some(runtime) = &runtime
            && !self.generation_only
        {
            runtime.terminate_opening().await?;
        }
        self.operations.open.join_operation(opening).await?;
        self.cleanup_interrupted(InterruptedResource::Opening {
            owner: thread.clone(),
            operation: opening.clone(),
        })
        .await?;
        self.retire_unbound_runtime(thread).await?;
        Ok(true)
    }

    async fn turn_interrupt(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: CancelRequest,
    ) -> Result<TurnInterruptResult, ProviderError> {
        let resource = InterruptedResource::RetainNative;
        let payload = (binding.clone(), request.clone());
        let provider = self.clone();
        let binding = binding.clone();
        self.observe(
            &self.operations.cancel,
            context,
            ProviderOperation::TurnInterrupt,
            payload,
            resource,
            async move { provider.interrupt_invocation(&binding, request).await },
        )
        .await
    }

    async fn turn_start(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: PromptRequest,
    ) -> Result<InputAcceptance, ProviderError> {
        request.validate_turn_identity()?;
        let resource = InterruptedResource::Invocation {
            binding: binding.clone(),
            scope: request.scope.clone(),
        };
        // Own the queued candidate before the retained Store can spawn or discard its work future.
        let pending = self
            .pending_inputs
            .register(binding, &request.scope, context.id());
        let payload = (binding.clone(), request.identity());
        let provider = self.clone();
        let binding = binding.clone();
        self.observe(
            &self.operations.submit,
            context,
            ProviderOperation::TurnStart,
            payload,
            resource,
            async move { provider.submit(&binding, request, &pending).await },
        )
        .await
    }

    async fn turn_steer(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: SteeringRequest,
    ) -> Result<SteeringAcceptance, ProviderError> {
        let resource = InterruptedResource::Invocation {
            binding: binding.clone(),
            scope: request.scope.clone(),
        };
        let payload = (binding.clone(), request.identity());
        let provider = self.clone();
        let binding = binding.clone();
        self.observe(
            &self.operations.steer,
            context,
            ProviderOperation::TurnSteer,
            payload,
            resource,
            async move { provider.steer_input(&binding, request).await },
        )
        .await
    }

    async fn input_retract(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: InputRetractRequest,
    ) -> Result<InputRetractOutcome, ProviderError> {
        let resource = InterruptedResource::Binding(binding.clone());
        let payload = (binding.clone(), request.clone());
        let provider = self.clone();
        let binding = binding.clone();
        self.observe(
            &self.operations.retract,
            context,
            ProviderOperation::InputRetract,
            payload,
            resource,
            async move { provider.retract_input(&binding, request).await },
        )
        .await
    }

    async fn thread_rewind(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: forge_provider_api::ThreadRewindRequest,
    ) -> Result<(), ProviderError> {
        let resource = InterruptedResource::Binding(binding.clone());
        let payload = (binding.clone(), request.clone());
        let provider = self.clone();
        let binding = binding.clone();
        self.observe(
            &self.operations.rewind,
            context,
            ProviderOperation::ThreadRewind,
            payload,
            resource,
            async move { provider.rewind_conversation(&binding, request).await },
        )
        .await
    }

    async fn shutdown(&self, context: OperationContext) -> Result<(), ProviderError> {
        let resource = InterruptedResource::RetainNative;
        let payload = ();
        let provider = self.clone();
        self.observe(
            &self.operations.shutdown,
            context,
            ProviderOperation::Shutdown,
            payload,
            resource,
            async move {
                {
                    super::operation::dispatch()?;
                    provider.shutdown_native().await
                }
            },
        )
        .await
    }

    async fn release_temporary_generation(
        &self,
        operations: forge_provider_api::provider::TemporaryGenerationOperations,
    ) -> Result<(), ProviderError> {
        let records = &self.operations;
        operations
            .release(
                &records.open,
                &records.models,
                &records.submit,
                &records.close,
            )
            .await?;
        if let Some(binding) = operations.binding {
            self.closed_bindings
                .lock()
                .expect("closed binding registry is not poisoned")
                .remove(&binding);
        }
        Ok(())
    }

    async fn model_list(
        &self,
        context: OperationContext,
        query: QueryContext,
    ) -> Result<Vec<forge_provider_api::ProviderModel>, ProviderError> {
        let resource = InterruptedResource::Observe;
        let payload = query.clone();
        let provider = self.clone();
        self.observe(
            &self.operations.models,
            context,
            ProviderOperation::ModelList,
            payload,
            resource,
            async move { provider.models(query).await },
        )
        .await
    }

    async fn agent_definition_list(
        &self,
        context: OperationContext,
        query: QueryContext,
    ) -> Result<Option<Vec<forge_provider_api::catalog::AgentDefinition>>, ProviderError> {
        let provider = self.clone();
        self.observe(
            &self.operations.agents,
            context,
            ProviderOperation::Inspect,
            query.clone(),
            InterruptedResource::Observe,
            async move { provider.agents(query).await },
        )
        .await
    }

    async fn skill_list(
        &self,
        context: OperationContext,
        query: QueryContext,
    ) -> Result<Vec<forge_provider_api::catalog::SkillDefinition>, ProviderError> {
        let resource = InterruptedResource::Observe;
        let payload = query.clone();
        let provider = self.clone();
        self.observe(
            &self.operations.skills,
            context,
            ProviderOperation::SkillList,
            payload,
            resource,
            async move { provider.skills(query).await },
        )
        .await
    }

    async fn instruction_list(
        &self,
        context: OperationContext,
        binding: &forge_provider_api::BindingId,
    ) -> Result<Vec<InstructionSource>, ProviderError> {
        self.instruction_catalog(context, binding).await
    }

    async fn mcp_list(
        &self,
        context: OperationContext,
        query: McpQuery,
    ) -> Result<Vec<forge_provider_api::catalog::McpDefinition>, ProviderError> {
        let resource = InterruptedResource::Observe;
        let payload = query.clone();
        let provider = self.clone();
        self.observe(
            &self.operations.mcp,
            context,
            ProviderOperation::McpList,
            payload,
            resource,
            async move { provider.mcp(query).await },
        )
        .await
    }

    async fn context_breakdown(
        &self,
        context: OperationContext,
        binding: &forge_provider_api::BindingId,
    ) -> Result<Option<forge_provider_api::context::ContextBreakdown>, ProviderError> {
        const OPERATION: ProviderOperation = ProviderOperation::Inspect;
        context.check_admission(OPERATION)?;
        let state = self.binding(binding, OPERATION).await?;
        let session = state.session.read().await.clone();
        session.inspect_context(&context).await
    }

    async fn usage_read(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<Option<ProviderUsage>, ProviderError> {
        let provider = self.clone();
        let binding = binding.clone();
        self.observe(
            &self.operations.usage,
            context,
            ProviderOperation::UsageRead,
            binding.clone(),
            InterruptedResource::Observe,
            async move { provider.read_copilot_usage(&binding).await },
        )
        .await
    }

    async fn usage_breakdown(
        &self,
        context: OperationContext,
        binding: &BindingId,
        target: Option<&forge_provider_api::ProviderSessionId>,
        include_token_credits: bool,
    ) -> Result<Option<NativeUsageBreakdown>, ProviderError> {
        self.read_usage_breakdown(context, binding, target, include_token_credits)
            .await
    }

    async fn get_todos(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<Vec<forge_provider_api::Todo>, ProviderError> {
        self.read_todos(context, binding).await
    }

    async fn terminal_list(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<forge_provider_api::terminal::TerminalInventory, ProviderError> {
        let resource = InterruptedResource::Observe;
        let payload = binding.clone();
        let provider = self.clone();
        let binding = binding.clone();
        self.observe(
            &self.operations.terminals,
            context,
            ProviderOperation::TerminalList,
            payload,
            resource,
            async move { provider.terminals(&binding).await },
        )
        .await
    }

    async fn terminal_terminate(
        &self,
        context: OperationContext,
        binding: &BindingId,
        terminal: &forge_provider_api::terminal::TerminalId,
    ) -> Result<(), ProviderError> {
        let resource = InterruptedResource::RetainNative;
        let payload = (binding.clone(), terminal.clone());
        let provider = self.clone();
        let binding = binding.clone();
        let terminal = terminal.clone();
        self.observe(
            &self.operations.terminate,
            context,
            ProviderOperation::TerminalTerminate,
            payload,
            resource,
            async move { provider.terminate(&binding, &terminal).await },
        )
        .await
    }
}

impl CopilotProvider {
    fn descriptor(&self) -> forge_provider_api::ProviderDescriptor {
        crate::REGISTRATION.registration().descriptor()
    }
}
