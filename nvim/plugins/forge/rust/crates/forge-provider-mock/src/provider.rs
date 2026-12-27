mod catalog;
mod close;
mod compact;
mod configure;
mod fixtures;
mod fork;
mod history;
mod input;
mod interrupt;
mod open;
mod prompt;
mod script;
mod steer;
mod todos;

use crate::REGISTRATION;
use async_trait::async_trait;
use configure::validate_model_selection;
use fixtures::MockControl;
use forge_provider_api::{
    ProviderError, ProviderErrorKind, ProviderOperation, ProviderOperationError,
    approval::ApprovalMode,
    compaction::CompactionResult,
    error::combine_errors,
    events::{self, ProviderEventSink},
    permissions::{PermissionRequest, PermissionResponse, PermissionSubject, PermissionTarget},
    provider::Provider,
    session::{BindingId, PromptRequest, SessionBinding, SessionRequest, SteeringRequest},
    testing::{
        PendingTestResponse, ProviderTestControl, TestControlCommand, TestControlResult,
        TestHoldId, TestPromptScript, TestPromptStep, TestPromptTerminal,
    },
    turn::TurnOutcome,
    *,
};
use forge_provider_runtime::error::{LockUnpoisoned, failure, now_ms, reject_before_send};
use forge_provider_runtime::operations::Operations;
use forge_provider_runtime::running_operation::{self, RunningOperation};
use input::{MockInputPhase, MockSteering, render_turn};
use std::{
    collections::{HashMap, HashSet, VecDeque},
    sync::Arc,
};
use tokio::sync::{Mutex, watch};

use forge_provider_runtime::pending_input::{PendingInput, PendingInputs};

type SettlementResult = Result<CompletedTurn, ProviderError>;
type AcceptedInputThreads = Arc<Mutex<HashMap<(SubmissionId, SendAttemptId), ProviderSessionId>>>;

/// Native provider-neutral mock used by shared Harness acceptance and lifecycle flows.
#[derive(Clone)]
pub(crate) struct MockProvider {
    bindings: Arc<Mutex<HashMap<BindingId, Arc<MockSession>>>>,
    shutting_down: Arc<std::sync::atomic::AtomicBool>,
    admission: Arc<Mutex<()>>,
    closed_bindings: Arc<Mutex<HashMap<BindingId, Result<(), ProviderError>>>>,
    accepted_inputs: AcceptedInputThreads,
    thread_bindings: Arc<Mutex<HashMap<ThreadId, BindingId>>>,
    control: Arc<MockControl>,
    operations: Arc<Operations>,
    shutdown_lock: Arc<Mutex<()>>,
    pending_inputs: Arc<PendingInputs>,
}

impl MockProvider {
    /// Construct a deterministic mock backend without Harness policy or workflow dependencies.
    pub(crate) fn new(runtime_root: std::path::PathBuf) -> Result<Self, ProviderError> {
        Ok(Self {
            bindings: Arc::new(Mutex::new(HashMap::new())),
            shutting_down: Arc::new(std::sync::atomic::AtomicBool::new(false)),
            admission: Arc::new(Mutex::new(())),
            closed_bindings: Arc::new(Mutex::new(HashMap::new())),
            accepted_inputs: Arc::new(Mutex::new(HashMap::new())),
            thread_bindings: Arc::new(Mutex::new(HashMap::new())),
            control: Arc::new(MockControl::new(runtime_root)),
            operations: Default::default(),
            shutdown_lock: Arc::new(Mutex::new(())),
            pending_inputs: Arc::new(PendingInputs::new()),
        })
    }

    /// Get provider-neutral fixture controls independently of the provider contract.
    pub(crate) fn fixture_control(&self) -> Arc<dyn ProviderTestControl> {
        self.control.clone()
    }

    /// Run a change that closes the binding when an interruption leaves its state unknown.
    async fn change_binding<Output: Send + 'static>(
        &self,
        context: OperationContext,
        operation: ProviderOperation,
        binding: &BindingId,
        work: impl Future<Output = Result<Output, ProviderError>> + Send + 'static,
    ) -> Result<Output, ProviderError> {
        let provider = self.clone();
        let binding = binding.clone();
        let cleanup = async move { close::close_binding(&provider, &binding).await };
        self.operations
            .run_change(context, operation, work, cleanup)
            .await
    }

    /// Resolve one exact binding without implicitly opening a replacement.
    async fn binding(
        &self,
        id: &BindingId,
        operation: ProviderOperation,
    ) -> Result<Arc<MockSession>, ProviderError> {
        if self.closed_bindings.lock().await.contains_key(id) {
            return Err(
                ProviderOperationError::new(operation, ProviderErrorKind::BindingClosed)
                    .at_phase(ProviderPhase::Admission, FailureDisposition::Closed)
                    .into(),
            );
        }
        self.bindings
            .lock()
            .await
            .get(id)
            .cloned()
            .ok_or_else(|| failure(operation, ProviderErrorKind::SessionMissing))
    }
}

#[async_trait]
impl Provider for MockProvider {
    fn instance_healthy(&self) -> bool {
        !self
            .shutting_down
            .load(std::sync::atomic::Ordering::Acquire)
    }

    async fn capabilities(
        &self,
        binding: Option<&BindingId>,
    ) -> Result<forge_provider_api::CapabilityManifest, ProviderError> {
        if let Some(id) = binding {
            let session = self.binding(id, ProviderOperation::Inspect).await?;
            ensure_open(&session, ProviderOperation::Inspect)?;
        }
        Ok(mock_capabilities().report(binding, "In process", []))
    }

    async fn thread_open(
        &self,
        context: OperationContext,
        request: SessionRequest,
    ) -> Result<OpenedSession, ProviderError> {
        request.validate_thread_owner()?;
        let running = RunningOperation::new(context.clone(), ProviderOperation::ThreadOpen);
        let worker = running.clone();
        let provider = self.clone();
        let owner = request.thread_id.clone();
        let on_interrupt = running.clone().on_interrupt(async move {
            worker.finished().await;
            open::close_bound_thread(&provider, &owner).await
        });
        let provider = self.clone();
        let work = running.run(async move { open::open(&provider, request).await });
        self.operations.open(context, work, on_interrupt).await
    }

    async fn thread_configure(
        &self,
        context: OperationContext,
        binding: &BindingId,
        configuration: SessionConfiguration,
    ) -> Result<ConfiguredSession, ProviderError> {
        let provider = self.clone();
        let target = binding.clone();
        self.change_binding(
            context,
            ProviderOperation::ThreadConfigure,
            binding,
            async move { configure::configure(&provider, &target, configuration).await },
        )
        .await
    }

    async fn thread_fork(
        &self,
        context: OperationContext,
        request: SessionForkRequest,
    ) -> Result<ProviderSessionId, ProviderError> {
        let running = RunningOperation::new(context.clone(), ProviderOperation::ThreadFork);
        let on_interrupt = running.clone().on_interrupt(std::future::ready(Ok(())));
        let provider = self.clone();
        let work = running.run(async move { fork::fork(&provider, request).await });
        self.operations.fork(context, work, on_interrupt).await
    }

    async fn thread_compact(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: CompactionRequest,
    ) -> Result<forge_provider_api::CompactionResult, ProviderError> {
        let worker_context = context.clone();
        let provider = self.clone();
        let target = binding.clone();
        self.change_binding(
            context,
            ProviderOperation::ThreadCompact,
            binding,
            async move { compact::compact(&provider, worker_context, &target, request).await },
        )
        .await
    }

    async fn thread_close(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<(), ProviderError> {
        let binding = binding.clone();
        let provider = self.clone();
        self.operations
            .run_native(context, ProviderOperation::ThreadClose, async move {
                close::close_binding(&provider, &binding).await
            })
            .await
    }

    async fn terminate(&self, context: OperationContext) -> Result<(), ProviderError> {
        context.check_admission(ProviderOperation::Shutdown)?;
        close::terminate_instance(self).await
    }

    async fn turn_interrupt(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: CancelRequest,
    ) -> Result<forge_provider_api::EventSequence, ProviderError> {
        let binding = binding.clone();
        let provider = self.clone();
        self.operations
            .run_native(context, ProviderOperation::TurnInterrupt, async move {
                interrupt::interrupt(&provider, &binding, request).await
            })
            .await
    }

    async fn turn_start(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: PromptRequest,
    ) -> Result<(), ProviderError> {
        let pending = self
            .pending_inputs
            .register_prompt(binding, &context, &request)?;
        let provider = self.clone();
        let target = binding.clone();
        let scope = request.scope.clone();
        let cleanup = async move { interrupt::interrupt_exact(&provider, &target, &scope).await };
        let provider = self.clone();
        let binding = binding.clone();
        let work = async move { prompt::submit(&provider, &binding, request, &pending).await };
        self.operations
            .run_change(context, ProviderOperation::TurnStart, work, cleanup)
            .await
    }

    async fn turn_steer(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: SteeringRequest,
    ) -> Result<(), ProviderError> {
        let binding = binding.clone();
        let provider = self.clone();
        self.operations
            .run_native(context, ProviderOperation::TurnSteer, async move {
                steer::steer(&provider, &binding, request).await
            })
            .await
    }

    async fn thread_rewind(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: forge_provider_api::ThreadRewindRequest,
    ) -> Result<(), ProviderError> {
        let provider = self.clone();
        let target = binding.clone();
        self.change_binding(
            context,
            ProviderOperation::ThreadRewind,
            binding,
            async move { history::rewind(&provider, &target, request).await },
        )
        .await
    }

    async fn shutdown(&self, context: OperationContext) -> Result<(), ProviderError> {
        let provider = self.clone();
        self.operations
            .run_native(context, ProviderOperation::Shutdown, async move {
                close::shut_down(&provider).await
            })
            .await
    }

    async fn model_list(
        &self,
        context: OperationContext,
        query: QueryContext,
    ) -> Result<Vec<ProviderModel>, ProviderError> {
        let provider = self.clone();
        self.operations
            .run_native(context, ProviderOperation::ModelList, async move {
                catalog::list_models(&provider, query).await
            })
            .await
    }

    async fn skill_list(
        &self,
        context: OperationContext,
        query: QueryContext,
    ) -> Result<Vec<forge_provider_api::catalog::SkillDefinition>, ProviderError> {
        let provider = self.clone();
        self.operations
            .run_native(context, ProviderOperation::SkillList, async move {
                catalog::list_skills(&provider, query).await
            })
            .await
    }

    async fn mcp_list(
        &self,
        context: OperationContext,
        query: McpQuery,
    ) -> Result<Vec<forge_provider_api::catalog::McpDefinition>, ProviderError> {
        let provider = self.clone();
        self.operations
            .run_native(context, ProviderOperation::McpList, async move {
                catalog::list_mcp_servers(&provider, query).await
            })
            .await
    }

    async fn get_todos(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<Vec<forge_provider_api::Todo>, ProviderError> {
        todos::todos(self, context, binding).await
    }
}

struct MockSession {
    todos: Mutex<Vec<forge_provider_api::Todo>>,
    binding: SessionBinding,
    thread_id: ThreadId,
    accepted_inputs: AcceptedInputThreads,
    sink: ProviderEventSink,
    _resource_lease: Option<Arc<dyn session::ResourceLease>>,
    model: Mutex<session::ModelSelection>,
    invocation_model: Mutex<Option<String>>,
    access: Mutex<access::AccessPolicy>,
    approval: Mutex<ApprovalMode>,
    state: std::sync::Mutex<MockBindingState>,
    isolated: bool,
    settlements: Mutex<HashMap<InvocationScope, SettlementResult>>,
    terminal: Mutex<Option<TurnResult>>,
    operation: Mutex<()>,
    admission: Mutex<()>,
    active: Mutex<Option<MockInvocation>>,
    collection_barrier: Mutex<Option<TestHoldId>>,
    control: Arc<MockControl>,
}

#[derive(Clone, Copy)]
enum MockBindingState {
    Open,
    Closing,
    Invalidated,
}

struct MockInvocation {
    scope: InvocationScope,
    cancelled: watch::Sender<bool>,
    settled: watch::Sender<Option<SettlementResult>>,
    phase: MockInputPhase,
}

/// Reject admission immediately after local authority revocation.
fn ensure_open(session: &MockSession, operation: ProviderOperation) -> Result<(), ProviderError> {
    let state = *session.state.lock_unpoisoned();
    match state {
        MockBindingState::Open => Ok(()),
        MockBindingState::Closing => Err(ProviderOperationError::new(
            operation,
            ProviderErrorKind::BindingClosed,
        )
        .at_phase(ProviderPhase::Admission, FailureDisposition::Invalidated)
        .into()),
        MockBindingState::Invalidated => Err(ProviderOperationError::new(
            operation,
            ProviderErrorKind::BindingInvalidated,
        )
        .at_phase(ProviderPhase::Admission, FailureDisposition::Invalidated)
        .into()),
    }
}

/// Wait on retained collection evidence without holding adapter admission.
async fn wait_settlement(
    receiver: &mut watch::Receiver<Option<SettlementResult>>,
) -> Result<CompletedTurn, ProviderError> {
    loop {
        if let Some(result) = receiver.borrow_and_update().clone() {
            return result;
        }
        receiver
            .changed()
            .await
            .map_err(|_| failure(ProviderOperation::TurnInterrupt, ProviderErrorKind::Unknown))?;
    }
}

/// Get the deterministic fixture's normalized baseline capability snapshot.
fn mock_capabilities() -> capability::CapabilityManifest {
    use capability::{Capability, CapabilityApplication, CapabilityId};
    let mut manifest =
        capability::CapabilityManifest::from_descriptor(REGISTRATION.registration().descriptor());
    manifest.capability.push(Capability::native(
        CapabilityId::ProviderMultiplexing,
        CapabilityApplication::Immediate,
    ));
    manifest
}
