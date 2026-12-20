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
mod operation;
mod prompt;
mod retract;
mod script;
mod shutdown;
mod steer;
mod terminal;
mod todos;

pub use fixtures::held_instance;

use crate::REGISTRATION;
use async_trait::async_trait;
use configure::validate_model_selection;
use fixtures::MockControl;
use forge_provider_api::retained_operation::{IdentityRegistry, Interruption, Store};
use forge_provider_api::{
    ProviderError, ProviderFailure, ProviderFailureKind, ProviderOperation,
    approval::ApprovalMode,
    compaction::CompactionResult,
    events::{self, ProviderEventSink},
    permissions::{PermissionRequest, PermissionResponse, PermissionSubject, PermissionTarget},
    provider::Provider,
    session::{
        BindingId, InputAcceptance, PromptRequest, RecoveryToken, SessionBinding, SessionRequest,
        SteeringRequest,
    },
    testing::{
        PendingTestResponse, ProviderTestControl, TestControlCommand, TestControlResult,
        TestHoldId, TestPromptScript, TestPromptStep, TestPromptTerminal,
    },
    turn::TurnOutcome,
    *,
};
use forge_provider_runtime::error::{LockUnpoisoned, failure, now_ms, reject_before_dispatch};
use input::{MockInputPhase, MockSteering, render_turn};
use operation::{MockOperation, MockOperations, NativeDispatch};
use std::{
    collections::{HashMap, HashSet, VecDeque},
    sync::Arc,
};
use tokio::sync::{Mutex, watch};

use forge_provider_runtime::pending_input::{PendingInput, PendingInputs};

type SettlementResult = Result<CompletedTurn, ProviderError>;
type AcceptedInputOwners =
    Arc<Mutex<HashMap<(SubmissionId, DeliveryAttemptId), ProviderSessionId>>>;

/// Native provider-neutral mock used by shared Harness acceptance and lifecycle flows.
#[derive(Clone)]
pub(crate) struct MockProvider {
    bindings: Arc<Mutex<HashMap<BindingId, Arc<MockSession>>>>,
    shutting_down: Arc<std::sync::atomic::AtomicBool>,
    admission: Arc<Mutex<()>>,
    closed_bindings: Arc<Mutex<HashMap<BindingId, Result<(), ProviderError>>>>,
    receipts: AcceptedInputOwners,
    owners: Arc<Mutex<HashMap<ThreadId, BindingId>>>,
    control: Arc<MockControl>,
    operations: Arc<MockOperations>,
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
            receipts: Arc::new(Mutex::new(HashMap::new())),
            owners: Arc::new(Mutex::new(HashMap::new())),
            control: Arc::new(MockControl::new(runtime_root)),
            operations: Arc::new(MockOperations::new()),
            shutdown_lock: Arc::new(Mutex::new(())),
            pending_inputs: Arc::new(PendingInputs::new()),
        })
    }

    /// Get provider-neutral fixture controls independently of the provider contract.
    pub(crate) fn fixture_control(&self) -> Arc<dyn ProviderTestControl> {
        self.control.clone()
    }

    /// Resolve one exact binding without implicitly opening a replacement.
    async fn binding(
        &self,
        id: &BindingId,
        operation: ProviderOperation,
    ) -> Result<Arc<MockSession>, ProviderError> {
        if self.closed_bindings.lock().await.contains_key(id) {
            return Err(
                ProviderFailure::new(operation, ProviderFailureKind::BindingClosed)
                    .at_phase(ProviderPhase::Admission, FailureDisposition::Closed)
                    .into(),
            );
        }
        self.bindings
            .lock()
            .await
            .get(id)
            .cloned()
            .ok_or_else(|| failure(operation, ProviderFailureKind::SessionMissing))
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
        self.open(context, request).await
    }

    async fn thread_configure(
        &self,
        context: OperationContext,
        binding: &BindingId,
        configuration: SessionConfiguration,
    ) -> Result<ConfiguredSession, ProviderError> {
        self.configure(context, binding, configuration).await
    }

    async fn thread_fork(
        &self,
        context: OperationContext,
        request: SessionForkRequest,
    ) -> Result<ProviderForkResult, ProviderError> {
        self.fork(context, request).await
    }

    async fn thread_fork_open(
        &self,
        context: OperationContext,
        request: ForkOpenRequest,
    ) -> Result<ForkOutcome, ProviderError> {
        self.fork_open(context, request).await
    }

    async fn thread_contains_checkpoint(
        &self,
        context: OperationContext,
        binding: &BindingId,
        history: &ProviderSessionId,
        checkpoint: &CheckpointId,
    ) -> Result<bool, ProviderError> {
        self.contains_checkpoint(context, binding, history, checkpoint)
            .await
    }

    async fn thread_compact(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: CompactionRequest,
    ) -> Result<forge_provider_api::CompactionResult, ProviderError> {
        self.compact(context, binding, request).await
    }

    async fn thread_close(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<(), ProviderError> {
        self.close(context, binding).await
    }

    async fn thread_terminate(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<(), ProviderError> {
        self.terminate(context, binding).await
    }

    async fn turn_interrupt(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: CancelRequest,
    ) -> Result<TurnInterruptResult, ProviderError> {
        self.interrupt(context, binding, request).await
    }

    async fn turn_start(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: PromptRequest,
    ) -> Result<InputAcceptance, ProviderError> {
        self.start(context, binding, request).await
    }

    async fn turn_steer(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: SteeringRequest,
    ) -> Result<SteeringAcceptance, ProviderError> {
        self.steer(context, binding, request).await
    }

    async fn thread_rewind(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: forge_provider_api::ThreadRewindRequest,
    ) -> Result<(), ProviderError> {
        self.rewind(context, binding, request).await
    }

    async fn input_retract(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: InputRetractRequest,
    ) -> Result<InputRetractOutcome, ProviderError> {
        self.retract(context, binding, request).await
    }

    async fn shutdown(&self, context: OperationContext) -> Result<(), ProviderError> {
        self.shut_down(context).await
    }

    async fn model_list(
        &self,
        context: OperationContext,
        query: QueryContext,
    ) -> Result<Vec<ProviderModel>, ProviderError> {
        self.list_models(context, query).await
    }

    async fn skill_list(
        &self,
        context: OperationContext,
        query: QueryContext,
    ) -> Result<Vec<forge_provider_api::catalog::SkillDefinition>, ProviderError> {
        self.list_skills(context, query).await
    }

    async fn mcp_list(
        &self,
        context: OperationContext,
        query: McpQuery,
    ) -> Result<Vec<forge_provider_api::catalog::McpDefinition>, ProviderError> {
        self.list_mcp_servers(context, query).await
    }

    async fn get_todos(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<Vec<forge_provider_api::Todo>, ProviderError> {
        self.todos(context, binding).await
    }

    async fn terminal_list(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<forge_provider_api::terminal::TerminalInventory, ProviderError> {
        self.list_terminals(context, binding).await
    }

    async fn terminal_terminate(
        &self,
        context: OperationContext,
        binding: &BindingId,
        terminal: &forge_provider_api::terminal::TerminalId,
    ) -> Result<(), ProviderError> {
        self.terminate_terminal(context, binding, terminal).await
    }
}

struct MockSession {
    todos: Mutex<Vec<forge_provider_api::Todo>>,
    binding: SessionBinding,
    owner: ThreadId,
    receipts: AcceptedInputOwners,
    sink: ProviderEventSink,
    _resource_lease: Option<Arc<dyn session::ResourceLease>>,
    selection: Mutex<session::ResourceOverrides>,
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
    cancelled_submission: Mutex<Option<SubmissionId>>,
    collection_barrier: Mutex<Option<TestHoldId>>,
    history_boundary: Mutex<Option<CheckpointId>>,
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
        MockBindingState::Closing => Err(ProviderFailure::new(
            operation,
            ProviderFailureKind::BindingClosed,
        )
        .at_phase(ProviderPhase::Admission, FailureDisposition::Invalidated)
        .into()),
        MockBindingState::Invalidated => Err(ProviderFailure::new(
            operation,
            ProviderFailureKind::BindingInvalidated,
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
        receiver.changed().await.map_err(|_| {
            failure(
                ProviderOperation::TurnInterrupt,
                ProviderFailureKind::Unknown,
            )
        })?;
    }
}

/// Get the deterministic fixture's normalized baseline capability snapshot.
fn mock_capabilities() -> capability::CapabilityManifest {
    use capability::{Capability, CapabilityApplication, CapabilityId};
    let mut manifest =
        capability::CapabilityManifest::from_descriptor(REGISTRATION.registration().descriptor());
    manifest.capability.extend(
        [
            CapabilityId::ProviderMultiplexing,
            CapabilityId::IndependentTermination,
            CapabilityId::LiveForkAdoption,
        ]
        .map(|id| Capability::native(id, CapabilityApplication::Immediate)),
    );
    manifest
}
