//! Claude Code provider state and delegation to native operation owners.

mod catalog;
mod close;
mod compact;
mod configure;
mod error;
mod fork;
mod history;
mod input;
mod interrupt;
mod open;
mod operation;
mod prompt;
mod retract;
mod steer;
mod terminal;
mod turn;
mod usage;

use self::operation::{OperationRecord, Operations};
use self::turn::ActiveExecution;
use crate::process::{ClaudeLauncher, ProcessLauncher};
use crate::recovery::RepairJournal;
use crate::session::ClaudeSessionState;
use crate::transport::conversation::ClaudeConversation;
use async_trait::async_trait;
use forge_provider_api::events::ProviderEventSink;
use forge_provider_api::session::{
    BindingId, InputAcceptance, PromptRequest, SessionBinding, SessionRequest, SteeringRequest,
};
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderFailureKind, ProviderOperation,
    ProviderPhase, ThreadId,
};
use forge_provider_runtime::error::{LockUnpoisoned, failure, operation_failure};
use forge_provider_runtime::pending_input::PendingInputs;
use forge_provider_runtime::resource_cleanup::{ResourceCleanup, RetainedProfile};
use std::collections::HashMap;
use std::path::PathBuf;
use std::sync::Arc;
use std::sync::atomic::AtomicBool;
use tokio::sync::{Mutex, RwLock};

/// One completed root turn in the binding's native history.
#[derive(Clone, Debug)]
struct LedgerTurn {
    /// The client-stamped uuid of the turn's first input.
    prompt: String,
    /// The client-stamped uuid of the last input the turn consumed.
    last_input: String,
    /// The turn's last transcript chain entry.
    checkpoint: Option<String>,
    /// The rewind note the adapter appended after the checkpoint, the newest chain entry while
    /// this turn is the last one kept.
    ///
    /// A later turn's prompt follows this note rather than the checkpoint, so a rewind that keeps
    /// this turn resumes at the note, and a rewind that drops this turn discards the note too.
    rewind_note: Option<String>,
    /// Whether the CLI absorbed steering into this turn. The CLI records each absorbed steer as
    /// queued content, which `--resume-drops-turn` refuses to discard, so dropping this turn
    /// resumes unguarded.
    absorbed_steering: bool,
    /// The chain entry the turn's prompt was written after, when this process knew it.
    follows: Option<String>,
    /// Whether an interrupt ended the turn while a request the CLI recorded had no answer: the
    /// prompt itself, or a steer that started a follow-up CLI turn after the turn's answer.
    ///
    /// The CLI then keeps the request as an unanswered user entry, after `checkpoint` when the
    /// turn answered earlier input, until `withdraw_unanswered_request` removes or withdraws it.
    unanswered: bool,
}

impl LedgerTurn {
    /// Name the chain entry a rewind that keeps this turn resumes at.
    ///
    /// Harness names the kept turn by its checkpoint, but the entries between the checkpoint and
    /// the next turn's prompt belong to neither turn. Resuming at the note keeps it, so the
    /// discarded range starts with the dropped turn's prompt as `--resume-drops-turn` requires.
    fn resume_point(&self) -> Option<&str> {
        self.rewind_note.as_deref().or(self.checkpoint.as_deref())
    }
}

struct ClaudeBinding {
    interactive: bool,
    binding: SessionBinding,
    name: Arc<forge_provider_runtime::thread_name::ThreadName>,
    owner: ThreadId,
    conversation: Arc<ClaudeConversation>,
    repair: Option<RepairJournal>,
    state: Arc<ClaudeSessionState>,
    sink: ProviderEventSink,
    cleanup: ResourceCleanup,
    profile: Mutex<Option<Arc<RetainedProfile>>>,
    selection: Mutex<forge_provider_api::session::ResourceOverrides>,
    native_model: Mutex<forge_provider_api::ModelSelection>,
    operation: Mutex<()>,
    steering: RwLock<()>,
    covered_inputs: std::sync::Mutex<
        HashMap<forge_provider_api::InvocationScope, Vec<forge_provider_api::CoveredInput>>,
    >,
    active: std::sync::Mutex<Option<ActiveExecution>>,
    settlements: std::sync::Mutex<
        HashMap<
            forge_provider_api::InvocationScope,
            Arc<OperationRecord<forge_provider_api::CompletedTurn>>,
        >,
    >,
    collection_watermarks: std::sync::Mutex<
        HashMap<forge_provider_api::InvocationScope, forge_provider_api::EventSequence>,
    >,
    close_task: Mutex<Option<Arc<forge_provider_runtime::retained_task::RetainedTask>>>,
    history_released: AtomicBool,
    rejected_inputs: Mutex<
        Vec<(
            forge_provider_api::InvocationScope,
            forge_provider_api::SubmissionId,
            forge_provider_api::DeliveryAttemptId,
        )>,
    >,
    ledger: Mutex<Vec<LedgerTurn>>,
    /// Latest known checkpoint in the history this binding keeps.
    fork_point: std::sync::Mutex<Option<HistoryTip>>,
}

/// Whether the CLI can choose the source leaf for a fork.
enum HistoryTip {
    Latest(String),
    /// A rewind can leave discarded entries in the native transcript.
    Rewound(String),
}

impl HistoryTip {
    fn checkpoint(&self) -> &str {
        match self {
            Self::Latest(checkpoint) | Self::Rewound(checkpoint) => checkpoint,
        }
    }
}

impl ClaudeBinding {
    /// Add accepted steering coverage only to its original retained prompt.
    fn cover_input(
        &self,
        scope: &forge_provider_api::InvocationScope,
        input: forge_provider_api::CoveredInput,
    ) -> Result<(), ProviderError> {
        let mut inputs = self.covered_inputs.lock_unpoisoned();
        let covered = inputs
            .get_mut(scope)
            .ok_or_else(|| failure(ProviderOperation::TurnSteer, ProviderFailureKind::Protocol))?;
        if let Some(retained) = covered
            .iter()
            .find(|retained| retained.submission_id() == input.submission_id())
        {
            if retained != &input {
                return Err(failure(
                    ProviderOperation::TurnSteer,
                    ProviderFailureKind::Protocol,
                ));
            }
        } else {
            covered.push(input);
        }
        Ok(())
    }

    /// Check whether native input preparation or a prompt worker is still running.
    fn has_active_prompt(&self) -> bool {
        self.active.lock_unpoisoned().is_some()
    }

    /// Derive current binding support from the registry descriptor and the live process.
    async fn capabilities(&self) -> forge_provider_api::capability::CapabilityManifest {
        if let Some(manifest) = self.state.effective_capabilities().await {
            return manifest;
        }
        let descriptor = crate::REGISTRATION.registration().descriptor();
        let mut manifest =
            forge_provider_api::capability::CapabilityManifest::from_descriptor(descriptor);
        manifest.provider_version = self.conversation.version().await;
        manifest
    }

    /// Revoke new work before asynchronous transport collection begins.
    async fn invalidate(&self, cause: ProviderError) {
        self.state.invalidate_binding(cause).await;
        self.state.revoke_callbacks().await;
    }

    /// Fence post-write results after the final await against interruption and pending collection.
    fn ensure_current_result(
        &self,
        context: &OperationContext,
        operation: ProviderOperation,
    ) -> Result<(), ProviderError> {
        if let Err(error) = context.check_admission(operation) {
            self.state.close_admission();
            return Err(operation_failure(
                operation,
                &error,
                ProviderPhase::Observation,
                FailureDisposition::Invalidated,
            ));
        }
        match self.state.ensure_admission(operation) {
            Ok(()) => Ok(()),
            Err(error) => match &error {
                ProviderError::Failure {
                    failure, message, ..
                } => {
                    let classified = ProviderError::from_failure(
                        failure.at_phase(ProviderPhase::Observation, failure.disposition()),
                        message.clone(),
                    );
                    Err(classified.with_source(error))
                }
                _ => Err(error),
            },
        }
    }

    /// Wait for exactly one retained invocation's collector without selecting current work.
    async fn settlement(
        &self,
        scope: &forge_provider_api::InvocationScope,
    ) -> Result<forge_provider_api::CompletedTurn, ProviderError> {
        let record = self
            .settlements
            .lock_unpoisoned()
            .get(scope)
            .cloned()
            .ok_or_else(|| {
                failure(
                    ProviderOperation::TurnInterrupt,
                    ProviderFailureKind::WrongInvocation,
                )
            })?;
        record.wait().await
    }

    /// Require no foreground turn, compaction, or other operation before a native mutation.
    async fn require_idle(&self, operation: ProviderOperation) -> Result<(), ProviderError> {
        if self.has_active_prompt() || self.state.has_active_work().await {
            return Err(failure(operation, ProviderFailureKind::ExecutionActive));
        }
        Ok(())
    }

    /// Inspect the persisted transcript while the caller holds this idle binding's operation.
    async fn contains_history_checkpoint(
        &self,
        context: &OperationContext,
        history: &forge_provider_api::ProviderSessionId,
        checkpoint: &forge_provider_api::CheckpointId,
        operation: ProviderOperation,
    ) -> Result<bool, ProviderError> {
        context.check_admission(operation)?;
        self.state.ensure_admission(operation)?;
        self.sink.check()?;
        if self.binding.provider_session_id.as_ref() != Some(history) {
            return Ok(false);
        }
        let Some(journal) = self.repair.clone() else {
            return Ok(false);
        };
        self.require_idle(operation).await?;
        let live_checkpoint = self
            .fork_point
            .lock_unpoisoned()
            .as_ref()
            .map(|tip| tip.checkpoint().to_owned());
        let checkpoint = checkpoint.clone();
        let found = tokio::task::spawn_blocking(move || {
            journal.contains_checkpoint(checkpoint.as_str(), live_checkpoint.as_deref())
        })
        .await
        .map_err(|error| crate::recovery::failure(operation, error.into()))?
        .map_err(|error| crate::recovery::failure(operation, error))?;
        context.check_admission(operation)?;
        self.state.ensure_admission(operation)?;
        Ok(found)
    }
}

/// Preserve known durable-history ownership while an open has not produced a public binding.
#[derive(Clone)]
struct HistoryReservation {
    owner: ThreadId,
    cleanup: ResourceCleanup,
}

/// Own Claude Code processes, retained conversations, native event decoding, and completion.
#[derive(Clone)]
pub struct ClaudeProvider {
    launcher: Arc<dyn ClaudeLauncher>,
    /// Cache the workspace model list across compatible provider leases.
    pub(crate) model_catalog: Arc<forge_provider_api::registration::SharedModels>,
    cleanup: ResourceCleanup,
    runtime_root: PathBuf,
    opening_cleanup: Arc<
        tokio::sync::Mutex<
            HashMap<
                forge_provider_api::OperationId,
                forge_provider_runtime::resource_cleanup::ResourceCleanup,
            >,
        >,
    >,
    bindings: Arc<std::sync::Mutex<HashMap<BindingId, Arc<ClaudeBinding>>>>,
    owners: Arc<Mutex<HashMap<ThreadId, BindingId>>>,
    preparation: Arc<Mutex<HashMap<ThreadId, Arc<Mutex<()>>>>>,
    history_admission: Arc<Mutex<()>>,
    history_reservations:
        Arc<Mutex<HashMap<forge_provider_api::ProviderSessionId, Vec<HistoryReservation>>>>,
    admission: Arc<AtomicBool>,
    shutdown_task: Arc<Mutex<Option<Arc<forge_provider_runtime::retained_task::RetainedTask>>>>,
    operations: Arc<Operations>,
    pending_inputs: Arc<PendingInputs>,
    unstarted_sessions: crate::transport::conversation::UnstartedSessions,
}

impl ClaudeProvider {
    /// Create a Claude Code owner from the configured launch command.
    pub fn new(command: Vec<String>, runtime_root: PathBuf) -> Result<Self, ProviderError> {
        if command.is_empty() {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::Rejected,
            ));
        }
        Ok(Self::with_launcher(
            Arc::new(ProcessLauncher::new(command)),
            runtime_root,
        ))
    }

    /// Create an owner that uses the supplied launcher for discovery and every conversation.
    /// The runtime root holds private session profiles and pending recovery records.
    pub fn with_launcher(launcher: Arc<dyn ClaudeLauncher>, runtime_root: PathBuf) -> Self {
        Self {
            launcher,
            model_catalog: Default::default(),
            cleanup: ResourceCleanup::default(),
            runtime_root,
            opening_cleanup: Default::default(),
            bindings: Arc::new(std::sync::Mutex::new(HashMap::new())),
            owners: Arc::new(Mutex::new(HashMap::new())),
            preparation: Arc::new(Mutex::new(HashMap::new())),
            history_admission: Arc::new(Mutex::new(())),
            history_reservations: Arc::new(Mutex::new(HashMap::new())),
            admission: Arc::new(AtomicBool::new(true)),
            shutdown_task: Arc::new(Mutex::new(None)),
            operations: Arc::new(Operations::new()),
            pending_inputs: Arc::new(PendingInputs::new()),
            unstarted_sessions: Default::default(),
        }
    }

    /// Resolve Claude's versioned repair record for a durable native conversation.
    fn repair_journal(&self, session: &str) -> Option<RepairJournal> {
        RepairJournal::new(
            &self.runtime_root,
            self.launcher.transcript_projects()?,
            session,
        )
    }

    /// Get the exact retained binding generation without opening a replacement.
    fn binding(
        &self,
        id: &BindingId,
        operation: ProviderOperation,
    ) -> Result<Arc<ClaudeBinding>, ProviderError> {
        self.bindings
            .lock_unpoisoned()
            .get(id)
            .cloned()
            .ok_or_else(|| failure(operation, ProviderFailureKind::SessionMissing))
    }
}

#[async_trait]
impl forge_provider_api::provider::Provider for ClaudeProvider {
    async fn capabilities(
        &self,
        binding: Option<&BindingId>,
    ) -> Result<forge_provider_api::CapabilityManifest, ProviderError> {
        let mut native_agents = false;
        let manifest = match binding {
            Some(id) => {
                let session = self.binding(id, ProviderOperation::Inspect)?;
                let manifest = session.state.effective_capabilities().await.ok_or_else(|| {
                    failure(ProviderOperation::Inspect, ProviderFailureKind::Initialization)
                })?;
                let selection = session.selection.lock().await;
                native_agents = session.interactive && selection.native_agents;
                session.state.ensure_admission(ProviderOperation::Inspect)?;
                manifest
            }
            None => forge_provider_api::CapabilityManifest::from_descriptor(
                crate::REGISTRATION.registration().descriptor(),
            ),
        };
        Ok(forge_provider_claude_definition::capability_report(manifest, binding, native_agents))
    }

    fn thread_rename(&self, binding: &BindingId, name: &str) {
        self.rename_session(binding, name)
    }

    fn image_attachment_delivery(&self) -> forge_provider_api::input::ImageAttachmentDelivery {
        forge_provider_api::input::ImageAttachmentDelivery::Inline
    }

    fn recovered_image_attachment_delivery(
        &self,
    ) -> forge_provider_api::input::ImageAttachmentDelivery {
        forge_provider_api::input::ImageAttachmentDelivery::SourcePath
    }

    async fn thread_open(
        &self,
        context: OperationContext,
        request: SessionRequest,
    ) -> Result<forge_provider_api::OpenedSession, ProviderError> {
        self.open_thread(context, request).await
    }

    async fn thread_configure(
        &self,
        context: OperationContext,
        binding: &BindingId,
        configuration: forge_provider_api::SessionConfiguration,
    ) -> Result<forge_provider_api::ConfiguredSession, ProviderError> {
        self.configure_thread(context, binding, configuration).await
    }

    async fn thread_fork(
        &self,
        context: OperationContext,
        request: forge_provider_api::SessionForkRequest,
    ) -> Result<forge_provider_api::ProviderForkResult, ProviderError> {
        self.fork_thread(context, request).await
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
    ) -> Result<forge_provider_api::CompactionResult, ProviderError> {
        self.compact_thread(context, binding, request).await
    }

    async fn thread_rewind(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: forge_provider_api::ThreadRewindRequest,
    ) -> Result<(), ProviderError> {
        self.rewind_thread(context, binding, request).await
    }

    async fn thread_close(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<(), ProviderError> {
        self.close_thread(context, binding).await
    }

    async fn thread_terminate(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<(), ProviderError> {
        self.terminate_thread(context, binding).await
    }

    async fn thread_terminate_opening(
        &self,
        context: OperationContext,
        thread: &forge_provider_api::ThreadId,
        opening: &forge_provider_api::OperationId,
    ) -> Result<bool, ProviderError> {
        self.terminate_opening(context, thread, opening).await
    }

    async fn turn_interrupt(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: forge_provider_api::CancelRequest,
    ) -> Result<forge_provider_api::TurnInterruptResult, ProviderError> {
        self.interrupt_turn(context, binding, request).await
    }

    async fn turn_start(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: PromptRequest,
    ) -> Result<InputAcceptance, ProviderError> {
        self.start_turn(context, binding, request).await
    }

    async fn turn_steer(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: SteeringRequest,
    ) -> Result<forge_provider_api::SteeringAcceptance, ProviderError> {
        self.steer_turn(context, binding, request).await
    }

    async fn input_retract(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: forge_provider_api::InputRetractRequest,
    ) -> Result<forge_provider_api::InputRetractOutcome, ProviderError> {
        self.retract_turn_input(context, binding, request).await
    }

    async fn shutdown(&self, context: OperationContext) -> Result<(), ProviderError> {
        self.shutdown_runtime(context).await
    }

    async fn release_temporary_generation(
        &self,
        operations: forge_provider_api::provider::TemporaryGenerationOperations,
    ) -> Result<(), ProviderError> {
        self.release_generation(operations).await
    }

    async fn context_breakdown(
        &self,
        context: OperationContext,
        binding: &forge_provider_api::BindingId,
    ) -> Result<Option<forge_provider_api::context::ContextBreakdown>, ProviderError> {
        self.inspect_context(context, binding).await
    }

    async fn usage_read(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<Option<forge_provider_api::usage::ProviderUsage>, ProviderError> {
        self.read_usage(context, binding).await
    }

    async fn model_list(
        &self,
        context: OperationContext,
        query: forge_provider_api::catalog::QueryContext,
    ) -> Result<Vec<forge_provider_api::ProviderModel>, ProviderError> {
        self.query_models(context, query).await
    }

    async fn agent_definition_list(
        &self,
        context: OperationContext,
        query: forge_provider_api::catalog::QueryContext,
    ) -> Result<Option<Vec<forge_provider_api::catalog::AgentDefinition>>, ProviderError> {
        self.query_agents(context, query).await
    }

    async fn skill_list(
        &self,
        context: OperationContext,
        query: forge_provider_api::catalog::QueryContext,
    ) -> Result<Vec<forge_provider_api::catalog::SkillDefinition>, ProviderError> {
        self.query_skills(context, query).await
    }

    async fn mcp_list(
        &self,
        context: OperationContext,
        query: forge_provider_api::catalog::McpQuery,
    ) -> Result<Vec<forge_provider_api::catalog::McpDefinition>, ProviderError> {
        self.query_mcp(context, query).await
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
