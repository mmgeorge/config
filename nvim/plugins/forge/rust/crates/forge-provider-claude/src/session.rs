//! Binding state, frame normalization, and callback authority for one Claude Code conversation.
//!
//! The decoder turns stream-json frames into `AdapterActivity`. It never publishes turn start or
//! completion; the shared `RetainedTurn` runner owns those. A Forge turn begins with the user
//! input the adapter writes and ends at the CLI `result` that leaves none of the turn's inputs
//! queued: steering that the CLI queues behind a finishing CLI turn starts the next CLI turn, and
//! the decoder absorbs that turn into the same Forge turn so steering is never lost or orphaned.

mod events;

use self::events::decode::{
    apply_compact_metadata, apply_compaction_status, classify_pending, item, tool_completion,
};
use crate::tools::targets::{self, HOST_TOOL_SERVER, ToolKind};
use crate::transport::wire::content::{ToolInput, Usage};
use crate::transport::wire::control::{
    AgentHookOutput, CanUseTool, ControlReply, HookEvent, HookReply, InboundControl, InboundControlRequest,
    PermissionDecision,
};
use crate::transport::wire::stdout::{
    CommandLifecycleFrame, CommandState, CompactBoundaryFrame, ResultFrame, StatusFrame,
};
use forge_provider_api::permissions::{PermissionRequest, PermissionResponse, PermissionSubject};
use forge_provider_api::*;
use forge_provider_runtime::error::{LockUnpoisoned, now_ms, provider_failure};
use std::collections::{HashMap, HashSet};
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};
use tokio::sync::{Mutex, RwLock, oneshot};
use tokio_util::sync::CancellationToken;

/// Whether the client had asked the CLI to stop the turn when a tool's result arrived.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum TurnProgress {
    Running,
    Interrupting,
}

/// The native end of one Forge turn.
#[derive(Clone, Debug)]
pub(crate) struct TurnEnd {
    pub outcome: turn::TurnOutcome,
    /// The CLI's explanation for the failed result that ended this turn.
    pub failure_message: Option<String>,
    pub completed_at_ms: i64,
    /// The summed time of the CLI turns that reported the turn's token usage.
    pub duration_ms: Option<u64>,
    /// The last transcript chain entry of the turn, which is its rewind checkpoint.
    pub checkpoint: Option<String>,
    /// Inputs the turn consumed, in delivery order.
    pub commands: Vec<String>,
    /// Whether the CLI started an input of this turn, recording it as a user entry, that no
    /// assistant entry answers.
    pub unanswered: bool,
}

/// The native end of one `/compact` operation.
#[derive(Clone, Debug)]
pub(crate) struct CompactionEnd {
    pub compaction: Option<Compaction>,
}

struct CompactionEndDeliveryFailure {
    _end: CompactionEnd,
}

impl std::fmt::Debug for CompactionEndDeliveryFailure {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str("CompactionEndDeliveryFailure")
    }
}

impl std::fmt::Display for CompactionEndDeliveryFailure {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str("Claude compaction completion was not delivered")
    }
}

impl std::error::Error for CompactionEndDeliveryFailure {}

/// Capture immutable callback routing for the admitted provider turn.
struct ActiveTurn {
    generation: Arc<()>,
    revocation: CancellationToken,
    sink: ProviderEventSink,
    address: TurnAddress,
    permissions: Option<Arc<dyn permissions::ProviderPermissions>>,
    provider_tools: Option<Arc<dyn control::ProviderTools>>,
    execution_started: bool,
    native_start: Option<NativeTurnStart>,
    /// Inputs written for this turn: the prompt first, then steering in write order.
    commands: Vec<String>,
    /// Whether the CLI is running a turn for one of these inputs, and so owes a `result`.
    native_turn_running: bool,
    interrupting: bool,
}

/// A compaction requested through `/compact`.
struct ActiveOperation {
    sink: ProviderEventSink,
    compaction: Compaction,
    ended: Option<oneshot::Sender<CompactionEnd>>,
}

/// One streamed message or reasoning item.
struct MessageItem {
    item_id: ItemId,
    api_message_id: String,
    block_index: u64,
    reasoning: bool,
    text: String,
    role: Option<AgentMessageRole>,
}

/// One tool invocation item.
struct ToolItem {
    item_id: ItemId,
    kind: ToolKind,
    descriptor: ToolDescriptor,
    started: bool,
    finished: bool,
    denied: Option<String>,
    progress_output: String,
    delegation: Option<events::children::Assignment>,
}

/// Per-turn normalization state.
#[derive(Default)]
struct TurnDecoder {
    children: HashMap<String, events::children::Child>,
    child_calls: HashSet<String>,
    ambiguous_calls: HashSet<String>,
    native_agents: bool,
    agent_overrides: std::collections::BTreeMap<String, AgentOverride>,
    observed_agent_settings: std::collections::BTreeMap<String, AgentOverride>,
    current_api_message: Option<String>,
    native_tool_waits: Vec<(std::time::Instant, std::time::Instant)>,
    native_wait_started: Option<std::time::Instant>,
    native_message_open: bool,
    native_message_completed: bool,
    native_timing_incomplete: bool,
    /// Partial inputs waiting for an authoritative assistant tool block to admit the call.
    partial_inputs: HashMap<(String, u64), Vec<String>>,
    /// Complete `assistant` frames received per API message, which locate each frame's block.
    assistant_blocks: HashMap<String, u64>,
    messages: Vec<MessageItem>,
    tools: HashMap<String, ToolItem>,
    tool_order: Vec<String>,
    checkpoint: Option<String>,
    /// Whether the CLI started an input of this turn after the turn's last assistant entry.
    ///
    /// The CLI records a started input as a user entry. A steer still queued at a CLI turn's
    /// `result` starts a follow-up CLI turn after the answer, so a stop can leave a request
    /// unanswered behind an answered checkpoint.
    unanswered_input: bool,
    /// The `duration_ms` of each CLI turn whose `result` reported usage, in arrival order.
    ///
    /// A Forge turn's duration covers only these, because a speed figure divides the reported
    /// output by it: a follow-up CLI turn that a stop ended before any message reports no usage,
    /// and its few milliseconds once stood in for the whole answer's time.
    usage_durations: Vec<Option<u64>>,
    model_resolved: bool,
    last_result: Option<ResultFrame>,
    /// Latest usage of each API message in the current CLI turn, in arrival order.
    ///
    /// A result the client aborted mid-stream reports zero usage although its messages already
    /// consumed their prompts; these figures stand in for it. Each result clears them, so the
    /// next CLI turn of a steered Forge turn starts empty.
    message_usage: Vec<MessageUsage>,
}

impl TurnDecoder {
    /// Sum the durations of the CLI turns that reported usage, unknown when one of them gave no
    /// duration or none reported usage.
    fn usage_duration_ms(&self) -> Option<u64> {
        if self.usage_durations.is_empty() {
            return None;
        }
        self.usage_durations
            .iter()
            .try_fold(0_u64, |total, duration| total.checked_add((*duration)?))
    }
}

/// One API message's latest usage report and whether its output count is final.
///
/// Input counts are fixed when the message starts. The output count is final only in a
/// `message_delta` that names a stop reason; the CLI copies the `message_start` count into the
/// message's assistant frames and into the `message_delta` it writes to close an abandoned
/// stream, so any other count is the few tokens generated before the stream began, not an
/// estimate. A frame's `stop_reason` does not prove its count final, because an interrupted
/// answer was reported as five output tokens from such frames.
struct MessageUsage {
    message_id: String,
    usage: Usage,
    output_final: bool,
}

/// How far a usage report's output count can be trusted.
#[derive(Clone, Copy, PartialEq, Eq)]
enum OutputCount {
    /// The count as of a frame sent while the message still streamed.
    Provisional,
    /// The message's completed output count.
    Final,
}

/// A tracked steering input written to the CLI whose consumption is not yet reported.
///
/// The CLI reports `command_lifecycle started` for the input's frame `uuid` when it adds the
/// input to the next model request, both when the input folds into the running CLI turn after a
/// tool result and when it starts a follow-up CLI turn. The model's first output after that
/// report is the input's consumption evidence, which the adapter publishes as a native user item
/// carrying `submission_id`. A stop that ends the request before any output leaves the steer
/// unread, and the adapter withdraws its request from the CLI history.
#[derive(Clone)]
struct RecordedSteering {
    submission_id: SubmissionId,
    /// The invocation that steered, which the report must still address.
    scope: InvocationScope,
    text: String,
}

/// Retain live selection while the conversation owns the model catalog.
#[derive(Default)]
pub(crate) struct SessionCatalog {
    pub selected_model: Option<String>,
}

/// Own native observations and callback authority for one binding.
pub(crate) struct ClaudeSessionState {
    admission: AtomicBool,
    admission_revocation: CancellationToken,
    collected: AtomicBool,
    provider_admission: Arc<AtomicBool>,
    first_failure: Mutex<Option<ProviderError>>,
    active: RwLock<Option<ActiveTurn>>,
    retained: RwLock<Option<ActiveTurn>>,
    callback_work: Arc<RwLock<()>>,
    operation: Mutex<Option<ActiveOperation>>,
    /// The compaction the CLI runs on its own, which no Forge operation owns.
    native_compaction: Mutex<Option<Compaction>>,
    capabilities: RwLock<Option<(ProviderEventSink, capability::CapabilityManifest)>>,
    host_tools: std::sync::Mutex<Vec<control::ControlToolDefinition>>,
    decoder: Mutex<TurnDecoder>,
    commands: std::sync::Mutex<HashMap<String, tokio::sync::watch::Sender<CommandState>>>,
    /// Tracked steering by frame `uuid`, held until the CLI starts, cancels, or loses it.
    steering: std::sync::Mutex<HashMap<String, RecordedSteering>>,
    /// Tracked steering the CLI started, in start order, held until the model's next output.
    started_steering: std::sync::Mutex<Vec<RecordedSteering>>,
    turn_end: std::sync::Mutex<Option<oneshot::Sender<Result<TurnEnd, ProviderError>>>>,
    output: Mutex<completion::ProviderCompletion>,
    catalog: RwLock<SessionCatalog>,
    reported_notices: Mutex<HashSet<String>>,
    unsupported_events: Mutex<HashSet<String>>,
    instructions: Mutex<forge_provider_runtime::instructions::InstructionTracker>,
    instruction_workspace: RwLock<String>,
}

impl ClaudeSessionState {
    /// Create native callback state sharing the provider's immediate shutdown admission gate.
    pub(crate) fn new(provider_admission: Arc<AtomicBool>) -> Self {
        Self {
            admission: AtomicBool::new(true),
            admission_revocation: CancellationToken::new(),
            collected: AtomicBool::new(false),
            provider_admission,
            first_failure: Mutex::new(None),
            active: RwLock::new(None),
            retained: RwLock::new(None),
            callback_work: Arc::new(RwLock::new(())),
            operation: Mutex::new(None),
            native_compaction: Mutex::new(None),
            capabilities: RwLock::new(None),
            host_tools: std::sync::Mutex::new(Vec::new()),
            decoder: Mutex::new(TurnDecoder::default()),
            commands: std::sync::Mutex::new(HashMap::new()),
            steering: std::sync::Mutex::new(HashMap::new()),
            started_steering: std::sync::Mutex::new(Vec::new()),
            turn_end: std::sync::Mutex::new(None),
            output: Mutex::new(completion::ProviderCompletion::default()),
            catalog: RwLock::new(SessionCatalog::default()),
            reported_notices: Mutex::new(HashSet::new()),
            unsupported_events: Mutex::new(HashSet::new()),
            instructions: Mutex::new(Default::default()),
            instruction_workspace: RwLock::new(String::new()),
        }
    }

    // ----- Admission -----------------------------------------------------------------------

    /// Identify whether this binding still needs its initial instruction-file query.
    pub(crate) async fn instructions_initialized(&self) -> bool {
        self.instructions.lock().await.initialized()
    }

    /// Retain initial sources until positively observed native work owns their timeline rows.
    pub(crate) async fn initialize_instructions(&self, paths: Vec<String>, workspace: &str) {
        *self.instruction_workspace.write().await = workspace.to_owned();
        self.instructions
            .lock()
            .await
            .initialize(paths, Vec::new(), workspace);
    }

    /// Get whether this native binding still permits new operations.
    pub(crate) fn is_admitting(&self) -> bool {
        self.admission.load(Ordering::Acquire) && self.provider_admission.load(Ordering::Acquire)
    }

    /// Close native admission before any asynchronous cleanup boundary.
    pub(crate) fn close_admission(&self) {
        self.admission.store(false, Ordering::Release);
        self.admission_revocation.cancel();
    }

    /// Get the original failure after admission was revoked by native observation.
    pub(crate) async fn binding_failure(&self) -> Option<ProviderError> {
        self.first_failure.lock().await.clone()
    }

    /// Retain the original typed binding failure across cleanup retries.
    pub(crate) async fn retain_failure(&self, cause: ProviderError) -> ProviderError {
        self.first_failure.lock().await.get_or_insert(cause).clone()
    }

    /// Record positive full-resource collection separately from admission revocation.
    pub(crate) async fn mark_collected(&self) {
        let mut decoder = self.decoder.lock().await;
        decoder.children.clear();
        decoder.native_agents = false;
        self.collected.store(true, Ordering::Release);
    }

    /// Reject revoked work as invalidated until native owners prove full collection.
    pub(crate) fn ensure_admission(
        &self,
        operation: ProviderOperation,
    ) -> Result<(), ProviderError> {
        if self.is_admitting() {
            return Ok(());
        }
        let (kind, disposition) = if self.collected.load(Ordering::Acquire) {
            (
                ProviderFailureKind::BindingClosed,
                FailureDisposition::Closed,
            )
        } else {
            (
                ProviderFailureKind::BindingInvalidated,
                FailureDisposition::Invalidated,
            )
        };
        Err(ProviderError::from(
            ProviderFailure::new(operation, kind).at_phase(ProviderPhase::Admission, disposition),
        ))
    }

    /// Revoke a failed native binding without waiting on the callback currently reporting it.
    pub(crate) async fn invalidate_binding(&self, mut cause: ProviderError) {
        self.close_admission();
        self.recorded_steering().clear();
        self.started_steering().clear();
        self.revoke_authority().await;
        if let Some(operation) = self.operation.lock().await.as_mut()
            && let Some(ended) = operation.ended.take()
            && let Err(error) = ended.send(CompactionEnd { compaction: None })
        {
            cause = ProviderError::Combined {
                primary: Box::new(cause),
                secondary: vec![
                    provider_failure(ProviderFailureKind::Transport)
                        .with_source(CompactionEndDeliveryFailure { _end: error }),
                ],
            };
        }
        self.retain_failure(cause.clone()).await;
        self.end_turn(Err(cause));
    }

    /// Revoke authority locally without waiting for callback collection.
    pub(crate) async fn revoke_authority(&self) {
        if let Some(active) = self.active.write().await.as_mut() {
            active.revocation.cancel();
            active.permissions = None;
            active.provider_tools = None;
        }
        if let Some(retained) = self.retained.write().await.as_mut() {
            retained.revocation.cancel();
            retained.permissions = None;
            retained.provider_tools = None;
        }
    }

    /// Revoke invocation callback authority, then wait for running callbacks to finish.
    pub(crate) async fn revoke_callbacks(&self) {
        self.revoke_authority().await;
        let _collected = self.callback_work.write().await;
    }

    /// Revoke only the named invocation when cancellation races with a successor.
    pub(crate) async fn revoke_invocation_callbacks(&self, scope: &InvocationScope) {
        let mut revoked = false;
        for slot in [&self.active, &self.retained] {
            if let Some(turn) = slot
                .write()
                .await
                .as_mut()
                .filter(|turn| &turn.address.scope == scope)
            {
                turn.revocation.cancel();
                turn.permissions = None;
                turn.provider_tools = None;
                revoked = true;
            }
        }
        if revoked {
            let _collected = self.callback_work.write().await;
        }
    }

    /// Report whether a foreground turn or compaction is active.
    pub(crate) async fn has_active_work(&self) -> bool {
        self.active.read().await.is_some() || self.operation.lock().await.is_some()
    }

    // ----- Turn lifecycle ------------------------------------------------------------------

    /// Snapshot confirmed settings from the most recently admitted invocation.
    pub(crate) async fn observed_agent_settings(&self) -> std::collections::BTreeMap<String, AgentOverride> {
        self.decoder.lock().await.observed_agent_settings.clone()
    }

    /// Install the invocation's callback authority before its prompt is written.
    pub(crate) async fn begin_turn(
        &self,
        sink: ProviderEventSink,
        address: TurnAddress,
        permissions: Arc<dyn permissions::ProviderPermissions>,
        provider_tools: Arc<dyn control::ProviderTools>,
        start: NativeTurnStart,
        native_agents: bool,
        agent_overrides: std::collections::BTreeMap<String, AgentOverride>,
    ) -> Result<oneshot::Receiver<Result<TurnEnd, ProviderError>>, ProviderError> {
        if self.operation.lock().await.is_some() {
            return Err(provider_failure(ProviderFailureKind::ExecutionActive));
        }
        let mut active = self.active.write().await;
        self.ensure_admission(ProviderOperation::TurnStart)?;
        if active.is_some() {
            return Err(provider_failure(ProviderFailureKind::ExecutionActive));
        }
        *self.retained.write().await = None;
        *self.output.lock().await = completion::ProviderCompletion::default();
        *self.decoder.lock().await = TurnDecoder {
            native_agents,
            agent_overrides,
            ..TurnDecoder::default()
        };
        let (ended, receiver) = oneshot::channel();
        *self.turn_end.lock_unpoisoned() = Some(ended);
        *active = Some(ActiveTurn {
            generation: Arc::new(()),
            revocation: CancellationToken::new(),
            sink,
            address,
            permissions: Some(permissions),
            provider_tools: Some(provider_tools),
            execution_started: false,
            native_start: Some(start),
            commands: Vec::new(),
            native_turn_running: false,
            interrupting: false,
        });
        Ok(receiver)
    }

    /// Register an input before it is written and return its delivery observer.
    ///
    /// An input that joins the active turn keeps the turn open until the CLI starts it. Joining
    /// fails once the turn's end was decided, so steering never reaches a turn nobody owns.
    pub(crate) async fn track_command(
        &self,
        uuid: &str,
        joins_active_turn: bool,
    ) -> Result<tokio::sync::watch::Receiver<CommandState>, ProviderError> {
        let (sender, receiver) = tokio::sync::watch::channel(CommandState::Other);
        {
            let mut active = self.active.write().await;
            if joins_active_turn {
                let ending = self.turn_end.lock_unpoisoned().is_none();
                let active = active
                    .as_mut()
                    .filter(|active| !ending && !active.interrupting)
                    .ok_or_else(|| provider_failure(ProviderFailureKind::WrongInvocation))?;
                active.commands.push(uuid.to_owned());
            }
            self.commands
                .lock_unpoisoned()
                .insert(uuid.to_owned(), sender);
        }
        if joins_active_turn {
            // Prose already streaming when the steer joins cannot be the final answer.
            self.demote_pending_prose().await?;
        }
        Ok(receiver)
    }

    /// Forget a command the CLI never received.
    pub(crate) async fn forget_command(&self, uuid: &str) {
        self.commands.lock_unpoisoned().remove(uuid);
        self.recorded_steering().remove(uuid);
        if let Some(active) = self.active.write().await.as_mut() {
            active.commands.retain(|command| command != uuid);
        }
    }

    /// Retain a tracked steering input before its frame is written, so the CLI's `started`
    /// report for `uuid` can publish its consumption under the steering invocation.
    pub(crate) fn record_steering(
        &self,
        uuid: &str,
        submission_id: SubmissionId,
        scope: InvocationScope,
        text: String,
    ) {
        self.recorded_steering().insert(
            uuid.to_owned(),
            RecordedSteering {
                submission_id,
                scope,
                text,
            },
        );
    }

    fn recorded_steering(&self) -> std::sync::MutexGuard<'_, HashMap<String, RecordedSteering>> {
        self.steering.lock_unpoisoned()
    }

    fn started_steering(&self) -> std::sync::MutexGuard<'_, Vec<RecordedSteering>> {
        self.started_steering.lock_unpoisoned()
    }

    /// Publish the consumption of every started steer once the model's output follows it.
    ///
    /// Callers run this before they emit the output, so each consumption report precedes the
    /// output that answers it.
    async fn publish_started_steering(&self) -> Result<(), ProviderError> {
        let started = std::mem::take(&mut *self.started_steering());
        for steering in started {
            self.publish_consumed_steering(steering).await?;
        }
        Ok(())
    }

    /// Publish a started steering input's consumption on its original turn.
    ///
    /// The report addresses the active turn only while that turn still belongs to the steering
    /// invocation; evidence for a retired invocation is dropped rather than attached to its
    /// successor.
    async fn publish_consumed_steering(
        &self,
        steering: RecordedSteering,
    ) -> Result<(), ProviderError> {
        let Some(address) = self
            .active_address()
            .await
            .filter(|address| address.scope == steering.scope)
        else {
            return Ok(());
        };
        let item_id = ItemId::new(format!("steering:{}", steering.submission_id.as_str()))
            .map_err(|error| provider_failure(ProviderFailureKind::Protocol).with_source(error))?;
        for activity in AdapterActivity::input_consumed(
            &address.thread_id,
            &address.turn_id,
            &item_id,
            steering.submission_id,
            steering.text,
        ) {
            self.emit(activity).await?;
        }
        Ok(())
    }

    /// Mark the active turn as interrupted so its next result ends it even with queued input.
    pub(crate) async fn mark_interrupting(&self, scope: &InvocationScope) -> bool {
        let mut active = self.active.write().await;
        match active
            .as_mut()
            .filter(|active| &active.address.scope == scope)
        {
            Some(active) => {
                active.interrupting = true;
                true
            }
            None => false,
        }
    }

    /// Get the written command identities after steering admission has been fenced.
    pub(crate) async fn interrupt_commands(&self, scope: &InvocationScope) -> Vec<String> {
        self.active
            .read()
            .await
            .as_ref()
            .filter(|active| &active.address.scope == scope)
            .map(|active| active.commands.clone())
            .unwrap_or_default()
    }

    /// Report whether native observations established the active turn.
    pub(crate) async fn execution_started(&self) -> bool {
        self.active
            .read()
            .await
            .as_ref()
            .is_some_and(|active| active.execution_started)
            || self
                .retained
                .read()
                .await
                .as_ref()
                .is_some_and(|retained| retained.execution_started)
    }

    /// Record positive processing evidence independently of input acceptance.
    pub(crate) async fn observe_native_start(
        &self,
        observed_at_ms: i64,
    ) -> Result<(), ProviderError> {
        let (start, address, first) = {
            let mut active = self.active.write().await;
            let Some(active) = active.as_mut() else {
                return Ok(());
            };
            let first = !active.execution_started;
            active.execution_started = true;
            (active.native_start.clone(), active.address.clone(), first)
        };
        if let Some(start) = start {
            start.observed(observed_at_ms).await?;
        }
        if first {
            let workspace = self.instruction_workspace.read().await.clone();
            let instructions = self.instructions.lock().await.initial(&address, &workspace);
            for instruction in instructions {
                self.publish(instruction).await?;
            }
            let model = self.catalog.read().await.selected_model.clone();
            if let Some(model_id) = model.and_then(|model| ModelId::new(model).ok()) {
                self.decoder.lock().await.model_resolved = true;
                self.publish(AdapterActivity::Turn {
                    thread_id: address.thread_id,
                    turn_id: address.turn_id,
                    event: TurnMetadataEvent::ModelResolved(ResolvedModel {
                        model_id,
                        observed_at_ms,
                    }),
                })
                .await?;
            }
        }
        Ok(())
    }

    /// Close unfinished items, then retain the turn's routing for late collection.
    pub(crate) async fn finish(&self, outcome: turn::TurnOutcome) -> Result<(), ProviderError> {
        let address = self
            .active
            .read()
            .await
            .as_ref()
            .map(|active| active.address.clone());
        let Some(address) = address else {
            return Ok(());
        };
        // Steering the retiring invocation never started, or that no output answered, has no
        // turn left to report into.
        self.recorded_steering()
            .retain(|_, steering| steering.scope != address.scope);
        self.started_steering()
            .retain(|steering| steering.scope != address.scope);
        let completed = matches!(outcome, turn::TurnOutcome::Completed { .. });
        let (events, unfinished) = {
            let mut decoder = self.decoder.lock().await;
            let unfinished = !decoder.children.is_empty() || decoder.tools.values().any(|tool| {
                decoder.native_agents && tool.delegation.is_some() && !tool.finished
            });
            (finish_items(&mut decoder, &address, completed), unfinished)
        };
        let mut result = Ok(());
        for event in events {
            if let Err(error) = self.publish(event).await {
                result = Err(error);
                break;
            }
        }
        *self.retained.write().await = self.active.write().await.take();
        if unfinished {
            // A root result alone cannot retire a child.
            let failure = provider_failure(ProviderFailureKind::ResourceConflict);
            self.invalidate_binding(failure.clone()).await;
            return Err(failure);
        }
        if self.is_admitting() {
            self.decoder.lock().await.native_agents = false;
        }
        result
    }

    /// Take the completion evidence collected for the finished turn.
    pub(crate) async fn take_completion(&self) -> completion::ProviderCompletion {
        std::mem::take(&mut *self.output.lock().await)
    }

    /// Collect waits from complete API message and tool-result boundaries.
    pub(crate) async fn take_native_tool_waits(
        &self,
    ) -> Option<Vec<(std::time::Instant, std::time::Instant)>> {
        let mut decoder = self.decoder.lock().await;
        (decoder.native_message_completed
            && !decoder.native_message_open
            && !decoder.native_timing_incomplete
            && decoder.native_wait_started.is_none()
            && decoder.tools.values().all(|tool| tool.finished))
        .then(|| std::mem::take(&mut decoder.native_tool_waits))
    }

    /// Record context usage for the finished turn and publish it on the thread.
    ///
    /// The query runs after `finish` retired the turn, so the retained turn names the thread
    /// when no successor is active.
    pub(crate) async fn publish_context_usage(
        &self,
        usage: context::ContextUsage,
    ) -> Result<(), ProviderError> {
        self.output.lock().await.metrics.context_usage = Some(usage.clone());
        let active = self
            .active
            .read()
            .await
            .as_ref()
            .map(|active| active.address.thread_id.clone());
        let thread_id = match active {
            Some(thread_id) => thread_id,
            None => match self.retained.read().await.as_ref() {
                Some(retained) => retained.address.thread_id.clone(),
                None => return Ok(()),
            },
        };
        self.publish(AdapterActivity::Thread {
            thread_id,
            event: ThreadEvent::ContextUsage(usage),
        })
        .await
    }

    /// Record one input's delivery progress.
    ///
    /// The CLI ends a running turn with a `result`. An interrupt that reaches an input still in the
    /// CLI's queue, as when the CLI is starting after a resume or a fork, cancels that input and
    /// prints no `result`, because no CLI turn ran for it. Once the active turn has neither a CLI
    /// turn running nor an input left to start one, the cancellation is the last frame the CLI
    /// sends for it, so the cancellation ends the turn as interrupted. Waiting for a `result`
    /// instead runs out the interrupt grace period and invalidates a healthy binding.
    async fn command_lifecycle(
        &self,
        lifecycle: CommandLifecycleFrame,
    ) -> Result<(), ProviderError> {
        {
            let mut commands = self.commands.lock_unpoisoned();
            if let Some(record) = commands.get(&lifecycle.command_uuid) {
                record.send_replace(lifecycle.state);
            }
            if matches!(
                lifecycle.state,
                CommandState::Completed | CommandState::Cancelled
            ) {
                commands.remove(&lifecycle.command_uuid);
            }
        }
        // `started` is the boundary where steering joins the next model request, and the model's
        // next output reports its consumption. A cancelled input, or one that completes without
        // starting, never reached the model.
        let steering = match lifecycle.state {
            CommandState::Started | CommandState::Cancelled | CommandState::Completed => {
                self.recorded_steering().remove(&lifecycle.command_uuid)
            }
            _ => None,
        };
        if lifecycle.state == CommandState::Started
            && let Some(steering) = steering
        {
            self.started_steering().push(steering);
        }
        if !matches!(
            lifecycle.state,
            CommandState::Started | CommandState::Cancelled
        ) {
            return Ok(());
        }
        let (checkpoint, unanswered, duration_ms) = {
            let decoder = self.decoder.lock().await;
            (
                decoder.checkpoint.clone(),
                decoder.unanswered_input,
                decoder.usage_duration_ms(),
            )
        };
        let mut active_turn = self.active.write().await;
        let Some(active) = active_turn
            .as_mut()
            .filter(|active| active.commands.contains(&lifecycle.command_uuid))
        else {
            return Ok(());
        };
        if lifecycle.state == CommandState::Started {
            active.native_turn_running = true;
            drop(active_turn);
            // The CLI records a started input as a user entry before its model request.
            self.decoder.lock().await.unanswered_input = true;
            return Ok(());
        }
        if active.native_turn_running || self.awaits_native_start(active) {
            return Ok(());
        }
        self.end_turn(Ok(TurnEnd {
            outcome: turn::TurnOutcome::Interrupted,
            failure_message: None,
            completed_at_ms: now_ms(),
            duration_ms,
            checkpoint,
            commands: active.commands.clone(),
            unanswered,
        }));
        Ok(())
    }

    /// Report whether the active turn holds a steer the CLI has not started yet.
    ///
    /// The CLI reads such a steer only at its next model step, or starts another turn for it,
    /// so no prose streamed before then can be the turn's final answer.
    async fn steering_waits(&self) -> bool {
        self.active
            .read()
            .await
            .as_ref()
            .is_some_and(|active| !active.interrupting && self.awaits_native_start(active))
    }

    /// Mark the turn's unclassified prose as commentary once a steer joins it.
    async fn demote_pending_prose(&self) -> Result<(), ProviderError> {
        let Some(address) = self.active_address().await else {
            return Ok(());
        };
        let events = classify_pending(
            &mut *self.decoder.lock().await,
            &address,
            Some(AgentMessageRole::Commentary),
        );
        for event in events {
            self.emit(event).await?;
        }
        Ok(())
    }

    /// Report whether the CLI still holds an input of this turn that it has not started.
    fn awaits_native_start(&self, active: &ActiveTurn) -> bool {
        let commands = self.commands.lock_unpoisoned();
        active.commands.iter().any(|command| {
            commands.get(command).is_some_and(|record| {
                matches!(*record.borrow(), CommandState::Queued | CommandState::Other)
            })
        })
    }

    /// Deliver the turn's native end to its waiting runner.
    fn end_turn(&self, end: Result<TurnEnd, ProviderError>) {
        if let Some(ended) = self.turn_end.lock_unpoisoned().take() {
            let _ = ended.send(end);
        }
    }

    // ----- Compaction ----------------------------------------------------------------------

    /// Begin a `/compact` operation published under its own operation scope.
    ///
    /// `compaction_id` is the host operation identity, so the notifications and the returned
    /// result settle the one timeline record the host created for this attempt.
    pub(crate) async fn begin_compaction(
        &self,
        sink: ProviderEventSink,
        thread_id: &ThreadId,
        compaction_id: &str,
    ) -> Result<oneshot::Receiver<CompactionEnd>, ProviderError> {
        if self.active.read().await.is_some() {
            return Err(provider_failure(ProviderFailureKind::ExecutionActive));
        }
        let mut operation = self.operation.lock().await;
        if operation.is_some() {
            return Err(provider_failure(ProviderFailureKind::ExecutionActive));
        }
        let (ended, receiver) = oneshot::channel();
        *operation = Some(ActiveOperation {
            sink,
            compaction: Compaction {
                id: compaction_id.to_owned(),
                thread_id: thread_id.as_str().into(),
                state: CompactionState::Running,
                manual: true,
                started_at_ms: Some(now_ms()),
                completed_at_ms: None,
                result: compaction::CompactionResult::default(),
            },
            ended: Some(ended),
        });
        Ok(receiver)
    }

    /// Release the compaction operation after its result was collected.
    pub(crate) async fn finish_compaction(&self) {
        *self.operation.lock().await = None;
    }

    // ----- Native compaction ---------------------------------------------------------------

    /// Get the thread, and the active turn when one runs, that owns a CLI-started compaction.
    ///
    /// The CLI compacts mid-turn when the context fills, or between turns, where the retained
    /// turn names the thread.
    async fn compaction_owner(&self) -> Option<(ThreadId, Option<TurnId>)> {
        if let Some(active) = self.active.read().await.as_ref() {
            return Some((
                active.address.thread_id.clone(),
                Some(active.address.turn_id.clone()),
            ));
        }
        self.retained
            .read()
            .await
            .as_ref()
            .map(|retained| (retained.address.thread_id.clone(), None))
    }

    /// Publish a CLI-started compaction on its owner.
    async fn publish_native_compaction(&self, compaction: Compaction) -> Result<(), ProviderError> {
        let Some((thread_id, turn_id)) = self.compaction_owner().await else {
            return Ok(());
        };
        self.publish(AdapterActivity::Thread {
            thread_id,
            event: ThreadEvent::CompactionUpdated {
                turn_id,
                compaction: Box::new(compaction),
            },
        })
        .await
    }

    /// Start a record for a compaction the CLI began without a Forge `/compact`.
    fn start_native_compaction(
        &self,
        thread_id: &ThreadId,
        frame_uuid: Option<&str>,
    ) -> Compaction {
        Compaction {
            id: match frame_uuid {
                Some(uuid) => format!("claude-compaction-{uuid}"),
                None => format!("claude-compaction-{}", now_ms()),
            },
            thread_id: thread_id.as_str().into(),
            state: CompactionState::Running,
            manual: false,
            started_at_ms: Some(now_ms()),
            completed_at_ms: None,
            result: compaction::CompactionResult::default(),
        }
    }

    /// Report the CLI's compaction status when no Forge operation owns it.
    async fn native_compaction_status(&self, status: StatusFrame) -> Result<(), ProviderError> {
        let Some((thread_id, _)) = self.compaction_owner().await else {
            return Ok(());
        };
        let update = {
            let mut native = self.native_compaction.lock().await;
            if status.status.as_deref() == Some("compacting")
                && native.as_ref().is_none_or(|record| record.state != CompactionState::Running)
            {
                *native = Some(self.start_native_compaction(&thread_id, status.uuid.as_deref()));
            }
            let Some(record) = native.as_mut() else { return Ok(()) };
            if !apply_compaction_status(record, &status) {
                return Ok(());
            }
            record.clone()
        };
        self.publish_native_compaction(update).await
    }

    /// Fill the CLI-started compaction from its boundary, starting it when no status preceded.
    async fn native_compaction_boundary(
        &self,
        boundary: CompactBoundaryFrame,
    ) -> Result<(), ProviderError> {
        let Some((thread_id, _)) = self.compaction_owner().await else {
            return Ok(());
        };
        let update = {
            let mut native = self.native_compaction.lock().await;
            if native
                .as_ref()
                .is_none_or(|record| record.state != CompactionState::Running)
            {
                *native = Some(self.start_native_compaction(&thread_id, Some(&boundary.uuid)));
            }
            let record = native.as_mut().expect("native compaction was just started");
            let metadata = &boundary.compact_metadata;
            apply_compact_metadata(record, metadata);
            // Storage requires both context readings or neither.
            if let (Some(before), Some(after)) = (metadata.pre_tokens, metadata.post_tokens) {
                record.result.context_tokens_before = Some(before);
                record.result.context_tokens_after = Some(after);
            }
            record.clone()
        };
        self.publish_native_compaction(update).await
    }

    /// Keep the CLI's compaction summary on the running CLI-started compaction.
    async fn native_compaction_summary(&self, text: String) -> Result<(), ProviderError> {
        let update = {
            let mut native = self.native_compaction.lock().await;
            let Some(record) = native
                .as_mut()
                .filter(|record| record.state == CompactionState::Running)
            else {
                return Ok(());
            };
            record.result.summary_content = Some(text);
            record.clone()
        };
        self.publish_native_compaction(update).await
    }

    // ----- Catalog and capabilities -------------------------------------------------------

    /// Install the binding publisher independently of any foreground invocation.
    pub(crate) async fn install_capabilities(
        &self,
        sink: ProviderEventSink,
        manifest: capability::CapabilityManifest,
    ) {
        *self.capabilities.write().await = Some((sink, manifest));
    }

    /// Get support already published on this binding's ordered stream.
    pub(crate) async fn effective_capabilities(&self) -> Option<capability::CapabilityManifest> {
        self.capabilities
            .read()
            .await
            .as_ref()
            .map(|(_, manifest)| manifest.clone())
    }

    /// Get the model selected for subsequent turns.
    pub(crate) async fn selected_model(&self) -> Option<String> {
        self.catalog.read().await.selected_model.clone()
    }

    pub(crate) async fn update_catalog(&self, update: impl FnOnce(&mut SessionCatalog)) {
        update(&mut *self.catalog.write().await);
    }

    /// Replace the host tools served over the SDK MCP server and report whether they changed.
    pub(crate) fn replace_host_tools(&self, tools: Vec<control::ControlToolDefinition>) -> bool {
        let mut current = self.host_tools.lock_unpoisoned();
        if *current == tools {
            return false;
        }
        *current = tools;
        true
    }

    // ----- Publication ---------------------------------------------------------------------

    /// Get the active operation's publisher before falling back to a settled invocation.
    async fn publication_sink(&self) -> Option<ProviderEventSink> {
        if let Some(active) = self.active.read().await.as_ref() {
            return Some(active.sink.clone());
        }
        if let Some(operation) = self.operation.lock().await.as_ref() {
            return Some(operation.sink.clone());
        }
        if let Some(retained) = self.retained.read().await.as_ref() {
            return Some(retained.sink.clone());
        }
        self.capabilities
            .read()
            .await
            .as_ref()
            .map(|(sink, _)| sink.clone())
    }

    /// Publish root-turn activity after recording native start evidence.
    async fn emit(&self, event: AdapterActivity) -> Result<(), ProviderError> {
        if matches!(
            event,
            AdapterActivity::Item { .. }
                | AdapterActivity::Turn {
                    event: TurnMetadataEvent::Usage(_) | TurnMetadataEvent::TodosChanged,
                    ..
                }
        ) {
            self.observe_native_start(now_ms()).await?;
        }
        self.publish(event).await
    }

    /// Publish activity through the current owner without recording start evidence.
    async fn publish(&self, event: AdapterActivity) -> Result<(), ProviderError> {
        let sink = self
            .publication_sink()
            .await
            .ok_or_else(|| provider_failure(ProviderFailureKind::Rejected))?;
        let workspace = self.instruction_workspace.read().await.clone();
        let reads = self.instructions.lock().await.observe(&event, &workspace);
        let writer = sink.activity_writer();
        writer.send_wait(event).await?;
        for read in reads {
            writer.send_wait(read).await?;
        }
        Ok(())
    }

    /// Get the active turn's address.
    async fn active_address(&self) -> Option<TurnAddress> {
        self.active
            .read()
            .await
            .as_ref()
            .map(|active| active.address.clone())
    }

    /// Get the thread that owns binding-scoped warnings.
    async fn warning_thread(&self) -> Option<ThreadId> {
        let sink = self.publication_sink().await?;
        Some(sink.scope().thread_id().clone())
    }

    /// Surface a native notice once per binding.
    async fn notice(&self, text: &str) -> Result<(), ProviderError> {
        self.native_notice(text, ProviderNoticeSeverity::Warning, ProviderFailureKind::Unknown)
            .await
    }

    async fn native_notice(
        &self,
        text: &str,
        severity: ProviderNoticeSeverity,
        category: ProviderFailureKind,
    ) -> Result<(), ProviderError> {
        let text = text.trim();
        if text.is_empty() {
            return Ok(());
        }
        let Some(thread_id) = self.warning_thread().await else {
            return Ok(());
        };
        let Ok(message) = SanitizedMessage::new(text) else {
            return Ok(());
        };
        if severity != ProviderNoticeSeverity::Error
            && !self.reported_notices.lock().await.insert(text.to_owned())
        {
            return Ok(());
        }
        self.publish(AdapterActivity::Warning(ProviderWarning {
            scope: WarningScope::Thread { thread_id },
            kind: ProviderWarningKind::NativeNotice { category },
            severity,
            message,
        }))
        .await
    }

    /// Warn once per binding about a frame kind this adapter does not apply.
    async fn unsupported(&self, kind: &str) -> Result<(), ProviderError> {
        if !self.unsupported_events.lock().await.insert(kind.to_owned()) {
            return Ok(());
        }
        let Some(thread_id) = self.warning_thread().await else {
            return Ok(());
        };
        let message = SanitizedMessage::new(format!(
            "Claude Code reported `{kind}`, which Forge does not apply"
        ))
        .map_err(|error| provider_failure(ProviderFailureKind::Protocol).with_source(error))?;
        self.publish(AdapterActivity::Warning(ProviderWarning {
            scope: WarningScope::Thread { thread_id },
            kind: ProviderWarningKind::UnsupportedNativeEvent,
            severity: ProviderNoticeSeverity::Warning,
            message,
        }))
        .await
    }

    // ----- Inbound control requests ------------------------------------------------------

    async fn handle_control(
        &self,
        request: InboundControlRequest,
        cancelled: CancellationToken,
    ) -> Result<ControlReply, String> {
        match request.request {
            InboundControl::CanUseTool(permission)
                if permission.requires_user_interaction == Some(true) =>
            {
                let message = "Forge does not support Claude interactive tool prompts";
                self.interactive_rejection(message).await?;
                Ok(ControlReply::Permission(PermissionDecision::Deny {
                    message: message.into(),
                    interrupt: false,
                    tool_use_id: permission.tool_use_id,
                }))
            }
            InboundControl::CanUseTool(permission) => {
                let tool_use_id = permission.tool_use_id.clone();
                let decision = match self.authorize(*permission, cancelled).await {
                    Ok(Some(decision)) => decision,
                    Ok(None) => PermissionDecision::Deny {
                        message: "Forge could not resolve this permission request".into(),
                        interrupt: true,
                        tool_use_id,
                    },
                    Err(error) => {
                        self.invalidate_binding(error).await;
                        PermissionDecision::Deny {
                            message: "Forge could not resolve this permission request".into(),
                            interrupt: true,
                            tool_use_id,
                        }
                    }
                };
                Ok(ControlReply::Permission(decision))
            }
            InboundControl::McpMessage {
                server_name,
                message,
            } if server_name == HOST_TOOL_SERVER => Ok(ControlReply::Mcp(
                self.host_tool(message.unwrap_or_default()).await,
            )),
            InboundControl::McpMessage { server_name, .. } => Err(format!(
                "Forge serves no SDK MCP server named {server_name}"
            )),
            InboundControl::HookCallback { callback_id, input } => {
                let _callback = self.callback_work.read().await;
                if callback_id.as_deref() == Some("forge-agent") {
                    let decoder = self.decoder.lock().await;
                    let output = if let Some(HookEvent::PreToolUse {
                        tool_name, tool_use_id, agent_id: None, tool_input,
                    }) = input
                        && self.is_admitting() && decoder.native_agents
                        && tool_name == "Agent" && !tool_input.run_in_background
                        && tool_input.team_name.is_none()
                        && decoder.caller(Some(&tool_use_id), "Agent", None).is_some()
                    {
                        let name = tool_input.subagent_type.as_deref().unwrap_or("general-purpose");
                        decoder.agent_overrides.get(name)
                            .and_then(|preference| AgentHookOutput::apply(tool_input, preference))
                    } else {
                        Some(AgentHookOutput::deny("Only verified foreground agents are available."))
                    };
                    return Ok(ControlReply::Hook(HookReply {
                        r#continue: true,
                        output,
                    }));
                }
                if callback_id.as_deref() == Some("forge-instructions")
                    && let Some(HookEvent::InstructionsLoaded {
                        file_path,
                        prompt_id,
                    }) = input
                {
                    let authority = self
                        .active
                        .read()
                        .await
                        .as_ref()
                        .filter(|active| {
                            !active.revocation.is_cancelled()
                                && active.commands.contains(&prompt_id)
                        })
                        .map(|active| (active.address.clone(), active.sink.activity_writer()));
                    if let Some((address, writer)) = authority {
                        if let Err(error) = self.observe_native_start(now_ms()).await {
                            self.invalidate_binding(error.clone()).await;
                            return Err(error.to_string());
                        }
                        let workspace = self.instruction_workspace.read().await.clone();
                        let read = self
                            .instructions
                            .lock()
                            .await
                            .read(&address, &file_path, &workspace);
                        if let Some(read) = read
                            && let Err(error) = writer.send_wait(read).await
                        {
                            let error = ProviderError::from(error);
                            self.invalidate_binding(error.clone()).await;
                            return Err(error.to_string());
                        }
                    }
                }
                Ok(ControlReply::Hook(HookReply { r#continue: true, output: None }))
            }
            InboundControl::Other { subtype } => {
                let message = format!("Unsupported Claude control request: {subtype}");
                self.interactive_rejection(&message).await?;
                Err(message)
            }
        }
    }

    async fn interactive_rejection(&self, message: &str) -> Result<(), String> {
        self.native_notice(message, ProviderNoticeSeverity::Error, ProviderFailureKind::Rejected)
            .await
            .map_err(|error| error.to_string())
    }

    /// Resolve one `can_use_tool` request through Harness permission policy.
    async fn authorize(
        &self,
        permission: CanUseTool,
        cancelled: CancellationToken,
    ) -> Result<Option<PermissionDecision>, ProviderError> {
        let tool_use_id = permission.tool_use_id.clone();
        let cancel = || PermissionDecision::Deny {
            message: "The permission request was cancelled".into(),
            interrupt: true,
            tool_use_id: tool_use_id.clone(),
        };
        if !self.is_admitting() {
            return Ok(Some(cancel()));
        }
        let (address, permissions, generation, revocation) = {
            let active = self.active.read().await;
            let Some(active) = active.as_ref() else {
                return Ok(None);
            };
            let Some(permissions) = active.permissions.as_ref() else {
                return Ok(None);
            };
            (
                active.address.clone(),
                permissions.clone(),
                active.generation.clone(),
                active.revocation.clone(),
            )
        };
        let _callback = self.callback_work.read().await;
        let authorizing = async {
            self.observe_native_start(now_ms()).await?;
            let caller = self.decoder.lock().await.caller(
                Some(&tool_use_id), targets::display_name(&permission.tool_name), permission.agent_id.as_deref()
            );
            let Some((child, item_id)) = caller else {
                return Ok(Some(PermissionDecision::Deny {
                    message: "Claude tool request has no verified caller".to_owned(),
                    interrupt: false,
                    tool_use_id: tool_use_id.clone(),
                }));
            };
            let subject = item_id.map_or(PermissionSubject::Unattached, PermissionSubject::Tool);
            let request = PermissionRequest {
                id: uuid::Uuid::new_v4().to_string(),
                provider: super::REGISTRATION.identity(),
                subject,
                reason: permission.decision_reason.or(permission.description),
                target_list: targets::permission_targets(
                    &permission.tool_name,
                    &ToolInput::read(&permission.input),
                    permission.blocked_path.as_deref(),
                ),
            };
            let response = if let Some(child) = &child {
                permissions.authorize_observed_child(&address.scope, child, request).await
            } else {
                permissions.before_tool(&address.scope).await?;
                permissions.authorize(&address.scope, request).await
            };
            let current = self.active.read().await.as_ref().is_some_and(|current| {
                Arc::ptr_eq(&current.generation, &generation) && !current.revocation.is_cancelled()
            });
            if !current || !self.is_admitting() {
                return Ok(Some(cancel()));
            }
            let decision = match response {
                PermissionResponse::Allow => {
                    if child.is_none() {
                        self.tool_execution_started(&address, &tool_use_id).await?;
                    }
                    PermissionDecision::Allow {
                        updated_input: permission.input,
                        tool_use_id: tool_use_id.clone(),
                    }
                }
                PermissionResponse::Deny { reason } => {
                    let message =
                        reason.unwrap_or_else(|| "Forge denied this tool call".to_owned());
                    let mut decoder = self.decoder.lock().await;
                    let owner = match child {
                        Some(child) => decoder.children.values_mut()
                            .find(|run| run.agent.address() == &child).map(|run| &mut run.decoder),
                        None => Some(&mut *decoder),
                    };
                    if let Some(tool) = owner.and_then(|owner| owner.tools.get_mut(&tool_use_id)) {
                        tool.denied = Some(message.clone());
                    }
                    PermissionDecision::Deny {
                        message,
                        interrupt: false,
                        tool_use_id: tool_use_id.clone(),
                    }
                }
                PermissionResponse::Cancelled => cancel(),
            };
            Ok(Some(decision))
        };
        tokio::select! {
            biased;
            _ = self.admission_revocation.cancelled() => Ok(Some(cancel())),
            _ = revocation.cancelled() => Ok(Some(cancel())),
            _ = cancelled.cancelled() => Ok(Some(cancel())),
            decision = authorizing => decision,
        }
    }

    /// Publish a tool's execution start once its permission was granted.
    async fn tool_execution_started(
        &self,
        address: &TurnAddress,
        tool_use_id: &str,
    ) -> Result<(), ProviderError> {
        let item_id = {
            let mut decoder = self.decoder.lock().await;
            match decoder.tools.get_mut(tool_use_id) {
                Some(tool) if !tool.started => {
                    tool.started = true;
                    Some(tool.item_id.clone())
                }
                _ => None,
            }
        };
        if let Some(item_id) = item_id {
            self.emit(item(
                address,
                &item_id,
                ItemEvent::Tool {
                    event: ToolItemEvent::ExecutionStarted,
                },
            ))
            .await?;
        }
        Ok(())
    }

    /// Answer one MCP message for the Harness control tool server.
    async fn host_tool(&self, message: crate::tools::Request) -> crate::tools::Envelope {
        let tools = self.host_tools.lock_unpoisoned().clone();
        match crate::tools::handle(message, &tools) {
            crate::tools::HostToolMessage::Immediate(response) => response,
            crate::tools::HostToolMessage::Call { id, call } => {
                let outcome = self.call_host_tool(&tools, call).await;
                crate::tools::call_result(id, outcome)
            }
        }
    }

    async fn call_host_tool(
        &self,
        tools: &[control::ControlToolDefinition],
        call: crate::tools::Call,
    ) -> Result<String, String> {
        let name = call.name();
        if !tools.iter().any(|tool| tool.name == name) {
            return Err(format!("Tool {name} is not available in this turn"));
        }
        let (scope, provider_tools, revocation) = {
            let active = self.active.read().await;
            let active = active
                .as_ref()
                .ok_or_else(|| "No Forge turn is active".to_owned())?;
            let provider_tools = active
                .provider_tools
                .as_ref()
                .cloned()
                .ok_or_else(|| "The Forge turn no longer accepts tool calls".to_owned())?;
            (
                active.address.scope.clone(),
                provider_tools,
                active.revocation.clone(),
            )
        };
        let _callback = self.callback_work.read().await;
        let (child, item_id) = self.decoder.lock().await
            .caller(call.tool_use_id(), name, None)
            .ok_or_else(|| "Claude SDK tool has no verified caller".to_owned())?;
        let call = call.into_invocation(item_id)?;
        tokio::select! {
            biased;
            _ = revocation.cancelled() => Err("The Forge turn ended".to_owned()),
            outcome = async {
                match child {
                    Some(child) => provider_tools.call_observed_child_reply(&scope, &child, call).await,
                    None => provider_tools.call_reply(&scope, call).await,
                }
            } => {
                host_tool_result(outcome)
            }
        }
    }
}

impl TurnDecoder {
    /// Require one live tool-use block for inherited calls. A retired child ID never falls back to Main.
    fn caller(
        &self,
        id: Option<&str>,
        name: &str,
        agent: Option<&str>,
    ) -> Option<(Option<TurnAddress>, Option<ItemId>)> {
        if !self.native_agents {
            if agent.is_some() || name == "Agent" || id.is_some_and(|id| self.child_calls.contains(id)) {
                return None;
            }
            return Some((None, id.and_then(|id| self.tools.get(id)).map(|t| t.item_id.clone())));
        }
        let id = id?;
        if self.ambiguous_calls.contains(id) {
            return None;
        }
        if self.child_calls.contains(id) {
            if self.tools.contains_key(id) || name == "Agent" { return None }
            let child = self.children.values().find(|run| run.decoder.tools.contains_key(id))?;
            let tool = child.decoder.tools.get(id)?;
            if tool.finished || tool.descriptor.name != name || child.native_id.is_none()
                || agent.is_some_and(|agent| Some(agent) != child.native_id.as_deref()) {
                return None;
            }
            return Some((Some(child.agent.address().clone()), Some(tool.item_id.clone())));
        }
        let tool = self.tools.get(id)?;
        (agent.is_none() && !tool.finished && tool.descriptor.name == name)
            .then(|| (None, Some(tool.item_id.clone())))
    }
}

/// Finish one decoder's pending messages and tools in their original order.
fn finish_items(decoder: &mut TurnDecoder, address: &TurnAddress, completed: bool) -> Vec<AdapterActivity> {
    let mut events = Vec::new();
    // The end of the turn settles every pending role, whatever the outcome. Harness
    // hides an interrupted response and keeps other prose, so a reply left unclassified
    // at an interruption would stay in the transcript as no other provider's does.
    events.extend(classify_pending(
        decoder,
        address,
        Some(AgentMessageRole::Response),
    ));
    for message in std::mem::take(&mut decoder.messages) {
        let completion = MessageCompletion {
            text: message.text.into(),
            outcome: if completed {
                MessageOutcome::Completed
            } else {
                MessageOutcome::Interrupted
            },
        };
        events.push(item(
            address,
            &message.item_id,
            ItemEvent::Completed(if message.reasoning {
                ItemCompletion::Reasoning(completion)
            } else {
                ItemCompletion::AgentMessage(completion)
            }),
        ));
    }
    for tool_use_id in std::mem::take(&mut decoder.tool_order) {
        let Some(tool) = decoder.tools.get_mut(&tool_use_id) else {
            continue;
        };
        if tool.finished {
            continue;
        }
        tool.finished = true;
        events.push(item(
            address,
            &tool.item_id,
            ItemEvent::Completed(tool_completion(
                tool.kind,
                ToolCompletion {
                    outcome: ToolOutcome::Interrupted,
                    descriptor: Some(tool.descriptor.clone()),
                    output: None,
                    changes: Default::default(),
                },
            )),
        ));
    }
    events
}

/// Map a Harness tool reply to the MCP call outcome, where `Err` becomes an `isError` result.
///
/// A refused or failed call answers with its reason as text; reporting it as a success made the
/// CLI, and the timeline after it, count the call as successful.
fn host_tool_result(outcome: Result<control::ToolReply, ProviderError>) -> Result<String, String> {
    match outcome {
        Ok(reply) if reply.is_failure() => Err(reply.text),
        Ok(reply) => Ok(reply.text),
        Err(error) => Err(error.to_string()),
    }
}

#[cfg(test)]
mod tests {
    use super::events::decode::{append_text, complete_text, without_cwd_reset};
    use super::{
        AdapterActivity, ItemEvent, MessageItemEvent, TurnAddress, TurnDecoder, host_tool_result,
    };

    #[test]
    fn streamed_message_keeps_authoritative_completion() {
        let thread_id = forge_provider_api::testing::root_thread("claude-output");
        let address = TurnAddress {
            scope: forge_provider_api::InvocationScope::new(thread_id.clone(), "exchange"),
            thread_id,
            turn_id: forge_provider_api::TurnId::new("turn").unwrap(),
        };
        let mut decoder = TurnDecoder::default();
        append_text(&mut decoder, &address, "message", 0, false, "é".into()).unwrap();

        let delta = String::from("lan");
        let events = append_text(&mut decoder, &address, "message", 0, false, delta).unwrap();
        assert!(matches!(
            events.as_slice(),
            [AdapterActivity::Item {
                event: ItemEvent::Message { event: MessageItemEvent::Delta(text) },
                ..
            }] if text == "lan"
        ));

        let events = complete_text(
            &mut decoder,
            &address,
            "message",
            0,
            false,
            "élan 🍃".into(),
        )
        .unwrap();
        assert!(matches!(
            events.as_slice(),
            [AdapterActivity::Item {
                event: ItemEvent::Message { event: MessageItemEvent::Delta(text) },
                ..
            }] if text == " 🍃"
        ));
        let corrected =
            complete_text(&mut decoder, &address, "message", 0, false, "élan!".into()).unwrap();
        assert!(corrected.is_empty());
        assert_eq!(decoder.messages[0].text, "élan!");
    }

    /// A Harness tool that refused or failed is an MCP error result carrying its reason, so the
    /// CLI records a failed call; an answered call stays a success.
    #[test]
    fn refused_and_failed_calls_are_native_failures_with_their_reason() {
        use forge_provider_api::control::ToolReply;
        assert_eq!(
            host_tool_result(Ok(ToolReply::failed(
                "plan_complete failed with 1 error: task changed"
            ))),
            Err("plan_complete failed with 1 error: task changed".to_owned())
        );
        assert!(host_tool_result(Err(forge_provider_api::ProviderError::Cancelled)).is_err());
        assert_eq!(
            host_tool_result(Ok(ToolReply::succeeded("text"))),
            Ok("text".to_owned())
        );
    }

    /// The CLI's directory-restore footer is dropped, and ordinary output stays intact.
    #[test]
    fn shell_output_drops_the_cwd_reset_footer() {
        assert_eq!(
            without_cwd_reset("hi\nShell cwd was reset to C:\\work".into()),
            "hi"
        );
        assert_eq!(without_cwd_reset("Shell cwd was reset to /work".into()), "");
        assert_eq!(
            without_cwd_reset("line one\nline two".into()),
            "line one\nline two"
        );
    }
}
