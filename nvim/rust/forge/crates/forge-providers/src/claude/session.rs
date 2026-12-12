//! Binding state, frame normalization, and callback authority for one Claude Code conversation.
//!
//! The decoder turns stream-json frames into `AdapterActivity`. It never publishes turn start or
//! completion; the shared `RetainedTurn` runner owns those. A Forge turn begins with the user
//! input the adapter writes and ends at the CLI `result` that leaves none of the turn's inputs
//! queued: steering that the CLI queues behind a finishing CLI turn starts the next CLI turn, and
//! the decoder absorbs that turn into the same Forge turn so steering is never lost or orphaned.

use crate::error::{LockUnpoisoned, now_ms, provider_failure};
use super::tool_targets::{self, HOST_TOOL_SERVER, ToolKind};
use super::transport::{FrameHandler, TransportFailure};
use super::wire::content::{ContentBlock, ToolResultBlock, ToolUseBlock, Usage, UserContent};
use super::wire::control::{CanUseTool, InboundControl, InboundControlRequest, PermissionDecision};
use super::wire::stdout::{
    AssistantFrame, CommandLifecycleFrame, CommandState, CompactBoundaryFrame, CompactMetadata,
    ResultFrame, StatusFrame, StdoutFrame, StreamDelta, StreamEvent, SystemFrame, UserFrame,
};
use async_trait::async_trait;
use forge_provider_api::permissions::{PermissionRequest, PermissionResponse, PermissionSubject};
use forge_provider_api::*;
use serde_json::{Value, json};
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
}

/// Per-turn normalization state.
#[derive(Default)]
struct TurnDecoder {
    current_api_message: Option<String>,
    native_tool_waits: Vec<(std::time::Instant, std::time::Instant)>,
    native_wait_started: Option<std::time::Instant>,
    native_message_open: bool,
    native_message_completed: bool,
    native_timing_incomplete: bool,
    /// Block kinds by API message and stream index, from `content_block_start`.
    block_kind: HashMap<(String, u64), String>,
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
    instructions: Mutex<crate::instructions::InstructionTracker>,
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
    pub(crate) fn mark_collected(&self) {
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
    pub(crate) async fn invalidate_binding(&self, cause: ProviderError) {
        self.close_admission();
        self.recorded_steering().clear();
        self.started_steering().clear();
        self.retain_failure(cause.clone()).await;
        self.revoke_authority().await;
        self.end_turn(Err(cause.clone()));
        if let Some(operation) = self.operation.lock().await.as_mut()
            && let Some(ended) = operation.ended.take()
        {
            let _ = ended.send(CompactionEnd { compaction: None });
        }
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

    /// Install the invocation's callback authority before its prompt is written.
    pub(crate) async fn begin_turn(
        &self,
        sink: ProviderEventSink,
        address: TurnAddress,
        permissions: Arc<dyn permissions::ProviderPermissions>,
        provider_tools: Arc<dyn control::ProviderTools>,
        start: NativeTurnStart,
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
        *self.decoder.lock().await = TurnDecoder::default();
        let (ended, receiver) = oneshot::channel();
        *self
            .turn_end
            .lock_unpoisoned() = Some(ended);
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
                let ending = self
                    .turn_end
                    .lock_unpoisoned()
                    .is_none();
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
        self.commands
            .lock_unpoisoned()
            .remove(uuid);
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
        self.steering
            .lock_unpoisoned()
    }

    fn started_steering(&self) -> std::sync::MutexGuard<'_, Vec<RecordedSteering>> {
        self.started_steering
            .lock_unpoisoned()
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
            .map_err(|_| provider_failure(ProviderFailureKind::Protocol))?;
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
        let mut events = Vec::new();
        {
            let mut decoder = self.decoder.lock().await;
            // The end of the turn settles every pending role, whatever the outcome. Harness
            // hides an interrupted response and keeps other prose, so a reply left unclassified
            // at an interruption would stay in the transcript as no other provider's does.
            events.extend(classify_pending(
                &mut decoder,
                &address,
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
                    &address,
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
                    &address,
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
        }
        let mut result = Ok(());
        for event in events {
            if let Err(error) = self.publish(event).await {
                result = Err(error);
                break;
            }
        }
        *self.retained.write().await = self.active.write().await.take();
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
            let mut commands = self
                .commands
                .lock_unpoisoned();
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
        let commands = self
            .commands
            .lock_unpoisoned();
        active.commands.iter().any(|command| {
            commands.get(command).is_some_and(|record| {
                matches!(*record.borrow(), CommandState::Queued | CommandState::Other)
            })
        })
    }

    /// Deliver the turn's native end to its waiting runner.
    fn end_turn(&self, end: Result<TurnEnd, ProviderError>) {
        if let Some(ended) = self
            .turn_end
            .lock_unpoisoned()
            .take()
        {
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
    fn start_native_compaction(&self, thread_id: &ThreadId, frame_uuid: Option<&str>) -> Compaction {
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
            if status.status.as_deref() == Some("compacting") {
                if native
                    .as_ref()
                    .is_some_and(|record| record.state == CompactionState::Running)
                {
                    return Ok(());
                }
                let record = self.start_native_compaction(&thread_id, status.uuid.as_deref());
                *native = Some(record.clone());
                record
            } else {
                let Some(record) = native.as_mut() else {
                    return Ok(());
                };
                if record.state != CompactionState::Running
                    || !apply_compaction_status(record, &status)
                {
                    return Ok(());
                }
                record.clone()
            }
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
        let mut current = self
            .host_tools
            .lock_unpoisoned();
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
                    event: TurnMetadataEvent::Usage(_) | TurnMetadataEvent::ChecklistUpdated(_),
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
        let text = text.trim();
        if text.is_empty() || !self.reported_notices.lock().await.insert(text.to_owned()) {
            return Ok(());
        }
        let Some(thread_id) = self.warning_thread().await else {
            return Ok(());
        };
        let Ok(message) = SanitizedMessage::new(text) else {
            return Ok(());
        };
        self.publish(AdapterActivity::Warning(ProviderWarning {
            scope: WarningScope::Thread { thread_id },
            kind: ProviderWarningKind::NativeNotice {
                category: ProviderFailureKind::Unknown,
            },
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
        .map_err(|_| provider_failure(ProviderFailureKind::Protocol))?;
        self.publish(AdapterActivity::Warning(ProviderWarning {
            scope: WarningScope::Thread { thread_id },
            kind: ProviderWarningKind::UnsupportedNativeEvent,
            message,
        }))
        .await
    }

    // ----- Frame decoding ------------------------------------------------------------------

    async fn handle_frame(&self, frame: StdoutFrame) -> Result<(), ProviderError> {
        match frame {
            StdoutFrame::StreamEvent(frame) if frame.parent_tool_use_id.is_none() => {
                self.stream_event(frame.event).await
            }
            StdoutFrame::Assistant(frame) if frame.parent_tool_use_id.is_none() => {
                self.assistant(frame).await
            }
            StdoutFrame::User(frame) if frame.parent_tool_use_id.is_none() => {
                self.user(frame).await
            }
            // Native subagents are disallowed, so nested frames carry nothing Harness owns.
            StdoutFrame::StreamEvent(_) | StdoutFrame::Assistant(_) | StdoutFrame::User(_) => {
                Ok(())
            }
            StdoutFrame::Result(result) => self.result(result).await,
            StdoutFrame::System(system) => self.system(system).await,
            StdoutFrame::CommandLifecycle(lifecycle) => self.command_lifecycle(lifecycle).await,
            StdoutFrame::Recognized { .. } | StdoutFrame::RateLimit(_) => Ok(()),
            StdoutFrame::Unknown { kind, .. } => self.unsupported(&kind).await,
            StdoutFrame::ControlRequest(_)
            | StdoutFrame::ControlResponse(_)
            | StdoutFrame::ControlCancelRequest { .. } => Ok(()),
        }
    }

    async fn stream_event(&self, event: StreamEvent) -> Result<(), ProviderError> {
        let received_at = std::time::Instant::now();
        let Some(address) = self.active_address().await else {
            return Ok(());
        };
        // Prose streamed while a steer waits for the CLI is never the final answer: the steer
        // joins the next model step or starts another CLI turn within this Forge turn.
        let steering = self.steering_waits().await;
        let events = {
            let mut decoder = self.decoder.lock().await;
            match event {
                StreamEvent::MessageStart { message_id, usage } => {
                    decoder.native_timing_incomplete |=
                        decoder.native_message_open || decoder.native_wait_started.is_some();
                    decoder.native_message_open = true;
                    if let Some(usage) = &usage {
                        record_message_usage(
                            &mut decoder,
                            &message_id,
                            usage,
                            OutputCount::Provisional,
                        );
                    }
                    decoder.current_api_message = Some(message_id);
                    Vec::new()
                }
                StreamEvent::ContentBlockStart { index, block_kind } => {
                    if let Some(message) = decoder.current_api_message.clone() {
                        decoder.block_kind.insert((message, index), block_kind);
                    }
                    Vec::new()
                }
                StreamEvent::ContentBlockDelta { index, delta } => {
                    let Some(message) = decoder.current_api_message.clone() else {
                        return Ok(());
                    };
                    match delta {
                        StreamDelta::Text(text) => {
                            let mut events =
                                append_text(&mut decoder, &address, &message, index, false, text)?;
                            if steering {
                                events.extend(classify_pending(
                                    &mut decoder,
                                    &address,
                                    Some(AgentMessageRole::Commentary),
                                ));
                            }
                            events
                        }
                        StreamDelta::Thinking(text) => {
                            append_text(&mut decoder, &address, &message, index, true, text)?
                        }
                        StreamDelta::Other => Vec::new(),
                    }
                }
                StreamEvent::MessageDelta { stop_reason, usage } => {
                    if let Some(reason) = stop_reason.as_deref() {
                        decoder.native_timing_incomplete |= !decoder.native_message_open;
                        decoder.native_message_open = false;
                        decoder.native_message_completed = true;
                        if decoder.tools.values().any(|tool| !tool.finished) {
                            if reason == "tool_use" {
                                decoder.native_wait_started = Some(received_at);
                            } else {
                                decoder.native_timing_incomplete = true;
                            }
                        }
                    }
                    if let (Some(message), Some(usage)) =
                        (decoder.current_api_message.clone(), &usage)
                    {
                        // The API ends every message it finished with a stop reason. The CLI
                        // closes an abandoned stream with its own `message_delta`, which copies
                        // the partial message's null stop reason and its start count.
                        let count = if stop_reason.is_some() {
                            OutputCount::Final
                        } else {
                            OutputCount::Provisional
                        };
                        record_message_usage(&mut decoder, &message, usage, count);
                    }
                    // Text in an API message that stopped to call a tool precedes that call. A
                    // message that ended the model's turn is its reply, known here rather than
                    // at the result the CLI sends after its post-turn work; other stop reasons
                    // leave the role to the turn's end. A waiting steer starts another CLI
                    // turn after this one, so the message that ended this one is commentary.
                    match stop_reason.as_deref() {
                        Some("tool_use") => classify_pending(
                            &mut decoder,
                            &address,
                            Some(AgentMessageRole::Commentary),
                        ),
                        Some("end_turn") if steering => classify_pending(
                            &mut decoder,
                            &address,
                            Some(AgentMessageRole::Commentary),
                        ),
                        Some("end_turn") => classify_pending(
                            &mut decoder,
                            &address,
                            Some(AgentMessageRole::Response),
                        ),
                        _ => Vec::new(),
                    }
                }
                StreamEvent::ContentBlockStop { .. }
                | StreamEvent::MessageStop
                | StreamEvent::Other { .. } => Vec::new(),
            }
        };
        if !events.is_empty() {
            self.publish_started_steering().await?;
        }
        for event in events {
            self.emit(event).await?;
        }
        Ok(())
    }

    async fn assistant(&self, frame: AssistantFrame) -> Result<(), ProviderError> {
        let Some(address) = self.active_address().await else {
            return Ok(());
        };
        if let Some(error) = frame.error.as_deref() {
            self.decoder.lock().await.last_result = None;
            self.record_assistant_error(error).await;
        }
        let message_id = frame.message.id.clone();
        let mut events = Vec::new();
        let mut checklist = None;
        {
            let mut decoder = self.decoder.lock().await;
            if let Some(uuid) = &frame.uuid {
                decoder.checkpoint = Some(uuid.clone());
                decoder.unanswered_input = false;
            }
            if decoder.current_api_message.is_none() {
                decoder.current_api_message = Some(message_id.clone());
            }
            if let Some(usage) = &frame.message.usage {
                record_message_usage(&mut decoder, &message_id, usage, OutputCount::Provisional);
            }
            for block in frame.message.content {
                let index = {
                    let counter = decoder
                        .assistant_blocks
                        .entry(message_id.clone())
                        .or_insert(0);
                    let index = *counter;
                    *counter += 1;
                    index
                };
                match block {
                    ContentBlock::Text(text) => events.extend(complete_text(
                        &mut decoder,
                        &address,
                        &message_id,
                        index,
                        false,
                        text.text,
                    )?),
                    ContentBlock::Thinking(thinking) => events.extend(complete_text(
                        &mut decoder,
                        &address,
                        &message_id,
                        index,
                        true,
                        thinking.thinking,
                    )?),
                    ContentBlock::ToolUse(tool) => {
                        // Every earlier prose block precedes this tool call.
                        events.extend(classify_pending(
                            &mut decoder,
                            &address,
                            Some(AgentMessageRole::Commentary),
                        ));
                        if tool.name == "TodoWrite" {
                            checklist = todo_checklist(&tool.input, &address);
                        }
                        events.extend(start_tool(&mut decoder, &address, tool)?);
                    }
                    ContentBlock::RedactedThinking
                    | ContentBlock::ToolResult(_)
                    | ContentBlock::Image
                    | ContentBlock::Other { .. } => {}
                }
            }
        }
        if !events.is_empty() {
            self.publish_started_steering().await?;
        }
        for event in events {
            self.emit(event).await?;
        }
        if let Some(checklist) = checklist {
            self.emit(AdapterActivity::Turn {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                event: TurnMetadataEvent::ChecklistUpdated(checklist),
            })
            .await?;
        }
        Ok(())
    }

    async fn record_assistant_error(&self, error: &str) {
        let _ = self
            .notice(&format!("Claude Code reported an API error: {error}"))
            .await;
    }

    async fn user(&self, frame: UserFrame) -> Result<(), ProviderError> {
        let received_at = std::time::Instant::now();
        let blocks = match frame.message.content {
            UserContent::Text(text) => {
                if !text.starts_with("<local-command") {
                    let mut operation = self.operation.lock().await;
                    if let Some(operation) = operation.as_mut() {
                        if operation.compaction.state == CompactionState::Running {
                            // The first message in the new context is the CLI's compaction summary.
                            operation.compaction.result.summary_content = Some(text);
                        }
                        return Ok(());
                    }
                    drop(operation);
                    self.native_compaction_summary(text).await?;
                }
                return Ok(());
            }
            UserContent::Blocks(blocks) => blocks,
        };
        let Some((address, turn_progress)) = self.active.read().await.as_ref().map(|active| {
            (
                active.address.clone(),
                if active.interrupting {
                    TurnProgress::Interrupting
                } else {
                    TurnProgress::Running
                },
            )
        }) else {
            return Ok(());
        };
        let mut events = Vec::new();
        let mut workspace_changed = false;
        let mut tool_called = false;
        {
            let mut decoder = self.decoder.lock().await;
            for block in blocks {
                let ContentBlock::ToolResult(result) = block else {
                    continue;
                };
                if let Some(uuid) = &frame.uuid {
                    decoder.checkpoint = Some(uuid.clone());
                }
                let (completion_events, changed) = finish_tool(
                    &mut decoder,
                    &address,
                    turn_progress,
                    result,
                    frame.tool_use_result.as_ref(),
                );
                tool_called |= !completion_events.is_empty();
                workspace_changed |= changed;
                events.extend(completion_events);
            }
            if decoder.tools.values().all(|tool| tool.finished)
                && let Some(started_at) = decoder.native_wait_started.take()
            {
                decoder.native_tool_waits.push((started_at, received_at));
            }
        }
        if tool_called || workspace_changed {
            let mut output = self.output.lock().await;
            output.evidence.tool_called |= tool_called;
            output.evidence.workspace_changed |= workspace_changed;
        }
        for event in events {
            self.emit(event).await?;
        }
        Ok(())
    }

    async fn system(&self, system: SystemFrame) -> Result<(), ProviderError> {
        match system {
            SystemFrame::Init(_) => Ok(()),
            SystemFrame::Status(status) => {
                let mut operation = self.operation.lock().await;
                let Some(operation) = operation.as_mut() else {
                    drop(operation);
                    return self.native_compaction_status(status).await;
                };
                let update = apply_compaction_status(&mut operation.compaction, &status);
                if update {
                    let event = AdapterActivity::Thread {
                        thread_id: operation.sink.scope().thread_id().clone(),
                        event: ThreadEvent::compaction_updated(operation.compaction.clone()),
                    };
                    operation.sink.activity_writer().send_wait(event).await?;
                }
                Ok(())
            }
            SystemFrame::CompactBoundary(boundary) => {
                let mut operation = self.operation.lock().await;
                let Some(operation) = operation.as_mut() else {
                    drop(operation);
                    return self.native_compaction_boundary(boundary).await;
                };
                let metadata = &boundary.compact_metadata;
                apply_compact_metadata(&mut operation.compaction, metadata);
                let result = &mut operation.compaction.result;
                result.context_tokens_before = metadata.pre_tokens;
                result.context_tokens_after = metadata.post_tokens;
                Ok(())
            }
            SystemFrame::TaskStarted(task) if task.is_backgrounded == Some(true) => {
                self.notice("Claude Code started a background task, which Forge does not track")
                    .await
            }
            SystemFrame::ApiRetry(retry) => {
                let attempt = match (retry.attempt, retry.max_retries) {
                    (Some(attempt), Some(maximum)) => format!(" (attempt {attempt} of {maximum})"),
                    _ => String::new(),
                };
                let text = format!(
                    "Claude Code is retrying an API request{attempt}: {}",
                    retry.error.as_deref().unwrap_or("unknown error")
                );
                // Retries repeat with new attempt numbers; report each one.
                self.reported_notices.lock().await.remove(&text);
                self.notice(&text).await
            }
            SystemFrame::Informational(info) => {
                if matches!(info.level.as_deref(), Some("warning" | "notice")) {
                    self.notice(&info.content).await
                } else {
                    Ok(())
                }
            }
            SystemFrame::Notification(notification) => self.notice(&notification.text).await,
            SystemFrame::Unknown { subtype, .. } => {
                self.unsupported(&format!("system/{subtype}")).await
            }
            SystemFrame::TaskStarted(_)
            | SystemFrame::TaskNotification(_)
            | SystemFrame::ThinkingTokens
            | SystemFrame::SessionStateChanged { .. }
            | SystemFrame::Recognized { .. } => Ok(()),
        }
    }

    async fn result(&self, result: ResultFrame) -> Result<(), ProviderError> {
        if let Some(operation) = self.operation.lock().await.as_mut()
            && result.local_command.as_deref() == Some("compact")
        {
            if operation.compaction.state == CompactionState::Running {
                operation.compaction.state = if result.is_error {
                    CompactionState::Failed
                } else {
                    CompactionState::Completed
                };
                operation.compaction.completed_at_ms = Some(now_ms());
            }
            // The command's output is the CLI's answer to the user, such as "Not enough
            // messages to compact.", and explains a failure whose status carried no words.
            if operation.compaction.state == CompactionState::Failed
                && operation.compaction.result.provider_explanation.is_none()
            {
                operation.compaction.result.provider_explanation = result
                    .result
                    .as_deref()
                    .into_iter()
                    .chain(result.errors.iter().map(String::as_str))
                    .find_map(compaction_explanation);
            }
            if let Some(ended) = operation.ended.take() {
                let _ = ended.send(CompactionEnd {
                    compaction: Some(operation.compaction.clone()),
                });
            }
            return Ok(());
        }
        let active = self
            .active
            .read()
            .await
            .as_ref()
            .map(|active| (active.address.clone(), active.interrupting));
        let Some((address, interrupting)) = active else {
            if result.unsolicited() {
                return Err(ProviderError::Observation(
                    lifecycle::ObservationFailure::LifecycleUnavailable,
                ));
            }
            return Ok(());
        };
        let streamed_usage = std::mem::take(&mut self.decoder.lock().await.message_usage);
        // A turn the CLI did not finish successfully may have cut off its last message, whether
        // the adapter interrupted it or the CLI ended it for a reason the adapter does not know.
        let interrupted = result.interrupted();
        let unfinished = interrupted || interrupting || result.subtype != "success";
        // A message cut off before its final output count leaves the turn's output unknown
        // rather than understated. An aborted result that carries usage sums the same start
        // counts, so the rule applies to its output as well; its input figures stand. Without
        // any retained message nothing shows that the result's output count is final.
        let output_known =
            !streamed_usage.is_empty() && streamed_usage.iter().all(|message| message.output_final);
        let branch = match &result.usage {
            Some(usage) if !usage.is_empty() => "result",
            _ if unfinished => "streamed",
            _ => "none",
        };
        // Record what decided the reported output, since the stream frames themselves are not
        // retained anywhere.
        let message_finals = streamed_usage
            .iter()
            .map(|message| {
                if message.output_final {
                    "final"
                } else {
                    "provisional"
                }
            })
            .collect::<Vec<_>>()
            .join(",");
        tracing::info!(target: "forge::provider", event_name = "provider.usage.settled",
            provider = "claude", subtype = result.subtype.as_str(),
            terminal_reason = result.terminal_reason.as_deref().unwrap_or(""),
            unfinished, output_known, branch, message_finals = message_finals.as_str());
        let usage = match result.usage {
            Some(mut usage) if !usage.is_empty() => {
                if unfinished && !output_known {
                    usage.output_tokens = None;
                }
                Some(usage)
            }
            // An aborted result that counts nothing leaves the messages' own reports to supply
            // the figures, or none when no message reported any.
            _ if unfinished => streamed_usage
                .into_iter()
                .map(|message| message.usage)
                .reduce(|mut total, usage| {
                    total.accumulate(&usage);
                    total
                })
                .map(|mut total| {
                    if !output_known {
                        total.output_tokens = None;
                    }
                    total
                }),
            usage => usage,
        };
        if let Some(usage) = usage {
            self.decoder
                .lock()
                .await
                .usage_durations
                .push(result.duration_ms);
            let report = TurnUsageReport::accounting(
                identity::UsageReportId::new(result.uuid.clone())
                    .map_err(|_| provider_failure(ProviderFailureKind::Protocol))?,
                now_ms(),
                Some(usage::TokenUsage {
                    input: usage.total_input(),
                    cached_input: usage.cache_read_input_tokens,
                    reasoning: None,
                    output: usage.output_tokens,
                }),
                result.duration_ms,
            )
            .map_err(|_| provider_failure(ProviderFailureKind::Protocol))?;
            self.emit(AdapterActivity::Turn {
                thread_id: address.thread_id,
                turn_id: address.turn_id,
                event: TurnMetadataEvent::Usage(report),
            })
            .await?;
        }
        let outcome = result_outcome(&result);
        let failure_message = if matches!(outcome, turn::TurnOutcome::Failed { .. }) {
            result.failure_message()
        } else {
            None
        };
        let (checkpoint, unanswered, duration_ms) = {
            let mut decoder = self.decoder.lock().await;
            decoder.last_result = Some(result);
            decoder.current_api_message = None;
            (
                decoder.checkpoint.clone(),
                decoder.unanswered_input,
                decoder.usage_duration_ms(),
            )
        };
        // Decide under the turn lock so concurrently written steering either joins this decision
        // or is rejected. Steering the CLI has not started yet starts the next CLI turn, which
        // continues this Forge turn. An interrupt discards queued input, so it always ends the turn.
        let mut active = self.active.write().await;
        let Some(active) = active.as_mut() else {
            return Ok(());
        };
        active.native_turn_running = false;
        if !active.interrupting && self.awaits_native_start(active) {
            return Ok(());
        }
        let (outcome, failure_message) = if active.interrupting || interrupted {
            (turn::TurnOutcome::Interrupted, None)
        } else {
            (outcome, failure_message)
        };
        self.end_turn(Ok(TurnEnd {
            outcome,
            failure_message,
            completed_at_ms: now_ms(),
            duration_ms,
            checkpoint,
            commands: active.commands.clone(),
            unanswered,
        }));
        Ok(())
    }

    // ----- Inbound control requests ------------------------------------------------------

    async fn handle_control(
        &self,
        request: InboundControlRequest,
        cancelled: CancellationToken,
    ) -> Result<Value, String> {
        match request.request {
            InboundControl::CanUseTool(permission) => {
                let tool_use_id = permission.tool_use_id.clone();
                let decision = self
                    .authorize(*permission, cancelled)
                    .await
                    .unwrap_or_else(|| PermissionDecision::Deny {
                        message: "Forge could not resolve this permission request".into(),
                        interrupt: true,
                        tool_use_id,
                    });
                Ok(decision.into())
            }
            InboundControl::McpMessage {
                server_name,
                message,
            } if server_name == HOST_TOOL_SERVER => Ok(self.host_tool(message).await),
            InboundControl::McpMessage { server_name, .. } => Err(format!(
                "Forge serves no SDK MCP server named {server_name}"
            )),
            InboundControl::HookCallback { callback_id, input } => {
                let _callback = self.callback_work.read().await;
                if callback_id == "forge-instructions"
                    && input.get("hook_event_name").and_then(Value::as_str)
                        == Some("InstructionsLoaded")
                    && let Some(path) = input.get("file_path").and_then(Value::as_str)
                    && let Some(prompt_id) = input.get("prompt_id").and_then(Value::as_str)
                {
                    let authority = self
                        .active
                        .read()
                        .await
                        .as_ref()
                        .filter(|active| {
                            !active.revocation.is_cancelled()
                                && active.commands.iter().any(|command| command == prompt_id)
                        })
                        .map(|active| (active.address.clone(), active.sink.activity_writer()));
                    if let Some((address, writer)) = authority {
                        self.observe_native_start(now_ms())
                            .await
                            .map_err(|error| error.to_string())?;
                        let workspace = self.instruction_workspace.read().await.clone();
                        let read = self
                            .instructions
                            .lock()
                            .await
                            .read(&address, path, &workspace);
                        if let Some(read) = read {
                            writer
                                .send_wait(read)
                                .await
                                .map_err(|error| error.to_string())?;
                        }
                    }
                }
                Ok(json!({"continue": true}))
            }
            InboundControl::Other { subtype } => {
                Err(format!("Unsupported control request subtype: {subtype}"))
            }
        }
    }

    /// Resolve one `can_use_tool` request through Harness permission policy.
    async fn authorize(
        &self,
        permission: CanUseTool,
        cancelled: CancellationToken,
    ) -> Option<PermissionDecision> {
        let tool_use_id = permission.tool_use_id.clone();
        let cancel = || PermissionDecision::Deny {
            message: "The permission request was cancelled".into(),
            interrupt: true,
            tool_use_id: tool_use_id.clone(),
        };
        if !self.is_admitting() {
            return Some(cancel());
        }
        let (address, permissions, generation, revocation) = {
            let active = self.active.read().await;
            let active = active.as_ref()?;
            (
                active.address.clone(),
                active.permissions.as_ref()?.clone(),
                active.generation.clone(),
                active.revocation.clone(),
            )
        };
        let _callback = self.callback_work.read().await;
        let authorizing = async {
            self.observe_native_start(now_ms()).await.ok()?;
            permissions.before_tool(&address.scope).await.ok()?;
            // The decoder admits each `tool_use` block before Claude asks to run it.
            let subject = self
                .decoder
                .lock()
                .await
                .tools
                .get(&tool_use_id)
                .map_or(PermissionSubject::Unattached, |tool| {
                    PermissionSubject::Tool(tool.item_id.clone())
                });
            let request = PermissionRequest {
                id: uuid::Uuid::new_v4().to_string(),
                provider: ProviderId::new("claude").ok()?,
                subject,
                reason: permission.decision_reason.or(permission.description),
                target_list: tool_targets::permission_targets(
                    &permission.tool_name,
                    &permission.input,
                    permission.blocked_path.as_deref(),
                ),
            };
            let response = permissions.authorize(&address.scope, request).await;
            let current = self.active.read().await.as_ref().is_some_and(|current| {
                Arc::ptr_eq(&current.generation, &generation) && !current.revocation.is_cancelled()
            });
            if !current || !self.is_admitting() {
                return Some(cancel());
            }
            Some(match response {
                PermissionResponse::Allow => {
                    self.tool_execution_started(&address, &tool_use_id)
                        .await
                        .ok()?;
                    PermissionDecision::Allow {
                        updated_input: permission.input,
                        tool_use_id: tool_use_id.clone(),
                    }
                }
                PermissionResponse::Deny { reason } => {
                    let message =
                        reason.unwrap_or_else(|| "Forge denied this tool call".to_owned());
                    if let Some(tool) = self.decoder.lock().await.tools.get_mut(&tool_use_id) {
                        tool.denied = Some(message.clone());
                    }
                    PermissionDecision::Deny {
                        message,
                        interrupt: false,
                        tool_use_id: tool_use_id.clone(),
                    }
                }
                PermissionResponse::Cancelled => cancel(),
            })
        };
        tokio::select! {
            biased;
            _ = self.admission_revocation.cancelled() => Some(cancel()),
            _ = revocation.cancelled() => Some(cancel()),
            _ = cancelled.cancelled() => Some(cancel()),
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
    async fn host_tool(&self, message: Value) -> Value {
        let tools = self
            .host_tools
            .lock_unpoisoned()
            .clone();
        match super::host_tools::handle(&message, &tools) {
            super::host_tools::HostToolMessage::Immediate(response) => response,
            super::host_tools::HostToolMessage::Call {
                id,
                name,
                arguments,
                tool_use_id,
            } => {
                let outcome = self
                    .call_host_tool(&tools, name, arguments, tool_use_id)
                    .await;
                super::host_tools::call_result(id, outcome)
            }
        }
    }

    async fn call_host_tool(
        &self,
        tools: &[control::ControlToolDefinition],
        name: String,
        arguments: Value,
        tool_use_id: Option<String>,
    ) -> Result<String, String> {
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
        let item_id = match tool_use_id.as_deref() {
            Some(id) => self
                .decoder
                .lock()
                .await
                .tools
                .get(id)
                .map(|tool| tool.item_id.clone()),
            None => None,
        };
        let id = control::ToolCallId::new(
            tool_use_id.unwrap_or_else(|| uuid::Uuid::new_v4().to_string()),
        )
        .map_err(|error| error.to_string())?;
        let call = control::ToolCall {
            id,
            item_id,
            name,
            arguments: arguments.into(),
        };
        tokio::select! {
            biased;
            _ = revocation.cancelled() => Err("The Forge turn ended".to_owned()),
            outcome = provider_tools.call_reply(&scope, call) => {
                host_tool_result(outcome)
            }
        }
    }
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

#[async_trait]
impl FrameHandler for ClaudeSessionState {
    async fn frame(&self, frame: StdoutFrame) {
        if let Err(error) = self.handle_frame(frame).await {
            let observation = match &error {
                ProviderError::Observation(failure) => failure.clone(),
                _ => lifecycle::ObservationFailure::Protocol,
            };
            if let Some(sink) = self.publication_sink().await {
                sink.fail(events::EventDeliveryError::Observation(observation));
            }
            self.invalidate_binding(provider_failure(ProviderFailureKind::Protocol))
                .await;
        }
    }

    async fn control(
        &self,
        request: InboundControlRequest,
        cancelled: CancellationToken,
    ) -> Result<Value, String> {
        self.handle_control(request, cancelled).await
    }

    async fn closed(&self, failure: Option<TransportFailure>) {
        self.commands
            .lock_unpoisoned()
            .clear();
        let kind = match failure {
            Some(TransportFailure::Decode(_)) => ProviderFailureKind::Protocol,
            _ => ProviderFailureKind::Transport,
        };
        let cause = ProviderError::from(
            ProviderFailure::new(ProviderOperation::TurnStart, kind)
                .at_phase(ProviderPhase::Observation, FailureDisposition::Invalidated),
        );
        self.invalidate_binding(cause).await;
    }
}

// ----- Decoder helpers ---------------------------------------------------------------------

/// Append streamed text to its block's item, creating the item at its first nonempty delta.
fn append_text(
    decoder: &mut TurnDecoder,
    address: &TurnAddress,
    message_id: &str,
    index: u64,
    reasoning: bool,
    text: String,
) -> Result<Vec<AdapterActivity>, ProviderError> {
    if text.is_empty() {
        return Ok(Vec::new());
    }
    if let Some(message) = decoder
        .messages
        .iter_mut()
        .find(|message| message.api_message_id == message_id && message.block_index == index)
    {
        message.text.push_str(&text);
        return Ok(vec![item(
            address,
            &message.item_id,
            ItemEvent::Message {
                event: MessageItemEvent::Delta(text),
            },
        )]);
    }
    let item_id = ItemId::new(uuid::Uuid::new_v4().to_string())
        .map_err(|_| provider_failure(ProviderFailureKind::Protocol))?;
    decoder.messages.push(MessageItem {
        item_id: item_id.clone(),
        api_message_id: message_id.to_owned(),
        block_index: index,
        reasoning,
        text: text.clone(),
        role: None,
    });
    let start = if reasoning {
        ItemStart::Reasoning(ReasoningStart {
            text,
            kind: ReasoningKind::Summary,
        })
    } else {
        ItemStart::AgentMessage(AgentMessageStart {
            text: text.into(),
            classification: MessageClassification::Unclassified,
        })
    };
    Ok(vec![item(address, &item_id, ItemEvent::Started(start))])
}

/// Apply one frame's usage report to its API message, keeping messages in arrival order.
fn record_message_usage(
    decoder: &mut TurnDecoder,
    message_id: &str,
    usage: &Usage,
    count: OutputCount,
) {
    let output_final = count == OutputCount::Final;
    match decoder
        .message_usage
        .iter_mut()
        .find(|message| message.message_id == message_id)
    {
        // A provisional report never replaces the final count of the same message.
        Some(retained) if retained.output_final && !output_final => {}
        Some(retained) => {
            retained.usage.update(usage);
            retained.output_final |= output_final;
        }
        None => decoder.message_usage.push(MessageUsage {
            message_id: message_id.to_owned(),
            usage: *usage,
            output_final,
        }),
    }
}

/// Reconcile streamed text with the authoritative text from the `assistant` frame.
fn complete_text(
    decoder: &mut TurnDecoder,
    address: &TurnAddress,
    message_id: &str,
    index: u64,
    reasoning: bool,
    complete: String,
) -> Result<Vec<AdapterActivity>, ProviderError> {
    let existing = decoder
        .messages
        .iter_mut()
        .find(|message| message.api_message_id == message_id && message.block_index == index);
    match existing {
        Some(message) => {
            if complete.len() > message.text.len() && complete.starts_with(&message.text) {
                let suffix = complete[message.text.len()..].to_owned();
                message.text = complete;
                Ok(vec![item(
                    address,
                    &message.item_id,
                    ItemEvent::Message {
                        event: MessageItemEvent::Delta(suffix),
                    },
                )])
            } else {
                // A lost or reordered delta cannot corrupt the completed item.
                message.text = complete;
                Ok(Vec::new())
            }
        }
        None => append_text(decoder, address, message_id, index, reasoning, complete),
    }
}

/// Classify every unclassified prose item of the turn.
///
/// `Some(Commentary)` marks prose that preceded a tool call. `Some(Response)` runs when the turn
/// ends, completed or not: the last unclassified prose item is the answer and earlier ones are
/// commentary.
fn classify_pending(
    decoder: &mut TurnDecoder,
    address: &TurnAddress,
    role: Option<AgentMessageRole>,
) -> Vec<AdapterActivity> {
    let Some(role) = role else {
        return Vec::new();
    };
    let pending = decoder
        .messages
        .iter()
        .enumerate()
        .filter(|(_, message)| !message.reasoning && message.role.is_none())
        .map(|(position, _)| position)
        .collect::<Vec<_>>();
    let last = pending.last().copied();
    pending
        .into_iter()
        .map(|position| {
            let message = &mut decoder.messages[position];
            let assigned = if role == AgentMessageRole::Response && Some(position) != last {
                AgentMessageRole::Commentary
            } else {
                role
            };
            message.role = Some(assigned);
            item(
                address,
                &message.item_id,
                ItemEvent::Message {
                    event: MessageItemEvent::Classified(MessageClassification::Known(assigned)),
                },
            )
        })
        .collect()
}

/// Publish a tool item when its complete `tool_use` block arrives.
fn start_tool(
    decoder: &mut TurnDecoder,
    address: &TurnAddress,
    tool: ToolUseBlock,
) -> Result<Vec<AdapterActivity>, ProviderError> {
    if decoder.tools.contains_key(&tool.id) {
        return Ok(Vec::new());
    }
    let kind = tool_targets::tool_kind(&tool.name);
    let (title, semantics) = tool_targets::semantics(&tool.name, &tool.input);
    let descriptor = ToolDescriptor {
        name: tool_targets::display_name(&tool.name).to_owned(),
        title,
        semantics,
        arguments: InspectableArguments::new(tool.input),
    };
    let item_id = ItemId::new(uuid::Uuid::new_v4().to_string())
        .map_err(|_| provider_failure(ProviderFailureKind::Protocol))?;
    let start = match kind {
        ToolKind::Command => ItemStart::CommandExecution(descriptor.clone()),
        ToolKind::FileChange => ItemStart::FileChange(descriptor.clone()),
        ToolKind::ToolCall => ItemStart::ToolCall(descriptor.clone()),
    };
    decoder.tool_order.push(tool.id.clone());
    decoder.tools.insert(
        tool.id,
        ToolItem {
            item_id: item_id.clone(),
            kind,
            descriptor,
            started: false,
            finished: false,
            denied: None,
        },
    );
    Ok(vec![item(address, &item_id, ItemEvent::Started(start))])
}

/// Complete a tool item from its `tool_result`, returning whether it changed the workspace.
fn finish_tool(
    decoder: &mut TurnDecoder,
    address: &TurnAddress,
    turn_progress: TurnProgress,
    result: ToolResultBlock,
    tool_use_result: Option<&Value>,
) -> (Vec<AdapterActivity>, bool) {
    let Some(tool) = decoder.tools.get_mut(&result.tool_use_id) else {
        return (Vec::new(), false);
    };
    if tool.finished {
        return (Vec::new(), false);
    }
    tool.finished = true;
    let mut events = Vec::new();
    let failed = result.is_error == Some(true);
    let output = result.into_text();
    let output = if tool.kind == ToolKind::Command {
        without_cwd_reset(output)
    } else {
        output
    };
    let outcome = if let Some(reason) = tool.denied.clone() {
        ToolOutcome::Denied {
            reason: SanitizedMessage::new(reason).unwrap_or_else(|_| {
                SanitizedMessage::new("Tool execution was denied")
                    .expect("static denial is nonempty")
            }),
        }
    } else if failed && turn_progress == TurnProgress::Interrupting {
        // The CLI closes each running tool with an error result when the client interrupts the
        // turn. That result reports the interruption, not a failure of the tool.
        ToolOutcome::Interrupted
    } else if failed {
        ToolOutcome::Failed {
            diagnostic: tool::ToolDiagnostic {
                kind: ProviderFailureKind::Unknown,
                message: SanitizedMessage::new("Claude Code tool execution failed")
                    .expect("static diagnostic is nonempty"),
            },
        }
    } else {
        ToolOutcome::Succeeded
    };
    let executed = matches!(outcome, ToolOutcome::Succeeded | ToolOutcome::Failed { .. });
    if executed && !tool.started {
        tool.started = true;
        events.push(item(
            address,
            &tool.item_id,
            ItemEvent::Tool {
                event: ToolItemEvent::ExecutionStarted,
            },
        ));
    }
    let changes = if tool.kind == ToolKind::FileChange && !failed && tool.denied.is_none() {
        tool_use_result.map(file_changes).unwrap_or_default()
    } else {
        Default::default()
    };
    let changed = !changes.is_empty();
    if changed {
        events.push(item(
            address,
            &tool.item_id,
            ItemEvent::Tool {
                event: ToolItemEvent::Changes(changes.clone()),
            },
        ));
    }
    events.push(item(
        address,
        &tool.item_id,
        ItemEvent::Completed(tool_completion(
            tool.kind,
            ToolCompletion {
                outcome,
                descriptor: Some(tool.descriptor.clone()),
                output: (!output.is_empty()).then_some(output),
                changes,
            },
        )),
    ));
    (events, changed)
}

/// Remove the footer the CLI appends after a shell command changes directory.
///
/// Claude Code restores its working directory after every shell call and reports that in the
/// command's stderr. The line describes the CLI's own bookkeeping, not command output.
fn without_cwd_reset(mut output: String) -> String {
    match output.rsplit_once('\n') {
        Some((body, footer)) if footer.starts_with("Shell cwd was reset to ") => {
            output.truncate(body.len());
        }
        None if output.starts_with("Shell cwd was reset to ") => output.clear(),
        _ => {}
    }
    output
}

/// Convert a `Write` or `Edit` result into a unified diff.
fn file_changes(result: &Value) -> ProviderChangeSet {
    let Some(path) = result["filePath"].as_str().filter(|path| !path.is_empty()) else {
        return ProviderChangeSet::default();
    };
    let before = result["originalFile"].as_str();
    let after = if let Some(content) = result["content"].as_str() {
        content.to_owned()
    } else if let (Some(original), Some(old), Some(new)) = (
        before,
        result["oldString"].as_str(),
        result["newString"].as_str(),
    ) {
        if result["replaceAll"].as_bool() == Some(true) {
            original.replace(old, new)
        } else {
            original.replacen(old, new, 1)
        }
    } else {
        return ProviderChangeSet::default();
    };
    let kind = if before.is_none() {
        ProviderChangeKind::Add
    } else {
        ProviderChangeKind::Update
    };
    let deadline = std::time::Instant::now() + std::time::Duration::from_millis(250);
    let diff = similar::TextDiff::configure()
        .deadline(deadline)
        .diff_lines(before.unwrap_or_default(), &after)
        .unified_diff()
        .context_radius(3)
        .header(if before.is_none() { "/dev/null" } else { path }, path)
        .to_string();
    ProviderChangeSet::from(vec![ProviderFileChange {
        path: path.into(),
        move_path: None,
        kind,
        diff,
    }])
}

/// Publish a `TodoWrite` call as the turn's checklist.
fn todo_checklist(input: &Value, address: &TurnAddress) -> Option<ProviderChecklistUpdate> {
    let todos = input["todos"].as_array()?;
    let entry_list = todos
        .iter()
        .enumerate()
        .map(|(provider_ordinal, todo)| {
            let status = match todo["status"].as_str() {
                Some("in_progress") => ChecklistStatus::InProgress,
                Some("completed") => ChecklistStatus::Completed,
                _ => ChecklistStatus::Pending,
            };
            ProviderChecklistEntry {
                provider_id: None,
                content: todo["content"].as_str().unwrap_or_default().to_owned(),
                priority: None,
                status,
                provider_ordinal,
            }
        })
        .collect::<Vec<_>>();
    Some(ProviderChecklistUpdate {
        scope_id: format!("claude:todo:{}", address.turn_id),
        name: None,
        complete: entry_list
            .iter()
            .all(|entry| entry.status == ChecklistStatus::Completed),
        replace_entries: true,
        entry_list,
    })
}

/// Apply a compaction `status` frame to a record, reporting whether the record changed.
fn apply_compaction_status(compaction: &mut Compaction, status: &StatusFrame) -> bool {
    match (status.status.as_deref(), status.compact_result.as_deref()) {
        (Some("compacting"), _) => true,
        (_, Some("success")) => {
            compaction.state = CompactionState::Completed;
            compaction.completed_at_ms = Some(now_ms());
            true
        }
        (_, Some(_)) => {
            compaction.state = CompactionState::Failed;
            compaction.completed_at_ms = Some(now_ms());
            compaction.result.error = Some(
                ProviderFailure::new(
                    ProviderOperation::ThreadCompact,
                    ProviderFailureKind::Unknown,
                )
                .at_phase(ProviderPhase::Observation, FailureDisposition::Unchanged),
            );
            compaction.result.provider_explanation = status
                .compact_error
                .as_deref()
                .and_then(compaction_explanation);
            true
        }
        _ => false,
    }
}

/// Record a `compact_boundary`'s token accounting and trigger on a compaction.
fn apply_compact_metadata(compaction: &mut Compaction, metadata: &CompactMetadata) {
    let result = &mut compaction.result;
    result.pre_compaction_tokens = metadata.pre_tokens;
    result.post_compaction_tokens = metadata.post_tokens;
    result.tokens_removed = metadata
        .pre_tokens
        .zip(metadata.post_tokens)
        .and_then(|(before, after)| before.checked_sub(after));
    compaction.manual = metadata.trigger.as_deref() != Some("auto");
}

/// Keep the CLI's words about a compaction as display text.
///
/// The transcript stores a local command's output inside `<local-command-stdout>` tags; only the
/// text between them is the CLI's answer.
fn compaction_explanation(text: &str) -> Option<forge_provider_api::SanitizedMessage> {
    let text = text.trim();
    let text = text
        .strip_prefix("<local-command-stdout>")
        .and_then(|inner| inner.strip_suffix("</local-command-stdout>"))
        .unwrap_or(text);
    forge_provider_api::SanitizedMessage::new(text.trim()).ok()
}

/// Map a CLI result to the Forge turn outcome.
fn result_outcome(result: &ResultFrame) -> turn::TurnOutcome {
    use turn::{RetryDecision, TurnCompletionReason, TurnOutcome};
    let failed = |kind: ProviderFailureKind, retry: RetryDecision| TurnOutcome::Failed {
        error: ProviderFailure::new(ProviderOperation::TurnStart, kind)
            .at_phase(ProviderPhase::Observation, FailureDisposition::Unchanged),
        retry,
    };
    match result.subtype.as_str() {
        "success" if result.is_error => match result.api_error_status {
            Some(401 | 403) => failed(
                ProviderFailureKind::Authentication,
                RetryDecision::NotAllowed,
            ),
            Some(429) => failed(
                ProviderFailureKind::RateLimited,
                RetryDecision::Allowed { retry_after: None },
            ),
            Some(400 | 404) => failed(ProviderFailureKind::Rejected, RetryDecision::NotAllowed),
            Some(_) => failed(
                ProviderFailureKind::Runtime,
                RetryDecision::Allowed { retry_after: None },
            ),
            None => failed(ProviderFailureKind::Unknown, RetryDecision::NotAllowed),
        },
        "success" => TurnOutcome::Completed {
            stop_reason: match result.stop_reason.as_deref() {
                Some("max_tokens" | "model_context_window_exceeded") => {
                    TurnCompletionReason::TokenLimit
                }
                Some("refusal") => TurnCompletionReason::Refusal,
                _ if result.terminal_reason.as_deref() == Some("prompt_too_long") => {
                    TurnCompletionReason::TokenLimit
                }
                _ => TurnCompletionReason::Normal,
            },
        },
        "error_max_turns" | "error_max_budget_usd" => TurnOutcome::Completed {
            stop_reason: TurnCompletionReason::RequestLimit,
        },
        _ => failed(
            match result.terminal_reason.as_deref() {
                Some("prompt_too_long" | "blocking_limit") => ProviderFailureKind::ContextLimit,
                _ => ProviderFailureKind::Runtime,
            },
            RetryDecision::NotAllowed,
        ),
    }
}

fn tool_completion(kind: ToolKind, completion: ToolCompletion) -> ItemCompletion {
    match kind {
        ToolKind::Command => ItemCompletion::CommandExecution(completion),
        ToolKind::FileChange => ItemCompletion::FileChange(completion),
        ToolKind::ToolCall => ItemCompletion::ToolCall(completion),
    }
}

fn item(address: &TurnAddress, item_id: &ItemId, event: ItemEvent) -> AdapterActivity {
    AdapterActivity::Item {
        thread_id: address.thread_id.clone(),
        turn_id: address.turn_id.clone(),
        item_id: item_id.clone(),
        event,
    }
}

#[cfg(test)]
mod tests {
    use super::{
        AdapterActivity, ItemEvent, MessageItemEvent, TurnAddress, TurnDecoder, append_text,
        complete_text, host_tool_result, without_cwd_reset,
    };

    #[test]
    fn streamed_message_moves_deltas_and_keeps_authoritative_completion() {
        let thread_id = forge_provider_api::testing::root_thread("claude-output");
        let address = TurnAddress {
            scope: forge_provider_api::InvocationScope::new(thread_id.clone(), "exchange"),
            thread_id,
            turn_id: forge_provider_api::TurnId::new("turn").unwrap(),
        };
        let mut decoder = TurnDecoder::default();
        append_text(&mut decoder, &address, "message", 0, false, "é".into()).unwrap();

        let delta = String::from("lan");
        let source = delta.as_ptr();
        let events = append_text(&mut decoder, &address, "message", 0, false, delta).unwrap();
        assert!(matches!(
            events.as_slice(),
            [AdapterActivity::Item {
                event: ItemEvent::Message { event: MessageItemEvent::Delta(text) },
                ..
            }] if text == "lan" && text.as_ptr() == source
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
