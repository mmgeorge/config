use super::source_sequence::{SourceHandle, SourcePosition};
use super::*;

use forge_plan::PlanElicitation;
use forge_thread_identity::ScopeOwner;
use serde::{Deserialize, Serialize};

struct TurnSettlement {
    index: usize,
    streaming: Vec<String>,
    previous: crate::turn::TurnFinishUndo,
}

struct ExchangeSettlementUndo {
    phase: super::ExchangePhase,
    clock: super::ExchangeClock,
    waiting: bool,
    retry: Option<crate::ProviderRetry>,
    activity: super::metrics::ActivityBeforeSettlement,
}

enum ExchangeFinishUndo {
    AlreadyFinished(Option<crate::ProviderRetry>),
    Staged(Box<StagedExchangeFinish>),
}

struct StagedExchangeFinish {
    previous: ExchangeSettlementUndo,
    entry: super::content::MessageEntrySettlement,
    turns: Vec<TurnSettlement>,
    tools: super::content::ToolSettlement,
    collection: Option<ExchangeCollection>,
    input: Vec<(SourcePosition, InputConsumption)>,
}

impl ExchangeFinishUndo {
    fn receipt<'a>(&'a self, exchange: &'a Exchange) -> Option<CheckpointSettlement<'a>> {
        let Self::Staged(undo) = self else {
            return None;
        };
        if !undo.turns.is_empty()
            || !undo.tools.is_empty()
            || !matches!(
                undo.previous.phase,
                super::ExchangePhase::Running | super::ExchangePhase::Finalizing(_)
            )
        {
            return None;
        }
        exchange.checkpoint_settlement(&undo.previous, undo.collection, &undo.input)
    }

    fn restore(self, exchange: &mut Exchange) {
        let undo = match self {
            Self::AlreadyFinished(retry) => {
                exchange.provider_retry = retry;
                return;
            }
            Self::Staged(undo) => undo,
        };
        exchange.collection = undo.collection;
        exchange.restore_exchange_settlement(undo.previous);
        for (index, consumption) in undo.input {
            let ExchangeNode::ExchangeInput { prompt } = &mut exchange.node_list[index.handle]
            else {
                unreachable!("settlement retained the input's position");
            };
            prompt.consumption = consumption;
            exchange.content_index.awaiting_input.insert(index);
        }
        exchange.restore_tool_settlement(undo.tools);
        for turn in undo.turns.into_iter().rev() {
            exchange.turn[turn.index].restore_finish(turn.previous);
            for id in turn.streaming {
                exchange.refresh_message_entry(turn.index, &id);
            }
        }
        exchange.restore_message_entry_settlement(undo.entry);
    }
}

/// Borrow the exact turn and message edits staged for the Stop transaction.
pub struct StopSettlement<'exchange> {
    exchange: &'exchange Exchange,
    turns: &'exchange [TurnSettlement],
}

impl StopSettlement<'_> {
    /// Visit only the interrupted turns and their previously streaming message IDs.
    pub fn interrupted_turns(&self) -> impl Iterator<Item = (&crate::turn::Turn, &[String])> {
        self.turns.iter().map(|settlement| {
            (
                &self.exchange.turn[settlement.index],
                settlement.streaming.as_slice(),
            )
        })
    }
}

/// Carry the addressed wait and terminal-receipt predecessor across an approval commit.
pub struct ApprovalObservationEdit {
    pub clock: super::ExchangeClock,
    pub wait: WaitBlockerState,
    pub terminal_count: usize,
}

/// Describe the durable lifecycle rows settled before or with a checkpoint.
pub struct CheckpointSettlement<'a> {
    pub phase: &'a super::ExchangePhase,
    pub clock: super::ExchangeClock,
    pub collection: Option<ExchangeCollection>,
    pub waiting: bool,
    input: &'a [(SourcePosition, InputConsumption)],
    activity: &'a super::metrics::ActivityBeforeSettlement,
    retry: Option<&'a crate::ProviderRetry>,
}

/// Retain the committed cleanup's predecessor for one managed child projection.
pub struct ChildSettlementProjection {
    phase: ExchangePhase,
    pub clock: ExchangeClock,
    collection: Option<ExchangeCollection>,
    waiting: bool,
    retry: Option<crate::ProviderRetry>,
    activity: super::metrics::ActivityBeforeSettlement,
    input: Vec<(String, InputConsumption)>,
    file_count: usize,
    file_edit: Vec<HostFileChangeEdit>,
    finalization_error: Option<String>,
}

impl CheckpointSettlement<'_> {
    /// Visit each input whose consumption changed while its source identity stayed in place.
    pub fn settled_inputs<'exchange>(
        &'exchange self,
        exchange: &'exchange Exchange,
    ) -> impl Iterator<Item = (&'exchange str, &'exchange InputConsumption)> {
        self.input
            .iter()
            .map(move |(position, previous)| (exchange.node_list[position.handle].id(), previous))
    }

    pub fn child_projection(
        &self,
        exchange: &Exchange,
        file_count: usize,
        file_edit: Vec<HostFileChangeEdit>,
        finalization_error: Option<String>,
    ) -> ChildSettlementProjection {
        ChildSettlementProjection {
            phase: self.phase.clone(),
            clock: self.clock,
            collection: self.collection,
            waiting: self.waiting,
            retry: self.retry.cloned(),
            activity: (*self.activity).clone(),
            input: self
                .settled_inputs(exchange)
                .map(|(id, consumption)| (id.to_owned(), consumption.clone()))
                .collect(),
            file_count,
            file_edit,
            finalization_error,
        }
    }
}

/// Identify the one staged record changed by a committed host file effect.
#[derive(Clone, Copy)]
pub enum HostFileChangeEdit {
    Append { position: usize },
    Correlate { position: usize },
}

impl HostFileChangeEdit {
    /// Get the ordinal of the affected callback in its owning exchange.
    pub fn position(&self) -> usize {
        match self {
            Self::Append { position } | Self::Correlate { position } => *position,
        }
    }
}

#[derive(Debug)]
enum InputAppend {
    User,
    /// An answered or clarified question can remain attached to a completed exchange.
    QuestionFeedback,
    /// The provider acknowledged receipt under this invocation.
    Acknowledged(forge_provider_api::InvocationScope),
    /// The provider accepted the input as the prompt of this invocation.
    Dispatched(forge_provider_api::InvocationScope),
    /// The provider accepted the fallback prompt before the owner wrote its history row.
    RecoveredPrompt(forge_provider_api::InvocationScope),
}

/// A validated input and its placement in the exchange's current source order.
pub struct PreparedInput(PreparedInputRecord);

impl PreparedInput {
    /// Retain the same attachments used by the acknowledged native steer.
    pub fn retain_steering_attachments(
        &mut self,
        delivery: crate::input::AcceptedInputDelivery,
        attachments: &[crate::input::InputAttachment],
    ) {
        if matches!(delivery, crate::input::AcceptedInputDelivery::Steering)
            && let PreparedInputRecord::New { prompt, .. } = &mut self.0
        {
            prompt.steering_attachments = attachments.to_vec();
        }
    }
}

#[allow(
    clippy::large_enum_variant,
    reason = "new inputs move directly into source order"
)]
enum PreparedInputRecord {
    New {
        prompt: ExchangeInput,
        placement: InputPlacement,
    },
    Existing(SourceHandle),
}

/// Describe which presentation owners an accepted input can change.
pub enum ProjectedInput {
    Steering { awaiting_consumption: bool },
    CheckResult { layout_changed: bool },
}

struct InputPlacement {
    anchor: Option<SourceHandle>,
    before: Option<SourceHandle>,
}

/// The retained links on either side of an input insertion.
/// The lifecycle and steering facts that must still match before an addressed resume.
pub struct ExchangeResumePredecessor<'input> {
    pub clock: ExchangeClock,
    pub collection: Option<ExchangeCollection>,
    pub awaiting_input: bool,
    pub user_wait_resume: bool,
    pub approval: Option<forge_provider_api::approval::ApprovalMode>,
    pub input_id: Option<String>,
    pub steering: Vec<(&'input str, Option<forge_provider_api::SubmissionId>)>,
    pub submission: &'input forge_provider_api::SubmissionId,
}

impl<'input> ExchangeResumePredecessor<'input> {
    pub fn capture(
        exchange: &Exchange,
        steering: impl Iterator<Item = &'input str>,
        submission: &'input forge_provider_api::SubmissionId,
    ) -> Self {
        Self {
            clock: exchange.clock,
            collection: exchange.collection,
            awaiting_input: exchange.awaiting_input(),
            user_wait_resume: exchange.metrics.user_wait_resume,
            approval: exchange.approval_mode,
            input_id: exchange.input_message_id.clone(),
            steering: steering
                .map(|id| {
                    let previous = exchange
                        .input_node(id)
                        .and_then(|prompt| prompt.restarted_submission.clone());
                    (id, previous)
                })
                .collect(),
            submission,
        }
    }
}

#[derive(Clone, Copy)]
pub struct InputSourceGap<'exchange> {
    pub previous: Option<&'exchange str>,
    pub next: Option<&'exchange str>,
}

/// The native source link that an accepted input takes over.
#[derive(Clone, Copy)]
pub struct InputSourceAnchor<'exchange> {
    pub node: &'exchange ExchangeNode,
    pub adjacent: InputSourceGap<'exchange>,
}

/// Exact source edit for one acknowledgement of a journaled input.
#[derive(Clone, Copy)]
pub enum AcceptedInputSourceEdit<'exchange> {
    Insert(InputSourceGap<'exchange>),
    Replace {
        anchor: InputSourceAnchor<'exchange>,
        destination: Option<InputSourceGap<'exchange>>,
    },
}

/// Retains the committed acknowledgement links after the execution owner has applied them.
pub enum CommittedInputPlacement {
    Insert(CommittedInputGap),
    Replace {
        anchor: String,
        adjacent: CommittedInputGap,
        destination: Option<CommittedInputGap>,
    },
}

pub struct CommittedInputGap {
    previous: Option<String>,
    next: Option<String>,
}

impl AcceptedInputSourceEdit<'_> {
    pub fn committed(self) -> CommittedInputPlacement {
        match self {
            Self::Insert(gap) => CommittedInputPlacement::Insert(gap.into()),
            Self::Replace {
                anchor,
                destination,
            } => CommittedInputPlacement::Replace {
                anchor: anchor.node.id().to_owned(),
                adjacent: anchor.adjacent.into(),
                destination: destination.map(CommittedInputGap::from),
            },
        }
    }
}

impl From<InputSourceGap<'_>> for CommittedInputGap {
    fn from(gap: InputSourceGap<'_>) -> Self {
        Self {
            previous: gap.previous.map(str::to_owned),
            next: gap.next.map(str::to_owned),
        }
    }
}

impl CommittedInputGap {
    fn matches(&self, retained: InputSourceGap<'_>) -> bool {
        self.previous.as_deref() == retained.previous && self.next.as_deref() == retained.next
    }
}

impl CommittedInputPlacement {
    fn matches(&self, retained: AcceptedInputSourceEdit<'_>) -> bool {
        match (self, retained) {
            (Self::Insert(gap), AcceptedInputSourceEdit::Insert(retained)) => gap.matches(retained),
            (
                Self::Replace {
                    anchor,
                    adjacent,
                    destination,
                },
                AcceptedInputSourceEdit::Replace {
                    anchor: retained,
                    destination: retained_destination,
                },
            ) => {
                anchor == retained.node.id()
                    && adjacent.matches(retained.adjacent)
                    && match (destination, retained_destination) {
                        (None, None) => true,
                        (Some(gap), Some(retained)) => gap.matches(retained),
                        _ => false,
                    }
            }
            _ => false,
        }
    }
}

impl PreparedInput {
    /// Borrow the canonical input for its durable commit.
    pub fn prompt<'input>(&'input self, exchange: &'input Exchange) -> &'input ExchangeInput {
        match &self.0 {
            PreparedInputRecord::New { prompt, .. } => prompt,
            PreparedInputRecord::Existing(handle) => exchange.input_at(*handle),
        }
    }
}

/// What one recorded turn message is, as far as the transcript is concerned.
#[derive(Debug, PartialEq, Eq)]
pub(super) enum NativeInput {
    /// Model output, not input the provider echoed.
    NotInput,
    /// The echo of a Forge submission, whose own input node stands for it.
    Submission(forge_provider_api::SubmissionId),
    /// Input Harness wrote, which the transcript never shows.
    HarnessAuthored,
    /// Input from outside Forge, such as another client of the same thread, which keeps a row.
    Foreign,
    /// Native input whose text the provider has not reported yet.
    Unread,
}

#[derive(Debug)]
pub(super) struct AdmissionInputUndo {
    position: SourcePosition,
    rank: usize,
    consumption: InputConsumption,
    restarted_submission: Option<forge_provider_api::SubmissionId>,
    access_label: Option<String>,
}

impl AdmissionInputUndo {
    /// Restore an input moved or confirmed by a rejected native echo.
    pub(super) fn restore(self, record: &mut Exchange) {
        record.restore_admission_input(
            self.position,
            self.rank,
            self.consumption,
            self.restarted_submission,
            self.access_label,
        );
    }
}

#[derive(Debug, Clone)]
pub struct NativeTurnStart {
    pub address: forge_provider_api::TurnAddress,
    pub observation: forge_provider_api::turn::TurnStarted,
    pub previous_cancellation_requested: bool,
    pub previous_stop_unrecorded_provider_work: bool,
}

/// Validated turn completion and its accepted final usage edits.
#[derive(Debug)]
pub struct TerminalTurn {
    pub turn: crate::turn::TurnCompletion,
    model_activity: Option<super::metrics::timing::ModelActivity>,
    pub estimated_model_active_ms: u64,
    native_model_active_spans: Option<Vec<(std::time::Instant, std::time::Instant)>>,
    pub native_model_active_ms: Option<u64>,
    pub usage: super::UsageCompletion,
    pub tool_finishes: Vec<crate::turn::ToolTurnFinish>,
    pub tool_blockers: Vec<String>,
    pub elapsed_ms: u64,
    pub active_compaction: bool,
    pub compaction_policy: TerminalCompactionPolicy,
    pub compactions: Vec<TerminalCompaction>,
    observed_at_ms: i64,
    tool_instant: crate::turn::ToolInstant,
    clock: ExchangeClock,
    state: ExchangeState,
    turn_count: usize,
    source_node_count: usize,
    source_tail: Option<String>,
}

/// Define which compactions may remain active after the provider finishes its turn.
#[derive(Clone, Copy, Debug)]
pub enum TerminalCompactionPolicy {
    Preserve,
    UnconfirmThread { observed_at_ms: i64 },
}

/// Locate the source predecessor of a durable compaction edit.
#[derive(Debug)]
pub enum CompactionPredecessor {
    /// Replace an existing observation under its original owner.
    Existing(Box<forge_provider_api::Compaction>),
    /// Append after the source owner's accepted resident tail.
    Tail(Option<String>),
    /// Append the first late observation under a saved invocation.
    DetachedOpening,
}

/// Apply a terminal transition to one exact running compaction source row.
#[derive(Debug)]
pub struct TerminalCompaction {
    pub node_id: String,
    pub previous: forge_provider_api::Compaction,
    pub completed_at_ms: i64,
}

impl TerminalCompaction {
    /// Settle pending compaction with the turn and preserve whether it was interrupted.
    pub fn settle(
        &self,
        compaction: &mut forge_provider_api::Compaction,
        outcome: crate::turn::TurnOutcome,
    ) {
        use forge_provider_api::{
            FailureDisposition, ProviderFailure, ProviderFailureKind, ProviderOperation,
            ProviderPhase,
        };

        compaction.state = forge_provider_api::CompactionState::Unconfirmed;
        compaction.completed_at_ms = Some(self.completed_at_ms);
        if !compaction.manual && outcome == crate::turn::TurnOutcome::Interrupted {
            compaction.result.error.get_or_insert_with(|| {
                ProviderFailure::new(
                    ProviderOperation::ThreadCompact,
                    ProviderFailureKind::Cancelled,
                )
                .at_phase(ProviderPhase::Interruption, FailureDisposition::Uncertain)
            });
        }
    }
}

/// Identify all steering rows and source links changed by one native user item.
#[derive(Debug, Default)]
pub struct NativeInputHistoryEdit {
    pub restarted: Vec<String>,
    pub source: Option<NativeInputSourceEdit>,
}

/// Name the exact source neighbors replaced by native steering evidence.
#[derive(Debug)]
pub enum NativeInputSourceEdit {
    Append {
        id: String,
        predecessor: Option<String>,
    },
    MoveConsumed {
        id: String,
        before: Option<String>,
        after: Option<String>,
        tail: String,
    },
}

enum NativeInputProjection<'source> {
    MessageOnly,
    Append(&'source ExchangeNode),
    Move(SourceHandle),
}

/// The identity and kind of one accepted message mutation.
#[derive(Debug)]
pub enum MessageUpdate {
    Started(MessageAddress),
    Appended(std::sync::Arc<MessageAppend>),
    Classified(MessageAddress),
    Completed(MessageAddress),
}

#[derive(Debug)]
pub struct MessageAddress {
    pub(super) turn: forge_provider_api::TurnAddress,
    pub(super) item: forge_provider_api::ItemId,
    pub(super) durable_predecessor: Option<MessagePredecessor>,
}

/// Outstanding work captured at message admission or response classification.
#[derive(Default)]
pub struct ResponseDependencies {
    pub checks: Vec<String>,
    pub awaiting_child: bool,
}

impl MessageAddress {
    /// Create the original native address before admission determines its predecessor.
    pub fn new(turn: forge_provider_api::TurnAddress, item: forge_provider_api::ItemId) -> Self {
        Self {
            turn,
            item,
            durable_predecessor: None,
        }
    }

    /// Get the owning native turn including the invocation identity.
    pub(super) fn turn(&self) -> &forge_provider_api::TurnAddress {
        &self.turn
    }
}

/// Identify the resident predecessor before an accepted message lifecycle update.
#[derive(Clone, Copy, Debug)]
pub struct MessagePredecessor {
    pub bytes: usize,
    pub sequence: u64,
    pub state: crate::turn::MessageState,
}

impl MessageUpdate {
    /// Name one committed message admission under its original invocation and item.
    pub fn started(
        turn: forge_provider_api::TurnAddress,
        item: forge_provider_api::ItemId,
    ) -> Self {
        Self::Started(MessageAddress {
            turn,
            item,
            durable_predecessor: None,
        })
    }

    pub fn address(
        &self,
    ) -> (
        &forge_provider_api::TurnAddress,
        &forge_provider_api::ItemId,
    ) {
        match self {
            Self::Started(address) | Self::Classified(address) | Self::Completed(address) => {
                (&address.turn, &address.item)
            }
            Self::Appended(append) => (&append.turn, &append.item),
        }
    }

    pub fn append(&self) -> Option<&std::sync::Arc<MessageAppend>> {
        match self {
            Self::Appended(append) => Some(append),
            _ => None,
        }
    }

    /// Get the predecessor when the update leaves the stored turn and input ownership intact.
    pub fn durable_predecessor(&self) -> Option<MessagePredecessor> {
        match self {
            Self::Classified(address) | Self::Completed(address) => address.durable_predecessor,
            Self::Started(_) | Self::Appended(_) => None,
        }
    }
}

/// Carries an admitted output append under the tool's original turn.
#[derive(Debug)]
pub struct ToolOutputAppend {
    /// Native address for the presentation.
    pub call: crate::turn::ToolAddress,
    /// Local turn identity for the original owner.
    pub turn_id: String,
    /// Byte length before the append.
    pub offset: usize,
    /// New output bytes in original UTF-8.
    pub delta: String,
}

/// Identify the exact tool stream and prior bytes for an accepted replacement.
#[derive(Clone, Debug)]
pub struct ToolOutputReplacement {
    pub call: crate::turn::ToolAddress,
    pub preceding_bytes: usize,
    pub preceding_digest: String,
}

impl ToolOutputReplacement {
    /// Check the byte prefix named by this replacement.
    pub fn matches_prefix(&self, output: &crate::turn::ToolOutputText) -> bool {
        output.len() == self.preceding_bytes && output.digest() == self.preceding_digest
    }
}

#[derive(Debug)]
pub struct ToolLifecycleUpdate {
    pub call: crate::turn::ToolAddress,
    pub lifecycle: crate::turn::ToolLifecycle,
    /// Timestamp of the accepted provider observation.
    pub observed_at_ms: i64,
    pub elapsed_ms: u64,
}

/// Address one accepted metadata edit and the exact fields it replaced.
#[derive(Debug)]
pub struct ToolMetadataUpdate {
    pub call: crate::turn::ToolAddress,
    pub change: crate::turn::ToolMetadataChange,
    pub elapsed_ms: u64,
    pub previous_elapsed_ms: u64,
}

impl ToolLifecycleUpdate {
    pub fn updates_existing_tool(&self) -> bool {
        !matches!(self.lifecycle, crate::turn::ToolLifecycle::Admitted)
    }
}

/// One background tool update committed under its original durable address.
pub struct CommittedBackgroundTool {
    pub call: crate::turn::ToolAddress,
    pub tool: crate::turn::ToolCall,
    pub execution: crate::turn::ToolExecution,
    pub elapsed_ms: u64,
}

pub fn tool_event(event: &forge_provider_api::ItemEvent) -> bool {
    use forge_provider_api::{ItemCompletion, ItemEvent, ItemStart};

    match event {
        ItemEvent::Tool { .. }
        | ItemEvent::Started(
            ItemStart::CommandExecution(_) | ItemStart::FileChange(_) | ItemStart::ToolCall(_),
        )
        | ItemEvent::Completed(
            ItemCompletion::CommandExecution(_)
            | ItemCompletion::FileChange(_)
            | ItemCompletion::ToolCall(_),
        ) => true,
        ItemEvent::Message { .. }
        | ItemEvent::Started(
            ItemStart::UserMessage(_) | ItemStart::AgentMessage(_) | ItemStart::Reasoning(_),
        )
        | ItemEvent::Completed(
            ItemCompletion::UserMessage(_)
            | ItemCompletion::AgentMessage(_)
            | ItemCompletion::Reasoning(_),
        ) => false,
    }
}

/// Owns the mutable history of one exchange and its provider turns.
///
/// Borrow it for reads, move it across projection recovery, and publish changed records
/// during live work so earlier turns stay in place.
#[derive(Clone, Debug, Serialize)]
pub struct Exchange {
    #[serde(default)]
    pub opening: super::ExchangeOpening,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub input_message_id: Option<String>,
    #[serde(default)]
    /// Current provider retry, cleared when execution settles.
    pub provider_retry: Option<crate::ProviderRetry>,
    #[serde(default)]
    /// Retains one check baseline across queued work and automatic repair turns.
    pub check_owner: Option<String>,
    /// Durable failure that keeps cleanup retryable without replaying execution.
    #[serde(default)]
    pub finalization_error: Option<String>,
    /// Cleanup state retained until collection or exchange settlement.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub collection: Option<ExchangeCollection>,
    /// Whether a cancellation, including the one the host's shutdown sends, began collecting
    /// this exchange. Recovery reads it when the host ended before that collection settled, so
    /// an exchange the user stopped reopens cancelled rather than interrupted.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub cancellation_requested: bool,
    /// Stop may have cut off a provider turn before recording its checkpoint.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub stop_unrecorded_provider_work: bool,
    /// Persistent agent identity that owns this exchange.
    pub agent_id: String,
    pub id: String,
    pub session_id: String,
    pub ordinal: u64,
    pub prompt: String,
    /// Access captured when the opening prompt is admitted, before a native start is visible.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub opening_access_label: Option<String>,
    #[serde(default)]
    /// Approval selection captured when this exchange starts.
    pub approval_mode: Option<forge_provider_api::approval::ApprovalMode>,
    #[serde(flatten)]
    pub phase: super::ExchangePhase,
    pub checkpoint_before: Option<String>,
    pub checkpoint_after: Option<String>,
    pub attributed_diff_text: Option<String>,
    pub checkpoint_diff_text: Option<String>,
    pub attributed_matches_checkpoint: bool,
    /// Native history checkpoint reported by this exchange's last completed provider turn.
    /// Conversation rollback rewinds the provider to the last retained exchange's checkpoint.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub provider_checkpoint_id: Option<String>,
    /// Retains terminal approvals and their response source after the picker closes.
    #[serde(default)]
    pub approval_resolution: Vec<crate::approval::PermissionApprovalEvent>,
    /// Invocations whose tool deadline stopped this exchange, which providers report only as
    /// interrupted.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub tool_timeout: Vec<crate::ToolTimeoutRecord>,
    /// Committed host file operations retain their own callback identity.
    #[serde(default)]
    pub host_file_changes: Vec<crate::HostFileChange>,
    /// Owns the setup question boundary independently of the active plan.
    pub check_setup: Option<crate::checks::CheckSetupState>,
    pub created_at_ms: i64,
    pub node_list: super::SourceSequence,
    #[serde(default)]
    pub entry: super::content::EntryList,
    #[serde(skip)]
    pub tool_counter: super::ToolCounter,
    #[serde(skip)]
    pub content_index: super::content::ContentIndex,
    #[serde(default)]
    /// Provider executions owned by this request, independently of UI grouping.
    pub turn: Vec<crate::turn::Turn>,
    /// Positions of turns by their original invocation.
    #[serde(skip)]
    pub turn_by_invocation: std::collections::HashMap<forge_provider_api::InvocationScope, usize>,
    #[serde(flatten)]
    pub question: super::ExchangeQuestion,
    #[serde(flatten)]
    pub clock: super::ExchangeClock,
    #[serde(default)]
    /// Retains usage identities and observed tool, approval, and delegated wait occupancy.
    pub metrics: ExchangeMetrics,
    #[serde(default)]
    pub comment: Vec<ExchangeComment>,
    /// Invocations whose provider can no longer report input consumption, such as after recovery
    /// detached them. An input acknowledged under one of them settles as unconfirmed at once.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub closed_input_consumption: Vec<forge_provider_api::InvocationScope>,
}

impl PartialEq for Exchange {
    /// Compare published fields independently of resident state.
    fn eq(&self, other: &Self) -> bool {
        let Self {
            opening,
            input_message_id,
            provider_retry,
            check_owner,
            finalization_error,
            collection,
            cancellation_requested,
            stop_unrecorded_provider_work,
            agent_id,
            id,
            session_id,
            ordinal,
            prompt,
            opening_access_label,
            approval_mode,
            phase,
            checkpoint_before,
            checkpoint_after,
            attributed_diff_text,
            checkpoint_diff_text,
            attributed_matches_checkpoint,
            provider_checkpoint_id,
            approval_resolution,
            tool_timeout,
            host_file_changes,
            check_setup,
            created_at_ms,
            node_list,
            entry,
            tool_counter: _,
            content_index: _,
            turn,
            turn_by_invocation: _,
            question,
            clock,
            metrics,
            comment,
            closed_input_consumption,
        } = self;
        *phase == other.phase
            && *created_at_ms == other.created_at_ms
            && *checkpoint_before == other.checkpoint_before
            && *checkpoint_after == other.checkpoint_after
            && *clock == other.clock
            && *opening == other.opening
            && *input_message_id == other.input_message_id
            && *provider_retry == other.provider_retry
            && *check_owner == other.check_owner
            && *finalization_error == other.finalization_error
            && *collection == other.collection
            && *cancellation_requested == other.cancellation_requested
            && *stop_unrecorded_provider_work == other.stop_unrecorded_provider_work
            && *agent_id == other.agent_id
            && *id == other.id
            && *session_id == other.session_id
            && *ordinal == other.ordinal
            && *prompt == other.prompt
            && *opening_access_label == other.opening_access_label
            && *approval_mode == other.approval_mode
            && *attributed_diff_text == other.attributed_diff_text
            && *checkpoint_diff_text == other.checkpoint_diff_text
            && *attributed_matches_checkpoint == other.attributed_matches_checkpoint
            && *provider_checkpoint_id == other.provider_checkpoint_id
            && *approval_resolution == other.approval_resolution
            && *tool_timeout == other.tool_timeout
            && *host_file_changes == other.host_file_changes
            && *check_setup == other.check_setup
            && *node_list == other.node_list
            && *entry == other.entry
            && *turn == other.turn
            && *question == other.question
            && *metrics == other.metrics
            && *comment == other.comment
            && *closed_input_consumption == other.closed_input_consumption
    }
}

impl forge_plan::ExchangeBoundary for Exchange {
    fn exchange_id(&self) -> &str {
        &self.id
    }

    fn source_node_count(&self) -> usize {
        self.source_node_count()
    }
}

impl Exchange {
    /// Reconstruct an admitted root exchange before applying its retained lifecycle evidence.
    pub fn retained_root(
        id: String,
        session_id: String,
        ordinal: u64,
        prompt: String,
        opening: super::ExchangeOpening,
        state: ExchangeState,
        created_at_ms: i64,
    ) -> crate::error::Result<Self> {
        let phase = match state {
            ExchangeState::Queued => super::ExchangePhase::Queued,
            ExchangeState::Running => super::ExchangePhase::Running,
            _ => crate::error::bail!("retained exchange opening must be queued or running"),
        };
        let mut clock = super::ExchangeClock::Paused { elapsed_ms: 0 };
        if state == ExchangeState::Running {
            clock.resume(created_at_ms);
        }
        Ok(Self {
            id,
            agent_id: forge_thread_identity::primary_agent_id(&session_id),
            session_id,
            ordinal,
            prompt,
            opening,
            opening_access_label: None,
            approval_mode: None,
            phase,
            finalization_error: None,
            collection: None,
            cancellation_requested: false,
            stop_unrecorded_provider_work: false,
            check_owner: None,
            input_message_id: None,
            provider_retry: None,
            checkpoint_before: None,
            checkpoint_after: None,
            attributed_diff_text: None,
            checkpoint_diff_text: None,
            attributed_matches_checkpoint: false,
            provider_checkpoint_id: None,
            approval_resolution: Vec::new(),
            tool_timeout: Vec::new(),
            host_file_changes: Vec::new(),
            check_setup: None,
            created_at_ms,
            tool_counter: Default::default(),
            content_index: Default::default(),
            entry: Default::default(),
            node_list: Default::default(),
            turn: Vec::new(),
            turn_by_invocation: Default::default(),
            metrics: ExchangeMetrics::default(),
            comment: Vec::new(),
            closed_input_consumption: Vec::new(),
            question: super::ExchangeQuestion::None,
            clock,
        })
    }
}

#[derive(Deserialize)]
#[serde(remote = "Exchange")]
struct ExchangeRecord {
    #[serde(default)]
    pub opening: super::ExchangeOpening,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub input_message_id: Option<String>,
    #[serde(default)]
    /// Current provider retry, cleared when execution settles.
    pub provider_retry: Option<crate::ProviderRetry>,
    #[serde(default)]
    /// Retains one check baseline across queued work and automatic repair turns.
    pub check_owner: Option<String>,
    /// Durable failure that keeps cleanup retryable without replaying execution.
    #[serde(default)]
    pub finalization_error: Option<String>,
    /// Cleanup state retained until collection or exchange settlement.
    #[serde(default)]
    pub collection: Option<ExchangeCollection>,
    #[serde(default)]
    pub cancellation_requested: bool,
    /// Stop may have cut off a provider turn before recording its checkpoint.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub stop_unrecorded_provider_work: bool,
    /// Persistent agent identity that owns this exchange.
    pub agent_id: String,
    pub id: String,
    pub session_id: String,
    pub ordinal: u64,
    pub prompt: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub opening_access_label: Option<String>,
    #[serde(default)]
    /// Approval selection captured when this exchange starts.
    pub approval_mode: Option<forge_provider_api::approval::ApprovalMode>,
    #[serde(flatten)]
    pub phase: super::ExchangePhase,
    pub checkpoint_before: Option<String>,
    pub checkpoint_after: Option<String>,
    pub attributed_diff_text: Option<String>,
    pub checkpoint_diff_text: Option<String>,
    pub attributed_matches_checkpoint: bool,
    /// Native history checkpoint reported by this exchange's last completed provider turn.
    /// Conversation rollback rewinds the provider to the last retained exchange's checkpoint.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub provider_checkpoint_id: Option<String>,
    /// Retains terminal approvals and their response source after the picker closes.
    #[serde(default)]
    pub approval_resolution: Vec<crate::approval::PermissionApprovalEvent>,
    #[serde(default)]
    pub tool_timeout: Vec<crate::ToolTimeoutRecord>,
    /// Committed host file operations retain their own callback identity.
    #[serde(default)]
    pub host_file_changes: Vec<crate::HostFileChange>,
    /// Owns the setup question boundary independently of the active plan.
    pub check_setup: Option<crate::checks::CheckSetupState>,
    pub created_at_ms: i64,
    #[serde(skip_serializing)]
    pub node_list: super::SourceSequence,
    #[serde(default)]
    pub entry: super::content::EntryList,
    #[serde(skip)]
    pub tool_counter: super::ToolCounter,
    #[serde(skip)]
    pub content_index: super::content::ContentIndex,
    #[serde(default, skip_serializing)]
    /// Provider executions owned by this request, independently of UI grouping.
    pub turn: Vec<crate::turn::Turn>,
    #[serde(skip)]
    pub turn_by_invocation: std::collections::HashMap<forge_provider_api::InvocationScope, usize>,
    #[serde(flatten)]
    pub question: super::ExchangeQuestion,
    // The timing record owns this clock when encoding normalized history.
    #[serde(flatten, skip_serializing)]
    pub clock: super::ExchangeClock,
    #[serde(default)]
    /// Retains usage identities and observed tool, approval, and delegated wait occupancy.
    pub metrics: ExchangeMetrics,
    #[serde(default)]
    pub comment: Vec<ExchangeComment>,
    #[serde(default)]
    pub closed_input_consumption: Vec<forge_provider_api::InvocationScope>,
}

impl<'de> Deserialize<'de> for Exchange {
    fn deserialize<Deserializer: serde::Deserializer<'de>>(
        deserializer: Deserializer,
    ) -> Result<Self, Deserializer::Error> {
        // A buffered Serde map can enter the flattened record visitor before the outer codec
        // sees any nested values. Reserve space for the visitor and record validation together.
        stacker::maybe_grow(64 * 1024, 1024 * 1024, || {
            Self::deserialize_record(deserializer)
        })
    }
}

impl Exchange {
    fn deserialize_record<'de, Deserializer: serde::Deserializer<'de>>(
        deserializer: Deserializer,
    ) -> Result<Self, Deserializer::Error> {
        let mut exchange = ExchangeRecord::deserialize(deserializer)?;
        exchange.index_turns();
        if exchange.turn_by_invocation.len() != exchange.turn.len() {
            return Err(serde::de::Error::custom(
                "duplicate provider invocation in exchange history",
            ));
        }
        let mut retained_tools = std::collections::HashSet::new();
        for entry in exchange.entry.iter() {
            if let super::ExchangeEntry::Commentary { commentary } = entry {
                for tools in &commentary.tool {
                    let turn = exchange
                        .turn
                        .iter()
                        .find(|turn| turn.id() == tools.turn_id)
                        .ok_or_else(|| {
                            serde::de::Error::custom("tool store has no original turn")
                        })?;
                    if !tools.store.belongs_to(turn.provider()) {
                        return Err(serde::de::Error::custom(
                            "tool store disagrees with its original turn",
                        ));
                    }
                    for tool in tools.store.iter() {
                        if !retained_tools.insert((turn.id().to_owned(), tool.id.clone())) || !turn.items().iter().any(|item| matches!(item, crate::turn::TurnItem::Tool { id } if id == &tool.id)) {
                            return Err(serde::de::Error::custom("tool has duplicate or unadmitted transcript ownership"));
                        }
                    }
                }
            }
        }
        for turn in &exchange.turn {
            for item in turn.items() {
                if let crate::turn::TurnItem::Tool { id } = item
                    && !retained_tools.contains(&(turn.id().to_owned(), id.clone()))
                {
                    return Err(serde::de::Error::custom(
                        "admitted tool has no retained original store",
                    ));
                }
            }
        }
        exchange
            .reconcile_entries()
            .map_err(serde::de::Error::custom)?;
        exchange.rebuild_tool_counter();
        let changes = std::mem::take(&mut exchange.host_file_changes);
        for change in changes {
            if !exchange
                .record_host_file_change(&change)
                .map_err(serde::de::Error::custom)?
            {
                return Err(serde::de::Error::custom(
                    "duplicate committed host file operation",
                ));
            }
        }
        Ok(exchange)
    }

    /// Rebuild invocation positions after loading or selecting a historical subview.
    pub fn index_turns(&mut self) {
        self.turn_by_invocation.clear();
        self.content_index.turn.clear();
        for (index, turn) in self.turn.iter().enumerate() {
            self.turn_by_invocation
                .entry(turn.provider().scope.clone())
                .or_insert(index);
            self.content_index.turn.insert(turn.id().to_owned(), index);
        }
    }

    pub fn turn_by_id(&self, id: &str) -> Option<&crate::turn::Turn> {
        self.content_index
            .turn
            .get(id)
            .map(|&position| &self.turn[position])
    }

    /// Bind addressed mutations to the invocation that owns this exchange.
    pub fn edit<'a>(
        &'a mut self,
        scope: &'a forge_provider_api::InvocationScope,
    ) -> crate::error::Result<ExchangeEdit<'a>> {
        ExchangeEdit::new(self, scope)
    }

    /// Check whether an invocation was admitted into this exchange.
    pub fn has_invocation(&self, invocation: &forge_provider_api::InvocationScope) -> bool {
        self.turn_by_invocation.contains_key(invocation)
    }

    /// Check whether this exchange owns the full native turn address.
    pub fn has_turn(&self, address: &forge_provider_api::TurnAddress) -> bool {
        self.turn_position(address).is_some()
    }

    pub fn project_usage(
        &mut self,
        mutation: super::UsageMutation,
        observed_elapsed_ms: u64,
    ) -> bool {
        let Some(index) = self.turn_position(mutation.address()) else {
            return false;
        };
        let Some((address, report, changes)) = self.metrics.project_usage(mutation) else {
            return false;
        };
        self.turn[index].project_usage_report(report);
        self.turn[index].set_usage(self.metrics.turn_usage(&address));
        for (address, usage) in changes {
            if let Some(position) = self.turn_position(&address) {
                self.turn[position].set_usage(usage);
            }
        }
        self.metrics.observe_elapsed(observed_elapsed_ms);
        true
    }

    pub fn project_turn_metadata(&mut self, edit: &crate::turn::TurnMetadataEdit) -> bool {
        let Some(index) = self.turn_position(&edit.address) else {
            return false;
        };
        if !self.turn[index].apply_metadata(edit) {
            return false;
        }
        self.metrics.observe_elapsed(edit.elapsed_ms);
        true
    }

    pub fn restore_turn_metadata(
        &mut self,
        edit: &crate::turn::TurnMetadataEdit,
        previous_elapsed_ms: u64,
    ) {
        let index = self
            .turn_position(&edit.address)
            .expect("staged metadata owner");
        self.turn[index].restore_metadata(edit);
        self.metrics.observed_elapsed_ms = previous_elapsed_ms;
    }

    pub fn restore_turn_usage(&mut self) {
        for turn in &mut self.turn {
            turn.set_usage(self.metrics.turn_usage(turn.provider()));
        }
    }

    /// Borrow the original turn only when its complete address matches.
    pub fn turn_by_address(
        &self,
        address: &forge_provider_api::TurnAddress,
    ) -> Option<&crate::turn::Turn> {
        self.turn_position(address).map(|index| &self.turn[index])
    }

    pub(super) fn turn_position(&self, address: &forge_provider_api::TurnAddress) -> Option<usize> {
        let &index = self.turn_by_invocation.get(&address.scope)?;
        (self.turn[index].provider() == address).then_some(index)
    }

    /// Apply one committed message mutation to its named projection owner.
    pub fn project_message(
        &mut self,
        update: &MessageUpdate,
        source: &crate::turn::Message,
    ) -> bool {
        let (address, item) = update.address();
        let Some(index) = self.turn_position(address) else {
            return false;
        };
        let turn = &mut self.turn[index];
        let existing = turn.provider_message(item);
        let before =
            existing.map(|message| (message.role(), message.has_visible_text, message.state()));
        if !matches!(update, MessageUpdate::Started(_))
            && existing.is_none_or(|message| {
                message.id() != source.id()
                    || (update.append().is_none()
                        && message.append_sequence != source.append_sequence)
            })
        {
            return false;
        }
        match update {
            MessageUpdate::Started(_) => {
                if !turn.admit_projected_message(source) {
                    return false;
                }
                if source.kind() != crate::turn::MessageKind::User {
                    let turn_id = turn.id().to_owned();
                    self.append_content_node(ExchangeNode::TurnContent {
                        id: format!("{turn_id}:content:{}", source.id()),
                        turn_id,
                        item: crate::turn::TurnItem::Message {
                            id: source.id().to_owned(),
                        },
                    });
                }
            }
            MessageUpdate::Appended(append) => {
                if !turn.append_projected_message(
                    item,
                    append.offset,
                    append.sequence,
                    &append.text,
                ) {
                    return false;
                }
            }
            MessageUpdate::Classified(_) => turn.classify_projected_message(source),
            MessageUpdate::Completed(_) => turn.complete_projected_message(source),
        }
        if before != Some((source.role(), source.has_visible_text, source.state())) {
            self.refresh_message_entry(index, source.id());
        }
        true
    }

    /// Project the native user item and the steering rows changed by that item.
    pub fn project_native_input(
        &mut self,
        source: &Self,
        update: &MessageUpdate,
        edit: &NativeInputHistoryEdit,
    ) -> Option<bool> {
        let (address, item) = update.address();
        let source_turn = source.turn_by_address(address)?;
        let target_turn = self.turn_by_address(address)?;
        let message = source_turn.provider_message(item)?;
        let started = matches!(update, MessageUpdate::Started(_));
        if message.kind() != crate::turn::MessageKind::User
            || source_turn.id() != target_turn.id()
            || source_turn.state() != target_turn.state()
            || target_turn.items().len().checked_add(usize::from(started))
                != Some(source_turn.items().len())
        {
            return None;
        }
        if let Some(previous) = update.durable_predecessor() {
            let retained = target_turn.provider_message(item)?;
            if retained.text().len() != previous.bytes
                || retained.append_sequence != previous.sequence
                || retained.state() != previous.state
            {
                return None;
            }
        }

        let submission = message.submission_id();
        let restarted =
            submission.and_then(|submission| self.content_index.restarted_inputs.get(submission));
        if restarted.map_or(0, |positions| positions.len()) != edit.restarted.len() {
            return None;
        }
        let restarted_handles = edit
            .restarted
            .iter()
            .map(|id| {
                let handle = self.input_handle(id)?;
                let replacement = source.input_node(id)?;
                (restarted?.contains(&handle)
                    && replacement.consumption.is_consumed()
                    && replacement.restarted_submission.is_none())
                .then_some((handle, replacement.access_label.as_ref()))
            })
            .collect::<Option<Vec<_>>>()?;

        let native_id = format!("{}:content:{}", source_turn.id(), message.id());
        let retained_count = self.source_node_count();
        let committed_count = source.source_node_count();
        let retained_tail = retained_count
            .checked_sub(1)
            .and_then(|position| self.source_node(position))
            .map(ExchangeNode::id);
        let committed_tail = committed_count
            .checked_sub(1)
            .and_then(|position| source.source_node(position))
            .map(ExchangeNode::id);
        let placement = match &edit.source {
            None if retained_count == committed_count && retained_tail == committed_tail => {
                NativeInputProjection::MessageOnly
            }
            Some(NativeInputSourceEdit::Append { id, predecessor })
                if retained_count.checked_add(1) == Some(committed_count)
                    && retained_tail == predecessor.as_deref()
                    && committed_tail == Some(id.as_str())
                    && id == &native_id
                    && !self.has_content_node(id) =>
            {
                NativeInputProjection::Append(source.source_node(retained_count)?)
            }
            Some(NativeInputSourceEdit::MoveConsumed {
                id,
                before,
                after,
                tail,
            }) if committed_count == retained_count
                && retained_tail == Some(tail.as_str())
                && committed_tail == Some(id.as_str()) =>
            {
                let handle = self.input_handle(id)?;
                let previous = self.input_at(handle);
                let replacement = source.input_node(id)?;
                let rank = self.source_boundary(self.node_list.rank(handle));
                let previous_id = rank
                    .checked_sub(1)
                    .and_then(|position| self.source_node(position))
                    .map(ExchangeNode::id);
                let next_id = self.source_node(rank + 1).map(ExchangeNode::id);
                if previous_id != before.as_deref()
                    || next_id != after.as_deref()
                    || previous.submission_id.as_ref() != submission
                    || !matches!(&previous.consumption,
                        InputConsumption::AwaitingConsumption { invocation } if invocation == &address.scope)
                    || !replacement.consumption.is_consumed()
                {
                    return None;
                }
                NativeInputProjection::Move(handle)
            }
            _ => return None,
        };
        let native_visible = source
            .content_node_handle(&native_id)
            .is_some_and(|handle| source.displays_node(&source.node_list[handle]));
        if !self.project_message(update, message) {
            return None;
        }
        if !restarted_handles.is_empty() {
            self.content_index
                .restarted_inputs
                .remove(submission.expect("restarted input receipt"));
        }
        let mut visible = native_visible;
        for (handle, access_label) in restarted_handles {
            let ExchangeNode::ExchangeInput { prompt } = &mut self.node_list[handle] else {
                unreachable!("validated restarted input");
            };
            visible |=
                prompt.is_awaiting_consumption() || prompt.access_label.as_ref() != access_label;
            prompt.consumption = InputConsumption::Consumed;
            prompt.restarted_submission = None;
            prompt.access_label = access_label.cloned();
            self.content_index
                .awaiting_input
                .remove(&self.node_list.position(handle));
        }
        match placement {
            NativeInputProjection::MessageOnly => {}
            NativeInputProjection::Append(node) => {
                self.append_content_node(node.clone());
            }
            NativeInputProjection::Move(handle) => {
                let ExchangeNode::ExchangeInput { prompt } = &mut self.node_list[handle] else {
                    unreachable!("validated consumed input");
                };
                prompt.consumption = InputConsumption::Consumed;
                self.advance_consumed_input(handle);
                visible = true;
            }
        }
        self.metrics
            .observe_elapsed(source.metrics.observed_elapsed_ms);
        Some(visible)
    }

    pub fn awaiting_input(&self) -> bool {
        self.question.waiting()
    }
    pub fn elicitation(&self) -> Option<&PlanElicitation> {
        self.question.elicitation()
    }
    pub fn elicitation_mut(&mut self) -> Option<&mut PlanElicitation> {
        self.question.elicitation_mut()
    }
    pub fn take_elicitation(&mut self) -> Option<PlanElicitation> {
        self.question.take_elicitation()
    }
    pub fn set_awaiting_input(&mut self, waiting: bool) {
        self.question.set_waiting(waiting);
    }
    pub fn set_elicitation(&mut self, elicitation: Option<PlanElicitation>) {
        self.question.set_elicitation(elicitation);
    }
    pub fn duration_ms(&self) -> u64 {
        self.clock.duration_ms()
    }
    pub fn execution_started_at_ms(&self) -> Option<i64> {
        self.clock.started_at_ms()
    }
    pub fn state(&self) -> ExchangeState {
        self.phase.state()
    }
    pub fn is_finished(&self) -> bool {
        matches!(self.phase, super::ExchangePhase::Finished(_))
    }
    pub fn completed_at_ms(&self) -> Option<i64> {
        self.phase.completed_at_ms()
    }
    pub fn disposition(&self) -> HistoryDisposition {
        self.phase.disposition()
    }
    pub fn finalization_outcome(&self) -> Option<ExchangeOutcome> {
        self.phase.outcome()
    }
    /// Name the native history checkpoint that follows this exchange's provider turns.
    ///
    /// Every finished turn's native result carries the checkpoint its provider reported, whether
    /// the turn completed, was cancelled or interrupted, or failed. Only completion settlement
    /// copies it into `provider_checkpoint_id`, so the newest turn result is the authority and the
    /// settled field covers records whose turns carry none.
    pub fn native_checkpoint(&self) -> Option<&str> {
        if self.stop_unrecorded_provider_work {
            return None;
        }
        self.turn
            .iter()
            .rev()
            .find_map(crate::turn::Turn::provider_boundary)
            .map(|checkpoint| checkpoint.as_str())
            .or(self.provider_checkpoint_id.as_deref())
    }
    /// Create a causal root record for manual child admission without a root model turn.
    pub fn agent_admission(session_id: &str, ordinal: u64, prompt: String, now_ms: i64) -> Self {
        let delegation = Delegation {
            id: uuid::Uuid::new_v4().to_string(),
            child_agent_id: forge_thread_identity::primary_agent_id(session_id),
            child_exchange_id: uuid::Uuid::new_v4().to_string(),
            parent_exchange_id: String::new(),
            parent_turn_id: None,
            task: prompt,
            created_at_ms: now_ms,
        };
        let mut exchange = Self::delegated(session_id, &delegation, ordinal);
        exchange.phase = super::ExchangePhase::Running;
        exchange
    }

    /// Append the reserved task identity without allocating a second child exchange.
    pub fn append_agent_task(
        &mut self,
        task: &crate::agent::AgentTask,
    ) -> crate::error::Result<bool> {
        crate::error::ensure!(
            task.session_id == self.session_id && task.parent_exchange_id == self.id,
            "child admission crosses causal ownership"
        );
        let appended = self.append_delegation(
            &task.agent_id,
            &task.operation_id,
            &task.message,
            task.created_at_ms,
        )?;
        if appended && let Some(ExchangeNode::AgentReference { agent }) = self.node_list.last_mut()
        {
            agent.child_exchange_id = task.id.clone();
        }
        Ok(appended)
    }
    /// Return the latest readable reasoning summary from the active provider turn.
    pub fn latest_reasoning_summary(&self) -> Option<&str> {
        self.turn
            .last()
            .filter(|turn| turn.state() == crate::turn::TurnState::Running)
            .and_then(crate::turn::Turn::latest_reasoning_summary)
    }

    /// Admit a delegated request before its first provider turn arrives.
    pub fn delegated(session_id: &str, delegation: &Delegation, ordinal: u64) -> Self {
        Self {
            id: delegation.child_exchange_id.clone(),
            session_id: session_id.to_owned(),
            agent_id: delegation.child_agent_id.clone(),
            ordinal,
            prompt: delegation.task.clone(),
            opening: crate::ExchangeOpening::user_text(delegation.task.clone()),
            opening_access_label: None,
            approval_mode: None,
            phase: crate::ExchangePhase::Queued,
            finalization_error: None,
            collection: None,
            cancellation_requested: false,
            stop_unrecorded_provider_work: false,
            check_owner: None,
            input_message_id: None,
            provider_retry: None,
            checkpoint_before: None,
            checkpoint_after: None,
            attributed_diff_text: None,
            checkpoint_diff_text: None,
            attributed_matches_checkpoint: false,
            provider_checkpoint_id: None,
            approval_resolution: Vec::new(),
            tool_timeout: Vec::new(),
            host_file_changes: Vec::new(),
            check_setup: None,
            created_at_ms: delegation.created_at_ms,
            tool_counter: Default::default(),
            content_index: Default::default(),
            entry: Default::default(),
            node_list: Default::default(),
            turn: Vec::new(),
            turn_by_invocation: Default::default(),
            metrics: ExchangeMetrics::default(),
            comment: Vec::new(),
            closed_input_consumption: Vec::new(),

            question: crate::ExchangeQuestion::None,
            clock: crate::ExchangeClock::Paused { elapsed_ms: 0 },
        }
    }

    /// Freeze execution for persistence, allowing later cleanup or capture failure to downgrade the outcome.
    pub fn begin_finalization(
        &mut self,
        outcome: ExchangeOutcome,
        now_ms: i64,
    ) -> crate::error::Result<()> {
        self.validate_finalization(outcome)?;
        self.settle_tools(now_ms);
        self.stage_exchange_settlement(super::ExchangePhase::Finalizing(outcome), now_ms);
        Ok(())
    }

    /// Commit the transition into finalization and restore the prior state on failure.
    pub fn commit_begin_finalization<T, E: From<crate::error::ExchangeError>>(
        &mut self,
        outcome: ExchangeOutcome,
        now_ms: i64,
        commit: impl FnOnce(&Exchange, Option<CheckpointSettlement<'_>>) -> crate::error::Result<T, E>,
    ) -> crate::error::Result<T, E> {
        self.validate_finalization(outcome)?;
        let tools = self.stage_tool_settlement(now_ms);
        let previous =
            self.stage_exchange_settlement(super::ExchangePhase::Finalizing(outcome), now_ms);
        let receipt = (tools.is_empty()
            && matches!(
                previous.phase,
                super::ExchangePhase::Running | super::ExchangePhase::Finalizing(_)
            ))
        .then(|| self.checkpoint_settlement(&previous, self.collection, &[]))
        .flatten();
        let result = commit(self, receipt);
        if result.is_err() {
            self.restore_exchange_settlement(previous);
            self.restore_tool_settlement(tools);
        }
        result
    }

    fn validate_finalization(&self, outcome: ExchangeOutcome) -> crate::error::Result<()> {
        crate::error::ensure!(
            outcome == ExchangeOutcome::Failed
                || self
                    .finalization_outcome()
                    .is_none_or(|previous| previous == outcome),
            "finalization cannot change the recorded outcome"
        );
        crate::error::ensure!(
            matches!(
                self.state(),
                ExchangeState::Running | ExchangeState::Finalizing
            ),
            "only an open exchange can finalize"
        );
        Ok(())
    }

    /// Retain one compaction at its first observed position and merge terminal evidence.
    pub fn observe_compaction(
        &mut self,
        compaction: forge_provider_api::Compaction,
        now_ms: i64,
    ) -> usize {
        if let Some(position) = self.content_index.compactions.iter().map(|position| position.handle).find(|&position| {
            matches!(&self.node_list[position], ExchangeNode::Compaction { compaction: existing, .. }
                if existing.id == compaction.id && existing.thread_id == compaction.thread_id)
        }) {
            let ExchangeNode::Compaction { compaction: existing, .. } = &mut self.node_list[position] else {
                unreachable!("indexed compaction");
            };
            existing.observe(compaction, now_ms);
            self.node_list.rank(position)
        } else {
            let position = self.node_list.len();
            self.append_content_node(ExchangeNode::observed_compaction(&self.id, compaction, now_ms));
            position
        }
    }

    /// Copy the committed compaction fact into the matching presentation owner.
    pub fn project_compaction(
        &mut self,
        source: &Exchange,
        position: usize,
    ) -> crate::error::Result<Option<bool>> {
        let Some(node @ ExchangeNode::Compaction { .. }) = source.node_list.get(position) else {
            return Ok(None);
        };
        if self.id != source.id
            || self.session_id != source.session_id
            || self.agent_id != source.agent_id
            || self.state() != source.state()
            || self.clock != source.clock
            || self.turn.len() != source.turn.len()
            || self.turn.last().map(crate::turn::Turn::provider)
                != source.turn.last().map(crate::turn::Turn::provider)
        {
            return Ok(None);
        }
        let count = self.source_node_count();
        let source_count = source.source_node_count();
        let previous_tail = count.checked_sub(1);
        if previous_tail
            .and_then(|slot| self.source_node(slot))
            .map(ExchangeNode::id)
            != previous_tail
                .and_then(|slot| source.source_node(slot))
                .map(ExchangeNode::id)
        {
            return Ok(None);
        }
        if self.content_node_position(node.id()).is_some() {
            if count != source_count {
                return Ok(None);
            }
            return Ok(self.project_retained_compaction(node));
        }
        if count.checked_add(1) != Some(source_count)
            || source.source_node(count).map(ExchangeNode::id) != Some(node.id())
        {
            return Ok(None);
        }
        self.append_content_node(node.clone());
        Ok(Some(true))
    }

    /// Check the original row or source tail before projecting durable compaction evidence.
    pub fn retained_compaction_predecessor_matches(
        &self,
        node: &ExchangeNode,
        predecessor: &CompactionPredecessor,
    ) -> bool {
        let ExchangeNode::Compaction { id, compaction } = node else {
            return false;
        };
        let existing = self.content_node_position(id);
        match predecessor {
            CompactionPredecessor::Existing(previous) => existing.is_some_and(|position| {
                matches!(&self.node_list[position], ExchangeNode::Compaction { compaction: current, .. }
                    if current == previous || current == compaction)
            }),
            CompactionPredecessor::Tail(tail) => existing.is_none()
                && self.source_node_count().checked_sub(1)
                    .and_then(|position| self.source_node(position))
                    .map(ExchangeNode::id) == tail.as_deref(),
            CompactionPredecessor::DetachedOpening => existing.is_none(),
        }
    }

    pub fn retained_compaction_start_after(
        &self,
        node: &ExchangeNode,
        predecessor: &CompactionPredecessor,
    ) -> Option<i64> {
        let ExchangeNode::Compaction { id, compaction } = node else {
            return None;
        };
        let running_start = |compaction: &forge_provider_api::Compaction| {
            (compaction.state == forge_provider_api::CompactionState::Running)
                .then(|| compaction.started_at_ms.unwrap_or(self.created_at_ms))
        };
        if matches!(
            predecessor,
            CompactionPredecessor::Tail(_) | CompactionPredecessor::DetachedOpening
        ) && let Some(start) = running_start(compaction)
        {
            return Some(start);
        }
        self.content_index
            .compactions
            .iter()
            .rev()
            .find_map(|position| {
                let ExchangeNode::Compaction {
                    id: existing_id,
                    compaction: existing,
                } = &self.node_list[position.handle]
                else {
                    unreachable!("indexed compaction");
                };
                running_start(if existing_id == id {
                    compaction
                } else {
                    existing
                })
            })
    }

    pub fn project_retained_compaction_edit(
        &mut self,
        node: &ExchangeNode,
        predecessor: &CompactionPredecessor,
    ) -> crate::error::Result<Option<(usize, bool)>> {
        match predecessor {
            CompactionPredecessor::Existing(_) => {
                let Some(position) = self.content_node_position(node.id()) else {
                    return Ok(None);
                };
                Ok(self
                    .project_retained_compaction(node)
                    .map(|changed| (position, changed)))
            }
            CompactionPredecessor::Tail(_) | CompactionPredecessor::DetachedOpening => {
                if self.content_node_position(node.id()).is_some() {
                    return Ok(None);
                }
                let position = self.node_list.len();
                self.append_content_node(node.clone());
                Ok(Some((position, true)))
            }
        }
    }

    /// Apply committed compaction evidence to the retained node with the same identity.
    fn project_retained_compaction(&mut self, node: &ExchangeNode) -> Option<bool> {
        let ExchangeNode::Compaction { id, compaction } = node else {
            return None;
        };
        let position = self.content_node_position(id)?;
        let previous = &mut self.node_list[position];
        let ExchangeNode::Compaction {
            compaction: existing,
            ..
        } = previous
        else {
            return None;
        };
        if existing.id != compaction.id || existing.thread_id != compaction.thread_id {
            return None;
        }
        if existing.as_ref() == compaction.as_ref() {
            return Some(false);
        }
        existing.clone_from(compaction);
        Some(true)
    }

    /// Retain a committed host effect without rewriting native item snapshots.
    pub fn record_host_file_change(
        &mut self,
        change: &crate::HostFileChange,
    ) -> crate::error::Result<bool> {
        self.commit_host_file_change(change, |_, _| Ok(()))
    }

    /// Stage one file effect while the caller commits its durable record.
    pub fn commit_host_file_change<E: From<crate::error::ExchangeError>>(
        &mut self,
        change: &crate::HostFileChange,
        commit: impl FnOnce(&Exchange, HostFileChangeEdit) -> crate::error::Result<(), E>,
    ) -> crate::error::Result<bool, E> {
        crate::error::ensure!(
            self.owns_scope(&forge_provider_api::EventScope::Invocation {
                invocation: change.scope.clone()
            }),
            "host file operation crosses invocation ownership"
        );
        if let Some(item_id) = &change.native_item_id {
            crate::error::ensure!(
                self.turn
                    .iter()
                    .any(|turn| turn.provider().scope == change.scope
                        && self.tool(turn.id(), item_id).is_some()),
                "host file operation has no positively correlated native item"
            );
        }
        let Some(edit) = Self::stage_host_file_record(&mut self.host_file_changes, change)? else {
            return Ok(false);
        };
        if let Err(error) = commit(self, edit) {
            self.restore_host_file_record(edit);
            return Err(error);
        }
        Ok(true)
    }

    /// Retain immutable callback evidence after its original invocation and item have been proven.
    pub fn stage_host_file_record(
        records: &mut Vec<crate::HostFileChange>,
        change: &crate::HostFileChange,
    ) -> crate::error::Result<Option<HostFileChangeEdit>> {
        if let Some(position) = records.iter().position(|previous| {
            previous.scope == change.scope && previous.call_id == change.call_id
        }) {
            let previous = &records[position];
            crate::error::ensure!(
                previous.changes == change.changes,
                "committed host file operation cannot change"
            );
            match (&previous.native_item_id, &change.native_item_id) {
                (Some(before), Some(after)) => crate::error::ensure!(
                    before == after,
                    "host callback cannot move to another native item"
                ),
                (None, Some(item)) => {
                    records[position].native_item_id = Some(item.clone());
                    return Ok(Some(HostFileChangeEdit::Correlate { position }));
                }
                _ => {}
            }
            return Ok(None);
        }
        let position = records.len();
        records.push(change.clone());
        Ok(Some(HostFileChangeEdit::Append { position }))
    }

    /// Install the exact file records committed for an observed invocation.
    pub fn project_observed_file_changes(
        &mut self,
        prior_count: usize,
        changes: &[crate::HostFileChange],
    ) -> crate::error::Result<bool> {
        if self.host_file_changes.len() != prior_count {
            return Ok(false);
        }
        let mut edits = Vec::new();
        for change in changes {
            let result: crate::error::Result<bool> =
                self.commit_host_file_change(change, |_, edit| {
                    edits.push(edit);
                    Ok(())
                });
            if !matches!(result, Ok(true)) {
                for edit in edits.into_iter().rev() {
                    self.restore_host_file_record(edit);
                }
                return result;
            }
        }
        Ok(true)
    }

    /// Roll back an uncommitted host effect in reverse preparation order.
    pub fn restore_host_file_record(&mut self, edit: HostFileChangeEdit) {
        match edit {
            HostFileChangeEdit::Correlate { position } => {
                self.host_file_changes[position].native_item_id = None
            }
            HostFileChangeEdit::Append { .. } => {
                self.host_file_changes.pop();
            }
        }
    }

    pub fn owns_scope(&self, scope: &forge_provider_api::EventScope) -> bool {
        scope.invocation().is_some_and(|scope| {
            (scope.exchange_id.as_str() == self.id || self.has_invocation(scope))
                && scope.owner().session_id().as_str() == self.session_id
                && scope.owner().agent_id().as_str() == self.agent_id
        })
    }

    /// Reduce native evidence without deriving ownership from the currently visible turn.
    #[cfg(any(test, feature = "test-fixtures"))]
    pub fn observe_provider_event(
        &mut self,
        scope: &forge_provider_api::EventScope,
        event: &forge_provider_api::ProviderEvent,
        now_ms: i64,
    ) -> crate::error::Result<bool> {
        Ok(!matches!(
            self.observe_provider_evidence(scope, event, now_ms, Vec::new())?,
            ExchangeChange::Unchanged
        ))
    }

    /// Apply addressed evidence in memory when the caller persists the resulting record.
    pub fn observe_provider_evidence(
        &mut self,
        scope: &forge_provider_api::EventScope,
        event: &forge_provider_api::ProviderEvent,
        now_ms: i64,
        pending_check_results: Vec<String>,
    ) -> crate::error::Result<ExchangeChange> {
        use forge_provider_api::{ProviderEvent, TurnEvent};
        if !self.owns_scope(scope) {
            return Ok(ExchangeChange::Unchanged);
        }
        let invocation = scope.invocation().expect("validated invocation");
        let mut edit = self.edit(invocation)?;
        let address = |thread_id: &forge_provider_api::ThreadId,
                       turn_id: &forge_provider_api::TurnId| {
            forge_provider_api::TurnAddress {
                thread_id: thread_id.clone(),
                turn_id: turn_id.clone(),
                scope: invocation.clone(),
            }
        };
        match event {
            ProviderEvent::Turn {
                thread_id,
                turn_id,
                event,
            } => {
                let turn = address(thread_id, turn_id);
                match event {
                    TurnEvent::Started(start) => {
                        edit.apply_start(&turn, start, None, |_, _| Ok((true, false)))
                    }
                    TurnEvent::InstructionRead(read) => edit.apply_read(
                        &turn,
                        crate::ReadEvidence::Instruction(read),
                        now_ms,
                        |_, _| Ok(true),
                    ),
                    TurnEvent::Completed(completed) => edit.apply_terminal(
                        &turn,
                        completed,
                        now_ms,
                        TerminalCompactionPolicy::Preserve,
                        |_, _| Ok(Some(Vec::new())),
                    ),
                    TurnEvent::ModelResolved(_) | TurnEvent::Error { .. } => {
                        edit.apply_metadata(&turn, event, now_ms, |_, _| Ok(()))
                    }
                    TurnEvent::TodosChanged | TurnEvent::Status(_) => Ok(ExchangeChange::Unchanged),
                    TurnEvent::Usage(report) => edit.apply_usage(&turn, report, now_ms),
                }
            }
            ProviderEvent::Item {
                thread_id,
                turn_id,
                item_id,
                event,
            } => {
                let turn = address(thread_id, turn_id);
                if tool_event(event) {
                    let call = crate::turn::ToolAddress {
                        turn,
                        item_id: item_id.clone(),
                    };
                    edit.apply_tool(&call, event, now_ms, |_, _| Ok(()))
                } else {
                    let owner = MessageAddress::new(turn, item_id.clone());
                    edit.apply_message(
                        &owner,
                        event,
                        now_ms,
                        ResponseDependencies {
                            checks: pending_check_results,
                            awaiting_child: false,
                        },
                        |_, _| Ok(()),
                    )
                }
            }
            ProviderEvent::Agent {
                event: forge_provider_api::agent::AgentEvent::Interaction(interaction),
                ..
            } => edit.apply_agent_interaction(
                &address(&interaction.thread_id, &interaction.turn_id),
                interaction,
                now_ms,
            ),
            ProviderEvent::Provider { .. }
            | ProviderEvent::Thread { .. }
            | ProviderEvent::Agent { .. } => Ok(ExchangeChange::Unchanged),
        }
    }

    /// Save one accepted message while retaining rollback authority over its placement.
    pub fn apply_message<E: From<crate::error::ExchangeError>>(
        &mut self,
        address: &MessageAddress,
        event: &forge_provider_api::ItemEvent,
        now_ms: i64,
        dependencies: ResponseDependencies,
        save: impl FnOnce(&Exchange, &MessageChange) -> crate::error::Result<(), E>,
    ) -> crate::error::Result<ExchangeChange, E> {
        let Some((edit, undo)) = super::message::stage(self, address, event, now_ms, dependencies)?
        else {
            return Ok(ExchangeChange::Unchanged);
        };
        if let Err(error) = save(self, &edit) {
            undo.restore(self);
            return Err(error);
        }
        Ok(ExchangeChange::Message(edit))
    }

    /// Save one addressed tool transition, restoring its call and timing if the writer fails.
    pub fn apply_tool<E: From<crate::error::ExchangeError>>(
        &mut self,
        call: &crate::turn::ToolAddress,
        event: &forge_provider_api::ItemEvent,
        now_ms: i64,
        save: impl FnOnce(&Exchange, &ToolEdit) -> crate::error::Result<(), E>,
    ) -> crate::error::Result<ExchangeChange, E> {
        let Some((edit, undo)) = super::tool::stage(self, call, event, now_ms)? else {
            return Ok(ExchangeChange::Unchanged);
        };
        if let Err(error) = save(self, &edit) {
            let metadata = match &edit {
                ToolEdit::Metadata(update) => Some(update),
                ToolEdit::Lifecycle(_) | ToolEdit::Append(_) | ToolEdit::Replace(_) => None,
            };
            self.restore_tool_update(call, undo, metadata);
            return Err(error);
        }
        Ok(ExchangeChange::Tool(edit))
    }

    /// Apply model timing evidence after the accepted native observation commits.
    pub fn record_model_activity(
        &mut self,
        address: &forge_provider_api::TurnAddress,
        event: &forge_provider_api::ProviderEvent,
        at: std::time::Instant,
    ) {
        use forge_provider_api::{
            ItemEvent, ItemStart, MessageItemEvent, ProviderEvent, ToolItemEvent, TurnEvent,
        };

        let Some(index) = self.turn_position(address) else {
            return;
        };
        let turn = &mut self.turn[index];
        if turn.state() != crate::turn::TurnState::Running {
            return;
        }
        if matches!(
            event,
            ProviderEvent::Turn {
                event: TurnEvent::Started(_),
                ..
            }
        ) {
            turn.model_activity = Some(super::metrics::timing::ModelActivity::new(at));
            return;
        }
        let ProviderEvent::Item { item_id, event, .. } = event else {
            return;
        };
        let model_output = match event {
            ItemEvent::Started(ItemStart::Reasoning(start)) => !start.text.is_empty(),
            ItemEvent::Started(ItemStart::AgentMessage(start)) => !start.text.is_empty(),
            ItemEvent::Message {
                event: MessageItemEvent::Delta(text),
            } if !text.is_empty() => turn
                .provider_message(item_id)
                .is_some_and(|message| message.kind() != crate::turn::MessageKind::User),
            _ => false,
        };
        let Some(activity) = turn.model_activity.as_mut() else {
            return;
        };
        match event {
            ItemEvent::Tool {
                event: ToolItemEvent::ExecutionStarted,
            } => activity.tool_started(item_id, at),
            ItemEvent::Tool {
                event: ToolItemEvent::Backgrounded,
            } => activity.tool_backgrounded(item_id),
            ItemEvent::Completed(_) if tool_event(event) => activity.tool_finished(item_id, at),
            ItemEvent::Tool {
                event:
                    ToolItemEvent::Input(forge_provider_api::tool::ToolInputUpdate::Text(
                        forge_provider_api::TextUpdate::Append(text),
                    )),
            } if !text.is_empty() => activity.model_output(),
            _ if model_output => activity.model_output(),
            _ => {}
        }
    }

    /// Get the output and union duration for the exchange's measured turns.
    pub fn model_throughput_measurement(&self) -> (Option<u64>, u64) {
        if self.metrics.saved_model_active_ms > 0 {
            let tokens = self
                .turn
                .iter()
                .filter(|turn| turn.completed_normally() && turn.estimated_model_active_ms > 0)
                .try_fold(0_u64, |sum, turn| sum.checked_add(turn.usage()?.output?));
            return (tokens, self.metrics.saved_model_active_ms);
        }
        let now = std::time::Instant::now();
        let mut output = Some(0_u64);
        let mut spans = Vec::new();
        for turn in self.turn.iter().filter(|turn| turn.completed_normally()) {
            let Some(activity) = &turn.model_activity else {
                continue;
            };
            let active = activity.spans(now, false);
            if super::metrics::timing::duration_ms(active.iter().copied()) == 0 {
                continue;
            }
            output = output
                .zip(turn.usage().and_then(|usage| usage.output))
                .and_then(|(total, tokens)| total.checked_add(tokens));
            spans.extend(active);
        }
        let duration = super::metrics::timing::duration_ms(spans);
        (output.filter(|_| duration > 0), duration)
    }

    /// Merge native active intervals for the same normally completed turns as the shared estimate.
    pub fn native_model_active_ms(&self) -> Option<u64> {
        let mut spans = Vec::new();
        let mut measured = false;
        for turn in self
            .turn
            .iter()
            .filter(|turn| turn.completed_normally() && turn.estimated_model_active_ms > 0)
        {
            spans.extend_from_slice(turn.native_model_active_spans.as_deref()?);
            measured = true;
        }
        measured.then(|| super::metrics::timing::duration_ms(spans))
    }

    pub(super) fn stage_admission_inputs(
        &self,
        submission: &forge_provider_api::SubmissionId,
    ) -> Vec<AdmissionInputUndo> {
        let moved = self
            .content_index
            .input_by_submission
            .get(submission)
            .and_then(|positions| positions.first())
            .map(|position| position.handle)
            .into_iter();
        let restarted = self
            .content_index
            .restarted_inputs
            .get(submission)
            .into_iter()
            .flatten()
            .copied();
        moved
            .chain(restarted)
            .collect::<std::collections::BTreeSet<_>>()
            .into_iter()
            .map(|handle| {
                let input = self.input_at(handle);
                AdmissionInputUndo {
                    position: self.node_list.position(handle),
                    rank: self.node_list.rank(handle),
                    consumption: input.consumption.clone(),
                    restarted_submission: input.restarted_submission.clone(),
                    access_label: input.access_label.clone(),
                }
            })
            .collect()
    }

    /// Prepare the native terminal boundary without mutating exchange or turn state.
    pub fn prepare_terminal_turn(
        &self,
        address: &forge_provider_api::TurnAddress,
        completed: &forge_provider_api::CompletedTurn,
        now_ms: i64,
    ) -> crate::error::Result<Option<TerminalTurn>> {
        self.prepare_terminal_turn_with_compactions(
            address,
            completed,
            now_ms,
            TerminalCompactionPolicy::Preserve,
        )
    }

    /// Prepare terminal evidence and compaction changes under the same provider owner.
    pub fn prepare_terminal_turn_with_compactions(
        &self,
        address: &forge_provider_api::TurnAddress,
        completed: &forge_provider_api::CompletedTurn,
        now_ms: i64,
        compaction_policy: TerminalCompactionPolicy,
    ) -> crate::error::Result<Option<TerminalTurn>> {
        let Some(owned) = self.turn_by_address(address) else {
            return Ok(None);
        };
        let Some(turn) = owned.prepare_completion(completed)? else {
            return Ok(None);
        };
        let result = completed.result();
        let usage = self.metrics.prepare_usage_completion(address, result)?;
        let tool_finishes = self.prepare_turn_tool_finishes(
            &turn.turn_id,
            result.outcome(),
            result.completed_at_ms(),
        );
        let tool_blockers = self
            .metrics
            .active_tool_ids_for_turn(&turn.turn_id)
            .map(str::to_owned)
            .collect();
        let source_node_count = self.source_node_count();
        let compactions = match compaction_policy {
            TerminalCompactionPolicy::Preserve => Vec::new(),
            TerminalCompactionPolicy::UnconfirmThread { observed_at_ms } => self
                .running_compaction_nodes(address.thread_id.as_str())
                .map(|(node, compaction)| TerminalCompaction {
                    node_id: node.id().to_owned(),
                    previous: compaction.clone(),
                    completed_at_ms: observed_at_ms
                        .max(compaction.started_at_ms.unwrap_or(observed_at_ms)),
                })
                .collect(),
        };
        let model_activity_finished_at = std::time::Instant::now();
        let mut model_activity = self
            .turn_by_address(address)
            .and_then(|turn| turn.model_activity.as_ref())
            .cloned();
        let estimated_model_active_ms = model_activity.as_mut().map_or(0, |activity| {
            activity.finish(model_activity_finished_at);
            super::metrics::timing::duration_ms(activity.spans(model_activity_finished_at, false))
        });
        let native_model_active_spans = match result.outcome() {
            forge_provider_api::turn::TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
            } => model_activity
                .as_ref()
                .zip(result.native_tool_waits())
                .and_then(|(activity, waits)| activity.native_spans(waits)),
            _ => None,
        };
        let native_model_active_ms = native_model_active_spans
            .as_ref()
            .map(|spans| super::metrics::timing::duration_ms(spans.iter().copied()));
        Ok(Some(TerminalTurn {
            turn,
            model_activity,
            estimated_model_active_ms,
            native_model_active_spans,
            native_model_active_ms,
            usage,
            tool_finishes,
            tool_blockers,
            elapsed_ms: self.elapsed(now_ms),
            active_compaction: self.compaction_started_at_ms().is_some(),
            compaction_policy,
            compactions,
            observed_at_ms: now_ms,
            tool_instant: self.tool_instant(result.completed_at_ms()),
            clock: self.clock,
            state: self.state(),
            turn_count: self.turn.len(),
            source_node_count,
            source_tail: source_node_count
                .checked_sub(1)
                .and_then(|index| self.source_node(index))
                .map(|node| node.id().to_owned()),
        }))
    }

    /// Verify the retained owner before installing a previously prepared terminal receipt.
    pub fn can_apply_terminal_turn(&self, terminal: &TerminalTurn) -> bool {
        let turn = &terminal.turn;
        let result = turn.completed.result();
        self.clock == terminal.clock
            && self.state() == terminal.state
            && self.compaction_started_at_ms().is_some() == terminal.active_compaction
            && self.can_apply_terminal_compactions(terminal)
            && self.turn.len() == terminal.turn_count
            && self.source_node_count() == terminal.source_node_count
            && terminal
                .source_node_count
                .checked_sub(1)
                .and_then(|index| self.source_node(index))
                .map(ExchangeNode::id)
                == terminal.source_tail.as_deref()
            && self.elapsed(terminal.observed_at_ms) == terminal.elapsed_ms
            && self.tool_instant(result.completed_at_ms()) == terminal.tool_instant
            && self
                .turn_by_address(&turn.address)
                .is_some_and(|existing| existing.can_apply_completion(turn))
            && self.metrics.can_apply_usage_completion(&terminal.usage)
            && self
                .metrics
                .active_tool_ids_for_turn(&turn.turn_id)
                .eq(terminal.tool_blockers.iter().map(String::as_str))
            && self.can_apply_turn_tool_finishes(
                &turn.turn_id,
                result.outcome(),
                &terminal.tool_finishes,
            )
    }

    /// Install the prepared turn, accounting, stream, and tool changes in their original owner.
    pub fn apply_terminal_turn(&mut self, terminal: &TerminalTurn) {
        debug_assert!(self.can_apply_terminal_turn(terminal));
        let turn = &terminal.turn;
        let index = self
            .turn_position(&turn.address)
            .expect("prepared terminal turn owner");
        let usage_changes = self
            .metrics
            .project_usage_completion(&terminal.usage)
            .expect("prepared terminal accounting predecessor");
        self.turn[index].apply_completion(turn);
        self.turn[index].estimated_model_active_ms = terminal.estimated_model_active_ms;
        self.turn[index]
            .native_model_active_spans
            .clone_from(&terminal.native_model_active_spans);
        self.turn[index]
            .model_activity
            .clone_from(&terminal.model_activity);
        for pending in &terminal.compactions {
            let position = self
                .content_node_position(&pending.node_id)
                .expect("prepared compaction node");
            let ExchangeNode::Compaction { compaction, .. } = &mut self.node_list[position] else {
                unreachable!("prepared compaction node kind");
            };
            pending.settle(compaction, turn.completed.result().outcome());
        }
        for id in turn.streaming_message_ids() {
            self.refresh_message_entry(index, id);
        }
        self.apply_turn_tool_finishes(&turn.turn_id, &terminal.tool_finishes);
        for tool in &terminal.tool_blockers {
            self.metrics.block(
                ExchangeMetrics::tool_blocker_id(&turn.turn_id, tool),
                false,
                terminal.elapsed_ms,
            );
        }
        self.turn[index].set_usage(self.metrics.turn_usage(&turn.address));
        for (changed, usage) in usage_changes {
            if let Some(position) = self.turn_position(&changed) {
                self.turn[position].set_usage(usage);
            }
        }
        self.metrics.observe_elapsed(terminal.elapsed_ms);
    }

    fn can_apply_terminal_compactions(&self, terminal: &TerminalTurn) -> bool {
        if matches!(
            terminal.compaction_policy,
            TerminalCompactionPolicy::Preserve
        ) {
            return terminal.compactions.is_empty();
        }
        let mut current = self.running_compaction_nodes(terminal.turn.address.thread_id.as_str());
        for expected in &terminal.compactions {
            let Some((node, compaction)) = current.next() else {
                return false;
            };
            if node.id() != expected.node_id || compaction != &expected.previous {
                return false;
            }
        }
        current.next().is_none()
    }

    fn running_compaction_nodes<'exchange>(
        &'exchange self,
        thread_id: &'exchange str,
    ) -> impl Iterator<
        Item = (
            &'exchange ExchangeNode,
            &'exchange forge_provider_api::Compaction,
        ),
    > {
        self.content_index
            .compactions
            .iter()
            .filter_map(move |position| {
                let node = &self.node_list[position.handle];
                let ExchangeNode::Compaction { compaction, .. } = node else {
                    unreachable!("indexed compaction kind");
                };
                (compaction.thread_id == thread_id
                    && compaction.state == forge_provider_api::CompactionState::Running)
                    .then_some((node, compaction.as_ref()))
            })
    }

    /// Record provider execution, including late start evidence received during cleanup.
    pub fn start_turn(
        &mut self,
        address: forge_provider_api::TurnAddress,
        now_ms: i64,
    ) -> crate::error::Result<()> {
        crate::error::ensure!(
            matches!(
                self.state(),
                ExchangeState::Running | ExchangeState::Finalizing
            ),
            "completed exchange rejects new turns"
        );
        crate::error::ensure!(
            !address.thread_id.as_str().is_empty() && !address.turn_id.as_str().is_empty(),
            "provider turn address is incomplete"
        );
        crate::error::ensure!(
            (address.scope.exchange_id == forge_provider_api::ExchangeId::from(self.id.as_str())
                || self.has_invocation(&address.scope))
                && *address.scope.owner().session_id()
                    == forge_thread_identity::SessionId::from(self.session_id.as_str())
                && address.scope.owner().agent_id().as_str() == self.agent_id
                && !address.scope.turn_id.as_str().is_empty(),
            "provider invocation does not belong to this exchange"
        );
        crate::error::ensure!(
            address.thread_id == address.scope.owner().thread_id()
                && address.turn_id == address.scope.turn_id()?,
            "native turn identity disagrees with original owner"
        );
        if let Some(index) = self.turn_position(&address) {
            crate::error::ensure!(
                self.turn[index].started_at_ms() == now_ms,
                "native start timestamp cannot change"
            );
            return Ok(());
        }
        crate::error::ensure!(
            self.turn
                .last()
                .is_none_or(|turn| turn.state() != crate::turn::TurnState::Running),
            "exchange already has a running provider turn"
        );
        let id = format!("{}:turn:{}", self.id, self.turn.len() + 1);
        self.turn_by_invocation
            .insert(address.scope.clone(), self.turn.len());
        self.content_index.turn.insert(id.clone(), self.turn.len());
        self.turn.push(crate::turn::Turn::new(id, address, now_ms));
        // A requested stop belongs to the turn it stopped; recovery must not read it as the
        // user's intent for a later turn of the same exchange.
        self.cancellation_requested = false;
        self.stop_unrecorded_provider_work = false;
        Ok(())
    }

    /// Restore the exchange after its addressed turn admission failed to commit.
    pub fn restore_native_turn_start(&mut self, start: &NativeTurnStart) {
        let turn = self.turn.pop().expect("recently admitted native turn");
        assert_eq!(turn.provider(), &start.address);
        self.turn_by_invocation.remove(&start.address.scope);
        self.content_index.turn.remove(turn.id());
        self.cancellation_requested = start.previous_cancellation_requested;
        self.stop_unrecorded_provider_work = start.previous_stop_unrecorded_provider_work;
    }

    /// Resolve an execution address without creating work from a late content event.
    pub fn turn_mut(
        &mut self,
        address: &forge_provider_api::TurnAddress,
    ) -> crate::error::Result<&mut crate::turn::Turn> {
        let index = self
            .turn_position(address)
            .ok_or_else(|| crate::error::rejected!("provider event has no admitted turn"))?;
        Ok(&mut self.turn[index])
    }

    /// Reject continuation after the request has reached a terminal outcome.
    pub fn resume(&mut self, now_ms: i64) -> crate::error::Result<()> {
        crate::error::ensure!(
            self.state() == ExchangeState::Running,
            "completed exchange cannot resume"
        );
        self.collection = None;
        self.set_awaiting_input(self.elicitation().is_some());
        if self.metrics.awaiting_user() {
            self.metrics.user_wait_resume = true;
        } else {
            self.clock.resume(now_ms);
        }
        Ok(())
    }

    /// Resume a recorded required tool answer, rejecting foreign, unresolved, or interrupted work.
    pub fn continue_required_question(
        &mut self,
        question: &crate::question::QuestionRecord,
        now_ms: i64,
    ) -> crate::error::Result<()> {
        crate::error::ensure!(
            question.exchange_id == self.id
                && question.requirement == crate::question::QuestionRequirement::Required
                && question.delivery == crate::question::QuestionDelivery::ToolResult
                && matches!(
                    question.resolution,
                    crate::question::QuestionResolution::Answered { .. }
                ),
            "required answer does not authorize this exchange"
        );
        crate::error::ensure!(
            self.state() == ExchangeState::Running
                && self
                    .turn
                    .iter()
                    .all(|turn| turn.state() != crate::turn::TurnState::Running),
            "required answer cannot resume interrupted or active native work"
        );
        self.phase = super::ExchangePhase::Running;
        self.finalization_error = None;
        self.resume(now_ms)
    }

    /// Resume collected check evidence without replacing the request or reviving cancellation.
    #[cfg(any(test, feature = "test-fixtures"))]
    pub fn continue_check_result(&mut self, now_ms: i64) -> crate::error::Result<()> {
        crate::error::ensure!(
            matches!(
                self.state(),
                ExchangeState::Complete | ExchangeState::Running
            ) && self.disposition() == HistoryDisposition::Current
                && self
                    .turn
                    .iter()
                    .all(|turn| turn.state() != crate::turn::TurnState::Running),
            "check completion requires its current settled exchange"
        );
        self.phase = super::ExchangePhase::Running;
        self.finalization_error = None;
        self.resume(now_ms)
    }

    /// Preserve the exchange and settle interrupted turns before a policy restart.
    pub fn pause_for_restart(&mut self, now_ms: i64) -> crate::error::Result<()> {
        crate::error::ensure!(
            self.state() == ExchangeState::Running,
            "only an open exchange can pause for restart"
        );
        self.settle_running_turns(ExchangeOutcome::Interrupted, now_ms)?;
        self.settle_tools(now_ms);
        // The restarted provider cannot report what the interrupted invocation consumed.
        self.close_input_consumption();
        self.pause(now_ms);
        self.metrics.settle(self.elapsed(now_ms));
        Ok(())
    }

    /// Report a Harness-authored continuation in which the model produced nothing visible.
    ///
    /// A continuation stopped before its provider answered has only its opening notice and an
    /// empty heading, so closing it would record a row with no content. Exchanges that a user
    /// prompt or a task start opened carry input of their own and never qualify.
    pub fn is_output_free_continuation(&self) -> bool {
        matches!(
            self.opening,
            super::ExchangeOpening::TaskContinuation { .. }
        ) && self.is_output_free()
    }

    /// Report a Harness-authored task exchange that settled without showing anything beneath
    /// its notice.
    ///
    /// A task start or continuation paused before its provider answered, then closed when the
    /// task resumed in a new exchange, has nothing for its heading to summarize. Turn errors are
    /// output too, and failed or interrupted outcomes say something the notice does not.
    pub fn is_settled_output_free_task_notice(&self) -> bool {
        matches!(
            self.opening,
            super::ExchangeOpening::TaskStarted { .. }
                | super::ExchangeOpening::TaskContinuation { .. }
        ) && matches!(
            self.state(),
            ExchangeState::Complete | ExchangeState::Cancelled
        ) && !self.cancellation_requested
            && self.turn.iter().all(|turn| turn.errors().is_empty())
            && self.is_output_free()
    }

    /// Report an exchange in which the model produced nothing visible.
    ///
    /// Every visible item, from model text and reasoning to questions, steering input, and
    /// timeline events, is a node; tool calls and check runs live on commentary entries; host
    /// edits change files. Two message nodes show nothing: the provider's echo of a Harness
    /// instruction, which the opening notice already stands for, and reasoning without text,
    /// which only times hidden thinking.
    fn is_output_free(&self) -> bool {
        let invisible = |turn_id: &str, message_id: &str| {
            self.turn
                .iter()
                .filter(|turn| turn.id() == turn_id)
                .flat_map(|turn| turn.messages())
                .find(|message| message.id() == message_id)
                .is_some_and(|message| match message.kind() {
                    crate::turn::MessageKind::User => true,
                    crate::turn::MessageKind::Reasoning
                    | crate::turn::MessageKind::ReasoningSummary => message.text.trim().is_empty(),
                    crate::turn::MessageKind::Assistant | crate::turn::MessageKind::Unknown => {
                        false
                    }
                })
        };
        self.node_list.iter().all(|node| match node {
            super::ExchangeNode::TurnContent {
                turn_id,
                item: crate::turn::TurnItem::Message { id },
                ..
            } => invisible(turn_id, id),
            _ => false,
        }) && self.host_file_changes.is_empty()
            && self.entry.iter().all(|entry| match entry {
                super::ExchangeEntry::Commentary { commentary } => {
                    commentary.tool.is_empty() && commentary.check.is_empty()
                }
                _ => false,
            })
            && self.turn.iter().all(|turn| {
                turn.items()
                    .iter()
                    .all(|item| matches!(item, crate::turn::TurnItem::Message { .. }))
            })
    }

    /// Report an open exchange whose execution is paused with no provider turn still running.
    ///
    /// Collection leaves this state after [`Self::pause_for_restart`]. Only a continuation
    /// selected for that exact exchange or a later admission closes it.
    pub fn is_waiting(&self) -> bool {
        self.state() == ExchangeState::Running
            && self.execution_started_at_ms().is_none()
            && self
                .turn
                .iter()
                .all(|turn| turn.state() != crate::turn::TurnState::Running)
    }

    /// Return accumulated execution time without allowing terminal history to tick.
    pub fn elapsed(&self, now_ms: i64) -> u64 {
        if self.state() == ExchangeState::Running {
            self.clock.elapsed(now_ms)
        } else {
            self.clock.duration_ms()
        }
    }

    /// Read the clock that tool timers share with the Working timer.
    ///
    /// While the exchange runs this is its active execution clock, so approval and input
    /// waits pause tool time exactly as they pause Working. After settlement it continues
    /// in wall time from the frozen duration, so background commands keep counting.
    pub fn tool_instant(&self, now_ms: i64) -> crate::turn::ToolInstant {
        self.tool_clock().instant(now_ms)
    }

    pub fn tool_clock(&self) -> super::ToolClock {
        super::ToolClock {
            clock: self.clock,
            running: self.state() == ExchangeState::Running,
            completed_at_ms: self.completed_at_ms(),
        }
    }

    /// Resolves lifecycle ownership without treating a stopped clock as a task pause.
    pub fn activity(&self) -> ExchangeActivity {
        if self.state() != ExchangeState::Running {
            return ExchangeActivity::Settled;
        }
        if self.execution_started_at_ms().is_none()
            && !self.metrics.user_wait_resume
            && self.turn.last().is_some_and(|turn| {
                matches!(
                    turn.state(),
                    crate::turn::TurnState::Finished {
                        outcome: crate::turn::TurnOutcome::Interrupted
                    }
                )
            })
        {
            return ExchangeActivity::Paused;
        }
        if self.metrics.awaiting_approval() {
            return ExchangeActivity::AwaitingApproval;
        }
        if self.metrics.awaiting_answer()
            || self.execution_started_at_ms().is_none()
                && (self.awaiting_input() || self.elicitation().is_some())
        {
            return ExchangeActivity::AwaitingInput;
        }
        if let Some(started_at_ms) = self.compaction_started_at_ms() {
            return ExchangeActivity::Compacting { started_at_ms };
        }
        if self.metrics.waiting_for_agent() {
            return ExchangeActivity::WaitingForAgent;
        }
        ExchangeActivity::Active
    }

    /// Returns the independently active provider compaction, including after exchange completion.
    pub fn compaction_started_at_ms(&self) -> Option<i64> {
        self.compactions().rev().find_map(|compaction| {
            (compaction.state == forge_provider_api::CompactionState::Running)
                .then(|| compaction.started_at_ms.unwrap_or(self.created_at_ms))
        })
    }

    pub fn compactions(&self) -> impl DoubleEndedIterator<Item = &forge_provider_api::Compaction> {
        self.content_index.compactions.iter().map(|position| {
            let ExchangeNode::Compaction { compaction, .. } = &self.node_list[position.handle]
            else {
                unreachable!("indexed compaction");
            };
            compaction.as_ref()
        })
    }

    /// Suspends execution while the user decides or answers, and accounts for other non-model
    /// activity.
    ///
    /// An approval and a question a running tool waits on both stop the clock, so neither the
    /// heading, the status, nor a tool's duration counts the user's time. The clock resumes when
    /// the last such wait ends, if it was running when the first began.
    pub fn observe_blocker(&mut self, id: String, running: bool, now_ms: i64) {
        let user_wait = crate::metrics::UserWait::of(&id).is_some();
        if user_wait && running && !self.metrics.awaiting_user() {
            let resume = self.execution_started_at_ms().is_some();
            self.pause(now_ms);
            self.metrics.user_wait_resume = resume;
        }
        self.metrics.block(id, running, self.elapsed(now_ms));
        if user_wait && !running && !self.metrics.awaiting_user() {
            let resume = std::mem::take(&mut self.metrics.user_wait_resume);
            if resume
                && self.collection.is_none()
                && self.state() == ExchangeState::Running
                && !self.awaiting_input()
                && self.elicitation().is_none()
            {
                self.clock = crate::ExchangeClock::Running {
                    elapsed_ms: self.duration_ms(),
                    started_at_ms: now_ms,
                };
            }
        }
    }

    /// Retain one exact terminal approval decision, including on history reopen.
    pub fn retain_approval_terminal(
        &mut self,
        event: &crate::approval::PermissionApprovalEvent,
    ) -> crate::error::Result<bool> {
        let id = event.request_id().as_str();
        if let Some(&position) = self.content_index.approval_resolution.get(id) {
            crate::error::ensure!(
                &self.approval_resolution[position] == event,
                "permission terminal resolution cannot change"
            );
            return Ok(false);
        }
        self.content_index
            .approval_resolution
            .insert(id.to_owned(), self.approval_resolution.len());
        self.approval_resolution.push(event.clone());
        Ok(true)
    }

    /// Commit one approval wait or resolution, rolling back the clock and receipt on failure.
    pub fn commit_approval_observation<E: From<crate::error::ExchangeError>>(
        &mut self,
        scope: &forge_provider_api::EventScope,
        event: &crate::approval::PermissionApprovalEvent,
        now_ms: i64,
        commit: impl FnOnce(&Self, &ApprovalObservationEdit) -> crate::error::Result<(), E>,
    ) -> crate::error::Result<Option<ApprovalObservationEdit>, E> {
        let pending = event.is_requested();
        if !pending && !self.owns_scope(scope) {
            return Ok(None);
        }
        let id = event.request_id().as_str();
        let blocker = UserWait::Approval.blocker(id);
        let edit = ApprovalObservationEdit {
            clock: self.clock,
            wait: self.metrics.wait_blocker_state(&blocker),
            terminal_count: self.approval_resolution.len(),
        };
        let duplicate = if pending {
            edit.wait.waiting || self.content_index.approval_resolution.contains_key(id)
        } else {
            !self.retain_approval_terminal(event)?
        };
        if duplicate {
            return Ok(None);
        }
        self.observe_blocker(blocker.clone(), pending, now_ms);
        if let Err(error) = commit(self, &edit) {
            self.clock = edit.clock;
            self.metrics.restore_wait_blocker(&blocker, edit.wait);
            if !pending {
                self.approval_resolution.pop();
                self.content_index.approval_resolution.remove(id);
            }
            return Err(error);
        }
        Ok(Some(edit))
    }

    /// Apply the committed approval edit while preserving the retained history owner.
    pub fn project_approval_observation(
        &mut self,
        source: &Self,
        event: &crate::approval::PermissionApprovalEvent,
        previous: &ApprovalObservationEdit,
    ) -> bool {
        let id = event.request_id().as_str();
        if self.clock != previous.clock
            || self.approval_resolution.len() != previous.terminal_count
            || self.content_index.approval_resolution.contains_key(id)
        {
            return false;
        }
        let blocker = UserWait::Approval.blocker(id);
        if !self.metrics.project_wait_blocker(
            &blocker,
            previous.wait,
            source.metrics.wait_blocker_state(&blocker),
        ) {
            return false;
        }
        self.clock = source.clock;
        if !event.is_requested() {
            self.content_index
                .approval_resolution
                .insert(id.to_owned(), self.approval_resolution.len());
            self.approval_resolution.push(event.clone());
        }
        true
    }

    /// Commit a child-wait boundary and restore its occupancy on a write failure.
    pub fn commit_agent_wait<E: From<crate::error::ExchangeError>>(
        &mut self,
        waiting: bool,
        now_ms: i64,
        commit: impl FnOnce(&Self, WaitBlockerState) -> crate::error::Result<(), E>,
    ) -> crate::error::Result<Option<WaitBlockerState>, E> {
        let previous = self.metrics.agent_wait_state();
        if previous.waiting == waiting {
            return Ok(None);
        }
        self.observe_blocker("agent_wait".into(), waiting, now_ms);
        if let Err(error) = commit(self, previous) {
            self.metrics.restore_wait_blocker("agent_wait", previous);
            return Err(error);
        }
        Ok(Some(previous))
    }

    /// Commit an answer-wait transition, restoring the live clock and waits on failure.
    pub fn commit_question_waits<E: From<crate::error::ExchangeError>>(
        &mut self,
        waiting: &std::collections::BTreeSet<String>,
        now_ms: i64,
        commit: impl FnOnce(
            &Self,
            super::ExchangeClock,
            &[String],
            usize,
        ) -> crate::error::Result<(), E>,
    ) -> crate::error::Result<bool, E> {
        let previous = self
            .metrics
            .awaited_questions()
            .map(str::to_owned)
            .collect::<Vec<_>>();
        let clock = self.clock;
        let (_, blocker_count) = self.metrics.activity_counts();
        let elapsed = self.metrics.observed_elapsed_ms;
        let blocked_duration = self.metrics.blocked_duration_ms;
        let blocked_started = self.metrics.blocked_started_ms;
        let resume = self.metrics.user_wait_resume;
        if !self.observe_question_waits(waiting, now_ms) {
            return Ok(false);
        }
        if let Err(error) = commit(self, clock, &previous, blocker_count) {
            self.metrics.replace_question_waits(
                waiting.iter().map(String::as_str),
                previous.iter().map(String::as_str),
            );
            self.clock = clock;
            self.metrics.observed_elapsed_ms = elapsed;
            self.metrics.blocked_duration_ms = blocked_duration;
            self.metrics.blocked_started_ms = blocked_started;
            self.metrics.user_wait_resume = resume;
            return Err(error);
        }
        Ok(true)
    }

    /// Match this exchange's answer waits to the questions its running tools wait on.
    ///
    /// Returns whether any wait began or ended.
    pub fn observe_question_waits(
        &mut self,
        waiting: &std::collections::BTreeSet<String>,
        now_ms: i64,
    ) -> bool {
        use crate::metrics::UserWait;
        let ended = self
            .metrics
            .awaited_questions()
            .filter(|question| !waiting.contains(*question))
            .map(str::to_owned)
            .collect::<Vec<_>>();
        let began = waiting
            .iter()
            .filter(|question| {
                !self
                    .metrics
                    .awaited_questions()
                    .any(|open| open == *question)
            })
            .cloned()
            .collect::<Vec<_>>();
        let changed = !ended.is_empty() || !began.is_empty();
        for question in began {
            self.observe_blocker(UserWait::Answer.blocker(&question), true, now_ms);
        }
        for question in ended {
            self.observe_blocker(UserWait::Answer.blocker(&question), false, now_ms);
        }
        changed
    }

    /// Freeze the active interval before waiting for user input or finalization.
    pub fn pause(&mut self, now_ms: i64) {
        self.metrics.user_wait_resume = false;
        self.clock.pause(now_ms);
    }

    /// Mark restored history without erasing the original execution outcome.
    pub fn set_disposition(&mut self, disposition: HistoryDisposition) -> crate::error::Result<()> {
        self.phase.set_disposition(disposition)
    }

    /// Settle provider turns whose native terminal will not arrive with the exchange outcome.
    ///
    /// Collection that closes the observation stream can drop a turn's terminal event. Failure
    /// finalization settles those turns before its checkpoint, which requires terminal native work.
    pub fn settle_running_turns(
        &mut self,
        outcome: ExchangeOutcome,
        now_ms: i64,
    ) -> crate::error::Result<()> {
        self.settle_running_turns_with(outcome, now_ms, None)
    }

    fn settle_running_turns_with(
        &mut self,
        outcome: ExchangeOutcome,
        now_ms: i64,
        mut undo: Option<&mut Vec<TurnSettlement>>,
    ) -> crate::error::Result<()> {
        for index in 0..self.turn.len() {
            let turn = &mut self.turn[index];
            if turn.state() == crate::turn::TurnState::Running {
                crate::error::ensure!(
                    outcome != ExchangeOutcome::Complete,
                    "exchange completion requires settled provider turns"
                );
                let streaming: Vec<_> = turn.streaming_message_ids().map(str::to_owned).collect();
                let outcome = match outcome {
                    ExchangeOutcome::Cancelled | ExchangeOutcome::Interrupted => {
                        crate::turn::TurnOutcome::Interrupted
                    }
                    ExchangeOutcome::Failed => crate::turn::TurnOutcome::Failed {
                        error: forge_provider_api::ProviderFailure::new(
                            forge_provider_api::ProviderOperation::TurnStart,
                            forge_provider_api::ProviderFailureKind::Unknown,
                        )
                        .at_phase(
                            forge_provider_api::ProviderPhase::Observation,
                            forge_provider_api::FailureDisposition::Uncertain,
                        ),
                        retry: forge_provider_api::turn::RetryDecision::NotAllowed,
                    },
                    ExchangeOutcome::Complete => {
                        unreachable!("running turn rejects normal settlement")
                    }
                };
                let previous = if undo.is_some() {
                    Some(turn.stage_finish(outcome, now_ms))
                } else {
                    turn.finish(outcome, now_ms)?;
                    None
                };
                for id in &streaming {
                    self.refresh_message_entry(index, id);
                }
                if let Some((undo, previous)) = undo.as_deref_mut().zip(previous) {
                    undo.push(TurnSettlement {
                        index,
                        streaming,
                        previous,
                    });
                }
            }
        }
        Ok(())
    }

    /// Settle every execution segment before publishing the terminal outcome.
    pub fn finish(&mut self, outcome: ExchangeOutcome, now_ms: i64) -> crate::error::Result<()> {
        self.provider_retry = None;
        if matches!(self.phase, super::ExchangePhase::Finished(_)) {
            crate::error::ensure!(
                self.state() == outcome.state(),
                "completed exchange outcome cannot change"
            );
            return Ok(());
        }
        self.settle_running_turns(outcome, now_ms)?;
        self.settle_tools(now_ms);
        self.settle_input_consumption();
        self.pause(now_ms);
        self.metrics.settle(self.elapsed(now_ms));
        self.phase.complete(outcome, now_ms);
        self.collection = None;
        self.set_awaiting_input(false);
        Ok(())
    }

    /// Commit terminal state in place and restore the changed records on failure.
    pub fn commit_finish<T, E: From<crate::error::ExchangeError>>(
        &mut self,
        outcome: ExchangeOutcome,
        now_ms: i64,
        commit: impl FnOnce(&Exchange, Option<CheckpointSettlement<'_>>) -> crate::error::Result<T, E>,
    ) -> crate::error::Result<T, E> {
        self.commit_finish_with(outcome, now_ms, |exchange, undo| {
            commit(exchange, undo.receipt(exchange))
        })
    }

    /// Commit Stop with only the turn and message edits that it staged.
    pub fn commit_stop<T, E: From<crate::error::ExchangeError>>(
        &mut self,
        now_ms: i64,
        commit: impl FnOnce(&Exchange, StopSettlement<'_>) -> crate::error::Result<T, E>,
    ) -> crate::error::Result<T, E> {
        self.commit_finish_with(ExchangeOutcome::Cancelled, now_ms, |exchange, undo| {
            let turns = match undo {
                ExchangeFinishUndo::AlreadyFinished(_) => &[],
                ExchangeFinishUndo::Staged(staged) => staged.turns.as_slice(),
            };
            commit(exchange, StopSettlement { exchange, turns })
        })
    }

    fn commit_finish_with<T, E: From<crate::error::ExchangeError>>(
        &mut self,
        outcome: ExchangeOutcome,
        now_ms: i64,
        commit: impl FnOnce(&Exchange, &ExchangeFinishUndo) -> crate::error::Result<T, E>,
    ) -> crate::error::Result<T, E> {
        let undo = self.stage_finish(outcome, now_ms)?;
        let result = commit(self, &undo);
        if result.is_err() {
            undo.restore(self);
        }
        result
    }

    fn stage_finish(
        &mut self,
        outcome: ExchangeOutcome,
        now_ms: i64,
    ) -> crate::error::Result<ExchangeFinishUndo> {
        if self.is_finished() {
            crate::error::ensure!(
                self.state() == outcome.state(),
                "completed exchange outcome cannot change"
            );
            return Ok(ExchangeFinishUndo::AlreadyFinished(
                self.provider_retry.take(),
            ));
        }

        // Settle execution before freezing the tool clock and changing the exchange phase.
        let entry = self.message_entry_settlement();
        let mut turns = Vec::new();
        self.settle_running_turns_with(outcome, now_ms, Some(&mut turns))?;
        let tools = self.stage_tool_settlement(now_ms);
        let collection = self.collection.take();
        let mut input = Vec::new();
        self.settle_inputs(|index, consumption| input.push((index, consumption)));
        let mut phase = self.phase.clone();
        phase.complete(outcome, now_ms);
        let previous = self.stage_exchange_settlement(phase, now_ms);
        Ok(ExchangeFinishUndo::Staged(Box::new(StagedExchangeFinish {
            previous,
            entry,
            turns,
            tools,
            collection,
            input,
        })))
    }

    fn stage_exchange_settlement(
        &mut self,
        phase: super::ExchangePhase,
        now_ms: i64,
    ) -> ExchangeSettlementUndo {
        let clock = self.clock;
        self.clock.pause(now_ms);
        let previous = ExchangeSettlementUndo {
            phase: self.phase.clone(),
            clock,
            waiting: self.awaiting_input(),
            retry: self.provider_retry.take(),
            activity: self.metrics.stage_settlement(self.elapsed(now_ms)),
        };
        self.phase = phase;
        self.set_awaiting_input(false);
        previous
    }

    fn restore_exchange_settlement(&mut self, previous: ExchangeSettlementUndo) {
        self.phase = previous.phase;
        self.clock = previous.clock;
        self.set_awaiting_input(previous.waiting);
        self.provider_retry = previous.retry;
        self.metrics.restore_activity(previous.activity);
    }

    fn checkpoint_settlement<'a>(
        &'a self,
        previous: &'a ExchangeSettlementUndo,
        collection: Option<ExchangeCollection>,
        input: &'a [(SourcePosition, InputConsumption)],
    ) -> Option<CheckpointSettlement<'a>> {
        self.turn.last()?.completed()?;
        let (active_tool_count, _) = previous.activity.counts();
        let preserves_active_tools = active_tool_count == 0
            || self
                .running_tools()
                .filter(|(turn, item, _)| previous.activity.has_tool(turn.id(), item.as_str()))
                .count()
                == active_tool_count;
        preserves_active_tools.then_some(CheckpointSettlement {
            phase: &previous.phase,
            clock: previous.clock,
            collection,
            waiting: previous.waiting,
            input,
            activity: &previous.activity,
            retry: previous.retry.as_ref(),
        })
    }

    /// Apply only the lifecycle and records that changed during committed managed cleanup.
    pub fn project_child_settlement(
        &mut self,
        source: &Exchange,
        previous: &ChildSettlementProjection,
    ) -> crate::error::Result<bool> {
        let Some(completed_at_ms) = source.completed_at_ms().filter(|_| source.is_finished())
        else {
            return Ok(false);
        };
        let count = source.source_node_count();
        if self.id != source.id
            || self.agent_id != source.agent_id
            || self.session_id != source.session_id
            || self.phase != previous.phase
            || self.clock != previous.clock
            || self.collection != previous.collection
            || self.awaiting_input() != previous.waiting
            || self.finalization_error != previous.finalization_error
            || self.provider_retry != previous.retry
            || self.cancellation_requested
            || source.cancellation_requested
            || !previous.activity.matches(&self.metrics)
            || self.turn.len() != source.turn.len()
            || self
                .turn
                .last()
                .map(|turn| (turn.id(), turn.provider(), turn.completed()))
                != source
                    .turn
                    .last()
                    .map(|turn| (turn.id(), turn.provider(), turn.completed()))
            || self.source_node_count() != count
            || count.checked_sub(1).is_some_and(|tail| {
                self.source_node(tail).map(ExchangeNode::id)
                    != source.source_node(tail).map(ExchangeNode::id)
            })
            || self.content_index.awaiting_input.len() != previous.input.len()
            || previous.input.iter().any(|(id, consumption)| {
                self.input_node(id)
                    .is_none_or(|input| input.consumption != *consumption)
            })
        {
            return Ok(false);
        }
        let file_changes = previous
            .file_edit
            .iter()
            .map(|edit| source.host_file_changes.get(edit.position()).cloned())
            .collect::<Option<Vec<_>>>();
        let Some(file_changes) = file_changes else {
            return Ok(false);
        };
        if !self.project_observed_file_changes(previous.file_count, &file_changes)? {
            return Ok(false);
        }
        self.settle_input_consumption();
        self.clock = source.clock;
        self.metrics.settle(self.elapsed(completed_at_ms));
        self.phase = source.phase.clone();
        self.collection = source.collection;
        self.finalization_error
            .clone_from(&source.finalization_error);
        self.provider_retry = None;
        self.set_awaiting_input(source.awaiting_input());
        Ok(true)
    }

    /// Preserve provider delegations, including in-flight work observed during cleanup.
    pub fn append_delegation(
        &mut self,
        run_id: &str,
        operation_id: &str,
        task: &str,
        now_ms: i64,
    ) -> crate::error::Result<bool> {
        crate::error::ensure!(
            matches!(
                self.state(),
                ExchangeState::Running | ExchangeState::Finalizing
            ),
            "delegation requires a current running exchange"
        );
        let delegation_id = Delegation::reference_id(&self.id, run_id, operation_id);
        if let Some(position) = self.content_node_position(&delegation_id) {
            crate::error::ensure!(
                matches!(
                    &self.node_list[position],
                    ExchangeNode::AgentReference { .. }
                ),
                "delegation identity belongs to another content kind"
            );
            return Ok(false);
        }
        self.append_content_node(ExchangeNode::AgentReference {
            agent: Delegation {
                id: delegation_id,
                child_agent_id: run_id.to_owned(),
                child_exchange_id: uuid::Uuid::new_v4().to_string(),
                parent_exchange_id: self.id.clone(),
                parent_turn_id: self
                    .turn
                    .iter()
                    .rev()
                    .find(|turn| turn.state() == crate::turn::TurnState::Running)
                    .map(|turn| turn.id().to_owned()),
                task: task.to_owned(),
                created_at_ms: now_ms,
            },
        });
        Ok(true)
    }

    /// Append one acknowledged steering prompt at the current timeline tail.
    pub fn append_input(
        &mut self,
        intent: InputIntent,
        text: String,
        now_ms: i64,
    ) -> crate::error::Result<&ExchangeInput> {
        self.record_input(InputAppend::User, None, None, intent, text, None, now_ms)
    }

    /// Prepare an unsent steer without inventing a native delivery receipt.
    pub fn prepare_unsent_steer(
        &self,
        message: &crate::input::InputMessage,
        attachments: Vec<crate::input::InputAttachment>,
        now_ms: i64,
    ) -> crate::error::Result<ExchangeInput> {
        crate::error::ensure!(
            self.is_waiting() && message.is_pending_steering(),
            "steering transfer lost its parked exchange or pending input"
        );
        crate::error::ensure!(
            !self.has_content_node(&message.id),
            "steering identity already retained"
        );
        Ok(ExchangeInput {
            saved_steer_id: None,
            access_label: None,
            id: message.id.clone(),
            text: message.text.clone(),
            created_at_ms: now_ms,
            intent: InputIntent::user_text(message.text.clone()),
            question: None,
            adopted_attachments: Some(attachments),
            steering_attachments: Vec::new(),
            submission_id: None,
            restarted_submission: None,
            consumption: InputConsumption::Unconfirmed,
        })
    }

    /// Retain accepted native input while its original exchange is still settling.
    ///
    /// Acknowledgement proves only that the provider owns the input. Tracked steering therefore
    /// waits as [`InputConsumption::AwaitingConsumption`] until its native echo reports the
    /// position where the provider consumed it. An echo that arrived first left an ordering
    /// anchor, which this acknowledgement replaces with a consumed row at that position.
    #[cfg(any(test, feature = "test-fixtures"))]
    pub fn append_acknowledged_input(
        &mut self,
        invocation: &forge_provider_api::InvocationScope,
        id: Option<String>,
        submission_id: Option<forge_provider_api::SubmissionId>,
        intent: InputIntent,
        text: String,
        now_ms: i64,
    ) -> crate::error::Result<ExchangeInput> {
        self.record_input(
            InputAppend::Acknowledged(invocation.clone()),
            id,
            submission_id,
            intent,
            text,
            None,
            now_ms,
        )
        .cloned()
    }

    /// Restore a normalized steering row with its retained consumption state.
    pub fn restore_retained_steering(
        &mut self,
        saved_steer_id: i64,
        id: String,
        text: String,
        consumption: InputConsumption,
        now_ms: i64,
        access_label: Option<String>,
    ) {
        self.append_content_node(ExchangeNode::ExchangeInput {
            prompt: ExchangeInput {
                saved_steer_id: Some(saved_steer_id),
                access_label,
                intent: InputIntent::user_text(text.clone()),
                text,
                id,
                consumption,
                created_at_ms: now_ms,
                question: None,
                adopted_attachments: None,
                steering_attachments: Vec::new(),
                submission_id: None,
                restarted_submission: None,
            },
        });
    }

    /// Locate an accepted fallback prompt while recovering its original exchange.
    pub fn prepare_recovered_dispatch(
        &self,
        invocation: &forge_provider_api::InvocationScope,
        id: String,
        submission: forge_provider_api::SubmissionId,
        text: String,
        now_ms: i64,
    ) -> crate::error::Result<PreparedInput> {
        self.prepare_input(
            InputAppend::RecoveredPrompt(invocation.clone()),
            Some(id),
            Some(submission),
            InputIntent::user_text(text.clone()),
            text,
            None,
            now_ms,
        )
    }

    /// Prepare a persisted steer carried as a prelude into this invocation.
    pub fn prepare_pending_steer(
        &self,
        invocation: &forge_provider_api::InvocationScope,
        id: String,
        input: &crate::input::ProviderInput,
        now_ms: i64,
    ) -> crate::error::Result<PreparedInput> {
        let text = input.text();
        self.prepare_input(
            InputAppend::RecoveredPrompt(invocation.clone()),
            Some(id),
            None,
            InputIntent::user_text(text.clone()),
            text,
            None,
            now_ms,
        )
    }

    /// Record accepted input that the provider received as the prompt of `invocation`.
    ///
    /// A steer the provider refused before dispatch is resent as the next invocation's prompt.
    /// The model reads that prompt when its turn starts. Mark it consumed on acceptance and
    /// place it before the turn's content, even when the acknowledgement follows streaming
    /// output. An earlier echo is consumed once at the same turn boundary.
    #[cfg(any(test, feature = "test-fixtures"))]
    pub fn append_dispatched_input(
        &mut self,
        invocation: &forge_provider_api::InvocationScope,
        id: Option<String>,
        submission_id: Option<forge_provider_api::SubmissionId>,
        intent: InputIntent,
        text: String,
        now_ms: i64,
    ) -> crate::error::Result<ExchangeInput> {
        self.record_input(
            InputAppend::Dispatched(invocation.clone()),
            id,
            submission_id,
            intent,
            text,
            None,
            now_ms,
        )
        .cloned()
    }

    /// Validate an accepted receipt and locate its source placement before persistence.
    ///
    /// Steering waits for its native echo. An accepted turn prompt is already consumed and
    /// belongs before output from the invocation it started.
    #[allow(clippy::too_many_arguments)]
    pub fn prepare_accepted_input(
        &self,
        invocation: &forge_provider_api::InvocationScope,
        id: String,
        submission: forge_provider_api::SubmissionId,
        intent: InputIntent,
        text: String,
        delivery: crate::input::AcceptedInputDelivery,
        now_ms: i64,
    ) -> crate::error::Result<PreparedInput> {
        use crate::input::AcceptedInputDelivery;
        let admission = match delivery {
            AcceptedInputDelivery::Steering => InputAppend::Acknowledged(invocation.clone()),
            AcceptedInputDelivery::TurnPrompt => InputAppend::Dispatched(invocation.clone()),
        };
        self.prepare_input(
            admission,
            Some(id),
            Some(submission),
            intent,
            text,
            None,
            now_ms,
        )
    }

    /// Resolve the retained predecessor and successor for a prepared input.
    pub fn accepted_input_source_edit<'exchange>(
        &'exchange self,
        input: &PreparedInput,
    ) -> Option<AcceptedInputSourceEdit<'exchange>> {
        match &input.0 {
            PreparedInputRecord::New { placement, .. } => Some(self.input_source_edit(placement)),
            PreparedInputRecord::Existing(_) => None,
        }
    }

    fn input_source_edit(&self, placement: &InputPlacement) -> AcceptedInputSourceEdit<'_> {
        let node_id = |position| self.source_node(position).map(ExchangeNode::id);
        let gap_at = |position: usize| InputSourceGap {
            previous: position.checked_sub(1).and_then(node_id),
            next: node_id(position),
        };
        let source_position = |handle| self.source_boundary(self.node_list.rank(handle));
        let destination = placement.before.map(source_position).map(gap_at);
        if let Some(handle) = placement.anchor {
            let position = source_position(handle);
            let node = &self.node_list[handle];
            let anchor = InputSourceAnchor {
                node,
                adjacent: InputSourceGap {
                    previous: position.checked_sub(1).and_then(node_id),
                    next: node_id(position + 1),
                },
            };
            return AcceptedInputSourceEdit::Replace {
                anchor,
                destination,
            };
        }
        AcceptedInputSourceEdit::Insert(
            destination.unwrap_or_else(|| gap_at(self.source_node_count())),
        )
    }

    /// Install a prepared input after persistence and borrow the retained record.
    pub fn apply_prepared_input(&mut self, input: PreparedInput) -> &ExchangeInput {
        let handle = match input.0 {
            PreparedInputRecord::New { prompt, placement } => self.place_admitted_input(
                ExchangeNode::ExchangeInput { prompt },
                placement.anchor,
                placement.before,
            ),
            PreparedInputRecord::Existing(handle) => handle,
        };
        self.input_at(handle)
    }

    /// Apply a committed acknowledgement through its verified retained source placement.
    pub fn project_accepted_input(
        &mut self,
        source: &Self,
        input_id: &str,
        scope: &forge_provider_api::InvocationScope,
        committed: &CommittedInputPlacement,
    ) -> Option<ProjectedInput> {
        let prompt = source.input_node(input_id)?;
        let check_result = prompt.is_check_result();
        if self.has_content_node(input_id)
            || scope.exchange_id.as_str() != self.id
            || scope.owner().session_id().as_str() != self.session_id
            || scope.owner().agent_id().as_str() != self.agent_id
            || !(check_result
                || matches!(
                    &prompt.intent,
                    InputIntent::User {
                        content: crate::input::UserInputContent::UserText { .. }
                    }
                ))
            || !(prompt.consumption.is_consumed() || prompt.is_awaiting_consumption())
            || matches!(
                &prompt.consumption,
                InputConsumption::AwaitingConsumption { invocation } if invocation != scope
            )
        {
            return None;
        }
        let (anchor, gap) = match committed {
            CommittedInputPlacement::Insert(gap)
                if self.source_node_count().checked_add(1) == Some(source.source_node_count()) =>
            {
                (None, Some(gap))
            }
            CommittedInputPlacement::Replace {
                anchor,
                destination,
                ..
            } if prompt.consumption.is_consumed()
                && self.source_node_count() == source.source_node_count()
                && !source.has_content_node(anchor) =>
            {
                let handle = self.content_node_handle(anchor)?;
                let (invocation, submission) =
                    self.consumption_anchor_submission(&self.node_list[handle])?;
                if invocation != scope || prompt.submission_id.as_ref() != Some(submission) {
                    return None;
                }
                (Some(handle), destination.as_ref())
            }
            _ => return None,
        };
        let before = match gap.and_then(|gap| gap.next.as_deref()) {
            Some(id) => Some(self.content_node_handle(id)?),
            None => None,
        };
        let placement = InputPlacement { anchor, before };
        if !committed.matches(self.input_source_edit(&placement)) {
            return None;
        }
        let projection = if check_result {
            let delivery = &source.node_list[source.input_handle(input_id)?];
            ProjectedInput::CheckResult {
                layout_changed: anchor.is_some()
                    || source.check_delivery_changes_previous_boundary(delivery)
                    || source
                        .check_result_dependents(delivery)
                        .into_iter()
                        .any(|dependent| {
                            self.check_dependency_state(dependent.id())
                                != source.check_dependency_state(dependent.id())
                        }),
            }
        } else {
            ProjectedInput::Steering {
                awaiting_consumption: prompt.is_awaiting_consumption(),
            }
        };
        self.place_admitted_input(
            ExchangeNode::ExchangeInput {
                prompt: prompt.clone(),
            },
            anchor,
            before,
        );
        self.metrics
            .observe_elapsed(source.metrics.observed_elapsed_ms);
        Some(projection)
    }

    fn check_dependency_state(&self, id: &str) -> Option<bool> {
        let section = self.conversation_section_for_node(id)?;
        let node = &self.node_list[self.content_node_handle(id)?];
        let message = self.message_for_node(node)?;
        Some(section.awaits_check_result(node, message))
    }

    #[allow(clippy::too_many_arguments)]
    fn record_input(
        &mut self,
        admission: InputAppend,
        id: Option<String>,
        submission_id: Option<forge_provider_api::SubmissionId>,
        intent: InputIntent,
        text: String,
        question: Option<QuestionInput>,
        now_ms: i64,
    ) -> crate::error::Result<&ExchangeInput> {
        let prepared =
            self.prepare_input(admission, id, submission_id, intent, text, question, now_ms)?;
        Ok(self.apply_prepared_input(prepared))
    }

    #[allow(clippy::too_many_arguments)]
    fn prepare_input(
        &self,
        admission: InputAppend,
        id: Option<String>,
        submission_id: Option<forge_provider_api::SubmissionId>,
        intent: InputIntent,
        text: String,
        question: Option<QuestionInput>,
        now_ms: i64,
    ) -> crate::error::Result<PreparedInput> {
        let accepts_input = match admission {
            InputAppend::User => self.state() == ExchangeState::Running,
            InputAppend::QuestionFeedback => matches!(
                self.state(),
                ExchangeState::Running | ExchangeState::Complete | ExchangeState::Interrupted
            ),
            InputAppend::Acknowledged(_) | InputAppend::Dispatched(_) => matches!(
                self.state(),
                ExchangeState::Running | ExchangeState::Finalizing
            ),
            InputAppend::RecoveredPrompt(_) => true,
        };
        let by_id = id.as_deref().and_then(|id| self.input_handle(id));
        let by_submission = submission_id
            .as_ref()
            .and_then(|submission| {
                self.content_index
                    .input_by_submission
                    .get(submission)?
                    .first()
            })
            .map(|position| position.handle);
        if let Some(position) = by_id
            .into_iter()
            .chain(by_submission)
            .min_by_key(|&handle| self.node_list.rank(handle))
        {
            return Ok(PreparedInput(PreparedInputRecord::Existing(position)));
        }
        crate::error::ensure!(
            accepts_input,
            "input append rejected: exchange={}, state={:?}, admission={admission:?}, input_id={id:?}, question={}",
            self.id,
            self.state(),
            question.is_some()
        );
        // Only journaled provider steering can report consumption; other input is part of the
        // exchange as soon as Harness records it.
        let steering = match (&admission, &submission_id) {
            (InputAppend::Acknowledged(invocation), Some(submission))
                if matches!(intent, InputIntent::User { .. }) =>
            {
                Some((invocation, submission))
            }
            _ => None,
        };
        let dispatched_invocation = match &admission {
            InputAppend::Dispatched(invocation) | InputAppend::RecoveredPrompt(invocation) => {
                Some(invocation)
            }
            InputAppend::User | InputAppend::QuestionFeedback | InputAppend::Acknowledged(_) => {
                None
            }
        };
        let anchor = steering
            .or(dispatched_invocation.zip(submission_id.as_ref()))
            .and_then(|(invocation, submission)| self.consumption_anchor(invocation, submission));
        let consumption = match steering {
            None => InputConsumption::Consumed,
            Some(_) if anchor.is_some() => InputConsumption::Consumed,
            Some((invocation, _)) if self.closed_input_consumption.contains(invocation) => {
                InputConsumption::Unconfirmed
            }
            Some((invocation, _)) => InputConsumption::AwaitingConsumption {
                invocation: invocation.clone(),
            },
        };
        let dispatched_turn = dispatched_invocation.and_then(|invocation| {
            self.turn_by_invocation
                .get(invocation)
                .map(|&position| &self.turn[position])
        });
        let dispatched_position = dispatched_turn
            .and_then(|turn| self.content_index.turn_nodes.get(turn.id())?.first())
            .map(|position| position.handle);
        let receiving_turn = steering
            .and_then(|(invocation, _)| self.turn_by_invocation.get(invocation))
            .map(|&position| &self.turn[position])
            .or(dispatched_turn);
        let prompt_ordinal = self.content_index.input_positions.len() + 1;
        let prompt = ExchangeInput {
            saved_steer_id: None,
            access_label: receiving_turn
                .and_then(crate::turn::Turn::access_label)
                .map(str::to_owned),
            adopted_attachments: None,
            steering_attachments: Vec::new(),
            question,
            intent,
            id: id.unwrap_or_else(|| format!("{}:input:{prompt_ordinal}", self.id)),
            text,
            created_at_ms: now_ms,
            submission_id,
            restarted_submission: None,
            consumption,
        };
        let before = dispatched_position.filter(|&dispatch| {
            anchor.is_none_or(|anchor| self.node_list.rank(dispatch) < self.node_list.rank(anchor))
        });
        Ok(PreparedInput(PreparedInputRecord::New {
            prompt,
            placement: InputPlacement { anchor, before },
        }))
    }

    /// Classify one recorded message of a turn as native input or as model output.
    ///
    /// A native user message that echoes a Forge submission repeats the prompt the broker already
    /// rendered for that admitted action, so it stays turn evidence without a transcript node.
    /// An unattributed user item cannot confirm a submission. Harness-authored input such as
    /// child results, notices, and task
    /// starts carries no submission: its echo opens with a `<forge>` block, or repeats the prompt
    /// of an exchange that Harness opened, whose notice row stands in for that text. Other native
    /// input, such as text from another client, keeps its row. A provider can start the item
    /// before reporting its text, and such an item stays unread until the text arrives.
    pub(super) fn classify_native_input(&self, turn_index: usize, message_id: &str) -> NativeInput {
        let Some(message) = self.turn[turn_index]
            .message(message_id)
            .filter(|message| message.kind() == crate::turn::MessageKind::User)
        else {
            return NativeInput::NotInput;
        };
        if let Some(submission) = message.submission_id() {
            return NativeInput::Submission(submission.clone());
        }
        let text = message.text().trim();
        if text.is_empty() {
            return NativeInput::Unread;
        }
        let task_prompt = matches!(
            self.opening,
            super::ExchangeOpening::TaskStarted { .. }
                | super::ExchangeOpening::TaskContinuation { .. }
        )
        .then(|| self.prompt.trim())
        .filter(|prompt| !prompt.is_empty());
        if forge_provider_api::forge::opens_with_block(text)
            || task_prompt.is_some_and(|prompt| text.contains(prompt))
        {
            NativeInput::HarnessAuthored
        } else {
            NativeInput::Foreign
        }
    }

    /// Find the ordering anchor a consumption report left before its acknowledgement arrived.
    ///
    /// The anchor must belong to a turn of the acknowledging invocation, so evidence from
    /// another invocation never positions this input.
    fn consumption_anchor(
        &self,
        invocation: &forge_provider_api::InvocationScope,
        submission: &forge_provider_api::SubmissionId,
    ) -> Option<SourceHandle> {
        self.content_index
            .consumption_anchors
            .get(submission)?
            .get(invocation)?
            .first()
            .map(|position| position.handle)
    }

    /// Identify a native user item retained only as a consumption anchor.
    ///
    /// A native echo of a Forge submission has no transcript row of its own: once acknowledged,
    /// the input's `ExchangeInput` replaces it, and until then it only reserves a position.
    pub fn consumption_anchor_submission(
        &self,
        node: &ExchangeNode,
    ) -> Option<(
        &forge_provider_api::InvocationScope,
        &forge_provider_api::SubmissionId,
    )> {
        let ExchangeNode::TurnContent {
            turn_id,
            item: crate::turn::TurnItem::Message { id },
            ..
        } = node
        else {
            return None;
        };
        let turn = self.turn_by_id(turn_id)?;
        let message = turn.message(id)?;
        if message.kind() != crate::turn::MessageKind::User {
            return None;
        }
        Some((&turn.provider().scope, message.submission_id()?))
    }

    // Saved steering retains this report ID even though hydration rebuilds its content as user text.
    fn is_child_result_input(&self, prompt: &ExchangeInput) -> bool {
        let Some(child_exchange_id) = prompt.id.strip_prefix("child-report:") else {
            return false;
        };
        self.node_list.iter().any(|node| {
            matches!(
                node,
                ExchangeNode::AgentReference { agent }
                    if agent.child_exchange_id == child_exchange_id
            )
        })
    }

    /// Report whether the transcript shows this node at its exchange position.
    ///
    /// Ordinary steering awaiting confirmation belongs to status. Typed question responses
    /// stay visible on acceptance; check inputs use the existing check categories instead.
    /// Consumption anchors reserve their eventual position. Interrupted responses remain
    /// in history without appearing as answers in the transcript.
    pub fn displays_node(&self, node: &ExchangeNode) -> bool {
        match node {
            ExchangeNode::ExchangeInput { prompt } if self.is_child_result_input(prompt) => false,
            ExchangeNode::ExchangeInput { prompt }
                if matches!(
                    &prompt.intent,
                    InputIntent::User {
                        content: crate::input::UserInputContent::CheckResult { .. }
                    }
                ) =>
            {
                false
            }
            ExchangeNode::ExchangeInput { prompt } => !self.input_waits_in_status(prompt),
            ExchangeNode::Compaction { compaction, .. } => {
                !(compaction.state == forge_provider_api::CompactionState::Unconfirmed
                    && compaction.result.error.is_some_and(|error| {
                        error.kind() == forge_provider_api::ProviderFailureKind::Cancelled
                            && error.phase() == forge_provider_api::ProviderPhase::Interruption
                    }))
            }
            ExchangeNode::TurnContent {
                item: crate::turn::TurnItem::Message { .. },
                ..
            } => {
                self.consumption_anchor_submission(node).is_none()
                    && !self.message_for_node(node).is_some_and(|message| {
                        message.role() == Some(forge_provider_api::AgentMessageRole::Response)
                            && message.state() == crate::turn::MessageState::Interrupted
                    })
            }
            _ => true,
        }
    }

    /// Enumerate acknowledged steering that waits for its provider's consumption report.
    fn input_handle(&self, id: &str) -> Option<SourceHandle> {
        self.content_node_handle(id).filter(|&position| {
            matches!(self.node_list[position], ExchangeNode::ExchangeInput { .. })
        })
    }

    pub fn has_input_node(&self, id: &str) -> bool {
        self.input_node(id).is_some()
    }

    pub fn input_node(&self, id: &str) -> Option<&ExchangeInput> {
        self.input_handle(id)
            .map(|position| self.input_at(position))
    }

    fn input_at(&self, position: SourceHandle) -> &ExchangeInput {
        let ExchangeNode::ExchangeInput { prompt } = &self.node_list[position] else {
            unreachable!("input index must point to an input node");
        };
        prompt
    }

    pub fn input_nodes(&self) -> impl Iterator<Item = &ExchangeInput> {
        self.content_index
            .input_positions
            .iter()
            .map(|position| self.input_at(position.handle))
    }

    pub fn pending_status_inputs(&self) -> impl Iterator<Item = &ExchangeInput> {
        self.input_nodes()
            .filter(|input| self.input_waits_in_status(input))
    }

    pub fn input_waits_in_status(&self, input: &ExchangeInput) -> bool {
        if self.is_finished()
            || self.is_child_result_input(input)
            || matches!(&input.intent, InputIntent::User { content }
            if content.is_question_reply() || input.is_check_result())
        {
            return false;
        }
        // A steer carried into a committed replacement is that turn's prompt, so the transcript
        // shows it at once rather than after the replacement reports consumption.
        if input.restarted_submission.is_some() {
            return false;
        }
        // The old invocation can lose its ability to echo before a replacement starts.
        // Keep ordinary steers in status across that gap and reveal unconfirmed rows at close.
        input.is_awaiting_consumption()
            || (input.consumption == InputConsumption::Unconfirmed
                && matches!(
                    &input.intent,
                    InputIntent::User {
                        content: crate::input::UserInputContent::UserText { .. },
                    }
                ))
    }

    pub(super) fn input_after(&self, position: usize) -> Option<&ExchangeInput> {
        let position = self.node_list.position(self.node_list.handle_at(position)?);
        self.input_position_after(&position)
            .map(|position| self.input_at(position.handle))
    }

    fn input_position_after(&self, position: &SourcePosition) -> Option<&SourcePosition> {
        use std::ops::Bound::{Excluded, Unbounded};
        self.content_index
            .input_positions
            .range((Excluded(position), Unbounded))
            .next()
    }

    pub fn awaiting_inputs(&self) -> impl Iterator<Item = &ExchangeInput> {
        self.content_index
            .awaiting_input
            .iter()
            .map(|position| self.input_at(position.handle))
    }

    pub fn restarted_steering_inputs(
        &self,
        submission: &forge_provider_api::SubmissionId,
    ) -> impl Iterator<Item = &ExchangeInput> {
        self.content_index
            .restarted_inputs
            .get(submission)
            .into_iter()
            .flatten()
            .map(|&position| self.input_at(position))
    }

    /// Confirm carried steers and label drafts first accepted by the replacement turn.
    pub fn confirm_restarted_steering(
        &mut self,
        submission: &forge_provider_api::SubmissionId,
        invocation: &forge_provider_api::InvocationScope,
    ) -> Vec<String> {
        let Some(positions) = self.content_index.restarted_inputs.remove(submission) else {
            return Vec::new();
        };
        let access_label = self
            .turn_by_invocation
            .get(invocation)
            .and_then(|&position| self.turn[position].access_label());
        positions
            .into_iter()
            .map(|position| {
                let ExchangeNode::ExchangeInput { prompt } = &mut self.node_list[position] else {
                    unreachable!("restart index must point to an input node");
                };
                prompt.consumption = InputConsumption::Consumed;
                prompt.restarted_submission = None;
                if prompt.submission_id.is_none() {
                    prompt.access_label = access_label.map(str::to_owned);
                }
                let id = prompt.id.clone();
                self.content_index
                    .awaiting_input
                    .remove(&self.node_list.position(position));
                id
            })
            .collect()
    }

    pub fn bind_restarted_steering(
        &mut self,
        id: &str,
        submission: forge_provider_api::SubmissionId,
    ) -> crate::error::Result<()> {
        let position = self.input_handle(id).ok_or_else(|| {
            crate::error::rejected!("restarted steer missing from originating exchange")
        })?;
        let ExchangeNode::ExchangeInput { prompt } = &mut self.node_list[position] else {
            unreachable!("position matched an input node");
        };
        let restarted = &mut self.content_index.restarted_inputs;
        if let Some(previous) = prompt.restarted_submission.replace(submission.clone())
            && let std::collections::hash_map::Entry::Occupied(mut entry) =
                restarted.entry(previous)
        {
            entry.get_mut().remove(&position);
            if entry.get().is_empty() {
                entry.remove();
            }
        }
        restarted.entry(submission).or_default().insert(position);
        Ok(())
    }

    /// Restore the consumed state of a carried steer at its original source position.
    pub fn restore_restarted_steering_consumed(&mut self, id: &str) -> crate::error::Result<()> {
        let position = self
            .input_handle(id)
            .ok_or_else(|| crate::error::rejected!("consumed steer lost its original row"))?;
        let ExchangeNode::ExchangeInput { prompt } = &mut self.node_list[position] else {
            unreachable!("position matched an input node");
        };
        crate::error::ensure!(
            prompt.consumption == InputConsumption::Unconfirmed
                && prompt.restarted_submission.is_none(),
            "restored steer has conflicting consumption evidence"
        );
        prompt.consumption = InputConsumption::Consumed;
        Ok(())
    }

    /// Apply one native consumption report for a journaled submission.
    ///
    /// An acknowledged input of the reporting invocation becomes consumed at the current tail,
    /// which is where the provider reported including it. A report that precedes acknowledgement
    /// retains `anchor` at the tail instead. A repeated report, a report for an input that
    /// already settled, and a report from another invocation change nothing.
    pub(super) fn consume_input(
        &mut self,
        turn_index: usize,
        submission: &forge_provider_api::SubmissionId,
        anchor: ExchangeNode,
        edit: &mut NativeInputHistoryEdit,
    ) -> Option<ExchangeInput> {
        let invocation = self.turn[turn_index].provider().scope.clone();
        edit.restarted
            .extend(self.confirm_restarted_steering(submission, &invocation));
        if let Some(position) = self
            .content_index
            .input_by_submission
            .get(submission)
            .and_then(|positions| positions.first())
            .map(|position| position.handle)
        {
            if !matches!(&self.input_at(position).consumption,
                InputConsumption::AwaitingConsumption { invocation: owner } if *owner == invocation)
            {
                return None;
            }
            let index = self.source_boundary(self.node_list.rank(position));
            let neighbor = |position| self.source_node(position).map(|node| node.id().to_owned());
            edit.source = Some(NativeInputSourceEdit::MoveConsumed {
                id: self.input_at(position).id.clone(),
                before: index.checked_sub(1).and_then(neighbor),
                after: neighbor(index + 1),
                tail: neighbor(self.source_node_count() - 1).expect("input has a source tail"),
            });
            let ExchangeNode::ExchangeInput { prompt } = &mut self.node_list[position] else {
                unreachable!("position matched an input node");
            };
            prompt.consumption = InputConsumption::Consumed;
            let consumed = prompt.clone();
            self.advance_consumed_input(position);
            return Some(consumed);
        }
        if self
            .content_index
            .consumption_anchors
            .contains_key(submission)
        {
            return None;
        }
        self.append_native_input_node(anchor, edit);
        None
    }

    fn append_native_input_node(&mut self, node: ExchangeNode, edit: &mut NativeInputHistoryEdit) {
        let predecessor = self
            .source_node_count()
            .checked_sub(1)
            .and_then(|position| self.source_node(position))
            .map(|node| node.id().to_owned());
        edit.source = Some(NativeInputSourceEdit::Append {
            id: node.id().to_owned(),
            predecessor,
        });
        self.append_content_node(node);
    }

    /// Settle every input still awaiting consumption as unconfirmed.
    ///
    /// The submission journal keeps such input `Accepted`, so settlement never authorizes replay.
    pub fn settle_input_consumption(&mut self) -> bool {
        self.settle_inputs(|_, _| {})
    }

    fn settle_inputs(&mut self, mut retain: impl FnMut(SourcePosition, InputConsumption)) -> bool {
        let positions = std::mem::take(&mut self.content_index.awaiting_input);
        let changed = !positions.is_empty();
        for index in positions {
            let ExchangeNode::ExchangeInput { prompt } = &mut self.node_list[index.handle] else {
                unreachable!("waiting index must point to an input node");
            };
            retain(
                index,
                std::mem::replace(&mut prompt.consumption, InputConsumption::Unconfirmed),
            );
        }
        changed
    }

    /// Record that no provider of this exchange's invocations can report consumption anymore.
    ///
    /// Recovery calls this when it detaches execution, including while it retains `Finalizing`.
    /// Awaiting inputs settle as unconfirmed, and a later acknowledgement under one of these
    /// invocations settles at once instead of recreating a status row that nothing would clear.
    pub fn close_input_consumption(&mut self) -> bool {
        let mut changed = self.settle_input_consumption();
        let invocations = self
            .turn
            .iter()
            .map(|turn| turn.provider().scope.clone())
            .collect::<Vec<_>>();
        for invocation in invocations {
            if !self.closed_input_consumption.contains(&invocation) {
                self.closed_input_consumption.push(invocation);
                changed = true;
            }
        }
        changed
    }

    /// Admit question feedback with a durable target before the provider can produce a reply.
    pub fn append_question_input(
        &mut self,
        intent: InputIntent,
        text: String,
        question: QuestionInput,
        now_ms: i64,
    ) -> crate::error::Result<()> {
        crate::error::ensure!(
            matches!(intent, InputIntent::Clarification | InputIntent::Answer),
            "question feedback requires clarification or answer intent"
        );
        crate::error::ensure!(
            !question.set_id.is_empty()
                && (intent != InputIntent::Clarification || question.question_id.is_some()),
            "question clarification requires a durable question target"
        );
        self.record_input(
            InputAppend::QuestionFeedback,
            None,
            None,
            intent,
            text,
            Some(question),
            now_ms,
        )?;
        Ok(())
    }

    /// Sum usage across owned turns, retaining unavailable categories.
    pub fn usage(&self) -> forge_provider_api::usage::TokenUsage {
        self.metrics.usage()
    }
}
