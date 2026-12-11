use super::source_sequence::{SourceHandle, SourcePosition};
use super::*;
use crate::agent::Delegation;
use crate::plan::PlanElicitation;
use crate::provider::ScopeOwner;
#[cfg(test)]
use anyhow::Context;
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
    retry: Option<crate::provider::retry::ProviderRetry>,
    activity: super::metrics::ActivityBeforeSettlement,
}

enum ExchangeFinishUndo {
    AlreadyFinished(Option<crate::provider::retry::ProviderRetry>),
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

/// Own an admitted exchange while its display and workflow facts can still change.
pub(crate) struct ActiveExchange {
    record: Exchange,
}

impl ActiveExchange {
    /// Own the exchange admitted to the foreground.
    pub(crate) fn new(record: Exchange) -> Self {
        Self { record }
    }

    /// Release the record after foreground ownership ends.
    pub(crate) fn into_record(self) -> Exchange {
        self.record
    }
}

impl std::ops::Deref for ActiveExchange {
    type Target = Exchange;

    fn deref(&self) -> &Self::Target {
        &self.record
    }
}

impl std::ops::DerefMut for ActiveExchange {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.record
    }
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
pub(crate) struct StopSettlement<'exchange> {
    exchange: &'exchange Exchange,
    turns: &'exchange [TurnSettlement],
}

impl StopSettlement<'_> {
    /// Visit only the interrupted turns and their previously streaming message IDs.
    pub(crate) fn interrupted_turns(
        &self,
    ) -> impl Iterator<Item = (&crate::turn::Turn, &[String])> {
        self.turns.iter().map(|settlement| {
            (
                &self.exchange.turn[settlement.index],
                settlement.streaming.as_slice(),
            )
        })
    }
}

/// Carry the addressed wait and terminal-receipt predecessor across an approval commit.
pub(crate) struct ApprovalObservationEdit {
    pub(crate) clock: super::ExchangeClock,
    pub(crate) wait: WaitBlockerState,
    pub(crate) terminal_count: usize,
}

/// Describe the durable lifecycle rows settled before or with a checkpoint.
pub(crate) struct CheckpointSettlement<'a> {
    pub(crate) phase: &'a super::ExchangePhase,
    pub(crate) clock: super::ExchangeClock,
    pub(crate) collection: Option<ExchangeCollection>,
    pub(crate) waiting: bool,
    input: &'a [(SourcePosition, InputConsumption)],
    activity: &'a super::metrics::ActivityBeforeSettlement,
    retry: Option<&'a crate::provider::retry::ProviderRetry>,
}

/// Retain the committed cleanup's predecessor for one managed child projection.
pub(crate) struct ChildSettlementProjection {
    phase: ExchangePhase,
    pub(crate) clock: ExchangeClock,
    collection: Option<ExchangeCollection>,
    waiting: bool,
    retry: Option<crate::provider::retry::ProviderRetry>,
    activity: super::metrics::ActivityBeforeSettlement,
    input: Vec<(String, InputConsumption)>,
    file_count: usize,
    file_edit: Vec<HostFileChangeEdit>,
    finalization_error: Option<String>,
}

impl CheckpointSettlement<'_> {
    /// Visit each input whose consumption changed while its source identity stayed in place.
    pub(crate) fn settled_inputs<'exchange>(
        &'exchange self,
        exchange: &'exchange Exchange,
    ) -> impl Iterator<Item = (&'exchange str, &'exchange InputConsumption)> {
        self.input
            .iter()
            .map(move |(position, previous)| (exchange.node_list[position.handle].id(), previous))
    }

    pub(crate) fn child_projection(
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
pub(crate) enum HostFileChangeEdit {
    Append { position: usize },
    Correlate { position: usize },
}

impl HostFileChangeEdit {
    /// Get the ordinal of the affected callback in its owning exchange.
    pub(crate) fn position(&self) -> usize {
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
pub(crate) struct PreparedInput(PreparedInputRecord);

impl PreparedInput {
    /// Retain the same attachments used by the acknowledged native steer.
    pub(crate) fn retain_steering_attachments(
        &mut self,
        delivery: crate::provider::session_execution::AcceptedInputDelivery,
        attachments: &[crate::attachment::InputAttachment],
    ) {
        if matches!(
            delivery,
            crate::provider::session_execution::AcceptedInputDelivery::Steering
        ) && let PreparedInputRecord::New { prompt, .. } = &mut self.0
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
pub(crate) enum ProjectedInput {
    Steering { awaiting_consumption: bool },
    CheckResult { layout_changed: bool },
}

struct InputPlacement {
    anchor: Option<SourceHandle>,
    before: Option<SourceHandle>,
}

/// The retained links on either side of an input insertion.
/// The lifecycle and steering facts that must still match before an addressed resume.
pub(crate) struct ExchangeResumePredecessor<'input> {
    pub(crate) clock: ExchangeClock,
    pub(crate) collection: Option<ExchangeCollection>,
    pub(crate) awaiting_input: bool,
    pub(crate) user_wait_resume: bool,
    pub(crate) approval: Option<crate::session::ApprovalMode>,
    pub(crate) input_id: Option<String>,
    pub(crate) steering: Vec<(&'input str, Option<forge_provider_api::SubmissionId>)>,
    pub(crate) submission: &'input forge_provider_api::SubmissionId,
}

impl<'input> ExchangeResumePredecessor<'input> {
    pub(crate) fn capture(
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
pub(crate) struct InputSourceGap<'exchange> {
    pub(crate) previous: Option<&'exchange str>,
    pub(crate) next: Option<&'exchange str>,
}

/// The native source link that an accepted input takes over.
#[derive(Clone, Copy)]
pub(crate) struct InputSourceAnchor<'exchange> {
    pub(crate) node: &'exchange ExchangeNode,
    pub(crate) adjacent: InputSourceGap<'exchange>,
}

/// Exact source edit for one acknowledgement of a journaled input.
#[derive(Clone, Copy)]
pub(crate) enum AcceptedInputSourceEdit<'exchange> {
    Insert(InputSourceGap<'exchange>),
    Replace {
        anchor: InputSourceAnchor<'exchange>,
        destination: Option<InputSourceGap<'exchange>>,
    },
}

/// Retains the committed acknowledgement links after the execution owner has applied them.
pub(crate) enum CommittedInputPlacement {
    Insert(CommittedInputGap),
    Replace {
        anchor: String,
        adjacent: CommittedInputGap,
        destination: Option<CommittedInputGap>,
    },
}

pub(crate) struct CommittedInputGap {
    previous: Option<String>,
    next: Option<String>,
}

impl AcceptedInputSourceEdit<'_> {
    pub(crate) fn committed(self) -> CommittedInputPlacement {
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
    pub(crate) fn prompt<'input>(
        &'input self,
        exchange: &'input Exchange,
    ) -> &'input ExchangeInput {
        match &self.0 {
            PreparedInputRecord::New { prompt, .. } => prompt,
            PreparedInputRecord::Existing(handle) => exchange.input_at(*handle),
        }
    }
}

/// What one recorded turn message is, as far as the transcript is concerned.
#[derive(Debug, PartialEq, Eq)]
enum NativeInput {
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

/// Restore the old output frontier if a streaming write is rejected.
#[derive(Debug)]
pub(crate) struct StreamObservationUndo {
    turn_index: usize,
    elapsed_ms: u64,
    stream: StreamObservationPredecessor,
}

#[derive(Debug)]
enum StreamObservationPredecessor {
    MessageAdmission(Box<MessageAdmissionUndo>),
    ToolAdmission {
        call: Box<crate::turn::ToolAddress>,
        previous: Box<super::content::ChecklistToolUndo>,
    },
    Message {
        id: String,
        append: crate::turn::MessageAppendUndo,
        entry: super::content::MessageEntrySettlement,
    },
    MessageLifecycle {
        id: String,
        previous: Box<crate::turn::MessageLifecycleUndo>,
        entry: super::content::MessageEntrySettlement,
        position: Option<super::content::EntryPosition>,
    },
    Tool {
        item_id: forge_provider_api::ItemId,
        output: crate::turn::ToolOutputText,
    },
}

#[derive(Debug)]
struct MessageAdmissionUndo {
    item_id: forge_provider_api::ItemId,
    source_length: usize,
    entry: super::content::MessageEntrySettlement,
    inputs: Vec<AdmissionInputUndo>,
}

#[derive(Debug)]
struct AdmissionInputUndo {
    position: SourcePosition,
    rank: usize,
    consumption: InputConsumption,
    restarted_submission: Option<forge_provider_api::SubmissionId>,
    access_label: Option<String>,
}

/// Reports the effect of one native observation on the exchange record.
#[derive(Debug, Default)]
pub(crate) struct ProviderObservation {
    /// Whether the observation changed durable exchange state.
    pub changed: bool,
    /// The resident predecessor of a staged output write.
    pub stream_undo: Option<StreamObservationUndo>,
    /// A newly admitted native turn and the flags it cleared.
    pub turn_start: Option<NativeTurnStart>,
    /// Metadata admitted under the original turn.
    pub turn_metadata: Option<crate::turn::TurnMetadataEdit>,
    /// Native completion accepted under the original turn.
    pub terminal_turn: Option<Box<TerminalTurn>>,
    /// The acknowledged input this observation first showed as consumed.
    pub consumed_input: Option<ExchangeInput>,
    /// Source and steering edits that commit with an accepted native user message.
    pub native_input: Option<NativeInputHistoryEdit>,
    /// Accepted bytes ready for live projection.
    pub tool_output: Option<ToolOutputAppend>,
    /// The prefix replaced by accepted authoritative output bytes.
    pub tool_output_replacement: Option<ToolOutputReplacement>,
    /// The lifecycle transition accepted for the addressed tool.
    pub tool_lifecycle: Option<ToolLifecycleUpdate>,
    /// Metadata accepted for the addressed tool and the fields it replaced.
    pub tool_metadata: Option<ToolMetadataUpdate>,
    /// Accepted changes to one message under its original provider address.
    pub message: Option<MessageUpdate>,
    /// Accounting changes already prepared against the original ledger.
    pub usage: Option<super::UsageMutation>,
}

#[derive(Debug)]
pub(crate) struct NativeTurnStart {
    pub(crate) address: crate::provider::TurnAddress,
    pub(crate) observation: forge_provider_api::turn::TurnStarted,
    pub(crate) previous_cancellation_requested: bool,
    pub(crate) previous_stop_unrecorded_provider_work: bool,
}

/// Validated turn completion and its accepted final usage edits.
#[derive(Debug)]
pub(crate) struct TerminalTurn {
    pub turn: crate::turn::TurnCompletion,
    model_activity: Option<super::model_activity::ModelActivity>,
    pub(crate) estimated_model_active_ms: u64,
    native_model_active_spans: Option<Vec<(std::time::Instant, std::time::Instant)>>,
    pub(crate) native_model_active_ms: Option<u64>,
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
pub(crate) enum TerminalCompactionPolicy {
    Preserve,
    UnconfirmThread { observed_at_ms: i64 },
}

/// Locate the source predecessor of a durable compaction edit.
#[derive(Debug)]
pub(crate) enum CompactionPredecessor {
    /// Replace an existing observation under its original owner.
    Existing(Box<crate::provider::Compaction>),
    /// Append after the source owner's accepted resident tail.
    Tail(Option<String>),
    /// Append the first late observation under a saved invocation.
    DetachedOpening,
}

/// Apply a terminal transition to one exact running compaction source row.
#[derive(Debug)]
pub(crate) struct TerminalCompaction {
    pub node_id: String,
    pub previous: crate::provider::Compaction,
    pub completed_at_ms: i64,
}

impl TerminalCompaction {
    /// Settle pending compaction with the turn and preserve whether it was interrupted.
    pub(crate) fn settle(
        &self,
        compaction: &mut crate::provider::Compaction,
        outcome: crate::turn::TurnOutcome,
    ) {
        use forge_provider_api::{
            FailureDisposition, ProviderFailure, ProviderFailureKind, ProviderOperation,
            ProviderPhase,
        };

        compaction.state = crate::provider::CompactionState::Unconfirmed;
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
pub(crate) struct NativeInputHistoryEdit {
    pub restarted: Vec<String>,
    pub source: Option<NativeInputSourceEdit>,
}

/// Name the exact source neighbors replaced by native steering evidence.
#[derive(Debug)]
pub(crate) enum NativeInputSourceEdit {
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
pub(crate) enum MessageUpdate {
    Started(MessageAddress),
    Appended(std::sync::Arc<MessageAppend>),
    Classified(MessageAddress),
    Completed(MessageAddress),
}

#[derive(Debug)]
pub(crate) struct MessageAddress {
    turn: crate::provider::TurnAddress,
    item: forge_provider_api::ItemId,
    durable_predecessor: Option<MessagePredecessor>,
}

/// Identify the resident predecessor before an accepted message lifecycle update.
#[derive(Clone, Copy, Debug)]
pub(crate) struct MessagePredecessor {
    pub bytes: usize,
    pub sequence: u64,
    pub state: crate::turn::MessageState,
}

impl MessageUpdate {
    /// Name one committed message admission under its original invocation and item.
    pub(crate) fn started(
        turn: crate::provider::TurnAddress,
        item: forge_provider_api::ItemId,
    ) -> Self {
        Self::Started(MessageAddress {
            turn,
            item,
            durable_predecessor: None,
        })
    }

    pub(crate) fn address(&self) -> (&crate::provider::TurnAddress, &forge_provider_api::ItemId) {
        match self {
            Self::Started(address) | Self::Classified(address) | Self::Completed(address) => {
                (&address.turn, &address.item)
            }
            Self::Appended(append) => (&append.turn, &append.item),
        }
    }

    pub(crate) fn append(&self) -> Option<&std::sync::Arc<MessageAppend>> {
        match self {
            Self::Appended(append) => Some(append),
            _ => None,
        }
    }

    /// Get the predecessor when the update leaves the stored turn and input ownership intact.
    pub(crate) fn durable_predecessor(&self) -> Option<MessagePredecessor> {
        match self {
            Self::Classified(address) | Self::Completed(address) => address.durable_predecessor,
            Self::Started(_) | Self::Appended(_) => None,
        }
    }
}

/// Extend a resident message using its original native identity.
#[derive(Debug)]
pub(crate) struct MessageAppend {
    pub turn: crate::provider::TurnAddress,
    pub item: forge_provider_api::ItemId,
    pub offset: usize,
    pub sequence: u64,
    pub text: String,
    pub may_change_input_ownership: bool,
}

/// Carries an admitted output append under the tool's original turn.
#[derive(Debug)]
pub(crate) struct ToolOutputAppend {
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
pub(crate) struct ToolOutputReplacement {
    pub call: crate::turn::ToolAddress,
    pub preceding_bytes: usize,
    pub preceding_digest: String,
}

impl ToolOutputReplacement {
    /// Check the byte prefix named by this replacement.
    pub(crate) fn matches_prefix(&self, output: &crate::turn::ToolOutputText) -> bool {
        output.len() == self.preceding_bytes && output.digest() == self.preceding_digest
    }
}

#[derive(Debug)]
pub(crate) struct ToolLifecycleUpdate {
    pub call: crate::turn::ToolAddress,
    pub lifecycle: crate::turn::ToolLifecycle,
    /// Timestamp of the accepted provider observation.
    pub(crate) observed_at_ms: i64,
    pub elapsed_ms: u64,
}

/// Address one accepted metadata edit and the exact fields it replaced.
#[derive(Debug)]
pub(crate) struct ToolMetadataUpdate {
    pub(crate) call: crate::turn::ToolAddress,
    pub(crate) change: crate::turn::ToolMetadataChange,
    pub(crate) elapsed_ms: u64,
    pub(crate) previous_elapsed_ms: u64,
}

impl ToolLifecycleUpdate {
    pub(crate) fn updates_existing_tool(&self) -> bool {
        !matches!(self.lifecycle, crate::turn::ToolLifecycle::Admitted)
    }
}

/// One background tool update committed under its original durable address.
pub(crate) struct CommittedBackgroundTool {
    pub(crate) call: crate::turn::ToolAddress,
    pub(crate) tool: crate::turn::ToolCall,
    pub(crate) execution: crate::turn::ToolExecution,
    pub(crate) elapsed_ms: u64,
}

fn message_durable_predecessor(
    turn: &crate::turn::Turn,
    item: &forge_provider_api::ItemId,
    event: &forge_provider_api::ItemEvent,
) -> Option<MessagePredecessor> {
    use forge_provider_api::{ItemCompletion, ItemEvent, MessageItemEvent};

    match event {
        ItemEvent::Message {
            event: MessageItemEvent::Classified(_),
        }
        | ItemEvent::Completed(
            ItemCompletion::AgentMessage(_)
            | ItemCompletion::Reasoning(_)
            | ItemCompletion::UserMessage(_),
        ) => {}
        _ => return None,
    }
    let message = turn.provider_message(item)?;
    Some(MessagePredecessor {
        bytes: message.text().len(),
        sequence: message.append_sequence,
        state: message.state(),
    })
}

pub(crate) fn tool_event(event: &forge_provider_api::ItemEvent) -> bool {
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

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ExchangeOutcome {
    Complete,
    Failed,
    Cancelled,
    Interrupted,
}

impl ExchangeOutcome {
    pub fn state(self) -> ExchangeState {
        match self {
            Self::Complete => ExchangeState::Complete,
            Self::Failed => ExchangeState::Failed,
            Self::Cancelled => ExchangeState::Cancelled,
            Self::Interrupted => ExchangeState::Interrupted,
        }
    }
}

impl TryFrom<ExchangeState> for ExchangeOutcome {
    type Error = anyhow::Error;

    fn try_from(state: ExchangeState) -> Result<Self, Self::Error> {
        match state {
            ExchangeState::Complete => Ok(Self::Complete),
            ExchangeState::Failed => Ok(Self::Failed),
            ExchangeState::Cancelled => Ok(Self::Cancelled),
            ExchangeState::Interrupted => Ok(Self::Interrupted),
            _ => anyhow::bail!("exchange state has no terminal outcome"),
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
/// Resolves work and waits independently from the elapsed-time clock.
pub(crate) enum ExchangeActivity {
    /// The open exchange owns provider or Harness processing.
    Active,
    /// Permission admission waits for a user decision.
    AwaitingApproval,
    /// A question waits without an active clarification execution.
    AwaitingInput,
    /// Delegated execution owns the parent's pending result.
    WaitingForAgent,
    /// An interrupted provider execution awaits explicit resumption.
    Paused,
    /// Provider context compaction owns the live status.
    Compacting {
        /// Provider receipt time that starts the current compaction interval.
        started_at_ms: i64,
    },
    /// The exchange has no active execution ownership.
    Settled,
}

/// Retain cleanup reporting independently of native completion and execution admission.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ExchangeCollection {
    /// The owner is waiting for native work and callbacks to settle.
    Pending,
    /// Native work has ended; the owner is draining or committing host settlement.
    Settling,
    /// The response deadline expired while cleanup still owns its resources.
    TimedOut,
}

impl ExchangeCollection {
    /// Name the one collection state a reader is told about, a cleanup past its deadline.
    ///
    /// A collection still in progress has no label of its own. Ending a turn takes the
    /// provider some time, and the reader is not shown that interval: a cancelled exchange
    /// reads as cancelled and a turn stopped to run again reads as running from the moment
    /// the collection begins. A label such as `Stopping` once named the interval and renamed
    /// the status row and the exchange heading under the reader on every interrupt.
    pub fn overdue_label(self) -> Option<&'static str> {
        match self {
            Self::Pending | Self::Settling => None,
            Self::TimedOut => Some("Cleanup timed out - provider state uncertain"),
        }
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
    pub provider_retry: Option<crate::provider::retry::ProviderRetry>,
    #[serde(default)]
    /// Retains one check baseline across queued work and automatic repair turns.
    pub check_owner: Option<String>,
    /// Durable failure that keeps cleanup retryable without replaying execution.
    #[serde(default)]
    pub finalization_error: Option<String>,
    /// Cleanup state retained until collection or exchange settlement.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) collection: Option<ExchangeCollection>,
    /// Whether a cancellation, including the one the host's shutdown sends, began collecting
    /// this exchange. Recovery reads it when the host ended before that collection settled, so
    /// an exchange the user stopped reopens cancelled rather than interrupted.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub(crate) cancellation_requested: bool,
    /// Stop may have cut off a provider turn before recording its checkpoint.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub(crate) stop_unrecorded_provider_work: bool,
    /// Persistent agent identity that owns this exchange.
    pub agent_id: String,
    pub id: String,
    pub session_id: String,
    pub ordinal: u64,
    pub prompt: String,
    /// Access captured when the opening prompt is admitted, before a native start is visible.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) opening_access_label: Option<String>,
    #[serde(default)]
    /// Approval selection captured when this exchange starts.
    pub approval_mode: Option<crate::session::ApprovalMode>,
    #[serde(flatten)]
    pub(crate) phase: super::ExchangePhase,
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
    pub approval_resolution: Vec<crate::provider::PermissionApprovalEvent>,
    /// Invocations whose tool deadline stopped this exchange, which providers report only as
    /// interrupted.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub(crate) tool_timeout: Vec<crate::provider::tool_timeout::ToolTimeoutRecord>,
    /// Committed host file operations retain their own callback identity.
    #[serde(default)]
    pub(crate) host_file_changes: Vec<crate::tools::lsp::HostFileChange>,
    /// Owns the setup question boundary independently of the active plan.
    pub check_setup: Option<crate::checks::CheckSetupState>,
    pub created_at_ms: i64,
    pub node_list: super::SourceSequence,
    #[serde(default)]
    pub(crate) entry: super::content::EntryList,
    #[serde(skip)]
    pub tool_counter: super::ToolCounter,
    #[serde(skip)]
    pub(crate) content_index: super::content::ContentIndex,
    #[serde(default)]
    /// Provider executions owned by this request, independently of UI grouping.
    pub turn: Vec<crate::turn::Turn>,
    /// Positions of turns by their original invocation.
    #[serde(skip)]
    pub(crate) turn_by_invocation:
        std::collections::HashMap<forge_provider_api::InvocationScope, usize>,
    #[serde(flatten)]
    pub(crate) question: super::ExchangeQuestion,
    #[serde(flatten)]
    pub(crate) clock: super::ExchangeClock,
    #[serde(default)]
    /// Retains usage identities and observed tool, approval, and delegated wait occupancy.
    pub metrics: ExchangeMetrics,
    #[serde(default)]
    pub comment: Vec<ExchangeComment>,
    #[serde(default)]
    pub checklist: Option<ChecklistSnapshot>,
    /// Invocations whose provider can no longer report input consumption, such as after recovery
    /// detached them. An input acknowledged under one of them settles as unconfirmed at once.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub(crate) closed_input_consumption: Vec<forge_provider_api::InvocationScope>,
}

impl Exchange {
    /// Reconstruct an admitted root exchange before applying its retained lifecycle evidence.
    pub(crate) fn retained_root(
        id: String,
        session_id: String,
        ordinal: u64,
        prompt: String,
        opening: super::ExchangeOpening,
        state: ExchangeState,
        created_at_ms: i64,
    ) -> anyhow::Result<Self> {
        let phase = match state {
            ExchangeState::Queued => super::ExchangePhase::Queued,
            ExchangeState::Running => super::ExchangePhase::Running,
            _ => anyhow::bail!("retained exchange opening must be queued or running"),
        };
        let mut clock = super::ExchangeClock::Paused { elapsed_ms: 0 };
        if state == ExchangeState::Running {
            clock.resume(created_at_ms);
        }
        Ok(Self {
            id,
            agent_id: crate::session::HarnessSession::primary_agent_id(&session_id),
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
            checklist: None,
            closed_input_consumption: Vec::new(),
            question: super::ExchangeQuestion::None,
            clock,
        })
    }

    /// Compare the visible records of two projections, excluding runtime state.
    pub(crate) fn projected_json_eq(&self, next: &Self) -> Result<bool, serde_json::Error> {
        if self.state() != next.state()
            || self.node_list.len() != next.node_list.len()
            || self.turn.len() != next.turn.len()
            || self.created_at_ms != next.created_at_ms
            || self.checkpoint_before != next.checkpoint_before
            || self.checkpoint_after != next.checkpoint_after
        {
            return Ok(false);
        }
        crate::codec::json_eq(self, next)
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
    pub provider_retry: Option<crate::provider::retry::ProviderRetry>,
    #[serde(default)]
    /// Retains one check baseline across queued work and automatic repair turns.
    pub check_owner: Option<String>,
    /// Durable failure that keeps cleanup retryable without replaying execution.
    #[serde(default)]
    pub finalization_error: Option<String>,
    /// Cleanup state retained until collection or exchange settlement.
    #[serde(default)]
    pub(crate) collection: Option<ExchangeCollection>,
    #[serde(default)]
    pub(crate) cancellation_requested: bool,
    /// Stop may have cut off a provider turn before recording its checkpoint.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub(crate) stop_unrecorded_provider_work: bool,
    /// Persistent agent identity that owns this exchange.
    pub agent_id: String,
    pub id: String,
    pub session_id: String,
    pub ordinal: u64,
    pub prompt: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) opening_access_label: Option<String>,
    #[serde(default)]
    /// Approval selection captured when this exchange starts.
    pub approval_mode: Option<crate::session::ApprovalMode>,
    #[serde(flatten)]
    pub(crate) phase: super::ExchangePhase,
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
    pub approval_resolution: Vec<crate::provider::PermissionApprovalEvent>,
    #[serde(default)]
    pub(crate) tool_timeout: Vec<crate::provider::tool_timeout::ToolTimeoutRecord>,
    /// Committed host file operations retain their own callback identity.
    #[serde(default)]
    pub(crate) host_file_changes: Vec<crate::tools::lsp::HostFileChange>,
    /// Owns the setup question boundary independently of the active plan.
    pub check_setup: Option<crate::checks::CheckSetupState>,
    pub created_at_ms: i64,
    #[serde(skip_serializing)]
    pub node_list: super::SourceSequence,
    #[serde(default)]
    pub(crate) entry: super::content::EntryList,
    #[serde(skip)]
    pub tool_counter: super::ToolCounter,
    #[serde(skip)]
    pub(crate) content_index: super::content::ContentIndex,
    #[serde(default, skip_serializing)]
    /// Provider executions owned by this request, independently of UI grouping.
    pub turn: Vec<crate::turn::Turn>,
    #[serde(skip)]
    pub(crate) turn_by_invocation:
        std::collections::HashMap<forge_provider_api::InvocationScope, usize>,
    #[serde(flatten)]
    pub(crate) question: super::ExchangeQuestion,
    // The timing record owns this clock when encoding normalized history.
    #[serde(flatten, skip_serializing)]
    pub(crate) clock: super::ExchangeClock,
    #[serde(default)]
    /// Retains usage identities and observed tool, approval, and delegated wait occupancy.
    pub metrics: ExchangeMetrics,
    #[serde(default)]
    pub comment: Vec<ExchangeComment>,
    #[serde(default)]
    pub checklist: Option<ChecklistSnapshot>,
    #[serde(default)]
    pub(crate) closed_input_consumption: Vec<forge_provider_api::InvocationScope>,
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
    pub(crate) fn index_turns(&mut self) {
        self.turn_by_invocation.clear();
        self.content_index.turn.clear();
        for (index, turn) in self.turn.iter().enumerate() {
            self.turn_by_invocation
                .entry(turn.provider().scope.clone())
                .or_insert(index);
            self.content_index.turn.insert(turn.id().to_owned(), index);
        }
    }

    pub(crate) fn turn_by_id(&self, id: &str) -> Option<&crate::turn::Turn> {
        self.content_index
            .turn
            .get(id)
            .map(|&position| &self.turn[position])
    }

    /// Check whether an invocation was admitted into this exchange.
    pub(crate) fn has_invocation(&self, invocation: &forge_provider_api::InvocationScope) -> bool {
        self.turn_by_invocation.contains_key(invocation)
    }

    /// Check whether this exchange owns the full native turn address.
    pub(crate) fn has_turn(&self, address: &crate::provider::TurnAddress) -> bool {
        self.turn_position(address).is_some()
    }

    pub(crate) fn project_usage(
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

    pub(crate) fn project_turn_metadata(&mut self, edit: &crate::turn::TurnMetadataEdit) -> bool {
        let Some(index) = self.turn_position(&edit.address) else {
            return false;
        };
        if !self.turn[index].apply_metadata(edit) {
            return false;
        }
        self.metrics.observe_elapsed(edit.elapsed_ms);
        true
    }

    pub(crate) fn restore_turn_metadata(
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

    pub(crate) fn restore_turn_usage(&mut self) {
        for turn in &mut self.turn {
            turn.set_usage(self.metrics.turn_usage(turn.provider()));
        }
    }

    /// Borrow the original turn only when its complete address matches.
    pub(crate) fn turn_by_address(
        &self,
        address: &crate::provider::TurnAddress,
    ) -> Option<&crate::turn::Turn> {
        self.turn_position(address).map(|index| &self.turn[index])
    }

    fn turn_position(&self, address: &crate::provider::TurnAddress) -> Option<usize> {
        let &index = self.turn_by_invocation.get(&address.scope)?;
        (self.turn[index].provider() == address).then_some(index)
    }

    /// Apply one committed message mutation to its named projection owner.
    pub(crate) fn project_message(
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
    pub(crate) fn project_native_input(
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
    pub(crate) fn agent_admission(
        session_id: &str,
        ordinal: u64,
        prompt: String,
        now_ms: i64,
    ) -> Self {
        let delegation = Delegation {
            id: uuid::Uuid::new_v4().to_string(),
            child_agent_id: crate::session::HarnessSession::primary_agent_id(session_id),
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
    pub(crate) fn append_agent_task(
        &mut self,
        task: &crate::agent::AgentTask,
    ) -> anyhow::Result<bool> {
        anyhow::ensure!(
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
    pub(crate) fn delegated(session_id: &str, delegation: &Delegation, ordinal: u64) -> Self {
        Self {
            id: delegation.child_exchange_id.clone(),
            session_id: session_id.to_owned(),
            agent_id: delegation.child_agent_id.clone(),
            ordinal,
            prompt: delegation.task.clone(),
            opening: crate::exchange::ExchangeOpening::user_text(delegation.task.clone()),
            opening_access_label: None,
            approval_mode: None,
            phase: crate::exchange::ExchangePhase::Queued,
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
            checklist: None,
            closed_input_consumption: Vec::new(),

            question: crate::exchange::ExchangeQuestion::None,
            clock: crate::exchange::ExchangeClock::Paused { elapsed_ms: 0 },
        }
    }

    /// Freeze execution for persistence, allowing later cleanup or capture failure to downgrade the outcome.
    pub fn begin_finalization(
        &mut self,
        outcome: ExchangeOutcome,
        now_ms: i64,
    ) -> anyhow::Result<()> {
        self.validate_finalization(outcome)?;
        self.settle_tools(now_ms);
        self.stage_exchange_settlement(super::ExchangePhase::Finalizing(outcome), now_ms);
        Ok(())
    }

    /// Commit the transition into finalization and restore the prior state on failure.
    pub(crate) fn commit_begin_finalization<T>(
        &mut self,
        outcome: ExchangeOutcome,
        now_ms: i64,
        commit: impl FnOnce(&Exchange, Option<CheckpointSettlement<'_>>) -> anyhow::Result<T>,
    ) -> anyhow::Result<T> {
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

    fn validate_finalization(&self, outcome: ExchangeOutcome) -> anyhow::Result<()> {
        anyhow::ensure!(
            outcome == ExchangeOutcome::Failed
                || self
                    .finalization_outcome()
                    .is_none_or(|previous| previous == outcome),
            "finalization cannot change the recorded outcome"
        );
        anyhow::ensure!(
            matches!(
                self.state(),
                ExchangeState::Running | ExchangeState::Finalizing
            ),
            "only an open exchange can finalize"
        );
        Ok(())
    }

    /// Retain one compaction at its first observed position and merge terminal evidence.
    pub(crate) fn observe_compaction(
        &mut self,
        compaction: crate::provider::Compaction,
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
    pub(crate) fn project_compaction(
        &mut self,
        source: &Exchange,
        position: usize,
    ) -> anyhow::Result<Option<bool>> {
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
    pub(crate) fn retained_compaction_predecessor_matches(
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

    pub(crate) fn retained_compaction_start_after(
        &self,
        node: &ExchangeNode,
        predecessor: &CompactionPredecessor,
    ) -> Option<i64> {
        let ExchangeNode::Compaction { id, compaction } = node else {
            return None;
        };
        let running_start = |compaction: &crate::provider::Compaction| {
            (compaction.state == crate::provider::CompactionState::Running)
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

    pub(crate) fn project_retained_compaction_edit(
        &mut self,
        node: &ExchangeNode,
        predecessor: &CompactionPredecessor,
    ) -> anyhow::Result<Option<(usize, bool)>> {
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
    pub(crate) fn record_host_file_change(
        &mut self,
        change: &crate::tools::lsp::HostFileChange,
    ) -> anyhow::Result<bool> {
        self.commit_host_file_change(change, |_, _| Ok(()))
    }

    /// Stage one file effect while the caller commits its durable record.
    pub(crate) fn commit_host_file_change(
        &mut self,
        change: &crate::tools::lsp::HostFileChange,
        commit: impl FnOnce(&Exchange, HostFileChangeEdit) -> anyhow::Result<()>,
    ) -> anyhow::Result<bool> {
        anyhow::ensure!(
            self.owns_scope(&crate::provider::EventScope::Invocation {
                invocation: change.scope.clone()
            }),
            "host file operation crosses invocation ownership"
        );
        if let Some(item_id) = &change.native_item_id {
            anyhow::ensure!(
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
    pub(crate) fn stage_host_file_record(
        records: &mut Vec<crate::tools::lsp::HostFileChange>,
        change: &crate::tools::lsp::HostFileChange,
    ) -> anyhow::Result<Option<HostFileChangeEdit>> {
        if let Some(position) = records.iter().position(|previous| {
            previous.scope == change.scope && previous.call_id == change.call_id
        }) {
            let previous = &records[position];
            anyhow::ensure!(
                previous.changes == change.changes,
                "committed host file operation cannot change"
            );
            match (&previous.native_item_id, &change.native_item_id) {
                (Some(before), Some(after)) => anyhow::ensure!(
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
    pub(crate) fn project_observed_file_changes(
        &mut self,
        prior_count: usize,
        changes: &[crate::tools::lsp::HostFileChange],
    ) -> anyhow::Result<bool> {
        if self.host_file_changes.len() != prior_count {
            return Ok(false);
        }
        let mut edits = Vec::new();
        for change in changes {
            let result = self.commit_host_file_change(change, |_, edit| {
                edits.push(edit);
                Ok(())
            });
            if !matches!(result, Ok(true)) {
                for edit in edits.into_iter().rev() {
                    self.restore_host_file_record(edit);
                }
                return Ok(false);
            }
        }
        Ok(true)
    }

    /// Roll back an uncommitted host effect in reverse preparation order.
    pub(crate) fn restore_host_file_record(&mut self, edit: HostFileChangeEdit) {
        match edit {
            HostFileChangeEdit::Correlate { position } => {
                self.host_file_changes[position].native_item_id = None
            }
            HostFileChangeEdit::Append { .. } => {
                self.host_file_changes.pop();
            }
        }
    }

    /// Apply fixture observations through the same original-owner reducers.
    #[cfg(test)]
    pub(crate) fn observe_event(
        &mut self,
        event: &crate::provider::HarnessEvent,
        now_ms: i64,
    ) -> anyhow::Result<bool> {
        match event {
            crate::provider::HarnessEvent::Native { scope, event, .. } => {
                let event = event.as_ref();
                self.observe_provider_event(scope, event, now_ms)
            }
            crate::provider::HarnessEvent::Host { scope, event } => {
                self.observe_host_event(scope, event, now_ms)
            }
        }
    }

    fn owns_scope(&self, scope: &crate::provider::EventScope) -> bool {
        scope.invocation().is_some_and(|scope| {
            (scope.exchange_id.as_str() == self.id || self.has_invocation(scope))
                && scope.owner().session_id().as_str() == self.session_id
                && scope.owner().agent_id().as_str() == self.agent_id
        })
    }

    /// Reduce native evidence without deriving ownership from the currently visible turn.
    #[cfg(test)]
    pub(crate) fn observe_provider_event(
        &mut self,
        scope: &crate::provider::EventScope,
        event: &forge_provider_api::ProviderEvent,
        now_ms: i64,
    ) -> anyhow::Result<bool> {
        Ok(self
            .observe_provider_evidence(scope, event, now_ms, Vec::new())?
            .changed)
    }

    /// Reduce native evidence and report which acknowledged input it first showed as consumed.
    pub(crate) fn observe_provider_evidence(
        &mut self,
        scope: &crate::provider::EventScope,
        event: &forge_provider_api::ProviderEvent,
        now_ms: i64,
        pending_check_results: Vec<String>,
    ) -> anyhow::Result<ProviderObservation> {
        use forge_provider_api::{
            ItemEvent, MessageItemEvent, ProviderEvent, ToolItemEvent, TurnEvent,
        };
        if !self.owns_scope(scope) {
            return Ok(ProviderObservation::default());
        }
        let (thread_id, turn_id) = match event {
            ProviderEvent::Turn {
                thread_id, turn_id, ..
            }
            | ProviderEvent::Item {
                thread_id, turn_id, ..
            } => (thread_id, turn_id),
            ProviderEvent::Provider { .. }
            | ProviderEvent::Thread { .. }
            | ProviderEvent::Agent { .. } => {
                return Ok(ProviderObservation::default());
            }
        };
        let address = crate::provider::TurnAddress {
            thread_id: thread_id.clone(),
            turn_id: turn_id.clone(),
            scope: scope.invocation().expect("validated invocation").clone(),
        };
        if let ProviderEvent::Turn {
            event: TurnEvent::Started(start),
            ..
        } = event
        {
            if let Some(index) = self.turn_position(&address) {
                anyhow::ensure!(
                    self.turn[index].started_at_ms() == start.started_at_ms,
                    "native start timestamp cannot change"
                );
                return Ok(ProviderObservation::default());
            }
            let turn_start = NativeTurnStart {
                address: address.clone(),
                observation: start.clone(),
                previous_cancellation_requested: self.cancellation_requested,
                previous_stop_unrecorded_provider_work: self.stop_unrecorded_provider_work,
            };
            self.start_turn(address, start.started_at_ms)?;
            return Ok(ProviderObservation {
                changed: true,
                turn_start: Some(turn_start),
                ..Default::default()
            });
        }
        let Some(index) = self.turn_position(&address) else {
            return Ok(ProviderObservation::default());
        };
        if let ProviderEvent::Turn {
            event: TurnEvent::Usage(report),
            ..
        } = event
        {
            let Some(usage) = self.metrics.prepare_usage_report(&address, report)? else {
                return Ok(ProviderObservation::default());
            };
            let elapsed_ms = self.elapsed(now_ms);
            anyhow::ensure!(
                self.project_usage(usage.clone(), elapsed_ms),
                "usage update lost its resident predecessor"
            );
            return Ok(ProviderObservation {
                changed: true,
                usage: Some(usage),
                ..Default::default()
            });
        }
        let stream_undo = self.stage_stream_observation(
            index,
            &address,
            event,
            !pending_check_results.is_empty(),
        );
        let tool_metadata = if let ProviderEvent::Item {
            item_id,
            event:
                event @ ItemEvent::Tool {
                    event:
                        ToolItemEvent::DescriptorUpdated(_)
                        | ToolItemEvent::TitleChanged(_)
                        | ToolItemEvent::Input(_)
                        | ToolItemEvent::Changes(_),
                },
            ..
        } = event
        {
            let call = crate::turn::ToolAddress {
                turn: address.clone(),
                item_id: item_id.clone(),
            };
            self.tool_history_record(&call)
                .and_then(|(_, tool, execution)| {
                    crate::turn::ToolMetadataChange::prepare(tool, execution, event).map(|change| {
                        ToolMetadataUpdate {
                            call,
                            change,
                            elapsed_ms: self.elapsed(now_ms),
                            previous_elapsed_ms: self.metrics.observed_elapsed_ms,
                        }
                    })
                })
        } else {
            None
        };

        let durable_predecessor = match event {
            ProviderEvent::Item { item_id, event, .. } => {
                message_durable_predecessor(&self.turn[index], item_id, event)
            }
            _ => None,
        };
        let tool_output_predecessor = match event {
            ProviderEvent::Item {
                item_id,
                event:
                    ItemEvent::Tool {
                        event:
                            forge_provider_api::ToolItemEvent::Output(
                                forge_provider_api::TextUpdate::Replace(_),
                            ),
                    },
                ..
            } => self
                .tool(self.turn[index].id(), item_id)
                .map(|tool| ToolOutputReplacement {
                    call: crate::turn::ToolAddress {
                        turn: address.clone(),
                        item_id: item_id.clone(),
                    },
                    preceding_bytes: tool.output.len(),
                    preceding_digest: tool.output.digest().to_owned(),
                }),
            _ => None,
        };
        let item_count = self.turn[index].items().len();
        let mut reduction = ProviderObservation::default();
        let changed = self.reduce_provider_event(
            &address,
            index,
            event,
            now_ms,
            &mut reduction,
            pending_check_results,
        )?;
        let tool_output = if changed
            && let ProviderEvent::Item {
                item_id,
                event:
                    ItemEvent::Tool {
                        event:
                            forge_provider_api::ToolItemEvent::Output(
                                forge_provider_api::TextUpdate::Append(delta),
                            ),
                    },
                ..
            } = event
        {
            let turn_id = self.turn[index].id();
            let tool = self
                .tool(turn_id, item_id)
                .expect("committed tool output has an owner");
            let bytes = tool.output.len();
            Some(ToolOutputAppend {
                call: crate::turn::ToolAddress {
                    turn: address.clone(),
                    item_id: item_id.clone(),
                },
                turn_id: turn_id.to_owned(),
                offset: bytes - delta.len(),
                delta: delta.clone(),
            })
        } else {
            None
        };
        let tool_output_replacement = match event {
            ProviderEvent::Item {
                event:
                    ItemEvent::Tool {
                        event:
                            forge_provider_api::ToolItemEvent::Output(
                                forge_provider_api::TextUpdate::Replace(_),
                            ),
                    },
                ..
            } => tool_output_predecessor.clone(),
            _ => None,
        };
        let tool_lifecycle = if changed
            && let ProviderEvent::Item { item_id, event, .. } = event
            && tool_event(event)
        {
            use crate::turn::ToolLifecycle;
            let lifecycle = match event {
                ItemEvent::Started(_) => Some(ToolLifecycle::Admitted),
                ItemEvent::Tool {
                    event: forge_provider_api::ToolItemEvent::ExecutionStarted,
                } => Some(ToolLifecycle::ExecutionStarted),
                ItemEvent::Tool {
                    event: forge_provider_api::ToolItemEvent::Backgrounded,
                } => Some(ToolLifecycle::Backgrounded),
                ItemEvent::Completed(_) => Some(ToolLifecycle::Completed),
                _ => None,
            };
            lifecycle.map(|lifecycle| ToolLifecycleUpdate {
                call: crate::turn::ToolAddress {
                    turn: address.clone(),
                    item_id: item_id.clone(),
                },
                lifecycle: if self.turn[index].items().len() == item_count {
                    lifecycle
                } else {
                    ToolLifecycle::Admitted
                },
                observed_at_ms: now_ms,
                elapsed_ms: self.elapsed(now_ms),
            })
        } else {
            None
        };
        let message = if changed && let ProviderEvent::Item { item_id, event, .. } = event {
            let turn = &self.turn[index];
            turn.provider_message(item_id).map(|message| {
                if message.kind() == crate::turn::MessageKind::User
                    && reduction.native_input.is_none()
                {
                    reduction.native_input = Some(NativeInputHistoryEdit::default());
                }
                let address = MessageAddress {
                    turn: address,
                    item: item_id.clone(),
                    durable_predecessor,
                };
                match event {
                    ItemEvent::Started(_) => MessageUpdate::started(address.turn, address.item),
                    ItemEvent::Message {
                        event: MessageItemEvent::Classified(_),
                    } => MessageUpdate::Classified(address),
                    ItemEvent::Message {
                        event: MessageItemEvent::Delta(text),
                    } => MessageUpdate::Appended(std::sync::Arc::new(MessageAppend {
                        turn: address.turn,
                        item: address.item,
                        offset: message.text().len() - text.len(),
                        sequence: message.append_sequence,
                        text: text.clone(),
                        may_change_input_ownership: message.kind()
                            == crate::turn::MessageKind::User,
                    })),
                    ItemEvent::Completed(_) => MessageUpdate::Completed(address),
                    ItemEvent::Tool { .. } => unreachable!("accepted tool event has no message"),
                }
            })
        } else {
            None
        };
        Ok(ProviderObservation {
            changed,
            stream_undo: stream_undo.filter(|_| changed),
            turn_start: None,
            turn_metadata: reduction.turn_metadata,
            terminal_turn: reduction.terminal_turn,
            consumed_input: reduction.consumed_input.filter(|_| changed),
            native_input: reduction.native_input,
            usage: reduction.usage,
            tool_output,
            tool_output_replacement: tool_output_replacement.filter(|_| changed),
            tool_lifecycle,
            tool_metadata: tool_metadata.filter(|_| changed),
            message,
        })
    }

    fn reduce_provider_event(
        &mut self,
        address: &crate::provider::TurnAddress,
        index: usize,
        event: &forge_provider_api::ProviderEvent,
        now_ms: i64,
        reduction: &mut ProviderObservation,
        pending_check_results: Vec<String>,
    ) -> anyhow::Result<bool> {
        use forge_provider_api::{ItemEvent, ProviderEvent, ToolItemEvent, TurnEvent};
        match event {
            ProviderEvent::Turn {
                event: TurnEvent::InstructionRead(read),
                ..
            } => {
                anyhow::ensure!(
                    self.turn[index].completed().is_none(),
                    "completed turn rejects instruction reads"
                );
                let node = ExchangeNode::instruction_read(self.turn[index].id(), read.clone());
                if self.has_content_node(node.id()) {
                    return Ok(false);
                }
                self.append_content_node(node);
            }
            ProviderEvent::Turn {
                event: TurnEvent::Completed(completed),
                ..
            } => {
                let Some(terminal) = self.prepare_terminal_turn(address, completed, now_ms)? else {
                    return Ok(false);
                };
                self.apply_terminal_turn(&terminal);
                reduction.terminal_turn = Some(Box::new(terminal));
                return Ok(true);
            }
            ProviderEvent::Turn {
                event: TurnEvent::ChecklistUpdated(_),
                ..
            } => {
                anyhow::ensure!(
                    self.turn[index].completed().is_none(),
                    "completed turn rejects checklist updates"
                );
                // The broker owns checklist aggregation after this original-turn admission check.
            }
            ProviderEvent::Turn {
                event: event @ (TurnEvent::ModelResolved(_) | TurnEvent::Error { .. }),
                ..
            } => {
                let turn = &self.turn[index];
                let Some(change) = crate::turn::TurnMetadataChange::prepare(
                    turn.state(),
                    turn.resolved_model(),
                    turn.errors(),
                    event,
                )?
                else {
                    return Ok(false);
                };
                let edit = crate::turn::TurnMetadataEdit {
                    address: address.clone(),
                    state: turn.state(),
                    elapsed_ms: self.elapsed(now_ms),
                    change,
                };
                assert!(
                    self.turn[index].apply_metadata(&edit),
                    "validated metadata predecessor"
                );
                reduction.turn_metadata = Some(edit);
            }
            ProviderEvent::Item { item_id, event, .. } => {
                let tool = tool_event(event);
                // A finished turn ignores late messages and tools it never admitted. Late updates to
                // an admitted tool continue to record_tool_event, which accepts certified background
                // completion and rejects contradictory foreground output.
                let admitted_tool = tool && self.turn[index].has_tool(item_id.as_str());
                if self.turn[index].state() != crate::turn::TurnState::Running && !admitted_tool {
                    return Ok(false);
                }
                let turn_id = self.turn[index].id().to_owned();
                let item_count = self.turn[index].items().len();
                let previous_layout = self.turn[index]
                    .provider_message(item_id)
                    .map(|message| (message.role(), message.has_visible_text, message.state()));
                let mut prepared_tool = None;
                if tool {
                    if !admitted_tool {
                        anyhow::ensure!(
                            self.turn[index].provider_message(item_id).is_none(),
                            "item cannot change content family"
                        );
                        let mut prepared = crate::turn::ToolStore::default();
                        prepared.record_item(address, item_id, event, self.tool_instant(now_ms))?;
                        self.turn[index].admit_tool(item_id.as_str())?;
                        prepared_tool = Some(prepared);
                    }
                } else if !self.turn[index].record_item_message(
                    item_id,
                    event,
                    pending_check_results,
                    now_ms,
                )? {
                    return Ok(false);
                }
                let admitted_items = self.turn[index].items()[item_count..].to_vec();
                let admitted_now = !admitted_items.is_empty();
                for item in admitted_items {
                    let item_id = match &item {
                        crate::turn::TurnItem::Message { id }
                        | crate::turn::TurnItem::Tool { id } => id,
                    };
                    let classification = match &item {
                        crate::turn::TurnItem::Message { id } => {
                            self.classify_native_input(index, id)
                        }
                        crate::turn::TurnItem::Tool { .. } => NativeInput::NotInput,
                    };
                    let foreign = classification == NativeInput::Foreign;
                    match classification {
                        NativeInput::NotInput | NativeInput::Foreign => {}
                        NativeInput::Submission(submission) => {
                            // A provider may consume steering after acknowledgement, for example
                            // once its current model call ends, so the echo marks where the input
                            // applies.
                            let anchor = ExchangeNode::TurnContent {
                                id: format!("{turn_id}:content:{item_id}"),
                                turn_id: turn_id.clone(),
                                item: item.clone(),
                            };
                            let edit = reduction.native_input.get_or_insert_with(Default::default);
                            if let Some(prompt) =
                                self.consume_input(index, &submission, anchor, edit)
                            {
                                reduction.consumed_input = Some(prompt);
                            }
                            continue;
                        }
                        NativeInput::HarnessAuthored | NativeInput::Unread => continue,
                    }
                    let node = ExchangeNode::TurnContent {
                        id: format!("{turn_id}:content:{item_id}"),
                        turn_id: turn_id.clone(),
                        item,
                    };
                    if foreign {
                        self.append_native_input_node(
                            node,
                            reduction.native_input.get_or_insert_with(Default::default),
                        );
                    } else {
                        self.append_content_node(node);
                    }
                }
                if !tool
                    && !admitted_now
                    && let Some(prompt) =
                        self.admit_read_native_input(index, item_id, &mut reduction.native_input)
                {
                    reduction.consumed_input = Some(prompt);
                }
                if !tool
                    && let Some(message) = self.turn[index].provider_message(item_id)
                    && previous_layout
                        != Some((message.role(), message.has_visible_text, message.state()))
                {
                    let message_id = message.id().to_owned();
                    self.refresh_message_entry(index, &message_id);
                }
                if tool {
                    if let Some(prepared) = prepared_tool {
                        self.install_tool(&turn_id, item_id, prepared);
                    } else if !self.record_tool_event(&turn_id, address, item_id, event, now_ms)? {
                        return Ok(false);
                    }
                    if !matches!(
                        event,
                        ItemEvent::Tool {
                            event: ToolItemEvent::Output(_)
                        }
                    ) {
                        let elapsed = self.elapsed(now_ms);
                        self.refresh_tool_timing(&turn_id, item_id, elapsed);
                    }
                }
            }
            _ => return Ok(false),
        }
        self.metrics.observe_elapsed(self.elapsed(now_ms));
        Ok(true)
    }

    /// Apply model timing evidence after the accepted native observation commits.
    pub(crate) fn record_model_activity(
        &mut self,
        address: &crate::provider::TurnAddress,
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
            turn.model_activity = Some(super::model_activity::ModelActivity::new(at));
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
    pub(crate) fn model_throughput_measurement(&self) -> (Option<u64>, u64) {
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
            if super::model_activity::duration_ms(active.iter().copied()) == 0 {
                continue;
            }
            output = output
                .zip(turn.usage().and_then(|usage| usage.output))
                .and_then(|(total, tokens)| total.checked_add(tokens));
            spans.extend(active);
        }
        let duration = super::model_activity::duration_ms(spans);
        (output.filter(|_| duration > 0), duration)
    }

    /// Merge native active intervals for the same normally completed turns as the shared estimate.
    pub(crate) fn native_model_active_ms(&self) -> Option<u64> {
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
        measured.then(|| super::model_activity::duration_ms(spans))
    }

    fn stage_stream_observation(
        &self,
        turn_index: usize,
        address: &crate::provider::TurnAddress,
        observation: &forge_provider_api::ProviderEvent,
        incoming_checks: bool,
    ) -> Option<StreamObservationUndo> {
        use forge_provider_api::{
            ItemEvent, ItemStart, MessageItemEvent, ProviderEvent, ToolItemEvent,
        };
        let ProviderEvent::Item { item_id, event, .. } = observation else {
            return None;
        };
        let turn = &self.turn[turn_index];
        let stream = match event {
            ItemEvent::Started(_) if tool_event(event) => {
                let call = crate::turn::ToolAddress {
                    turn: address.clone(),
                    item_id: item_id.clone(),
                };
                let previous = self.stage_checklist_tool(&call, event)?;
                StreamObservationPredecessor::ToolAdmission {
                    call: Box::new(call),
                    previous: Box::new(previous),
                }
            }
            ItemEvent::Started(start) if turn.provider_message(item_id).is_none() => {
                let inputs = match start {
                    ItemStart::UserMessage(start) => start
                        .submission_id
                        .as_ref()
                        .map_or_else(Vec::new, |submission| {
                            self.stage_admission_inputs(submission)
                        }),
                    _ => Vec::new(),
                };
                StreamObservationPredecessor::MessageAdmission(Box::new(MessageAdmissionUndo {
                    item_id: item_id.clone(),
                    source_length: self.node_list.len(),
                    entry: self.message_entry_settlement(),
                    inputs,
                }))
            }
            ItemEvent::Message {
                event: MessageItemEvent::Delta(_),
            } => {
                let message = turn.provider_message(item_id)?;
                if message.kind() == crate::turn::MessageKind::User {
                    return None;
                }
                StreamObservationPredecessor::Message {
                    id: message.id().to_owned(),
                    append: message.stage_append(),
                    entry: self.message_entry_settlement(),
                }
            }
            ItemEvent::Tool {
                event: ToolItemEvent::Output(_),
            } => StreamObservationPredecessor::Tool {
                item_id: item_id.clone(),
                output: self.tool(turn.id(), item_id)?.output.clone(),
            },
            ItemEvent::Message {
                event: MessageItemEvent::Classified(_),
            }
            | ItemEvent::Completed(_) => {
                let message = turn.provider_message(item_id)?;
                if message.kind() == crate::turn::MessageKind::User {
                    return None;
                }
                StreamObservationPredecessor::MessageLifecycle {
                    id: message.id().to_owned(),
                    previous: Box::new(message.stage_lifecycle(event, incoming_checks)?),
                    entry: self.message_entry_settlement(),
                    position: self.message_entry_position(turn.id(), message.id()),
                }
            }
            _ => return None,
        };
        Some(StreamObservationUndo {
            turn_index,
            elapsed_ms: self.metrics.observed_elapsed_ms,
            stream,
        })
    }

    /// Restore the resident stream and its display position after a rejected write.
    pub(crate) fn restore_stream_observation(&mut self, undo: StreamObservationUndo) {
        let StreamObservationUndo {
            turn_index,
            elapsed_ms,
            stream,
        } = undo;
        match stream {
            StreamObservationPredecessor::MessageAdmission(previous) => {
                self.restore_message_admission(
                    turn_index,
                    &previous.item_id,
                    previous.source_length,
                );
                for input in previous.inputs {
                    self.restore_admission_input(
                        input.position,
                        input.rank,
                        input.consumption,
                        input.restarted_submission,
                        input.access_label,
                    );
                }
                self.restore_message_entry_settlement(previous.entry);
            }
            StreamObservationPredecessor::ToolAdmission { call, previous } => {
                self.restore_checklist_tool(&call, *previous, None);
            }
            StreamObservationPredecessor::Message { id, append, entry } => {
                if self.turn[turn_index].restore_message_append(&id, append) {
                    self.refresh_message_entry(turn_index, &id);
                }
                self.restore_message_entry_settlement(entry);
            }
            StreamObservationPredecessor::MessageLifecycle {
                id,
                previous,
                entry,
                position,
            } => {
                self.turn[turn_index].restore_message_lifecycle(&id, *previous);
                self.refresh_message_entry_at(turn_index, &id, position);
                self.restore_message_entry_settlement(entry);
            }
            StreamObservationPredecessor::Tool { item_id, output } => {
                let turn_id = self.turn[turn_index].id().to_owned();
                self.restore_tool_output(&turn_id, &item_id, output);
            }
        }
        self.metrics.observed_elapsed_ms = elapsed_ms;
    }

    fn stage_admission_inputs(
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
    pub(crate) fn prepare_terminal_turn(
        &self,
        address: &crate::provider::TurnAddress,
        completed: &forge_provider_api::CompletedTurn,
        now_ms: i64,
    ) -> anyhow::Result<Option<TerminalTurn>> {
        self.prepare_terminal_turn_with_compactions(
            address,
            completed,
            now_ms,
            TerminalCompactionPolicy::Preserve,
        )
    }

    /// Prepare terminal evidence and compaction changes under the same provider owner.
    pub(crate) fn prepare_terminal_turn_with_compactions(
        &self,
        address: &crate::provider::TurnAddress,
        completed: &forge_provider_api::CompletedTurn,
        now_ms: i64,
        compaction_policy: TerminalCompactionPolicy,
    ) -> anyhow::Result<Option<TerminalTurn>> {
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
            super::model_activity::duration_ms(activity.spans(model_activity_finished_at, false))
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
            .map(|spans| super::model_activity::duration_ms(spans.iter().copied()));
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
    pub(crate) fn can_apply_terminal_turn(&self, terminal: &TerminalTurn) -> bool {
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
    pub(crate) fn apply_terminal_turn(&mut self, terminal: &TerminalTurn) {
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
            &'exchange crate::provider::Compaction,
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
                    && compaction.state == crate::provider::CompactionState::Running)
                    .then_some((node, compaction.as_ref()))
            })
    }

    /// Keep host policy transitions separate from native turn lifecycle evidence.
    pub(crate) fn observe_host_event(
        &mut self,
        scope: &crate::provider::EventScope,
        event: &crate::provider::HostEvent,
        now_ms: i64,
    ) -> anyhow::Result<bool> {
        use crate::provider::{HostEvent, PermissionApprovalEvent, RetryEvent};
        if !self.owns_scope(scope) {
            return Ok(false);
        }
        match event {
            HostEvent::RetryUpdated {
                thread_id,
                turn_id,
                event,
            } => {
                let address = crate::provider::TurnAddress {
                    scope: scope.invocation().expect("validated scope").clone(),
                    thread_id: thread_id.clone(),
                    turn_id: turn_id.clone(),
                };
                if self.state() != ExchangeState::Running || !self.has_turn(&address) {
                    return Ok(false);
                }
                self.provider_retry = match event {
                    RetryEvent::Scheduled(retry) => Some(retry.clone()),
                    RetryEvent::Cleared => None,
                };
            }
            HostEvent::PermissionApproval {
                event:
                    event @ (PermissionApprovalEvent::Resolved(_)
                    | PermissionApprovalEvent::Cancelled(_)),
                ..
            } => {
                if !self.retain_approval_terminal(event)? {
                    return Ok(false);
                }
            }
            HostEvent::SkillRead {
                thread_id,
                turn_id,
                read,
                ..
            } => {
                let Some(turn) = self.turn.iter().find(|turn| {
                    turn.provider().thread_id == *thread_id
                        && turn.provider().turn_id == *turn_id
                        && &turn.provider().scope == scope.invocation().expect("validated scope")
                }) else {
                    return Ok(false);
                };
                let turn_id = turn.id().to_owned();
                for read in read {
                    let node = ExchangeNode::skill_read(&turn_id, read.clone());
                    if !self.has_content_node(node.id()) {
                        self.append_content_node(node);
                    }
                }
            }
            // The broker owns pending approvals, grants, child waits, capability adoption, and
            // host failure presentation; none of them changes persisted exchange content.
            HostEvent::PermissionApproval {
                event: PermissionApprovalEvent::Requested(_),
                ..
            }
            | HostEvent::DirectoryAccessGranted(_)
            | HostEvent::ChildWait { .. }
            | HostEvent::CapabilitiesNegotiated { .. }
            | HostEvent::Failure { .. } => return Ok(false),
        }
        self.metrics.observe_elapsed(self.elapsed(now_ms));
        Ok(true)
    }
    /// Record provider execution, including late start evidence received during cleanup.
    pub fn start_turn(
        &mut self,
        address: crate::provider::TurnAddress,
        now_ms: i64,
    ) -> anyhow::Result<()> {
        anyhow::ensure!(
            matches!(
                self.state(),
                ExchangeState::Running | ExchangeState::Finalizing
            ),
            "completed exchange rejects new turns"
        );
        anyhow::ensure!(
            !address.thread_id.as_str().is_empty() && !address.turn_id.as_str().is_empty(),
            "provider turn address is incomplete"
        );
        anyhow::ensure!(
            (address.scope.exchange_id == forge_provider_api::ExchangeId::from(self.id.as_str())
                || self.has_invocation(&address.scope))
                && *address.scope.owner().session_id()
                    == crate::provider::SessionId::from(self.session_id.as_str())
                && address.scope.owner().agent_id().as_str() == self.agent_id
                && !address.scope.turn_id.as_str().is_empty(),
            "provider invocation does not belong to this exchange"
        );
        anyhow::ensure!(
            address.thread_id == address.scope.owner().thread_id()
                && address.turn_id == address.scope.turn_id()?,
            "native turn identity disagrees with original owner"
        );
        if let Some(index) = self.turn_position(&address) {
            anyhow::ensure!(
                self.turn[index].started_at_ms() == now_ms,
                "native start timestamp cannot change"
            );
            return Ok(());
        }
        anyhow::ensure!(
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
    pub(crate) fn restore_native_turn_start(&mut self, start: &NativeTurnStart) {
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
        address: &crate::provider::TurnAddress,
    ) -> anyhow::Result<&mut crate::turn::Turn> {
        let index = self
            .turn_position(address)
            .ok_or_else(|| anyhow::anyhow!("provider event has no admitted turn"))?;
        Ok(&mut self.turn[index])
    }

    /// Reject continuation after the request has reached a terminal outcome.
    pub fn resume(&mut self, now_ms: i64) -> anyhow::Result<()> {
        anyhow::ensure!(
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
    pub(crate) fn continue_required_question(
        &mut self,
        question: &crate::question::QuestionRecord,
        now_ms: i64,
    ) -> anyhow::Result<()> {
        anyhow::ensure!(
            question.exchange_id == self.id
                && question.requirement == crate::question::QuestionRequirement::Required
                && question.delivery == crate::question::QuestionDelivery::ToolResult
                && matches!(
                    question.resolution,
                    crate::question::QuestionResolution::Answered { .. }
                ),
            "required answer does not authorize this exchange"
        );
        anyhow::ensure!(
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
    #[cfg(test)]
    pub(crate) fn continue_check_result(&mut self, now_ms: i64) -> anyhow::Result<()> {
        anyhow::ensure!(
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
    pub(crate) fn pause_for_restart(&mut self, now_ms: i64) -> anyhow::Result<()> {
        anyhow::ensure!(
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
    pub(crate) fn is_output_free_continuation(&self) -> bool {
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
    pub(crate) fn is_settled_output_free_task_notice(&self) -> bool {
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
            && self.checklist.is_none()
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
    pub(crate) fn is_waiting(&self) -> bool {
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
    pub(crate) fn tool_instant(&self, now_ms: i64) -> crate::turn::ToolInstant {
        self.tool_clock().instant(now_ms)
    }

    pub(crate) fn tool_clock(&self) -> super::ToolClock {
        super::ToolClock {
            clock: self.clock,
            running: self.state() == ExchangeState::Running,
            completed_at_ms: self.completed_at_ms(),
        }
    }

    /// Resolves lifecycle ownership without treating a stopped clock as a task pause.
    pub(crate) fn activity(&self) -> ExchangeActivity {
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
    pub(crate) fn compaction_started_at_ms(&self) -> Option<i64> {
        self.compactions().rev().find_map(|compaction| {
            (compaction.state == crate::provider::CompactionState::Running)
                .then(|| compaction.started_at_ms.unwrap_or(self.created_at_ms))
        })
    }

    pub(crate) fn compactions(
        &self,
    ) -> impl DoubleEndedIterator<Item = &crate::provider::Compaction> {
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
    pub(crate) fn observe_blocker(&mut self, id: String, running: bool, now_ms: i64) {
        let user_wait = crate::exchange::metrics::UserWait::of(&id).is_some();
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
                self.clock = crate::exchange::ExchangeClock::Running {
                    elapsed_ms: self.duration_ms(),
                    started_at_ms: now_ms,
                };
            }
        }
    }

    /// Retain one exact terminal approval decision, including on history reopen.
    pub(crate) fn retain_approval_terminal(
        &mut self,
        event: &crate::provider::PermissionApprovalEvent,
    ) -> anyhow::Result<bool> {
        let id = event.request_id().as_str();
        if let Some(&position) = self.content_index.approval_resolution.get(id) {
            anyhow::ensure!(
                serde_json::to_value(&self.approval_resolution[position])?
                    == serde_json::to_value(event)?,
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
    pub(crate) fn commit_approval_observation(
        &mut self,
        scope: &crate::provider::EventScope,
        event: &crate::provider::PermissionApprovalEvent,
        now_ms: i64,
        commit: impl FnOnce(&Self, &ApprovalObservationEdit) -> anyhow::Result<()>,
    ) -> anyhow::Result<Option<ApprovalObservationEdit>> {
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
    pub(crate) fn project_approval_observation(
        &mut self,
        source: &Self,
        event: &crate::provider::PermissionApprovalEvent,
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
    pub(crate) fn commit_agent_wait(
        &mut self,
        waiting: bool,
        now_ms: i64,
        commit: impl FnOnce(&Self, WaitBlockerState) -> anyhow::Result<()>,
    ) -> anyhow::Result<Option<WaitBlockerState>> {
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
    pub(crate) fn commit_question_waits(
        &mut self,
        waiting: &std::collections::BTreeSet<String>,
        now_ms: i64,
        commit: impl FnOnce(&Self, super::ExchangeClock, &[String], usize) -> anyhow::Result<()>,
    ) -> anyhow::Result<bool> {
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
    pub(crate) fn observe_question_waits(
        &mut self,
        waiting: &std::collections::BTreeSet<String>,
        now_ms: i64,
    ) -> bool {
        use crate::exchange::metrics::UserWait;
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
    pub fn set_disposition(&mut self, disposition: HistoryDisposition) -> anyhow::Result<()> {
        self.phase.set_disposition(disposition)
    }

    /// Settle provider turns whose native terminal will not arrive with the exchange outcome.
    ///
    /// Collection that closes the observation stream can drop a turn's terminal event. Failure
    /// finalization settles those turns before its checkpoint, which requires terminal native work.
    pub(crate) fn settle_running_turns(
        &mut self,
        outcome: ExchangeOutcome,
        now_ms: i64,
    ) -> anyhow::Result<()> {
        self.settle_running_turns_with(outcome, now_ms, None)
    }

    fn settle_running_turns_with(
        &mut self,
        outcome: ExchangeOutcome,
        now_ms: i64,
        mut undo: Option<&mut Vec<TurnSettlement>>,
    ) -> anyhow::Result<()> {
        for index in 0..self.turn.len() {
            let turn = &mut self.turn[index];
            if turn.state() == crate::turn::TurnState::Running {
                anyhow::ensure!(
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
    pub fn finish(&mut self, outcome: ExchangeOutcome, now_ms: i64) -> anyhow::Result<()> {
        self.provider_retry = None;
        if matches!(self.phase, super::ExchangePhase::Finished(_)) {
            anyhow::ensure!(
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
    pub(crate) fn commit_finish<T>(
        &mut self,
        outcome: ExchangeOutcome,
        now_ms: i64,
        commit: impl FnOnce(&Exchange, Option<CheckpointSettlement<'_>>) -> anyhow::Result<T>,
    ) -> anyhow::Result<T> {
        self.commit_finish_with(outcome, now_ms, |exchange, undo| {
            commit(exchange, undo.receipt(exchange))
        })
    }

    /// Commit Stop with only the turn and message edits that it staged.
    pub(crate) fn commit_stop<T>(
        &mut self,
        now_ms: i64,
        commit: impl FnOnce(&Exchange, StopSettlement<'_>) -> anyhow::Result<T>,
    ) -> anyhow::Result<T> {
        self.commit_finish_with(ExchangeOutcome::Cancelled, now_ms, |exchange, undo| {
            let turns = match undo {
                ExchangeFinishUndo::AlreadyFinished(_) => &[],
                ExchangeFinishUndo::Staged(staged) => staged.turns.as_slice(),
            };
            commit(exchange, StopSettlement { exchange, turns })
        })
    }

    fn commit_finish_with<T>(
        &mut self,
        outcome: ExchangeOutcome,
        now_ms: i64,
        commit: impl FnOnce(&Exchange, &ExchangeFinishUndo) -> anyhow::Result<T>,
    ) -> anyhow::Result<T> {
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
    ) -> anyhow::Result<ExchangeFinishUndo> {
        if self.is_finished() {
            anyhow::ensure!(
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
        if self.turn.last()?.completed().is_none() {
            return None;
        }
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
    pub(crate) fn project_child_settlement(
        &mut self,
        source: &Exchange,
        previous: &ChildSettlementProjection,
    ) -> anyhow::Result<bool> {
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
    ) -> anyhow::Result<bool> {
        anyhow::ensure!(
            matches!(
                self.state(),
                ExchangeState::Running | ExchangeState::Finalizing
            ),
            "delegation requires a current running exchange"
        );
        let delegation_id = Delegation::reference_id(&self.id, run_id, operation_id);
        if let Some(position) = self.content_node_position(&delegation_id) {
            anyhow::ensure!(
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
    ) -> anyhow::Result<&ExchangeInput> {
        self.record_input(InputAppend::User, None, None, intent, text, None, now_ms)
    }

    /// Prepare an unsent steer without inventing a native delivery receipt.
    pub(crate) fn prepare_unsent_steer(
        &self,
        message: &crate::input::InputMessage,
        attachments: Vec<crate::attachment::InputAttachment>,
        now_ms: i64,
    ) -> anyhow::Result<ExchangeInput> {
        anyhow::ensure!(
            self.is_waiting() && message.is_pending_steering(),
            "steering transfer lost its parked exchange or pending input"
        );
        anyhow::ensure!(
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
    #[cfg(test)]
    pub(crate) fn append_acknowledged_input(
        &mut self,
        invocation: &forge_provider_api::InvocationScope,
        id: Option<String>,
        submission_id: Option<forge_provider_api::SubmissionId>,
        intent: InputIntent,
        text: String,
        now_ms: i64,
    ) -> anyhow::Result<ExchangeInput> {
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
    pub(crate) fn restore_retained_steering(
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
    pub(crate) fn prepare_recovered_dispatch(
        &self,
        invocation: &forge_provider_api::InvocationScope,
        id: String,
        submission: forge_provider_api::SubmissionId,
        text: String,
        now_ms: i64,
    ) -> anyhow::Result<PreparedInput> {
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
    pub(crate) fn prepare_pending_steer(
        &self,
        invocation: &forge_provider_api::InvocationScope,
        id: String,
        input: &crate::provider::ProviderInput,
        now_ms: i64,
    ) -> anyhow::Result<PreparedInput> {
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
    #[cfg(test)]
    pub(crate) fn append_dispatched_input(
        &mut self,
        invocation: &forge_provider_api::InvocationScope,
        id: Option<String>,
        submission_id: Option<forge_provider_api::SubmissionId>,
        intent: InputIntent,
        text: String,
        now_ms: i64,
    ) -> anyhow::Result<ExchangeInput> {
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
    pub(crate) fn prepare_accepted_input(
        &self,
        invocation: &forge_provider_api::InvocationScope,
        id: String,
        submission: forge_provider_api::SubmissionId,
        intent: InputIntent,
        text: String,
        delivery: crate::provider::session_execution::AcceptedInputDelivery,
        now_ms: i64,
    ) -> anyhow::Result<PreparedInput> {
        use crate::provider::session_execution::AcceptedInputDelivery;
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
    pub(crate) fn accepted_input_source_edit<'exchange>(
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
    pub(crate) fn apply_prepared_input(&mut self, input: PreparedInput) -> &ExchangeInput {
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
    pub(crate) fn project_accepted_input(
        &mut self,
        source: &Self,
        input_id: &str,
        scope: &crate::provider::InvocationScope,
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
    ) -> anyhow::Result<&ExchangeInput> {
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
    ) -> anyhow::Result<PreparedInput> {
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
        anyhow::ensure!(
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
    fn classify_native_input(&self, turn_index: usize, message_id: &str) -> NativeInput {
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

    /// Settle a native user message once its text shows where it came from.
    ///
    /// Admission leaves a message whose start carried no text without a node; a later delta or
    /// completion supplies the text that decides it. Foreign input gains its row, and an echo of
    /// steering Harness sent consumes that input, which is returned. A message that already has a
    /// node, or that reads as Harness input, is left as it is.
    fn admit_read_native_input(
        &mut self,
        turn_index: usize,
        provider_item: &forge_provider_api::ItemId,
        edit: &mut Option<NativeInputHistoryEdit>,
    ) -> Option<ExchangeInput> {
        let message_id = self.turn[turn_index]
            .provider_message(provider_item)
            .filter(|message| message.kind() == crate::turn::MessageKind::User)
            .map(|message| message.id().to_owned())?;
        let turn_id = self.turn[turn_index].id().to_owned();
        let has_node = self.has_content_node(&format!("{turn_id}:content:{message_id}"));
        if has_node {
            return None;
        }
        let edit = edit.get_or_insert_with(Default::default);
        let node = ExchangeNode::TurnContent {
            id: format!("{turn_id}:content:{message_id}"),
            turn_id,
            item: crate::turn::TurnItem::Message {
                id: message_id.clone(),
            },
        };
        match self.classify_native_input(turn_index, &message_id) {
            NativeInput::Foreign => {
                self.append_native_input_node(node, edit);
                None
            }
            NativeInput::Submission(submission) => {
                self.consume_input(turn_index, &submission, node, edit)
            }
            NativeInput::NotInput | NativeInput::HarnessAuthored | NativeInput::Unread => None,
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
    pub(crate) fn consumption_anchor_submission(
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

    /// Report whether the transcript shows this node at its exchange position.
    ///
    /// Ordinary steering awaiting confirmation belongs to status. Typed question responses
    /// stay visible on acceptance; check inputs use the existing check categories instead.
    /// Consumption anchors reserve their eventual position. Interrupted responses remain
    /// in history without appearing as answers in the transcript.
    pub(crate) fn displays_node(&self, node: &ExchangeNode) -> bool {
        match node {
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
                !(compaction.state == crate::provider::CompactionState::Unconfirmed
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

    pub(crate) fn has_input_node(&self, id: &str) -> bool {
        self.input_node(id).is_some()
    }

    pub(crate) fn input_node(&self, id: &str) -> Option<&ExchangeInput> {
        self.input_handle(id)
            .map(|position| self.input_at(position))
    }

    fn input_at(&self, position: SourceHandle) -> &ExchangeInput {
        let ExchangeNode::ExchangeInput { prompt } = &self.node_list[position] else {
            unreachable!("input index must point to an input node");
        };
        prompt
    }

    pub(crate) fn input_nodes(&self) -> impl Iterator<Item = &ExchangeInput> {
        self.content_index
            .input_positions
            .iter()
            .map(|position| self.input_at(position.handle))
    }

    pub(crate) fn pending_status_inputs(&self) -> impl Iterator<Item = &ExchangeInput> {
        self.input_nodes()
            .filter(|input| self.input_waits_in_status(input))
    }

    pub(crate) fn input_waits_in_status(&self, input: &ExchangeInput) -> bool {
        if self.is_finished()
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

    pub(crate) fn awaiting_inputs(&self) -> impl Iterator<Item = &ExchangeInput> {
        self.content_index
            .awaiting_input
            .iter()
            .map(|position| self.input_at(position.handle))
    }

    pub(crate) fn restarted_steering_inputs(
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
    pub(crate) fn confirm_restarted_steering(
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

    pub(crate) fn bind_restarted_steering(
        &mut self,
        id: &str,
        submission: forge_provider_api::SubmissionId,
    ) -> anyhow::Result<()> {
        let position = self
            .input_handle(id)
            .ok_or_else(|| anyhow::anyhow!("restarted steer missing from originating exchange"))?;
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
    pub(crate) fn restore_restarted_steering_consumed(&mut self, id: &str) -> anyhow::Result<()> {
        let position = self
            .input_handle(id)
            .ok_or_else(|| anyhow::anyhow!("consumed steer lost its original row"))?;
        let ExchangeNode::ExchangeInput { prompt } = &mut self.node_list[position] else {
            unreachable!("position matched an input node");
        };
        anyhow::ensure!(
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
    fn consume_input(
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
    pub(crate) fn settle_input_consumption(&mut self) -> bool {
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
    pub(crate) fn close_input_consumption(&mut self) -> bool {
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
    pub(crate) fn append_question_input(
        &mut self,
        intent: InputIntent,
        text: String,
        question: QuestionInput,
        now_ms: i64,
    ) -> anyhow::Result<()> {
        anyhow::ensure!(
            matches!(intent, InputIntent::Clarification | InputIntent::Answer),
            "question feedback requires clarification or answer intent"
        );
        anyhow::ensure!(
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
    pub fn usage(&self) -> crate::provider::usage::TokenUsage {
        self.metrics.usage()
    }
}

/// Represents whether an interaction can still receive provider turns.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ExchangeState {
    Queued,
    Running,
    Finalizing,
    Complete,
    Failed,
    Cancelled,
    Interrupted,
}

#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
/// Records rollback disposition independently from execution completion.
pub enum HistoryDisposition {
    #[default]
    /// The exchange still belongs to the current workspace history.
    Current,
    /// The workspace was restored to the beginning of this exchange.
    RolledBack,
    /// A preceding rollback replaced this exchange's workspace history.
    Superseded,
}

/// Represents one review comment anchored to an interaction diff.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct ExchangeComment {
    pub id: String,
    pub exchange_id: String,
    pub file_path: String,
    pub old_line: Option<u32>,
    pub new_line: Option<u32>,
    pub body: String,
    pub created_at_ms: i64,
}

#[cfg(test)]
mod test {
    use super::*;
    use crate::provider::HarnessEvent;
    use forge_provider_api::{
        AgentMessageRole, InspectableArguments, ItemCompletion, ItemEvent, ItemStart,
        ToolCompletion, ToolDescriptor, ToolItemEvent,
    };

    /// Preserve the original admitted owner for native turn fixtures.
    fn turn_event(
        address: &crate::provider::TurnAddress,
        event: forge_provider_api::TurnEvent,
    ) -> HarnessEvent {
        crate::provider::test_support::native_event(
            address.scope.clone(),
            forge_provider_api::ProviderEvent::Turn {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                event,
            },
        )
    }

    /// Build one inspectable native tool descriptor for lifecycle fixtures.
    fn descriptor() -> ToolDescriptor {
        ToolDescriptor {
            semantics: Default::default(),
            name: "probe".into(),
            title: "Probe".into(),
            arguments: InspectableArguments::new(serde_json::json!({})),
        }
    }

    /// Preserve immutable item ownership for native activity fixtures.
    fn item_event(
        address: &crate::provider::TurnAddress,
        id: &str,
        event: ItemEvent,
    ) -> HarnessEvent {
        crate::turn::test_support::item_event(address, id, event)
    }

    fn interaction() -> Exchange {
        Exchange {
            finalization_error: None,
            collection: None,
            cancellation_requested: false,
            stop_unrecorded_provider_work: false,
            check_owner: None,
            input_message_id: None,
            provider_retry: None,
            agent_id: "primary".into(),
            id: "interaction-one".into(),
            session_id: "session-one".into(),
            ordinal: 1,
            prompt: "inspect the repository".into(),
            opening: crate::exchange::ExchangeOpening::user_text("inspect the repository".into()),
            opening_access_label: None,
            approval_mode: None,
            phase: crate::exchange::ExchangePhase::Running,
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
            turn: Vec::new(),
            turn_by_invocation: Default::default(),
            created_at_ms: 1,
            tool_counter: Default::default(),
            content_index: Default::default(),
            entry: Default::default(),
            node_list: Default::default(),
            metrics: ExchangeMetrics::default(),
            comment: Vec::new(),
            checklist: None,
            closed_input_consumption: Vec::new(),

            question: crate::exchange::ExchangeQuestion::None,
            clock: crate::exchange::ExchangeClock::Paused { elapsed_ms: 0 },
        }
    }

    /// A stop requested during one turn describes only that turn. An exchange that a later turn
    /// reopens, such as a check result delivered after a cancel, recovers as interrupted when an
    /// editor exit ends that later turn, because the user cancelled nothing it did.
    #[test]
    fn new_turn_clears_the_cancellation_of_the_previous_turn() {
        use crate::turn::TurnOutcome;
        let mut exchange = interaction();
        let first = crate::turn::test_support::address(&exchange, "first");
        exchange.start_turn(first.clone(), 10).unwrap();
        exchange.cancellation_requested = true;
        exchange.start_turn(first.clone(), 10).unwrap();
        assert!(
            exchange.cancellation_requested,
            "repeating the running turn's start forgot its cancellation"
        );
        let completed = crate::turn::test_support::completed_event(
            &first,
            TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
            },
            20,
        );
        assert!(exchange.observe_event(&completed, 20).unwrap());
        exchange
            .start_turn(crate::turn::test_support::address(&exchange, "second"), 30)
            .unwrap();
        assert!(
            !exchange.cancellation_requested,
            "the next turn inherited the previous turn's cancellation"
        );
    }

    #[test]
    fn provider_turn_identity_survives_steering_and_rejects_late_tools() {
        use crate::provider::TurnEvent;
        use crate::turn::{TurnOutcome, TurnState};
        let mut exchange = interaction();
        let address = crate::turn::test_support::address(&exchange, "first");
        let mut event = turn_event(
            &address.clone(),
            TurnEvent::Started(forge_provider_api::turn::TurnStarted::new(10)),
        );
        assert!(exchange.observe_event(&event, 10).unwrap());
        event = crate::turn::test_support::message(
            &address,
            "message-one",
            Some(AgentMessageRole::Commentary),
            "Before steering",
        );
        assert!(exchange.observe_event(&event, 10).unwrap());
        exchange
            .append_input(
                crate::exchange::InputIntent::user_text("include enterprise URLs".into()),
                "include enterprise URLs".into(),
                11,
            )
            .unwrap();
        event = crate::turn::test_support::message(
            &address,
            "message-two",
            Some(AgentMessageRole::Response),
            "After steering",
        );
        assert!(exchange.observe_event(&event, 11).unwrap());
        assert_eq!(exchange.turn[0].messages().len(), 2);
        assert_eq!(
            exchange.turn[0].messages()[0].provider_id(),
            &forge_provider_api::ItemId::new("message-one").unwrap()
        );
        assert_eq!(
            exchange.turn[0].messages()[0].delivery(),
            crate::turn::MessageDelivery::Commentary
        );
        assert_eq!(exchange.turn[0].messages()[1].text(), "After steering");
        assert_eq!(
            exchange.turn[0].messages()[1].provider_id(),
            &forge_provider_api::ItemId::new("message-two").unwrap()
        );
        assert_eq!(
            exchange.turn[0].messages()[1].delivery(),
            crate::turn::MessageDelivery::Final
        );
        assert_eq!(exchange.turn.len(), 1);
        let first_id = exchange.turn[0].id().to_owned();
        crate::turn::test_support::tool(
            &mut exchange,
            &address,
            "change",
            ItemStart::FileChange(ToolDescriptor {
                name: "edit".into(),
                title: "edit".into(),
                ..descriptor()
            }),
            [
                ItemEvent::Tool {
                    event: ToolItemEvent::ExecutionStarted,
                },
                ItemEvent::Tool {
                    event: ToolItemEvent::Changes(crate::provider::ProviderChangeSet::from(vec![
                        crate::provider::ProviderFileChange {
                            path: "owned.rs".into(),
                            move_path: None,
                            kind: crate::provider::ProviderChangeKind::Add,
                            diff: "+owned".into(),
                        },
                    ])),
                },
                ItemEvent::Completed(ItemCompletion::FileChange(ToolCompletion {
                    outcome: forge_provider_api::ToolOutcome::Succeeded,
                    descriptor: None,
                    output: None,
                    changes: Default::default(),
                })),
            ],
            12,
        )
        .unwrap();
        let mut changes = ProviderChangeIndex::default();
        changes.record(&exchange);
        assert!(
            changes.paths().contains("owned.rs"),
            "attribution depended on presentation segments"
        );
        assert_eq!(exchange.tools_for_turn(exchange.turn[0].id()).count(), 1);
        event = crate::turn::test_support::completed_event(
            &address.clone(),
            TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
            },
            20,
        );
        assert!(exchange.observe_event(&event, 20).unwrap());
        event = item_event(
            &address,
            "late",
            ItemEvent::Tool {
                event: ToolItemEvent::ExecutionStarted,
            },
        );
        assert!(!exchange.observe_event(&event, 30).unwrap());
        assert_eq!(
            exchange.turn[0].state(),
            TurnState::Finished {
                outcome: TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal
                }
            }
        );
        assert!(exchange.start_turn(address, 40).is_err());
        exchange
            .start_turn(crate::turn::test_support::address(&exchange, "second"), 50)
            .unwrap();
        assert_eq!(exchange.turn.len(), 2);
        assert_ne!(exchange.turn[1].id(), first_id);
        assert!(
            exchange
                .finish(crate::exchange::ExchangeOutcome::Complete, 60)
                .is_err()
        );
        exchange
            .finish(crate::exchange::ExchangeOutcome::Cancelled, 60)
            .unwrap();
        assert_eq!(
            exchange.turn[1].state(),
            TurnState::Finished {
                outcome: TurnOutcome::Interrupted
            }
        );
    }

    /// Preserve native steering evidence arriving after completion without reopening input admission.
    #[test]
    fn finalizing_exchange_retains_acknowledged_input_without_reopening() {
        let mut exchange = interaction();
        let invocation = crate::turn::test_support::address(&exchange, "first").scope;
        exchange.resume(10).unwrap();
        exchange
            .begin_finalization(ExchangeOutcome::Complete, 30)
            .unwrap();
        let prompt = exchange
            .append_acknowledged_input(
                &invocation,
                Some("late-steering".into()),
                None,
                InputIntent::user_text("accepted".into()),
                "accepted".into(),
                40,
            )
            .unwrap();
        assert_eq!(prompt.id, "late-steering");
        assert_eq!(exchange.state(), ExchangeState::Finalizing);
        assert_eq!(exchange.elapsed(100), 20);
        assert!(
            exchange
                .append_input(InputIntent::user_text("new".into()), "new".into(), 50)
                .is_err()
        );
        exchange.finish(ExchangeOutcome::Complete, 60).unwrap();
        let node_count = exchange.node_list.len();
        assert!(
            exchange
                .append_acknowledged_input(
                    &invocation,
                    Some("late-steering".into()),
                    None,
                    InputIntent::user_text("accepted".into()),
                    "accepted".into(),
                    70,
                )
                .is_ok()
        );
        assert_eq!(exchange.node_list.len(), node_count);
        assert!(
            exchange
                .append_acknowledged_input(
                    &invocation,
                    Some("after-terminal".into()),
                    None,
                    InputIntent::user_text("late".into()),
                    "late".into(),
                    70,
                )
                .is_err()
        );
        assert_eq!(exchange.state(), ExchangeState::Complete);
    }

    fn submission(id: &str) -> forge_provider_api::SubmissionId {
        forge_provider_api::SubmissionId::try_from(id.to_owned()).unwrap()
    }

    /// Start one native turn of the fixture exchange under its own invocation.
    fn running_turn(
        exchange: &mut Exchange,
        name: &str,
        now_ms: i64,
    ) -> crate::provider::TurnAddress {
        let address = crate::turn::test_support::address(exchange, name);
        let started = turn_event(
            &address,
            forge_provider_api::TurnEvent::Started(forge_provider_api::turn::TurnStarted::new(
                now_ms,
            )),
        );
        assert!(exchange.observe_event(&started, now_ms).unwrap());
        address
    }

    /// Report one native user item that carries a Forge submission, as providers do at consumption.
    fn echo(
        address: &crate::provider::TurnAddress,
        item_id: &str,
        submission_id: &forge_provider_api::SubmissionId,
    ) -> HarnessEvent {
        item_event(
            address,
            item_id,
            ItemEvent::Started(ItemStart::UserMessage(
                forge_provider_api::UserMessageStart {
                    text: "prefer the short form".into(),
                    submission_id: Some(submission_id.clone()),
                },
            )),
        )
    }

    fn observe(exchange: &mut Exchange, event: &HarnessEvent, now_ms: i64) -> ProviderObservation {
        let HarnessEvent::Native { scope, event, .. } = event else {
            panic!("fixture events are native");
        };
        exchange
            .observe_provider_evidence(scope, event, now_ms, Vec::new())
            .unwrap()
    }

    fn acknowledge(
        exchange: &mut Exchange,
        address: &crate::provider::TurnAddress,
        submission_id: &forge_provider_api::SubmissionId,
        now_ms: i64,
    ) -> ExchangeInput {
        exchange
            .append_acknowledged_input(
                &address.scope,
                Some(format!("input:{}", submission_id.as_str())),
                Some(submission_id.clone()),
                InputIntent::user_text("prefer the short form".into()),
                "prefer the short form".into(),
                now_ms,
            )
            .unwrap()
    }

    /// Name the displayed nodes in order, which is the transcript's exchange order.
    fn displayed(exchange: &Exchange) -> Vec<String> {
        exchange
            .node_list
            .iter()
            .filter(|node| exchange.displays_node(node))
            .map(|node| node.id().to_owned())
            .collect()
    }

    fn consumption(exchange: &Exchange, id: &str) -> InputConsumption {
        exchange
            .node_list
            .iter()
            .find_map(|node| match node {
                ExchangeNode::ExchangeInput { prompt } if prompt.id == id => {
                    Some(prompt.consumption.clone())
                }
                _ => None,
            })
            .expect("input node")
    }

    #[test]
    fn pending_checks_keep_steering_with_the_request_until_the_complete_results()
    -> anyhow::Result<()> {
        let mut exchange = interaction();
        exchange.resume(1)?;
        let original = running_turn(&mut exchange, "original", 1);
        let response =
            |exchange: &mut Exchange, address, id, text, pending| -> anyhow::Result<()> {
                let HarnessEvent::Native { scope, event, .. } = crate::turn::test_support::message(
                    address,
                    id,
                    Some(AgentMessageRole::Response),
                    text,
                ) else {
                    unreachable!()
                };
                exchange.observe_provider_evidence(&scope, &event, 2, pending)?;
                exchange.observe_event(
                    &crate::turn::test_support::message_completed(address, id, text),
                    2,
                )?;
                Ok(())
            };
        let runs = vec!["build".to_owned(), "test".to_owned()];
        response(
            &mut exchange,
            &original,
            "waiting",
            "Waiting for results",
            runs.clone(),
        )?;
        assert!(exchange.response().is_none());
        let steer = submission("steer");
        acknowledge(&mut exchange, &original, &steer, 3);
        observe(&mut exchange, &echo(&original, "steer-echo", &steer), 4);
        let result = |id: &str, complete| forge_provider_api::forge::CheckResult {
            run_id: id.to_owned(),
            exchange_id: "interaction-one".into(),
            state: forge_provider_api::forge::CheckResultState::Failed,
            complete,
            checks: Vec::new(),
        };
        let delivery = |complete| InputIntent::User {
            content: crate::input::UserInputContent::CheckResult {
                result: Box::new(result("build", true)),
                additional_results: vec![result("test", complete)],
            },
        };
        exchange.append_input(delivery(false), "Partial results".into(), 5)?;
        response(
            &mut exchange,
            &original,
            "partial",
            "Test still running",
            runs.clone(),
        )?;
        assert!(exchange.response().is_none());
        exchange.observe_event(
            &crate::turn::test_support::completed_event(
                &original,
                crate::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                },
                6,
            ),
            6,
        )?;
        let continuation = running_turn(&mut exchange, "continuation", 7);
        response(
            &mut exchange,
            &continuation,
            "answer",
            "Completed work",
            runs,
        )?;
        assert!(exchange.response().is_none());
        exchange.append_dispatched_input(
            &continuation.scope,
            Some("results".into()),
            Some(submission("results")),
            delivery(true),
            "Complete results".into(),
            8,
        )?;
        let reopened: Exchange = serde_json::from_value(serde_json::to_value(&exchange)?)?;
        assert_eq!(reopened.response().unwrap().1.text(), "Completed work");
        Ok(())
    }

    #[test]
    fn replaced_response_yields_to_the_first_streaming_text() -> anyhow::Result<()> {
        use crate::turn::test_support;

        let mut exchange = interaction();
        exchange.resume(1)?;
        let original = running_turn(&mut exchange, "original", 1);
        exchange.observe_event(
            &test_support::message(
                &original,
                "answer",
                Some(AgentMessageRole::Response),
                "Original response",
            ),
            2,
        )?;
        exchange.observe_event(
            &test_support::message_completed(&original, "answer", "Original response"),
            2,
        )?;
        assert_eq!(exchange.response().unwrap().1.text(), "Original response");

        exchange.pause_for_restart(3)?;
        exchange.retire_responses_through(0);
        assert!(exchange.response().is_none());
        exchange.resume(4)?;
        let replacement = running_turn(&mut exchange, "replacement", 4);
        assert!(exchange.response().is_none());
        exchange.observe_event(
            &test_support::message(
                &replacement,
                "answer",
                Some(AgentMessageRole::Response),
                "Replacement response",
            ),
            5,
        )?;
        let (_, response) = exchange.response().unwrap();
        assert_eq!(response.state(), crate::turn::MessageState::Streaming);
        assert_eq!(response.text(), "Replacement response");
        Ok(())
    }

    #[test]
    fn continuation_keeps_the_previous_answer_until_its_checks_arrive() -> anyhow::Result<()> {
        use crate::turn::test_support;

        let mut exchange = interaction();
        exchange.resume(1)?;
        let first = running_turn(&mut exchange, "first", 1);
        let result = |run: &str, complete| InputIntent::User {
            content: crate::input::UserInputContent::CheckResult {
                result: Box::new(forge_provider_api::forge::CheckResult {
                    run_id: run.into(),
                    exchange_id: "interaction-one".into(),
                    state: forge_provider_api::forge::CheckResultState::Failed,
                    complete,
                    checks: Vec::new(),
                }),
                additional_results: Vec::new(),
            },
        };
        exchange.append_input(result("first-build", true), "First results".into(), 2)?;
        exchange.observe_event(
            &test_support::message(
                &first,
                "first-answer",
                Some(AgentMessageRole::Response),
                "First answer",
            ),
            3,
        )?;
        exchange.observe_event(
            &test_support::message_completed(&first, "first-answer", "First answer"),
            3,
        )?;
        exchange.observe_event(
            &test_support::completed_event(
                &first,
                crate::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                },
                4,
            ),
            4,
        )?;
        let second = running_turn(&mut exchange, "second", 5);
        exchange.append_dispatched_input(
            &second.scope,
            Some("follow-up".into()),
            Some(submission("follow-up")),
            InputIntent::user_text("Next request".into()),
            "Next request".into(),
            5,
        )?;
        exchange.append_input(result("next-build", false), "Partial results".into(), 6)?;

        let respond = |exchange: &mut Exchange, id, text, at| -> anyhow::Result<()> {
            let HarnessEvent::Native { scope, event, .. } =
                test_support::message(&second, id, Some(AgentMessageRole::Response), text)
            else {
                unreachable!()
            };
            exchange.observe_provider_evidence(&scope, &event, at, vec!["next-build".into()])?;
            Ok(())
        };
        respond(&mut exchange, "waiting", "Waiting", 7)?;
        let read_last = |exchange: &Exchange| {
            exchange
                .response()
                .map(|(_, message)| message.text().to_owned())
        };
        assert_eq!(read_last(&exchange).as_deref(), Some("First answer"));
        exchange.append_input(result("next-build", true), "Complete results".into(), 8)?;
        assert_eq!(read_last(&exchange).as_deref(), Some("First answer"));
        respond(&mut exchange, "last-answer", "Final answer", 9)?;
        assert_eq!(read_last(&exchange).as_deref(), Some("Final answer"));
        let reopened: Exchange = serde_json::from_value(serde_json::to_value(&exchange)?)?;
        assert_eq!(read_last(&reopened).as_deref(), Some("Final answer"));
        Ok(())
    }

    /// Keep a deferred steer's prompt ahead of the continuation's already published output.
    #[test]
    fn dispatched_steer_precedes_output_that_arrived_before_acknowledgement() {
        let mut exchange = interaction();
        exchange.resume(1).unwrap();
        let original = running_turn(&mut exchange, "original", 1);
        crate::turn::test_support::tool(
            &mut exchange,
            &original,
            "background",
            ItemStart::CommandExecution(descriptor()),
            [
                ItemEvent::Tool {
                    event: ToolItemEvent::ExecutionStarted,
                },
                ItemEvent::Tool {
                    event: ToolItemEvent::Backgrounded,
                },
            ],
            1,
        )
        .unwrap();
        let original_response = crate::turn::test_support::message(
            &original,
            "original-response",
            Some(AgentMessageRole::Response),
            "Original response",
        );
        assert!(exchange.observe_event(&original_response, 2).unwrap());
        let original_response_completed = crate::turn::test_support::message_completed(
            &original,
            "original-response",
            "Original response",
        );
        assert!(
            exchange
                .observe_event(&original_response_completed, 2)
                .unwrap()
        );
        let mut expected_rows = displayed(&exchange);
        let original_finished = crate::turn::test_support::completed_event(
            &original,
            crate::turn::TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
            },
            3,
        );
        assert!(exchange.observe_event(&original_finished, 3).unwrap());

        let continuation = running_turn(&mut exchange, "continuation", 4);
        let continuation_commentary = crate::turn::test_support::message(
            &continuation,
            "continuation-progress",
            Some(AgentMessageRole::Commentary),
            "Checking the next request",
        );
        assert!(exchange.observe_event(&continuation_commentary, 5).unwrap());
        let continuation_row = displayed(&exchange).last().unwrap().clone();
        let prompt = exchange
            .append_dispatched_input(
                &continuation.scope,
                Some("deferred-steer".into()),
                Some(submission("deferred-steer")),
                InputIntent::user_text("Prefer the short form".into()),
                "Prefer the short form".into(),
                6,
            )
            .unwrap();

        assert_eq!(prompt.consumption, InputConsumption::Consumed);
        expected_rows.extend([prompt.id, continuation_row]);
        assert_eq!(displayed(&exchange), expected_rows);
        let late = item_event(
            &original,
            "background",
            ItemEvent::Tool {
                event: ToolItemEvent::Output(forge_provider_api::TextUpdate::Append(
                    "Late output".into(),
                )),
            },
        );
        assert!(exchange.observe_event(&late, 7).unwrap());
        assert_eq!(exchange.response().unwrap().1.text(), "Original response");
        let (turn, tool) = exchange.tools().next().expect("original tool");
        assert_eq!(turn.provider(), &original);
        assert_eq!(&*tool.output, "Late output");
        assert!(
            exchange
                .turn_by_address(&continuation)
                .unwrap()
                .messages()
                .iter()
                .any(|message| message.text() == "Checking the next request")
        );
    }

    /// Only the matching replacement echo confirms the steer; neither echo creates a user row.
    #[test]
    fn replacement_echo_confirms_the_existing_steer() {
        let mut exchange = interaction();
        exchange.resume(1).unwrap();
        let first = running_turn(&mut exchange, "first", 1);
        let prompt = acknowledge(&mut exchange, &first, &submission("steer"), 2);
        exchange.pause_for_restart(3).unwrap();
        exchange.resume(4).unwrap();
        let next = running_turn(&mut exchange, "second", 4);
        let replacement = submission("replacement");
        exchange
            .bind_restarted_steering(&prompt.id, replacement.clone())
            .unwrap();
        observe(
            &mut exchange,
            &echo(&next, "foreign", &submission("other")),
            5,
        );
        assert_eq!(
            consumption(&exchange, &prompt.id),
            InputConsumption::Unconfirmed
        );
        observe(
            &mut exchange,
            &echo(&next, "replacement-echo", &replacement),
            6,
        );
        assert_eq!(
            consumption(&exchange, &prompt.id),
            InputConsumption::Consumed
        );
        assert_eq!(
            displayed(&exchange)
                .iter()
                .filter(|id| **id == prompt.id)
                .count(),
            1
        );
    }

    /// A Ctrl-I steer leaves the status area as soon as the replacement turn adopts it as its
    /// prompt, before the replacement reports consumption.
    #[test]
    fn steer_carried_into_a_replacement_leaves_the_status_area() {
        let mut exchange = interaction();
        exchange.resume(1).unwrap();
        let first = running_turn(&mut exchange, "first", 1);
        let prompt = acknowledge(&mut exchange, &first, &submission("steer"), 2);
        exchange.pause_for_restart(3).unwrap();
        exchange.resume(4).unwrap();
        assert!(
            exchange
                .pending_status_inputs()
                .any(|input| input.id == prompt.id),
            "the unread steer waits in status until a replacement adopts it"
        );
        exchange
            .bind_restarted_steering(&prompt.id, submission("replacement"))
            .unwrap();
        assert!(
            exchange
                .pending_status_inputs()
                .all(|input| input.id != prompt.id)
        );
        assert!(displayed(&exchange).iter().any(|id| *id == prompt.id));
    }

    /// Acknowledgement waits for consumption, and the echo places the row where it arrived.
    #[test]
    fn steering_echo_consumes_acknowledged_input_at_its_position() {
        let mut exchange = interaction();
        exchange.resume(1).unwrap();
        let address = running_turn(&mut exchange, "first", 1);
        let steer = submission("steer");
        let before = crate::turn::test_support::message(
            &address,
            "before",
            Some(AgentMessageRole::Commentary),
            "Reading files",
        );
        assert!(exchange.observe_event(&before, 2).unwrap());
        let prompt = acknowledge(&mut exchange, &address, &steer, 3);
        assert_eq!(
            prompt.consumption,
            InputConsumption::AwaitingConsumption {
                invocation: address.scope.clone()
            }
        );
        assert!(!displayed(&exchange).contains(&prompt.id));
        assert_eq!(exchange.awaiting_inputs().count(), 1);
        // Acknowledgement leaves the current message streaming, so a delta still extends it.
        let delta = item_event(
            &address,
            "before",
            ItemEvent::Message {
                event: forge_provider_api::MessageItemEvent::Delta(" and tests".into()),
            },
        );
        assert!(exchange.observe_event(&delta, 4).unwrap());
        assert_eq!(
            exchange.turn[0].messages()[0].text(),
            "Reading files and tests"
        );

        let consumed = observe(&mut exchange, &echo(&address, "echo", &steer), 5);
        assert_eq!(
            consumed.consumed_input.map(|input| input.id),
            Some(prompt.id.clone())
        );
        assert_eq!(
            consumption(&exchange, &prompt.id),
            InputConsumption::Consumed
        );
        let after = crate::turn::test_support::message(
            &address,
            "after",
            Some(AgentMessageRole::Response),
            "Short form",
        );
        assert!(exchange.observe_event(&after, 6).unwrap());
        let order = displayed(&exchange);
        let row = order.iter().position(|id| *id == prompt.id).unwrap();
        let response = order
            .iter()
            .position(|id| id.ends_with(":message:3"))
            .unwrap();
        assert!(row < response, "{order:?}");

        // Neither a repeated report nor a repeated acknowledgement moves the row or closes output.
        let repeated = observe(&mut exchange, &echo(&address, "echo-again", &steer), 7);
        assert!(repeated.consumed_input.is_none());
        let streaming = item_event(
            &address,
            "after",
            ItemEvent::Message {
                event: forge_provider_api::MessageItemEvent::Delta(" answer".into()),
            },
        );
        assert!(exchange.observe_event(&streaming, 8).unwrap());
        assert_eq!(exchange.turn[0].messages()[2].text(), "Short form answer");
        assert_eq!(
            acknowledge(&mut exchange, &address, &steer, 9).id,
            prompt.id
        );
        assert_eq!(displayed(&exchange), order);
    }

    /// A tool that starts after a consumed steering message is owned after that message, not by
    /// the reasoning paragraph written before it.
    #[test]
    fn tools_after_a_steering_message_are_owned_after_it() {
        let mut exchange = interaction();
        exchange.resume(1).unwrap();
        let address = running_turn(&mut exchange, "first", 1);
        let before = crate::turn::test_support::message(
            &address,
            "before",
            Some(AgentMessageRole::Commentary),
            "Reading files",
        );
        assert!(exchange.observe_event(&before, 2).unwrap());
        let start = |name: &str| {
            forge_provider_api::ItemStart::CommandExecution(forge_provider_api::ToolDescriptor {
                semantics: Default::default(),
                name: name.into(),
                title: name.into(),
                arguments: forge_provider_api::InspectableArguments::new(serde_json::json!({})),
            })
        };
        crate::turn::test_support::tool(
            &mut exchange,
            &address,
            "earlier",
            start("earlier"),
            [],
            3,
        )
        .unwrap();
        let steer = submission("steer");
        let prompt = acknowledge(&mut exchange, &address, &steer, 4);
        observe(&mut exchange, &echo(&address, "echo", &steer), 5);
        crate::turn::test_support::tool(&mut exchange, &address, "later", start("later"), [], 6)
            .unwrap();
        let owner = |tool_id: &str| {
            exchange
                .entry
                .iter()
                .position(|entry| {
                    matches!(entry, super::super::ExchangeEntry::Commentary { commentary }
                        if commentary.tool.iter().any(|tools| tools.store.get(tool_id).is_some()))
                })
                .unwrap()
        };
        let steering = exchange
            .entry
            .iter()
            .position(|entry| entry.id() == prompt.id)
            .unwrap();
        assert!(owner("earlier") < steering, "{:#?}", exchange.entry);
        assert!(steering < owner("later"), "{:#?}", exchange.entry);
    }

    #[test]
    fn steering_move_preserves_unrelated_source_placements() {
        let mut exchange = interaction();
        exchange.resume(1).unwrap();
        let address = running_turn(&mut exchange, "first", 1);
        let steer = submission("steer");
        let prompt = acknowledge(&mut exchange, &address, &steer, 2);
        let input = exchange.content_node_handle(&prompt.id).unwrap();
        let tool_id = forge_provider_api::ItemId::new("tool").unwrap();
        crate::turn::test_support::tool(
            &mut exchange,
            &address,
            tool_id.as_str(),
            forge_provider_api::ItemStart::CommandExecution(forge_provider_api::ToolDescriptor {
                semantics: Default::default(),
                name: "shell".into(),
                title: "Read files".into(),
                arguments: forge_provider_api::InspectableArguments::new(serde_json::json!({})),
            }),
            [],
            3,
        )
        .unwrap();
        let turn = exchange.turn[0].id().to_owned();
        let tool_node = format!("{turn}:content:{tool_id}");
        let tool = exchange.content_node_handle(&tool_node).unwrap();
        let tool_position = exchange.node_list.position(tool);
        let owner = exchange
            .tool_history_location(&turn, &tool_id)
            .unwrap()
            .0
            .to_owned();
        assert!(exchange.node_list.rank(input) < exchange.node_list.rank(tool));

        observe(&mut exchange, &echo(&address, "echo", &steer), 4);

        assert_eq!(exchange.content_node_handle(&prompt.id), Some(input));
        assert_eq!(exchange.content_node_handle(&tool_node), Some(tool));
        assert_eq!(exchange.node_list.position(tool), tool_position);
        assert!(exchange.node_list.rank(tool) < exchange.node_list.rank(input));
        assert_eq!(
            exchange.tool_history_location(&turn, &tool_id),
            Some((owner.as_str(), 0, 0))
        );
        assert_eq!(
            exchange.running_tools().next().map(|(_, item, _)| item),
            Some(&tool_id)
        );
        let entry_position = |id: &str| {
            exchange
                .entry
                .iter()
                .position(|entry| entry.id() == id)
                .unwrap()
        };
        assert!(entry_position(&owner) < entry_position(&prompt.id));
    }

    #[test]
    fn rejected_first_tool_event_leaves_the_item_unadmitted() -> anyhow::Result<()> {
        use forge_provider_api::{ItemEvent, ItemStart, TextUpdate, ToolDescriptor, ToolItemEvent};

        let mut exchange = interaction();
        let address = running_turn(&mut exchange, "first", 1);
        let start = item_event(
            &address,
            "command",
            ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
                title: "Run command".into(),
                name: "shell".into(),
                semantics: Default::default(),
                arguments: forge_provider_api::InspectableArguments::new(serde_json::json!({})),
            })),
        );
        let output = item_event(
            &address,
            "command",
            ItemEvent::Tool {
                event: ToolItemEvent::Output(TextUpdate::Append("output".into())),
            },
        );
        let before = serde_json::to_value(&exchange)?;
        assert!(exchange.observe_event(&output, 2).is_err());
        assert_eq!(serde_json::to_value(&exchange)?, before);
        assert!(exchange.observe_event(&start, 3)?);
        assert!(!exchange.observe_event(&start, 4)?);
        assert!(exchange.observe_event(&output, 5)?);
        assert_eq!(exchange.tool_counter.total, 1);
        assert_eq!(exchange.tools().count(), 1);
        Ok(())
    }

    #[test]
    fn running_tool_index_preserves_ties_and_detached_owners_after_reload() -> anyhow::Result<()> {
        use forge_provider_api::ToolOutcome;
        use forge_provider_api::turn::{TurnCompletionReason, TurnOutcome};

        let mut exchange = interaction();
        exchange.resume(1)?;
        let address = running_turn(&mut exchange, "first", 1);
        let tool_event = |id, event| item_event(&address, id, ItemEvent::Tool { event });
        for (id, title) in [("earlier", "Earlier"), ("later", "Later")] {
            exchange.observe_event(
                &item_event(
                    &address,
                    id,
                    ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
                        title: title.into(),
                        ..descriptor()
                    })),
                ),
                2,
            )?;
        }
        assert_eq!(exchange.running_tool_label().as_deref(), Some("Later (+1)"));
        exchange.observe_event(&tool_event("later", ToolItemEvent::ExecutionStarted), 3)?;
        exchange.observe_event(&tool_event("earlier", ToolItemEvent::ExecutionStarted), 3)?;
        assert_eq!(exchange.running_tool_label().as_deref(), Some("Later (+1)"));

        exchange.observe_event(&tool_event("earlier", ToolItemEvent::Backgrounded), 4)?;
        exchange.observe_event(
            &crate::turn::test_support::completed_event(
                &address,
                TurnOutcome::Completed {
                    stop_reason: TurnCompletionReason::Normal,
                },
                5,
            ),
            5,
        )?;
        assert_eq!(exchange.running_tool_label().as_deref(), Some("Earlier"));
        let mut restored: Exchange = serde_json::from_value(serde_json::to_value(&exchange)?)?;
        assert_eq!(restored.running_tool_label().as_deref(), Some("Earlier"));
        restored.observe_event(
            &item_event(
                &address,
                "earlier",
                ItemEvent::Completed(ItemCompletion::CommandExecution(ToolCompletion {
                    outcome: ToolOutcome::Succeeded,
                    descriptor: None,
                    output: None,
                    changes: Default::default(),
                })),
            ),
            6,
        )?;
        assert_eq!(restored.running_tool_label(), None);
        Ok(())
    }

    #[test]
    fn compaction_projection_updates_one_retained_source_row() -> anyhow::Result<()> {
        let mut source = interaction();
        source.resume(1)?;
        let mut projected = interaction();
        projected.resume(1)?;
        let prompt = projected.prompt.as_ptr();
        let compaction = crate::provider::Compaction {
            id: "compaction".into(),
            thread_id: "thread".into(),
            state: crate::provider::CompactionState::Running,
            manual: false,
            started_at_ms: Some(2),
            completed_at_ms: None,
            result: Default::default(),
        };
        let position = source.observe_compaction(compaction.clone(), 2);
        assert_eq!(projected.project_compaction(&source, position)?, Some(true));
        let position = source.observe_compaction(
            crate::provider::Compaction {
                state: crate::provider::CompactionState::Completed,
                completed_at_ms: Some(3),
                ..compaction
            },
            3,
        );
        assert_eq!(projected.project_compaction(&source, position)?, Some(true));
        assert_eq!(
            projected.project_compaction(&source, position)?,
            Some(false)
        );
        assert_eq!(projected.source_node_count(), 1);
        assert_eq!(projected.prompt.as_ptr(), prompt);
        assert_eq!(
            crate::codec::to_value(&projected.node_list)?,
            crate::codec::to_value(&source.node_list)?
        );
        Ok(())
    }

    #[test]
    fn unacknowledged_echo_preserves_order_after_reload() -> anyhow::Result<()> {
        let mut exchange = interaction();
        exchange.resume(1)?;
        let address = running_turn(&mut exchange, "first", 1);
        exchange.observe_event(
            &crate::turn::test_support::message(
                &address,
                "answer",
                Some(AgentMessageRole::Response),
                "First answer",
            ),
            2,
        )?;
        exchange.observe_event(
            &crate::turn::test_support::message_completed(&address, "answer", "First answer"),
            3,
        )?;
        let first = submission("first-steer");
        let second = submission("second-steer");
        observe(&mut exchange, &echo(&address, "first-echo", &first), 4);
        let mut exchange: Exchange = serde_json::from_value(serde_json::to_value(&exchange)?)?;
        observe(&mut exchange, &echo(&address, "second-echo", &second), 5);
        let second_input = acknowledge(&mut exchange, &address, &second, 6);
        let first_input = acknowledge(&mut exchange, &address, &first, 7);
        assert!(first_input.consumption.is_consumed());
        assert!(second_input.consumption.is_consumed());
        assert_eq!(
            exchange
                .input_nodes()
                .map(|input| input.id.as_str())
                .collect::<Vec<_>>(),
            [first_input.id.as_str(), second_input.id.as_str()]
        );
        Ok(())
    }

    /// An echo that precedes acknowledgement reserves the input's position, even past completion.
    #[test]
    fn early_echo_anchors_acknowledgement_before_later_output() {
        let mut exchange = interaction();
        exchange.resume(1).unwrap();
        let address = running_turn(&mut exchange, "first", 1);
        let steer = submission("steer");
        let early = observe(&mut exchange, &echo(&address, "echo", &steer), 2);
        assert!(early.changed && early.consumed_input.is_none());
        let after = crate::turn::test_support::message(
            &address,
            "after",
            Some(AgentMessageRole::Response),
            "Short form",
        );
        assert!(exchange.observe_event(&after, 3).unwrap());
        let completed =
            crate::turn::test_support::message_completed(&address, "after", "Short form");
        assert!(exchange.observe_event(&completed, 3).unwrap());
        let completed = crate::turn::test_support::completed_event(
            &address,
            crate::turn::TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
            },
            4,
        );
        assert!(exchange.observe_event(&completed, 4).unwrap());
        assert!(
            displayed(&exchange)
                .iter()
                .all(|id| !id.ends_with(":message:1")),
            "the anchor rendered as a native user row"
        );
        // The retained anchor survives serialization with its turn and submission identity.
        let mut exchange: Exchange =
            serde_json::from_value(serde_json::to_value(&exchange).unwrap()).unwrap();
        let anchor = exchange.node_list.handle_at(0).unwrap();
        let response = exchange.node_list.handle_at(1).unwrap();
        let response_position = exchange.node_list.position(response);
        let messages_before = exchange.turn[0].messages().len();
        let prompt = acknowledge(&mut exchange, &address, &steer, 5);
        assert_eq!(prompt.consumption, InputConsumption::Consumed);
        assert_eq!(exchange.turn[0].messages().len(), messages_before);
        assert_eq!(exchange.content_node_handle(&prompt.id), Some(anchor));
        assert_eq!(exchange.node_list.position(response), response_position);
        let order = displayed(&exchange);
        let row = order.iter().position(|id| *id == prompt.id).unwrap();
        let response = order
            .iter()
            .position(|id| id.ends_with(":message:2"))
            .unwrap();
        assert!(row < response, "{order:?}");
        let rows = exchange
            .node_list
            .iter()
            .filter(|node| matches!(node, ExchangeNode::ExchangeInput { .. }))
            .count();
        acknowledge(&mut exchange, &address, &steer, 6);
        assert_eq!(
            exchange
                .node_list
                .iter()
                .filter(|node| matches!(node, ExchangeNode::ExchangeInput { .. }))
                .count(),
            rows
        );
    }

    #[test]
    fn rejected_question_feedback_restores_the_input_tail() -> anyhow::Result<()> {
        let mut exchange = interaction();
        exchange.resume(1)?;
        let question = QuestionInput {
            set_id: "review".into(),
            question_id: None,
            answer: Vec::new(),
        };
        let prompt = format!("{}:input:1", exchange.id);
        let previous = serde_json::to_value(&exchange)?;
        let error = exchange
            .commit_question_feedback("feedback".into(), question.clone(), 2, |staged| {
                assert!(staged.has_input_node(&prompt));
                Err::<(), _>(anyhow::anyhow!("feedback rejected"))
            })
            .unwrap_err();
        assert_eq!(error.to_string(), "feedback rejected");
        assert_eq!(serde_json::to_value(&exchange)?, previous);
        assert!(!exchange.has_input_node(&prompt));
        assert_eq!(exchange.input_nodes().count(), 0);

        exchange.commit_question_feedback("feedback".into(), question, 2, |staged| {
            assert_eq!(staged.input_nodes().count(), 1);
            assert!(staged.has_input_node(&prompt));
            Ok(())
        })?;
        assert!(exchange.has_input_node(&prompt));
        Ok(())
    }

    /// Terminal coverage is not consumption evidence, whatever the outcome; settlement is.
    #[test]
    fn collected_finish_restores_changed_state_on_commit_failure() -> anyhow::Result<()> {
        let address = crate::turn::test_support::address(&interaction(), "first");
        let event = crate::turn::test_support::completed_event(
            &address,
            crate::turn::TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
            },
            3,
        );
        let collected = || -> anyhow::Result<(Exchange, String)> {
            let mut exchange = interaction();
            exchange.resume(1)?;
            let address = running_turn(&mut exchange, "first", 1);
            let prompt = acknowledge(&mut exchange, &address, &submission("steer"), 2);
            assert!(exchange.observe_event(&event, 3)?);
            exchange.collection = Some(ExchangeCollection::Settling);
            exchange.observe_blocker("agent_wait".into(), true, 4);
            exchange.metrics.user_wait_resume = true;
            exchange.set_awaiting_input(true);
            Ok((exchange, prompt.id))
        };
        let (exchange, id) = collected()?;
        let initial = crate::codec::to_value(&exchange)?;
        let original_prompt = exchange.prompt.as_ptr();
        let mut exchange = ActiveExchange::new(exchange);
        let failure = exchange
            .commit_finish(ExchangeOutcome::Complete, 10, |staged, _| {
                assert!(staged.is_finished());
                assert_eq!(consumption(staged, &id), InputConsumption::Unconfirmed);
                Err::<(), _>(anyhow::anyhow!("checkpoint write refused"))
            })
            .expect_err("writer refused close");
        assert_eq!(failure.to_string(), "checkpoint write refused");
        assert!(exchange.metrics.user_wait_resume);
        assert!(exchange.awaiting_inputs().any(|input| input.id == id));
        assert_eq!(crate::codec::to_value(&*exchange)?, initial);
        let (mut expected, _) = collected()?;
        expected.finish(ExchangeOutcome::Complete, 10)?;
        exchange.commit_finish(ExchangeOutcome::Complete, 10, |_, _| Ok(()))?;
        assert!(exchange.awaiting_inputs().next().is_none());
        assert_eq!(
            crate::codec::to_value(&*exchange)?,
            crate::codec::to_value(&expected)?
        );
        assert_eq!(exchange.prompt.as_ptr(), original_prompt);
        Ok(())
    }

    #[test]
    fn stop_receipt_owns_only_messages_still_streaming() -> anyhow::Result<()> {
        use crate::turn::MessageState;
        use forge_provider_api::{
            AgentMessageRole, ItemCompletion, MessageCompletion, MessageOutcome,
        };

        let mut exchange = interaction();
        exchange.resume(1)?;
        let address = running_turn(&mut exchange, "first", 1);
        exchange.observe_event(
            &crate::turn::test_support::message(
                &address,
                "complete",
                Some(AgentMessageRole::Response),
                "Complete answer",
            ),
            2,
        )?;
        exchange.observe_event(
            &item_event(
                &address,
                "complete",
                ItemEvent::Completed(ItemCompletion::AgentMessage(MessageCompletion {
                    text: "Complete answer".to_owned().into(),
                    outcome: MessageOutcome::Completed,
                })),
            ),
            3,
        )?;
        exchange.observe_event(
            &crate::turn::test_support::message(&address, "streaming", None, "Draft"),
            4,
        )?;
        exchange.cancellation_requested = true;
        let before = crate::codec::to_value(&exchange)?;
        let error = exchange.commit_stop(5, |stopped, edits| {
            assert_eq!(stopped.state(), ExchangeState::Cancelled);
            let mut turns = edits.interrupted_turns();
            let (turn, ids) = turns.next().expect("Stop owns the running turn");
            assert_eq!(ids.len(), 1);
            assert_eq!(turn.messages()[0].state(), MessageState::Completed);
            assert_eq!(turn.messages()[1].state(), MessageState::Interrupted);
            assert_eq!(ids[0], turn.messages()[1].id());
            assert!(turns.next().is_none());
            Err::<(), _>(anyhow::anyhow!("Stop write refused"))
        });
        assert_eq!(error.unwrap_err().to_string(), "Stop write refused");
        assert_eq!(crate::codec::to_value(&exchange)?, before);
        Ok(())
    }

    #[test]
    fn checkpoint_finish_restores_running_execution_on_commit_failure() -> anyhow::Result<()> {
        let running = || -> anyhow::Result<Exchange> {
            let mut exchange = interaction();
            exchange.resume(1)?;
            let address = running_turn(&mut exchange, "first", 1);
            exchange.observe_event(
                &item_event(
                    &address,
                    "command",
                    ItemEvent::Started(ItemStart::CommandExecution(descriptor())),
                ),
                2,
            )?;
            exchange.observe_event(
                &item_event(
                    &address,
                    "command",
                    ItemEvent::Tool {
                        event: ToolItemEvent::ExecutionStarted,
                    },
                ),
                3,
            )?;
            exchange.observe_event(
                &crate::turn::test_support::message(&address, "prose", None, "Pending answer"),
                4,
            )?;
            Ok(exchange)
        };
        let mut exchange = running()?;
        let before = crate::codec::to_value(&exchange)?;
        let original_prompt = exchange.prompt.as_ptr();
        let tool_duration = exchange.tool_duration(8);
        let failure = exchange.commit_finish(ExchangeOutcome::Failed, 9, |staged, receipt| {
            assert!(receipt.is_none());
            assert!(staged.is_finished());
            assert_eq!(staged.tool_counter.running, 0);
            assert_eq!(staged.tool_counter.failed, 1);
            assert_eq!(
                staged.turn[0].messages()[0].state(),
                crate::turn::MessageState::Interrupted
            );
            assert!(staged.has_final_assistant());
            Err::<(), _>(anyhow::anyhow!("checkpoint write refused"))
        });
        assert_eq!(failure.unwrap_err().to_string(), "checkpoint write refused");
        assert_eq!(crate::codec::to_value(&exchange)?, before);
        assert_eq!(exchange.tool_duration(8), tool_duration);
        assert_eq!(exchange.running_tools().count(), 1);
        assert_eq!(exchange.turn[0].streaming_message_ids().count(), 1);
        assert!(!exchange.has_final_assistant());
        assert_eq!(exchange.tool_counter.failed, 0);

        let mut expected = running()?;
        expected.finish(ExchangeOutcome::Failed, 9)?;
        exchange.commit_finish(ExchangeOutcome::Failed, 9, |_, _| Ok(()))?;
        assert_eq!(
            crate::codec::to_value(&exchange)?,
            crate::codec::to_value(&expected)?
        );
        assert_eq!(exchange.tool_duration(9), expected.tool_duration(9));
        assert_eq!(exchange.prompt.as_ptr(), original_prompt);
        Ok(())
    }

    #[test]
    fn covered_input_without_echo_waits_until_settlement() {
        for outcome in [
            crate::turn::TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
            },
            crate::turn::TurnOutcome::Interrupted,
        ] {
            let mut exchange = interaction();
            exchange.resume(1).unwrap();
            let address = running_turn(&mut exchange, "first", 1);
            let prompt = acknowledge(&mut exchange, &address, &submission("steer"), 2);
            let completed = crate::turn::test_support::completed_event(&address, outcome, 3);
            assert!(exchange.observe_event(&completed, 3).unwrap());
            assert!(matches!(
                consumption(&exchange, &prompt.id),
                InputConsumption::AwaitingConsumption { .. }
            ));
            let exchange_outcome = match outcome {
                crate::turn::TurnOutcome::Completed { .. } => ExchangeOutcome::Complete,
                _ => ExchangeOutcome::Interrupted,
            };
            exchange.finish(exchange_outcome, 4).unwrap();
            assert_eq!(
                consumption(&exchange, &prompt.id),
                InputConsumption::Unconfirmed
            );
            assert!(displayed(&exchange).contains(&prompt.id));
        }
        // A failed exchange settles a still-running turn and its awaiting input together.
        let mut exchange = interaction();
        exchange.resume(1).unwrap();
        let address = running_turn(&mut exchange, "first", 1);
        let prompt = acknowledge(&mut exchange, &address, &submission("steer"), 2);
        exchange.finish(ExchangeOutcome::Failed, 3).unwrap();
        assert_eq!(
            consumption(&exchange, &prompt.id),
            InputConsumption::Unconfirmed
        );
    }

    /// Evidence from another invocation or turn cannot consume or position an input.
    #[test]
    fn foreign_evidence_cannot_consume_input() {
        let mut exchange = interaction();
        exchange.resume(1).unwrap();
        let first = running_turn(&mut exchange, "first", 1);
        let steer = submission("steer");
        let prompt = acknowledge(&mut exchange, &first, &steer, 2);
        // A turn the exchange never admitted reports nothing.
        let unknown = crate::turn::test_support::address(&exchange, "unknown");
        assert!(!observe(&mut exchange, &echo(&unknown, "echo", &steer), 3).changed);
        let mut foreign = interaction();
        foreign.id = "interaction-two".into();
        let foreign_address = crate::turn::test_support::address(&foreign, "first");
        assert!(!observe(&mut exchange, &echo(&foreign_address, "echo", &steer), 3).changed);
        // A later invocation of the same exchange cannot consume the first invocation's input.
        let completed = crate::turn::test_support::completed_event(
            &first,
            crate::turn::TurnOutcome::Interrupted,
            4,
        );
        assert!(exchange.observe_event(&completed, 4).unwrap());
        let second = running_turn(&mut exchange, "second", 5);
        let report = observe(&mut exchange, &echo(&second, "echo", &steer), 6);
        assert!(report.consumed_input.is_none());
        assert!(matches!(
            consumption(&exchange, &prompt.id),
            InputConsumption::AwaitingConsumption { invocation } if invocation == first.scope
        ));
    }

    #[test]
    fn failed_native_echo_admission_restores_steering_and_source_order() -> anyhow::Result<()> {
        let mut exchange = interaction();
        exchange.resume(1)?;
        let address = running_turn(&mut exchange, "first", 1);
        let pending = submission("pending");
        let prompt = acknowledge(&mut exchange, &address, &pending, 2);
        exchange.observe_event(
            &crate::turn::test_support::message(&address, "later", None, "Later content"),
            3,
        )?;
        let before = crate::codec::to_value(&exchange)?;
        let early = submission("early");
        for submission in [&pending, &early] {
            let event = echo(&address, "rejected-echo", submission);
            let observation = observe(&mut exchange, &event, 4);
            assert!(observation.changed);
            exchange.restore_stream_observation(
                observation.stream_undo.context("staged echo rollback")?,
            );
            assert_eq!(crate::codec::to_value(&exchange)?, before);
            assert!(
                exchange
                    .consumption_anchor(&address.scope, submission)
                    .is_none()
            );
            assert_eq!(
                exchange
                    .awaiting_inputs()
                    .map(|input| input.id.as_str())
                    .collect::<Vec<_>>(),
                [prompt.id.as_str()]
            );
        }
        let report = observe(&mut exchange, &echo(&address, "rejected-echo", &pending), 5);
        assert_eq!(report.consumed_input.map(|input| input.id), Some(prompt.id));
        Ok(())
    }

    /// Recovery closes consumption evidence, so late acknowledgement cannot recreate waiting state.
    #[test]
    fn closed_consumption_settles_late_acknowledgement() {
        let mut exchange = interaction();
        exchange.resume(1).unwrap();
        let address = running_turn(&mut exchange, "first", 1);
        let waiting = acknowledge(&mut exchange, &address, &submission("waiting"), 2);
        exchange
            .begin_finalization(ExchangeOutcome::Complete, 3)
            .unwrap();
        assert!(exchange.close_input_consumption());
        assert!(!exchange.close_input_consumption());
        assert_eq!(
            consumption(&exchange, &waiting.id),
            InputConsumption::Unconfirmed
        );
        let mut exchange: Exchange =
            serde_json::from_value(serde_json::to_value(&exchange).unwrap()).unwrap();
        let late = acknowledge(&mut exchange, &address, &submission("late"), 4);
        assert_eq!(late.consumption, InputConsumption::Unconfirmed);
        assert_eq!(exchange.awaiting_inputs().count(), 0);
        // Without closure, a finalizing exchange still waits for its normal finish.
        let mut open = interaction();
        open.resume(1).unwrap();
        let address = running_turn(&mut open, "first", 1);
        open.begin_finalization(ExchangeOutcome::Complete, 2)
            .unwrap();
        let late = acknowledge(&mut open, &address, &submission("late"), 3);
        assert!(late.is_awaiting_consumption());
    }

    /// A continuation paused after the provider echoed its instruction, and perhaps reasoned
    /// without a visible summary, still produced nothing to show. Visible reasoning counts.
    #[test]
    fn echo_and_empty_reasoning_leave_a_continuation_output_free() {
        let continuation = |name: &str| {
            let mut exchange = interaction();
            exchange.opening = crate::exchange::ExchangeOpening::TaskContinuation {
                reason: "The active task requires another turn".into(),
            };
            exchange.resume(1).unwrap();
            let address = running_turn(&mut exchange, name, 1);
            observe(&mut exchange, &echo(&address, "echo", &submission(name)), 2);
            (exchange, address)
        };
        let (mut echoed, address) = continuation("echoed");
        assert!(echoed.is_output_free_continuation());
        observe(
            &mut echoed,
            &crate::turn::test_support::reasoning(
                &address,
                "hidden",
                forge_provider_api::ReasoningKind::Summary,
                "",
            ),
            3,
        );
        assert!(echoed.is_output_free_continuation());
        let (mut reasoned, address) = continuation("reasoned");
        observe(
            &mut reasoned,
            &crate::turn::test_support::reasoning(
                &address,
                "summary",
                forge_provider_api::ReasoningKind::Summary,
                "**Continuing forward**",
            ),
            3,
        );
        assert!(!reasoned.is_output_free_continuation());
    }

    /// Report one native user item the way Codex does: the start carries no text and the
    /// item's content follows as a delta, then the completion repeats it.
    fn streamed_native_input(
        exchange: &mut Exchange,
        address: &crate::provider::TurnAddress,
        item_id: &str,
        text: &str,
    ) {
        let events = [
            ItemEvent::Started(ItemStart::UserMessage(
                forge_provider_api::UserMessageStart {
                    text: String::new(),
                    submission_id: None,
                },
            )),
            ItemEvent::Message {
                event: forge_provider_api::MessageItemEvent::Delta(text.into()),
            },
            ItemEvent::Completed(forge_provider_api::ItemCompletion::UserMessage(
                forge_provider_api::MessageCompletion {
                    text: text.to_owned().into(),
                    outcome: forge_provider_api::MessageOutcome::Completed,
                },
            )),
        ];
        for event in events {
            observe(exchange, &item_event(address, item_id, event), 2);
        }
    }

    /// Harness-authored input that a provider echoes without a submission, such as the
    /// continuation that delivers child results to a running parent, is never a transcript row,
    /// even when the provider reports its text only after the item starts. Native input that
    /// Harness did not author keeps its row.
    #[test]
    fn harness_authored_input_echoed_after_its_start_draws_no_row() {
        let mut exchange = interaction();
        exchange.resume(1).unwrap();
        let address = running_turn(&mut exchange, "first", 1);
        let continuation = forge_provider_api::forge::TurnInput::child_continuation(vec![
            forge_provider_api::forge::AgentResult {
                agent: "/root/code-explorer-1".into(),
                task_id: "task".into(),
                status: "completed".into(),
                response: Some("Read every file.".into()),
                error: None,
            },
        ])
        .unwrap();
        streamed_native_input(
            &mut exchange,
            &address,
            "continuation",
            &forge_provider_api::forge::input_block(&continuation),
        );
        assert_eq!(displayed(&exchange), Vec::<String>::new());
        streamed_native_input(
            &mut exchange,
            &address,
            "other-client",
            "typed in another client",
        );
        let shown = exchange
            .node_list
            .iter()
            .filter(|node| exchange.displays_node(node))
            .map(|node| match node {
                ExchangeNode::TurnContent {
                    item: crate::turn::TurnItem::Message { id },
                    ..
                } => exchange.turn[0]
                    .messages()
                    .iter()
                    .find(|message| message.id() == id)
                    .map(|message| message.text().to_owned()),
                _ => None,
            })
            .collect::<Vec<_>>();
        assert_eq!(shown, vec![Some("typed in another client".to_owned())]);
    }

    /// Distinguish identical steering messages by their provider-reported identity.
    #[test]
    fn identical_steers_require_distinct_submission_evidence() {
        for identified in [true, false] {
            let mut exchange = interaction();
            exchange.resume(1).unwrap();
            let address = running_turn(&mut exchange, "invocation", 1);
            let first_id = submission("first");
            let first = acknowledge(&mut exchange, &address, &first_id, 2);
            observe(&mut exchange, &echo(&address, "echo-one", &first_id), 2);
            assert_eq!(
                consumption(&exchange, &first.id),
                InputConsumption::Consumed
            );

            let second_id = submission("second");
            let second = acknowledge(&mut exchange, &address, &second_id, 3);
            if identified {
                observe(&mut exchange, &echo(&address, "echo-two", &second_id), 4);
            } else {
                streamed_native_input(&mut exchange, &address, "echo-two", "prefer the short form");
            }
            exchange.settle_input_consumption();
            let expected = if identified {
                InputConsumption::Consumed
            } else {
                InputConsumption::Unconfirmed
            };
            assert_eq!(consumption(&exchange, &second.id), expected);
        }
    }

    /// Keep an unattributed input from confirming an unrelated local submission.
    #[test]
    fn matching_foreign_text_cannot_confirm_a_local_steer() {
        let mut exchange = interaction();
        exchange.resume(1).unwrap();
        let address = running_turn(&mut exchange, "first", 1);
        let pending = acknowledge(&mut exchange, &address, &submission("mine"), 2);
        streamed_native_input(
            &mut exchange,
            &address,
            "different-client-item",
            "prefer the short form",
        );
        assert!(
            matches!(
                consumption(&exchange, &pending.id),
                InputConsumption::AwaitingConsumption { .. }
            ),
            "an unattributed matching item confirmed my input"
        );
    }

    #[test]
    fn unattributed_steering_echo_remains_visible() {
        for streamed in [false, true] {
            let mut exchange = interaction();
            exchange.resume(1).unwrap();
            let address = running_turn(&mut exchange, "first", 1);
            let prompt = acknowledge(&mut exchange, &address, &submission("steer"), 2);
            if streamed {
                streamed_native_input(&mut exchange, &address, "echo", "prefer the short form");
            } else {
                observe(
                    &mut exchange,
                    &item_event(
                        &address,
                        "echo",
                        ItemEvent::Started(ItemStart::UserMessage(
                            forge_provider_api::UserMessageStart {
                                text: "prefer the short form".into(),
                                submission_id: None,
                            },
                        )),
                    ),
                    3,
                );
            }
            assert_eq!(
                consumption(&exchange, &prompt.id),
                InputConsumption::AwaitingConsumption {
                    invocation: address.scope.clone()
                },
                "streamed={streamed}"
            );
            let visible = displayed(&exchange);
            assert_eq!(visible.len(), 1, "streamed={streamed}");
            assert_ne!(visible[0], prompt.id, "the visible item is the native echo");
            exchange.settle_input_consumption();
            assert_eq!(
                consumption(&exchange, &prompt.id),
                InputConsumption::Unconfirmed
            );
            assert_eq!(displayed(&exchange).len(), 1, "streamed={streamed}");
            let completed = crate::turn::test_support::completed_event(
                &address,
                crate::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                },
                4,
            );
            assert!(exchange.observe_event(&completed, 4).unwrap());
            exchange.finish(ExchangeOutcome::Complete, 5).unwrap();
            assert_eq!(displayed(&exchange).len(), 2, "streamed={streamed}");
        }
    }
}
