use super::*;
use crate::input::UserInputContent;

use forge_plan::PlanElicitation;
use forge_thread_identity::ThreadScope;
use serde::{Deserialize, Serialize};

mod finish;
mod input;
mod saved;
mod terminal_turn;

pub(crate) use input::{AdmissionInputUndo, NativeInput};
pub use input::PreparedInput;
pub use terminal_turn::{TerminalCompaction, TerminalCompactionPolicy, TerminalTurn};

/// Identify the staged record changed by a committed host file operation.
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

#[derive(Debug, Clone)]
pub struct NativeTurnStart {
    pub address: forge_provider_api::TurnAddress,
    pub started_at_ms: i64,
    pub previous_cancellation_requested: bool,
    pub previous_stop_unrecorded_provider_work: bool,
}

/// Locate the source predecessor of a durable compaction edit.
#[derive(Debug)]
pub enum CompactionPredecessor {
    /// Replace an existing observation under its original owner.
    Existing(Box<forge_provider_api::Compaction>),
    /// Append after the last accepted entry in this exchange.
    Tail(Option<String>),
    /// Append the first late observation under a saved invocation.
    DetachedOpening,
}

/// Describe one message update and any inputs the provider consumed with it.
#[derive(Debug)]
pub struct MessageChange {
    pub turn: forge_provider_api::TurnAddress,
    pub item_id: forge_provider_api::ItemId,
    /// Previous byte length for a text append. Other changes may replace existing text.
    pub append_from: Option<usize>,
    pub layout_changed: bool,
    pub text_changed: bool,
    pub restarted: Vec<String>,
    pub consumed: Option<Box<ExchangeInput>>,
    pub(super) placed: bool,
    pub(super) moved: Option<String>,
}

impl MessageChange {
    pub fn message<'a>(&self, exchange: &'a Exchange) -> Option<&'a crate::turn::Message> {
        exchange.turn_by_address(&self.turn)?.provider_message(&self.item_id)
    }

    pub fn visible_input(&self, exchange: &Exchange) -> bool {
        let Some(turn) = exchange.turn_by_address(&self.turn) else {
            return false;
        };
        let Some(message) = turn.provider_message(&self.item_id) else {
            return false;
        };
        let id = format!("{}:content:{}", turn.id(), message.id());
        exchange.content_node_handle(&id)
            .is_some_and(|handle| exchange.displays_node(&exchange.node_list[handle]))
    }

    /// Check whether to refresh pending input rows, including carried steering.
    pub fn inputs_changed(&self) -> bool {
        self.placed || !self.restarted.is_empty()
    }

    /// Get the IDs to retire from the waiting rows in their original order.
    pub fn consumed_inputs(&self) -> impl Iterator<Item = &str> {
        self.restarted
            .iter()
            .map(String::as_str)
            .chain(self.moved_input())
    }

    /// Check whether the provider placed the input in this turn.
    pub fn placed(&self) -> bool {
        self.placed
    }

    /// Identify an existing steer moved to the point of consumption.
    pub fn moved_input(&self) -> Option<&str> {
        self.moved.as_deref()
    }
}

pub fn tool_event(event: &forge_provider_api::ItemEvent) -> bool {
    use forge_provider_api::{FinishedItem, ItemEvent, ItemStart};

    match event {
        ItemEvent::Tool { .. }
        | ItemEvent::Started(
            ItemStart::CommandExecution(_) | ItemStart::FileChange(_) | ItemStart::ToolCall(_),
        )
        | ItemEvent::Completed(
            FinishedItem::CommandExecution(_)
            | FinishedItem::FileChange(_)
            | FinishedItem::ToolCall(_),
        ) => true,
        ItemEvent::Message { .. }
        | ItemEvent::Started(
            ItemStart::UserMessage(_) | ItemStart::AgentMessage(_) | ItemStart::Reasoning(_),
        )
        | ItemEvent::Completed(
            FinishedItem::UserMessage(_)
            | FinishedItem::AgentMessage(_)
            | FinishedItem::Reasoning(_),
        ) => false,
    }
}

/// Own the semantic input that begins an exchange independently of its provider turns.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case", deny_unknown_fields)]
pub enum ExchangeOpening {
    User {
        content: UserInputContent,
    },
    /// Observe provider-native child work without claiming a Harness task or user submission.
    NativeAgent,
    TaskStarted {
        start: TaskStart,
    },
    TaskContinuation {
        reason: String,
    },
}

impl Default for ExchangeOpening {
    fn default() -> Self {
        Self::user_text(String::new())
    }
}

impl ExchangeOpening {
    pub fn user_text(text: String) -> Self {
        Self::User {
            content: UserInputContent::UserText { text },
        }
    }

    pub fn task_continuation(reason: impl Into<String>) -> Self {
        Self::TaskContinuation {
            reason: reason.into(),
        }
    }
}

/// Owns the mutable history of one exchange and its provider turns.
///
/// Borrow it for reads, move it during view recovery, and publish changed records
/// during live work so earlier turns stay in place.
#[derive(Clone, Debug, Serialize)]
pub struct Exchange {
    #[serde(default)]
    pub opening: ExchangeOpening,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub input_message_id: Option<String>,
    #[serde(default)]
    /// Current provider retry, cleared when execution settles.
    pub provider_retry: Option<crate::ProviderRetry>,
    #[serde(default)]
    /// Task or exchange that supplies the shared check baseline.
    #[serde(rename = "check_owner")]
    pub check_scope_id: Option<String>,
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
    pub checkpoint_diff_text: Option<String>,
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
    /// Retains usage identities and time spent waiting for tools, approvals and agents.
    pub metrics: ExchangeMetrics,
    #[serde(default)]
    pub comment: Vec<ExchangeComment>,
    /// Invocations whose provider can no longer report input consumption, such as after recovery
    /// detached them. An input acknowledged under one of them settles as unconfirmed at once.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub closed_input_consumption: Vec<forge_provider_api::InvocationScope>,
}

impl PartialEq for Exchange {
    /// Compare retained records without comparing their derived indexes.
    fn eq(&self, other: &Self) -> bool {
        let Self {
            opening,
            input_message_id,
            provider_retry,
            check_scope_id,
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
            checkpoint_diff_text,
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
            && *check_scope_id == other.check_scope_id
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
            && *checkpoint_diff_text == other.checkpoint_diff_text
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
        opening: ExchangeOpening,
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
            check_scope_id: None,
            input_message_id: None,
            provider_retry: None,
            checkpoint_before: None,
            checkpoint_after: None,
            checkpoint_diff_text: None,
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

impl Exchange {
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

    pub fn apply_usage(
        &mut self,
        mutation: super::UsageMutation,
        elapsed_ms: u64,
    ) -> bool {
        let Some(index) = self.turn_position(mutation.address()) else {
            return false;
        };
        let Some((address, report, changes)) = self.metrics.apply_usage(mutation) else {
            return false;
        };
        self.turn[index].apply_usage_report(report);
        self.turn[index].set_usage(self.metrics.turn_usage(&address));
        for (address, usage) in changes {
            if let Some(position) = self.turn_position(&address) {
                self.turn[position].set_usage(usage);
            }
        }
        self.metrics.record_elapsed(elapsed_ms);
        true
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
    /// Return the latest readable reasoning summary from the active provider turn.
    pub fn latest_reasoning_summary(&self) -> Option<&str> {
        self.turn
            .last()
            .filter(|turn| turn.state() == crate::turn::TurnState::Running)
            .and_then(crate::turn::Turn::latest_reasoning_summary)
    }

    /// Freeze execution for persistence, allowing later cleanup or capture failure to downgrade the outcome.
    pub fn begin_finalization(
        &mut self,
        outcome: ExchangeOutcome,
        now_ms: i64,
    ) -> crate::error::Result<()> {
        self.validate_finalization(outcome)?;
        self.settle_tools(now_ms);
        self.provider_retry = None;
        self.settle_activity(now_ms);
        self.phase = super::ExchangePhase::Finalizing(outcome);
        self.set_awaiting_input(false);
        Ok(())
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

    /// Retain one compaction at its original position and merge terminal evidence.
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
            self.append_content_node(ExchangeNode::compaction(&self.id, compaction, now_ms));
            position
        }
    }

    /// Check that the saved compaction still matches the row or tail it replaces.
    pub fn matches_compaction(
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

    /// Insert or update a saved compaction at its original position.
    /// Report the position and whether the row changed. Reject conflicting identities.
    pub fn update_compaction(&mut self, node: &ExchangeNode) -> Option<(usize, bool)> {
        let ExchangeNode::Compaction { id, compaction } = node else {
            return None;
        };
        let Some(position) = self.content_node_position(id) else {
            let position = self.node_list.len();
            self.append_content_node(node.clone());
            return Some((position, true));
        };
        let ExchangeNode::Compaction {
            compaction: existing,
            ..
        } = &mut self.node_list[position]
        else {
            return None;
        };
        if existing.id != compaction.id || existing.thread_id != compaction.thread_id {
            return None;
        }
        let changed = existing != compaction;
        if changed {
            existing.clone_from(compaction);
        }
        Some((position, changed))
    }

    /// Retain a committed host file change without rewriting native item snapshots.
    pub fn record_host_file_change(
        &mut self,
        change: &crate::HostFileChange,
    ) -> crate::error::Result<bool> {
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

        if let Some(previous) = self.host_file_changes.iter_mut().find(|previous| {
            previous.scope == change.scope && previous.call_id == change.call_id
        }) {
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
                    previous.native_item_id = Some(item.clone());
                    return Ok(true);
                }
                _ => {}
            }
            return Ok(false);
        }
        self.host_file_changes.push(change.clone());
        Ok(true)
    }

    pub fn owns_scope(&self, scope: &forge_provider_api::EventScope) -> bool {
        scope.invocation().is_some_and(|scope| {
            (scope.exchange_id.as_str() == self.id || self.has_invocation(scope))
                && scope.thread().session_id().as_str() == self.session_id
                && scope.thread().agent_id().as_str() == self.agent_id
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
            self.update(scope, event, now_ms, Vec::new())?,
            ExchangeChange::Unchanged
        ))
    }

    /// Apply addressed evidence in memory when the caller persists the resulting record.
    pub fn update(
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
                    ),
                    TurnEvent::Completed(completed) => edit.apply_terminal(
                        &turn,
                        completed,
                        now_ms,
                        TerminalCompactionPolicy::Preserve,
                        |_, _| Ok(Some(Vec::new())),
                    ),
                    TurnEvent::ModelResolved(_) | TurnEvent::Error { .. } => {
                        edit.apply_metadata(&turn, event, now_ms)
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
                    edit.apply_tool(&call, event, now_ms)
                } else {
                    edit.apply_message(
                        &turn,
                        item_id,
                        event,
                        now_ms,
                        pending_check_results,
                        |_, _| Ok(()),
                    )
                }
            }
            ProviderEvent::Agent {
                agent_id,
                event: forge_provider_api::agent::AgentEvent::Interaction(interaction),
            } => edit.apply_agent_interaction(
                &address(&interaction.thread_id, &interaction.turn_id),
                agent_id,
                interaction,
                now_ms,
            ),
            ProviderEvent::Provider { .. }
            | ProviderEvent::Thread { .. }
            | ProviderEvent::Agent { .. } => Ok(ExchangeChange::Unchanged),
        }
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

    /// Prepare final turn evidence and changes to running compactions.
    pub fn prepare_terminal_turn_with_compactions(
        &self,
        address: &forge_provider_api::TurnAddress,
        completed: &forge_provider_api::CompletedTurn,
        now_ms: i64,
        compaction_policy: TerminalCompactionPolicy,
    ) -> crate::error::Result<Option<TerminalTurn>> {
        TerminalTurn::prepare(self, address, completed, now_ms, compaction_policy)
    }

    /// Check that a prepared terminal turn still matches the records it will update.
    pub fn can_apply_terminal_turn(&self, terminal: &TerminalTurn) -> bool {
        terminal.can_apply_to(self)
    }

    /// Install the final turn and its usage, tool, and compaction changes.
    pub fn apply_terminal_turn(&mut self, terminal: &TerminalTurn) {
        terminal.apply_to(self);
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
                && *address.scope.thread().session_id()
                    == forge_thread_identity::SessionId::from(self.session_id.as_str())
                && address.scope.thread().agent_id().as_str() == self.agent_id
                && !address.scope.turn_id.as_str().is_empty(),
            "provider invocation does not belong to this exchange"
        );
        crate::error::ensure!(
            address.scope.matches_turn(&address.thread_id, &address.turn_id),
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
                && question.answer_route == crate::question::AnswerRoute::ToolResult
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
        self.settle_activity(now_ms);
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
            ExchangeOpening::TaskContinuation { .. }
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
            ExchangeOpening::TaskStarted { .. }
                | ExchangeOpening::TaskContinuation { .. }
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

    /// Check whether the latest turn requires the user to resume this exchange.
    pub fn requires_explicit_continuation(&self) -> bool {
        self.turn.last().is_some_and(|turn| turn.requires_explicit_continuation())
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

    /// Choose the outcome when a new exchange replaces this one.
    pub fn outcome_when_replaced(&self) -> ExchangeOutcome {
        if self.turn.is_empty() {
            return ExchangeOutcome::Cancelled;
        }
        if self.turn.iter().any(|turn| turn.state() == crate::turn::TurnState::Running) {
            return ExchangeOutcome::Interrupted;
        }
        ExchangeOutcome::Complete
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

    /// Returns the independently active provider compaction, including after the exchange closes.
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

    /// Apply an approval wait or terminal decision and report whether the exchange changed.
    pub fn observe_approval(
        &mut self,
        scope: &forge_provider_api::EventScope,
        event: &crate::approval::PermissionApprovalEvent,
        now_ms: i64,
    ) -> crate::error::Result<bool> {
        let pending = event.is_requested();
        if !pending && !self.owns_scope(scope) {
            return Ok(false);
        }
        let id = event.request_id().as_str();
        let blocker = UserWait::Approval.blocker(id);
        let duplicate = if pending {
            self.metrics.has_blocker(&blocker)
                || self.content_index.approval_resolution.contains_key(id)
        } else {
            !self.retain_approval_terminal(event)?
        };
        if duplicate {
            return Ok(false);
        }
        self.observe_blocker(blocker, pending, now_ms);
        Ok(true)
    }

    /// Match the exchange's answer waits to its running tools and required questions.
    /// Report whether any wait began or ended.
    pub fn observe_question_waits(
        &mut self,
        waiting: &std::collections::BTreeSet<String>,
        now_ms: i64,
    ) -> bool {
        let ended = self
            .metrics
            .awaited_questions()
            .filter(|question| !waiting.contains(*question))
            .map(|question| UserWait::Answer.blocker(question))
            .collect::<Vec<_>>();
        let began = waiting
            .iter()
            .filter(|question| !self.metrics.awaited_questions().any(|open| open == *question))
            .map(|question| UserWait::Answer.blocker(question))
            .collect::<Vec<_>>();
        let changed = !ended.is_empty() || !began.is_empty();
        // Start new waits first so a change of questions cannot restart the clock.
        for blocker in began {
            self.observe_blocker(blocker, true, now_ms);
        }
        for blocker in ended {
            self.observe_blocker(blocker, false, now_ms);
        }
        changed
    }

    /// Freeze the active interval before waiting for user input or finalization.
    pub fn pause(&mut self, now_ms: i64) {
        self.metrics.user_wait_resume = false;
        self.clock.pause(now_ms);
    }

    fn settle_activity(&mut self, now_ms: i64) {
        self.pause(now_ms);
        self.metrics.settle(self.elapsed(now_ms));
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
        finish::settle_running_turns(self, outcome, now_ms)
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
        self.settle_activity(now_ms);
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
        commit: impl FnOnce(&Exchange) -> crate::error::Result<T, E>,
    ) -> crate::error::Result<T, E> {
        finish::commit(self, outcome, now_ms, commit)
    }

    /// Report whether the transcript shows this node at its exchange position.
    ///
    /// Ordinary steering awaiting confirmation belongs to status. Typed question responses
    /// stay visible on acceptance; check inputs use the existing check categories instead.
    /// Consumption anchors reserve their eventual position. Interrupted responses remain
    /// in history without appearing as answers in the transcript.
    pub fn displays_node(&self, node: &ExchangeNode) -> bool {
        match node {
            ExchangeNode::ExchangeInput { prompt } => {
                !prompt.is_check_result() && !self.input_waits_in_status(prompt)
            }
            ExchangeNode::Compaction { compaction, .. } => {
                !(compaction.state == forge_provider_api::CompactionState::Unconfirmed
                    && compaction.result.error.is_some_and(|error| {
                        error.kind() == forge_provider_api::ProviderErrorKind::Cancelled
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

    /// Sum usage across owned turns, retaining unavailable categories.
    pub fn usage(&self) -> forge_provider_api::usage::TokenUsage {
        self.metrics.usage()
    }
}
