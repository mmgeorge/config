use super::*;
use crate::content::{
    EntryPosition, RunningToolPosition, ToolPosition, is_final_assistant, is_question_call,
    remove_placement,
};
use crate::error::{Context, Result, ensure};
use crate::input::{InputRoute, UserInputContent};
use crate::metrics::context::{ContextGrowth, ContextSample, ContextTurn};
use crate::source_sequence::{SourceHandle, SourceOrder, SourcePosition};
use crate::tool_duration::{ToolDurationIndex, ToolInterval};
use crate::turn::{Message, MessageState, ToolStore, TurnItem, TurnState};
use forge_provider_api::{Compaction, CompactionState, InvocationScope, SubmissionId, ThreadId};
use std::collections::{BTreeSet, HashMap};
use std::ops::Bound;
use std::sync::Arc;
use crate::metrics::UserWait;

use forge_thread_identity::ThreadScope;
use serde::{Deserialize, Serialize};

mod input;
mod terminal_turn;

use input::{InputOrigin, PreparedInputRecord};
pub(crate) use input::NativeInput;
pub use input::PreparedInput;
pub use terminal_turn::TerminalCompactionPolicy;
pub use terminal_turn::TerminalTurn;

#[derive(Debug, Clone)]
pub struct NativeTurnStart {
    pub address: forge_provider_api::TurnAddress,
    pub started_at_ms: i64,
    pub previous_cancellation_requested: bool,
    pub(crate) previous_stop_unrecorded_provider_work: bool,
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

/// Describe one message update.
#[derive(Debug)]
pub struct MessageChange {
    pub turn: forge_provider_api::TurnAddress,
    pub item_id: forge_provider_api::ItemId,
    /// Previous byte length for a text append. Other changes may replace existing text.
    pub append_from: Option<usize>,
    pub layout_changed: bool,
    pub text_changed: bool,
    pub restarted: Vec<String>,
    pub(super) placed: bool,
    pub(super) moved: Option<String>,
}

impl MessageChange {
    pub fn message<'a>(&self, exchange: &'a Exchange) -> Option<&'a crate::turn::Message> {
        exchange
            .turn_by_address(&self.turn)?
            .provider_message(&self.item_id)
    }

    pub fn visible_input(&self, exchange: &Exchange) -> bool {
        let Some(turn) = exchange.turn_by_address(&self.turn) else {
            return false;
        };
        let Some(message) = turn.provider_message(&self.item_id) else {
            return false;
        };
        let id = format!("{}:content:{}", turn.id(), message.id());
        exchange
            .content_node_handle(&id)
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
    #[serde(rename = "task_continuation")]
    TaskFollowUp {
        reason: String,
    },
}

impl ExchangeOpening {
    pub fn user_text(text: String) -> Self {
        Self::User {
            content: UserInputContent::UserText { text },
        }
    }

    pub fn task_follow_up(reason: impl Into<String>) -> Self {
        Self::TaskFollowUp {
            reason: reason.into(),
        }
    }
}

impl Default for ExchangeOpening {
    fn default() -> Self {
        Self::user_text(String::new())
    }
}

/// Owns the mutable history of one exchange and its provider turns.
///
/// Borrow it for reads, move it during view recovery, and publish changed records
/// during live work so earlier turns stay in place.
#[derive(Clone, Debug)]
pub struct Exchange {
    pub opening: ExchangeOpening,
    pub input_message_id: Option<String>,
    /// Current provider retry, cleared when execution settles.
    pub provider_retry: Option<crate::ProviderRetry>,
    /// Task or exchange that supplies the shared check baseline.
    pub check_scope_id: Option<String>,
    /// Durable failure that keeps cleanup retryable without replaying execution.
    pub finalization_error: Option<String>,
    /// Cleanup state retained until collection or exchange settlement.
    pub collection: Option<ExchangeCollection>,
    /// Whether a cancellation, including the one the host's shutdown sends, began collecting
    /// this exchange. Recovery reads it when the host ended before that collection settled, so
    /// an exchange the user stopped reopens cancelled rather than interrupted.
    pub cancellation_requested: bool,
    /// Stop may have cut off a provider turn before recording its checkpoint.
    pub stop_unrecorded_provider_work: bool,
    /// Persistent agent identity that owns this exchange.
    pub agent_id: String,
    pub id: String,
    pub session_id: String,
    pub ordinal: u64,
    pub prompt: String,
    /// Access captured when the opening prompt is admitted, before a native start is visible.
    pub opening_access_label: Option<String>,
    /// Approval selection captured when this exchange starts.
    pub approval_mode: Option<forge_provider_api::approval::ApprovalMode>,
    pub phase: super::ExchangePhase,
    pub checkpoint_before: Option<String>,
    pub checkpoint_after: Option<String>,
    pub checkpoint_diff_text: Option<String>,
    /// Native history checkpoint reported by this exchange's last completed provider turn.
    /// Conversation rollback rewinds the provider to the last retained exchange's checkpoint.
    pub provider_checkpoint_id: Option<String>,
    /// Retains terminal approvals and their response source after the picker closes.
    pub approval_resolution: Vec<crate::approval::PermissionApprovalEvent>,
    /// Committed host file operations retain their own callback identity.
    pub host_file_changes: Vec<crate::HostFileChange>,
    /// Owns the setup question boundary independently of the active plan.
    pub check_setup: bool,
    pub created_at_ms: i64,
    pub node_list: super::SourceSequence,
    pub entry: super::content::EntryList,
    pub tool_counter: super::ToolCounter,
    pub content_index: super::content::ContentIndex,
    /// Provider executions owned by this request, independently of UI grouping.
    pub turn: Vec<crate::turn::Turn>,
    /// Positions of turns by their original invocation.
    pub turn_by_invocation: std::collections::HashMap<forge_provider_api::InvocationScope, usize>,
    pub awaiting_input: bool,
    pub clock: super::ExchangeClock,
    /// Retains usage identities and time spent waiting for tools, approvals and agents.
    pub metrics: ExchangeMetrics,
    pub comment: Vec<ExchangeComment>,
    /// Invocations whose provider can no longer report input consumption, such as after recovery
    /// detached them. An input acknowledged under one of them settles as unconfirmed at once.
    pub closed_input_consumption: Vec<forge_provider_api::InvocationScope>,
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
            host_file_changes: Vec::new(),
            check_setup: false,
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
            awaiting_input: false,
            clock,
        })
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

    /// Charge one report to its admitted turn, or get `false` when the report adds nothing.
    pub(crate) fn apply_usage(
        &mut self,
        address: &forge_provider_api::TurnAddress,
        report: &forge_provider_api::TurnUsageReport,
        elapsed_ms: u64,
    ) -> crate::error::Result<bool> {
        let Some(index) = self.turn_position(address) else {
            return Ok(false);
        };
        let Some((retained, changes)) = self.metrics.usage_report(address, report)? else {
            return Ok(false);
        };
        self.turn[index].apply_usage_report(retained);
        self.turn[index].set_usage(self.metrics.turn_usage(address));
        for (address, usage) in changes {
            if let Some(position) = self.turn_position(&address) {
                self.turn[position].set_usage(usage);
            }
        }
        self.metrics.record_elapsed(elapsed_ms);
        Ok(true)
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
        self.awaiting_input
    }
    pub fn set_awaiting_input(&mut self, waiting: bool) {
        self.awaiting_input = waiting;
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
    pub fn record_compaction(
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
            existing.merge_update(compaction, now_ms);
            self.node_list.rank(position)
        } else {
            let position = self.node_list.len();
            self.append_content_node(ExchangeNode::compaction(&self.id, compaction, now_ms));
            position
        }
    }

    /// Check whether the turn stopped by a completed manual compaction ran again.
    pub fn turn_restarted_after(&self, compaction: &Compaction) -> bool {
        compaction.manual
            && compaction.state == CompactionState::Completed
            && compaction
                .started_at_ms
                .is_some_and(|started| self.turn.iter().any(|turn| turn.started_at_ms() >= started))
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

        if let Some(previous) = self
            .host_file_changes
            .iter_mut()
            .find(|previous| previous.scope == change.scope && previous.call_id == change.call_id)
        {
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
                    TurnEvent::InstructionRead(read) => {
                        edit.apply_instruction_read(&turn, read, now_ms)
                    }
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
                    edit.apply_message(&turn, item_id, event, now_ms, pending_check_results)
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
                event: ToolItemEvent::Input(forge_provider_api::TextUpdate::Append(text)),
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
            address
                .scope
                .matches_turn(&address.thread_id, &address.turn_id),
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
        self.set_awaiting_input(false);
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
        self.finish_open_turns(ExchangeOutcome::Interrupted, now_ms)?;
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
    pub fn is_empty_task_follow_up(&self) -> bool {
        matches!(self.opening, ExchangeOpening::TaskFollowUp { .. }) && self.is_output_free()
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
            ExchangeOpening::TaskStarted { .. } | ExchangeOpening::TaskFollowUp { .. }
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
    pub fn requires_user_input(&self) -> bool {
        self.turn
            .last()
            .is_some_and(|turn| turn.requires_user_input())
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
        if self
            .turn
            .iter()
            .any(|turn| turn.state() == crate::turn::TurnState::Running)
        {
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
    pub(crate) fn tool_instant(&self, now_ms: i64) -> crate::turn::ToolInstant {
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
            || self.execution_started_at_ms().is_none() && self.awaiting_input()
        {
            return ExchangeActivity::AwaitingInput;
        }
        if let Some(started_at_ms) = self.compaction_started_at_ms() {
            return ExchangeActivity::Compacting { started_at_ms };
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
    fn set_user_wait(&mut self, id: String, running: bool, now_ms: i64) {
        if running && !self.metrics.awaiting_user() {
            let resume = self.execution_started_at_ms().is_some();
            self.pause(now_ms);
            self.metrics.user_wait_resume = resume;
        }
        self.metrics.block(id, running, self.elapsed(now_ms));
        if !running && !self.metrics.awaiting_user() {
            let resume = std::mem::take(&mut self.metrics.user_wait_resume);
            if resume
                && self.collection.is_none()
                && self.state() == ExchangeState::Running
                && !self.awaiting_input()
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
    pub fn record_approval(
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
        self.set_user_wait(blocker, pending, now_ms);
        Ok(true)
    }

    /// Match the exchange's answer waits to its running tools and required questions.
    /// Report whether any wait began or ended.
    pub fn set_question_waits(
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
            .filter(|question| {
                !self
                    .metrics
                    .awaited_questions()
                    .any(|open| open == *question)
            })
            .map(|question| UserWait::Answer.blocker(question))
            .collect::<Vec<_>>();
        let changed = !ended.is_empty() || !began.is_empty();
        // Start new waits first so a change of questions cannot restart the clock.
        for blocker in began {
            self.set_user_wait(blocker, true, now_ms);
        }
        for blocker in ended {
            self.set_user_wait(blocker, false, now_ms);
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

    /// Finish open provider turns with the exchange outcome when their terminal event won't arrive.
    ///
    /// Closing the provider event stream can drop the terminal event. Before taking a checkpoint,
    /// finish the turns that still lack a result.
    pub fn finish_open_turns(
        &mut self,
        outcome: ExchangeOutcome,
        now_ms: i64,
    ) -> crate::error::Result<()> {
        for index in 0..self.turn.len() {
            let turn = &mut self.turn[index];
            if turn.state() != crate::turn::TurnState::Running {
                continue;
            }
            let outcome = interrupted_turn_outcome(outcome)?;
            let streaming: Vec<_> = turn.streaming_message_ids().map(str::to_owned).collect();
            turn.finish(outcome, now_ms)?;
            for id in &streaming {
                self.refresh_message_entry(index, id);
            }
        }
        Ok(())
    }

    /// Settle every execution segment before publishing the terminal outcome.
    ///
    /// A rejected outcome can leave the exchange partly settled. Finish a copy when the caller
    /// must keep the running exchange after a failure.
    pub fn finish(&mut self, outcome: ExchangeOutcome, now_ms: i64) -> crate::error::Result<()> {
        self.provider_retry = None;
        if matches!(self.phase, super::ExchangePhase::Finished(_)) {
            crate::error::ensure!(
                self.state() == outcome.state(),
                "completed exchange outcome cannot change"
            );
            return Ok(());
        }
        self.finish_open_turns(outcome, now_ms)?;
        self.settle_tools(now_ms);
        self.settle_input_consumption();
        self.settle_activity(now_ms);
        self.phase.complete(outcome, now_ms);
        self.collection = None;
        self.set_awaiting_input(false);
        Ok(())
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

    /// Get the usage shown in the heading. Its output sums the turns after
    /// the newest one that did not report a count.
    pub fn heading_usage(&self) -> forge_provider_api::usage::TokenUsage {
        forge_provider_api::usage::TokenUsage {
            output: self.metrics.reported_output_tokens,
            ..self.usage()
        }
    }

    /// Record a sample for the current running turn and report whether its counts changed.
    ///
    /// Ignore a sample from another invocation or thread, or after cancellation or completion.
    pub fn record_context_sample(
        &mut self,
        scope: &InvocationScope,
        thread: &ThreadId,
        tracker: &mut ContextGrowth,
        sample: ContextSample,
    ) -> bool {
        let Some((turn, earlier)) = self.turn.split_last() else {
            return false;
        };
        let address = turn.provider();
        if self.is_finished()
            || self.cancellation_requested
            || turn.state() != TurnState::Running
            || &address.scope != scope
            || &address.thread_id != thread
        {
            return false;
        }
        let id = address.turn_id.as_str();
        let previous = self.metrics.context.turn(id);
        let current = tracker.record_sample(
            ContextTurn {
                exchange_id: self.id.clone(),
                turn_id: id.to_owned(),
            },
            earlier.last().map(|turn| turn.provider().turn_id.as_str()),
            sample,
        );
        if previous == Some(current) {
            return false;
        }
        self.metrics.context.apply(id, current);
        true
    }

    /// Read the measurements at the beginning and end of this exchange.
    pub fn context_endpoints(&self) -> (Option<u64>, Option<u64>) {
        let context = &self.metrics.context;
        let before = context
            .turns()
            .next()
            .filter(|(id, _)| {
                self.turn
                    .first()
                    .is_some_and(|turn| turn.provider().turn_id.as_str() == *id)
            })
            .and_then(|(_, turn)| turn.before);
        let after = context
            .turns()
            .last()
            .filter(|(id, _)| {
                self.turn
                    .last()
                    .is_some_and(|turn| turn.provider().turn_id.as_str() == *id)
            })
            .and_then(|(_, turn)| turn.after);
        (before, after)
    }

    /// Select saved evidence, retaining earlier captures while work is unsettled or failed.
    pub fn change_result(&self) -> ExchangeChangeResult<'_> {
        if self.opening == super::ExchangeOpening::NativeAgent {
            return ExchangeChangeResult::Delegated;
        }
        let before = self.checkpoint_before.as_deref();
        let after = self.checkpoint_after.as_deref();
        let previous = match (before, after, self.checkpoint_diff_text.as_deref()) {
            (Some(before), Some(after), Some(text)) => Some(CheckpointComparison {
                text,
                session_id: &self.session_id,
                before,
                after,
            }),
            _ => None,
        };
        // A failed exchange records its execution diagnostic in the close record.
        // Checkpoint evidence determines whether its edits are available.
        if self.state() != ExchangeState::Failed
            && let Some(reason) = self.finalization_error.as_deref()
        {
            return ExchangeChangeResult::Unavailable { previous, reason };
        }
        if matches!(
            self.state(),
            ExchangeState::Queued | ExchangeState::Running | ExchangeState::Finalizing
        ) || self.tool_clock().completed_at_ms.is_none()
        {
            return ExchangeChangeResult::Pending { previous };
        }
        if self.state() == ExchangeState::Cancelled
            && before.is_none()
            && after.is_none()
            && self.turn.is_empty()
        {
            return ExchangeChangeResult::NotStarted;
        }
        match (previous, before, after) {
            (Some(comparison), _, _) => ExchangeChangeResult::Captured(comparison),
            (None, Some(_), None) => ExchangeChangeResult::Unavailable {
                previous: None,
                reason: "closing workspace checkpoint is missing",
            },
            (None, Some(_), Some(_)) => ExchangeChangeResult::Unavailable {
                previous: None,
                reason: "saved checkpoint comparison is missing",
            },
            // A managed child shares its root's workspace, and the delegating exchange captures
            // the checkpoints that cover the child's edits.
            (None, None, _)
                if self.agent_id != forge_thread_identity::primary_agent_id(&self.session_id) =>
            {
                ExchangeChangeResult::Delegated
            }
            (None, None, _) => ExchangeChangeResult::Unavailable {
                previous: None,
                reason: "checkpoint identities are missing",
            },
        }
    }

    /// Prepare an unsent steer without inventing a provider receipt.
    pub fn prepare_unsent_steer(
        &self,
        message: &crate::input::InputMessage,
        attachments: Vec<crate::input::InputAttachment>,
        now_ms: i64,
    ) -> crate::error::Result<ExchangeInput> {
        crate::error::ensure!(
            self.is_waiting() && message.is_pending_steering(),
            "steering transfer lost its waiting exchange or pending input"
        );
        crate::error::ensure!(
            !self.has_content_node(message.id.as_str()),
            "steering identity already retained"
        );
        Ok(ExchangeInput {
            saved_steer_id: None,
            access_label: None,
            id: message.id.as_str().to_owned(),
            text: message.text.clone(),
            created_at_ms: now_ms,
            content: UserInputContent::user_text(message.text.clone()),
            adopted_attachments: Some(attachments),
            steering_attachments: Vec::new(),
            submission_id: None,
            restarted_submission: None,
            consumption: InputConsumption::Unconfirmed,
        })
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
                content: UserInputContent::user_text(text.clone()),
                text,
                id,
                consumption,
                created_at_ms: now_ms,
                adopted_attachments: None,
                steering_attachments: Vec::new(),
                submission_id: None,
                restarted_submission: None,
            },
        });
    }

    /// Locate an accepted fallback prompt while recovering its original exchange.
    pub fn prepare_recovered_prompt(
        &self,
        invocation: &forge_provider_api::InvocationScope,
        id: String,
        submission: SubmissionId,
        text: String,
        now_ms: i64,
    ) -> crate::error::Result<PreparedInput> {
        PreparedInput::new(
            self,
            InputOrigin::RecoveredPrompt(invocation),
            Some(id),
            Some(submission),
            UserInputContent::user_text(text),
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
        PreparedInput::new(
            self,
            InputOrigin::RecoveredPrompt(invocation),
            Some(id),
            None,
            UserInputContent::user_text(text),
            now_ms,
        )
    }

    /// Validate an accepted receipt and locate its source placement before persistence.
    ///
    /// Acknowledgement proves only that the provider owns the input. Tracked steering therefore
    /// waits as [`InputConsumption::AwaitingConsumption`] until its native echo reports the
    /// position where the provider consumed it. An echo that arrived first left an ordering
    /// anchor, which this input replaces. The model reads an accepted turn prompt when its turn
    /// starts, so that prompt is already consumed and belongs before the turn's output.
    #[allow(clippy::too_many_arguments)]
    pub fn prepare_accepted_input(
        &self,
        invocation: &forge_provider_api::InvocationScope,
        id: String,
        submission: SubmissionId,
        content: UserInputContent,
        route: InputRoute,
        now_ms: i64,
    ) -> crate::error::Result<PreparedInput> {
        let origin = match route {
            InputRoute::Steering => InputOrigin::Steering(invocation),
            InputRoute::Turn => InputOrigin::TurnPrompt(invocation),
        };
        PreparedInput::new(self, origin, Some(id), Some(submission), content, now_ms)
    }

    /// Install a prepared input after persistence and borrow the retained record.
    pub fn apply_prepared_input(&mut self, input: PreparedInput) -> &ExchangeInput {
        let handle = match input.0 {
            PreparedInputRecord::New { prompt, placement } => placement.insert(self, prompt),
            PreparedInputRecord::Existing(handle) => handle,
        };
        self.input_at(handle)
    }

    /// Install accepted input and report whether it changes the transcript.
    pub fn apply_accepted_input(&mut self, input: PreparedInput) -> (&ExchangeInput, bool) {
        let (handle, visible) = match input.0 {
            PreparedInputRecord::Existing(handle) => (handle, false),
            PreparedInputRecord::New { prompt, placement } if prompt.is_check_result() => {
                placement.insert_check_result(self, prompt)
            }
            PreparedInputRecord::New { prompt, placement } => {
                let visible = !prompt.is_awaiting_consumption();
                (placement.insert(self, prompt), visible)
            }
        };
        (self.input_at(handle), visible)
    }

    /// Classify one recorded message of a turn as native input or as model output.
    ///
    /// A native echo with a Forge submission ID confirms input without creating another row.
    /// Input from Harness itself starts with a `<forge>` block or repeats a task prompt. The
    /// transcript keeps other native input once the provider reports its text.
    pub(crate) fn classify_native_input(&self, turn_index: usize, message_id: &str) -> NativeInput {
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
            ExchangeOpening::TaskStarted { .. } | ExchangeOpening::TaskFollowUp { .. }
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

    /// Identify a native user item retained only as a consumption anchor.
    ///
    /// A native echo of a Forge submission has no transcript row of its own: once acknowledged,
    /// the input's `ExchangeInput` replaces it, and until then it only reserves a position.
    pub(crate) fn consumption_anchor_submission(
        &self,
        node: &ExchangeNode,
    ) -> Option<(
        &forge_provider_api::InvocationScope,
        &SubmissionId,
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

    /// Locate an existing input by its node ID.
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

    /// Visit recorded inputs in transcript order.
    pub fn input_nodes(&self) -> impl DoubleEndedIterator<Item = &ExchangeInput> {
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
        if self.is_finished() || input.content.is_question_reply() || input.is_check_result() {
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
            || (input.consumption == InputConsumption::Unconfirmed && input.is_user_text())
    }

    fn input_after(&self, position: usize) -> Option<&ExchangeInput> {
        use std::ops::Bound::{Excluded, Unbounded};
        let position = self.node_list.position(self.node_list.handle_at(position)?);
        self.content_index
            .input_positions
            .range((Excluded(&position), Unbounded))
            .next()
            .map(|position| self.input_at(position.handle))
    }

    pub fn awaiting_inputs(&self) -> impl Iterator<Item = &ExchangeInput> {
        self.content_index
            .awaiting_input
            .iter()
            .map(|position| self.input_at(position.handle))
    }

    pub fn restarted_steering_inputs(
        &self,
        submission: &SubmissionId,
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
        submission: &SubmissionId,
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
        submission: SubmissionId,
    ) -> crate::error::Result<()> {
        let position = self.input_handle(id).ok_or_else(|| {
            crate::error::rejected!("restarted steer missing from originating exchange")
        })?;
        let ExchangeNode::ExchangeInput { prompt } = &mut self.node_list[position] else {
            unreachable!("position matched an input node");
        };
        crate::error::ensure!(
            !prompt.consumption.is_consumed(),
            "cannot restart consumed steering"
        );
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

    /// Apply a native consumption report for a tracked submission.
    ///
    /// An acknowledged input of the reporting invocation becomes consumed at the current tail,
    /// which is where the provider reported including it. A report that precedes acknowledgement
    /// retains `anchor` at the tail instead. A repeated report, a report for an input that
    /// already settled, and a report from another invocation change nothing.
    pub(crate) fn consume_input(
        &mut self,
        turn_index: usize,
        submission: &SubmissionId,
        anchor: ExchangeNode,
        edit: &mut MessageChange,
    ) {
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
                InputConsumption::AwaitingConsumption { invocation: expected } if *expected == invocation)
            {
                return;
            }
            edit.placed = true;
            edit.moved = Some(self.input_at(position).id.clone());
            let ExchangeNode::ExchangeInput { prompt } = &mut self.node_list[position] else {
                unreachable!("position matched an input node");
            };
            prompt.consumption = InputConsumption::Consumed;
            self.advance_consumed_input(position);
            return;
        }
        if self
            .content_index
            .consumption_anchors
            .contains_key(submission)
        {
            return;
        }
        edit.placed = true;
        self.append_content_node(anchor);
    }

    /// Settle every input still awaiting consumption as unconfirmed.
    ///
    /// The submission stays `Accepted` and cannot be replayed.
    pub fn settle_input_consumption(&mut self) -> bool {
        let positions = std::mem::take(&mut self.content_index.awaiting_input);
        let changed = !positions.is_empty();
        for index in positions {
            let ExchangeNode::ExchangeInput { prompt } = &mut self.node_list[index.handle] else {
                unreachable!("waiting index must point to an input node");
            };
            prompt.consumption = InputConsumption::Unconfirmed;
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
        for turn in &self.turn {
            let invocation = &turn.provider().scope;
            if !self.closed_input_consumption.contains(invocation) {
                self.closed_input_consumption.push(invocation.clone());
                changed = true;
            }
        }
        changed
    }

    pub(crate) fn commentary_is_eligible(&self, commentary: &Commentary) -> bool {
        match &commentary.source {
            CommentarySource::Initial { .. } => true,
            CommentarySource::Provider {
                turn_id,
                message_id,
            } => self
                .turn_by_id(turn_id)
                .and_then(|turn| turn.message(message_id))
                .is_some_and(|message| {
                    message.role() == Some(forge_provider_api::AgentMessageRole::Commentary)
                        && message.has_visible_text
                }),
        }
    }

    /// Restore positions after loading history or changing the source order.
    pub fn index_content(&mut self) {
        self.content_index.approval_resolution = self
            .approval_resolution
            .iter()
            .enumerate()
            .filter(|(_, event)| !event.is_requested())
            .map(|(position, event)| (event.request_id().as_str().to_owned(), position))
            .collect();
        self.content_index.tools.clear();
        self.content_index.running_tools.clear();
        self.content_index.nodes.clear();
        self.content_index.responses.clear();
        self.content_index.has_final_assistant = self
            .turn
            .iter()
            .any(|turn| turn.messages().iter().any(is_final_assistant));
        self.content_index.check_results.clear();
        self.content_index.layout_response_boundaries.clear();
        self.content_index.response_dependencies.clear();
        self.content_index.turn_nodes.clear();
        self.content_index.input_positions.clear();
        self.content_index.awaiting_input.clear();
        self.content_index.input_by_submission.clear();
        self.content_index.restarted_inputs.clear();
        self.content_index.consumption_anchors.clear();
        self.content_index.question_calls.clear();
        self.content_index.question_replies.clear();
        self.content_index.question_rows.clear();
        self.content_index.compactions.clear();
        for (position, node) in self.node_list.placements() {
            if let Some((invocation, submission)) = self.consumption_anchor_submission(node) {
                let (invocation, submission) = (invocation.clone(), submission.clone());
                self.content_index
                    .index_consumption_anchor(&position, invocation, submission);
            }
            if let ExchangeNode::TurnContent {
                turn_id,
                item: TurnItem::Message { id },
                ..
            } = node
                && let Some(&turn_index) = self.content_index.turn.get(turn_id)
                && let Some(message) = self.turn[turn_index].message(id)
            {
                let displayed = self.displays_node(node);
                if turn_index >= self.content_index.response_start_turn
                    && super::thought::is_visible_response(message)
                {
                    self.content_index.responses.insert(position.clone());
                }
                self.content_index
                    .index_layout_response(&position, message, displayed);
            }
            self.content_index.index_node(&position, node);
        }
        self.refresh_selected_response();
        self.content_index.boundaries.clear();
        self.content_index.commentary.clear();
        self.content_index.check_positions.clear();
        for content in self.entry.ordered.values_mut() {
            if let ExchangeEntry::Commentary { commentary } = content {
                commentary.tool_group_by_turn.clear();
                commentary.tool_group_by_turn.extend(
                    commentary
                        .tool
                        .iter()
                        .enumerate()
                        .map(|(index, group)| (group.turn_id.clone(), index)),
                );
            }
        }
        for (entry, content) in &self.entry.ordered {
            if self.is_tool_boundary(content) {
                self.content_index.boundaries.insert(entry.clone());
            }
            if let ExchangeEntry::Commentary { commentary } = content {
                if self.commentary_is_eligible(commentary) {
                    self.content_index.commentary.insert(entry.clone());
                }
                for check in &commentary.check {
                    self.content_index
                        .check_positions
                        .insert(check.id.clone(), entry.clone());
                }
                for (group, tools) in commentary.tool.iter().enumerate() {
                    for (item, tool) in tools.store.iter().enumerate() {
                        if is_question_call(tool) {
                            self.content_index.set_question_call(
                                &self.node_list,
                                &tools.turn_id,
                                &tool.id,
                                true,
                            );
                        }
                        let position = ToolPosition {
                            entry: entry.clone(),
                            group,
                            item,
                        };
                        self.content_index
                            .tools
                            .entry(tools.turn_id.clone())
                            .or_default()
                            .insert(tool.id.clone(), position.clone());
                        self.content_index
                            .running_tools
                            .extend(RunningToolPosition::for_tool(&position, tool));
                    }
                }
            }
        }
    }

    fn is_tool_boundary(&self, entry: &ExchangeEntry) -> bool {
        match entry {
            ExchangeEntry::Steering { .. } | ExchangeEntry::Response { .. } => true,
            ExchangeEntry::Event { id } => {
                self.content_index.nodes.get(id).is_some_and(|&position| {
                    matches!(
                        self.node_list[position],
                        ExchangeNode::QuestionPresented { .. } | ExchangeNode::ExchangeInput { .. }
                    )
                })
            }
            ExchangeEntry::Commentary { commentary } => {
                self.commentary_is_eligible(commentary)
                    || matches!(&commentary.source, CommentarySource::Provider { turn_id, message_id }
                    if self.turn_by_id(turn_id)
                        .and_then(|turn| turn.message(message_id))
                        .is_some_and(|message| message.role() == Some(forge_provider_api::AgentMessageRole::Response)))
            }
        }
    }

    fn insert_entry(&mut self, order: Option<SourceOrder>, entry: ExchangeEntry) -> EntryPosition {
        let position = self.entry.insert(order, entry);
        self.index_entry_boundary(&position);
        position
    }

    fn index_entry_boundary(&mut self, position: &EntryPosition) {
        let entry = &self.entry.ordered[position];
        if self.is_tool_boundary(entry) {
            self.content_index.boundaries.insert(position.clone());
        } else {
            self.content_index.boundaries.remove(position);
        }
        if matches!(entry, ExchangeEntry::Commentary { commentary } if self.commentary_is_eligible(commentary))
        {
            self.content_index.commentary.insert(position.clone());
        } else {
            self.content_index.commentary.remove(position);
        }
    }

    /// Append a source node and establish its ordinary event or input row.
    pub fn append_content_node(&mut self, node: ExchangeNode) {
        let index = self.node_list.len();
        self.node_list.push(node);
        self.index_admitted_node(
            self.node_list
                .handle_at(index)
                .expect("newly admitted node"),
        );
    }

    /// Install saved message content without applying a provider observation.
    pub fn restore_saved_message(
        &mut self,
        turn_index: usize,
        message: crate::turn::Message,
    ) -> Result<()> {
        let turn = &mut self.turn[turn_index];
        let turn_id = turn.id().to_owned();
        let id = message.id().to_owned();
        turn.restore_message(message)?;
        self.append_content_node(ExchangeNode::TurnContent {
            id: format!("{turn_id}:content:{id}"),
            turn_id,
            item: TurnItem::Message { id: id.clone() },
        });
        self.refresh_message_entry(turn_index, &id);
        Ok(())
    }

    /// Install a saved tool and its committed activity under the owning turn.
    pub fn restore_saved_tool(
        &mut self,
        turn_index: usize,
        item: &forge_provider_api::ItemId,
        tool: crate::turn::ToolCall,
        execution: crate::turn::ToolExecution,
    ) -> Result<()> {
        let turn = &mut self.turn[turn_index];
        ensure!(
            turn.provider() == &execution.address && &execution.item_id == item,
            "saved tool changed its owning turn"
        );
        let prepared = ToolStore::from_saved(tool, execution)?;
        let turn_id = turn.id().to_owned();
        turn.install_tool_item(item.as_str());
        self.append_content_node(ExchangeNode::TurnContent {
            id: format!("{turn_id}:content:{item}"),
            turn_id: turn_id.clone(),
            item: TurnItem::Tool {
                id: item.to_string(),
            },
        });
        self.install_tool(&turn_id, item, prepared);
        Ok(())
    }

    fn index_admitted_node(&mut self, handle: SourceHandle) {
        let position = self.node_list.position(handle);
        let node = &self.node_list[handle];
        let entry = match node {
            ExchangeNode::TurnContent { .. } => None,
            ExchangeNode::ExchangeInput { .. } => Some(ExchangeEntry::Steering {
                id: node.id().to_owned(),
            }),
            _ => Some(ExchangeEntry::Event {
                id: node.id().to_owned(),
            }),
        };
        if let Some((invocation, submission)) = self.consumption_anchor_submission(node) {
            let (invocation, submission) = (invocation.clone(), submission.clone());
            self.content_index
                .index_consumption_anchor(&position, invocation, submission);
        }
        if let ExchangeNode::TurnContent {
            turn_id,
            item: TurnItem::Message { id },
            ..
        } = node
            && let Some(&turn_index) = self.content_index.turn.get(turn_id)
            && let Some(message) = self.turn[turn_index].message(id)
        {
            let displayed = self.displays_node(node);
            self.content_index
                .index_layout_response(&position, message, displayed);
        }
        self.content_index.index_node(&position, node);
        if node.check_result_run_id().is_some() {
            self.refresh_selected_response();
        }
        if let Some(entry) = entry {
            self.insert_entry(Some(position.order), entry);
        }
    }

    /// Replace an early native echo with its admitted input, or insert before dispatched work.
    fn place_admitted_input(
        &mut self,
        node: ExchangeNode,
        anchor: Option<SourceHandle>,
        before: Option<SourceHandle>,
    ) -> SourceHandle {
        let handle = if let Some(anchor) = anchor {
            let previous = &self.node_list[anchor];
            let position = self.node_list.position(anchor);
            if let Some((invocation, submission)) = self.consumption_anchor_submission(previous) {
                let (invocation, submission) = (invocation.clone(), submission.clone());
                if let Some(invocations) =
                    self.content_index.consumption_anchors.get_mut(&submission)
                {
                    remove_placement(invocations, &invocation, &position);
                    if invocations.is_empty() {
                        self.content_index.consumption_anchors.remove(&submission);
                    }
                }
            }
            if let ExchangeNode::TurnContent { turn_id, .. } = previous {
                remove_placement(&mut self.content_index.turn_nodes, turn_id, &position);
                self.content_index
                    .layout_response_boundaries
                    .remove(&position);
            }
            self.content_index.nodes.remove(previous.id());
            self.node_list[anchor] = node;
            if let Some(before) = before {
                self.node_list.move_before(anchor, before);
            }
            anchor
        } else {
            let index = before.map_or(self.node_list.len(), |handle| self.node_list.rank(handle));
            self.node_list.insert(index, node);
            self.node_list
                .handle_at(index)
                .expect("newly inserted input")
        };
        self.index_admitted_node(handle);
        handle
    }

    /// Move a consumed input and its entry to the tail of the retained order.
    fn advance_consumed_input(&mut self, handle: SourceHandle) {
        let previous = self.node_list.position(handle);
        let node = &self.node_list[handle];
        let ExchangeNode::ExchangeInput { prompt } = node else {
            unreachable!("consumption indexes only input nodes");
        };
        self.content_index.unindex_input(&previous, node, prompt);
        let rank = self.node_list.rank(handle);
        self.node_list.move_to_tail(rank);
        let position = self.node_list.position(handle);
        let node = &self.node_list[handle];
        self.content_index.index_node(&position, node);
        if node.check_result_run_id().is_some() {
            self.refresh_selected_response();
        }
        self.relocate_content_entry(position);
    }

    /// Move an input or event entry without changing its identity or tie-breaker.
    fn relocate_content_entry(&mut self, position: SourcePosition) {
        let id = self.node_list[position.handle].id();
        let Some(key) = self.entry.by_id.get_mut(id) else {
            return;
        };
        if key.0.as_ref() == Some(&position.order) {
            return;
        }
        let entry = self
            .entry
            .ordered
            .remove(key)
            .expect("retained content entry");
        debug_assert!(matches!(
            &entry,
            ExchangeEntry::Steering { .. } | ExchangeEntry::Event { .. }
        ));
        self.content_index.boundaries.remove(key);
        key.0 = Some(position.order);
        let key = key.clone();
        self.entry.ordered.insert(key.clone(), entry);
        self.index_entry_boundary(&key);
    }

    /// Install prepared unsent steering rows for a queue transfer, rolling back on failure.
    pub fn commit_unsent_steering<E>(
        &mut self,
        rows: Vec<ExchangeInput>,
        commit: impl FnOnce(&Exchange) -> crate::error::Result<(), E>,
    ) -> crate::error::Result<(), E> {
        self.commit_rows(
            |exchange| {
                for prompt in rows {
                    exchange.append_content_node(ExchangeNode::ExchangeInput { prompt });
                }
            },
            commit,
        )
    }

    /// Stage the amendment while its task transaction captures the exchange boundary.
    pub fn commit_amendment<T, E: From<crate::error::ExchangeError>>(
        &mut self,
        change: crate::ArtifactChange,
        commit: impl FnOnce(&Exchange, &crate::ArtifactChange) -> crate::error::Result<T, E>,
    ) -> crate::error::Result<T, E> {
        ensure!(
            !self.has_content_node(&change.id),
            "duplicate execution artifact"
        );
        self.commit_rows(
            |exchange| exchange.append_content_node(ExchangeNode::ArtifactChange { change }),
            |exchange| {
                let Some(ExchangeNode::ArtifactChange { change }) = exchange.node_list.last()
                else {
                    unreachable!("staged amendment")
                };
                commit(exchange, change)
            },
        )
    }

    /// Undo only the input or artifact rows appended by this transaction.
    fn commit_rows<T, E>(
        &mut self,
        append: impl FnOnce(&mut Self),
        commit: impl FnOnce(&Self) -> crate::error::Result<T, E>,
    ) -> crate::error::Result<T, E> {
        let start = self.node_list.len();
        let entry_next = self.entry.next;
        append(self);
        let result = commit(self);
        if result.is_err() {
            while self.node_list.len() > start {
                let position = self.tail_placement();
                let row = self.node_list.pop().expect("staged row");
                let entry = self.entry.by_id[row.id()].clone();
                self.entry.remove(&entry);
                self.content_index.boundaries.remove(&entry);
                self.content_index.nodes.remove(row.id());
                if let ExchangeNode::ExchangeInput { prompt } = &row {
                    self.content_index.unindex_input(&position, &row, prompt);
                    if row.check_result_run_id().is_some() {
                        self.refresh_selected_response();
                    }
                }
            }
            self.entry.next = entry_next;
        }
        result
    }

    /// Append a validated plan event at the source tail without rebuilding indexes.
    pub fn append_plan_event(&mut self, event: std::sync::Arc<forge_plan::ExchangePlanEvent>) {
        debug_assert_eq!(event.node_count, self.source_node_count());
        debug_assert!(!self.has_content_node(&event.id));
        let id = event.id.clone();
        self.node_list.push(ExchangeNode::PlanEvent { event });
        self.content_index
            .nodes
            .insert(id, self.tail_placement().handle);
    }

    /// Check an indexed node identity without walking the exchange.
    pub fn has_content_node(&self, id: &str) -> bool {
        self.content_node_handle(id).is_some()
    }

    pub fn content_node(&self, id: &str) -> Option<&ExchangeNode> {
        self.content_node_handle(id)
            .map(|handle| &self.node_list[handle])
    }

    pub(super) fn content_node_position(&self, id: &str) -> Option<usize> {
        self.content_node_handle(id)
            .map(|handle| self.node_list.rank(handle))
    }

    fn content_node_handle(&self, id: &str) -> Option<SourceHandle> {
        self.content_index.nodes.get(id).copied()
    }

    fn tail_placement(&self) -> SourcePosition {
        let handle = self
            .node_list
            .handle_at(self.node_list.len() - 1)
            .expect("nonempty source");
        self.node_list.position(handle)
    }

    /// Count only the stored nodes external event owners address.
    pub fn source_node_count(&self) -> usize {
        self.node_list.source_count()
    }

    /// Resolve a durable source node without counting derived question rows.
    pub fn source_node(&self, position: usize) -> Option<&ExchangeNode> {
        self.node_list
            .source_handle_at(position)
            .map(|handle| &self.node_list[handle])
    }

    /// Count the stored nodes preceding a position in the full row list.
    pub fn source_boundary(&self, position: usize) -> usize {
        self.node_list.source_before(position)
    }

    pub fn question_row_positions(
        &self,
    ) -> impl ExactSizeIterator<Item = usize> + DoubleEndedIterator + '_ {
        self.content_index
            .question_rows
            .iter()
            .map(|position| self.node_list.rank(position.handle))
    }

    /// Update derived question rows after their identities and source boundaries have been checked.
    pub fn update_question_rows(
        &mut self,
        rows: impl Iterator<Item = ExchangeNode>,
        mut update: impl FnMut(&mut ExchangeNode, ExchangeNode),
    ) {
        for (position, row) in self.content_index.question_rows.iter().zip(rows) {
            update(&mut self.node_list[position.handle], row);
        }
    }

    /// Visit the source boundaries directly after the calls that produced question operations.
    pub fn question_call_boundaries(&self) -> impl Iterator<Item = usize> + '_ {
        self.content_index
            .question_calls
            .iter()
            .map(|position| self.source_boundary(self.node_list.rank(position.handle) + 1))
    }

    pub fn question_replies(&self) -> impl Iterator<Item = (&str, &str)> + '_ {
        let opening = match &self.opening {
            super::ExchangeOpening::User { content } => content.question_replies(),
            _ => &[],
        };
        opening
            .iter()
            .chain(
                self.content_index
                    .question_replies
                    .iter()
                    .flat_map(|position| self.node_list[position.handle].question_replies()),
            )
            .map(|response| {
                (
                    response.reply.question_id.as_str(),
                    response.reply.message_id.as_str(),
                )
            })
    }

    /// Get the selected response, falling back to a completed interim answer at close.
    pub fn response(&self) -> Option<(&ExchangeNode, &crate::turn::Message)> {
        if let Some(position) = &self.content_index.selected_response {
            let node = &self.node_list[position.handle];
            return Some((node, self.message_for_node(node)?));
        }
        self.interim_response_where(|_| true)
    }

    /// Restore the answer selected at close without replaying hidden check inputs.
    pub fn restore_selected_response(&mut self, turn_id: &str, message_id: &str) -> Result<()> {
        let id = format!("{turn_id}:content:{message_id}");
        let handle = self
            .content_node_handle(&id)
            .context("saved answer is missing")?;
        let position = self.node_list.position(handle);
        ensure!(
            self.content_index.responses.contains(&position)
                && self
                    .message_for_node(&self.node_list[handle])
                    .is_some_and(|message| message.state() == MessageState::Completed),
            "saved answer is not a completed response"
        );
        self.content_index.selected_response = Some(position);
        Ok(())
    }

    /// Choose an eligible response within a transcript subset when it excludes the selected node.
    pub fn response_where(
        &self,
        mut includes: impl FnMut(&ExchangeNode) -> bool,
    ) -> Option<(&ExchangeNode, &crate::turn::Message)> {
        let selected = self.response()?;
        if includes(selected.0) {
            return Some(selected);
        }
        self.content_index
            .responses
            .iter()
            .rev()
            .find_map(|position| {
                let node = &self.node_list[position.handle];
                if !includes(node) {
                    return None;
                }
                self.eligible_response(position)
                    .map(|message| (node, message))
            })
            .or_else(|| self.interim_response_where(includes))
    }

    /// Index of the first turn whose completed responses remain eligible for the exchange answer.
    pub fn response_start_turn(&self) -> usize {
        self.content_index.response_start_turn
    }

    /// Retire responses owned by turns through the replaced invocation.
    pub fn retire_responses_through(&mut self, turn_index: usize) {
        self.content_index.response_start_turn =
            self.content_index.response_start_turn.max(turn_index + 1);
        if self.content_index.response_start_turn >= self.turn.len() {
            self.content_index.selected_response = None;
            self.content_index.responses.clear();
        } else {
            self.refresh_selected_response();
        }
    }

    fn eligible_response(&self, position: &SourcePosition) -> Option<&crate::turn::Message> {
        let node = &self.node_list[position.handle];
        let ExchangeNode::TurnContent { turn_id, .. } = node else {
            return None;
        };
        if *self.content_index.turn.get(turn_id)? < self.content_index.response_start_turn {
            return None;
        }
        let message = self.message_for_node(node)?;
        (!self.awaits_check_result(node, message)).then_some(message)
    }

    fn interim_response_where(
        &self,
        mut includes: impl FnMut(&ExchangeNode) -> bool,
    ) -> Option<(&ExchangeNode, &crate::turn::Message)> {
        if !self.is_finished()
            || !matches!(
                self.state(),
                super::ExchangeState::Complete | super::ExchangeState::Failed
            )
        {
            return None;
        }
        self.content_index
            .responses
            .iter()
            .rev()
            .find_map(|position| {
                let node = &self.node_list[position.handle];
                let ExchangeNode::TurnContent { turn_id, .. } = node else {
                    return None;
                };
                if *self.content_index.turn.get(turn_id)? < self.content_index.response_start_turn
                    || !includes(node)
                {
                    return None;
                }
                let message = self.message_for_node(node)?;
                (message.state() == MessageState::Completed
                    && self.awaits_check_result(node, message))
                .then_some((node, message))
            })
    }

    fn refresh_selected_response(&mut self) {
        self.content_index.selected_response = self
            .content_index
            .responses
            .iter()
            .rev()
            .find(|position| self.eligible_response(position).is_some())
            .cloned();
    }

    fn refresh_response_candidate(&mut self, position: &SourcePosition, visible: bool) {
        if visible {
            self.content_index.responses.insert(position.clone());
            if self
                .content_index
                .selected_response
                .as_ref()
                .is_none_or(|current| position >= current)
                && self.eligible_response(position).is_some()
            {
                self.content_index.selected_response = Some(position.clone());
                return;
            }
        } else {
            self.content_index.responses.remove(position);
        }
        if self.content_index.selected_response.as_ref() == Some(position) {
            self.refresh_selected_response();
        }
    }

    pub fn message_for_node(&self, node: &ExchangeNode) -> Option<&crate::turn::Message> {
        let ExchangeNode::TurnContent {
            turn_id,
            item: TurnItem::Message { id },
            ..
        } = node
        else {
            return None;
        };
        self.turn_by_id(turn_id)?.message(id)
    }

    fn check_result_precedes(&self, run: &str, node: &ExchangeNode) -> bool {
        self.content_index
            .check_results
            .get(run)
            .and_then(|positions| positions.first())
            .zip(self.content_node_handle(node.id()))
            .is_some_and(|(result, message)| result.order < self.node_list.position(message).order)
    }

    /// Find response candidates affected by this check result, in source order.
    /// The caller compares result placement with the candidate before selecting an answer.
    pub fn check_result_dependents(&self, result: &ExchangeNode) -> Vec<&ExchangeNode> {
        let positions: BTreeSet<_> = result
            .check_result_run_id()
            .and_then(|run| self.content_index.response_dependencies.get(run))
            .into_iter()
            .flatten()
            .collect();
        positions
            .into_iter()
            .map(|position| &self.node_list[position.handle])
            .collect()
    }

    /// Check whether inserting a hidden result may change earlier result layout.
    pub fn check_result_changes_previous_boundary(&self, result: &ExchangeNode) -> bool {
        let is_check_result = |node: &ExchangeNode| {
            matches!(
                node,
                ExchangeNode::ExchangeInput { prompt } if prompt.is_check_result()
            )
        };
        let Some(handle) = self.content_node_handle(result.id()) else {
            return false;
        };
        if !is_check_result(result) {
            return false;
        }
        let position = self.node_list.position(handle);
        let inputs = &self.content_index.input_positions;
        let previous = inputs
            .range((Bound::Unbounded, Bound::Excluded(&position)))
            .next_back();
        // An existing next check keeps the preceding interval in the same continuation.
        if inputs
            .range((Bound::Excluded(&position), Bound::Unbounded))
            .next()
            .is_some_and(|next| is_check_result(&self.node_list[next.handle]))
        {
            return false;
        }
        self.content_index
            .layout_response_boundaries
            .range((Bound::Unbounded, Bound::Excluded(&position)))
            .next_back()
            .is_some_and(|candidate| previous.is_none_or(|previous| candidate > previous))
    }

    /// Rebuild entries against a replaced source sequence.
    pub fn reanchor_content(&mut self) {
        let positions: HashMap<_, _> = self
            .node_list
            .placements()
            .map(|(position, node)| (node.id(), position.order))
            .collect();
        self.entry.by_id.clear();
        for ((_, sequence), entry) in std::mem::take(&mut self.entry.ordered) {
            let order = positions.get(entry.anchor()).cloned();
            if order.is_some() || entry.anchor() == self.id {
                let position = (order, sequence);
                self.entry
                    .by_id
                    .insert(entry.id().to_owned(), position.clone());
                self.entry.ordered.insert(position, entry);
            }
        }
        self.index_content();
    }

    pub fn has_final_assistant(&self) -> bool {
        self.content_index.has_final_assistant
    }

    /// Refresh only the row of a message whose visibility or role changed.
    pub(super) fn refresh_message_entry(&mut self, turn_index: usize, message_id: &str) {
        let turn = &self.turn[turn_index];
        let Some(message) = turn.message(message_id) else {
            return;
        };
        self.content_index.has_final_assistant |= is_final_assistant(message);
        let id = format!("{}:content:{message_id}", turn.id());
        let Some(handle) = self.content_node_handle(&id) else {
            return;
        };
        let source = self.node_list.position(handle);
        let displayed = self.displays_node(&self.node_list[handle]);
        let visible = turn_index >= self.content_index.response_start_turn
            && super::thought::is_visible_response(message);
        let role = message.has_visible_text.then(|| message.role()).flatten();
        self.content_index
            .index_layout_response(&source, message, displayed);
        self.refresh_response_candidate(&source, visible);
        let existing = self.entry.by_id.get(&id).cloned();
        if let Some(position) = &existing
            && matches!(&self.entry.ordered[position], ExchangeEntry::Commentary { commentary }
                if !commentary.tool.is_empty() || !commentary.check.is_empty())
        {
            self.index_entry_boundary(position);
            return;
        }
        let replacement = match role {
            Some(forge_provider_api::AgentMessageRole::Response) => ExchangeEntry::Response { id },
            Some(forge_provider_api::AgentMessageRole::Commentary) => ExchangeEntry::Commentary {
                commentary: Commentary {
                    id,
                    source: CommentarySource::Provider {
                        turn_id: self.turn[turn_index].id().to_owned(),
                        message_id: message_id.to_owned(),
                    },
                    tool: Vec::new(),
                    tool_group_by_turn: HashMap::new(),
                    check: Vec::new(),
                },
            },
            None => {
                if let Some(position) = existing {
                    self.entry.remove(&position);
                    self.content_index.boundaries.remove(&position);
                    self.content_index.commentary.remove(&position);
                }
                return;
            }
        };
        if let Some(position) = existing {
            self.entry.ordered.insert(position.clone(), replacement);
            self.index_entry_boundary(&position);
        } else {
            self.insert_entry(Some(source.order), replacement);
        }
    }

    /// Enumerates completed check records through their persisted commentary owners.
    pub fn checks(&self) -> impl Iterator<Item = &crate::checks::CheckRun> {
        self.check_records().map(Arc::as_ref)
    }

    /// Share frozen check evidence when attaching it to an owned recovery result.
    pub fn check_records(&self) -> impl Iterator<Item = &Arc<crate::checks::CheckRun>> {
        self.entry
            .iter()
            .filter_map(|entry| match entry {
                ExchangeEntry::Commentary { commentary } => Some(&commentary.check),
                _ => None,
            })
            .flatten()
    }

    /// Attach a check to the commentary that was visible when it started.
    pub fn record_check(&mut self, run: impl Into<Arc<crate::checks::CheckRun>>) -> Result<bool> {
        let run = run.into();
        let node_count = run.placement.validate_exchange(self)?;
        if let Some(position) = self.content_index.check_positions.get(&run.id) {
            let Some(ExchangeEntry::Commentary { commentary }) =
                self.entry.ordered.get_mut(position)
            else {
                unreachable!("indexed check commentary");
            };
            let previous = commentary
                .check
                .iter_mut()
                .find(|check| check.id == run.id)
                .expect("indexed check");
            ensure!(
                previous.placement == run.placement,
                "check placement cannot change"
            );
            if Arc::ptr_eq(previous, &run) || previous.as_ref() == run.as_ref() {
                return Ok(false);
            }
            *previous = run;
            return Ok(true);
        }
        let rank = node_count
            .checked_sub(1)
            .and_then(|index| self.node_list.source_handle_at(index))
            .map(|handle| self.node_list.position(handle).order);
        let position = self
            .content_index
            .commentary
            .range(..=(rank, usize::MAX))
            .next_back()
            .cloned();
        let position = position.unwrap_or_else(|| {
            self.insert_entry(
                None,
                ExchangeEntry::Commentary {
                    commentary: Commentary {
                        id: format!("{}:initial", self.id),
                        source: CommentarySource::Initial {
                            anchor: self.id.clone(),
                        },
                        tool: Vec::new(),
                        tool_group_by_turn: HashMap::new(),
                        check: Vec::new(),
                    },
                },
            )
        });
        let ExchangeEntry::Commentary { commentary } = self
            .entry
            .ordered
            .get_mut(&position)
            .expect("indexed check owner")
        else {
            unreachable!()
        };
        let insertion = commentary.check.partition_point(|left| {
            left.started_at_ms
                .cmp(&run.started_at_ms)
                .then_with(|| left.id.cmp(&run.id))
                .is_lt()
        });
        self.content_index
            .check_positions
            .insert(run.id.clone(), position);
        commentary.check.insert(insertion, run);
        Ok(true)
    }

    /// Borrow the identified tool in its original turn without searching commentary groups.
    pub fn tool(&self, turn_id: &str, item: &forge_provider_api::ItemId) -> Option<&ToolCall> {
        self.tool_store(turn_id, item.as_str())?.get_item(item)
    }

    /// Resolve a rendered call's original execution evidence by its local turn and item.
    pub fn tool_execution(&self, turn_id: &str, item: &str) -> Option<&crate::turn::ToolExecution> {
        self.tool_store(turn_id, item)?.execution(item)
    }

    /// Borrow one durable tool record under its full provider address.
    pub fn tool_history_record(
        &self,
        address: &crate::turn::ToolAddress,
    ) -> Option<(&str, &ToolCall, &crate::turn::ToolExecution)> {
        let turn_id = self.turn_by_address(&address.turn)?.id();
        let item = &address.item_id;
        let store = self.tool_store(turn_id, item.as_str())?;
        Some((
            turn_id,
            store.get_item(item)?,
            store.execution(item.as_str())?,
        ))
    }

    /// Resolve the tool and its ordered commentary owner without cloning either.
    pub(crate) fn tool_content(
        &self,
        turn_id: &str,
        item: &str,
    ) -> Option<(&EntryPosition, &ExchangeEntry, (usize, usize), &ToolCall)> {
        let position = self.content_index.tools.get(turn_id)?.get(item)?;
        let entry = self.entry.ordered.get(&position.entry)?;
        let ExchangeEntry::Commentary { commentary } = entry else {
            unreachable!("indexed tool commentary");
        };
        let tool = commentary.tool[position.group].store.get(item)?;
        Some((
            &position.entry,
            entry,
            (position.group, position.item),
            tool,
        ))
    }

    /// Resolve the previous call in this tool's admitted commentary store.
    pub fn tool_predecessor_in_group(
        &self,
        address: &crate::turn::ToolAddress,
    ) -> Option<crate::turn::ToolAddress> {
        let turn_id = self.turn_by_address(&address.turn)?.id();
        let item = address.item_id.as_str();
        let position = self.tool_position(turn_id, item)?.item.checked_sub(1)?;
        let previous = self.tool_store(turn_id, item)?.item_order().get(position)?;
        Some(crate::turn::ToolAddress {
            turn: address.turn.clone(),
            item_id: previous.clone(),
        })
    }

    fn tool_store(&self, turn_id: &str, tool_id: &str) -> Option<&crate::turn::ToolStore> {
        let ToolPosition { entry, group, .. } = self.tool_position(turn_id, tool_id)?;
        let ExchangeEntry::Commentary { commentary } = &self.entry.ordered[&entry] else {
            unreachable!("indexed tool commentary");
        };
        Some(&commentary.tool[group].store)
    }

    /// Settle tools whose turns already ended.
    pub(crate) fn settle_tools(&mut self, now_ms: i64) {
        let now = self.tool_instant(now_ms);
        let finishing: Vec<_> = self
            .content_index
            .running_tools
            .iter()
            .filter_map(|running| {
                let (turn_id, _, _) = self.running_tool_at(&running.position);
                match self.turn_by_id(turn_id)?.state() {
                    crate::turn::TurnState::Finished { outcome } => {
                        Some((running.position.clone(), outcome))
                    }
                    crate::turn::TurnState::Running => None,
                }
            })
            .collect();
        for (position, outcome) in finishing {
            self.update_settling_tool(&position, |store, item| {
                store.finish(item, outcome, now);
            });
        }
    }

    pub fn tools(&self) -> impl Iterator<Item = (&crate::turn::Turn, &ToolCall)> {
        self.tool_groups().flat_map(|tools| {
            let turn = self.turn_by_id(&tools.turn_id);
            tools
                .store
                .iter()
                .filter_map(move |tool| turn.map(|turn| (turn, tool)))
        })
    }

    /// Return the occupied duration of the exchange's tools without revisiting past calls.
    pub fn tool_duration(&self, now_ms: i64) -> Option<u64> {
        self.tool_duration_index()
            .elapsed(self.tool_instant(now_ms))
    }

    pub fn tool_duration_index(&self) -> &ToolDurationIndex {
        &self.content_index.tool_duration
    }

    /// Visit only tools with a live execution record and retain their native address.
    pub fn running_tools(
        &self,
    ) -> impl Iterator<Item = (&crate::turn::Turn, &forge_provider_api::ItemId, &ToolCall)> {
        self.content_index
            .running_tools
            .iter()
            .filter_map(|running| {
                let (turn, item, tool) = self.running_tool_at(&running.position);
                Some((self.turn_by_id(turn)?, item, tool))
            })
    }

    /// Describe the newest running tool and the number of other calls still running.
    pub fn running_tool_label(&self) -> Option<String> {
        let running = self.content_index.running_tools.len();
        let (_, _, tool) = self.running_tool_at(&self.content_index.running_tools.last()?.position);
        let title = if tool.title.trim().is_empty() {
            &tool.kind
        } else {
            &tool.title
        };
        Some(if running == 1 {
            title.clone()
        } else {
            format!("{title} (+{})", running - 1)
        })
    }

    fn running_tool_at(
        &self,
        ToolPosition { entry, group, item }: &ToolPosition,
    ) -> (&str, &forge_provider_api::ItemId, &ToolCall) {
        let ExchangeEntry::Commentary { commentary } = &self.entry.ordered[entry] else {
            unreachable!("indexed tool commentary");
        };
        let tools = &commentary.tool[*group];
        let item = &tools.store.item_order()[*item];
        let tool = tools.store.get_item(item).expect("indexed running tool");
        (&tools.turn_id, item, tool)
    }

    pub fn tools_for_turn<'exchange>(
        &'exchange self,
        turn_id: &'exchange str,
    ) -> impl Iterator<Item = &'exchange ToolCall> {
        self.tool_groups()
            .filter(move |tools| tools.turn_id == turn_id)
            .flat_map(|tools| tools.store.iter())
    }

    fn tool_groups(&self) -> impl Iterator<Item = &CommentaryTools> {
        self.entry
            .iter()
            .filter_map(|entry| match entry {
                ExchangeEntry::Commentary { commentary } => Some(commentary),
                _ => None,
            })
            .flat_map(|commentary| &commentary.tool)
    }

    /// Install a validated tool at the newly admitted node's source position.
    pub(crate) fn install_tool(
        &mut self,
        turn_id: &str,
        item: &forge_provider_api::ItemId,
        prepared: ToolStore,
    ) {
        let anchor = format!("{turn_id}:content:{item}");
        let order = self
            .node_list
            .position(self.content_index.nodes[&anchor])
            .order;
        let commentary_position = self.tool_commentary_position().unwrap_or_else(|| {
            self.insert_entry(
                Some(order),
                ExchangeEntry::Commentary {
                    commentary: Commentary {
                        id: format!("{anchor}:initial"),
                        source: CommentarySource::Initial { anchor },
                        tool: Vec::new(),
                        tool_group_by_turn: HashMap::new(),
                        check: Vec::new(),
                    },
                },
            )
        });
        let contribution =
            ToolCounter::contribution(prepared.get_item(item).expect("prepared admission"));
        let ExchangeEntry::Commentary { commentary } = self
            .entry
            .ordered
            .get_mut(&commentary_position)
            .expect("tool commentary")
        else {
            unreachable!("tool owner is commentary");
        };
        let group = if let Some(&group) = commentary.tool_group_by_turn.get(turn_id) {
            commentary.tool[group].store.install(prepared);
            group
        } else {
            let group = commentary.tool.len();
            commentary
                .tool_group_by_turn
                .insert(turn_id.to_owned(), group);
            commentary.tool.push(CommentaryTools {
                turn_id: turn_id.to_owned(),
                store: prepared,
            });
            group
        };
        let store = &commentary.tool[group].store;
        let position = ToolPosition {
            entry: commentary_position,
            group,
            item: store.item_order().len() - 1,
        };
        let tool = store.get_item(item).expect("admitted tool");
        if is_question_call(tool) {
            self.content_index
                .set_question_call(&self.node_list, turn_id, item.as_str(), true);
        }
        self.content_index
            .tools
            .entry(turn_id.to_owned())
            .or_default()
            .insert(item.as_str().to_owned(), position.clone());
        self.content_index
            .running_tools
            .extend(RunningToolPosition::for_tool(&position, tool));
        self.content_index
            .tool_duration
            .replace(None, ToolInterval::of(tool));
        self.tool_counter.add(contribution);
    }

    fn tool_commentary_position(&self) -> Option<EntryPosition> {
        self.content_index.boundaries.last().cloned().filter(|position| {
            matches!(&self.entry.ordered[position], ExchangeEntry::Commentary { commentary } if self.commentary_is_eligible(commentary))
        })
    }

    pub(crate) fn refresh_tool_timing(
        &mut self,
        turn_id: &str,
        item: &forge_provider_api::ItemId,
        elapsed_ms: u64,
    ) {
        use crate::turn::ToolState;
        let tool = self.tool(turn_id, item).expect("recorded tool");
        let running = tool.state() == ToolState::Running && tool.started_at_ms.is_some();
        if tool.state() != ToolState::Running && tool.started_at_ms.is_none() {
            self.metrics.timing_complete = false;
        }
        self.metrics.block(
            crate::ExchangeMetrics::tool_blocker_id(turn_id, item.as_str()),
            running,
            elapsed_ms,
        );
    }

    /// Admit late native updates only for a positively certified background command.
    pub(crate) fn accepts_settled_tool_update(
        &self,
        address: &forge_provider_api::TurnAddress,
        item_id: &forge_provider_api::ItemId,
        event: &forge_provider_api::ItemEvent,
    ) -> bool {
        let Some(turn) = self.turn_by_address(address) else {
            return false;
        };
        let Some(store) = self.tool_store(turn.id(), item_id.as_str()) else {
            return false;
        };
        store.execution(item_id.as_str()).is_some_and(|execution| {
            execution.address == *address
                && store
                    .get_item(item_id)
                    .is_some_and(|tool| execution.accepts_event_after_turn(tool, event))
        })
    }

    /// Check the native lifetime of the addressed tool without inspecting another item.
    pub(crate) fn has_running_background_tool(
        &self,
        address: &forge_provider_api::TurnAddress,
        item_id: &forge_provider_api::ItemId,
    ) -> bool {
        self.turn_by_address(address)
            .and_then(|turn| self.tool_store(turn.id(), item_id.as_str()))
            .is_some_and(|store| store.accepts_background_result(address, item_id))
    }

    /// Check whether this exchange still owns a native background terminal.
    pub fn has_running_background_terminals(&self) -> bool {
        self.running_tools()
            .any(|(turn, item, _)| self.has_running_background_tool(turn.provider(), item))
    }

    /// Address native interruption after the latest turn ended with a terminal still running.
    pub fn background_interrupt_scope(&self) -> Option<&forge_provider_api::InvocationScope> {
        self.turn
            .last()
            .filter(|turn| {
                turn.completed_at_ms().is_some() && self.has_running_background_terminals()
            })
            .map(|turn| &turn.provider().scope)
    }

    /// Update an admitted tool and refresh its occupancy indexes.
    pub(crate) fn record_tool_event(
        &mut self,
        turn_id: &str,
        address: &forge_provider_api::TurnAddress,
        item_id: &forge_provider_api::ItemId,
        event: &forge_provider_api::ItemEvent,
        now_ms: i64,
    ) -> Result<bool> {
        ensure!(
            self.turn_by_address(address)
                .is_some_and(|turn| turn.id() == turn_id
                    && (turn.state() == crate::turn::TurnState::Running
                        || self.accepts_settled_tool_update(address, item_id, event))),
            "completed turn rejects tool events"
        );
        let tool_id = item_id.as_str();
        let now = self.tool_instant(now_ms);
        if let Some(
            ref position @ ToolPosition {
                ref entry, group, ..
            },
        ) = self.tool_position(turn_id, tool_id)
        {
            let ExchangeEntry::Commentary { commentary } = self
                .entry
                .ordered
                .get_mut(entry)
                .expect("indexed tool owner")
            else {
                unreachable!("indexed tool commentary");
            };
            let store = &mut commentary.tool[group].store;
            if matches!(
                event,
                forge_provider_api::ItemEvent::Tool {
                    event: forge_provider_api::ToolItemEvent::Output(_),
                }
            ) {
                return Ok(store.record_item(address, item_id, event, now)?);
            }
            let previous = store.get_item(item_id).expect("indexed tool");
            let previous_position = RunningToolPosition::for_tool(position, previous);
            let previous_interval = ToolInterval::of(previous);
            let previous_asks = is_question_call(previous);
            let previous = ToolCounter::contribution(previous);
            if !store.record_item(address, item_id, event, now)? {
                return Ok(false);
            }
            let current = store.get_item(item_id).expect("updated tool");
            let current_position = RunningToolPosition::for_tool(position, current);
            let current_interval = ToolInterval::of(current);
            let current_asks = is_question_call(current);
            let current = ToolCounter::contribution(current);
            self.tool_counter.replace(previous, current);
            self.content_index
                .tool_duration
                .replace(previous_interval, current_interval);
            self.replace_running_tool(previous_position, current_position);
            if previous_asks != current_asks {
                self.content_index.set_question_call(
                    &self.node_list,
                    turn_id,
                    tool_id,
                    current_asks,
                );
            }
            return Ok(true);
        }
        crate::error::bail!("tool has no owned commentary")
    }

    pub(crate) fn prepare_turn_tool_finishes(
        &self,
        turn_id: &str,
        outcome: crate::turn::TurnOutcome,
        now_ms: i64,
    ) -> Vec<crate::turn::ToolTurnFinish> {
        let now = self.tool_instant(now_ms);
        self.running_tools_for_turn(turn_id)
            .filter_map(|(tool, execution)| {
                crate::turn::ToolTurnFinish::prepare(tool, execution, outcome, now)
            })
            .collect()
    }

    fn running_tools_for_turn<'a>(
        &'a self,
        turn_id: &'a str,
    ) -> impl Iterator<Item = (&'a ToolCall, &'a crate::turn::ToolExecution)> + 'a {
        self.content_index
            .running_tools
            .iter()
            .filter_map(move |running| {
                let (tool_turn, item, tool) = self.running_tool_at(&running.position);
                (tool_turn == turn_id).then(|| {
                    let store = self
                        .tool_store(tool_turn, item.as_str())
                        .expect("indexed owner");
                    (
                        tool,
                        store.execution(item.as_str()).expect("indexed execution"),
                    )
                })
            })
    }

    pub(crate) fn apply_turn_tool_finishes(
        &mut self,
        turn_id: &str,
        finishes: &[crate::turn::ToolTurnFinish],
    ) {
        for finish in finishes {
            let position = self
                .tool_position(turn_id, finish.call.item_id.as_str())
                .expect("prepared terminal tool owner");
            self.update_settling_tool(&position, |store, _| {
                store.apply_turn_finish(finish);
            });
        }
    }

    fn update_settling_tool(
        &mut self,
        position: &ToolPosition,
        update: impl FnOnce(&mut ToolStore, &forge_provider_api::ItemId),
    ) {
        let ToolPosition { entry, group, item } = position;
        let ExchangeEntry::Commentary { commentary } = self
            .entry
            .ordered
            .get_mut(entry)
            .expect("indexed tool owner")
        else {
            unreachable!("tool owner is commentary");
        };
        let tools = &mut commentary.tool[*group];
        let store = &mut tools.store;
        let item = store.item_order()[*item].clone();
        let previous = store.get_item(&item).expect("indexed tool");
        let previous_running = RunningToolPosition::for_tool(position, previous);
        let previous_interval = ToolInterval::of(previous);
        let previous_counter = ToolCounter::contribution(previous);
        let previous_asks = is_question_call(previous);
        update(store, &item);
        let current = store.get_item(&item).expect("updated tool");
        let current_running = RunningToolPosition::for_tool(position, current);
        self.tool_counter
            .replace(previous_counter, ToolCounter::contribution(current));
        self.content_index
            .tool_duration
            .replace(previous_interval, ToolInterval::of(current));
        let current_asks = is_question_call(current);
        if previous_asks != current_asks {
            self.content_index.set_question_call(
                &self.node_list,
                &tools.turn_id,
                &current.id,
                current_asks,
            );
        }
        self.replace_running_tool(previous_running, current_running);
    }

    fn replace_running_tool(
        &mut self,
        previous: Option<RunningToolPosition>,
        current: Option<RunningToolPosition>,
    ) {
        if previous != current {
            if let Some(previous) = previous {
                self.content_index.running_tools.remove(&previous);
            }
            self.content_index.running_tools.extend(current);
        }
    }

    fn tool_position(&self, turn_id: &str, tool_id: &str) -> Option<ToolPosition> {
        self.content_index.tools.get(turn_id)?.get(tool_id).cloned()
    }

    /// A delayed acknowledgement can place a result before a message that already streamed.
    pub fn awaits_check_result(&self, node: &ExchangeNode, message: &Message) -> bool {
        message
            .pending_check_results
            .iter()
            .any(|run| !self.check_result_precedes(run, node))
    }

    /// Identify the check continuation boundary for activity placement.
    pub fn response_continues_with_checks(&self, node: &ExchangeNode) -> bool {
        let Some(position) = self.content_node_position(node.id()) else {
            return false;
        };
        self.input_after(position)
            .is_some_and(super::ExchangeInput::is_check_result)
    }

    /// Borrow commentary and tools at their retained section-local positions.
    pub fn content<'source>(
        &'source self,
        nodes: &[&'source ExchangeNode],
        include_initial: bool,
    ) -> Result<ExchangeContentView<'source>> {
        let nodes = nodes
            .iter()
            .copied()
            .filter(|node| self.displays_node(node))
            .collect::<Vec<_>>();
        crate::thought::visible_content(self, &nodes, include_initial)
    }

    /// Apply a fixture event and report whether it changed the exchange.
    #[cfg(any(test, feature = "test-fixtures"))]
    pub fn apply_event(&mut self, event: &crate::turn::test_support::NativeEvent, now_ms: i64) -> Result<bool> {
        Ok(!matches!(
            self.update(&event.scope, &event.event, now_ms, Vec::new())?,
            crate::ExchangeChange::Unchanged
        ))
    }

    /// Record steering the provider acknowledged, optionally without a submission to track.
    #[cfg(any(test, feature = "test-fixtures"))]
    pub fn append_acknowledged_input(
        &mut self,
        invocation: &InvocationScope,
        id: Option<String>,
        submission_id: Option<SubmissionId>,
        content: UserInputContent,
        now_ms: i64,
    ) -> Result<ExchangeInput> {
        let origin = InputOrigin::Steering(invocation);
        let input = PreparedInput::new(self, origin, id, submission_id, content, now_ms)?;
        Ok(self.apply_prepared_input(input).clone())
    }

    /// Record input the provider accepted as the prompt of `invocation`.
    #[cfg(any(test, feature = "test-fixtures"))]
    pub fn append_fallback_prompt(
        &mut self,
        invocation: &InvocationScope,
        id: Option<String>,
        submission_id: Option<SubmissionId>,
        content: UserInputContent,
        now_ms: i64,
    ) -> Result<ExchangeInput> {
        let origin = InputOrigin::TurnPrompt(invocation);
        let input = PreparedInput::new(self, origin, id, submission_id, content, now_ms)?;
        Ok(self.apply_prepared_input(input).clone())
    }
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
            host_file_changes,
            check_setup,
            created_at_ms,
            node_list,
            entry,
            tool_counter: _,
            content_index: _,
            turn,
            turn_by_invocation: _,
            awaiting_input,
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
            && *host_file_changes == other.host_file_changes
            && *check_setup == other.check_setup
            && *node_list == other.node_list
            && *entry == other.entry
            && *turn == other.turn
            && *awaiting_input == other.awaiting_input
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

fn interrupted_turn_outcome(
    outcome: ExchangeOutcome,
) -> crate::error::Result<crate::turn::TurnOutcome> {
    use forge_provider_api::{
        FailureDisposition, ProviderErrorKind, ProviderOperation, ProviderOperationError,
        ProviderPhase,
        turn::{RetryDecision, TurnOutcome},
    };

    match outcome {
        ExchangeOutcome::Cancelled | ExchangeOutcome::Interrupted => Ok(TurnOutcome::Interrupted),
        ExchangeOutcome::Failed => Ok(TurnOutcome::Failed {
            error: ProviderOperationError::new(
                ProviderOperation::TurnStart,
                ProviderErrorKind::Unknown,
            )
            .at_phase(ProviderPhase::ReadingResult, FailureDisposition::Uncertain),
            retry: RetryDecision::NotAllowed,
        }),
        ExchangeOutcome::Complete | ExchangeOutcome::Unknown => {
            crate::error::bail!("exchange completion requires settled provider turns")
        }
    }
}
