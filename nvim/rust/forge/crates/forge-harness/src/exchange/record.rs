use super::*;
use crate::agent::Delegation;
use crate::plan::PlanElicitation;
use crate::provider::ScopeOwner;
use serde::{Deserialize, Serialize};

#[derive(Debug)]
enum InputAppend {
    User,
    /// The provider acknowledged receipt under this invocation.
    Acknowledged(forge_provider_api::InvocationScope),
    /// The receipt survived its invocation and no further consumption evidence can arrive.
    RecoveredSteering(forge_provider_api::InvocationScope),
    /// The provider accepted the input as the prompt of this invocation.
    Dispatched(forge_provider_api::InvocationScope),
    /// The provider accepted the fallback prompt before the owner wrote its history row.
    RecoveredPrompt(forge_provider_api::InvocationScope),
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

/// Reports the effect of one native observation on the exchange record.
#[derive(Debug, Default)]
pub(crate) struct ProviderObservation {
    /// Whether the observation changed durable exchange state.
    pub changed: bool,
    /// The acknowledged input this observation first showed as consumed.
    pub consumed_input: Option<ExchangeInput>,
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

/// Owns one conversation exchange and its provider turns.
#[derive(Clone, Debug, Serialize)]
pub struct Exchange {
    #[serde(default)]
    pub opening: super::ExchangeOpening,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub input_message_id: Option<String>,
    /// Runtime-only source for deferred tool output. Durable records keep output in their chunk table.
    #[serde(skip)]
    pub(crate) output_store: Option<std::path::PathBuf>,
    /// Immutable output identities retained by fork snapshots independently of source sessions.
    #[serde(default, skip_serializing_if = "std::collections::HashMap::is_empty")]
    pub(crate) archived_output: std::collections::HashMap<String, String>,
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
    pub node_list: Vec<ExchangeNode>,
    #[serde(default)]
    pub entry: Vec<super::ExchangeEntry>,
    #[serde(skip)]
    pub tool_counter: super::ToolCounter,
    #[serde(default)]
    /// Provider executions owned by this request, independently of UI grouping.
    pub turn: Vec<crate::turn::Turn>,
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
    /// Native input anchors that followed a completed response before acknowledgement.
    #[serde(default, skip_serializing_if = "std::collections::BTreeMap::is_empty")]
    pub(crate) follow_up_anchors: std::collections::BTreeMap<String, i64>,
}

#[derive(Deserialize)]
#[serde(remote = "Exchange")]
struct ExchangeRecord {
    #[serde(default)]
    pub opening: super::ExchangeOpening,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub input_message_id: Option<String>,
    /// Runtime-only source for deferred tool output. Durable records keep output in their chunk table.
    #[serde(skip)]
    pub(crate) output_store: Option<std::path::PathBuf>,
    /// Immutable output identities retained by fork snapshots independently of source sessions.
    #[serde(default, skip_serializing_if = "std::collections::HashMap::is_empty")]
    pub(crate) archived_output: std::collections::HashMap<String, String>,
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
    pub node_list: Vec<ExchangeNode>,
    #[serde(default)]
    pub entry: Vec<super::ExchangeEntry>,
    #[serde(skip)]
    pub tool_counter: super::ToolCounter,
    #[serde(default)]
    /// Provider executions owned by this request, independently of UI grouping.
    pub turn: Vec<crate::turn::Turn>,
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
    #[serde(default)]
    pub(crate) closed_input_consumption: Vec<forge_provider_api::InvocationScope>,
    #[serde(default)]
    pub(crate) follow_up_anchors: std::collections::BTreeMap<String, i64>,
}

impl<'de> Deserialize<'de> for Exchange {
    fn deserialize<Deserializer: serde::Deserializer<'de>>(
        deserializer: Deserializer,
    ) -> Result<Self, Deserializer::Error> {
        let mut exchange = ExchangeRecord::deserialize(deserializer)?;
        for node in &exchange.node_list {
            if let ExchangeNode::ExchangeInput { prompt } = node
                && prompt.follow_up_at_ms.is_some()
                && (!prompt.consumption.is_consumed()
                    || prompt.submission_id.is_none()
                    || !matches!(
                        &prompt.intent,
                        InputIntent::User {
                            content: crate::input::UserInputContent::UserText { .. }
                        }
                    ))
            {
                return Err(serde::de::Error::custom(
                    "conversation follow-up requires confirmed native user steering",
                ));
            }
        }
        let mut retained_tools = std::collections::HashSet::new();
        for entry in &exchange.entry {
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
        exchange
            .reconcile_entries()
            .map_err(serde::de::Error::custom)?;
        exchange.rebuild_tool_counter();
        Ok(exchange)
    }
}

impl Exchange {
    /// Get the timeline positions of the `question_ask` calls that asked questions, in order.
    ///
    /// Each successful call creates one question operation, so the n-th operation of this
    /// exchange belongs to the n-th position. A failed call created none and is skipped.
    pub(crate) fn question_call_positions(&self) -> Vec<usize> {
        let tool = |turn_id: &str, tool_id: &str| {
            self.entry.iter().find_map(|entry| match entry {
                ExchangeEntry::Commentary { commentary } => commentary
                    .tool
                    .iter()
                    .filter(|tools| tools.turn_id == turn_id)
                    .find_map(|tools| tools.store.get(tool_id)),
                _ => None,
            })
        };
        self.node_list
            .iter()
            .enumerate()
            .filter_map(|(position, node)| match node {
                ExchangeNode::TurnContent {
                    turn_id,
                    item: crate::turn::TurnItem::Tool { id },
                    ..
                } => tool(turn_id, id)
                    .filter(|call| {
                        !call.failed
                            && call
                                .title
                                .split('(')
                                .next()
                                .unwrap_or("")
                                .trim()
                                .ends_with("question_ask")
                    })
                    .map(|_| position),
                _ => None,
            })
            .collect()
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
            .find_map(|turn| turn.completed()?.result().checkpoint_id())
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
            .iter()
            .rev()
            .find(|turn| turn.state() == crate::turn::TurnState::Running)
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
            approval_mode: None,
            phase: crate::exchange::ExchangePhase::Queued,
            finalization_error: None,
            collection: None,
            cancellation_requested: false,
            stop_unrecorded_provider_work: false,
            check_owner: None,
            output_store: None,
            archived_output: Default::default(),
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
            entry: Vec::new(),
            node_list: Vec::new(),
            turn: Vec::new(),
            metrics: ExchangeMetrics::default(),
            comment: Vec::new(),
            checklist: None,
            closed_input_consumption: Vec::new(),
            follow_up_anchors: Default::default(),

            question: crate::exchange::ExchangeQuestion::None,
            clock: crate::exchange::ExchangeClock::Paused { elapsed_ms: 0 },
        }
    }

    /// Admit a registry-proven native child without manufacturing a submitted host input.
    pub(crate) fn observed(
        id: String,
        ordinal: u64,
        address: crate::provider::TurnAddress,
        started_at_ms: i64,
    ) -> anyhow::Result<Self> {
        anyhow::ensure!(
            !id.trim().is_empty() && ordinal > 0,
            "observed exchange identity is incomplete"
        );
        anyhow::ensure!(
            address.thread_id == address.scope.owner().thread_id()
                && address.turn_id == address.scope.turn_id()?,
            "observed turn identity disagrees with original owner"
        );
        let mut exchange = Self {
            id: id.clone(),
            session_id: address.scope.owner().session_id().as_str().to_owned(),
            agent_id: address.scope.owner().agent_id().as_str().to_owned(),
            ordinal,
            prompt: String::new(),
            opening: crate::exchange::ExchangeOpening::NativeAgent,
            approval_mode: None,
            phase: crate::exchange::ExchangePhase::Running,
            finalization_error: None,
            collection: None,
            cancellation_requested: false,
            stop_unrecorded_provider_work: false,
            check_owner: None,
            output_store: None,
            archived_output: Default::default(),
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
            created_at_ms: started_at_ms,
            tool_counter: Default::default(),
            entry: Vec::new(),
            node_list: Vec::new(),
            turn: vec![crate::turn::Turn::new(
                format!("{}:turn:1", id),
                address,
                started_at_ms,
            )],
            metrics: ExchangeMetrics::default(),
            comment: Vec::new(),
            checklist: None,
            closed_input_consumption: Vec::new(),
            follow_up_anchors: Default::default(),

            question: crate::exchange::ExchangeQuestion::None,
            clock: crate::exchange::ExchangeClock::Paused { elapsed_ms: 0 },
        };
        exchange.clock.resume(started_at_ms);
        Ok(exchange)
    }

    /// Freeze execution for persistence, allowing later cleanup or capture failure to downgrade the outcome.
    pub fn begin_finalization(
        &mut self,
        outcome: ExchangeOutcome,
        now_ms: i64,
    ) -> anyhow::Result<()> {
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
        self.settle_tools(now_ms);
        self.pause(now_ms);
        self.metrics.settle(self.elapsed(now_ms));
        self.set_awaiting_input(false);
        self.phase = super::ExchangePhase::Finalizing(outcome);
        self.provider_retry = None;
        Ok(())
    }

    /// Retain one compaction at its first observed position and merge terminal evidence.
    pub(crate) fn observe_compaction(
        &mut self,
        compaction: crate::provider::Compaction,
        now_ms: i64,
    ) {
        if let Some(ExchangeNode::Compaction {
            compaction: existing,
            ..
        }) = self.node_list.iter_mut().find(|node| {
            matches!(node, ExchangeNode::Compaction { compaction: existing, .. }
                if existing.id == compaction.id && existing.thread_id == compaction.thread_id)
        }) {
            existing.observe(compaction, now_ms);
        } else {
            self.close_running_messages();
            self.node_list.push(ExchangeNode::Compaction {
                id: format!(
                    "{}:compaction:{}:{}",
                    self.id, compaction.thread_id, compaction.id
                ),
                compaction: (compaction.observed(now_ms)).into(),
            });
        }
    }

    /// Stop active compaction presentation when its provider execution ends without confirmation.
    pub(crate) fn unconfirm_compaction(&mut self, thread_id: &str, now_ms: i64) {
        for node in &mut self.node_list {
            if let ExchangeNode::Compaction { compaction, .. } = node
                && compaction.thread_id == thread_id
                && compaction.state == crate::provider::CompactionState::Running
            {
                compaction.state = crate::provider::CompactionState::Unconfirmed;
                compaction.completed_at_ms = Some(now_ms);
            }
        }
    }

    /// Retain a committed host effect without rewriting native item snapshots.
    pub(crate) fn record_host_file_change(
        &mut self,
        change: &crate::tools::lsp::HostFileChange,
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
                        && self
                            .tools_for_turn(turn.id())
                            .any(|tool| tool.id == item_id.as_str())),
                "host file operation has no positively correlated native item"
            );
        }
        if let Some(previous) = self
            .host_file_changes
            .iter_mut()
            .find(|previous| previous.scope == change.scope && previous.call_id == change.call_id)
        {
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
            (scope.exchange_id.as_str() == self.id
                || self.turn.iter().any(|turn| &turn.provider().scope == scope))
                && scope.owner().session_id().as_str() == self.session_id
                && scope.owner().agent_id().as_str() == self.agent_id
        })
    }

    /// Reduce native evidence without deriving ownership from the currently visible turn.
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
        let mut candidate = self.clone();
        let mut consumed_input = None;
        let changed = candidate.reduce_provider_event(
            scope,
            event,
            now_ms,
            &mut consumed_input,
            pending_check_results,
        )?;
        if changed {
            *self = candidate;
        }
        Ok(ProviderObservation {
            changed,
            consumed_input: consumed_input.filter(|_| changed),
        })
    }

    fn reduce_provider_event(
        &mut self,
        scope: &crate::provider::EventScope,
        event: &forge_provider_api::ProviderEvent,
        now_ms: i64,
        consumed_input: &mut Option<ExchangeInput>,
        pending_check_results: Vec<String>,
    ) -> anyhow::Result<bool> {
        use forge_provider_api::{ItemEvent, ItemStart, ProviderEvent, TurnEvent};
        if !self.owns_scope(scope) {
            return Ok(false);
        }
        let (thread_id, turn_id) = match event {
            ProviderEvent::Turn {
                thread_id, turn_id, ..
            }
            | ProviderEvent::Item {
                thread_id, turn_id, ..
            } => (thread_id, turn_id),
            _ => return Ok(false),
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
            if let Some(existing) = self.turn.iter().find(|turn| turn.provider() == &address) {
                anyhow::ensure!(
                    existing.started_at_ms() == start.started_at_ms,
                    "native start timestamp cannot change"
                );
                return Ok(false);
            }
            self.start_turn(address, start.started_at_ms)?;
            return Ok(true);
        }
        let Some(index) = self
            .turn
            .iter()
            .position(|turn| turn.provider() == &address)
        else {
            return Ok(false);
        };
        match event {
            ProviderEvent::Turn {
                event: TurnEvent::InstructionRead(read),
                ..
            } => {
                anyhow::ensure!(
                    self.turn[index].completed().is_none(),
                    "completed turn rejects instruction reads"
                );
                let turn_id = self.turn[index].id().to_owned();
                let id = format!("{turn_id}:instruction:{}", read.path);
                if self.node_list.iter().any(|node| node.id() == id) {
                    return Ok(false);
                }
                self.node_list.push(ExchangeNode::InstructionRead {
                    id,
                    turn_id,
                    read: read.clone(),
                });
            }
            ProviderEvent::Turn {
                event: TurnEvent::Completed(completed),
                ..
            } => {
                let mut candidate = self.turn[index].clone();
                if !candidate.complete(completed)? {
                    return Ok(false);
                }
                self.metrics.complete_turn(&address, completed.result())?;
                candidate.set_usage(self.metrics.turn_usage(&address));
                self.turn[index] = candidate;
                let turn_id = self.turn[index].id().to_owned();
                self.finish_tools(
                    &turn_id,
                    completed.result().outcome(),
                    completed.result().completed_at_ms(),
                );
                self.rebuild_tool_counter();
                let ids = self
                    .tools_for_turn(&turn_id)
                    .map(|tool| format!("tool:{turn_id}:{}", tool.id))
                    .collect::<Vec<_>>();
                let elapsed = self.elapsed(now_ms);
                for id in ids {
                    self.metrics.block(id, false, elapsed);
                }
            }
            ProviderEvent::Turn {
                event: TurnEvent::Usage(report),
                ..
            } => {
                let mut candidate = self.turn[index].clone();
                if !candidate.record_usage_report(report)? {
                    return Ok(false);
                }
                self.metrics.usage_report(&address, report)?;
                candidate.set_usage(self.metrics.turn_usage(&address));
                self.turn[index] = candidate;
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
                event: TurnEvent::ModelResolved(model),
                ..
            } => {
                if !self.turn[index].record_model(model)? {
                    return Ok(false);
                }
            }
            ProviderEvent::Turn {
                event: TurnEvent::Error { error },
                ..
            } => {
                if !self.turn[index].record_error(*error) {
                    return Ok(false);
                }
            }
            ProviderEvent::Item { item_id, event, .. } => {
                let tool = matches!(
                    event,
                    ItemEvent::Started(
                        ItemStart::CommandExecution(_)
                            | ItemStart::FileChange(_)
                            | ItemStart::ToolCall(_)
                    ) | ItemEvent::Tool { .. }
                        | ItemEvent::Completed(
                            forge_provider_api::ItemCompletion::CommandExecution(_)
                                | forge_provider_api::ItemCompletion::FileChange(_)
                                | forge_provider_api::ItemCompletion::ToolCall(_)
                        )
                );
                // A finished turn ignores late messages and tools it never admitted. Late updates to
                // an admitted tool continue to record_tool_event, which accepts certified background
                // completion and rejects contradictory foreground output.
                let admitted_tool = tool
                    && self.turn[index].items().iter().any(|item| {
                        matches!(item, crate::turn::TurnItem::Tool { id } if id == item_id.as_str())
                    });
                if self.turn[index].state() != crate::turn::TurnState::Running && !admitted_tool {
                    return Ok(false);
                }
                let turn_id = self.turn[index].id().to_owned();
                let item_count = self.turn[index].items().len();
                if tool {
                    if !self.turn[index].items().iter().any(|item| matches!(item, crate::turn::TurnItem::Tool { id } if id == item_id.as_str())) {
                        anyhow::ensure!(!self.turn[index].messages().iter().any(|message| message.provider_id() == item_id), "item cannot change content family");
                        self.turn[index].admit_tool(item_id.as_str())?;
                    }
                } else {
                    self.turn[index].record_item_message(item_id, event, pending_check_results)?;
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
                            if let Some(prompt) =
                                self.consume_input(index, &submission, anchor, now_ms)
                            {
                                *consumed_input = Some(prompt);
                            }
                            continue;
                        }
                        NativeInput::HarnessAuthored | NativeInput::Unread => continue,
                    }
                    self.node_list.push(ExchangeNode::TurnContent {
                        id: format!("{turn_id}:content:{item_id}"),
                        turn_id: turn_id.clone(),
                        item,
                    });
                }
                if !tool
                    && !admitted_now
                    && let Some(prompt) = self.admit_read_native_input(index, item_id, now_ms)
                {
                    *consumed_input = Some(prompt);
                }
                if tool {
                    self.record_tool_event(&turn_id, &address, item_id, event, now_ms)?;
                    let tool = self
                        .tools_for_turn(&turn_id)
                        .find(|tool| tool.id == item_id.as_str())
                        .expect("recorded tool");
                    let running = tool.state() == crate::turn::ToolState::Running
                        && tool.started_at_ms.is_some();
                    if tool.state() != crate::turn::ToolState::Running
                        && tool.started_at_ms.is_none()
                    {
                        self.metrics.timing_complete = false;
                    }
                    let elapsed = self.elapsed(now_ms);
                    self.metrics
                        .block(format!("tool:{turn_id}:{item_id}"), running, elapsed);
                }
            }
            _ => return Ok(false),
        }
        for turn in &mut self.turn {
            turn.set_usage(self.metrics.turn_usage(turn.provider()));
        }
        self.reconcile_entries()?;
        self.metrics.observe_elapsed(self.elapsed(now_ms));
        Ok(true)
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
                if self.state() != ExchangeState::Running
                    || self.is_finished()
                    || !self.turn.iter().any(|turn| {
                        turn.provider().thread_id == *thread_id
                            && turn.provider().turn_id == *turn_id
                            && &turn.provider().scope
                                == scope.invocation().expect("validated scope")
                    })
                {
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
                let request_id = match event {
                    PermissionApprovalEvent::Resolved(value) => &value.request_id,
                    PermissionApprovalEvent::Cancelled(value) => &value.request_id,
                    PermissionApprovalEvent::Requested(_) => {
                        unreachable!("terminal transition matched")
                    }
                };
                if let Some(previous) =
                    self.approval_resolution
                        .iter()
                        .find(|previous| match previous {
                            PermissionApprovalEvent::Resolved(value) => {
                                &value.request_id == request_id
                            }
                            PermissionApprovalEvent::Cancelled(value) => {
                                &value.request_id == request_id
                            }
                            PermissionApprovalEvent::Requested(_) => false,
                        })
                {
                    anyhow::ensure!(
                        serde_json::to_value(previous)? == serde_json::to_value(event)?,
                        "permission terminal resolution cannot change"
                    );
                    return Ok(false);
                }
                self.approval_resolution.push(event.clone());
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
                    let id = format!("{turn_id}:skill:{}", read.resource_id);
                    if !self.node_list.iter().any(|node| node.id() == id) {
                        self.node_list.push(ExchangeNode::SkillRead {
                            id,
                            turn_id: turn_id.clone(),
                            read: read.clone(),
                        });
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
                || self
                    .turn
                    .iter()
                    .any(|turn| turn.provider().scope == address.scope))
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
        if let Some(index) = self
            .turn
            .iter()
            .position(|turn| turn.provider() == &address)
        {
            anyhow::ensure!(
                self.turn[index].started_at_ms() == now_ms,
                "native start timestamp cannot change"
            );
            return Ok(());
        }
        anyhow::ensure!(
            self.turn
                .iter()
                .all(|turn| turn.state() != crate::turn::TurnState::Running),
            "exchange already has a running provider turn"
        );
        let id = format!("{}:turn:{}", self.id, self.turn.len() + 1);
        self.turn.push(crate::turn::Turn::new(id, address, now_ms));
        // A requested stop belongs to the turn it stopped; recovery must not read it as the
        // user's intent for a later turn of the same exchange.
        self.cancellation_requested = false;
        self.stop_unrecorded_provider_work = false;
        Ok(())
    }

    /// Resolve an execution address without creating work from a late content event.
    pub fn turn_mut(
        &mut self,
        address: &crate::provider::TurnAddress,
    ) -> anyhow::Result<&mut crate::turn::Turn> {
        self.turn
            .iter_mut()
            .find(|turn| turn.provider() == address)
            .ok_or_else(|| anyhow::anyhow!("provider event has no admitted turn"))
    }

    /// Revalidate host prerequisites for the same retained invocation after a stale ticket.
    pub(crate) fn revalidate_host_settlement(
        &mut self,
        scope: &crate::provider::InvocationScope,
    ) -> anyhow::Result<()> {
        anyhow::ensure!(
            self.state() == ExchangeState::Complete
                && self.finalization_outcome() == Some(ExchangeOutcome::Complete)
                && self.disposition() == HistoryDisposition::Current,
            "only a current completed exchange can revalidate host settlement"
        );
        anyhow::ensure!(
            scope.exchange_id == forge_provider_api::ExchangeId::from(self.id.as_str())
                && *scope.owner().session_id()
                    == crate::provider::SessionId::from(self.session_id.as_str())
                && scope.owner().agent_id().as_str() == self.agent_id
                && self
                    .turn
                    .last()
                    .is_none_or(|turn| &turn.provider().scope == scope),
            "host settlement revalidation crosses invocation ownership"
        );
        self.phase = super::ExchangePhase::Finalizing(ExchangeOutcome::Complete);
        self.finalization_error = None;
        self.checkpoint_after = None;
        self.checkpoint_diff_text = None;
        self.attributed_matches_checkpoint = false;
        Ok(())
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
            matches!(
                self.state(),
                ExchangeState::Running | ExchangeState::Complete
            ) && self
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

    /// Continue explicit review feedback under the original exchange and checkpoint.
    pub(crate) fn revise_plan(&mut self, now_ms: i64) -> anyhow::Result<()> {
        anyhow::ensure!(
            matches!(
                self.state(),
                ExchangeState::Complete | ExchangeState::Running
            ) && !self.awaiting_input()
                && self.elicitation().is_none()
                && self
                    .turn
                    .iter()
                    .all(|turn| turn.state() != crate::turn::TurnState::Running),
            "plan revision requires a settled review exchange"
        );
        self.phase = super::ExchangePhase::Running;
        self.finalization_error = None;
        self.resume(now_ms)
    }

    /// Reopen completed source work for its automatic check repair without replacing its identity.
    pub(crate) fn repair_checks(&mut self, now_ms: i64) -> anyhow::Result<()> {
        anyhow::ensure!(
            self.state() == ExchangeState::Complete
                && !self.awaiting_input()
                && self.elicitation().is_none()
                && self.check_owner.is_some(),
            "automatic repair requires a completed exchange with check ownership"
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
        for turn in &mut self.turn {
            if turn.state() == crate::turn::TurnState::Running {
                turn.finish(crate::turn::TurnOutcome::Interrupted, now_ms)?;
            }
        }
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

    /// Only an unsent user opening with no completed work can disappear during draft recovery.
    pub(crate) fn is_provisional_user_opening(&self) -> bool {
        matches!(self.opening, super::ExchangeOpening::User { .. })
            && !self.is_finished()
            && self.turn.is_empty()
            && self.is_output_free()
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
    pub(crate) fn is_parked(&self) -> bool {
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
        let active_ms = if self.state() == ExchangeState::Running {
            self.clock.elapsed(now_ms)
        } else {
            let since_settled = self.completed_at_ms().map_or(0, |settled_at_ms| {
                u64::try_from(now_ms.saturating_sub(settled_at_ms)).unwrap_or(0)
            });
            self.clock.duration_ms().saturating_add(since_settled)
        };
        crate::turn::ToolInstant {
            wall_ms: now_ms,
            active_ms: Some(active_ms),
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
        self.node_list.iter().rev().find_map(|node| match node {
            ExchangeNode::Compaction { compaction, .. }
                if compaction.state == crate::provider::CompactionState::Running =>
            {
                Some(compaction.started_at_ms.unwrap_or(self.created_at_ms))
            }
            _ => None,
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
        for turn in &mut self.turn {
            if turn.state() == crate::turn::TurnState::Running {
                anyhow::ensure!(
                    outcome != ExchangeOutcome::Complete,
                    "exchange completion requires settled provider turns"
                );
                turn.finish(
                    match outcome {
                        ExchangeOutcome::Cancelled => crate::turn::TurnOutcome::Interrupted,
                        ExchangeOutcome::Interrupted => crate::turn::TurnOutcome::Interrupted,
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
                        ExchangeOutcome::Complete => crate::turn::TurnOutcome::Completed {
                            stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                        },
                    },
                    now_ms,
                )?;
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
        let delegation_id = format!("{}:agent:{run_id}:{operation_id}", self.id);
        if self.node_list.iter().any(|node| {
            matches!(
                node,
                ExchangeNode::AgentReference { agent }
                    if agent.id == delegation_id
            )
        }) {
            return Ok(false);
        }
        for turn in self
            .turn
            .iter_mut()
            .filter(|turn| turn.state() == crate::turn::TurnState::Running)
        {
            turn.close_message();
        }
        self.node_list.push(ExchangeNode::AgentReference {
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
    ) -> anyhow::Result<ExchangeInput> {
        self.record_input(InputAppend::User, None, None, intent, text, None, now_ms)
    }

    /// Adopt an unsent steer without inventing a native delivery receipt.
    pub(crate) fn retain_unsent_steer(
        &mut self,
        message: &crate::input::InputMessage,
        attachments: Vec<crate::attachment::InputAttachment>,
        now_ms: i64,
    ) -> anyhow::Result<()> {
        anyhow::ensure!(
            self.is_parked() && message.is_pending_steering(),
            "steering transfer lost its parked exchange or pending input"
        );
        if let Some(row) = self.node_list.iter().find_map(|node| match node {
            ExchangeNode::ExchangeInput { prompt } if prompt.id == message.id => Some(prompt),
            _ => None,
        }) {
            anyhow::ensure!(
                row.text == message.text,
                "steering identity changed content"
            );
            return Ok(());
        }
        self.node_list.push(ExchangeNode::ExchangeInput {
            prompt: ExchangeInput {
                id: message.id.clone(),
                text: message.text.clone(),
                created_at_ms: now_ms,
                intent: InputIntent::user_text(message.text.clone()),
                question: None,
                adopted_attachments: Some(attachments),
                submission_id: None,
                restarted_submission: None,
                consumption: InputConsumption::Unconfirmed,
                follow_up_at_ms: None,
            },
        });
        Ok(())
    }

    /// Retain accepted native input while its original exchange is still settling.
    ///
    /// Acknowledgement proves only that the provider owns the input. Journaled steering therefore
    /// waits as [`InputConsumption::AwaitingConsumption`] until its native echo reports the
    /// position where the provider consumed it. An echo that arrived first left an ordering
    /// anchor, which this acknowledgement replaces with a consumed row at that position.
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
    }

    /// Restore an accepted user steer whose transcript append did not survive owner shutdown.
    pub(crate) fn restore_accepted_steering(
        &mut self,
        invocation: &forge_provider_api::InvocationScope,
        id: String,
        submission: forge_provider_api::SubmissionId,
        text: String,
        delivery: crate::provider::session_execution::AcceptedInputDelivery,
        now_ms: i64,
    ) -> anyhow::Result<ExchangeInput> {
        use crate::provider::session_execution::AcceptedInputDelivery;
        let admission = match delivery {
            AcceptedInputDelivery::Steering => InputAppend::RecoveredSteering(invocation.clone()),
            AcceptedInputDelivery::TurnPrompt => InputAppend::RecoveredPrompt(invocation.clone()),
        };
        self.record_input(
            admission,
            Some(id),
            Some(submission),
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
    ) -> anyhow::Result<ExchangeInput> {
        let accepts_input = match admission {
            InputAppend::User => self.state() == ExchangeState::Running,
            InputAppend::Acknowledged(_) | InputAppend::Dispatched(_) => matches!(
                self.state(),
                ExchangeState::Running | ExchangeState::Finalizing
            ),
            InputAppend::RecoveredSteering(_) | InputAppend::RecoveredPrompt(_) => true,
        };
        if let Some(prompt) = self.node_list.iter().find_map(|node| match node {
            ExchangeNode::ExchangeInput { prompt }
                if id.as_ref() == Some(&prompt.id)
                    || (submission_id.is_some() && prompt.submission_id == submission_id) =>
            {
                Some(prompt)
            }
            _ => None,
        }) {
            return Ok(prompt.clone());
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
            (
                InputAppend::Acknowledged(invocation) | InputAppend::RecoveredSteering(invocation),
                Some(submission),
            ) if matches!(intent, InputIntent::User { .. }) => Some((invocation, submission)),
            _ => None,
        };
        let dispatched_invocation = match &admission {
            InputAppend::Dispatched(invocation) | InputAppend::RecoveredPrompt(invocation) => {
                Some(invocation)
            }
            InputAppend::User
            | InputAppend::Acknowledged(_)
            | InputAppend::RecoveredSteering(_) => None,
        };
        let anchor = steering
            .or(dispatched_invocation.zip(submission_id.as_ref()))
            .and_then(|(invocation, submission)| self.consumption_anchor(invocation, submission));
        let consumption = match steering {
            None => InputConsumption::Consumed,
            Some(_) if anchor.is_some() => InputConsumption::Consumed,
            Some((invocation, _))
                if matches!(admission, InputAppend::RecoveredSteering(_))
                    || self.closed_input_consumption.contains(invocation) =>
            {
                InputConsumption::Unconfirmed
            }
            Some((invocation, _)) => InputConsumption::AwaitingConsumption {
                invocation: invocation.clone(),
            },
        };
        let dispatched_turn = dispatched_invocation.and_then(|invocation| {
            self.turn
                .iter()
                .find(|turn| &turn.provider().scope == invocation)
        });
        let dispatched_position = dispatched_turn.and_then(|turn| {
            self.node_list.iter().position(|node| {
                matches!(
                    node,
                    ExchangeNode::TurnContent { turn_id, .. }
                        | ExchangeNode::SkillRead { turn_id, .. }
                        | ExchangeNode::InstructionRead { turn_id, .. } if turn_id == turn.id()
                )
            })
        });
        // A steering acknowledgement has no consumption boundary. A late prompt receipt
        // belongs to the start of its turn and must leave that turn's message open.
        if steering.is_none() && dispatched_turn.is_none() {
            self.close_running_messages();
        }

        let prompt_ordinal = self
            .node_list
            .iter()
            .filter(|node| matches!(node, ExchangeNode::ExchangeInput { .. }))
            .count()
            + 1;
        let follow_up_at_ms = if submission_id.is_some()
            && matches!(
                &intent,
                InputIntent::User {
                    content: crate::input::UserInputContent::UserText { .. }
                }
            ) {
            if dispatched_invocation.is_some() {
                let boundary = dispatched_position
                    .into_iter()
                    .chain(anchor)
                    .min()
                    .unwrap_or(self.node_list.len());
                self.follows_completed_response(&self.node_list[..boundary], None)
                    .then_some(now_ms)
            } else {
                anchor.and_then(|position| {
                    self.follow_up_anchors
                        .get(self.node_list[position].id())
                        .copied()
                })
            }
        } else {
            None
        };
        let prompt = ExchangeInput {
            adopted_attachments: None,
            question,
            intent,
            id: id.unwrap_or_else(|| format!("{}:input:{prompt_ordinal}", self.id)),
            text,
            created_at_ms: now_ms,
            submission_id,
            restarted_submission: None,
            consumption,
            follow_up_at_ms,
        };
        let node = ExchangeNode::ExchangeInput {
            prompt: prompt.clone(),
        };
        match anchor {
            Some(position) => {
                let id = self.node_list[position].id();
                self.follow_up_anchors.remove(id);
                if let Some(start) = dispatched_position.filter(|start| *start < position) {
                    self.node_list.remove(position);
                    self.node_list.insert(start, node);
                } else {
                    self.node_list[position] = node;
                }
            }
            None => self
                .node_list
                .insert(dispatched_position.unwrap_or(self.node_list.len()), node),
        }
        self.reconcile_entries()?;
        Ok(prompt)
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
            .messages()
            .iter()
            .find(|message| message.id() == message_id)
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
        now_ms: i64,
    ) -> Option<ExchangeInput> {
        let message_id = self.turn[turn_index]
            .messages()
            .iter()
            .find(|message| message.provider_id() == provider_item)
            .map(|message| message.id().to_owned())?;
        let turn_id = self.turn[turn_index].id().to_owned();
        let has_node = self.node_list.iter().any(|node| {
            matches!(
                node,
                ExchangeNode::TurnContent {
                    turn_id: node_turn,
                    item: crate::turn::TurnItem::Message { id },
                    ..
                } if *node_turn == turn_id && *id == message_id
            )
        });
        if has_node {
            return None;
        }
        let node = ExchangeNode::TurnContent {
            id: format!("{turn_id}:content:{message_id}"),
            turn_id,
            item: crate::turn::TurnItem::Message {
                id: message_id.clone(),
            },
        };
        match self.classify_native_input(turn_index, &message_id) {
            NativeInput::Foreign => {
                self.node_list.push(node);
                None
            }
            NativeInput::Submission(submission) => {
                self.consume_input(turn_index, &submission, node, now_ms)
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
    ) -> Option<usize> {
        self.node_list.iter().position(|node| {
            self.consumption_anchor_submission(node)
                .is_some_and(|(scope, anchored)| scope == invocation && anchored == submission)
        })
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
        let turn = self.turn.iter().find(|turn| turn.id() == turn_id)?;
        let message = turn.messages().iter().find(|message| message.id() == id)?;
        if message.kind() != crate::turn::MessageKind::User {
            return None;
        }
        Some((&turn.provider().scope, message.submission_id()?))
    }

    /// Report whether the transcript shows this node at its exchange position.
    ///
    /// Ordinary steering awaiting consumption belongs to status. Typed question responses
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
            ExchangeNode::ExchangeInput { prompt } => {
                matches!(&prompt.intent, InputIntent::User { content } if content.is_question_reply())
                    || !prompt.is_awaiting_consumption()
            }
            ExchangeNode::TurnContent {
                turn_id,
                item: crate::turn::TurnItem::Message { id },
                ..
            } => {
                self.consumption_anchor_submission(node).is_none()
                    && !self
                        .turn
                        .iter()
                        .find(|turn| turn.id() == turn_id)
                        .and_then(|turn| turn.messages().iter().find(|message| message.id() == id))
                        .is_some_and(|message| {
                            message.role() == Some(forge_provider_api::AgentMessageRole::Response)
                                && message.state() == crate::turn::MessageState::Interrupted
                        })
            }
            _ => true,
        }
    }

    /// Enumerate acknowledged steering that waits for its provider's consumption report.
    pub(crate) fn awaiting_inputs(&self) -> impl Iterator<Item = &ExchangeInput> {
        self.node_list.iter().filter_map(|node| match node {
            ExchangeNode::ExchangeInput { prompt } if prompt.is_awaiting_consumption() => {
                Some(prompt)
            }
            _ => None,
        })
    }

    /// Decide whether a confirmed user input opens a new conversation section. A
    /// dispatched prompt uses the prefix before its turn, even if output arrived first.
    fn follows_completed_response(
        &self,
        prefix: &[ExchangeNode],
        native_turn: Option<&str>,
    ) -> bool {
        let mut next_input_is_check = false;
        for node in prefix.iter().rev() {
            if self.follow_up_anchors.contains_key(node.id()) {
                return false;
            }
            match node {
                ExchangeNode::ExchangeInput { prompt } => {
                    if prompt.follow_up_at_ms.is_some() {
                        return false;
                    }
                    next_input_is_check = matches!(
                        &prompt.intent,
                        InputIntent::User {
                            content: crate::input::UserInputContent::CheckResult { .. }
                        }
                    );
                }
                ExchangeNode::TurnContent {
                    turn_id,
                    item: crate::turn::TurnItem::Message { id },
                    ..
                } if native_turn.is_none_or(|owner| owner == turn_id.as_str()) => {
                    if let Some(message) = self
                        .turn
                        .iter()
                        .find(|turn| turn.id() == turn_id)
                        .and_then(|turn| turn.messages().iter().find(|message| message.id() == id))
                        .filter(|message| {
                            message.role() == Some(forge_provider_api::AgentMessageRole::Response)
                                && message.state() == crate::turn::MessageState::Completed
                                && !message.text().trim().is_empty()
                        })
                    {
                        return !next_input_is_check && !self.awaits_check_result(node, message);
                    }
                }
                _ => {}
            }
        }
        false
    }

    /// Apply one native consumption report for a journaled submission.
    ///
    /// An acknowledged input of the reporting invocation becomes consumed at the current tail,
    /// which is where the provider reported including it. A report that precedes acknowledgement
    /// retains `anchor` at the tail instead. Either first report closes the turn's current
    /// message so later output follows the input. A repeated report, a report for an input that
    /// already settled, and a report from another invocation change nothing.
    fn consume_input(
        &mut self,
        turn_index: usize,
        submission: &forge_provider_api::SubmissionId,
        anchor: ExchangeNode,
        now_ms: i64,
    ) -> Option<ExchangeInput> {
        let invocation = self.turn[turn_index].provider().scope.clone();
        let follows_response =
            self.follows_completed_response(&self.node_list, Some(self.turn[turn_index].id()));
        for node in &mut self.node_list {
            if let ExchangeNode::ExchangeInput { prompt } = node
                && prompt.restarted_submission.as_ref() == Some(submission)
            {
                prompt.consumption = InputConsumption::Consumed;
                prompt.restarted_submission = None;
            }
        }
        if let Some(position) = self.node_list.iter().position(|node| {
            matches!(node, ExchangeNode::ExchangeInput { prompt }
                if prompt.submission_id.as_ref() == Some(submission))
        }) {
            let ExchangeNode::ExchangeInput { prompt } = &mut self.node_list[position] else {
                unreachable!("position matched an input node");
            };
            if !matches!(&prompt.consumption,
                InputConsumption::AwaitingConsumption { invocation: owner } if *owner == invocation)
            {
                return None;
            }
            prompt.consumption = InputConsumption::Consumed;
            prompt.follow_up_at_ms = (follows_response
                && matches!(
                    &prompt.intent,
                    InputIntent::User {
                        content: crate::input::UserInputContent::UserText { .. }
                    }
                ))
            .then_some(now_ms);
            let consumed = prompt.clone();
            let node = self.node_list.remove(position);
            self.node_list.push(node);
            self.turn[turn_index].close_message();
            return Some(consumed);
        }
        if self.node_list.iter().any(|node| {
            self.consumption_anchor_submission(node)
                .is_some_and(|(_, anchored)| anchored == submission)
        }) {
            return None;
        }
        if follows_response {
            self.follow_up_anchors
                .insert(anchor.id().to_owned(), now_ms);
        }
        self.node_list.push(anchor);
        self.turn[turn_index].close_message();
        None
    }

    /// Settle every input still awaiting consumption as unconfirmed.
    ///
    /// The submission journal keeps such input `Accepted`, so settlement never authorizes replay.
    pub(crate) fn settle_input_consumption(&mut self) -> bool {
        let mut changed = false;
        for node in &mut self.node_list {
            if let ExchangeNode::ExchangeInput { prompt } = node
                && prompt.is_awaiting_consumption()
            {
                prompt.consumption = InputConsumption::Unconfirmed;
                changed = true;
            }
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
            InputAppend::User,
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

    /// End the current streamed message at a provider wait or input boundary.
    pub fn close_running_messages(&mut self) {
        for turn in self
            .turn
            .iter_mut()
            .filter(|turn| turn.state() == crate::turn::TurnState::Running)
        {
            turn.close_message();
        }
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
            output_store: None,
            archived_output: Default::default(),
            input_message_id: None,
            provider_retry: None,
            agent_id: "primary".into(),
            id: "interaction-one".into(),
            session_id: "session-one".into(),
            ordinal: 1,
            prompt: "inspect the repository".into(),
            opening: crate::exchange::ExchangeOpening::user_text("inspect the repository".into()),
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
            created_at_ms: 1,
            tool_counter: Default::default(),
            entry: Vec::new(),
            node_list: Vec::new(),
            metrics: ExchangeMetrics::default(),
            comment: Vec::new(),
            checklist: None,
            closed_input_consumption: Vec::new(),
            follow_up_anchors: Default::default(),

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
            TurnEvent::Started(forge_provider_api::turn::TurnStarted { started_at_ms: 10 }),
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
                    event: ToolItemEvent::Changes(crate::provider::ProviderChangeSet {
                        file: vec![crate::provider::ProviderFileChange {
                            path: "owned.rs".into(),
                            move_path: None,
                            kind: crate::provider::ProviderChangeKind::Add,
                            diff: "+owned".into(),
                        }],
                    }),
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
            forge_provider_api::TurnEvent::Started(forge_provider_api::turn::TurnStarted {
                started_at_ms: now_ms,
            }),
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
        assert!(!exchange.has_follow_up());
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
        assert_eq!(reopened.conversation_exchanges().count(), 1);
        Ok(())
    }

    /// Keep a deferred steer's prompt ahead of the continuation's already published output.
    #[test]
    fn dispatched_steer_precedes_output_that_arrived_before_acknowledgement() {
        let mut exchange = interaction();
        exchange.resume(1).unwrap();
        let original = running_turn(&mut exchange, "original", 1);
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
        let original_row = displayed(&exchange)[0].clone();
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
        let continuation_row = displayed(&exchange)[1].clone();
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
        assert_eq!(prompt.follow_up_at_ms, Some(6));
        assert_eq!(
            displayed(&exchange),
            [original_row, prompt.id, continuation_row]
        );
        let sections: Vec<_> = exchange.conversation_exchanges().collect();
        assert_eq!(sections.len(), 2);
        assert_eq!(
            sections[0].response().unwrap().1.text(),
            "Original response"
        );
        assert_eq!(sections[1].prompt, "Prefer the short form");
        assert!(sections[1].response().is_none());
        assert!(
            sections[1]
                .turn
                .iter()
                .flat_map(|turn| turn.messages())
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
        for node in &mut exchange.node_list {
            if let ExchangeNode::ExchangeInput { prompt } = node {
                prompt.restarted_submission = Some(replacement.clone());
            }
        }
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
        exchange.reconcile_entries().unwrap();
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
        let messages_before = exchange.turn[0].messages().len();
        let prompt = acknowledge(&mut exchange, &address, &steer, 5);
        assert_eq!(prompt.consumption, InputConsumption::Consumed);
        assert_eq!(exchange.turn[0].messages().len(), messages_before);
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

    /// Terminal coverage is not consumption evidence, whatever the outcome; settlement is.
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
                    text: text.into(),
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
            assert_eq!(displayed(&exchange).len(), 2, "streamed={streamed}");
        }
    }
}
