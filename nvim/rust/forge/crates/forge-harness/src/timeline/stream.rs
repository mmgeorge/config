use anyhow::{Context, Result, ensure};
use serde::Serialize;
use serde_json::Value;
use std::collections::{BTreeSet, HashMap};

use crate::exchange::ExchangeResumePredecessor;

use super::{ExchangeLocation, ExchangeSlot, ObservedAgentLocation, TimelineEntry};

/// Represents one atomic change to a session's projected timeline.
#[derive(Debug, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum TimelineOperation {
    Insert {
        index: usize,
        entry: EntryPublication,
    },
    Replace {
        index: usize,
        entry: EntryPublication,
    },
    Remove {
        index: usize,
        id: String,
    },
    /// The item changed without changing the exchange's input or settlement state.
    ToolLifecycle {
        index: usize,
        entry: EntryPublication,
        exchange_id: String,
        call: crate::turn::ToolAddress,
    },
    /// Update the paused clock and collection state without changing content ownership.
    ClockPaused {
        index: usize,
        entry: EntryPublication,
    },
    /// Refresh a parent's wait heading after a committed occupancy change.
    AgentWait {
        index: usize,
        entry: EntryPublication,
    },
    ExchangeUsage {
        index: usize,
        entry: EntryPublication,
        exchange_id: String,
    },
    ToolOutput {
        index: usize,
        entry_id: String,
        exchange_id: String,
        call: crate::turn::ToolAddress,
        offset: usize,
        delta: String,
    },
    /// Replace the recorded output of one existing tool.
    ToolOutputReplaced {
        index: usize,
        entry_id: String,
        exchange_id: String,
        call: crate::turn::ToolAddress,
        #[serde(skip)]
        output: crate::turn::ToolOutputText,
    },
    Message {
        index: usize,
        entry_id: String,
        exchange_id: String,
        turn: crate::provider::TurnAddress,
        item: forge_provider_api::ItemId,
        block_id: String,
        message_kind: crate::turn::MessageKind,
        layout_changed: bool,
        #[serde(skip)]
        append: Option<MessageAppendProjection>,
    },
}

#[derive(Clone)]
struct ChecklistAttributionProjection {
    turn_id: String,
    checklist_item_id: String,
}

/// The accepted byte append consumed by the host's transcript projection.
#[derive(Debug)]
pub struct MessageAppendProjection(pub(crate) std::sync::Arc<crate::exchange::MessageAppend>);

/// Identifies a changed entry and retains the facts consumed outside the presentation owner.
#[derive(Debug, Serialize)]
pub struct EntryPublication {
    pub id: String,
    pub(crate) detail: EntryDetail,
    /// Reproject a single exchange without refreshing unrelated input or agent ownership.
    #[serde(skip)]
    pub(crate) changed_exchange: Option<String>,
    /// The input appended by this replacement, used by the host's staging view.
    #[serde(skip)]
    pub(crate) accepted_input: Option<AcceptedInputPublication>,
    /// Input rows appended together while a parked exchange adopts queued steering.
    #[serde(skip)]
    pub(crate) adopted_inputs: Vec<String>,
    /// The steering rows whose native receipt changed staging or transcript visibility.
    #[serde(skip)]
    pub(crate) consumed_inputs: Option<ConsumedInputPublication>,
    /// Limit host transcript rendering to the standalone provider checklist.
    #[serde(skip)]
    pub(crate) checklist_only: bool,
    /// Refresh only the observed child summary, leaving root inputs and managed views alone.
    #[serde(skip)]
    pub(crate) observed_heading: Option<ObservedHeadingPublication>,
}

/// Identify the committed native heading and a compatible single-row replacement.
#[derive(Debug)]
pub(crate) struct ObservedHeadingPublication {
    pub(crate) id: String,
    pub(crate) text: Option<(String, String)>,
}

#[derive(Debug)]
pub(crate) struct AcceptedInputPublication {
    pub(crate) id: String,
    pub(crate) awaiting_consumption: bool,
}

#[derive(Debug)]
pub(crate) struct ConsumedInputPublication {
    pub(crate) ids: Vec<String>,
    pub(crate) transcript_changed: bool,
}

#[derive(Debug, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub(crate) enum EntryDetail {
    Exchange {
        state: crate::exchange::ExchangeState,
        finished: bool,
        activity: crate::broker::review_question::CommentAnswerActivity,
    },
    Status {
        status: Box<crate::session::state_machine::SessionPhase>,
        status_thoughts: bool,
        active_check_run: Option<String>,
    },
    Content,
}

impl From<&TimelineEntry> for EntryPublication {
    fn from(entry: &TimelineEntry) -> Self {
        let detail = match entry {
            TimelineEntry::Exchange { exchange, .. } => EntryDetail::Exchange {
                state: exchange.state(),
                finished: exchange.is_finished(),
                activity: crate::broker::review_question::CommentAnswerActivity::from_exchange(
                    exchange,
                ),
            },
            TimelineEntry::Status {
                status,
                status_thoughts,
                checks,
                ..
            } => EntryDetail::Status {
                status: Box::new(status.clone()),
                status_thoughts: *status_thoughts,
                active_check_run: checks
                    .as_ref()
                    .and_then(crate::checks::CheckStatus::first_running)
                    .map(|run| run.run_id.clone()),
            },
            _ => EntryDetail::Content,
        };
        Self {
            id: entry.id(),
            detail,
            changed_exchange: None,
            accepted_input: None,
            adopted_inputs: Vec::new(),
            consumed_inputs: None,
            checklist_only: false,
            observed_heading: None,
        }
    }
}

/// Owns a causally ordered session revision and its operations until publication.
#[derive(Debug, Serialize)]
pub struct TimelinePatch {
    pub session_id: String,
    pub base_revision: u64,
    pub revision: u64,
    pub operation: Vec<TimelineOperation>,
}

impl TimelinePatch {
    /// Describes changed presentation state without copying exchange contents.
    pub fn notification(&self) -> Value {
        let mut notification =
            serde_json::json!({"session_id":self.session_id,"revision":self.revision});
        for operation in &self.operation {
            match operation {
                TimelineOperation::Insert { entry, .. }
                | TimelineOperation::Replace { entry, .. } => {
                    if let EntryDetail::Status {
                        status,
                        active_check_run,
                        ..
                    } = &entry.detail
                    {
                        notification["status"] =
                            crate::codec::to_value(status).expect("serializable status");
                        notification["checks_running"] = Value::Bool(active_check_run.is_some());
                        notification["active_check_run"] = active_check_run
                            .as_ref()
                            .map_or(Value::Null, |id| Value::String(id.clone()));
                    }
                }
                TimelineOperation::Remove { id, .. }
                    if id == &format!("{}:status", self.session_id) =>
                {
                    notification["status"] = serde_json::json!({"kind":"idle"});
                    notification["checks_running"] = Value::Bool(false);
                    notification["active_check_run"] = Value::Null;
                }
                _ => {}
            }
        }
        notification
    }

    /// Report whether this revision carries any visible timeline mutation.
    pub fn is_empty(&self) -> bool {
        self.revision == self.base_revision
    }
}

/// Owns the last projected timeline and its monotonically increasing revision.
pub struct TimelineStream {
    session_id: String,
    revision: u64,
    entry_list: Vec<TimelineEntry>,
    value_list: Vec<Value>,
    entry_index: HashMap<String, usize>,
    exchange_owner: HashMap<String, ExchangeLocation>,
    observed_agent_owner: HashMap<String, ObservedAgentLocation>,
    managed_agent_index: HashMap<String, Vec<(u64, String)>>,
    root_exchanges: BTreeSet<usize>,
    latest_completed: Option<crate::exchange::Exchange>,
    root_responses: BTreeSet<usize>,
    agent_responses: HashMap<String, BTreeSet<(u64, String)>>,
    removed_exchange: std::collections::HashSet<String>,
    ticking: BTreeSet<usize>,
}

impl TimelineStream {
    /// Publish a task-start event at its retained exchange and end the associated child wait.
    pub(crate) fn publish_task_start(
        &mut self,
        source: &crate::exchange::Exchange,
        event: super::SessionEventRecord,
        status: &crate::session::state_machine::SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelinePatch>> {
        let Some(location) = self.exchange_owner.get(&source.id) else {
            return Ok(None);
        };
        let Some(status_index) = self.live_status_index(status_thoughts) else {
            return Ok(None);
        };
        let index = location.entry;
        let Some(exchange) = location.exchange_mut(&mut self.entry_list[index], &source.id) else {
            return Ok(None);
        };
        if exchange.session_id != source.session_id
            || exchange.agent_id != source.agent_id
            || exchange.state() != source.state()
            || exchange.clock != source.clock
            || exchange.source_node_count() != source.source_node_count()
            || exchange.turn.len() != source.turn.len()
        {
            return Ok(None);
        }
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        let now_ms = event.created_at_ms;
        super::ownership::insert_event(
            exchange,
            super::TimelineEvent::Session {
                event: Box::new(event),
            },
        )?;
        exchange.observe_blocker("agent_wait".into(), false, now_ms);

        let base_revision = self.revision;
        let mut operation = Vec::new();
        self.publish_entry_change(index, &mut operation);
        self.update_live_status(status_index, status, &mut operation);
        self.revision += 1;
        Ok(Some(TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation,
        }))
    }

    /// Insert an addressed, committed root opening before the retained session status.
    pub(crate) fn admit_root_exchange(
        &mut self,
        exchange: crate::exchange::Exchange,
        status: &crate::session::state_machine::SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelinePatch>> {
        use crate::exchange::{ExchangeOpening, ExchangeState, HistoryDisposition};
        use crate::input::UserInputContent;

        let Some(insertion) = self.live_status_index(status_thoughts) else {
            return Ok(None);
        };
        if insertion + 1 != self.entry_list.len()
            || exchange.session_id != self.session_id
            || exchange.agent_id
                != crate::session::HarnessSession::primary_agent_id(&self.session_id)
            || exchange.state() != ExchangeState::Running
            || exchange.disposition() != HistoryDisposition::Current
            || !matches!(
                exchange.opening,
                ExchangeOpening::User {
                    content: UserInputContent::UserText { .. }
                }
            )
            || !exchange.turn.is_empty()
            || !exchange.node_list.is_empty()
            || exchange.awaiting_input()
            || exchange.elicitation().is_some()
            || exchange.collection.is_some()
            || exchange.cancellation_requested
            || self.entry_index.contains_key(&exchange.id)
            || self.exchange_owner.contains_key(&exchange.id)
            || self
                .latest_root_exchange()
                .is_some_and(|previous| previous.ordinal >= exchange.ordinal)
        {
            return Ok(None);
        }
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );

        let base_revision = self.revision;
        let mut operation = Vec::new();
        let entry = TimelineEntry::Exchange {
            id: exchange.id.clone(),
            created_at_ms: exchange.created_at_ms,
            exchange: Box::new(exchange),
            agent_by_id: HashMap::new(),
        };
        self.upsert(entry, Value::Null, insertion, &mut operation);
        self.update_live_status(insertion + 1, status, &mut operation);
        self.revision += 1;
        Ok(Some(TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation,
        }))
    }

    /// Commit steering through its retained parked root and publish the appended inputs.
    pub(crate) fn commit_parked_steering(
        &mut self,
        scope: &crate::provider::InvocationScope,
        status_thoughts: bool,
        commit: impl FnOnce(
            &mut crate::exchange::Exchange,
        ) -> Result<
            Option<(
                crate::input::InputUpdate,
                crate::session::state_machine::SessionPhase,
            )>,
        >,
    ) -> Result<Option<(crate::input::InputUpdate, TimelinePatch)>> {
        use crate::exchange::ExchangeNode;

        let Some(status_index) = self.live_status_index(status_thoughts) else {
            return Ok(None);
        };
        let id = scope.exchange_id.as_str();
        let Some(owner) = self.exchange_owner.get(id) else {
            return Ok(None);
        };
        if !matches!(owner.slot, ExchangeSlot::Root) || !owner.route.is_empty() {
            return Ok(None);
        }
        let index = owner.entry;
        let Some(exchange) = owner.exchange_mut(&mut self.entry_list[index], id) else {
            return Ok(None);
        };
        let source_start = exchange.source_node_count();
        let source_tail = source_start
            .checked_sub(1)
            .and_then(|position| exchange.source_node(position));
        // Trailing derived rows can move when the newly committed source changes their anchor.
        if !exchange.is_parked()
            || exchange
                .turn
                .last()
                .is_none_or(|turn| &turn.provider().scope != scope)
            || exchange.node_list.last().map(ExchangeNode::id) != source_tail.map(ExchangeNode::id)
        {
            return Ok(None);
        }
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        let Some((update, status)) = commit(exchange)? else {
            return Ok(None);
        };
        let adopted_inputs = (source_start..exchange.source_node_count())
            .map(|position| {
                exchange
                    .source_node(position)
                    .expect("committed steer")
                    .id()
                    .to_owned()
            })
            .collect::<Vec<_>>();
        let mut patch = self.publish_scoped_exchange_change(
            index,
            id,
            !adopted_inputs.is_empty(),
            Some((status_index, &status)),
        );
        if !adopted_inputs.is_empty()
            && let Some(TimelineOperation::Replace { entry, .. }) = patch.operation.first_mut()
        {
            entry.adopted_inputs = adopted_inputs;
        }
        Ok(Some((update, patch)))
    }

    /// Append committed instruction or skill reads to their original root or managed exchange.
    pub(crate) fn append_read_rows(
        &mut self,
        source: &crate::exchange::Exchange,
        source_start: usize,
        root_status: Option<(&crate::session::state_machine::SessionPhase, bool)>,
    ) -> Result<Option<TimelinePatch>> {
        use crate::exchange::ExchangeNode;

        let Some(owner) = self.exchange_owner.get(&source.id) else {
            return Ok(None);
        };
        let status = match (owner.slot, root_status) {
            (ExchangeSlot::Root, Some((phase, thoughts))) => {
                let Some(index) = self.live_status_index(thoughts) else {
                    return Ok(None);
                };
                Some((index, phase))
            }
            (ExchangeSlot::Managed(_), None) => None,
            _ => return Ok(None),
        };
        let source_end = source.source_node_count();
        let index = owner.entry;
        let Some(exchange) = owner.exchange_mut(&mut self.entry_list[index], &source.id) else {
            return Ok(None);
        };
        if exchange.session_id != source.session_id
            || exchange.agent_id != source.agent_id
            || exchange.state() != source.state()
            || exchange.clock != source.clock
            || exchange.turn.len() != source.turn.len()
            || exchange
                .turn
                .last()
                .map(|turn| (turn.provider(), turn.state()))
                != source
                    .turn
                    .last()
                    .map(|turn| (turn.provider(), turn.state()))
            || exchange.source_node_count() != source_start
            || source_end < source_start
            || source_start.checked_sub(1).is_some_and(|prior| {
                exchange.source_node(prior).map(ExchangeNode::id)
                    != source.source_node(prior).map(ExchangeNode::id)
            })
        {
            return Ok(None);
        }
        let rows = (source_start..source_end)
            .map(|position| source.source_node(position).expect("addressed read row"));
        if rows.clone().any(|node| {
            !matches!(
                node,
                ExchangeNode::InstructionRead { .. } | ExchangeNode::SkillRead { .. }
            ) || exchange.has_content_node(node.id())
        }) {
            return Ok(None);
        }
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );

        for node in rows {
            exchange.append_content_node(node.clone());
        }
        exchange
            .metrics
            .observe_elapsed(source.metrics.observed_elapsed_ms);
        Ok(Some(self.publish_scoped_exchange_change(
            index,
            &source.id,
            source_start != source_end,
            status,
        )))
    }

    /// Apply a read append to its original retained exchange without altering session status.
    pub(crate) fn append_retained_read_rows(
        &mut self,
        address: &crate::provider::TurnAddress,
        edit: crate::storage::CommittedReadRows,
    ) -> Result<Option<TimelinePatch>> {
        if self
            .exchange_owner
            .get(&edit.exchange_id)
            .is_none_or(|owner| {
                !matches!(owner.slot, ExchangeSlot::Root | ExchangeSlot::Managed(_))
            })
        {
            return Ok(None);
        }
        self.append_owned_read_rows(address, edit)
    }

    fn append_owned_read_rows(
        &mut self,
        address: &crate::provider::TurnAddress,
        edit: crate::storage::CommittedReadRows,
    ) -> Result<Option<TimelinePatch>> {
        use crate::exchange::ExchangeNode;

        let Some(owner) = self.exchange_owner.get(&edit.exchange_id) else {
            return Ok(None);
        };
        let index = owner.entry;
        let Some(exchange) = owner.exchange_mut(&mut self.entry_list[index], &edit.exchange_id)
        else {
            return Ok(None);
        };
        let Some(turn) = exchange.turn_by_address(address) else {
            return Ok(None);
        };
        let clock = exchange.tool_clock();
        let predecessor = exchange
            .source_node_count()
            .checked_sub(1)
            .and_then(|last| exchange.source_node(last))
            .map(ExchangeNode::id);
        if turn.id() != edit.turn_id
            || (turn.state() != crate::turn::TurnState::Running) != edit.turn_settled
            || predecessor != edit.predecessor.as_deref()
            || exchange.node_list.len() != exchange.source_node_count()
            || clock.clock != edit.clock.clock
            || clock.running != edit.clock.running
            || clock.completed_at_ms != edit.clock.completed_at_ms
            || edit.rows.iter().any(|node| {
                !matches!(node, ExchangeNode::InstructionRead { turn_id, .. } | ExchangeNode::SkillRead { turn_id, .. }
                    if turn_id == &edit.turn_id)
                    || exchange.has_content_node(node.id())
            })
        {
            return Ok(None);
        }
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        let appended = !edit.rows.is_empty();
        for node in edit.rows {
            exchange.append_content_node(node);
        }
        exchange.metrics.observe_elapsed(edit.elapsed_ms);
        Ok(Some(self.publish_scoped_exchange_change(
            index,
            &edit.exchange_id,
            appended,
            None,
        )))
    }

    fn publish_scoped_exchange_change(
        &mut self,
        index: usize,
        exchange_id: &str,
        transcript_changed: bool,
        status: Option<(usize, &crate::session::state_machine::SessionPhase)>,
    ) -> TimelinePatch {
        let base_revision = self.revision;
        let mut operation = Vec::new();
        if transcript_changed {
            let mut entry = self.entry_change(index);
            entry.changed_exchange = Some(exchange_id.to_owned());
            operation.push(TimelineOperation::Replace { index, entry });
        } else {
            self.value_list[index] = Value::Null;
        }
        if let Some((status_index, status)) = status {
            self.update_live_status(status_index, status, &mut operation);
        }
        if !operation.is_empty() {
            self.revision += 1;
        }
        TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation,
        }
    }

    /// Apply an addressed user acknowledgement and publish its staging and status together.
    pub(crate) fn publish_root_input_acceptance(
        &mut self,
        source: &crate::exchange::Exchange,
        input_id: &str,
        scope: &crate::provider::InvocationScope,
        placement: &crate::exchange::CommittedInputPlacement,
        status: &crate::session::state_machine::SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelinePatch>> {
        let Some(status_index) = self.live_status_index(status_thoughts) else {
            return Ok(None);
        };
        let Some(location) = self.exchange_owner.get(&source.id) else {
            return Ok(None);
        };
        let index = location.entry;
        let TimelineEntry::Exchange {
            exchange,
            agent_by_id,
            ..
        } = &mut self.entry_list[index]
        else {
            return Ok(None);
        };
        if exchange.id != source.id
            || exchange.session_id != source.session_id
            || exchange.agent_id != source.agent_id
            || exchange.state() != crate::exchange::ExchangeState::Running
            || exchange.state() != source.state()
            || exchange.clock != source.clock
            || exchange.collection.is_some()
            || source.collection.is_some()
            || exchange.cancellation_requested
            || source.cancellation_requested
            || exchange.awaiting_input()
            || source.awaiting_input()
            || exchange.metrics.waiting_for_agent()
            || exchange.turn.len() != source.turn.len()
            || exchange
                .turn
                .last()
                .map(|turn| (turn.provider(), turn.state()))
                != source
                    .turn
                    .last()
                    .map(|turn| (turn.provider(), turn.state()))
            || exchange.node_list.len() != exchange.source_node_count()
            || source.node_list.len() != source.source_node_count()
            || (!agent_by_id.is_empty()
                && source.input_node(input_id).is_some_and(|prompt| {
                    !prompt.is_check_result() && prompt.consumption.is_consumed()
                }))
        {
            return Ok(None);
        }
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        let Some(edit) = exchange.project_accepted_input(source, input_id, scope, placement) else {
            return Ok(None);
        };
        let base_revision = self.revision;
        let mut operation = Vec::new();
        match edit {
            crate::exchange::ProjectedInput::Steering {
                awaiting_consumption,
            } => {
                let mut entry = self.entry_change(index);
                entry.changed_exchange = Some(source.id.clone());
                entry.accepted_input = Some(AcceptedInputPublication {
                    id: input_id.to_owned(),
                    awaiting_consumption,
                });
                operation.push(TimelineOperation::Replace { index, entry });
            }
            crate::exchange::ProjectedInput::CheckResult {
                layout_changed: true,
            } => {
                let mut entry = self.entry_change(index);
                entry.changed_exchange = Some(source.id.clone());
                operation.push(TimelineOperation::Replace { index, entry });
            }
            crate::exchange::ProjectedInput::CheckResult {
                layout_changed: false,
            } => {
                self.value_list[index] = Value::Null;
            }
        }
        self.update_live_status(status_index, status, &mut operation);
        if !operation.is_empty() {
            self.revision += 1;
        }
        Ok(Some(TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation,
        }))
    }

    /// Apply the committed native user item and its exact steering transition.
    pub(crate) fn update_root_native_input(
        &mut self,
        source: &crate::exchange::Exchange,
        update: &crate::exchange::MessageUpdate,
        edit: &crate::exchange::NativeInputHistoryEdit,
        status: &crate::session::state_machine::SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelinePatch>> {
        let Some(status_index) = self.live_status_index(status_thoughts) else {
            return Ok(None);
        };
        let Some(location) = self.exchange_owner.get(&source.id) else {
            return Ok(None);
        };
        let index = location.entry;
        let TimelineEntry::Exchange { exchange, .. } = &mut self.entry_list[index] else {
            return Ok(None);
        };
        if exchange.id != source.id
            || exchange.session_id != source.session_id
            || exchange.agent_id != source.agent_id
            || exchange.state() != source.state()
            || exchange.clock != source.clock
            || exchange.collection != source.collection
            || exchange.turn.len() != source.turn.len()
            || exchange.node_list.len() != exchange.source_node_count()
            || source.node_list.len() != source.source_node_count()
        {
            return Ok(None);
        }
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        let Some(transcript_changed) = exchange.project_native_input(source, update, edit) else {
            return Ok(None);
        };

        let mut ids = edit.restarted.clone();
        if let Some(crate::exchange::NativeInputSourceEdit::MoveConsumed { id, .. }) = &edit.source
        {
            ids.push(id.clone());
        }
        let base_revision = self.revision;
        let mut operation = Vec::new();
        if transcript_changed || !ids.is_empty() {
            let mut entry = self.entry_change(index);
            entry.changed_exchange = Some(source.id.clone());
            entry.consumed_inputs = Some(ConsumedInputPublication {
                ids,
                transcript_changed,
            });
            operation.push(TimelineOperation::Replace { index, entry });
        } else {
            self.value_list[index] = Value::Null;
        }
        self.update_live_status(status_index, status, &mut operation);
        if !operation.is_empty() {
            self.revision += 1;
        }
        Ok(Some(TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation,
        }))
    }

    /// Attach a newly spawned, queued child at its committed parent source tail.
    pub(crate) fn publish_child_spawn(
        &mut self,
        source: &crate::exchange::Exchange,
        run: crate::agent::Agent,
        child: crate::exchange::Exchange,
        status: &crate::session::state_machine::SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelinePatch>> {
        use super::AgentBranch;
        use crate::exchange::{ExchangeNode, ExchangeState, HistoryDisposition};

        // Validate the exact durable edge and reject projections missing earlier changes.
        let Some(position) = source.source_node_count().checked_sub(1) else {
            return Ok(None);
        };
        let Some(node @ ExchangeNode::AgentReference { agent }) = source.source_node(position)
        else {
            return Ok(None);
        };
        if run.session_id != self.session_id
            || source.session_id != self.session_id
            || child.session_id != self.session_id
            || agent.parent_exchange_id != source.id
            || agent.child_agent_id != run.id
            || child.agent_id != run.id
            || agent.child_exchange_id != child.id
            || child.state() != ExchangeState::Queued
            || child.disposition() != HistoryDisposition::Current
            || child.cancellation_requested
            || !child.turn.is_empty()
            || child.source_node_count() != 0
            || self.exchange_owner.contains_key(&child.id)
            || self.managed_agent_index.contains_key(&run.id)
        {
            return Ok(None);
        }
        let Some(owner) = self.exchange_owner.get(&source.id) else {
            return Ok(None);
        };
        let index = owner.entry;
        let Some(status_index) = self.live_status_index(status_thoughts) else {
            return Ok(None);
        };
        let TimelineEntry::Exchange {
            exchange,
            agent_by_id,
            ..
        } = &self.entry_list[index]
        else {
            return Ok(None);
        };
        if exchange.id != source.id
            || source.state() != ExchangeState::Running
            || exchange.state() != source.state()
            || exchange.clock != source.clock
            || exchange.turn.len() != source.turn.len()
            || exchange
                .turn
                .last()
                .map(|turn| (turn.provider(), turn.state()))
                != source
                    .turn
                    .last()
                    .map(|turn| (turn.provider(), turn.state()))
            || exchange.source_node_count() != position
            || position.checked_sub(1).is_some_and(|prior| {
                exchange.source_node(prior).map(ExchangeNode::id)
                    != source.source_node(prior).map(ExchangeNode::id)
            })
            || exchange.has_content_node(node.id())
            || agent_by_id.contains_key(&run.id)
        {
            return Ok(None);
        }
        let TimelineEntry::Status {
            agents,
            status: visible,
            ..
        } = &self.entry_list[status_index]
        else {
            unreachable!("validated status entry");
        };
        if visible != status {
            return Ok(None);
        }

        // Match snapshot traversal by root position and sibling creation order.
        let mut status_position = agents.len();
        for (position, agent) in agents.iter().enumerate() {
            let Some(other) = self.exchange_owner.get(&agent.exchange_id) else {
                return Ok(None);
            };
            let follows = if other.entry == index {
                let Some(AgentBranch::Delegation(id)) = other.route.first() else {
                    return Ok(None);
                };
                let Some(TimelineEntry::AgentLifecycle { run: sibling, .. }) =
                    agent_by_id.get(id.as_ref())
                else {
                    return Ok(None);
                };
                (sibling.created_at_ms, sibling.id.as_str()) > (run.created_at_ms, run.id.as_str())
            } else {
                other.entry > index
            };
            if follows {
                status_position = position;
                break;
            }
        }
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );

        // Install the new edge, child route and status in one revision.
        let status_agent = super::status_agent::snapshot(&run, &child, 0, status_thoughts);
        let run_id = run.id.clone();
        let child_id = child.id.clone();
        let child_ordinal = child.ordinal;
        let TimelineEntry::Exchange {
            exchange,
            agent_by_id,
            ..
        } = &mut self.entry_list[index]
        else {
            unreachable!("validated root exchange");
        };
        exchange.append_content_node(node.clone());
        agent_by_id.insert(
            run_id.clone(),
            TimelineEntry::AgentLifecycle {
                id: run_id.clone(),
                created_at_ms: run.created_at_ms,
                run: Box::new(run),
                exchange: vec![child],
                agent: Vec::new(),
            },
        );
        self.exchange_owner.insert(
            child_id.clone(),
            ExchangeLocation {
                entry: index,
                route: Box::new([AgentBranch::Delegation(run_id.as_str().into())]),
                slot: ExchangeSlot::Managed(0),
            },
        );
        self.managed_agent_index
            .insert(run_id, vec![(child_ordinal, child_id)]);
        let TimelineEntry::Status { agents, .. } = &mut self.entry_list[status_index] else {
            unreachable!("validated status entry");
        };
        agents.insert(status_position, status_agent);
        let base_revision = self.revision;
        let mut operation = Vec::new();
        self.publish_entry_change(index, &mut operation);
        self.publish_entry_change(status_index, &mut operation);
        self.revision += 1;
        Ok(Some(TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation,
        }))
    }

    /// Append a committed plan submission and its source rows to a compatible live exchange.
    pub(crate) fn publish_plan_submission(
        &mut self,
        source: &crate::exchange::Exchange,
        source_start: usize,
        lifecycle: crate::plan::PlanLifecycleRecord,
        status: &crate::session::state_machine::SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelinePatch>> {
        use crate::plan::PlanLifecycleKind;

        if lifecycle.session_id != source.session_id
            || !matches!(
                lifecycle.kind,
                PlanLifecycleKind::Created | PlanLifecycleKind::RevisionCreated
            )
        {
            return Ok(None);
        }
        let Some((exchange_id, event)) = super::planning::lifecycle_event(lifecycle, "") else {
            return Ok(None);
        };
        if exchange_id != source.id {
            return Ok(None);
        }
        self.publish_plan_artifacts(source, source_start, event, status, status_thoughts)
    }

    /// Append an execution amendment to the live exchange identified by its committed anchor.
    pub(crate) fn publish_execution_review(
        &mut self,
        source: &crate::exchange::Exchange,
        source_start: usize,
        execution_id: &str,
        record: crate::plan::execution::PlanExecutionLifecycleRecord,
        status: &crate::session::state_machine::SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelinePatch>> {
        if !matches!(
            &record.event,
            crate::plan::PlanExecutionLifecycleEvent::Review { .. }
        ) {
            return Ok(None);
        }
        let Some((exchange_id, event)) = super::planning::execution_event(execution_id, record)
        else {
            return Ok(None);
        };
        if exchange_id != source.id {
            return Ok(None);
        }
        self.publish_plan_artifacts(source, source_start, event, status, status_thoughts)
    }

    fn publish_plan_artifacts(
        &mut self,
        source: &crate::exchange::Exchange,
        source_start: usize,
        event: crate::plan::ExchangePlanEvent,
        status: &crate::session::state_machine::SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelinePatch>> {
        use crate::exchange::ExchangeNode;
        use crate::plan::PlanEventContent;

        let source_end = source.source_node_count();
        if event.node_count != source_end
            || !matches!(source_end.checked_sub(source_start), Some(1 | 2))
        {
            return Ok(None);
        }
        let Some(location) = self.exchange_owner.get(&source.id) else {
            return Ok(None);
        };
        let Some(status_index) = self.live_status_index(status_thoughts) else {
            return Ok(None);
        };
        let index = location.entry;
        let Some(exchange) = location.exchange_mut(&mut self.entry_list[index], &source.id) else {
            return Ok(None);
        };
        if exchange.session_id != source.session_id
            || exchange.agent_id != source.agent_id
            || exchange.state() != source.state()
            || exchange.clock != source.clock
            || exchange.awaiting_input() != source.awaiting_input()
            || exchange.elicitation().is_some()
            || source.elicitation().is_some()
            || exchange.turn.len() != source.turn.len()
            || exchange
                .turn
                .last()
                .map(|turn| (turn.provider(), turn.state()))
                != source
                    .turn
                    .last()
                    .map(|turn| (turn.provider(), turn.state()))
            || exchange.source_node_count() != source_start
            || source_start.checked_sub(1).is_some_and(|position| {
                exchange.source_node(position).map(ExchangeNode::id)
                    != source.source_node(position).map(ExchangeNode::id)
            })
            || exchange.has_content_node(&event.id)
        {
            return Ok(None);
        }
        let source_tail = (source_start..source_end)
            .map(|position| source.source_node(position).expect("addressed source tail"));
        let mut nodes = source_tail.clone();
        let first = nodes.next().expect("submission always adds an artifact");
        let matches_event = match (&event.content, first, nodes.next()) {
            (PlanEventContent::Lifecycle { .. }, ExchangeNode::ArtifactChange { .. }, None)
            | (
                PlanEventContent::Lifecycle { .. },
                ExchangeNode::PlanCommentResolution { .. },
                Some(ExchangeNode::ArtifactChange { .. }),
            ) => true,
            (PlanEventContent::Execution { .. }, ExchangeNode::ArtifactChange { change }, None) => {
                change.revision_request
            }
            _ => false,
        };
        if !matches_event
            || source_tail
                .clone()
                .any(|node| node.id() == event.id || exchange.has_content_node(node.id()))
        {
            return Ok(None);
        }
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );

        for node in source_tail {
            exchange.append_content_node(node.clone());
        }
        exchange.append_projected_plan_event(std::sync::Arc::new(event));
        let base_revision = self.revision;
        let mut operation = Vec::new();
        let mut entry = self.entry_change(index);
        entry.changed_exchange = Some(source.id.clone());
        operation.push(TimelineOperation::Replace { index, entry });
        self.update_live_status(status_index, status, &mut operation);
        self.revision += 1;
        Ok(Some(TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation,
        }))
    }

    /// Apply the next checklist revision to its retained exchange and original turn.
    pub(crate) fn update_exchange_checklist(
        &mut self,
        source: &crate::exchange::Exchange,
        address: &crate::provider::TurnAddress,
        previous_revision: Option<u64>,
        tool: Option<&crate::exchange::ToolLifecycleUpdate>,
        root_status: Option<(&crate::session::state_machine::SessionPhase, bool)>,
    ) -> Result<Option<TimelinePatch>> {
        let Some(owner) = self.exchange_owner.get(&source.id) else {
            return Ok(None);
        };
        let status = match (owner.slot, root_status) {
            (ExchangeSlot::Root, Some((phase, thoughts))) => {
                let Some(index) = self.live_status_index(thoughts) else {
                    return Ok(None);
                };
                Some((index, phase))
            }
            (ExchangeSlot::Managed(_), None) => None,
            _ => return Ok(None),
        };
        let index = owner.entry;
        let Some(exchange) = owner.exchange_mut(&mut self.entry_list[index], &source.id) else {
            return Ok(None);
        };
        if exchange.session_id != source.session_id
            || exchange.agent_id != source.agent_id
            || exchange.clock != source.clock
            || !exchange.has_turn(address)
            || exchange
                .checklist
                .as_ref()
                .map(|snapshot| snapshot.revision)
                != previous_revision
        {
            return Ok(None);
        }
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        if let Some(tool) = tool
            && !exchange.project_tool_lifecycle(source, tool)?
        {
            return Ok(None);
        }
        let visible = !crate::exchange::ChecklistSnapshot::same_presentation(
            exchange.checklist.as_ref(),
            source.checklist.as_ref(),
        );
        exchange.checklist.clone_from(&source.checklist);
        exchange
            .metrics
            .observe_elapsed(source.metrics.observed_elapsed_ms);
        Ok(Some(self.publish_checklist_entry(
            index, &source.id, tool, visible, status,
        )))
    }

    /// Apply a historical checklist to its retained running turn without refreshing session status.
    pub(crate) fn update_retained_checklist(
        &mut self,
        address: &crate::provider::TurnAddress,
        edit: crate::storage::CommittedChecklist,
    ) -> Result<Option<TimelinePatch>> {
        let Some(owner) = self.exchange_owner.get(&edit.exchange_id) else {
            return Ok(None);
        };
        if !matches!(owner.slot, ExchangeSlot::Root | ExchangeSlot::Managed(_)) {
            return Ok(None);
        }
        let index = owner.entry;
        let Some(exchange) = owner.exchange_mut(&mut self.entry_list[index], &edit.exchange_id)
        else {
            return Ok(None);
        };
        if exchange
            .checklist
            .as_ref()
            .map(|snapshot| snapshot.revision)
            != edit.previous_revision
            || !exchange.turn_by_address(address).is_some_and(|turn| {
                turn.id() == edit.turn_id && turn.state() == crate::turn::TurnState::Running
            })
        {
            return Ok(None);
        }
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        let visible = !crate::exchange::ChecklistSnapshot::same_presentation(
            exchange.checklist.as_ref(),
            Some(&edit.snapshot),
        );
        exchange.checklist = Some(edit.snapshot);
        exchange.metrics.observe_elapsed(edit.elapsed_ms);
        Ok(Some(self.publish_checklist_entry(
            index,
            &edit.exchange_id,
            None,
            visible,
            None,
        )))
    }

    fn publish_checklist_entry(
        &mut self,
        index: usize,
        exchange_id: &str,
        tool: Option<&crate::exchange::ToolLifecycleUpdate>,
        visible: bool,
        status: Option<(usize, &crate::session::state_machine::SessionPhase)>,
    ) -> TimelinePatch {
        self.value_list[index] = Value::Null;
        let base_revision = self.revision;
        let mut operation = Vec::new();
        if visible {
            let mut entry = self.entry_change(index);
            entry.changed_exchange = Some(exchange_id.to_owned());
            entry.checklist_only = tool.is_none();
            operation.push(TimelineOperation::Replace { index, entry });
        } else if let Some(tool) = tool
            && !matches!(tool.lifecycle, crate::turn::ToolLifecycle::Backgrounded)
        {
            // Attribution changes checklist retention only. Publish the visible tool at its address.
            operation.push(TimelineOperation::ToolLifecycle {
                index,
                entry: self.entry_change(index),
                exchange_id: exchange_id.to_owned(),
                call: tool.call.clone(),
            });
        }
        if let Some((status_index, status)) = status {
            self.update_live_status(status_index, status, &mut operation);
        }
        if !operation.is_empty() {
            self.revision += 1;
        }
        TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation,
        }
    }

    /// Apply metadata to the retained native turn and refresh its diagnostic rows when needed.
    pub(crate) fn update_turn_metadata(
        &mut self,
        exchange_id: &str,
        edit: &crate::turn::TurnMetadataEdit,
    ) -> Result<Option<TimelinePatch>> {
        let Some(owner) = self.exchange_owner.get(exchange_id) else {
            return Ok(None);
        };
        let index = owner.entry;
        let Some(exchange) = owner.exchange_mut(&mut self.entry_list[index], exchange_id) else {
            return Ok(None);
        };
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        if !exchange.project_turn_metadata(edit) {
            return Ok(None);
        }
        let base_revision = self.revision;
        let mut operation = Vec::new();
        if matches!(
            edit.change,
            crate::turn::TurnMetadataChange::Diagnostic { .. }
        ) {
            let mut entry = self.entry_change(index);
            entry.changed_exchange = Some(exchange_id.to_owned());
            operation.push(TimelineOperation::Replace { index, entry });
            self.revision += 1;
        } else {
            self.value_list[index] = Value::Null;
        }
        Ok(Some(TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation,
        }))
    }

    /// Settle the original projected turn from the receipt committed by its owner.
    pub(crate) fn prepare_retained_terminal(
        &self,
        exchange_id: &str,
        address: &crate::provider::TurnAddress,
        completed: &forge_provider_api::CompletedTurn,
        now_ms: i64,
    ) -> Result<Option<crate::exchange::TerminalTurn>> {
        let Some(exchange) = self.retained_exchange(exchange_id) else {
            return Ok(None);
        };
        exchange.prepare_terminal_turn(address, completed, now_ms)
    }

    pub(crate) fn update_terminal_turn(
        &mut self,
        exchange_id: &str,
        terminal: &crate::exchange::TerminalTurn,
        live_root_status: Option<(&crate::session::state_machine::SessionPhase, bool)>,
    ) -> Result<Option<TimelinePatch>> {
        let Some(owner) = self.exchange_owner.get(exchange_id) else {
            if let Some(exchange) = self
                .latest_completed
                .as_mut()
                .filter(|exchange| exchange.id == exchange_id)
                && exchange.can_apply_terminal_turn(terminal)
            {
                exchange.apply_terminal_turn(terminal);
            }
            return Ok(None);
        };
        let index = owner.entry;
        let root = matches!(&self.entry_list[index], TimelineEntry::Exchange { exchange, .. } if exchange.id == exchange_id);
        let status_index = if let Some((_, thoughts)) = live_root_status {
            let Some(status_index) = self.live_status_index(thoughts).filter(|_| root) else {
                return Ok(None);
            };
            Some(status_index)
        } else {
            self.entry_index
                .get(&format!("{}:status", self.session_id))
                .copied()
        };
        let Some(exchange) = owner.exchange_mut(&mut self.entry_list[index], exchange_id) else {
            return Ok(None);
        };
        if !exchange.can_apply_terminal_turn(terminal) {
            return Ok(None);
        }
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        let heading_usage = |exchange: &crate::exchange::Exchange| {
            (
                exchange.usage(),
                exchange.metrics.reported_output_tokens,
                exchange.metrics.reported_response_ms,
                exchange.metrics.timing_complete,
            )
        };
        let had_final_assistant = exchange.has_final_assistant();
        let previous_activity = exchange.activity();
        let previous_usage = heading_usage(exchange);
        exchange.apply_terminal_turn(terminal);
        let response_changed = exchange.has_final_assistant() != had_final_assistant;
        let requires_layout = terminal.turn.changes_message_layout()
            || !terminal.compactions.is_empty()
            || previous_activity != exchange.activity()
            || matches!(
                terminal.turn.completed.result().outcome(),
                crate::turn::TurnOutcome::Completed { stop_reason }
                    if stop_reason != forge_provider_api::turn::TurnCompletionReason::Normal
            );
        let heading_changed = previous_usage != heading_usage(exchange)
            || exchange.has_follow_up()
            || !terminal.tool_blockers.is_empty()
            || !terminal.tool_finishes.is_empty();
        if response_changed {
            self.refresh_response_membership(exchange_id);
        }

        let base_revision = self.revision;
        let mut operation = if requires_layout {
            let mut entry = self.entry_change(index);
            entry.changed_exchange = Some(exchange_id.to_owned());
            vec![TimelineOperation::Replace { index, entry }]
        } else if heading_changed {
            let entry = self.entry_change(index);
            let mut operation = vec![TimelineOperation::ExchangeUsage {
                index,
                entry,
                exchange_id: exchange_id.to_owned(),
            }];
            operation.extend(terminal.tool_finishes.iter().map(|finish| {
                TimelineOperation::ToolLifecycle {
                    index,
                    entry: (&self.entry_list[index]).into(),
                    exchange_id: exchange_id.to_owned(),
                    call: finish.call.clone(),
                }
            }));
            operation
        } else {
            self.value_list[index] = Value::Null;
            Vec::new()
        };
        if let Some(status_index) = status_index {
            if let Some((status, _)) = live_root_status {
                self.update_live_status(status_index, status, &mut operation);
            } else if !root && self.refresh_terminal_child_status(index, status_index, exchange_id)
            {
                self.publish_entry_change(status_index, &mut operation);
            }
        }
        if !operation.is_empty() {
            self.revision += 1;
        }
        Ok(Some(TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation,
        }))
    }

    fn refresh_terminal_child_status(
        &mut self,
        index: usize,
        status_index: usize,
        exchange_id: &str,
    ) -> bool {
        let Ok(
            [
                entry,
                TimelineEntry::Status {
                    agents,
                    status_thoughts,
                    ..
                },
            ],
        ) = self.entry_list.get_disjoint_mut([index, status_index])
        else {
            return false;
        };
        let Some(exchange) = self.exchange_owner[exchange_id].exchange(entry, exchange_id) else {
            return false;
        };
        let Some(agent) = agents
            .iter_mut()
            .find(|agent| agent.exchange_id == exchange_id)
        else {
            return false;
        };
        let tools_changed = agent.refresh_tools(exchange);
        let summary = if *status_thoughts {
            exchange.latest_reasoning_summary()
        } else {
            None
        };
        if agent.reasoning_summary.as_deref() == summary {
            return tools_changed;
        }
        agent.reasoning_summary = summary.map(str::to_owned);
        true
    }

    /// Prepare usage from the indexed original turn without changing the retained ledger.
    pub(crate) fn prepare_retained_usage(
        &self,
        address: &crate::provider::TurnAddress,
        report: &forge_provider_api::TurnUsageReport,
    ) -> Option<crate::exchange::RetainedUsage> {
        let exchange = self.retained_exchange(address.scope.exchange_id.as_str())?;
        let turn = exchange.turn_by_address(address)?;
        if turn.state() == crate::turn::TurnState::Running {
            return None;
        }
        prepare_usage_candidate(exchange, turn, report)
    }

    /// Prepare one accounting change from the binding-qualified child's retained ledger.
    pub(crate) fn prepare_observed_usage(
        &self,
        key: &crate::agent::ObservedAgentKey,
        address: &crate::provider::TurnAddress,
        report: &forge_provider_api::TurnUsageReport,
    ) -> Option<crate::exchange::RetainedUsage> {
        let exchange_id = key.exchange_id(&address.turn_id);
        let owner = self.exchange_owner.get(&exchange_id)?;
        if !matches!(owner.slot, ExchangeSlot::Observed(_)) {
            return None;
        }
        let exchange = owner.exchange(self.entry_list.get(owner.entry)?, &exchange_id)?;
        if exchange.turn.len() != 1 {
            return None;
        }
        let turn = exchange.turn_by_address(address)?;
        prepare_usage_candidate(exchange, turn, report)
    }

    pub(crate) fn update_exchange_usage(
        &mut self,
        exchange_id: &str,
        turn_count: usize,
        elapsed_ms: u64,
        mutation: crate::exchange::UsageMutation,
    ) -> Result<Option<TimelinePatch>> {
        let Some(owner) = self.exchange_owner.get(exchange_id) else {
            if let Some(exchange) = self
                .latest_completed
                .as_mut()
                .filter(|exchange| exchange.id == exchange_id)
                && exchange.turn.len() == turn_count
            {
                exchange.project_usage(mutation, elapsed_ms);
            }
            return Ok(None);
        };
        let index = owner.entry;
        let Some(exchange) = owner.exchange_mut(&mut self.entry_list[index], exchange_id) else {
            return Ok(None);
        };
        if exchange.id != exchange_id || exchange.turn.len() != turn_count {
            return Ok(None);
        }
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        let heading = |exchange: &crate::exchange::Exchange| {
            (
                exchange.usage(),
                exchange.metrics.reported_output_tokens,
                exchange.metrics.reported_response_ms,
            )
        };
        let previous = heading(exchange);
        if !exchange.project_usage(mutation, elapsed_ms) {
            return Ok(None);
        }
        let changed = previous != heading(exchange) || exchange.has_follow_up();
        let base_revision = self.revision;
        let operation = if changed {
            let entry = self.entry_change(index);
            self.revision += 1;
            vec![TimelineOperation::ExchangeUsage {
                index,
                entry,
                exchange_id: exchange_id.to_owned(),
            }]
        } else {
            self.value_list[index] = Value::Null;
            Vec::new()
        };
        Ok(Some(TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation,
        }))
    }

    /// Append a newly admitted turn to the retained root exchange.
    pub(crate) fn start_exchange_turn(
        &mut self,
        source: &crate::exchange::Exchange,
        status: &crate::session::state_machine::SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelinePatch>> {
        let Some(index) = self.exchange_owner.get(&source.id).map(|owner| owner.entry) else {
            return Ok(None);
        };
        let Some(status_index) = self.live_status_index(status_thoughts) else {
            return Ok(None);
        };
        let TimelineEntry::Exchange { exchange, .. } = &mut self.entry_list[index] else {
            return Ok(None);
        };
        let Some((started, preceding)) = source.turn.split_last() else {
            return Ok(None);
        };
        if exchange.id != source.id
            || exchange.session_id != source.session_id
            || exchange.agent_id != source.agent_id
            || exchange.state() != source.state()
            || exchange.clock != source.clock
            || exchange.collection != source.collection
            || exchange.source_node_count() != source.source_node_count()
            || exchange.turn.len() != preceding.len()
            || exchange
                .turn
                .last()
                .map(|turn| (turn.provider(), turn.state()))
                != preceding.last().map(|turn| (turn.provider(), turn.state()))
        {
            return Ok(None);
        }
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        exchange.start_turn(started.provider().clone(), started.started_at_ms())?;
        exchange
            .turn
            .last_mut()
            .expect("projected turn start")
            .record_access_label(started.access_label());
        let base_revision = self.revision;
        let mut operation = Vec::new();
        self.publish_entry_change(index, &mut operation);
        self.update_live_status(status_index, status, &mut operation);
        self.revision += 1;
        Ok(Some(TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation,
        }))
    }

    fn live_status_index(&self, status_thoughts: bool) -> Option<usize> {
        let &index = self
            .entry_index
            .get(&format!("{}:status", self.session_id))?;
        matches!(&self.entry_list[index], TimelineEntry::Status { status_thoughts: shown, .. } if *shown == status_thoughts)
            .then_some(index)
    }

    /// Publish a status computed by a caller that left the retained root exchange unchanged.
    pub(crate) fn publish_root_status(
        &mut self,
        source: &crate::exchange::Exchange,
        status: &crate::session::state_machine::SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelinePatch>> {
        let Some(status_index) = self.live_status_index(status_thoughts) else {
            return Ok(None);
        };
        let Some(location) = self.exchange_owner.get(&source.id) else {
            return Ok(None);
        };
        let TimelineEntry::Exchange { exchange, .. } = &self.entry_list[location.entry] else {
            return Ok(None);
        };
        let source_count = source.source_node_count();
        if exchange.id != source.id
            || exchange.session_id != source.session_id
            || exchange.agent_id != source.agent_id
            || exchange.state() != source.state()
            || exchange.clock != source.clock
            || exchange.source_node_count() != source_count
            || source_count.checked_sub(1).is_some_and(|tail| {
                exchange
                    .source_node(tail)
                    .map(crate::exchange::ExchangeNode::id)
                    != source
                        .source_node(tail)
                        .map(crate::exchange::ExchangeNode::id)
            })
            || exchange.turn.len() != source.turn.len()
            || exchange
                .turn
                .last()
                .map(|turn| (turn.provider(), turn.state()))
                != source
                    .turn
                    .last()
                    .map(|turn| (turn.provider(), turn.state()))
        {
            return Ok(None);
        }
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );

        let base_revision = self.revision;
        let mut operation = Vec::new();
        self.update_live_status(status_index, status, &mut operation);
        if !operation.is_empty() {
            self.revision += 1;
        }
        Ok(Some(TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation,
        }))
    }

    /// Apply an attempt's retry status while retaining the exchange's transcript rows.
    pub(crate) fn update_provider_retry(
        &mut self,
        source: &crate::exchange::Exchange,
        address: &crate::provider::TurnAddress,
        previous: Option<&crate::provider::retry::ProviderRetry>,
        status: Option<(&crate::session::state_machine::SessionPhase, bool)>,
    ) -> Result<Option<TimelinePatch>> {
        let status_index = if let Some((_, status_thoughts)) = status {
            let Some(index) = self.live_status_index(status_thoughts) else {
                return Ok(None);
            };
            Some(index)
        } else {
            None
        };
        let Some(owner) = self.exchange_owner.get(&source.id) else {
            return Ok(None);
        };
        let index = owner.entry;
        let Some(retained) = owner.exchange_mut(&mut self.entry_list[index], &source.id) else {
            return Ok(None);
        };
        if retained.session_id != source.session_id
            || retained.agent_id != source.agent_id
            || retained.state() != source.state()
            || retained.provider_retry.as_ref() != previous
            || !retained.has_turn(address)
        {
            return Ok(None);
        }
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        retained.provider_retry.clone_from(&source.provider_retry);
        retained
            .metrics
            .observe_elapsed(source.metrics.observed_elapsed_ms);
        self.value_list[index] = Value::Null;
        let base_revision = self.revision;
        let mut operation = Vec::new();
        if let Some(((status, _), index)) = status.zip(status_index) {
            self.update_live_status(index, status, &mut operation);
        }
        if !operation.is_empty() {
            self.revision += 1;
        }
        Ok(Some(TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation,
        }))
    }

    /// Update a retained root after the broker commits its nonstructural resume.
    pub(crate) fn resume_root_exchange(
        &mut self,
        source: &crate::exchange::Exchange,
        previous: &ExchangeResumePredecessor<'_>,
        status: &crate::session::state_machine::SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelinePatch>> {
        use crate::exchange::{ExchangeNode, ExchangeState};

        let Some(owner) = self.exchange_owner.get(&source.id) else {
            return Ok(None);
        };
        let Some(status_index) = self.live_status_index(status_thoughts) else {
            return Ok(None);
        };
        let index = owner.entry;
        let TimelineEntry::Exchange { exchange, .. } = &mut self.entry_list[index] else {
            return Ok(None);
        };
        let count = source.source_node_count();
        if exchange.id != source.id
            || exchange.session_id != source.session_id
            || exchange.agent_id != source.agent_id
            || source.state() != ExchangeState::Running
            || exchange.state() != ExchangeState::Running
            || exchange.clock != previous.clock
            || exchange.collection != previous.collection
            || exchange.awaiting_input() != previous.awaiting_input
            || exchange.metrics.user_wait_resume != previous.user_wait_resume
            || exchange.approval_mode != previous.approval
            || exchange.input_message_id != previous.input_id
            || source.input_message_id != previous.input_id
            || exchange.cancellation_requested != source.cancellation_requested
            || exchange.elicitation().is_some()
            || source.elicitation().is_some()
            || exchange.metrics.awaiting_user()
            || source.metrics.awaiting_user()
            || exchange.source_node_count() != count
            || count.checked_sub(1).is_some_and(|tail| {
                exchange.source_node(tail).map(ExchangeNode::id)
                    != source.source_node(tail).map(ExchangeNode::id)
            })
            || exchange.turn.len() != source.turn.len()
            || exchange
                .turn
                .last()
                .map(|turn| (turn.provider(), turn.state()))
                != source
                    .turn
                    .last()
                    .map(|turn| (turn.provider(), turn.state()))
            || previous.steering.iter().any(|(id, prior)| {
                exchange
                    .input_node(id)
                    .is_none_or(|prompt| prompt.restarted_submission.as_ref() != prior.as_ref())
                    || source.input_node(id).is_none_or(|prompt| {
                        prompt.restarted_submission.as_ref() != Some(previous.submission)
                    })
            })
        {
            return Ok(None);
        }
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );

        let visible_changed = exchange.clock != source.clock
            || exchange.collection != source.collection
            || exchange.awaiting_input() != source.awaiting_input();
        let changed = visible_changed
            || exchange.approval_mode != source.approval_mode
            || previous
                .steering
                .iter()
                .any(|(_, prior)| prior.as_ref() != Some(previous.submission));

        // Install the receipt bindings only after checking every prior owner.
        for (id, _) in &previous.steering {
            exchange.bind_restarted_steering(id, previous.submission.clone())?;
        }
        exchange.clock = source.clock;
        exchange.collection = source.collection;
        exchange.metrics.user_wait_resume = source.metrics.user_wait_resume;
        exchange.approval_mode = source.approval_mode;
        exchange.set_awaiting_input(source.awaiting_input());
        let base_revision = self.revision;
        let mut operation = Vec::new();
        if visible_changed {
            let mut entry = self.entry_change(index);
            entry.changed_exchange = Some(source.id.clone());
            operation.push(TimelineOperation::Replace { index, entry });
        } else if changed {
            self.value_list[index] = Value::Null;
        }
        self.update_live_status(status_index, status, &mut operation);
        if !operation.is_empty() {
            self.revision += 1;
        }
        Ok(Some(TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation,
        }))
    }

    /// Install one committed approval on the retained root or child that owns it.
    pub(crate) fn update_approval_observation(
        &mut self,
        source: &crate::exchange::Exchange,
        event: &crate::provider::PermissionApprovalEvent,
        previous: &crate::exchange::ApprovalObservationEdit,
        live_root_status: Option<(&crate::session::state_machine::SessionPhase, bool)>,
    ) -> Result<Option<TimelinePatch>> {
        use crate::provider::{ApprovalScope, PermissionApprovalEvent, PermissionDecision};

        let Some(owner) = self.exchange_owner.get(&source.id) else {
            return Ok(None);
        };
        let index = owner.entry;
        let root = matches!(&self.entry_list[index],
            TimelineEntry::Exchange { exchange, .. } if exchange.id == source.id);
        let (status_index, child_position) = if let Some((_, status_thoughts)) = live_root_status {
            let Some(status_index) = self.live_status_index(status_thoughts).filter(|_| root)
            else {
                return Ok(None);
            };
            (status_index, None)
        } else {
            let Some(&status_index) = self
                .entry_index
                .get(&format!("{}:status", self.session_id))
                .filter(|_| !root)
            else {
                return Ok(None);
            };
            let TimelineEntry::Status { agents, .. } = &self.entry_list[status_index] else {
                return Ok(None);
            };
            let Some(position) = agents
                .iter()
                .position(|agent| agent.exchange_id == source.id)
            else {
                return Ok(None);
            };
            if agents[position].clock != previous.clock {
                return Ok(None);
            }
            (status_index, Some(position))
        };
        let Some(exchange) = owner.exchange_mut(&mut self.entry_list[index], &source.id) else {
            return Ok(None);
        };
        let count = source.source_node_count();
        if exchange.id != source.id
            || exchange.session_id != source.session_id
            || exchange.agent_id != source.agent_id
            || exchange.state() != source.state()
            || exchange.collection != source.collection
            || exchange.source_node_count() != count
            || count.checked_sub(1).is_some_and(|tail| {
                exchange
                    .source_node(tail)
                    .map(crate::exchange::ExchangeNode::id)
                    != source
                        .source_node(tail)
                        .map(crate::exchange::ExchangeNode::id)
            })
            || exchange.turn.len() != source.turn.len()
            || exchange
                .turn
                .last()
                .map(|turn| (turn.provider(), turn.state()))
                != source
                    .turn
                    .last()
                    .map(|turn| (turn.provider(), turn.state()))
        {
            return Ok(None);
        }
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        let activity_changed = exchange.clock != source.clock
            || exchange.metrics.awaiting_approval() != source.metrics.awaiting_approval();
        if !exchange.project_approval_observation(source, event, previous) {
            return Ok(None);
        }
        let tool_changed = match event {
            PermissionApprovalEvent::Requested(_) => false,
            PermissionApprovalEvent::Resolved(resolution) => {
                matches!(resolution.scope, ApprovalScope::Item { .. })
                    && resolution
                        .targets
                        .iter()
                        .any(|target| !matches!(target.decision, PermissionDecision::Allow { .. }))
            }
            PermissionApprovalEvent::Cancelled(cancellation) => {
                matches!(cancellation.scope, ApprovalScope::Item { .. })
            }
        };
        self.value_list[index] = Value::Null;
        let mut operation = Vec::new();
        if tool_changed
            || (activity_changed && (!root || source.execution_started_at_ms().is_some()))
        {
            let mut entry = self.entry_change(index);
            entry.changed_exchange = Some(source.id.clone());
            operation.push(TimelineOperation::Replace { index, entry });
        } else if activity_changed {
            operation.push(TimelineOperation::ClockPaused {
                index,
                entry: self.entry_change(index),
            });
        }
        if let Some((status, _)) = live_root_status {
            self.update_live_status(status_index, status, &mut operation);
        } else if let Some(position) = child_position
            && let TimelineEntry::Status { agents, .. } = &mut self.entry_list[status_index]
            && agents[position].clock != source.clock
        {
            agents[position].clock = source.clock;
            self.publish_entry_change(status_index, &mut operation);
        }
        let base_revision = self.revision;
        if !operation.is_empty() {
            self.revision += 1;
        }
        Ok(Some(TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation,
        }))
    }

    /// Apply the parent wait's committed occupancy to its retained root exchange.
    pub(crate) fn update_agent_wait(
        &mut self,
        source: &crate::exchange::Exchange,
        previous: crate::exchange::WaitBlockerState,
        status: &crate::session::state_machine::SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelinePatch>> {
        let Some(status_index) = self.live_status_index(status_thoughts) else {
            return Ok(None);
        };
        let Some(owner) = self.exchange_owner.get(&source.id) else {
            return Ok(None);
        };
        let index = owner.entry;
        let TimelineEntry::Exchange { exchange, .. } = &mut self.entry_list[index] else {
            return Ok(None);
        };
        let count = source.source_node_count();
        if exchange.id != source.id
            || exchange.session_id != source.session_id
            || exchange.agent_id != source.agent_id
            || exchange.state() != source.state()
            || exchange.clock != source.clock
            || exchange.collection != source.collection
            || exchange.source_node_count() != count
            || count.checked_sub(1).is_some_and(|tail| {
                exchange
                    .source_node(tail)
                    .map(crate::exchange::ExchangeNode::id)
                    != source
                        .source_node(tail)
                        .map(crate::exchange::ExchangeNode::id)
            })
            || exchange.turn.len() != source.turn.len()
            || exchange
                .turn
                .last()
                .map(|turn| (turn.provider(), turn.state()))
                != source
                    .turn
                    .last()
                    .map(|turn| (turn.provider(), turn.state()))
        {
            return Ok(None);
        }
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        if !exchange.metrics.project_wait_blocker(
            "agent_wait",
            previous,
            source.metrics.agent_wait_state(),
        ) {
            return Ok(None);
        }
        self.value_list[index] = Value::Null;
        let mut operation = vec![TimelineOperation::AgentWait {
            index,
            entry: self.entry_change(index),
        }];
        self.update_live_status(status_index, status, &mut operation);
        let base_revision = self.revision;
        self.revision += 1;
        Ok(Some(TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation,
        }))
    }

    /// Apply a foreground question wait and its projected rows to the retained root exchange.
    pub(crate) fn update_question_waits(
        &mut self,
        source: &crate::exchange::Exchange,
        status: &crate::session::state_machine::SessionPhase,
        status_thoughts: bool,
        questions: Option<crate::question::QuestionRows>,
    ) -> Result<Option<TimelinePatch>> {
        let Some(owner) = self.exchange_owner.get(&source.id) else {
            return Ok(None);
        };
        let Some(status_index) = self.live_status_index(status_thoughts) else {
            return Ok(None);
        };
        let index = owner.entry;
        let TimelineEntry::Exchange { exchange, .. } = &mut self.entry_list[index] else {
            return Ok(None);
        };
        if exchange.id != source.id
            || exchange.session_id != source.session_id
            || exchange.agent_id != source.agent_id
            || exchange.state() != source.state()
            || exchange.source_node_count() != source.source_node_count()
            || exchange.turn.len() != source.turn.len()
            || exchange
                .turn
                .last()
                .map(|turn| (turn.provider(), turn.state()))
                != source
                    .turn
                    .last()
                    .map(|turn| (turn.provider(), turn.state()))
        {
            return Ok(None);
        }
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );

        let base_revision = self.revision;
        let mut operation = Vec::new();
        let clock_changed = exchange.clock != source.clock;
        exchange.clock = source.clock;
        let wait_changed = exchange.metrics.project_question_waits(&source.metrics);
        let rows_changed = questions.is_some_and(|rows| rows.apply(exchange));
        if rows_changed
            || ((clock_changed || wait_changed) && source.execution_started_at_ms().is_some())
        {
            self.publish_entry_change(index, &mut operation);
        } else if clock_changed || wait_changed {
            operation.push(TimelineOperation::ClockPaused {
                index,
                entry: self.entry_change(index),
            });
        }
        self.update_live_status(status_index, status, &mut operation);
        if !operation.is_empty() {
            self.revision += 1;
        }
        Ok(Some(TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation,
        }))
    }

    /// Apply one committed compaction row and its status phase to the retained timeline.
    pub(crate) fn update_exchange_compaction(
        &mut self,
        source: &crate::exchange::Exchange,
        position: usize,
        status: &crate::session::state_machine::SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelinePatch>> {
        let Some(owner) = self.exchange_owner.get(&source.id) else {
            return Ok(None);
        };
        let Some(status_index) = self.live_status_index(status_thoughts) else {
            return Ok(None);
        };
        let index = owner.entry;
        let Some(exchange) = owner.exchange_mut(&mut self.entry_list[index], &source.id) else {
            return Ok(None);
        };
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        let Some(changed) = exchange.project_compaction(source, position)? else {
            return Ok(None);
        };
        let mut operation = Vec::new();
        if changed {
            self.publish_entry_change(index, &mut operation);
        }
        self.update_live_status(status_index, status, &mut operation);
        let base_revision = self.revision;
        if !operation.is_empty() {
            self.revision += 1;
        }
        Ok(Some(TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation,
        }))
    }

    /// Publish one durable compaction row under the retained session status owner.
    pub(crate) fn update_retained_exchange_compaction(
        &mut self,
        status_root: (&str, crate::exchange::ExchangeState),
        edit: &crate::storage::RetainedCompaction,
        settled_phase: Option<crate::session::state_machine::SessionPhase>,
        status_thoughts: bool,
    ) -> Result<Option<TimelinePatch>> {
        use crate::session::state_machine::SessionPhase;

        let (status_root_id, status_root_state) = status_root;
        let Some(root) = self.exchange_owner.get(status_root_id) else {
            return Ok(None);
        };
        if !matches!(root.slot, ExchangeSlot::Root)
            || !root.route.is_empty()
            || !root
                .exchange(&self.entry_list[root.entry], status_root_id)
                .is_some_and(|exchange| {
                    exchange.session_id == self.session_id && exchange.state() == status_root_state
                })
        {
            return Ok(None);
        }
        let Some(status_index) = self.live_status_index(status_thoughts) else {
            return Ok(None);
        };
        let exchange_id = &edit.exchange_id;
        let Some(owner) = self.exchange_owner.get(exchange_id) else {
            return Ok(None);
        };
        let index = owner.entry;
        let Some(exchange) = owner.exchange_mut(&mut self.entry_list[index], exchange_id) else {
            return Ok(None);
        };
        if exchange.session_id != self.session_id
            || !exchange.is_finished()
            || !exchange.retained_compaction_predecessor_matches(&edit.node, &edit.predecessor)
        {
            return Ok(None);
        }
        let phase = if exchange_id == status_root_id {
            let Some(settled_phase) = settled_phase.filter(|_| exchange.collection.is_none())
            else {
                return Ok(None);
            };
            Some(
                exchange
                    .retained_compaction_start_after(&edit.node, &edit.predecessor)
                    .map_or(settled_phase, |started_at_ms| SessionPhase::Compacting {
                        started_at_ms,
                        turn_waiting: false,
                    }),
            )
        } else {
            None
        };
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        let Some((_, changed)) =
            exchange.project_retained_compaction_edit(&edit.node, &edit.predecessor)?
        else {
            return Ok(None);
        };
        let base_revision = self.revision;
        let mut operation = Vec::new();
        if changed {
            let mut entry = self.entry_change(index);
            entry.changed_exchange = Some(exchange_id.clone());
            operation.push(TimelineOperation::Replace { index, entry });
        }
        if let Some(phase) = phase {
            self.update_live_status(status_index, &phase, &mut operation);
        }
        if !operation.is_empty() {
            self.revision += 1;
        }
        Ok(Some(TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation,
        }))
    }

    /// Apply the stopped clock after the foreground owner has published its native events.
    pub(crate) fn pause_exchange_clock(
        &mut self,
        source: &crate::exchange::Exchange,
        previous: crate::exchange::ExchangeClock,
        status: &crate::session::state_machine::SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelinePatch>> {
        let Some(index) = self.exchange_owner.get(&source.id).map(|owner| owner.entry) else {
            return Ok(None);
        };
        let Some(status_index) = self.live_status_index(status_thoughts) else {
            return Ok(None);
        };
        let TimelineEntry::Exchange { exchange, .. } = &mut self.entry_list[index] else {
            return Ok(None);
        };
        if exchange.id != source.id
            || exchange.session_id != source.session_id
            || exchange.agent_id != source.agent_id
            || exchange.state() != source.state()
            || exchange.source_node_count() != source.source_node_count()
            || exchange.turn.len() != source.turn.len()
            || exchange
                .turn
                .last()
                .map(|turn| (turn.provider(), turn.state()))
                != source
                    .turn
                    .last()
                    .map(|turn| (turn.provider(), turn.state()))
            || (exchange.clock != previous && exchange.clock != source.clock)
            || source.execution_started_at_ms().is_some()
        {
            return Ok(None);
        }
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        let base_revision = self.revision;
        let mut operation = Vec::new();
        if exchange.clock != source.clock
            || exchange.metrics.user_wait_resume != source.metrics.user_wait_resume
            || exchange.collection != source.collection
            || exchange.cancellation_requested != source.cancellation_requested
        {
            exchange.clock = source.clock;
            exchange.metrics.user_wait_resume = source.metrics.user_wait_resume;
            exchange.collection = source.collection;
            exchange.cancellation_requested = source.cancellation_requested;
            operation.push(TimelineOperation::ClockPaused {
                index,
                entry: self.entry_change(index),
            });
        }
        self.update_live_status(status_index, status, &mut operation);
        if !operation.is_empty() {
            self.revision += 1;
        }
        Ok(Some(TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation,
        }))
    }

    fn update_live_status(
        &mut self,
        index: usize,
        status: &crate::session::state_machine::SessionPhase,
        operation: &mut Vec<TimelineOperation>,
    ) {
        let TimelineEntry::Status {
            status: visible, ..
        } = &mut self.entry_list[index]
        else {
            unreachable!("validated status entry");
        };
        if visible != status {
            visible.clone_from(status);
            self.publish_entry_change(index, operation);
        }
    }

    /// Apply committed tool lifecycle evidence to its projected exchange.
    pub(crate) fn update_tool_lifecycle(
        &mut self,
        source: &crate::exchange::Exchange,
        update: &crate::exchange::ToolLifecycleUpdate,
    ) -> Result<Option<TimelinePatch>> {
        let Some(owner) = self.exchange_owner.get(&source.id) else {
            return Ok(None);
        };
        let index = owner.entry;
        let root = matches!(&self.entry_list[index], TimelineEntry::Exchange { exchange, .. } if exchange.id == source.id);
        let Some(exchange) = owner.exchange_mut(&mut self.entry_list[index], &source.id) else {
            return Ok(None);
        };
        if exchange.id != source.id {
            return Ok(None);
        }
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        if !exchange.project_tool_lifecycle(source, update)? {
            return Ok(None);
        }
        let base_revision = self.revision;
        let mut operation = Vec::new();
        if matches!(update.lifecycle, crate::turn::ToolLifecycle::Backgrounded) {
            // Background eligibility affects later settlement without moving or styling this row.
            self.value_list[index] = Value::Null;
        } else {
            operation.push(TimelineOperation::ToolLifecycle {
                index,
                entry: self.entry_change(index),
                exchange_id: source.id.clone(),
                call: update.call.clone(),
            });
            self.refresh_tool_status(source, root, &mut operation);
            self.revision += 1;
        }
        Ok(Some(TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation,
        }))
    }

    fn refresh_tool_status(
        &mut self,
        source: &crate::exchange::Exchange,
        root: bool,
        operation: &mut Vec<TimelineOperation>,
    ) {
        let Some(index) = self
            .entry_index
            .get(&format!("{}:status", self.session_id))
            .copied()
        else {
            return;
        };
        let changed = match &mut self.entry_list[index] {
            TimelineEntry::Status {
                status: crate::session::state_machine::SessionPhase::Working { running_tool, .. },
                ..
            } if root => {
                let label = source.running_tool_label();
                let changed = *running_tool != label;
                *running_tool = label;
                changed
            }
            TimelineEntry::Status { agents, .. } if !root => agents
                .iter_mut()
                .find(|agent| agent.exchange_id == source.id)
                .is_some_and(|agent| agent.refresh_tools(source)),
            _ => false,
        };
        if changed {
            self.publish_entry_change(index, operation);
        }
    }

    /// Project a historical tool without updating the foreground exchange's status.
    /// Publish metadata for one existing tool while retaining the exchange and its source rows.
    pub(crate) fn update_tool_metadata(
        &mut self,
        source: &crate::exchange::Exchange,
        update: &crate::exchange::ToolMetadataUpdate,
        checklist: bool,
    ) -> Result<Option<TimelinePatch>> {
        let Some(owner) = self.exchange_owner.get(&source.id) else {
            return Ok(None);
        };
        let index = owner.entry;
        let root = matches!(&self.entry_list[index], TimelineEntry::Exchange { exchange, .. } if exchange.id == source.id);
        let Some(exchange) = owner.exchange_mut(&mut self.entry_list[index], &source.id) else {
            return Ok(None);
        };
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        let attribution = if checklist {
            Self::certify_checklist_attribution(exchange, source, &update.call)?
        } else {
            None
        };
        if checklist && attribution.is_none() {
            return Ok(None);
        }
        if !exchange.project_tool_metadata(source, update) {
            return Ok(None);
        }
        if let Some(attribution) = attribution {
            Self::apply_checklist_attribution(exchange, source, &update.call, attribution);
        }
        let base_revision = self.revision;
        let mut operation = Vec::new();
        let file_change = source
            .tool_history_record(&update.call)
            .is_some_and(|(_, tool, _)| tool.kind == "file_change");
        let unrelated_diff =
            !file_change && matches!(update.change, crate::turn::ToolMetadataChange::Changes(_));
        if unrelated_diff {
            let mut entry = self.entry_change(index);
            entry.changed_exchange = Some(source.id.clone());
            operation.push(TimelineOperation::Replace { index, entry });
        } else if update.change.is_input_only() {
            self.value_list[index] = Value::Null;
        } else {
            operation.push(TimelineOperation::ToolLifecycle {
                index,
                entry: self.entry_change(index),
                exchange_id: source.id.clone(),
                call: update.call.clone(),
            });
        }
        if !operation.is_empty() {
            self.refresh_tool_status(source, root, &mut operation);
            self.revision += 1;
        }
        Ok(Some(TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation,
        }))
    }

    pub(crate) fn update_background_tool(
        &mut self,
        exchange_id: &str,
        record: crate::exchange::CommittedBackgroundTool,
    ) -> Result<Option<TimelinePatch>> {
        let Some(owner) = self.exchange_owner.get(exchange_id) else {
            return Ok(None);
        };
        let index = owner.entry;
        let Some(exchange) = owner.exchange_mut(&mut self.entry_list[index], exchange_id) else {
            return Ok(None);
        };
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        let call = record.call.clone();
        if !exchange.project_background_tool(record)? {
            return Ok(None);
        }
        let base_revision = self.revision;
        let entry = self.entry_change(index);
        self.revision += 1;
        Ok(Some(TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation: vec![TimelineOperation::ToolLifecycle {
                index,
                entry,
                exchange_id: exchange_id.to_owned(),
                call,
            }],
        }))
    }

    /// Publish committed replacement bytes to their historical tool owner.
    pub(crate) fn replace_background_tool_output(
        &mut self,
        exchange_id: &str,
        call: crate::turn::ToolAddress,
        output: crate::turn::ToolOutputText,
    ) -> Result<Option<TimelinePatch>> {
        self.replace_owned_tool_output(exchange_id, call, output, None)
    }

    /// Replace one live tool's committed output at the prefix accepted by its exchange.
    pub(crate) fn replace_live_tool_output(
        &mut self,
        source: &crate::exchange::Exchange,
        replacement: &crate::exchange::ToolOutputReplacement,
    ) -> Result<Option<TimelinePatch>> {
        let Some((_, tool, _)) = source.tool_history_record(&replacement.call) else {
            return Ok(None);
        };
        if tool.kind == "file_change" {
            return Ok(None);
        }
        self.replace_owned_tool_output(
            &source.id,
            replacement.call.clone(),
            tool.output.clone(),
            Some((replacement, source.metrics.observed_elapsed_ms)),
        )
    }

    /// Replace one live tool output and retain a checklist attribution committed with it.
    pub(crate) fn replace_live_tool_output_with_checklist(
        &mut self,
        source: &crate::exchange::Exchange,
        replacement: &crate::exchange::ToolOutputReplacement,
    ) -> Result<Option<TimelinePatch>> {
        let call = replacement.call.clone();
        let Some(attribution) = self.certify_live_checklist_attribution(source, &call)? else {
            return Ok(None);
        };
        let patch = self.replace_live_tool_output(source, replacement)?;
        if patch.is_some() {
            self.apply_live_checklist_attribution(source, &call, attribution);
        }
        Ok(patch)
    }

    fn replace_owned_tool_output(
        &mut self,
        exchange_id: &str,
        call: crate::turn::ToolAddress,
        output: crate::turn::ToolOutputText,
        live: Option<(&crate::exchange::ToolOutputReplacement, u64)>,
    ) -> Result<Option<TimelinePatch>> {
        let Some(owner) = self.exchange_owner.get(exchange_id) else {
            return Ok(None);
        };
        let index = owner.entry;
        let entry_id = self.entry_list[index].id();
        let Some(exchange) = owner.exchange_mut(&mut self.entry_list[index], exchange_id) else {
            return Ok(None);
        };
        let mut changed = true;
        if let Some((replacement, _)) = live {
            let Some((_, tool, _)) = exchange.tool_history_record(&call) else {
                return Ok(None);
            };
            if exchange.output_store.is_none() {
                if tool.output.len() == output.len() && tool.output.digest() == output.digest() {
                    changed = false;
                } else if !replacement.matches_prefix(&tool.output) {
                    return Ok(None);
                }
            } else {
                changed = !replacement.matches_prefix(&output);
            }
        }
        if changed {
            ensure!(
                self.revision < forge_buffer::MAX_COUNTER,
                "timeline revision exhausted"
            );
            if !exchange.replace_projected_tool_output(&call, &output)? {
                return Ok(None);
            }
        }
        if let Some((_, elapsed)) = live {
            exchange.metrics.observe_elapsed(elapsed);
        }
        let base_revision = self.revision;
        self.value_list[index] = Value::Null;
        let operation = if changed {
            self.revision += 1;
            vec![TimelineOperation::ToolOutputReplaced {
                index,
                entry_id,
                exchange_id: exchange_id.to_owned(),
                call,
                output,
            }]
        } else {
            Vec::new()
        };
        Ok(Some(TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation,
        }))
    }

    /// Advance a native child only from the boundary named by its committed edit.
    pub(crate) fn update_observed_content(
        &mut self,
        previous: &crate::agent::ObservedAgentHead,
        head: &crate::agent::ObservedAgentHead,
        change: crate::storage::ObservedAgentContent,
    ) -> Result<Option<TimelinePatch>> {
        use crate::storage::ObservedAgentContent;

        let (history, change) = match change {
            ObservedAgentContent::Host { history, effect } => (Some(history), *effect),
            change => (None, change),
        };
        let change = match change {
            ObservedAgentContent::Thread(event) => {
                ensure!(
                    history.is_none(),
                    "observed thread receipt cannot replace host history"
                );
                return self.update_observed_thread(previous, head, event);
            }
            change => change,
        };
        let exchange_id = match &change {
            ObservedAgentContent::Boundary { exchange_id }
            | ObservedAgentContent::Message { exchange_id, .. }
            | ObservedAgentContent::MessageAdmission { exchange_id, .. }
            | ObservedAgentContent::ToolAdmission { exchange_id, .. }
            | ObservedAgentContent::ToolChange { exchange_id, .. }
            | ObservedAgentContent::ToolOutput { exchange_id, .. }
            | ObservedAgentContent::Terminal { exchange_id, .. }
            | ObservedAgentContent::Usage { exchange_id, .. }
            | ObservedAgentContent::TurnMetadata { exchange_id, .. }
            | ObservedAgentContent::Approval { exchange_id, .. }
            | ObservedAgentContent::Elapsed { exchange_id, .. }
            | ObservedAgentContent::Retry { exchange_id, .. }
            | ObservedAgentContent::FileChanges { exchange_id, .. }
            | ObservedAgentContent::ToolReplacement { exchange_id, .. } => exchange_id.clone(),
            ObservedAgentContent::UserMessage(receipt) => receipt.exchange_id.clone(),
            ObservedAgentContent::Read { edit, .. } => edit.exchange_id.clone(),
            ObservedAgentContent::Exchange(exchange) => exchange.id.clone(),
            ObservedAgentContent::Heading => {
                return self.update_observed_heading(previous, head, history);
            }
            ObservedAgentContent::Thread(_) => unreachable!("observed thread has its own owner"),
            ObservedAgentContent::Host { .. } => {
                anyhow::bail!("observed host receipts cannot contain another host receipt")
            }
        };
        let Some(owner) = self.exchange_owner.get(&exchange_id) else {
            return Ok(None);
        };
        let index = owner.entry;
        let identity = head.storage_id();
        let Some(agent) = owner.observed_agent_mut(&mut self.entry_list[index], &identity) else {
            return Ok(None);
        };
        if !agent.projected_boundary_matches(previous) {
            return Ok(None);
        }
        if let Some(history) = &history
            && !history.can_project(agent)
        {
            return Ok(None);
        }
        let patch = match change {
            ObservedAgentContent::Boundary { .. } => Some(TimelinePatch {
                session_id: self.session_id.clone(),
                base_revision: self.revision,
                revision: self.revision,
                operation: Vec::new(),
            }),
            ObservedAgentContent::Message {
                elapsed_ms,
                update,
                message,
                ..
            } => {
                if matches!(
                    &update,
                    crate::exchange::MessageUpdate::Classified(_)
                        | crate::exchange::MessageUpdate::Completed(_)
                ) {
                    let Some(predecessor) = update.durable_predecessor() else {
                        return Ok(None);
                    };
                    let (turn, item) = update.address();
                    if message.provider_id() != item
                        || self
                            .projected_message(index, &exchange_id, turn, item)
                            .is_none_or(|retained| {
                                retained.text().len() != predecessor.bytes
                                    || retained.append_sequence != predecessor.sequence
                                    || retained.state() != predecessor.state
                            })
                    {
                        return Ok(None);
                    }
                }
                self.update_owned_message(&exchange_id, elapsed_ms, &update, &message)?
            }
            ObservedAgentContent::MessageAdmission {
                elapsed_ms,
                source_predecessor,
                source_count,
                item_count,
                update,
                message,
                ..
            } => {
                let (address, item) = update.address();
                if !matches!(&update, crate::exchange::MessageUpdate::Started(_))
                    || message.provider_id() != item
                    || self
                        .projected_exchange(index, &exchange_id)
                        .is_none_or(|exchange| {
                            observed_turn_at_predecessor(
                                exchange,
                                address,
                                source_count,
                                source_predecessor.as_deref(),
                                item_count,
                            )
                            .is_none_or(|turn| turn.state() != crate::turn::TurnState::Running)
                        })
                {
                    return Ok(None);
                }
                self.update_owned_message(&exchange_id, elapsed_ms, &update, &message)?
            }
            ObservedAgentContent::UserMessage(receipt) => {
                self.update_observed_user_message(index, &receipt)?
            }
            ObservedAgentContent::ToolAdmission {
                elapsed_ms,
                source_predecessor,
                source_count,
                item_count,
                call,
                turn_id,
                commentary_anchor,
                tool,
                ..
            } => {
                let Some(exchange) = self.exchange_owner[&exchange_id]
                    .exchange_mut(&mut self.entry_list[index], &exchange_id)
                else {
                    return Ok(None);
                };
                if observed_turn_at_predecessor(
                    exchange,
                    &call.turn,
                    source_count,
                    source_predecessor.as_deref(),
                    item_count,
                )
                .is_none_or(|turn| turn.state() != crate::turn::TurnState::Running)
                {
                    return Ok(None);
                }
                ensure!(
                    self.revision < forge_buffer::MAX_COUNTER,
                    "timeline revision exhausted"
                );
                if !exchange.project_tool_admission(
                    &call,
                    &turn_id,
                    commentary_anchor.as_deref(),
                    tool,
                    elapsed_ms,
                )? {
                    return Ok(None);
                }
                let base_revision = self.revision;
                self.revision += 1;
                Some(TimelinePatch {
                    session_id: self.session_id.clone(),
                    base_revision,
                    revision: self.revision,
                    operation: vec![TimelineOperation::ToolLifecycle {
                        index,
                        entry: (&self.entry_list[index]).into(),
                        exchange_id: exchange_id.clone(),
                        call,
                    }],
                })
            }
            ObservedAgentContent::ToolOutput {
                elapsed_ms, output, ..
            } => {
                if self
                    .projected_exchange(index, &exchange_id)
                    .and_then(|exchange| exchange.tool_history_record(&output.call))
                    .is_none_or(|(_, tool, _)| tool.kind == "file_change")
                {
                    return Ok(None);
                }
                self.append_owned_tool_output(&exchange_id, output, Some(elapsed_ms))?
            }
            ObservedAgentContent::ToolChange {
                record,
                visible,
                unrelated_diff,
                ..
            } => {
                let Some(exchange) = self.exchange_owner[&exchange_id]
                    .exchange_mut(&mut self.entry_list[index], &exchange_id)
                else {
                    return Ok(None);
                };
                if visible {
                    ensure!(
                        self.revision < forge_buffer::MAX_COUNTER,
                        "timeline revision exhausted"
                    );
                }
                let call = record.call.clone();
                if !exchange.project_committed_observed_tool(*record)? {
                    return Ok(None);
                }

                let base_revision = self.revision;
                let mut operation = Vec::new();
                if visible {
                    let mut entry = EntryPublication::from(&self.entry_list[index]);
                    if unrelated_diff {
                        entry.changed_exchange = Some(exchange_id.clone());
                        operation.push(TimelineOperation::Replace { index, entry });
                    } else {
                        operation.push(TimelineOperation::ToolLifecycle {
                            index,
                            entry,
                            exchange_id: exchange_id.clone(),
                            call,
                        });
                    }
                    self.revision += 1;
                }
                Some(TimelinePatch {
                    session_id: self.session_id.clone(),
                    base_revision,
                    revision: self.revision,
                    operation,
                })
            }
            ObservedAgentContent::ToolReplacement {
                elapsed_ms,
                call,
                previous_bytes,
                previous_digest,
                output,
                ..
            } => {
                if self
                    .projected_exchange(index, &exchange_id)
                    .and_then(|exchange| exchange.tool_history_record(&call))
                    .is_none_or(|(_, tool, _)| tool.kind == "file_change")
                {
                    return Ok(None);
                }
                let replacement = crate::exchange::ToolOutputReplacement {
                    call: call.clone(),
                    preceding_bytes: previous_bytes,
                    preceding_digest: previous_digest,
                };
                self.replace_owned_tool_output(
                    &exchange_id,
                    call,
                    output,
                    Some((&replacement, elapsed_ms)),
                )?
            }
            ObservedAgentContent::Terminal {
                terminal,
                item_count,
                prior_elapsed_ms,
                ..
            } => {
                use crate::exchange::ExchangeOutcome;

                let Some(exchange) = self.exchange_owner[&exchange_id]
                    .exchange_mut(&mut self.entry_list[index], &exchange_id)
                else {
                    return Ok(None);
                };
                let result = terminal.turn.completed.result();
                let outcome = ExchangeOutcome::for_native_turn_outcome(result.outcome());
                if exchange.turn.len() != 1
                    || exchange.metrics.observed_elapsed_ms != prior_elapsed_ms
                    || (exchange.is_finished() && exchange.state() != outcome.state())
                    || exchange
                        .turn_by_address(&terminal.turn.address)
                        .is_none_or(|turn| turn.items().len() != item_count)
                    || !exchange.can_apply_terminal_turn(&terminal)
                {
                    return Ok(None);
                }
                ensure!(
                    self.revision < forge_buffer::MAX_COUNTER,
                    "timeline revision exhausted"
                );
                exchange.apply_terminal_turn(&terminal);
                exchange.finish(outcome, result.completed_at_ms())?;
                let mut entry = self.entry_change(index);
                entry.changed_exchange = Some(exchange_id.clone());
                let base_revision = self.revision;
                self.revision += 1;
                Some(TimelinePatch {
                    session_id: self.session_id.clone(),
                    base_revision,
                    revision: self.revision,
                    operation: vec![TimelineOperation::Replace { index, entry }],
                })
            }
            ObservedAgentContent::Exchange(exchange) => {
                self.replace_observed_exchange(index, &exchange_id, *exchange)?
            }
            ObservedAgentContent::Usage {
                elapsed_ms,
                mutation,
                ..
            } => self.update_exchange_usage(&exchange_id, 1, elapsed_ms, *mutation)?,
            ObservedAgentContent::TurnMetadata { edit, .. } => {
                self.update_turn_metadata(&exchange_id, &edit)?
            }
            ObservedAgentContent::Read { address, edit } => {
                self.append_owned_read_rows(&address, edit)?
            }
            ObservedAgentContent::Approval { edit, .. } => {
                let Some(exchange) = self.exchange_owner[&exchange_id]
                    .exchange_mut(&mut self.entry_list[index], &exchange_id)
                else {
                    return Ok(None);
                };
                let visible = edit.previous.clock != edit.clock
                    || edit.previous.wait.waiting != edit.wait.waiting
                    || edit.terminal.is_some();
                if visible {
                    ensure!(
                        self.revision < forge_buffer::MAX_COUNTER,
                        "timeline revision exhausted"
                    );
                }
                if !exchange.project_observed_approval(*edit) {
                    return Ok(None);
                }
                Some(self.publish_scoped_exchange_change(index, &exchange_id, visible, None))
            }
            ObservedAgentContent::Retry {
                address,
                previous,
                retry,
                elapsed_ms,
                ..
            } => {
                let Some(exchange) = self.exchange_owner[&exchange_id]
                    .exchange_mut(&mut self.entry_list[index], &exchange_id)
                else {
                    return Ok(None);
                };
                if !exchange.has_turn(&address)
                    || exchange.state() != crate::exchange::ExchangeState::Running
                    || exchange.provider_retry != previous
                {
                    return Ok(None);
                }
                exchange.provider_retry = retry;
                exchange.metrics.observe_elapsed(elapsed_ms);
                Some(self.publish_scoped_exchange_change(index, &exchange_id, false, None))
            }
            ObservedAgentContent::Elapsed { elapsed_ms, .. } => {
                let Some(exchange) = self.exchange_owner[&exchange_id]
                    .exchange_mut(&mut self.entry_list[index], &exchange_id)
                else {
                    return Ok(None);
                };
                exchange.metrics.observe_elapsed(elapsed_ms);
                Some(self.publish_scoped_exchange_change(index, &exchange_id, false, None))
            }
            ObservedAgentContent::FileChanges {
                prior_count,
                changes,
                ..
            } => {
                let Some(exchange) = self.exchange_owner[&exchange_id]
                    .exchange_mut(&mut self.entry_list[index], &exchange_id)
                else {
                    return Ok(None);
                };
                ensure!(
                    self.revision < forge_buffer::MAX_COUNTER,
                    "timeline revision exhausted"
                );
                if !exchange.project_observed_file_changes(prior_count, &changes)? {
                    return Ok(None);
                }
                Some(self.publish_scoped_exchange_change(index, &exchange_id, true, None))
            }
            ObservedAgentContent::Heading => unreachable!("observed headings have their own route"),
            ObservedAgentContent::Host { .. } => {
                unreachable!("observed host receipts were unwrapped")
            }
            ObservedAgentContent::Thread(_) => unreachable!("observed thread has its own owner"),
        };
        if patch.is_some() {
            let agent = self.exchange_owner[&exchange_id]
                .observed_agent_mut(&mut self.entry_list[index], &identity)
                .expect("observed content retains its original owner");
            agent.update_projected_head(head);
            if let Some(history) = history {
                history.project(agent);
            }
            self.value_list[index] = Value::Null;
        }
        Ok(patch)
    }

    fn update_observed_user_message(
        &mut self,
        index: usize,
        receipt: &crate::storage::ObservedUserMessage,
    ) -> Result<Option<TimelinePatch>> {
        use crate::exchange::{ExchangeNode, MessageUpdate};
        use crate::storage::ObservedUserSource;
        use crate::turn::{MessageKind, TurnItem, TurnState};

        let exchange_id = &receipt.exchange_id;
        let entry_id = self.entry_list[index].id();
        let Some(exchange) =
            self.exchange_owner[exchange_id].exchange_mut(&mut self.entry_list[index], exchange_id)
        else {
            return Ok(None);
        };
        let (address, item) = receipt.update.address();
        let Some(turn) = observed_turn_at_predecessor(
            exchange,
            address,
            receipt.source_count,
            receipt.source_predecessor.as_deref(),
            receipt.item_count,
        ) else {
            return Ok(None);
        };
        let message = &receipt.message;
        let previous = turn.provider_message(item);
        let turn_id = turn.id().to_owned();
        let block_id = format!("{turn_id}:content:{}", message.id());
        if turn.state() != TurnState::Running
            || message.kind() != MessageKind::User
            || message.provider_id() != item
            || exchange.has_content_node(&block_id)
                != matches!(receipt.source, ObservedUserSource::Retained)
            || match &receipt.update {
                MessageUpdate::Started(_) => previous.is_some(),
                _ => previous.is_none_or(|previous| {
                    previous.id() != message.id()
                        || previous.kind() != MessageKind::User
                        || previous.submission_id() != message.submission_id()
                }),
            }
            || receipt
                .update
                .durable_predecessor()
                .is_some_and(|predecessor| {
                    previous.is_none_or(|previous| {
                        previous.text().len() != predecessor.bytes
                            || previous.append_sequence != predecessor.sequence
                            || previous.state() != predecessor.state
                    })
                })
        {
            return Ok(None);
        }
        let visible = message.submission_id().is_none()
            && match receipt.source {
                ObservedUserSource::Absent => false,
                ObservedUserSource::Append { .. } => true,
                ObservedUserSource::Retained => previous.is_some_and(|previous| {
                    (previous.has_visible_text || message.has_visible_text)
                        && (receipt.update.append().is_some() || previous.text() != message.text())
                }),
            };
        let retains_visible_block = matches!(receipt.source, ObservedUserSource::Retained)
            && previous
                .is_some_and(|previous| previous.has_visible_text && message.has_visible_text);
        if visible {
            ensure!(
                self.revision < forge_buffer::MAX_COUNTER,
                "timeline revision exhausted"
            );
        }
        if !exchange.project_message(&receipt.update, message) {
            return Ok(None);
        }
        if let ObservedUserSource::Append { follow_up_at_ms } = receipt.source {
            if let Some(at) = follow_up_at_ms {
                exchange.follow_up_anchors.insert(block_id.clone(), at);
            }
            exchange.append_content_node(ExchangeNode::TurnContent {
                id: block_id.clone(),
                turn_id,
                item: TurnItem::Message {
                    id: message.id().to_owned(),
                },
            });
        }
        exchange.metrics.observe_elapsed(receipt.elapsed_ms);
        let base_revision = self.revision;
        let operation = if visible {
            self.revision += 1;
            if retains_visible_block {
                vec![TimelineOperation::Message {
                    index,
                    entry_id,
                    exchange_id: exchange_id.clone(),
                    turn: address.clone(),
                    item: item.clone(),
                    block_id,
                    message_kind: MessageKind::User,
                    layout_changed: false,
                    append: None,
                }]
            } else {
                let mut entry = self.entry_change(index);
                entry.changed_exchange = Some(exchange_id.clone());
                vec![TimelineOperation::Replace { index, entry }]
            }
        } else {
            Vec::new()
        };
        Ok(Some(TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation,
        }))
    }

    fn update_observed_thread(
        &mut self,
        previous: &crate::agent::ObservedAgentHead,
        head: &crate::agent::ObservedAgentHead,
        event: crate::agent::ObservedThreadEvent,
    ) -> Result<Option<TimelinePatch>> {
        let id = head.storage_id();
        let Some(owner) = self.observed_agent_owner.get(&id) else {
            return Ok(None);
        };
        let index = owner.entry;
        let Some(agent) = owner.agent_mut(&mut self.entry_list[index], &id) else {
            return Ok(None);
        };
        if !agent.can_project_thread_event(head, &event) {
            return Ok(None);
        }
        let patch = self.update_observed_heading(previous, head, None)?;
        if patch.is_some() {
            self.observed_agent_owner[&id]
                .agent_mut(&mut self.entry_list[index], &id)
                .expect("observed heading retains its original owner")
                .project_thread_event(event);
        }
        Ok(patch)
    }

    fn update_observed_heading(
        &mut self,
        previous: &crate::agent::ObservedAgentHead,
        head: &crate::agent::ObservedAgentHead,
        history: Option<crate::storage::ObservedHostHistoryEdit>,
    ) -> Result<Option<TimelinePatch>> {
        let id = head.storage_id();
        let Some(owner) = self.observed_agent_owner.get(&id) else {
            return Ok(None);
        };
        let index = owner.entry;
        let Some(agent) = owner.agent_mut(&mut self.entry_list[index], &id) else {
            return Ok(None);
        };
        if !agent.projected_boundary_matches(previous)
            || previous.availability() != head.availability()
        {
            return Ok(None);
        }
        if let Some(history) = &history
            && !history.can_project(agent)
        {
            return Ok(None);
        }
        let pending_files_changed = history
            .as_ref()
            .is_some_and(crate::storage::ObservedHostHistoryEdit::pending_files_changed);
        let text = if pending_files_changed {
            None
        } else {
            crate::buffer::projection::observed_heading_text_change(previous, head)
        };
        let visible = pending_files_changed
            || (head.presentation_changed_from(previous)
                && text
                    .as_ref()
                    .is_none_or(|(previous, current)| previous != current));
        if visible {
            ensure!(
                self.revision < forge_buffer::MAX_COUNTER,
                "timeline revision exhausted"
            );
        }
        agent.update_projected_head(head);
        if let Some(history) = history {
            history.project(agent);
        }
        self.value_list[index] = Value::Null;
        let base_revision = self.revision;
        let operation = if visible {
            let mut entry = EntryPublication::from(&self.entry_list[index]);
            entry.observed_heading = Some(ObservedHeadingPublication { id, text });
            self.revision += 1;
            vec![TimelineOperation::Replace { index, entry }]
        } else {
            Vec::new()
        };
        Ok(Some(TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation,
        }))
    }

    fn replace_observed_exchange(
        &mut self,
        index: usize,
        exchange_id: &str,
        exchange: crate::exchange::Exchange,
    ) -> Result<Option<TimelinePatch>> {
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        let Some(changed) = self.exchange_owner[exchange_id].replace_exchange(
            &mut self.entry_list[index],
            exchange,
            &mut None,
        )?
        else {
            return Ok(None);
        };
        let base_revision = self.revision;
        let operation = if changed {
            self.refresh_response_membership(exchange_id);
            let mut entry = self.entry_change(index);
            entry.changed_exchange = Some(exchange_id.to_owned());
            self.revision += 1;
            vec![TimelineOperation::Replace { index, entry }]
        } else {
            Vec::new()
        };
        Ok(Some(TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation,
        }))
    }

    pub(crate) fn update_message(
        &mut self,
        exchange: &crate::exchange::Exchange,
        update: &crate::exchange::MessageUpdate,
    ) -> Result<Option<TimelinePatch>> {
        let (address, item_id) = update.address();
        let Some(message) = exchange
            .turn_by_address(address)
            .and_then(|turn| turn.provider_message(item_id))
        else {
            return Ok(None);
        };
        self.update_owned_message(
            &exchange.id,
            exchange.metrics.observed_elapsed_ms,
            update,
            message,
        )
    }

    fn update_owned_message(
        &mut self,
        exchange_id: &str,
        elapsed_ms: u64,
        update: &crate::exchange::MessageUpdate,
        message: &crate::turn::Message,
    ) -> Result<Option<TimelinePatch>> {
        if message.kind() == crate::turn::MessageKind::User {
            return Ok(None);
        }
        let Some(owner) = self.exchange_owner.get(exchange_id) else {
            return Ok(None);
        };
        let (address, item_id) = update.address();
        let index = owner.entry;
        let entry_id = self.entry_list[index].id();
        let main_exchange = matches!(
            &self.entry_list[index],
            TimelineEntry::Exchange { exchange: owner, .. } if owner.id == exchange_id
        );
        let Some(target) = owner.exchange_mut(&mut self.entry_list[index], exchange_id) else {
            return Ok(None);
        };
        let Some(turn) = target.turn_by_address(address) else {
            return Ok(None);
        };
        let existing = turn.provider_message(item_id);
        let had_final_assistant = target.has_final_assistant();
        let visible = |message: &crate::turn::Message| {
            matches!(
                message.kind(),
                crate::turn::MessageKind::Assistant | crate::turn::MessageKind::Unknown
            ) && message.has_visible_text
                && !(message.role() == Some(forge_provider_api::AgentMessageRole::Response)
                    && message.state() == crate::turn::MessageState::Interrupted)
        };
        let before = existing.is_some_and(visible);
        let after = visible(message);
        let layout_changed = before != after
            || (after && existing.is_some_and(|previous| previous.role() != message.role()));
        let prose_changed = layout_changed
            || (after
                && match update {
                    crate::exchange::MessageUpdate::Appended(_) => true,
                    crate::exchange::MessageUpdate::Completed(_) => {
                        existing.is_some_and(|previous| previous.text() != message.text())
                    }
                    _ => false,
                });
        let block_id = prose_changed.then(|| format!("{}:content:{}", turn.id(), message.id()));
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        if !target.project_message(update, message) {
            return Ok(None);
        }
        target.metrics.observe_elapsed(elapsed_ms);
        let summary = (message.kind() == crate::turn::MessageKind::ReasoningSummary)
            .then(|| target.latest_reasoning_summary().map(str::to_owned));
        if had_final_assistant != target.has_final_assistant() {
            self.refresh_response_membership(exchange_id);
        }
        let base_revision = self.revision;
        self.value_list[index] = Value::Null;
        let mut operation = Vec::new();
        if let Some(block_id) = block_id {
            operation.push(TimelineOperation::Message {
                index,
                entry_id,
                exchange_id: exchange_id.to_owned(),
                turn: address.clone(),
                item: item_id.clone(),
                block_id,
                message_kind: message.kind(),
                layout_changed,
                append: update
                    .append()
                    .map(|append| MessageAppendProjection(std::sync::Arc::clone(append))),
            });
        }
        if let Some(summary) = summary
            && let Some(status_index) = self
                .entry_index
                .get(&format!("{}:status", self.session_id))
                .copied()
        {
            let changed = if main_exchange {
                if let TimelineEntry::Status {
                    status:
                        crate::session::state_machine::SessionPhase::Working {
                            reasoning_summary, ..
                        },
                    ..
                } = &mut self.entry_list[status_index]
                {
                    let changed = *reasoning_summary != summary;
                    *reasoning_summary = summary;
                    changed
                } else {
                    false
                }
            } else if let TimelineEntry::Status {
                agents,
                status_thoughts,
                ..
            } = &mut self.entry_list[status_index]
            {
                agents
                    .iter_mut()
                    .find(|agent| agent.exchange_id == exchange_id)
                    .is_some_and(|agent| {
                        let summary = if *status_thoughts { summary } else { None };
                        if agent.reasoning_summary == summary {
                            return false;
                        }
                        agent.reasoning_summary = summary;
                        true
                    })
            } else {
                false
            };
            if changed {
                let visible = matches!(
                    &self.entry_list[status_index],
                    TimelineEntry::Status {
                        status_thoughts: true,
                        ..
                    }
                );
                self.value_list[status_index] =
                    crate::codec::to_value(&self.entry_list[status_index])?;
                if visible {
                    operation.push(TimelineOperation::Replace {
                        index: status_index,
                        entry: (&self.entry_list[status_index]).into(),
                    });
                }
            }
        }
        if !operation.is_empty() {
            self.revision += 1;
        }
        Ok(Some(TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation,
        }))
    }

    pub(crate) fn append_tool_output(
        &mut self,
        exchange: &crate::exchange::Exchange,
        output: crate::exchange::ToolOutputAppend,
    ) -> Result<Option<TimelinePatch>> {
        let Some((turn_id, tool, _)) = exchange.tool_history_record(&output.call) else {
            return Ok(None);
        };
        if turn_id != output.turn_id {
            return Ok(None);
        }
        // Running edits show a placeholder. Persisted terminal diagnostics use the tool output view.
        if tool.kind == "file_change"
            && tool.state() != crate::turn::ToolState::Running
            && exchange.output_store.is_none()
        {
            return Ok(None);
        }
        self.append_owned_tool_output(
            &exchange.id,
            output,
            Some(exchange.metrics.observed_elapsed_ms),
        )
    }

    /// Append one live tool output and retain a checklist attribution committed with it.
    pub(crate) fn append_tool_output_with_checklist(
        &mut self,
        source: &crate::exchange::Exchange,
        output: crate::exchange::ToolOutputAppend,
    ) -> Result<Option<TimelinePatch>> {
        let call = output.call.clone();
        let Some(attribution) = self.certify_live_checklist_attribution(source, &call)? else {
            return Ok(None);
        };
        let patch = self.append_tool_output(source, output)?;
        if patch.is_some() {
            self.apply_live_checklist_attribution(source, &call, attribution);
        }
        Ok(patch)
    }

    fn certify_live_checklist_attribution(
        &self,
        source: &crate::exchange::Exchange,
        call: &crate::turn::ToolAddress,
    ) -> Result<Option<ChecklistAttributionProjection>> {
        let Some(owner) = self.exchange_owner.get(&source.id) else {
            return Ok(None);
        };
        let Some(exchange) = self.projected_exchange(owner.entry, &source.id) else {
            return Ok(None);
        };
        Self::certify_checklist_attribution(exchange, source, call)
    }

    fn certify_checklist_attribution(
        target: &crate::exchange::Exchange,
        source: &crate::exchange::Exchange,
        call: &crate::turn::ToolAddress,
    ) -> Result<Option<ChecklistAttributionProjection>> {
        let (source_turn, source_tool, _) = source
            .tool_history_record(call)
            .context("attributed source tool is missing")?;
        let checklist_item_id = source_tool
            .checklist_item_id
            .as_deref()
            .context("attributed source tool has no checklist item")?;
        let source_turn_state = source
            .turn_by_address(&call.turn)
            .context("attributed source turn is missing")?;
        ensure!(
            source_turn_state.id() == source_turn
                && source_turn_state.state() == crate::turn::TurnState::Running,
            "attributed source tool is not in its running turn"
        );
        let Some(target_turn) = target.turn_by_address(&call.turn) else {
            anyhow::bail!("attributed projected turn is missing");
        };
        let target_turn_id = target_turn.id().to_owned();
        ensure!(
            target_turn_id == source_turn && target_turn.state() == crate::turn::TurnState::Running,
            "attributed projected turn does not match its running source"
        );
        let target_tool = target
            .tool(&target_turn_id, &call.item_id)
            .context("attributed projected tool is missing")?;
        ensure!(
            target_tool
                .checklist_item_id
                .as_deref()
                .is_none_or(|item| item == checklist_item_id),
            "attributed projected tool belongs to another checklist item"
        );
        ensure!(
            crate::exchange::ChecklistSnapshot::same_presentation(
                target.checklist.as_ref(),
                source.checklist.as_ref(),
            ),
            "attributed checklist presentation drifted before output projection"
        );
        Ok(Some(ChecklistAttributionProjection {
            turn_id: target_turn_id,
            checklist_item_id: checklist_item_id.to_owned(),
        }))
    }

    fn apply_live_checklist_attribution(
        &mut self,
        source: &crate::exchange::Exchange,
        call: &crate::turn::ToolAddress,
        attribution: ChecklistAttributionProjection,
    ) {
        let owner = self
            .exchange_owner
            .get(&source.id)
            .expect("certified exchange owner");
        let exchange = owner
            .exchange_mut(&mut self.entry_list[owner.entry], &source.id)
            .expect("certified projected exchange");
        Self::apply_checklist_attribution(exchange, source, call, attribution);
    }

    fn apply_checklist_attribution(
        exchange: &mut crate::exchange::Exchange,
        source: &crate::exchange::Exchange,
        call: &crate::turn::ToolAddress,
        attribution: ChecklistAttributionProjection,
    ) {
        exchange
            .attribute_tool(
                &attribution.turn_id,
                &call.item_id,
                &attribution.checklist_item_id,
            )
            .expect("certified projected checklist attribution");
        exchange.checklist.clone_from(&source.checklist);
    }

    /// Extend only the addressed tool in the original timeline owner.
    pub(crate) fn append_owned_tool_output(
        &mut self,
        exchange_id: &str,
        output: crate::exchange::ToolOutputAppend,
        elapsed_ms: Option<u64>,
    ) -> Result<Option<TimelinePatch>> {
        let Some(owner) = self.exchange_owner.get(exchange_id) else {
            return Ok(None);
        };
        let index = owner.entry;
        let entry_id = self.entry_list[index].id();
        let Some(target) = owner.exchange_mut(&mut self.entry_list[index], exchange_id) else {
            return Ok(None);
        };
        let Some(turn) = target.turn_by_address(&output.call.turn) else {
            return Ok(None);
        };
        let turn_id = turn.id().to_owned();
        let base_revision = self.revision;
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        let exists = if target.output_store.is_some() {
            target.tool(&turn_id, &output.call.item_id).is_some()
        } else {
            target.append_projected_tool_output(
                &turn_id,
                &output.call.item_id,
                output.offset,
                &output.delta,
            )
        };
        if !exists {
            return Ok(None);
        }
        if let Some(elapsed_ms) = elapsed_ms {
            target.metrics.observe_elapsed(elapsed_ms);
        }
        self.revision += 1;
        self.value_list[index] = Value::Null;
        Ok(Some(TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation: vec![TimelineOperation::ToolOutput {
                index,
                entry_id,
                exchange_id: exchange_id.to_owned(),
                call: output.call,
                offset: output.offset,
                delta: output.delta,
            }],
        }))
    }

    /// Create an empty revision stream for one durable Harness session.
    pub fn new(session_id: String) -> Self {
        Self {
            session_id,
            revision: 0,
            entry_list: Vec::new(),
            value_list: Vec::new(),
            entry_index: HashMap::new(),
            exchange_owner: HashMap::new(),
            observed_agent_owner: HashMap::new(),
            managed_agent_index: HashMap::new(),
            root_exchanges: BTreeSet::new(),
            latest_completed: None,
            root_responses: BTreeSet::new(),
            agent_responses: HashMap::new(),
            removed_exchange: Default::default(),
            ticking: BTreeSet::new(),
        }
    }

    /// Initialize the stream from the full snapshot returned to a new client.
    pub fn initialize(&mut self, entry_list: Vec<TimelineEntry>) -> Result<()> {
        ensure!(self.revision == 0, "timeline stream is already initialized");
        self.value_list = entry_list
            .iter()
            .map(entry_update_value)
            .collect::<Result<_>>()?;
        self.entry_list = entry_list;
        self.reindex();
        self.revision = 1;
        Ok(())
    }

    /// Return the current session-local timeline revision.
    pub fn revision(&self) -> u64 {
        self.revision
    }

    /// Resolve the current canonical entry list for targeted Rust projections.
    pub fn entry_list(&self) -> &[TimelineEntry] {
        &self.entry_list
    }

    pub(crate) fn entry(&self, id: &str) -> Option<&TimelineEntry> {
        self.entry_position(id).map(|index| &self.entry_list[index])
    }

    /// Resolve the current timeline order of an entry without walking its neighbors.
    pub(crate) fn entry_position(&self, id: &str) -> Option<usize> {
        self.entry_index.get(id).copied()
    }

    pub(crate) fn latest_root_exchange(&self) -> Option<&crate::exchange::Exchange> {
        self.root_exchanges()
            .next_back()
            .or(self.latest_completed.as_ref())
    }

    pub(crate) fn latest_completed_exchange(&self, id: &str) -> Option<&crate::exchange::Exchange> {
        self.latest_completed
            .as_ref()
            .filter(|exchange| exchange.id == id)
    }

    pub(crate) fn discard_completed_exchange(&mut self, id: &str) {
        if self.latest_completed_exchange(id).is_some() {
            self.latest_completed = None;
        }
    }

    fn retained_exchange(&self, id: &str) -> Option<&crate::exchange::Exchange> {
        if let Some(owner) = self.exchange_owner.get(id) {
            return owner.exchange(self.entry_list.get(owner.entry)?, id);
        }
        self.latest_completed_exchange(id)
    }

    pub(crate) fn root_exchanges(
        &self,
    ) -> impl DoubleEndedIterator<Item = &crate::exchange::Exchange> {
        self.root_exchanges
            .iter()
            .map(|&index| match &self.entry_list[index] {
                TimelineEntry::Exchange { exchange, .. } => exchange.as_ref(),
                _ => unreachable!("indexed root exchange"),
            })
    }

    /// Keep the newest exchange and the two preceding exchanges that admitted final prose.
    pub(crate) fn recent_response_exchanges(&self, agent: Option<&str>) -> Vec<String> {
        if let Some(agent) = agent {
            let Some(latest) = self
                .managed_agent_index
                .get(agent)
                .and_then(|exchanges| exchanges.last())
            else {
                return Vec::new();
            };
            return std::iter::once(latest.1.clone())
                .chain(
                    self.agent_responses
                        .get(agent)
                        .into_iter()
                        .flat_map(|responses| responses.range(..latest).rev().take(2))
                        .map(|(_, id)| id.clone()),
                )
                .collect();
        }
        let Some(&latest) = self.root_exchanges.last() else {
            return Vec::new();
        };
        std::iter::once(latest)
            .chain(self.root_responses.range(..latest).rev().take(2).copied())
            .map(|index| self.entry_list[index].id())
            .collect()
    }

    fn refresh_response_membership(&mut self, id: &str) {
        let location = &self.exchange_owner[id];
        let exchange = location
            .exchange(&self.entry_list[location.entry], id)
            .expect("indexed response owner");
        Self::set_response_membership(
            &mut self.root_responses,
            &mut self.agent_responses,
            location,
            exchange,
            exchange.has_final_assistant(),
        );
    }

    fn set_response_membership(
        roots: &mut BTreeSet<usize>,
        agents: &mut HashMap<String, BTreeSet<(u64, String)>>,
        location: &ExchangeLocation,
        exchange: &crate::exchange::Exchange,
        present: bool,
    ) {
        match location.slot {
            ExchangeSlot::Root if location.route.is_empty() => {
                if present {
                    roots.insert(location.entry);
                } else {
                    roots.remove(&location.entry);
                }
            }
            ExchangeSlot::Managed(_) => {
                let position = (exchange.ordinal, exchange.id.clone());
                if present {
                    agents
                        .entry(exchange.agent_id.clone())
                        .or_default()
                        .insert(position);
                } else if let Some(existing) = agents.get_mut(&exchange.agent_id) {
                    existing.remove(&position);
                }
            }
            ExchangeSlot::Observed(_) | ExchangeSlot::Root => {}
        }
    }

    /// Borrow all retained exchanges of one reusable managed agent in task order.
    pub(crate) fn agent_exchanges(
        &self,
        run_id: &str,
    ) -> Option<impl DoubleEndedIterator<Item = &crate::exchange::Exchange>> {
        let exchanges = self.managed_agent_index.get(run_id)?;
        Some(exchanges.iter().map(|(_, id)| {
            let owner = &self.exchange_owner[id];
            owner
                .exchange(&self.entry_list[owner.entry], id)
                .expect("indexed managed exchange")
        }))
    }

    /// Borrow a projected message at the owner and native address named by the revision.
    pub(crate) fn projected_message(
        &self,
        index: usize,
        exchange_id: &str,
        turn: &crate::provider::TurnAddress,
        item: &forge_provider_api::ItemId,
    ) -> Option<&crate::turn::Message> {
        self.projected_exchange(index, exchange_id)?
            .turn_by_address(turn)?
            .provider_message(item)
    }

    pub(crate) fn projected_exchange(
        &self,
        index: usize,
        exchange_id: &str,
    ) -> Option<&crate::exchange::Exchange> {
        let owner = self.exchange_owner.get(exchange_id)?;
        if owner.entry != index {
            return None;
        }
        owner.exchange(self.entry_list.get(index)?, exchange_id)
    }

    /// Verify that this entry owns the named native-observed exchange.
    pub(crate) fn projects_observed_exchange(&self, index: usize, exchange_id: &str) -> bool {
        self.exchange_owner.get(exchange_id).is_some_and(|owner| {
            owner.entry == index && matches!(owner.slot, ExchangeSlot::Observed(_))
        })
    }

    pub(crate) fn ticking_entries(&self) -> impl Iterator<Item = &TimelineEntry> {
        self.ticking.iter().map(|index| &self.entry_list[*index])
    }

    /// Toggles the current status preview while retaining streamed messages and phase state.
    pub(crate) fn set_status_thoughts(&mut self, enabled: bool) -> Result<TimelinePatch> {
        let base_revision = self.revision;
        let mut operation = Vec::new();
        if let Some(index) = self
            .entry_index
            .get(&format!("{}:status", self.session_id))
            .copied()
            && matches!(&self.entry_list[index], TimelineEntry::Status { status_thoughts, .. } if *status_thoughts != enabled)
        {
            ensure!(
                self.revision < forge_buffer::MAX_COUNTER,
                "timeline revision exhausted"
            );
            let running = super::running_agents(&self.entry_list, enabled);
            let TimelineEntry::Status {
                status_thoughts,
                agents,
                ..
            } = &mut self.entry_list[index]
            else {
                unreachable!("indexed status entry");
            };
            *status_thoughts = enabled;
            *agents = running;
            self.value_list[index] = crate::codec::to_value(&self.entry_list[index])?;
            operation.push(TimelineOperation::Replace {
                index,
                entry: (&self.entry_list[index]).into(),
            });
            self.revision += 1;
        }
        Ok(TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation,
        })
    }

    /// Settle one compatible managed child and remove its running row in the same revision.
    pub(crate) fn settle_retained_child(
        &mut self,
        source: &crate::exchange::Exchange,
        committed_run: &crate::agent::Agent,
        previous: &crate::exchange::ChildSettlementProjection,
        status_thoughts: bool,
        background_child_count: Option<usize>,
    ) -> Result<Option<TimelinePatch>> {
        let Some(owner) = self.exchange_owner.get(&source.id) else {
            return Ok(None);
        };
        let ExchangeSlot::Managed(position) = owner.slot else {
            return Ok(None);
        };
        let index = owner.entry;
        let Some(status_index) = self.live_status_index(status_thoughts) else {
            return Ok(None);
        };
        let TimelineEntry::Status { agents, status, .. } = &self.entry_list[status_index] else {
            unreachable!("validated status entry");
        };
        use crate::session::state_machine::SessionPhase;
        let background_count = match (status, background_child_count) {
            // With no foreground wait to own this phase, the final background child can
            // reveal a parked task or an outstanding question in the session snapshot.
            (SessionPhase::WaitingForAgent { agent_count }, Some(0)) if *agent_count > 0 => {
                return Ok(None);
            }
            (SessionPhase::WaitingForAgent { agent_count }, Some(count)) if *agent_count > 0 => {
                Some(count)
            }
            _ => None,
        };
        let Some(row) = agents.iter().position(|agent| {
            agent.exchange_id == source.id && !agent.starting && agent.clock == previous.clock
        }) else {
            return Ok(None);
        };
        let Some(run_tasks) = self.managed_agent_index.get(&committed_run.id) else {
            return Ok(None);
        };
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        let Some(TimelineEntry::AgentLifecycle { run, exchange, .. }) =
            owner.target_entry_mut(&mut self.entry_list[index])
        else {
            return Ok(None);
        };
        // A reusable child may appear under multiple parents that all retain its identity.
        if run.id != committed_run.id
            || run.session_id != self.session_id
            || committed_run.session_id != self.session_id
            || run_tasks.len() != exchange.len()
        {
            return Ok(None);
        }
        let Some(retained) = exchange.get_mut(position) else {
            return Ok(None);
        };
        if !retained.project_child_settlement(source, previous)? {
            return Ok(None);
        }
        run.as_mut().clone_from(committed_run);
        let TimelineEntry::Status { agents, status, .. } = &mut self.entry_list[status_index]
        else {
            unreachable!("validated status entry");
        };
        agents.remove(row);
        if let Some(agent_count) = background_count {
            *status = SessionPhase::WaitingForAgent { agent_count };
        }
        self.refresh_response_membership(&source.id);
        let base_revision = self.revision;
        let mut entry = self.entry_change(index);
        entry.changed_exchange = Some(source.id.clone());
        let mut operation = vec![TimelineOperation::Replace { index, entry }];
        self.publish_entry_change(status_index, &mut operation);
        self.revision += 1;
        Ok(Some(TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation,
        }))
    }

    /// Replace an exchange this timeline already holds, such as a settled child inside its
    /// parent's entry, and refresh the running-agent rows under the current session status.
    ///
    /// An exchange the timeline does not hold changes nothing, because the next full reconcile
    /// places it; inserting it here would draw a child as a top-level entry.
    pub(crate) fn settle_owned_exchange(
        &mut self,
        exchange: crate::exchange::Exchange,
        status_thoughts: bool,
    ) -> Result<TimelinePatch> {
        let status_id = format!("{}:status", self.session_id);
        let status =
            self.entry_index
                .get(&status_id)
                .and_then(|index| match &self.entry_list[*index] {
                    TimelineEntry::Status { status, .. } => Some(status.clone()),
                    _ => None,
                });
        match status {
            Some(status) if self.exchange_owner.contains_key(&exchange.id) => {
                self.update_live(Some(exchange), status, status_thoughts)
            }
            _ => Ok(TimelinePatch {
                session_id: self.session_id.clone(),
                base_revision: self.revision,
                revision: self.revision,
                operation: Vec::new(),
            }),
        }
    }

    /// Publish a committed question change without replacing its exchange or session status.
    pub(crate) fn update_question_rows(
        &mut self,
        exchange_id: &str,
        questions: crate::question::QuestionRows,
    ) -> Result<TimelinePatch> {
        let base_revision = self.revision;
        let mut operation = Vec::new();
        let owner = self
            .exchange_owner
            .get(exchange_id)
            .context("question owner is missing")?;
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        let index = owner.entry;
        let exchange = owner
            .exchange_mut(&mut self.entry_list[index], exchange_id)
            .context("timeline owner lost the question exchange")?;
        if questions.apply(exchange) {
            self.publish_entry_change(index, &mut operation);
            self.revision += 1;
        }
        Ok(TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation,
        })
    }

    /// Move an admitted root into the timeline, or update transient status alone.
    pub fn update_live(
        &mut self,
        interaction: Option<crate::exchange::Exchange>,
        status: crate::session::state_machine::SessionPhase,
        status_thoughts: bool,
    ) -> Result<TimelinePatch> {
        self.update_live_with_questions(interaction, status, status_thoughts, None)
    }

    /// Install an already loaded history owner without copying it or admitting unknown topology.
    pub(crate) fn replace_owned_exchange(
        &mut self,
        exchange: crate::exchange::Exchange,
        status: crate::session::state_machine::SessionPhase,
        status_thoughts: bool,
        questions: Option<crate::question::QuestionRows>,
    ) -> Result<Option<TimelinePatch>> {
        if !self.exchange_owner.contains_key(&exchange.id) {
            return Ok(None);
        }
        self.update_live_with_questions(Some(exchange), status, status_thoughts, questions)
            .map(Some)
    }

    pub(crate) fn settle_indexed_exchange(
        &mut self,
        exchange: crate::exchange::Exchange,
        status: crate::session::state_machine::SessionPhase,
        status_thoughts: bool,
    ) -> Result<TimelinePatch> {
        ensure!(
            exchange.is_finished()
                && exchange.session_id == self.session_id
                && exchange.agent_id
                    == crate::session::HarnessSession::primary_agent_id(&self.session_id),
            "indexed settlement requires a completed root exchange"
        );
        let position = self.entry_position(&exchange.id);
        if let Some(index) = position {
            ensure!(
                self.root_exchanges.contains(&index),
                "indexed settlement lost its root entry"
            );
        }
        let mut patch = self.update_live_with_questions(None, status, status_thoughts, None)?;
        if let Some(index) = position {
            self.entry_list.remove(index);
            self.value_list.remove(index);
            self.reindex();
            patch.operation.push(TimelineOperation::Remove {
                index,
                id: exchange.id.clone(),
            });
        }
        self.latest_completed = Some(exchange);
        if patch.is_empty() {
            self.revision += 1;
            patch.revision = self.revision;
        }
        Ok(patch)
    }

    pub(crate) fn indexed_document_change(&mut self, changed: bool) -> Result<TimelinePatch> {
        let base_revision = self.revision;
        if changed {
            ensure!(
                self.revision < forge_buffer::MAX_COUNTER,
                "timeline revision exhausted"
            );
            self.revision += 1;
        }
        Ok(TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation: Vec::new(),
        })
    }

    pub(crate) fn update_live_with_questions(
        &mut self,
        interaction: Option<crate::exchange::Exchange>,
        status: crate::session::state_machine::SessionPhase,
        status_thoughts: bool,
        mut questions: Option<crate::question::QuestionRows>,
    ) -> Result<TimelinePatch> {
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        let status_id = format!("{}:status", self.session_id);
        let (checks, mut agents) = match self.entry(&status_id) {
            Some(TimelineEntry::Status {
                checks,
                agents,
                status_thoughts: shown,
                ..
            }) => (
                checks.clone(),
                (*shown == status_thoughts).then(|| agents.clone()),
            ),
            _ => (None, None),
        };
        let base_revision = self.revision;
        let mut operation = Vec::new();
        if let Some(interaction) = interaction {
            self.discard_completed_exchange(&interaction.id);
            if let Some(location) = self.exchange_owner.get(&interaction.id) {
                let index = location.entry;
                let exchange_id = interaction.id.clone();
                if location
                    .replace_exchange(&mut self.entry_list[index], interaction, &mut questions)?
                    .context("timeline owner lost its exchange")?
                {
                    self.refresh_response_membership(&exchange_id);
                    self.publish_entry_change(index, &mut operation);
                    let owner = &self.entry_list[index];
                    let is_root = matches!(owner, TimelineEntry::Exchange { exchange, .. } if exchange.id == exchange_id);
                    if !is_root && let Some(running) = &mut agents {
                        let interaction = self.exchange_owner[&exchange_id]
                            .exchange(owner, &exchange_id)
                            .context("timeline owner lost its updated exchange")?;
                        let row = running
                            .iter()
                            .position(|agent| agent.exchange_id == interaction.id);
                        let visible =
                            !interaction.is_finished() && !interaction.cancellation_requested;
                        match (row, visible) {
                            (Some(row), true) => {
                                running[row].refresh_exchange(interaction, status_thoughts)
                            }
                            (Some(row), false) => {
                                running.remove(row);
                            }
                            (None, true) => agents = None,
                            (None, false) => {}
                        }
                    }
                }
            } else {
                let mut exchange = interaction;
                if let Some(questions) = questions {
                    questions.apply(&mut exchange);
                }
                let entry = TimelineEntry::Exchange {
                    id: exchange.id.clone(),
                    created_at_ms: exchange.created_at_ms,
                    exchange: exchange.into(),
                    agent_by_id: HashMap::new(),
                };
                let insertion = self
                    .entry_index
                    .get(&status_id)
                    .copied()
                    .unwrap_or(self.entry_list.len());
                self.upsert(entry, Value::Null, insertion, &mut operation);
            }
        }
        let next_status = TimelineEntry::Status {
            checks,
            agents: agents
                .unwrap_or_else(|| super::running_agents(&self.entry_list, status_thoughts)),
            status_thoughts,
            id: status_id.clone(),
            created_at_ms: 0,
            status,
        };
        let status_value = crate::codec::to_value(&next_status)?;
        self.upsert(
            next_status,
            status_value,
            self.entry_list.len(),
            &mut operation,
        );
        if !operation.is_empty() {
            self.revision += 1;
        }
        Ok(TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation,
        })
    }

    /// Publish a committed mutation that kept the entry's exchange owners.
    fn publish_entry_change(&mut self, index: usize, operation: &mut Vec<TimelineOperation>) {
        operation.push(TimelineOperation::Replace {
            index,
            entry: self.entry_change(index),
        });
    }

    fn entry_change(&mut self, index: usize) -> EntryPublication {
        self.value_list[index] = Value::Null;
        let entry = &self.entry_list[index];
        if ticking(entry) {
            self.ticking.insert(index);
        } else {
            self.ticking.remove(&index);
        }
        entry.into()
    }

    fn upsert(
        &mut self,
        entry: TimelineEntry,
        value: Value,
        insertion: usize,
        operation: &mut Vec<TimelineOperation>,
    ) {
        if let Some(index) = self.entry_index.get(&entry.id()).copied() {
            if self.value_list[index] != value {
                let publication = (&entry).into();
                self.entry_list[index].visit_exchanges(&mut |exchange| {
                    if let Some(location) = self.exchange_owner.remove(&exchange.id) {
                        Self::set_response_membership(
                            &mut self.root_responses,
                            &mut self.agent_responses,
                            &location,
                            exchange,
                            false,
                        );
                    }
                });
                self.entry_list[index].visit_observed_paths(&mut Vec::new(), &mut |id, _| {
                    self.observed_agent_owner.remove(id);
                });
                self.entry_list[index] = entry;
                self.value_list[index] = value;
                operation.push(TimelineOperation::Replace {
                    index,
                    entry: publication,
                });
                self.entry_list[index].index_exchanges(index, &mut self.exchange_owner);
                self.entry_list[index].index_observed_agents(index, &mut self.observed_agent_owner);
                self.index_entry_responses(index);
                if ticking(&self.entry_list[index]) {
                    self.ticking.insert(index);
                } else {
                    self.ticking.remove(&index);
                }
            }
        } else {
            let publication = (&entry).into();
            self.entry_list.insert(insertion, entry);
            self.value_list.insert(insertion, value);
            operation.push(TimelineOperation::Insert {
                index: insertion,
                entry: publication,
            });
            let shifted = self.ticking.split_off(&insertion);
            self.ticking
                .extend(shifted.into_iter().map(|index| index + 1));
            let shifted = self.root_exchanges.split_off(&insertion);
            self.root_exchanges
                .extend(shifted.into_iter().map(|index| index + 1));
            let shifted = self.root_responses.split_off(&insertion);
            self.root_responses
                .extend(shifted.into_iter().map(|index| index + 1));
            if matches!(self.entry_list[insertion], TimelineEntry::Exchange { .. }) {
                self.root_exchanges.insert(insertion);
            }
            if ticking(&self.entry_list[insertion]) {
                self.ticking.insert(insertion);
            }
            for (offset, entry) in self.entry_list[insertion..].iter().enumerate() {
                let index = insertion + offset;
                self.entry_index.insert(entry.id(), index);
                entry.index_exchanges(index, &mut self.exchange_owner);
                entry.index_observed_agents(index, &mut self.observed_agent_owner);
            }
            self.index_entry_responses(insertion);
        }
    }

    fn index_entry_responses(&mut self, index: usize) {
        self.entry_list[index].visit_exchanges(&mut |exchange| {
            if exchange.has_final_assistant() {
                let location = &self.exchange_owner[&exchange.id];
                Self::set_response_membership(
                    &mut self.root_responses,
                    &mut self.agent_responses,
                    location,
                    exchange,
                    true,
                );
            }
        });
    }

    fn reindex(&mut self) {
        self.entry_index = self
            .entry_list
            .iter()
            .enumerate()
            .map(|(index, entry)| (entry.id(), index))
            .collect();
        self.exchange_owner.clear();
        self.observed_agent_owner.clear();
        self.managed_agent_index.clear();
        self.root_exchanges.clear();
        self.root_responses.clear();
        self.agent_responses.clear();
        self.ticking.clear();
        for (index, entry) in self.entry_list.iter().enumerate() {
            entry.index_exchanges(index, &mut self.exchange_owner);
            entry.index_observed_agents(index, &mut self.observed_agent_owner);
            entry.index_managed_agents(&mut self.managed_agent_index);
            if matches!(entry, TimelineEntry::Exchange { .. }) {
                self.root_exchanges.insert(index);
            }
            if ticking(entry) {
                self.ticking.insert(index);
            }
        }
        for index in 0..self.entry_list.len() {
            self.index_entry_responses(index);
        }
        for exchanges in self.managed_agent_index.values_mut() {
            exchanges.sort_unstable();
            exchanges.dedup();
        }
    }

    /// Publish live checks under status and insert one history result after completion.
    pub(crate) fn update_checks(
        &mut self,
        run: &crate::checks::CheckRun,
        activity: Option<crate::checks::CheckStatus>,
    ) -> Result<TimelinePatch> {
        self.update_check_activity(run, activity, false)
    }

    pub(crate) fn update_checks_with_settled_owner(
        &mut self,
        run: &crate::checks::CheckRun,
        activity: Option<crate::checks::CheckStatus>,
    ) -> Result<TimelinePatch> {
        self.update_check_activity(run, activity, true)
    }

    fn update_check_activity(
        &mut self,
        run: &crate::checks::CheckRun,
        activity: Option<crate::checks::CheckStatus>,
        settled_owner: bool,
    ) -> Result<TimelinePatch> {
        ensure!(
            run.owner.session_id() == self.session_id,
            "check event crosses timeline sessions"
        );
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        let base_revision = self.revision;
        let mut operation = Vec::new();
        if run.state != crate::checks::CheckState::Running {
            if let Some(owner) = run.owner.exchange_id() {
                if let Some(location) = self.exchange_owner.get(owner) {
                    let index = location.entry;
                    if let Some(exchange) =
                        location.exchange_mut(&mut self.entry_list[index], owner)
                        && exchange.record_check(run.clone())?
                    {
                        let mut entry = self.entry_change(index);
                        entry.changed_exchange = Some(owner.to_owned());
                        operation.push(TimelineOperation::Replace { index, entry });
                    }
                } else if !settled_owner && !self.removed_exchange.contains(owner) {
                    anyhow::bail!("check event owner is absent from the timeline: {}", run.id);
                }
            } else {
                let entry = TimelineEntry::Checks {
                    id: run.id.clone(),

                    created_at_ms: run.started_at_ms,
                    run: (run.clone()).into(),
                };
                let insertion = self
                    .entry_list
                    .iter()
                    .position(|current| current.order_key() > entry.order_key())
                    .unwrap_or(self.entry_list.len());
                let value = crate::codec::to_value(&entry)?;
                self.upsert(entry, value, insertion, &mut operation);
            }
        }
        self.append_check_status(activity, &mut operation)?;
        Ok(self.finish_check_patch(base_revision, operation))
    }

    /// Publish admission queue changes without adding a check result to history.
    pub(crate) fn update_check_queue(
        &mut self,
        activity: Option<crate::checks::CheckStatus>,
    ) -> Result<TimelinePatch> {
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        let base_revision = self.revision;
        let mut operation = Vec::new();
        self.append_check_status(activity, &mut operation)?;
        Ok(self.finish_check_patch(base_revision, operation))
    }

    fn append_check_status(
        &mut self,
        activity: Option<crate::checks::CheckStatus>,
        operation: &mut Vec<TimelineOperation>,
    ) -> Result<()> {
        let status_id = format!("{}:status", self.session_id);
        let previous = match self.entry(&status_id) {
            Some(TimelineEntry::Status {
                id,
                created_at_ms,
                status,
                status_thoughts,
                agents,
                checks,
            }) => Some(TimelineEntry::Status {
                id: id.clone(),
                created_at_ms: *created_at_ms,
                status: status.clone(),
                status_thoughts: *status_thoughts,
                agents: agents.clone(),
                checks: checks.clone(),
            }),
            _ => None,
        };
        if previous.is_some() || activity.is_some() {
            let mut entry = previous.unwrap_or_else(|| TimelineEntry::Status {
                id: status_id,
                created_at_ms: 0,
                status: crate::session::state_machine::SessionPhase::Idle,
                status_thoughts: true,
                agents: Vec::new(),
                checks: None,
            });
            if let TimelineEntry::Status { checks, status, .. } = &mut entry {
                if let Some(run) = activity
                    .as_ref()
                    .and_then(crate::checks::CheckStatus::first_running)
                {
                    // A `Checking` phase reports this run, so the run is its clock. Run progress
                    // reaches only this entry, so without this the heading stayed at `0s` while
                    // the rows beneath it counted up. A run that was still starting becomes
                    // `Checking` here, in the same publication that brings its rows.
                    if let crate::session::state_machine::SessionPhase::Working {
                        activity:
                            phase_activity @ (crate::session::state_machine::WorkflowActivity::Checking
                            | crate::session::state_machine::WorkflowActivity::ChecksStarting),
                        duration_ms,
                        started_at_ms,
                        ..
                    } = status
                    {
                        *phase_activity = crate::session::state_machine::WorkflowActivity::Checking;
                        *duration_ms = run.duration_ms;
                        *started_at_ms = run.started_at_ms;
                    }
                }
                *checks = activity;
            }
            self.retain_check_progress(&mut entry);
            let value = crate::codec::to_value(&entry)?;
            self.upsert(entry, value, self.entry_list.len(), operation);
        }
        Ok(())
    }

    fn finish_check_patch(
        &mut self,
        base_revision: u64,
        operation: Vec<TimelineOperation>,
    ) -> TimelinePatch {
        if !operation.is_empty() {
            self.revision += 1;
        }
        TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation,
        }
    }

    /// Keep the last visible command through preparation and handoff snapshots.
    fn retain_check_progress(&self, entry: &mut TimelineEntry) {
        let TimelineEntry::Status { id, checks, .. } = entry else {
            return;
        };
        if let Some(current) = checks
            && let Some(TimelineEntry::Status {
                checks: Some(previous),
                ..
            }) = self.entry(id)
        {
            current.retain_progress(previous);
        }
    }

    pub fn reconcile(&mut self, next_entry_list: Vec<TimelineEntry>) -> Result<TimelinePatch> {
        self.reconcile_presentation(next_entry_list, false)
    }

    pub(crate) fn reconcile_presentation(
        &mut self,
        mut next_entry_list: Vec<TimelineEntry>,
        document_changed: bool,
    ) -> Result<TimelinePatch> {
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        let base_revision = self.revision;
        for entry in &mut next_entry_list {
            self.retain_check_progress(entry);
        }
        let mut seen = std::collections::HashSet::with_capacity(next_entry_list.len());
        let mut previous_position = Vec::with_capacity(next_entry_list.len());
        let mut pending = vec![false; self.entry_list.len()];
        for entry in &next_entry_list {
            let id = entry.id_ref();
            ensure!(seen.insert(id), "duplicate timeline entry {id}");
            let previous = self.entry_index.get(id).copied();
            if let Some(previous) = previous {
                pending[previous] = true;
            }
            previous_position.push(previous);
        }

        // A retained entry stays in place if it is the first unconsumed source entry.
        // Remove moved and retired entries in descending order before inserting their replacements.
        let mut retained = vec![false; self.entry_list.len()];
        let mut cursor = 0;
        for &previous in previous_position.iter().flatten() {
            while cursor < pending.len() && !pending[cursor] {
                cursor += 1;
            }
            retained[previous] = previous == cursor;
            pending[previous] = false;
        }

        let mut operation = Vec::new();
        for (index, keep) in retained.iter().copied().enumerate().rev() {
            if !keep {
                operation.push(TimelineOperation::Remove {
                    index,
                    id: self.entry_list[index].id(),
                });
            }
        }

        let mut next_value_list = Vec::with_capacity(next_entry_list.len());
        for (index, next_entry) in next_entry_list.iter().enumerate() {
            let value = entry_update_value(next_entry)?;
            if let Some(previous) = previous_position[index].filter(|&previous| retained[previous])
            {
                let current = &self.entry_list[previous];
                let same = if !value.is_null() && !self.value_list[previous].is_null() {
                    self.value_list[previous] == value
                } else {
                    match (current, next_entry) {
                        (
                            TimelineEntry::Exchange {
                                exchange: before,
                                agent_by_id: old,
                                ..
                            },
                            TimelineEntry::Exchange {
                                exchange: after,
                                agent_by_id: new,
                                ..
                            },
                        ) if old.is_empty() && new.is_empty() => {
                            current.created_at_ms() == next_entry.created_at_ms()
                                && before.projected_json_eq(after)?
                        }
                        _ => crate::codec::json_eq(current, next_entry)?,
                    }
                };
                if !same {
                    operation.push(TimelineOperation::Replace {
                        index,
                        entry: next_entry.into(),
                    });
                }
            } else {
                operation.push(TimelineOperation::Insert {
                    index,
                    entry: next_entry.into(),
                });
            }
            next_value_list.push(value);
        }

        // Install the recovered runtime state even when the visible revision is unchanged.
        self.value_list = next_value_list;
        self.entry_list = next_entry_list;
        if document_changed || !operation.is_empty() {
            self.revision += 1;
        }
        if !operation.is_empty() {
            let old_owner = std::mem::take(&mut self.exchange_owner);
            self.reindex();
            self.removed_exchange.extend(
                old_owner
                    .into_keys()
                    .filter(|owner| !self.exchange_owner.contains_key(owner)),
            );
        }
        if self
            .latest_completed
            .as_ref()
            .is_some_and(|exchange| self.exchange_owner.contains_key(&exchange.id))
        {
            self.latest_completed = None;
        }
        Ok(TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation,
        })
    }
}

fn prepare_usage_candidate(
    exchange: &crate::exchange::Exchange,
    turn: &crate::turn::Turn,
    report: &forge_provider_api::TurnUsageReport,
) -> Option<crate::exchange::RetainedUsage> {
    let mutation = exchange
        .metrics
        .prepare_usage_report(turn.provider(), report)
        .ok()?;
    Some(crate::exchange::RetainedUsage {
        exchange_id: exchange.id.clone(),
        turn_id: turn.id().to_owned(),
        turn_count: exchange.turn.len(),
        fingerprint: exchange.metrics.accounting_fingerprint(),
        mutation,
    })
}

fn observed_turn_at_predecessor<'exchange>(
    exchange: &'exchange crate::exchange::Exchange,
    address: &crate::provider::TurnAddress,
    source_count: usize,
    source_predecessor: Option<&str>,
    item_count: usize,
) -> Option<&'exchange crate::turn::Turn> {
    if exchange.source_node_count() != source_count
        || source_count
            .checked_sub(1)
            .and_then(|position| exchange.source_node(position))
            .map(crate::exchange::ExchangeNode::id)
            != source_predecessor
    {
        return None;
    }
    exchange
        .turn_by_address(address)
        .filter(|turn| turn.items().len() == item_count)
}

fn ticking(entry: &TimelineEntry) -> bool {
    match entry {
        TimelineEntry::Exchange {
            exchange,
            agent_by_id,
            ..
        } => {
            !exchange.is_finished()
                && (crate::buffer::projection::heading_clock_runs(exchange)
                    || exchange.tool_counter.running != 0)
                || agent_by_id.values().any(ticking)
        }
        TimelineEntry::AgentLifecycle {
            run,
            exchange,
            agent,
            ..
        } => {
            matches!(
                run.state,
                crate::agent::AgentState::Starting | crate::agent::AgentState::Closing
            ) || exchange.iter().any(|exchange| {
                !exchange.is_finished()
                    && (crate::buffer::projection::heading_clock_runs(exchange)
                        || exchange.tool_counter.running != 0)
            }) || agent.iter().any(ticking)
        }
        TimelineEntry::ObservedAgent {
            agent, children, ..
        } => {
            agent.availability() == crate::agent::ObservedAgentAvailability::Available
                && agent.exchanges().iter().any(|exchange| {
                    !exchange.is_finished() && exchange.execution_started_at_ms().is_some()
                })
                || children.iter().any(ticking)
        }
        TimelineEntry::Status {
            status,
            checks,
            agents,
            ..
        } => status.ticking() || checks.is_some() || !agents.is_empty(),
        TimelineEntry::Checks { .. } => false,
        _ => false,
    }
}

fn entry_update_value(entry: &TimelineEntry) -> Result<Value> {
    match entry {
        TimelineEntry::Status { .. } | TimelineEntry::Checks { .. } => {
            Ok(crate::codec::to_value(entry)?)
        }
        _ => Ok(Value::Null),
    }
}

#[cfg(test)]
mod test {
    use super::{EntryDetail, TimelineOperation, TimelineStream};
    use crate::timeline::TimelineEntry;
    use anyhow::Context;
    use std::collections::HashMap;

    #[test]
    fn historical_compaction_replaces_one_retained_row_and_preserves_foreground_status()
    -> anyhow::Result<()> {
        use crate::exchange::{
            CompactionPredecessor, ExchangeNode, ExchangeOutcome, ExchangeState,
        };
        use crate::provider::{Compaction, CompactionState};
        use crate::session::state_machine::SessionPhase;
        use crate::storage::RetainedCompaction;

        let mut prior = crate::storage::test::running_exchange("prior-compaction");
        let foreground = crate::storage::test::running_exchange("foreground");
        let mut compaction = Compaction {
            id: "operation".into(),
            thread_id: "thread".into(),
            state: CompactionState::Running,
            manual: false,
            started_at_ms: Some(38),
            completed_at_ms: None,
            result: Default::default(),
        };
        prior.observe_compaction(compaction.clone(), 38);
        prior.finish(ExchangeOutcome::Complete, 40)?;
        let previous = prior.source_node(prior.source_node_count() - 1).unwrap();
        let ExchangeNode::Compaction {
            compaction: retained,
            ..
        } = previous
        else {
            unreachable!("compaction is the last source node");
        };
        let predecessor = CompactionPredecessor::Existing(retained.clone());
        compaction.state = CompactionState::Completed;
        let node = ExchangeNode::observed_compaction(&prior.id, compaction.clone(), 44);
        let tail = node.id().to_owned();
        compaction.id = "new-operation".into();
        let unprojected = ExchangeNode::observed_compaction(&prior.id, compaction, 45);
        let session_id = foreground.session_id.clone();
        let prior_id = prior.id.clone();
        let retained_identity = prior.id.as_ptr();
        let foreground_id = foreground.id.clone();
        let phase = SessionPhase::Compacting {
            started_at_ms: 42,
            turn_waiting: true,
        };
        let entry = |exchange: crate::exchange::Exchange| TimelineEntry::Exchange {
            id: exchange.id.clone(),
            created_at_ms: exchange.created_at_ms,
            exchange: Box::new(exchange),
            agent_by_id: Default::default(),
        };
        let mut stream = TimelineStream::new(session_id.clone());
        stream.initialize(vec![
            entry(prior),
            entry(foreground),
            TimelineEntry::Status {
                id: format!("{session_id}:status"),
                created_at_ms: 42,
                status: phase.clone(),
                status_thoughts: false,
                agents: Vec::new(),
                checks: None,
            },
        ])?;
        let edit = RetainedCompaction {
            exchange_id: prior_id.clone(),
            node,
            predecessor,
        };
        let status_root = (foreground_id.as_str(), ExchangeState::Running);
        let patch = stream
            .update_retained_exchange_compaction(status_root, &edit, None, false)?
            .expect("compatible historical compaction");
        assert!(matches!(
            patch.operation.as_slice(),
            [TimelineOperation::Replace { index: 0, .. }]
        ));
        assert!(
            matches!(&stream.entry_list[2], TimelineEntry::Status { status, .. } if status == &phase)
        );
        let retained = stream.projected_exchange(0, &prior_id).unwrap();
        assert_eq!(retained.id.as_ptr(), retained_identity);
        let compaction = retained.compactions().next().unwrap();
        assert_eq!(compaction.state, CompactionState::Completed);
        assert_eq!(compaction.completed_at_ms, Some(44));
        let revision = stream.revision();
        assert!(
            stream
                .update_retained_exchange_compaction(status_root, &edit, None, false)?
                .expect("duplicate follows the same route")
                .is_empty()
        );
        let mut append = RetainedCompaction {
            exchange_id: prior_id.clone(),
            node: unprojected,
            predecessor: CompactionPredecessor::Tail(Some("stale tail".into())),
        };
        assert!(
            stream
                .update_retained_exchange_compaction(status_root, &append, None, false)?
                .is_none()
        );
        assert_eq!(stream.revision(), revision);
        append.predecessor = CompactionPredecessor::Tail(Some(tail));
        let patch = stream
            .update_retained_exchange_compaction(status_root, &append, None, false)?
            .expect("matched tail admits a late compaction");
        assert!(matches!(
            patch.operation.as_slice(),
            [TimelineOperation::Replace { index: 0, .. }]
        ));
        assert!(
            matches!(&stream.entry_list[2], TimelineEntry::Status { status, .. } if status == &phase)
        );
        let retained = stream.projected_exchange(0, &prior_id).unwrap();
        assert_eq!(retained.compactions().count(), 2);
        Ok(())
    }

    #[test]
    fn idle_root_late_compaction_publishes_lifecycle_and_phase_in_one_revision()
    -> anyhow::Result<()> {
        use crate::exchange::{CompactionPredecessor, ExchangeNode, ExchangeOutcome};
        use crate::provider::{Compaction, CompactionState};
        use crate::session::state_machine::SessionPhase;
        use crate::storage::RetainedCompaction;

        let mut exchange = crate::storage::test::running_exchange("idle-compaction");
        exchange.finish(ExchangeOutcome::Complete, 40)?;
        let status_root = (exchange.id.clone(), exchange.state());
        let session_id = exchange.session_id.clone();
        let mut compaction = Compaction {
            id: "idle-operation".into(),
            thread_id: "thread".into(),
            state: CompactionState::Running,
            manual: false,
            started_at_ms: Some(42),
            completed_at_ms: None,
            result: Default::default(),
        };
        let node = ExchangeNode::observed_compaction(&exchange.id, compaction.clone(), 42);
        let predecessor = CompactionPredecessor::Tail(
            exchange
                .source_node_count()
                .checked_sub(1)
                .and_then(|position| exchange.source_node(position))
                .map(|tail| tail.id().to_owned()),
        );
        let mut stream = TimelineStream::new(session_id.clone());
        stream.initialize(vec![
            TimelineEntry::Exchange {
                id: exchange.id.clone(),
                created_at_ms: exchange.created_at_ms,
                exchange: Box::new(exchange),
                agent_by_id: Default::default(),
            },
            TimelineEntry::Status {
                id: format!("{session_id}:status"),
                created_at_ms: 40,
                status: SessionPhase::Idle,
                status_thoughts: false,
                agents: Vec::new(),
                checks: None,
            },
        ])?;
        let (root, state) = (status_root.0.as_str(), status_root.1);
        let edit = RetainedCompaction {
            exchange_id: root.to_owned(),
            node,
            predecessor,
        };
        let patch = stream
            .update_retained_exchange_compaction(
                (root, state),
                &edit,
                Some(SessionPhase::Idle),
                false,
            )?
            .expect("late compaction has an unchanged source tail");
        assert_eq!(patch.revision, patch.base_revision + 1);
        assert!(matches!(
            patch.operation.as_slice(),
            [
                TimelineOperation::Replace { index: 0, .. },
                TimelineOperation::Replace { index: 1, .. }
            ]
        ));
        assert!(matches!(
            &stream.entry_list[1],
            TimelineEntry::Status {
                status: SessionPhase::Compacting {
                    started_at_ms: 42,
                    turn_waiting: false
                },
                ..
            }
        ));

        compaction.state = CompactionState::Completed;
        let ExchangeNode::Compaction {
            compaction: retained,
            ..
        } = edit.node
        else {
            unreachable!("retained compaction edit must contain a compaction node");
        };
        let edit = RetainedCompaction {
            exchange_id: root.to_owned(),
            node: ExchangeNode::observed_compaction(root, compaction, 48),
            predecessor: CompactionPredecessor::Existing(retained),
        };
        let patch = stream
            .update_retained_exchange_compaction(
                (root, state),
                &edit,
                Some(SessionPhase::Idle),
                false,
            )?
            .expect("completion has an unchanged row predecessor");
        assert_eq!(patch.revision, patch.base_revision + 1);
        assert!(matches!(
            patch.operation.as_slice(),
            [
                TimelineOperation::Replace { index: 0, .. },
                TimelineOperation::Replace { index: 1, .. }
            ]
        ));
        assert!(matches!(
            &stream.entry_list[1],
            TimelineEntry::Status {
                status: SessionPhase::Idle,
                ..
            }
        ));
        let retained = stream
            .projected_exchange(0, root)
            .unwrap()
            .compactions()
            .next()
            .unwrap();
        assert_eq!(retained.state, CompactionState::Completed);
        assert_eq!(retained.completed_at_ms, Some(48));
        Ok(())
    }

    #[test]
    fn recent_responses_follow_message_classification_and_timeline_order() -> anyhow::Result<()> {
        use forge_provider_api::{
            AgentMessageRole, AgentMessageStart, ItemEvent, ItemId, ItemStart,
            MessageClassification, MessageItemEvent, ProviderEvent,
        };

        let message_event = |address: &crate::provider::TurnAddress, event| ProviderEvent::Item {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            item_id: ItemId::new("message").unwrap(),
            event,
        };
        let make = |id: &str, classification| -> anyhow::Result<_> {
            let mut exchange = crate::storage::test::running_exchange(id);
            let address = crate::turn::test_support::address(&exchange, "turn");
            exchange.start_turn(address.clone(), 30)?;
            let scope = address.scope.clone().into();
            exchange.observe_provider_event(
                &scope,
                &message_event(
                    &address,
                    ItemEvent::Started(ItemStart::AgentMessage(AgentMessageStart {
                        text: "Retained text".to_owned().into(),
                        classification,
                    })),
                ),
                40,
            )?;
            Ok(exchange)
        };
        let response = MessageClassification::Known(AgentMessageRole::Response);
        let commentary = MessageClassification::Known(AgentMessageRole::Commentary);
        let unclassified = MessageClassification::Unclassified;
        let entry = |exchange: crate::exchange::Exchange| TimelineEntry::Exchange {
            id: exchange.id.clone(),
            created_at_ms: 0,
            exchange: Box::new(exchange),
            agent_by_id: Default::default(),
        };

        let mut stream = TimelineStream::new("session".into());
        stream.initialize(vec![
            entry(make("older", response)?),
            entry(make("first", response)?),
            entry(make("classify", unclassified)?),
            entry(make("commentary", commentary)?),
            entry(make("active", unclassified)?),
        ])?;
        assert_eq!(
            stream.recent_response_exchanges(None),
            ["active", "first", "older"]
        );
        let mut source = make("classify", unclassified)?;
        let address = crate::turn::test_support::address(&source, "turn");
        let scope = address.scope.clone().into();
        let event = message_event(
            &address,
            ItemEvent::Message {
                event: MessageItemEvent::Classified(response),
            },
        );
        let observed = source.observe_provider_evidence(&scope, &event, 50, Vec::new())?;
        stream
            .update_message(&source, &observed.message.unwrap())?
            .unwrap();
        assert_eq!(
            stream.recent_response_exchanges(None),
            ["active", "classify", "first"]
        );
        Ok(())
    }

    #[test]
    fn task_start_attaches_to_the_retained_exchange() -> anyhow::Result<()> {
        use crate::session::state_machine::SessionPhase;
        use crate::timeline::{SessionEventKind, SessionEventRecord, TimelineEvent, TimelineOwner};

        let mut source = crate::storage::test::running_exchange("task-event");
        let mut projected = crate::storage::test::running_exchange(&source.id);
        source.observe_blocker("agent_wait".into(), true, 35);
        projected.observe_blocker("agent_wait".into(), true, 35);
        let retained = projected.id.as_ptr();
        let status = SessionPhase::Idle;
        let mut stream = TimelineStream::new(source.session_id.clone());
        stream.initialize(vec![
            TimelineEntry::Exchange {
                id: projected.id.clone(),
                created_at_ms: 0,
                exchange: Box::new(projected),
                agent_by_id: Default::default(),
            },
            TimelineEntry::Status {
                id: format!("{}:status", source.session_id),
                created_at_ms: 0,
                status: SessionPhase::Idle,
                status_thoughts: false,
                agents: Vec::new(),
                checks: None,
            },
        ])?;
        let event = SessionEventRecord {
            id: "task-start".into(),
            session_id: source.session_id.clone(),
            owner: TimelineOwner::exchange(&source),
            created_at_ms: 40,
            detail: SessionEventKind::TaskStarted {
                start: crate::exchange::TaskStart {
                    kind: crate::task::TaskKind::Goal,
                    title: "Retained work".into(),
                },
                prompt: "Continue the work".into(),
            },
        };
        source.observe_blocker("agent_wait".into(), false, 40);
        let patch = stream
            .publish_task_start(&source, event.clone(), &status, false)?
            .expect("compatible task-start projection");
        assert!(matches!(
            patch.operation.as_slice(),
            [TimelineOperation::Replace { index: 0, .. }]
        ));
        let projected = stream
            .projected_exchange(0, &source.id)
            .expect("retained exchange");
        assert_eq!(projected.id.as_ptr(), retained);
        crate::timeline::ownership::insert_session_events(
            &mut source,
            [std::sync::Arc::new(TimelineEvent::Session {
                event: Box::new(event),
            })],
        )?;
        assert_eq!(
            crate::codec::to_value(projected)?,
            crate::codec::to_value(&source)?
        );
        Ok(())
    }

    #[test]
    fn history_replacement_moves_loaded_exchange_into_its_retained_slot() -> anyhow::Result<()> {
        use crate::session::state_machine::SessionPhase;

        let current = crate::storage::test::running_exchange("history-replacement");
        let session_id = current.session_id.clone();
        let mut stream = TimelineStream::new(session_id);
        let exchange_id = current.id.clone();
        stream.update_live(Some(current), SessionPhase::Idle, false)?;

        let mut loaded = crate::storage::test::running_exchange("history-replacement");
        loaded.prompt = "recovered committed prompt".into();
        let identity = loaded.id.as_ptr();
        let patch = stream
            .replace_owned_exchange(loaded, SessionPhase::Idle, false, None)?
            .expect("retained recovery owner");
        assert!(!patch.operation.is_empty());
        let retained = stream
            .projected_exchange(0, &exchange_id)
            .expect("exchange slot");
        assert_eq!(retained.id.as_ptr(), identity);
        assert_eq!(retained.prompt, "recovered committed prompt");

        let mut equal_record = crate::storage::test::running_exchange("history-replacement");
        equal_record.prompt = "recovered committed prompt".into();
        equal_record.metrics.user_wait_resume = true;
        equal_record.output_store = Some("retained-output".into());
        let patch = stream
            .replace_owned_exchange(equal_record, SessionPhase::Idle, false, None)?
            .expect("retained runtime overlay");
        assert!(patch.is_empty());
        let retained = stream
            .projected_exchange(0, &exchange_id)
            .expect("exchange slot");
        assert_eq!(retained.id.as_ptr(), identity);
        assert!(retained.metrics.user_wait_resume);
        assert_eq!(
            retained.output_store.as_deref(),
            Some(std::path::Path::new("retained-output"))
        );

        let unknown = crate::storage::test::running_exchange("unresolved-owner");
        assert!(
            stream
                .replace_owned_exchange(unknown, SessionPhase::Idle, false, None)?
                .is_none()
        );
        Ok(())
    }

    #[test]
    fn early_echo_acknowledgement_reclassifies_the_retained_follow_up() -> anyhow::Result<()> {
        use crate::exchange::InputIntent;
        use crate::provider::session_execution::AcceptedInputDelivery;
        use crate::session::state_machine::SessionPhase;
        use crate::turn::test_support;
        use forge_provider_api::{
            AgentMessageRole, ItemEvent, ItemStart, SubmissionId, UserMessageStart,
        };

        let receipt = SubmissionId::try_from("early-echo-receipt".to_owned())?;
        let fixture = || -> anyhow::Result<_> {
            let mut exchange = crate::storage::test::running_exchange("early-ack");
            let address = test_support::address(&exchange, "turn");
            exchange.start_turn(address.clone(), 30)?;
            exchange.observe_event(
                &test_support::message(
                    &address,
                    "answer",
                    Some(AgentMessageRole::Response),
                    "answer",
                ),
                31,
            )?;
            exchange.observe_event(
                &test_support::message_completed(&address, "answer", "answer"),
                32,
            )?;
            exchange.observe_event(
                &test_support::item_event(
                    &address,
                    "echo",
                    ItemEvent::Started(ItemStart::UserMessage(UserMessageStart {
                        text: "follow-up".into(),
                        submission_id: Some(receipt.clone()),
                    })),
                ),
                33,
            )?;
            let anchor = exchange
                .node_list
                .last()
                .context("early echo node")?
                .id()
                .to_owned();
            exchange.observe_event(
                &test_support::message(
                    &address,
                    "later",
                    Some(AgentMessageRole::Commentary),
                    "next work",
                ),
                34,
            )?;
            Ok((exchange, address, anchor))
        };
        let (mut source, address, anchor) = fixture()?;
        assert_eq!(source.follow_up_anchors.get(&anchor), Some(&33));
        let (projected, _, _) = fixture()?;
        let retained = projected.id.as_ptr();
        let later = projected.node_list.last().unwrap().id().as_ptr();
        let mut stream = TimelineStream::new(source.session_id.clone());
        stream.initialize(vec![
            TimelineEntry::Exchange {
                id: projected.id.clone(),
                created_at_ms: projected.created_at_ms,
                exchange: Box::new(projected),
                agent_by_id: HashMap::new(),
            },
            TimelineEntry::Status {
                id: format!("{}:status", source.session_id),
                created_at_ms: 0,
                status: SessionPhase::Idle,
                status_thoughts: false,
                agents: Vec::new(),
                checks: None,
            },
        ])?;

        let prepared = source.prepare_accepted_input(
            &address.scope,
            "follow-up".into(),
            receipt.clone(),
            InputIntent::user_text("follow-up".into()),
            "follow-up".into(),
            AcceptedInputDelivery::Steering,
            35,
        )?;
        let placement = source
            .accepted_input_source_edit(&prepared)
            .context("early echo placement")?
            .committed();
        let prepared_text = prepared.prompt(&source).text.as_ptr();
        let prompt = source.apply_prepared_input(prepared);
        assert_eq!(prompt.follow_up_at_ms, Some(33));
        assert_eq!(prompt.text.as_ptr(), prepared_text);
        let prompt_id = prompt.id.clone();
        let replay = source.prepare_accepted_input(
            &address.scope,
            "different-input-id".into(),
            receipt,
            InputIntent::user_text("follow-up".into()),
            "follow-up".into(),
            AcceptedInputDelivery::Steering,
            36,
        )?;
        assert!(source.accepted_input_source_edit(&replay).is_none());
        let replayed = source.apply_prepared_input(replay);
        assert_eq!(replayed.id, prompt_id);
        assert_eq!(replayed.text.as_ptr(), prepared_text);
        let foreign = test_support::address(&source, "other");
        assert!(
            stream
                .publish_root_input_acceptance(
                    &source,
                    &prompt_id,
                    &foreign.scope,
                    &placement,
                    &SessionPhase::Idle,
                    false,
                )?
                .is_none()
        );
        let patch = stream
            .publish_root_input_acceptance(
                &source,
                &prompt_id,
                &address.scope,
                &placement,
                &SessionPhase::Idle,
                false,
            )?
            .context("retained early echo")?;
        assert!(matches!(
            patch.operation.as_slice(),
            [TimelineOperation::Replace { index: 0, .. }]
        ));
        let target = stream
            .projected_exchange(0, &source.id)
            .context("retained root")?;
        assert_eq!(target.id.as_ptr(), retained);
        assert_eq!(target.node_list.last().unwrap().id().as_ptr(), later);
        assert!(!target.has_content_node(&anchor));
        assert!(!target.follow_up_anchors.contains_key(&anchor));
        assert!(
            target
                .conversation_sections()
                .unwrap()
                .next_back()
                .unwrap()
                .starts_with_input(&prompt_id)
        );
        assert_eq!(
            crate::codec::to_value(&source)?,
            crate::codec::to_value(target)?
        );
        Ok(())
    }

    #[test]
    fn dispatched_acknowledgement_inserts_before_retained_native_output() -> anyhow::Result<()> {
        use crate::exchange::InputIntent;
        use crate::provider::session_execution::AcceptedInputDelivery;
        use crate::session::state_machine::SessionPhase;
        use crate::turn::test_support;
        use forge_provider_api::{AgentMessageRole, SubmissionId};

        let mut source = crate::storage::test::running_exchange("dispatched-ack");
        let address = test_support::address(&source, "turn");
        let mut projected = crate::storage::test::running_exchange(&source.id);
        let output = test_support::message(
            &address,
            "work",
            Some(AgentMessageRole::Commentary),
            "output",
        );
        for exchange in [&mut source, &mut projected] {
            exchange.start_turn(address.clone(), 30)?;
            exchange.observe_event(&output, 31)?;
        }
        let retained = projected.node_list[0].id().as_ptr();
        let mut stream = TimelineStream::new(source.session_id.clone());
        stream.initialize(vec![
            TimelineEntry::Exchange {
                id: projected.id.clone(),
                created_at_ms: projected.created_at_ms,
                exchange: Box::new(projected),
                agent_by_id: HashMap::new(),
            },
            TimelineEntry::Status {
                id: format!("{}:status", source.session_id),
                created_at_ms: 0,
                status: SessionPhase::Idle,
                status_thoughts: false,
                agents: Vec::new(),
                checks: None,
            },
        ])?;
        let prepared = source.prepare_accepted_input(
            &address.scope,
            "prompt".into(),
            SubmissionId::try_from("dispatch-receipt".to_owned())?,
            InputIntent::user_text("prompt".into()),
            "prompt".into(),
            AcceptedInputDelivery::TurnPrompt,
            32,
        )?;
        let placement = source
            .accepted_input_source_edit(&prepared)
            .context("dispatched prompt gap")?
            .committed();
        let prompt_id = source.apply_prepared_input(prepared).id.clone();
        stream
            .publish_root_input_acceptance(
                &source,
                &prompt_id,
                &address.scope,
                &placement,
                &SessionPhase::Idle,
                false,
            )?
            .context("retained middle acknowledgement")?;
        let target = stream
            .projected_exchange(0, &source.id)
            .context("retained root")?;
        assert_eq!(target.node_list[0].id(), "prompt");
        assert_eq!(target.node_list[1].id().as_ptr(), retained);
        assert_eq!(
            crate::codec::to_value(&source)?,
            crate::codec::to_value(target)?
        );
        Ok(())
    }

    #[test]
    fn check_delivery_only_publishes_when_it_changes_response_eligibility() -> anyhow::Result<()> {
        use crate::exchange::InputIntent;
        use crate::provider::session_execution::AcceptedInputDelivery;
        use crate::session::state_machine::SessionPhase;
        use crate::turn::test_support;
        use forge_provider_api::{
            AgentMessageRole, SubmissionId,
            forge::{CheckResult, CheckResultState},
        };

        for complete in [false, true] {
            let mut source = crate::storage::test::running_exchange("check-delivery");
            let address = test_support::address(&source, "turn");
            source.start_turn(address.clone(), 30)?;
            let crate::provider::HarnessEvent::Native { scope, event, .. } = test_support::message(
                &address,
                "answer",
                Some(AgentMessageRole::Response),
                "Ready",
            ) else {
                unreachable!()
            };
            source.observe_provider_evidence(&scope, &event, 31, vec!["build".into()])?;
            assert!(source.response().is_none());
            let projected: crate::exchange::Exchange =
                serde_json::from_value(serde_json::to_value(&source)?)?;
            let node_pointer = projected.node_list[0].id().as_ptr();
            let mut stream = TimelineStream::new(source.session_id.clone());
            stream.initialize(vec![
                TimelineEntry::Exchange {
                    id: projected.id.clone(),
                    created_at_ms: projected.created_at_ms,
                    exchange: Box::new(projected),
                    agent_by_id: HashMap::new(),
                },
                TimelineEntry::Status {
                    id: format!("{}:status", source.session_id),
                    created_at_ms: 0,
                    status: SessionPhase::Idle,
                    status_thoughts: false,
                    agents: Vec::new(),
                    checks: None,
                },
            ])?;
            let revision = stream.revision();
            let prepared = source.prepare_accepted_input(
                &address.scope,
                "results".into(),
                SubmissionId::try_from("results-receipt")?,
                InputIntent::User {
                    content: crate::input::UserInputContent::CheckResult {
                        result: Box::new(CheckResult {
                            run_id: "build".into(),
                            exchange_id: source.id.clone(),
                            state: CheckResultState::Failed,
                            complete,
                            checks: Vec::new(),
                        }),
                        additional_results: Vec::new(),
                    },
                },
                "Build results".into(),
                AcceptedInputDelivery::TurnPrompt,
                32,
            )?;
            let placement = source
                .accepted_input_source_edit(&prepared)
                .context("result position")?
                .committed();
            let prompt_id = source.apply_prepared_input(prepared).id.clone();
            let patch = stream
                .publish_root_input_acceptance(
                    &source,
                    &prompt_id,
                    &address.scope,
                    &placement,
                    &SessionPhase::Idle,
                    false,
                )?
                .context("addressed check result")?;
            assert_eq!(patch.operation.len(), usize::from(complete));
            assert_eq!(stream.revision(), revision + u64::from(complete));
            let target = stream
                .projected_exchange(0, &source.id)
                .context("retained root")?;
            assert_eq!(target.node_list[1].id().as_ptr(), node_pointer);
            assert_eq!(target.response().is_some(), complete);
            assert_eq!(
                crate::codec::to_value(&source)?,
                crate::codec::to_value(target)?
            );
        }
        Ok(())
    }

    #[test]
    fn native_input_projection_retains_follow_up_and_restart_order() -> anyhow::Result<()> {
        use crate::exchange::InputIntent;
        use crate::session::state_machine::SessionPhase;
        use crate::turn::test_support;
        use anyhow::Context;
        use forge_provider_api::{
            AgentMessageRole, ItemEvent, ItemStart, SubmissionId, UserMessageStart,
        };

        let mut source = crate::storage::test::running_exchange("native-steering");
        let mut projected = crate::storage::test::running_exchange(&source.id);
        let address = test_support::address(&source, "turn");
        let receipt = SubmissionId::try_from("new-receipt".to_owned())?;
        for exchange in [&mut source, &mut projected] {
            exchange.start_turn(address.clone(), 30)?;
            for (id, submission) in [
                ("moved", receipt.clone()),
                (
                    "restarted",
                    SubmissionId::try_from("old-receipt".to_owned())?,
                ),
            ] {
                exchange.append_acknowledged_input(
                    &address.scope,
                    Some(id.into()),
                    Some(submission),
                    InputIntent::user_text(id.into()),
                    id.into(),
                    32,
                )?;
            }
            exchange.bind_restarted_steering("restarted", receipt.clone())?;
            exchange.observe_event(
                &test_support::message(
                    &address,
                    "response",
                    Some(AgentMessageRole::Response),
                    "answer",
                ),
                33,
            )?;
            exchange.observe_event(
                &test_support::message_completed(&address, "response", "answer"),
                34,
            )?;
        }
        let retained = projected.id.as_ptr();
        let mut stream = TimelineStream::new(source.session_id.clone());
        stream.initialize(vec![
            TimelineEntry::Exchange {
                id: projected.id.clone(),
                created_at_ms: projected.created_at_ms,
                exchange: Box::new(projected),
                agent_by_id: Default::default(),
            },
            TimelineEntry::Status {
                id: format!("{}:status", source.session_id),
                created_at_ms: 0,
                status: SessionPhase::Idle,
                status_thoughts: false,
                agents: Vec::new(),
                checks: None,
            },
        ])?;

        let crate::provider::HarnessEvent::Native { scope, event, .. } = test_support::item_event(
            &address,
            "echo",
            ItemEvent::Started(ItemStart::UserMessage(UserMessageStart {
                text: "moved".into(),
                submission_id: Some(receipt),
            })),
        ) else {
            unreachable!("native user fixture");
        };
        let observed = source.observe_provider_evidence(&scope, &event, 35, Vec::new())?;
        let update = observed.message.context("accepted native user item")?;
        let edit = observed.native_input.context("accepted steering move")?;
        let patch = stream
            .update_root_native_input(&source, &update, &edit, &SessionPhase::Idle, false)?
            .context("compatible steering edit")?;
        let [TimelineOperation::Replace { entry, .. }] = patch.operation.as_slice() else {
            anyhow::bail!("expected one steering replacement");
        };
        let consumed = entry
            .consumed_inputs
            .as_ref()
            .context("consumed staging rows")?;
        assert_eq!(consumed.ids, ["restarted", "moved"]);
        let target = stream
            .projected_exchange(0, &source.id)
            .context("retained root")?;
        assert_eq!(target.id.as_ptr(), retained);
        assert!(target.awaiting_inputs().next().is_none());
        assert_eq!(target.node_list.last().unwrap().id(), "moved");
        assert!(
            target
                .conversation_sections()
                .unwrap()
                .next_back()
                .unwrap()
                .starts_with_input("moved")
        );
        assert_eq!(
            crate::codec::to_value(&source)?,
            crate::codec::to_value(target)?
        );
        Ok(())
    }

    #[test]
    fn checklist_publication_checks_revision_and_keeps_the_retained_exchange() -> anyhow::Result<()>
    {
        use crate::session::state_machine::SessionPhase;
        use anyhow::Context;

        let mut source = crate::storage::test::running_exchange("retained-checklist");
        let mut projected = crate::storage::test::running_exchange(&source.id);
        let address = crate::turn::test_support::address(&source, "turn");
        source.start_turn(address.clone(), 30)?;
        projected.start_turn(address.clone(), 30)?;
        let retained = projected.id.as_ptr();
        let mut stream = TimelineStream::new(source.session_id.clone());
        stream.initialize(vec![
            TimelineEntry::Exchange {
                id: projected.id.clone(),
                created_at_ms: projected.created_at_ms,
                exchange: Box::new(projected),
                agent_by_id: Default::default(),
            },
            TimelineEntry::Status {
                id: format!("{}:status", source.session_id),
                created_at_ms: 0,
                status: SessionPhase::Idle,
                status_thoughts: false,
                agents: Vec::new(),
                checks: None,
            },
        ])?;
        source.checklist = Some(crate::exchange::ChecklistSnapshot {
            revision: 1,
            scope_id: "step".into(),
            ..Default::default()
        });
        source.metrics.observe_elapsed(25);
        let status = Some((&SessionPhase::Idle, false));
        assert!(
            stream
                .update_exchange_checklist(&source, &address, Some(0), None, status)?
                .is_none()
        );
        let patch = stream
            .update_exchange_checklist(&source, &address, None, None, status)?
            .context("empty checklist receipt")?;
        assert!(patch.is_empty());
        let checklist = source.checklist.as_mut().unwrap();
        checklist.revision = 2;
        checklist.current.push(crate::exchange::ChecklistItem {
            id: "step".into(),
            provider_id: None,
            title: "First step".into(),
            priority: None,
            status: crate::provider::ChecklistStatus::Pending,
            provider_ordinal: 0,
            attributed: false,
        });
        let patch = stream
            .update_exchange_checklist(&source, &address, Some(1), None, status)?
            .context("visible checklist patch")?;
        assert!(matches!(
            patch.operation.as_slice(),
            [TimelineOperation::Replace { index: 0, .. }]
        ));
        let checklist = source.checklist.as_mut().unwrap();
        checklist.revision = 3;
        checklist.current[0].attributed = true;
        let update = stream
            .update_exchange_checklist(&source, &address, Some(2), None, status)?
            .context("attribution-only checklist receipt")?;
        assert!(update.is_empty());
        assert_eq!(update.revision, patch.revision);

        let item_id = forge_provider_api::ItemId::new("checklist-tool")?;
        let started = forge_provider_api::ItemEvent::Started(
            forge_provider_api::ItemStart::CommandExecution(forge_provider_api::ToolDescriptor {
                name: "exec".into(),
                title: "Run a checklist step".into(),
                semantics: Default::default(),
                arguments: forge_provider_api::InspectableArguments::new(serde_json::Value::Null),
            }),
        );
        let lifecycle = source
            .observe_provider_evidence(
                &address.scope.clone().into(),
                &forge_provider_api::ProviderEvent::Item {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                    item_id: item_id.clone(),
                    event: started,
                },
                40,
                Vec::new(),
            )?
            .tool_lifecycle
            .context("tool admission")?;
        let turn_id = source
            .turn
            .last()
            .context("running checklist turn")?
            .id()
            .to_owned();
        assert!(source.attribute_tool(&turn_id, &item_id, "step")?);
        let patch = stream
            .update_exchange_checklist(&source, &address, Some(3), Some(&lifecycle), status)?
            .context("compound tool attribution")?;
        assert!(
            matches!(patch.operation.as_slice(), [TimelineOperation::ToolLifecycle { call, .. }] if call == &lifecycle.call)
        );

        let target = stream
            .projected_exchange(0, &source.id)
            .context("retained checklist exchange")?;
        assert_eq!(target.id.as_ptr(), retained);
        assert_eq!(target.checklist, source.checklist);
        assert_eq!(
            target.metrics.observed_elapsed_ms,
            source.metrics.observed_elapsed_ms
        );
        let (_, tool, _) = target
            .tool_history_record(&lifecycle.call)
            .context("retained attributed tool")?;
        assert_eq!(tool.checklist_item_id.as_deref(), Some("step"));
        Ok(())
    }

    #[test]
    fn root_status_publication_keeps_the_retained_exchange() -> anyhow::Result<()> {
        use crate::session::state_machine::SessionPhase;

        let mut source = crate::storage::test::running_exchange("root-status");
        let projected = crate::storage::test::running_exchange(&source.id);
        let retained = projected.id.as_ptr();
        let mut stream = TimelineStream::new(source.session_id.clone());
        stream.initialize(vec![
            TimelineEntry::Exchange {
                id: projected.id.clone(),
                created_at_ms: projected.created_at_ms,
                exchange: Box::new(projected),
                agent_by_id: Default::default(),
            },
            TimelineEntry::Status {
                id: format!("{}:status", source.session_id),
                created_at_ms: 0,
                status: SessionPhase::WaitingForAgent { agent_count: 2 },
                status_thoughts: false,
                agents: Vec::new(),
                checks: None,
            },
        ])?;

        let status = SessionPhase::WaitingForAgent { agent_count: 1 };
        let patch = stream
            .publish_root_status(&source, &status, false)?
            .expect("retained root");
        assert!(matches!(
            patch.operation.as_slice(),
            [TimelineOperation::Replace { index: 1, .. }]
        ));
        assert_eq!(
            stream
                .projected_exchange(0, &source.id)
                .unwrap()
                .id
                .as_ptr(),
            retained
        );
        let replay = stream
            .publish_root_status(&source, &status, false)?
            .expect("retained root");
        assert!(replay.operation.is_empty());
        assert_eq!(replay.revision, patch.revision);

        source.finish(crate::exchange::ExchangeOutcome::Complete, 40)?;
        assert!(
            stream
                .publish_root_status(&source, &status, false)?
                .is_none()
        );
        Ok(())
    }

    #[test]
    fn ordinary_resume_rebinds_steering_on_the_retained_root() -> anyhow::Result<()> {
        use crate::exchange::InputIntent;
        use crate::session::state_machine::SessionPhase;
        use crate::turn::test_support;
        use anyhow::Context;
        use forge_provider_api::{ItemEvent, ItemStart, SubmissionId, UserMessageStart};

        let mut source = crate::storage::test::running_exchange("resumed-root");
        let mut projected = crate::storage::test::running_exchange(&source.id);
        let first = test_support::address(&source, "first");
        for exchange in [&mut source, &mut projected] {
            exchange.resume(10)?;
            exchange.start_turn(first.clone(), 10)?;
            exchange.append_acknowledged_input(
                &first.scope,
                Some("steer".into()),
                Some(SubmissionId::try_from("previous-steer")?),
                InputIntent::user_text("Please include the test".into()),
                "Please include the test".into(),
                20,
            )?;
            exchange.pause_for_restart(40)?;
        }
        let submission = SubmissionId::try_from("resume-submission")?;
        let previous =
            super::ExchangeResumePredecessor::capture(&source, ["steer"].into_iter(), &submission);
        let retained = projected.id.as_ptr();
        let retained_row = projected
            .input_node("steer")
            .context("retained steer")?
            .id
            .as_ptr();
        let mut stream = TimelineStream::new(source.session_id.clone());
        stream.initialize(vec![
            TimelineEntry::Exchange {
                id: projected.id.clone(),
                created_at_ms: projected.created_at_ms,
                exchange: Box::new(projected),
                agent_by_id: Default::default(),
            },
            TimelineEntry::Status {
                id: format!("{}:status", source.session_id),
                created_at_ms: 0,
                status: SessionPhase::Idle,
                status_thoughts: false,
                agents: Vec::new(),
                checks: None,
            },
        ])?;
        source.resume(60)?;
        source.bind_restarted_steering("steer", submission.clone())?;
        let status = SessionPhase::resolve_status(None, None, Some(&source));
        let revision = stream.revision();
        source.input_message_id = Some("different-input".into());
        assert!(
            stream
                .resume_root_exchange(&source, &previous, &status, false)?
                .is_none()
        );
        assert_eq!(stream.revision(), revision);
        assert!(
            stream
                .projected_exchange(0, &source.id)
                .unwrap()
                .input_node("steer")
                .unwrap()
                .restarted_submission
                .is_none()
        );
        source.input_message_id = None;

        let patch = stream
            .resume_root_exchange(&source, &previous, &status, false)?
            .context("retained ordinary resume")?;
        assert!(matches!(patch.operation.as_slice(), [
            TimelineOperation::Replace { index: 0, entry },
            TimelineOperation::Replace { index: 1, .. },
        ] if entry.changed_exchange.as_deref() == Some(source.id.as_str())));
        let next_submission = SubmissionId::try_from("new-restart-receipt")?;
        let previous = super::ExchangeResumePredecessor::capture(
            &source,
            ["steer"].into_iter(),
            &next_submission,
        );
        source.bind_restarted_steering("steer", next_submission.clone())?;
        let before = stream.revision();
        let patch = stream
            .resume_root_exchange(&source, &previous, &status, false)?
            .context("retained receipt-only resume")?;
        assert!(patch.is_empty());
        assert_eq!(stream.revision(), before);
        let TimelineEntry::Exchange { exchange, .. } = &mut stream.entry_list[0] else {
            unreachable!("retained root");
        };
        assert_eq!(exchange.id.as_ptr(), retained);
        assert_eq!(
            exchange.input_node("steer").unwrap().id.as_ptr(),
            retained_row
        );
        assert_eq!(
            crate::codec::to_value(exchange.as_ref())?,
            crate::codec::to_value(&source)?
        );
        let second = test_support::address(exchange, "second");
        exchange.start_turn(second.clone(), 60)?;
        exchange.observe_event(
            &test_support::item_event(
                &second,
                "echo",
                ItemEvent::Started(ItemStart::UserMessage(UserMessageStart {
                    text: "resumed".into(),
                    submission_id: Some(next_submission),
                })),
            ),
            61,
        )?;
        let input = exchange.input_node("steer").unwrap();
        assert!(input.consumption.is_consumed());
        assert!(input.restarted_submission.is_none());
        Ok(())
    }

    #[test]
    fn ordinary_root_opening_moves_into_its_exact_timeline_owner() -> anyhow::Result<()> {
        use crate::exchange::{ExchangeOpening, ExchangeOutcome};
        use crate::session::state_machine::SessionPhase;

        let mut prior = crate::storage::test::running_exchange("prior");
        prior.finish(ExchangeOutcome::Complete, 40)?;
        let prior_identity = prior.id.as_ptr();
        let session_id = prior.session_id.clone();
        let mut stream = TimelineStream::new(session_id.clone());
        stream.initialize(vec![
            TimelineEntry::Exchange {
                id: prior.id.clone(),
                created_at_ms: prior.created_at_ms,
                exchange: Box::new(prior),
                agent_by_id: Default::default(),
            },
            TimelineEntry::Status {
                id: format!("{session_id}:status"),
                created_at_ms: 0,
                status: SessionPhase::Idle,
                status_thoughts: false,
                agents: Vec::new(),
                checks: None,
            },
        ])?;

        let mut synthetic = crate::storage::test::running_exchange("synthetic");
        synthetic.ordinal = 2;
        synthetic.opening = ExchangeOpening::task_continuation("Continue the task");
        let status = SessionPhase::resolve_status(None, None, Some(&synthetic));
        let revision = stream.revision();
        assert!(
            stream
                .admit_root_exchange(synthetic, &status, false)?
                .is_none()
        );
        assert_eq!(stream.revision(), revision);

        let mut fresh = crate::storage::test::running_exchange("fresh");
        fresh.ordinal = 2;
        fresh.input_message_id = Some("input".into());
        fresh.prompt = "Check the opening".into();
        fresh.opening = ExchangeOpening::user_text(fresh.prompt.clone());
        let status = SessionPhase::resolve_status(None, None, Some(&fresh));
        let expected = crate::codec::to_value(&fresh)?;
        let fresh_identity = fresh.id.as_ptr();
        let patch = stream
            .admit_root_exchange(fresh, &status, false)?
            .expect("compatible ordinary root");
        assert_eq!(patch.base_revision, revision);
        assert!(matches!(
            patch.operation.as_slice(),
            [
                TimelineOperation::Insert { index: 1, .. },
                TimelineOperation::Replace { index: 2, .. },
            ]
        ));
        assert_eq!(
            stream.projected_exchange(0, "prior").unwrap().id.as_ptr(),
            prior_identity
        );
        let retained = stream
            .projected_exchange(1, "fresh")
            .expect("addressed root");
        assert_eq!(retained.id.as_ptr(), fresh_identity);
        assert_eq!(crate::codec::to_value(retained)?, expected);
        assert_eq!(stream.latest_root_exchange().unwrap().id, "fresh");
        Ok(())
    }

    #[test]
    fn indexed_stream_keeps_active_source_and_only_the_latest_settlement() -> anyhow::Result<()> {
        use crate::exchange::ExchangeOutcome;
        use crate::session::state_machine::SessionPhase;

        let mut stream = TimelineStream::new("session".into());
        assert!(stream.latest_root_exchange().is_none());

        let mut previous = crate::storage::test::running_exchange("previous");
        stream.update_live_with_questions(
            Some(crate::storage::test::running_exchange("previous")),
            SessionPhase::Idle,
            false,
            None,
        )?;
        previous.finish(ExchangeOutcome::Complete, 40)?;
        let patch = stream.settle_indexed_exchange(previous, SessionPhase::Idle, false)?;
        assert_eq!(patch.revision, patch.base_revision + 1);
        assert!(
            matches!(patch.operation.as_slice(), [TimelineOperation::Remove { index: 0, id }] if id == "previous")
        );
        assert!(stream.root_exchanges().next().is_none());
        assert!(stream.latest_completed_exchange("previous").is_some());

        let mut current = crate::storage::test::running_exchange("current");
        current.ordinal = 2;
        let mut live = crate::storage::test::running_exchange("current");
        live.ordinal = current.ordinal;
        stream.update_live_with_questions(Some(live), SessionPhase::Idle, false, None)?;
        assert_eq!(
            stream
                .root_exchanges()
                .map(|exchange| exchange.id.as_str())
                .collect::<Vec<_>>(),
            ["current"]
        );
        assert!(stream.latest_completed_exchange("previous").is_some());

        current.finish(ExchangeOutcome::Complete, 80)?;
        stream.settle_indexed_exchange(current, SessionPhase::Idle, false)?;
        assert!(stream.latest_completed_exchange("previous").is_none());
        assert!(stream.latest_completed_exchange("current").is_some());
        assert!(stream.root_exchanges().next().is_none());

        let resumed = crate::storage::test::running_exchange("current");
        stream.update_live_with_questions(Some(resumed), SessionPhase::Idle, false, None)?;
        assert!(stream.latest_completed_exchange("current").is_none());
        Ok(())
    }

    #[test]
    fn fresh_child_spawn_updates_its_retained_parent_and_queued_status() -> anyhow::Result<()> {
        use crate::agent::Agent;
        use crate::exchange::{Exchange, ExchangeNode, ExchangeState};
        use crate::session::state_machine::SessionPhase;

        let append_child = |parent: &mut Exchange, id: &str| -> anyhow::Result<(Agent, Exchange)> {
            let mut run = Agent::pending(&parent.session_id, id, "Inspect the source", 40);
            run.id = id.to_owned();
            parent.append_delegation(&run.id, "spawn", "Inspect the source", 40)?;
            let Some(ExchangeNode::AgentReference { agent }) = parent.node_list.last() else {
                panic!("spawn did not append its delegation");
            };
            let child = Exchange::delegated(&parent.session_id, agent, 1);
            Ok((run, child))
        };

        let mut source = crate::storage::test::running_exchange("parent");
        let (sibling_run, sibling) = append_child(&mut source, "z-sibling")?;
        let sibling_id = sibling.id.clone();
        let retained_sibling = sibling.id.as_ptr();
        let mut projected = crate::storage::test::running_exchange(&source.id);
        let retained_parent = projected.id.as_ptr();
        projected.append_content_node(source.node_list[0].clone());
        let root = TimelineEntry::Exchange {
            id: projected.id.clone(),
            created_at_ms: 0,
            exchange: Box::new(projected),
            agent_by_id: std::collections::HashMap::from([(
                sibling_run.id.clone(),
                TimelineEntry::AgentLifecycle {
                    id: sibling_run.id.clone(),
                    created_at_ms: sibling_run.created_at_ms,
                    run: Box::new(sibling_run),
                    exchange: vec![sibling],
                    agent: Vec::new(),
                },
            )]),
        };
        let status = SessionPhase::resolve_status(None, None, Some(&source));
        let agents = super::super::running_agents(std::slice::from_ref(&root), false);
        let status_id = format!("{}:status", source.session_id);
        let mut stream = TimelineStream::new(source.session_id.clone());
        stream.initialize(vec![
            root,
            TimelineEntry::Status {
                id: status_id.clone(),
                created_at_ms: 0,
                status: status.clone(),
                status_thoughts: false,
                agents,
                checks: None,
            },
        ])?;

        let (run, child) = append_child(&mut source, "a-spawned")?;
        let child_id = child.id.clone();
        let run_id = run.id.clone();
        let patch = stream
            .publish_child_spawn(&source, run, child, &status, false)?
            .expect("queued child and parent projection match");
        assert!(matches!(
            patch.operation.as_slice(),
            [
                TimelineOperation::Replace { index: 0, .. },
                TimelineOperation::Replace { index: 1, .. },
            ]
        ));
        let parent = stream
            .projected_exchange(0, &source.id)
            .expect("retained parent");
        assert_eq!(parent.id.as_ptr(), retained_parent);
        assert_eq!(parent.source_node_count(), 2);
        assert_eq!(
            stream
                .projected_exchange(0, &sibling_id)
                .unwrap()
                .id
                .as_ptr(),
            retained_sibling
        );
        assert_eq!(
            stream.projected_exchange(0, &child_id).unwrap().state(),
            ExchangeState::Queued
        );
        assert_eq!(
            stream.agent_exchanges(&run_id).unwrap().next().unwrap().id,
            child_id
        );

        let Some(TimelineEntry::Status { agents, .. }) = stream.entry(&status_id) else {
            panic!("status entry missing");
        };
        assert!(agents.iter().all(|agent| agent.starting));
        assert_eq!(
            agents
                .iter()
                .map(|agent| agent.exchange_id.as_str())
                .collect::<Vec<_>>(),
            [child_id.as_str(), sibling_id.as_str()]
        );
        assert_eq!(
            crate::codec::to_value(agents)?,
            crate::codec::to_value(&super::super::running_agents(stream.entry_list(), false))?
        );
        Ok(())
    }

    #[test]
    fn managed_child_settlement_preserves_retained_owners_and_rejects_stale_clocks()
    -> anyhow::Result<()> {
        use crate::agent::AgentState;
        use crate::exchange::ExchangeOutcome;
        use crate::session::state_machine::SessionPhase;
        use crate::tools::lsp::HostFileChange;
        use forge_provider_api::{control::ToolCallId, turn::TurnCompletionReason};

        let mut entry = crate::buffer::projection::tests::delegating_exchange(
            &["finishing", "sibling"],
            &[None, None],
        )?;
        let TimelineEntry::Exchange {
            exchange: root,
            agent_by_id,
            ..
        } = &mut entry
        else {
            unreachable!("delegation fixture has a root exchange");
        };
        let root_identity = root.id.as_ptr();
        let TimelineEntry::AgentLifecycle { run, exchange, .. } =
            agent_by_id.get_mut("child-0").unwrap()
        else {
            unreachable!("delegation fixture has a managed child");
        };
        let retained = &mut exchange[0];
        retained.agent_id.clone_from(&run.id);
        let retained_identity = retained.id.as_ptr();
        let mut committed_run = run.as_ref().clone();
        committed_run.state = AgentState::Ready;
        committed_run.updated_at_ms = 90;
        let mut source = crate::storage::test::running_exchange(&retained.id);
        source.agent_id.clone_from(&retained.agent_id);
        source.created_at_ms = retained.created_at_ms;
        let address = crate::turn::test_support::address(&source, "terminal");
        let completion = crate::turn::test_support::completed_event(
            &address,
            crate::turn::TurnOutcome::Completed {
                stop_reason: TurnCompletionReason::Normal,
            },
            50,
        );
        for exchange in [retained, &mut source] {
            exchange.start_turn(address.clone(), 40)?;
            exchange.observe_event(&completion, 51)?;
        }
        let status_id = format!("{}:status", source.session_id);
        let phase = SessionPhase::WaitingForAgent { agent_count: 2 };
        let status = TimelineEntry::Status {
            id: status_id.clone(),
            created_at_ms: 0,
            status: phase.clone(),
            status_thoughts: false,
            agents: super::super::running_agents(std::slice::from_ref(&entry), false),
            checks: None,
        };
        let mut stream = TimelineStream::new(source.session_id.clone());
        stream.initialize(vec![entry, status])?;
        let completion_change = HostFileChange {
            reservation: None,
            scope: address.scope.clone(),
            call_id: ToolCallId::new("completion-file-change")?,
            native_item_id: None,
            changes: Default::default(),
        };
        let mut edits = Vec::new();
        assert!(
            source.commit_host_file_change(&completion_change, |_, edit| {
                edits.push(edit);
                Ok(())
            })?
        );
        let receipt = source.commit_finish(ExchangeOutcome::Complete, 90, |source, receipt| {
            Ok(receipt
                .expect("ordinary managed completion")
                .child_projection(source, 0, edits, None))
        })?;
        let TimelineEntry::Status { agents, .. } = &mut stream.entry_list[1] else {
            unreachable!("retained status");
        };
        let agent = agents
            .iter_mut()
            .find(|agent| agent.exchange_id == source.id)
            .unwrap();
        let retained_clock = agent.clock;
        agent.clock.pause(70);
        assert_ne!(agent.clock, retained_clock);
        assert!(
            stream
                .settle_retained_child(&source, &committed_run, &receipt, false, None)?
                .is_none()
        );
        let retained = stream.projected_exchange(0, &source.id).unwrap();
        assert!(!retained.is_finished());
        assert!(retained.host_file_changes.is_empty());
        let TimelineEntry::Status { agents, .. } = &mut stream.entry_list[1] else {
            unreachable!("retained status");
        };
        agents
            .iter_mut()
            .find(|agent| agent.exchange_id == source.id)
            .unwrap()
            .clock = retained_clock;
        assert!(
            stream
                .settle_retained_child(&source, &committed_run, &receipt, false, Some(0))?
                .is_none()
        );
        let patch = stream
            .settle_retained_child(&source, &committed_run, &receipt, false, None)?
            .expect("matched child predecessor");
        assert!(matches!(patch.operation.as_slice(), [
            TimelineOperation::Replace { index: 0, entry },
            TimelineOperation::Replace { index: 1, .. },
        ] if entry.changed_exchange.as_deref() == Some(source.id.as_str())));
        let retained = stream.projected_exchange(0, &source.id).unwrap();
        assert_eq!(retained.id.as_ptr(), retained_identity);
        assert_eq!(
            crate::codec::to_value(retained)?,
            crate::codec::to_value(&source)?
        );
        assert_eq!(retained.elapsed(9_000), retained.elapsed(90));
        let TimelineEntry::Exchange {
            exchange,
            agent_by_id,
            ..
        } = &stream.entry_list[0]
        else {
            unreachable!("retained parent");
        };
        assert_eq!(exchange.id.as_ptr(), root_identity);
        let TimelineEntry::AgentLifecycle { run, .. } = &agent_by_id["child-0"] else {
            unreachable!("retained run");
        };
        assert_eq!(run.state, AgentState::Ready);
        let Some(TimelineEntry::Status { agents, status, .. }) = stream.entry(&status_id) else {
            unreachable!("retained status");
        };
        assert_eq!(status, &phase);
        assert_eq!(agents.len(), 1);
        assert_ne!(agents[0].exchange_id, source.id);
        Ok(())
    }

    #[test]
    fn live_plan_submission_appends_source_rows_and_lifecycle_to_retained_exchange()
    -> anyhow::Result<()> {
        use crate::exchange::{ArtifactChange, ExchangeNode, PlanCommentResolution};
        use crate::plan::{ExchangeAnchor, PlanLifecycleKind, PlanLifecycleRecord};
        use crate::session::state_machine::SessionPhase;
        use std::sync::Arc;

        let artifact = |id: &str| ExchangeNode::ArtifactChange {
            change: ArtifactChange {
                id: id.into(),
                path: "plan.md".into(),
                revision_request: false,
                diff_text: String::new(),
                declaration: None,
                created_at_ms: 30,
            },
        };
        let lifecycle =
            |source: &crate::exchange::Exchange, id: &str, kind, time| PlanLifecycleRecord {
                title: "Plan".into(),
                anchor: Some(ExchangeAnchor::capture(source)),
                id: id.into(),
                session_id: source.session_id.clone(),
                plan_id: "plan".into(),
                kind,
                model_revision: 2,
                user_revision: 1,
                overall_comment: None,
                annotation: Vec::new(),
                question: None,
                answer: None,
                created_at_ms: time,
            };

        let mut source = crate::storage::test::running_exchange("plan-exchange");
        source.append_content_node(artifact("older-artifact"));
        let source_start = source.source_node_count();
        let mut projected = crate::storage::test::running_exchange(&source.id);
        projected.append_content_node(artifact("older-artifact"));
        let retained_id = projected.id.as_ptr();
        let (_, earlier) = super::super::planning::lifecycle_event(
            lifecycle(&source, "earlier-plan", PlanLifecycleKind::Created, 30),
            "",
        )
        .expect("earlier lifecycle has an exchange owner");
        let earlier = Arc::new(earlier);
        projected.append_projected_plan_event(Arc::clone(&earlier));
        let mut stream = TimelineStream::new(source.session_id.clone());
        stream.initialize(vec![
            TimelineEntry::Exchange {
                id: projected.id.clone(),
                created_at_ms: 0,
                exchange: Box::new(projected),
                agent_by_id: Default::default(),
            },
            TimelineEntry::Status {
                id: format!("{}:status", source.session_id),
                created_at_ms: 0,
                status: SessionPhase::Idle,
                status_thoughts: false,
                agents: Vec::new(),
                checks: None,
            },
        ])?;
        source.append_content_node(ExchangeNode::PlanCommentResolution {
            resolution: PlanCommentResolution {
                id: "comments".into(),
                annotation: Vec::new(),
                created_at_ms: 40,
            },
        });
        source.append_content_node(artifact("new-artifact"));
        let submitted = lifecycle(&source, "submitted", PlanLifecycleKind::RevisionCreated, 41);
        let status = SessionPhase::resolve_status(None, None, Some(&source));
        let patch = stream
            .publish_plan_submission(&source, source_start, submitted.clone(), &status, false)?
            .expect("compatible submission at the source tail");
        assert!(matches!(
            patch.operation.first(),
            Some(TimelineOperation::Replace { index: 0, .. })
        ));

        let projected = stream
            .projected_exchange(0, &source.id)
            .expect("retained exchange");
        assert_eq!(projected.id.as_ptr(), retained_id);
        assert_eq!(projected.source_node_count(), 3);
        assert!(matches!(&projected.node_list[1],
            ExchangeNode::PlanEvent { event } if Arc::ptr_eq(event, &earlier)));
        assert_eq!(
            projected
                .node_list
                .iter()
                .map(ExchangeNode::id)
                .collect::<Vec<_>>(),
            [
                "older-artifact",
                "earlier-plan",
                "comments",
                "new-artifact",
                "submitted"
            ]
        );
        assert!(
            stream
                .publish_plan_submission(&source, source_start, submitted.clone(), &status, false)?
                .is_none()
        );
        let (_, event) = super::super::planning::lifecycle_event(submitted, "")
            .expect("submitted lifecycle has an exchange owner");
        crate::plan::event::insert_events(&mut source, vec![earlier, Arc::new(event)]);
        let projected = stream
            .projected_exchange(0, &source.id)
            .expect("retained exchange");
        assert_eq!(
            crate::codec::to_value(projected)?,
            crate::codec::to_value(&source)?
        );
        Ok(())
    }

    #[test]
    fn execution_review_appends_to_its_retained_exchange() -> anyhow::Result<()> {
        use crate::exchange::{ArtifactChange, ExchangeNode};
        use crate::plan::execution::PlanExecutionLifecycleRecord;
        use crate::plan::{ExchangeAnchor, PlanExecutionLifecycleEvent, PlanExecutionState};
        use crate::session::state_machine::SessionPhase;

        let mut source = crate::storage::test::running_exchange("execution-review");
        let mut projected = crate::storage::test::running_exchange(&source.id);
        let retained_id = projected.id.as_ptr();
        let question = ExchangeNode::projected_question(
            "existing",
            serde_json::from_value(serde_json::json!({"id":"existing","questions":[]}))?,
            None,
        );
        let question_id = question.id().to_owned();
        projected.node_list.push(question);
        projected.reanchor_content();
        let mut stream = TimelineStream::new(source.session_id.clone());
        stream.initialize(vec![
            TimelineEntry::Exchange {
                id: projected.id.clone(),
                created_at_ms: 0,
                exchange: Box::new(projected),
                agent_by_id: Default::default(),
            },
            TimelineEntry::Status {
                id: format!("{}:status", source.session_id),
                created_at_ms: 0,
                status: SessionPhase::Idle,
                status_thoughts: false,
                agents: Vec::new(),
                checks: None,
            },
        ])?;
        let source_start = source.source_node_count();
        source.append_content_node(ExchangeNode::ArtifactChange {
            change: ArtifactChange {
                id: "amendment".into(),
                path: "plan.md".into(),
                diff_text: String::new(),
                created_at_ms: 30,
                revision_request: true,
                declaration: None,
            },
        });
        let lifecycle = PlanExecutionLifecycleRecord {
            anchor: Some(ExchangeAnchor::capture(&source)),
            sequence: 4,
            after_exchange_id: None,
            occurred_at_ms: 31,
            event: PlanExecutionLifecycleEvent::Review {
                title: "Plan revision awaiting review".into(),
                revision: 2,
                state: PlanExecutionState::Active,
            },
        };
        let status = SessionPhase::resolve_status(None, None, Some(&source));
        let revision = stream.revision();
        let mut incompatible = lifecycle.clone();
        incompatible.anchor.as_mut().unwrap().node_count += 1;
        assert!(
            stream
                .publish_execution_review(
                    &source,
                    source_start,
                    "execution",
                    incompatible,
                    &status,
                    false
                )?
                .is_none()
        );
        assert_eq!(stream.revision(), revision);
        let patch = stream
            .publish_execution_review(
                &source,
                source_start,
                "execution",
                lifecycle,
                &status,
                false,
            )?
            .expect("compatible review at the source tail");
        assert!(matches!(patch.operation.first(),
            Some(TimelineOperation::Replace { index: 0, entry })
                if entry.changed_exchange.as_deref() == Some(source.id.as_str())));
        let retained = stream.projected_exchange(0, &source.id).unwrap();
        assert_eq!(retained.id.as_ptr(), retained_id);
        assert_eq!(
            retained
                .node_list
                .iter()
                .map(ExchangeNode::id)
                .collect::<Vec<_>>(),
            [question_id.as_str(), "amendment", "execution:lifecycle:4"]
        );
        assert_eq!(retained.source_node_count(), 1);
        Ok(())
    }

    #[test]
    fn approval_observation_refreshes_wait_and_decision_on_retained_root() -> anyhow::Result<()> {
        use crate::provider::{
            ApprovalCancellationReason, ApprovalRequestId, ApprovalScope,
            PermissionApprovalCancellation, PermissionApprovalEvent, PermissionApprovalRequest,
        };
        use crate::session::state_machine::SessionPhase;

        let mut source = crate::storage::test::running_exchange("exchange");
        let mut projected = crate::storage::test::running_exchange(&source.id);
        let address = crate::turn::test_support::address(&source, "turn");
        let owner = crate::provider::EventScope::from(address.scope.clone());
        let scope = ApprovalScope::Item {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            item_id: forge_provider_api::ItemId::new("tool")?,
        };
        source.start_turn(address.clone(), 30)?;
        projected.start_turn(address, 30)?;
        let retained_prompt = projected.prompt.as_ptr();
        let mut stream = TimelineStream::new(source.session_id.clone());
        stream.initialize(vec![
            TimelineEntry::Exchange {
                id: source.id.clone(),
                created_at_ms: 0,
                exchange: Box::new(projected),
                agent_by_id: Default::default(),
            },
            TimelineEntry::Status {
                id: format!("{}:status", source.session_id),
                created_at_ms: 0,
                status: SessionPhase::Idle,
                status_thoughts: false,
                agents: Vec::new(),
                checks: None,
            },
        ])?;
        let request_id = ApprovalRequestId::new("request")?;
        let request = PermissionApprovalEvent::Requested(PermissionApprovalRequest {
            request_id: request_id.clone(),
            scope: scope.clone(),
            reason: None,
            targets: Vec::new(),
            deadline: None,
        });
        let previous = source
            .commit_approval_observation(&owner, &request, 40, |_, _| Ok(()))?
            .context("opened approval wait")?;
        let status = SessionPhase::resolve_status(None, None, Some(&source));
        assert!(matches!(status, SessionPhase::AwaitingApproval { .. }));
        let patch = stream
            .update_approval_observation(&source, &request, &previous, Some((&status, false)))?
            .context("retained approval wait")?;
        assert!(matches!(
            patch.operation.first(),
            Some(TimelineOperation::ClockPaused { index: 0, .. })
        ));
        assert!(
            stream
                .update_approval_observation(&source, &request, &previous, Some((&status, false)))?
                .is_none()
        );
        let projected = stream
            .projected_exchange(0, &source.id)
            .context("retained wait owner")?;
        assert_eq!(projected.prompt.as_ptr(), retained_prompt);
        assert!(projected.metrics.awaiting_approval());

        let decision = PermissionApprovalEvent::Cancelled(PermissionApprovalCancellation {
            request_id,
            scope,
            reason: ApprovalCancellationReason::UserCancelled,
            cancelled_at_ms: 50,
        });
        let previous = source
            .commit_approval_observation(&owner, &decision, 50, |_, _| Ok(()))?
            .context("closed approval wait")?;
        let status = SessionPhase::resolve_status(None, None, Some(&source));
        let patch = stream
            .update_approval_observation(&source, &decision, &previous, Some((&status, false)))?
            .context("retained approval decision")?;
        assert!(
            matches!(patch.operation.first(), Some(TimelineOperation::Replace { index: 0, entry })
            if entry.changed_exchange.as_deref() == Some(source.id.as_str()))
        );
        let projected = stream
            .projected_exchange(0, &source.id)
            .context("retained decision owner")?;
        assert_eq!(projected.prompt.as_ptr(), retained_prompt);
        assert!(!projected.metrics.awaiting_approval());
        assert_eq!(
            crate::codec::to_value(projected)?,
            crate::codec::to_value(&source)?
        );
        Ok(())
    }

    #[test]
    fn child_wait_updates_retained_root_and_rejects_a_stale_predecessor() -> anyhow::Result<()> {
        use crate::session::state_machine::SessionPhase;

        let mut source = crate::storage::test::running_exchange("exchange");
        let projected = crate::storage::test::running_exchange(&source.id);
        let retained_prompt = projected.prompt.as_ptr();
        let mut stream = TimelineStream::new(source.session_id.clone());
        stream.initialize(vec![
            TimelineEntry::Exchange {
                id: source.id.clone(),
                created_at_ms: 0,
                exchange: Box::new(projected),
                agent_by_id: Default::default(),
            },
            TimelineEntry::Status {
                id: format!("{}:status", source.session_id),
                created_at_ms: 0,
                status: SessionPhase::Idle,
                status_thoughts: false,
                agents: Vec::new(),
                checks: None,
            },
        ])?;
        let before = source
            .commit_agent_wait(true, 40, |_, _| Ok(()))?
            .context("opened wait")?;
        let status = SessionPhase::WaitingForAgent { agent_count: 2 };
        let patch = stream
            .update_agent_wait(&source, before, &status, false)?
            .context("retained wait owner")?;
        assert!(matches!(
            patch.operation.first(),
            Some(TimelineOperation::AgentWait { index: 0, .. })
        ));
        let projected = stream
            .projected_exchange(0, &source.id)
            .context("retained exchange")?;
        assert_eq!(projected.prompt.as_ptr(), retained_prompt);
        assert!(projected.metrics.waiting_for_agent());
        assert_eq!(projected.clock, source.clock);
        assert!(
            stream
                .update_agent_wait(&source, before, &status, false)?
                .is_none()
        );

        let before = source
            .commit_agent_wait(false, 50, |_, _| Ok(()))?
            .context("closed wait")?;
        let status = SessionPhase::resolve_status(None, None, Some(&source));
        let patch = stream
            .update_agent_wait(&source, before, &status, false)?
            .context("retained finish owner")?;
        assert!(matches!(
            patch.operation.first(),
            Some(TimelineOperation::AgentWait { index: 0, .. })
        ));
        let projected = stream
            .projected_exchange(0, &source.id)
            .context("retained exchange")?;
        assert_eq!(projected.prompt.as_ptr(), retained_prompt);
        assert_eq!(
            crate::codec::to_value(projected)?,
            crate::codec::to_value(&source)?
        );
        Ok(())
    }

    #[test]
    fn question_wait_pauses_and_resumes_the_retained_exchange() -> anyhow::Result<()> {
        use crate::session::state_machine::SessionPhase;
        use std::collections::BTreeSet;

        let mut source = crate::storage::test::running_exchange("exchange");
        let projected = crate::storage::test::running_exchange(&source.id);
        let retained_id = projected.id.as_ptr();
        let mut stream = TimelineStream::new(source.session_id.clone());
        stream.initialize(vec![
            TimelineEntry::Exchange {
                id: projected.id.clone(),
                created_at_ms: 0,
                exchange: Box::new(projected),
                agent_by_id: Default::default(),
            },
            TimelineEntry::Status {
                id: format!("{}:status", source.session_id),
                created_at_ms: 0,
                status: SessionPhase::Idle,
                status_thoughts: false,
                agents: Vec::new(),
                checks: None,
            },
        ])?;

        let waiting = BTreeSet::from(["clarification".to_owned()]);
        assert!(source.observe_question_waits(&waiting, 40));
        let status = SessionPhase::resolve_status(None, None, Some(&source));
        let patch = stream
            .update_question_waits(&source, &status, false, None)?
            .expect("compatible question wait");
        assert!(matches!(
            patch.operation.first(),
            Some(TimelineOperation::ClockPaused { index: 0, .. })
        ));
        let projected = stream
            .projected_exchange(0, &source.id)
            .expect("retained exchange");
        assert_eq!(projected.id.as_ptr(), retained_id);
        assert!(projected.execution_started_at_ms().is_none());
        assert_eq!(
            projected.metrics.awaited_questions().collect::<Vec<_>>(),
            ["clarification"]
        );
        assert!(projected.metrics.user_wait_resume);
        assert_eq!(
            crate::codec::to_value(projected)?,
            crate::codec::to_value(&source)?
        );

        assert!(source.observe_question_waits(&BTreeSet::new(), 60));
        let status = SessionPhase::resolve_status(None, None, Some(&source));
        let patch = stream
            .update_question_waits(&source, &status, false, None)?
            .expect("compatible end of question wait");
        assert!(matches!(
            patch.operation.first(),
            Some(TimelineOperation::Replace { index: 0, .. })
        ));
        let projected = stream
            .projected_exchange(0, &source.id)
            .expect("retained exchange");
        assert_eq!(projected.id.as_ptr(), retained_id);
        assert_eq!(projected.execution_started_at_ms(), Some(60));
        assert!(!projected.metrics.user_wait_resume);
        assert_eq!(
            crate::codec::to_value(projected)?,
            crate::codec::to_value(&source)?
        );

        assert!(
            stream
                .update_question_waits(&source, &status, false, None)?
                .expect("compatible duplicate")
                .is_empty()
        );
        let address = crate::turn::test_support::address(&source, "new");
        source.start_turn(address, 70)?;
        assert!(
            stream
                .update_question_waits(&source, &status, false, None)?
                .is_none()
        );
        Ok(())
    }

    #[test]
    fn root_turn_starts_in_the_retained_exchange() -> anyhow::Result<()> {
        use crate::session::state_machine::SessionPhase;

        let mut source = crate::storage::test::running_exchange("exchange");
        let projected = crate::storage::test::running_exchange(&source.id);
        let retained_id = projected.id.as_ptr();
        let mut stream = TimelineStream::new(source.session_id.clone());
        stream.initialize(vec![
            TimelineEntry::Exchange {
                id: source.id.clone(),
                created_at_ms: 0,
                exchange: Box::new(projected),
                agent_by_id: Default::default(),
            },
            TimelineEntry::Status {
                id: format!("{}:status", source.session_id),
                created_at_ms: 0,
                status: SessionPhase::Idle,
                status_thoughts: false,
                agents: Vec::new(),
                checks: None,
            },
        ])?;
        let address = crate::turn::test_support::address(&source, "turn");
        source.start_turn(address.clone(), 40)?;
        let status = SessionPhase::resolve_status(None, None, Some(&source));
        let patch = stream
            .start_exchange_turn(&source, &status, false)?
            .expect("compatible turn start");
        assert!(matches!(
            patch.operation.first(),
            Some(TimelineOperation::Replace { index: 0, .. })
        ));
        let projected = stream
            .projected_exchange(0, &source.id)
            .expect("projected exchange");
        assert_eq!(projected.id.as_ptr(), retained_id);
        assert_eq!(
            projected
                .turn_by_address(&address)
                .expect("projected turn")
                .started_at_ms(),
            40
        );
        Ok(())
    }

    #[test]
    fn terminal_turn_without_visible_changes_keeps_timeline_revision() -> anyhow::Result<()> {
        use crate::session::state_machine::SessionPhase;

        let mut exchange = crate::storage::test::running_exchange("quiet-terminal");
        let mut projected = crate::storage::test::running_exchange(&exchange.id);
        let address = crate::turn::test_support::address(&exchange, "terminal");
        exchange.start_turn(address.clone(), 40)?;
        projected.start_turn(address.clone(), 40)?;
        let phase = SessionPhase::Idle;
        let mut stream = TimelineStream::new(exchange.session_id.clone());
        stream.initialize(vec![
            TimelineEntry::Exchange {
                id: exchange.id.clone(),
                exchange: Box::new(projected),
                created_at_ms: 0,
                agent_by_id: Default::default(),
            },
            TimelineEntry::Status {
                id: format!("{}:status", exchange.session_id),
                created_at_ms: 0,
                status: phase.clone(),
                status_thoughts: true,
                agents: Vec::new(),
                checks: None,
            },
        ])?;
        let completion = crate::turn::test_support::completed_event(
            &address,
            crate::turn::TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
            },
            50,
        );
        let crate::provider::events::HarnessEvent::Native { scope, event, .. } = completion else {
            unreachable!("completion is native evidence");
        };
        let terminal = exchange
            .observe_provider_evidence(&scope, &event, 52, Vec::new())?
            .terminal_turn
            .expect("accepted native terminal receipt");
        let original_revision = stream.revision;

        let patch = stream
            .update_terminal_turn(&exchange.id, &terminal, Some((&phase, true)))?
            .expect("receipt applies to original owner");
        assert!(patch.operation.is_empty());
        assert_eq!(patch.revision, original_revision);
        assert_eq!(
            crate::codec::to_value(stream.projected_exchange(0, &exchange.id).unwrap())?,
            crate::codec::to_value(exchange)?,
        );
        Ok(())
    }

    #[test]
    fn terminal_turn_projects_to_the_original_root_and_managed_child() -> anyhow::Result<()> {
        use crate::session::state_machine::SessionPhase;
        use forge_provider_api::{
            InspectableArguments, ItemEvent, ItemId, ItemStart, ProviderEvent, ReasoningKind,
            ReasoningStart, TextUpdate, ToolDescriptor, ToolItemEvent,
        };
        for managed in [false, true] {
            let mut entry = if managed {
                crate::buffer::projection::tests::delegating_exchange(&["explorer"], &[None])?
            } else {
                let exchange = crate::storage::test::running_exchange("terminal-root");
                TimelineEntry::Exchange {
                    id: exchange.id.clone(),
                    exchange: Box::new(exchange),
                    created_at_ms: 0,
                    agent_by_id: Default::default(),
                }
            };
            let TimelineEntry::Exchange {
                exchange,
                agent_by_id,
                ..
            } = &mut entry
            else {
                unreachable!("terminal fixture has one root exchange");
            };
            let retained = if managed {
                let Some(TimelineEntry::AgentLifecycle { exchange, .. }) =
                    agent_by_id.get_mut("child-0")
                else {
                    unreachable!("terminal fixture has one managed child");
                };
                &mut exchange[0]
            } else {
                exchange.as_mut()
            };
            let mut source = crate::storage::test::running_exchange(&retained.id);
            source.agent_id.clone_from(&retained.agent_id);
            source.created_at_ms = retained.created_at_ms;
            let address = crate::turn::test_support::address(&source, "terminal");
            let scope = address.scope.clone().into();
            let reasoning = ProviderEvent::Item {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                item_id: ItemId::new("reasoning")?,
                event: ItemEvent::Started(ItemStart::Reasoning(ReasoningStart {
                    text: "Preparing result".into(),
                    kind: ReasoningKind::Summary,
                })),
            };
            for exchange in [retained, &mut source] {
                exchange.start_turn(address.clone(), 40)?;
                exchange.observe_provider_event(&scope, &reasoning, 41)?;
                for (id, background) in [("foreground", false), ("background", true)] {
                    let mut events = vec![
                        ItemEvent::Tool {
                            event: ToolItemEvent::ExecutionStarted,
                        },
                        ItemEvent::Tool {
                            event: ToolItemEvent::Output(TextUpdate::Append(
                                "preserved output".into(),
                            )),
                        },
                    ];
                    if background {
                        events.push(ItemEvent::Tool {
                            event: ToolItemEvent::Backgrounded,
                        });
                    }
                    crate::turn::test_support::tool(
                        exchange,
                        &address,
                        id,
                        ItemStart::CommandExecution(ToolDescriptor {
                            semantics: Default::default(),
                            name: "shell".into(),
                            title: id.into(),
                            arguments: InspectableArguments::new(serde_json::json!({})),
                        }),
                        events,
                        42,
                    )?;
                }
            }
            let status = TimelineEntry::Status {
                id: format!("{}:status", source.session_id),
                created_at_ms: 0,
                status: if managed {
                    SessionPhase::WaitingForAgent { agent_count: 1 }
                } else {
                    SessionPhase::resolve_status(None, None, Some(&source))
                },
                status_thoughts: true,
                agents: crate::timeline::running_agents(std::slice::from_ref(&entry), true),
                checks: None,
            };
            let mut stream = TimelineStream::new(source.session_id.clone());
            stream.initialize(vec![entry, status])?;
            let identity = stream
                .projected_exchange(0, &source.id)
                .unwrap()
                .id
                .as_ptr();
            let completion = crate::turn::test_support::completed_event(
                &address,
                crate::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                },
                50,
            );
            let crate::provider::events::HarnessEvent::Native { scope, event, .. } = completion
            else {
                unreachable!("completion is native evidence");
            };
            let observed = source.observe_provider_evidence(&scope, &event, 52, Vec::new())?;
            let terminal = observed
                .terminal_turn
                .expect("accepted native terminal receipt");
            assert_eq!(terminal.tool_finishes.len(), 1);
            assert_eq!(
                terminal.tool_finishes[0].call.item_id.as_str(),
                "foreground"
            );
            assert_eq!(source.metrics.activity_counts(), (0, 0));
            let phase = SessionPhase::resolve_status(None, None, Some(&source));
            let root_status = (!managed).then_some((&phase, true));
            let patch = stream
                .update_terminal_turn(&source.id, &terminal, root_status)?
                .expect("receipt applies to original owner");
            assert!(matches!(
                patch.operation.as_slice(),
                [
                    TimelineOperation::ExchangeUsage { .. },
                    TimelineOperation::ToolLifecycle { .. },
                    TimelineOperation::Replace { index: 1, .. },
                ]
            ));
            let projected = stream.projected_exchange(0, &source.id).unwrap();
            assert_eq!(projected.id.as_ptr(), identity);
            assert_eq!(
                crate::codec::to_value(projected)?,
                crate::codec::to_value(&source)?
            );
            let TimelineEntry::Status { agents, status, .. } = &stream.entry_list[1] else {
                unreachable!("status entry retains its position");
            };
            if managed {
                assert_eq!(agents[0].reasoning_summary, None);
            } else {
                assert_eq!(status, &phase);
            }
            assert!(
                stream
                    .update_terminal_turn(&source.id, &terminal, root_status)?
                    .is_none()
            );
        }
        Ok(())
    }

    #[test]
    fn live_tool_metadata_refreshes_only_its_retained_owner() -> anyhow::Result<()> {
        use crate::exchange::Exchange;
        use crate::session::state_machine::SessionPhase;
        use crate::turn::test_support;
        use anyhow::Context;
        use forge_provider_api::{
            InspectableArguments, ItemEvent, ItemId, ItemStart, ProviderEvent, TextUpdate,
            ToolDescriptor, ToolInputUpdate, ToolItemEvent,
        };
        let seed = || -> anyhow::Result<_> {
            let mut exchange = crate::storage::test::running_exchange("tool-metadata");
            let address = test_support::address(&exchange, "turn");
            exchange.start_turn(address.clone(), 30)?;
            test_support::tool(
                &mut exchange,
                &address,
                "active",
                ItemStart::CommandExecution(ToolDescriptor {
                    name: "exec".into(),
                    title: "before".into(),
                    semantics: Default::default(),
                    arguments: InspectableArguments::new(serde_json::Value::Null),
                }),
                [ItemEvent::Tool {
                    event: ToolItemEvent::ExecutionStarted,
                }],
                40,
            )?;
            Ok((exchange, address))
        };
        let (mut source, address) = seed()?;
        let (projected, _) = seed()?;
        let retained = projected.id.as_ptr();
        let mut stream = TimelineStream::new(source.session_id.clone());
        stream.initialize(vec![
            TimelineEntry::Exchange {
                id: projected.id.clone(),
                created_at_ms: 0,
                exchange: projected.into(),
                agent_by_id: Default::default(),
            },
            TimelineEntry::Status {
                id: format!("{}:status", source.session_id),
                created_at_ms: 0,
                status: SessionPhase::resolve_status(None, None, Some(&source)),
                status_thoughts: false,
                agents: Vec::new(),
                checks: None,
            },
        ])?;
        let item_id = ItemId::new("active")?;
        let update = |source: &mut Exchange, event| {
            source
                .observe_provider_evidence(
                    &address.scope.clone().into(),
                    &ProviderEvent::Item {
                        thread_id: address.thread_id.clone(),
                        turn_id: address.turn_id.clone(),
                        item_id: item_id.clone(),
                        event: ItemEvent::Tool { event },
                    },
                    50,
                    Vec::new(),
                )?
                .tool_metadata
                .context("accepted tool metadata")
        };
        let title = update(&mut source, ToolItemEvent::TitleChanged("after".into()))?;
        let patch = stream
            .update_tool_metadata(&source, &title, false)?
            .context("tool title patch")?;
        assert!(matches!(
            patch.operation.first(),
            Some(TimelineOperation::ToolLifecycle { index: 0, .. })
        ));
        assert!(
            stream
                .update_tool_metadata(&source, &title, false)?
                .is_none()
        );
        let input = update(
            &mut source,
            ToolItemEvent::Input(ToolInputUpdate::Text(TextUpdate::Append("λ".into()))),
        )?;
        let staged = stream
            .update_tool_metadata(&source, &input, false)?
            .context("input-only evidence")?;
        assert!(staged.operation.is_empty());
        assert_eq!(staged.revision, patch.revision);
        let target = stream
            .projected_exchange(0, &source.id)
            .context("retained tool exchange")?;
        assert_eq!(target.id.as_ptr(), retained);
        assert_eq!(
            crate::codec::to_value(target)?,
            crate::codec::to_value(&source)?
        );
        Ok(())
    }

    #[test]
    fn root_tool_lifecycle_projects_into_its_original_record() -> anyhow::Result<()> {
        use crate::session::state_machine::SessionPhase;
        use forge_provider_api::{
            InspectableArguments, ItemCompletion, ItemEvent, ItemId, ItemStart, ProviderEvent,
            TextUpdate, ToolCompletion, ToolDescriptor, ToolItemEvent, ToolOutcome,
        };
        let mut source = crate::storage::test::running_exchange("exchange");
        let mut projected = crate::storage::test::running_exchange(&source.id);
        let address = crate::turn::test_support::address(&source, "turn");
        source.start_turn(address.clone(), 40)?;
        projected.start_turn(address.clone(), 40)?;
        let item = ItemId::new("tool")?;
        let scope = address.scope.clone().into();
        let status = SessionPhase::resolve_status(None, None, Some(&source));
        let mut stream = TimelineStream::new(source.session_id.clone());
        stream.initialize(vec![
            TimelineEntry::Exchange {
                id: source.id.clone(),
                created_at_ms: 0,
                exchange: Box::new(projected),
                agent_by_id: Default::default(),
            },
            TimelineEntry::Status {
                id: format!("{}:status", source.session_id),
                created_at_ms: 0,
                status,
                status_thoughts: true,
                agents: Vec::new(),
                checks: None,
            },
        ])?;
        let steps = [
            ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
                semantics: Default::default(),
                name: "verify".into(),
                title: "Verify".into(),
                arguments: InspectableArguments::new(serde_json::json!({})),
            })),
            ItemEvent::Tool {
                event: ToolItemEvent::ExecutionStarted,
            },
            ItemEvent::Tool {
                event: ToolItemEvent::Output(TextUpdate::Append("saved λ".into())),
            },
            ItemEvent::Tool {
                event: ToolItemEvent::Backgrounded,
            },
            ItemEvent::Completed(ItemCompletion::CommandExecution(ToolCompletion {
                outcome: ToolOutcome::Succeeded,
                descriptor: None,
                output: None,
                changes: Default::default(),
            })),
        ];
        for (index, event) in steps.into_iter().enumerate() {
            if index == 2 {
                source.checklist = Some(crate::exchange::ChecklistSnapshot {
                    revision: 1,
                    scope_id: "tool-output".into(),
                    current: vec![crate::exchange::ChecklistItem {
                        id: "step".into(),
                        provider_id: Some("step".into()),
                        title: "Run verification".into(),
                        priority: None,
                        status: crate::provider::ChecklistStatus::InProgress,
                        provider_ordinal: 0,
                        attributed: false,
                    }],
                    ..Default::default()
                });
                let phase = SessionPhase::resolve_status(None, None, Some(&source));
                stream
                    .update_exchange_checklist(&source, &address, None, None, Some((&phase, true)))?
                    .expect("checklist baseline applies");
                let checklist = source.checklist.as_mut().expect("source checklist");
                checklist.revision = 2;
                checklist.current[0].attributed = true;
                let turn_id = source
                    .turn
                    .last()
                    .expect("running tool turn")
                    .id()
                    .to_owned();
                assert!(source.attribute_tool(&turn_id, &item, "step")?);
            }
            let native = ProviderEvent::Item {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                item_id: item.clone(),
                event,
            };
            let observed =
                source.observe_provider_evidence(&scope, &native, 50 + index as i64, Vec::new())?;
            let patch = if let Some(output) = observed.tool_output {
                let stale = crate::exchange::ToolOutputAppend {
                    call: output.call.clone(),
                    turn_id: output.turn_id.clone(),
                    offset: 0,
                    delta: "stale".into(),
                    bytes: 0,
                    characters: 0,
                    digest: String::new(),
                    hash_state: Vec::new(),
                };
                let patch = stream.append_tool_output_with_checklist(&source, output)?;
                if index == 2 {
                    let revision = stream.revision;
                    assert!(
                        stream
                            .append_tool_output_with_checklist(&source, stale)?
                            .is_none()
                    );
                    assert_eq!(stream.revision, revision);
                }
                patch
            } else {
                stream.update_tool_lifecycle(
                    &source,
                    &observed.tool_lifecycle.expect("committed tool transition"),
                )?
            }
            .expect("tool applies to existing root entry");
            assert_eq!(patch.is_empty(), index == 3);
            if matches!(index, 0 | 1 | 4) {
                assert!(matches!(
                    patch.operation.first(),
                    Some(TimelineOperation::ToolLifecycle { entry, call, .. })
                        if entry.id == source.id && call.turn == address && call.item_id == item
                ));
            }
            let projected = stream
                .projected_exchange(0, &source.id)
                .expect("root exchange");
            let turn = projected.turn_by_address(&address).expect("original turn");
            let tool = projected.tool(turn.id(), &item).expect("recorded tool");
            let original = source.tool(turn.id(), &item).expect("committed tool");
            assert_eq!(tool.state(), original.state());
            assert_eq!(tool.output, original.output);
            assert_eq!(tool.started_at_ms, original.started_at_ms);
            assert_eq!(tool.completed_at_ms, original.completed_at_ms);
            assert_eq!(
                projected.tool_counter.completed,
                source.tool_counter.completed
            );
            assert_eq!(projected.tool_counter.running, source.tool_counter.running);
            if index == 2 {
                assert_eq!(projected.checklist, source.checklist);
                assert_eq!(tool.checklist_item_id.as_deref(), Some("step"));
            }
            let elapsed = [None, Some(0), Some(1), Some(2), Some(3)][index];
            assert_eq!(source.tool_duration(50 + index as i64), elapsed);
            assert_eq!(projected.tool_duration(50 + index as i64), elapsed);
            assert_eq!(
                projected.metrics.tool_timing().elapsed(100),
                source.metrics.tool_timing().elapsed(100)
            );
            let Some(TimelineEntry::Status {
                status: SessionPhase::Working { running_tool, .. },
                ..
            }) = stream.entry(&format!("{}:status", source.session_id))
            else {
                panic!("root working status disappeared");
            };
            assert_eq!(*running_tool, source.running_tool_label());
        }
        Ok(())
    }

    #[test]
    fn message_transitions_project_only_the_addressed_exchange() -> anyhow::Result<()> {
        use forge_provider_api::{
            AgentMessageRole, AgentMessageStart, ItemCompletion, ItemEvent, ItemId, ItemStart,
            MessageClassification, MessageCompletion, MessageItemEvent, MessageOutcome,
            ProviderEvent,
        };
        let mut live = crate::storage::test::running_exchange("exchange");
        let mut projected = crate::storage::test::running_exchange(&live.id);
        let address = crate::turn::test_support::address(&live, "turn");
        live.start_turn(address.clone(), 0)?;
        projected.start_turn(address.clone(), 0)?;
        let mut stream = TimelineStream::new(live.session_id.clone());
        stream.initialize(vec![TimelineEntry::Exchange {
            id: live.id.clone(),
            created_at_ms: 0,
            exchange: Box::new(projected),
            agent_by_id: Default::default(),
        }])?;
        let scope = crate::provider::EventScope::Invocation {
            invocation: address.scope.clone(),
        };
        let mut apply = |id: &str, event: ItemEvent| -> anyhow::Result<_> {
            let event = ProviderEvent::Item {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                item_id: ItemId::new(id)?,
                event,
            };
            let observation = live.observe_provider_evidence(&scope, &event, 1, Vec::new())?;
            let patch = stream
                .update_message(&live, &observation.message.expect("committed message"))?
                .expect("message projects in place");
            let projected = stream.projected_exchange(0, &live.id).expect("exchange");
            assert_eq!(
                projected.response().map(|(_, message)| message.text()),
                live.response().map(|(_, message)| message.text())
            );
            Ok(patch)
        };
        let start = |text: &str, classification| {
            ItemEvent::Started(ItemStart::AgentMessage(AgentMessageStart {
                text: text.to_owned().into(),
                classification,
            }))
        };
        let complete = |text: &str, outcome| {
            ItemEvent::Completed(ItemCompletion::AgentMessage(MessageCompletion {
                text: text.to_owned().into(),
                outcome,
            }))
        };
        let delta = |text: &str| ItemEvent::Message {
            event: MessageItemEvent::Delta(text.into()),
        };
        let response = MessageClassification::Known(AgentMessageRole::Response);
        let hidden = apply("first", start("", MessageClassification::Unclassified))?;
        assert!(hidden.is_empty());
        assert_eq!(hidden.revision, hidden.base_revision);
        let first = apply("first", delta("Draft"))?;
        let [
            TimelineOperation::Message {
                block_id,
                layout_changed: true,
                ..
            },
        ] = first.operation.as_slice()
        else {
            panic!("first visible text must introduce a message block");
        };
        for (patch, expected_layout) in [
            (apply("first", delta(" reply"))?, false),
            (
                apply(
                    "first",
                    ItemEvent::Message {
                        event: MessageItemEvent::Classified(response),
                    },
                )?,
                true,
            ),
            (
                apply("first", complete("Final reply", MessageOutcome::Completed))?,
                false,
            ),
        ] {
            assert!(
                matches!(patch.operation.as_slice(), [TimelineOperation::Message { block_id: id, layout_changed, .. }]
                if id == block_id && *layout_changed == expected_layout)
            );
        }
        apply("second", start("Discarded draft", response))?;
        let interrupted = apply(
            "second",
            complete("Discarded draft", MessageOutcome::Interrupted),
        )?;
        assert!(matches!(
            interrupted.operation.as_slice(),
            [TimelineOperation::Message {
                layout_changed: true,
                ..
            }]
        ));
        assert_eq!(
            stream
                .projected_exchange(0, &live.id)
                .and_then(|exchange| exchange.response())
                .map(|(_, message)| message.text()),
            Some("Final reply")
        );
        Ok(())
    }

    /// Deliver a child's reasoning to its own status row and keep the status ticking.
    #[test]
    fn child_reasoning_reaches_its_status_row() -> anyhow::Result<()> {
        use forge_provider_api::{ItemEvent, ItemId, ItemStart, MessageItemEvent, ProviderEvent};
        let mut entry =
            crate::buffer::projection::tests::delegating_exchange(&["explorer"], &[None])?;
        let TimelineEntry::Exchange { agent_by_id, .. } = &mut entry else {
            unreachable!("fixture builds an exchange entry")
        };
        let Some(TimelineEntry::AgentLifecycle { exchange, .. }) = agent_by_id.get_mut("child-0")
        else {
            unreachable!("fixture delegates one child")
        };
        let child = &mut exchange[0];
        let mut live = crate::storage::test::running_exchange(&child.id);
        live.agent_id.clone_from(&child.agent_id);
        live.created_at_ms = child.created_at_ms;
        let address = crate::turn::test_support::address(child, "child-turn");
        let item_id = ItemId::new("reasoning")?;
        let event = |event: ItemEvent| ProviderEvent::Item {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            item_id: item_id.clone(),
            event,
        };
        let scope = crate::provider::EventScope::Invocation {
            invocation: address.scope.clone(),
        };
        let reasoning = event(ItemEvent::Started(ItemStart::Reasoning(
            forge_provider_api::ReasoningStart {
                text: "Reading the coordinator".into(),
                kind: forge_provider_api::ReasoningKind::Summary,
            },
        )));
        for exchange in [child, &mut live] {
            exchange.start_turn(address.clone(), 60)?;
            exchange.observe_provider_event(&scope, &reasoning, 61)?;
        }
        let status = TimelineEntry::Status {
            id: "session:status".into(),
            created_at_ms: 0,
            status: crate::session::state_machine::SessionPhase::WaitingForAgent { agent_count: 1 },
            status_thoughts: true,
            agents: crate::timeline::running_agents(std::slice::from_ref(&entry), true),
            checks: None,
        };
        let mut stream = TimelineStream::new("session".into());
        stream.initialize(vec![entry, status])?;
        assert!(
            stream.ticking.contains(&1),
            "running agents keep the status ticking"
        );
        let retained_id = stream
            .projected_exchange(0, &live.id)
            .expect("indexed child")
            .id
            .as_ptr();
        let earlier_event = TimelineEntry::SessionEvent {
            id: "earlier-event".into(),
            created_at_ms: 0,
            event: crate::timeline::SessionEventRecord {
                id: "earlier-event".into(),
                session_id: "session".into(),
                owner: crate::timeline::TimelineOwner::session("session"),
                created_at_ms: 0,
                detail: crate::timeline::SessionEventKind::Renamed {
                    name: "Session".into(),
                },
            },
        };
        let encoded = crate::codec::to_value(&earlier_event)?;
        stream.upsert(earlier_event, encoded, 0, &mut Vec::new());
        assert!(stream.projected_exchange(0, &live.id).is_none());
        assert_eq!(
            stream
                .projected_exchange(1, &live.id)
                .expect("shifted child")
                .id
                .as_ptr(),
            retained_id
        );
        let delta = event(ItemEvent::Message {
            event: MessageItemEvent::Delta(" and its admission queue".into()),
        });
        let observation = live.observe_provider_evidence(&scope, &delta, 62, Vec::new())?;
        assert!(observation.changed);
        let patch = stream
            .update_message(
                &live,
                &observation.message.expect("accepted reasoning append"),
            )?
            .expect("child message publishes a patch");
        let status = patch
            .operation
            .iter()
            .find_map(|operation| match operation {
                TimelineOperation::Replace { entry, .. }
                    if matches!(entry.detail, EntryDetail::Status { .. }) =>
                {
                    stream.entry(&entry.id)
                }
                _ => None,
            })
            .expect("status replacement");
        let TimelineEntry::Status { agents, .. } = status else {
            panic!("status operation references a different entry");
        };
        assert_eq!(
            agents[0].reasoning_summary.as_deref(),
            Some("Reading the coordinator and its admission queue")
        );
        let completion = event(ItemEvent::Completed(
            forge_provider_api::ItemCompletion::Reasoning(forge_provider_api::MessageCompletion {
                outcome: forge_provider_api::MessageOutcome::Completed,
                text: "Reviewed the admission queue".to_owned().into(),
            }),
        ));
        let observation = live.observe_provider_evidence(&scope, &completion, 63, Vec::new())?;
        let patch = stream
            .update_message(
                &live,
                &observation.message.expect("accepted reasoning completion"),
            )?
            .expect("child completion publishes a patch");
        assert_eq!(patch.base_revision + 1, patch.revision);
        let message = stream
            .projected_message(
                stream.exchange_owner[&live.id].entry,
                &live.id,
                &address,
                &item_id,
            )
            .expect("the completed message retains its original identity");
        assert_eq!(message.text(), "Reviewed the admission queue");
        assert_eq!(message.state(), crate::turn::MessageState::Completed);
        stream.set_status_thoughts(false)?;
        stream.set_status_thoughts(true)?;
        let Some(TimelineEntry::Status { agents, .. }) = stream.entry("session:status") else {
            panic!("child status is missing");
        };
        assert_eq!(
            agents[0].reasoning_summary.as_deref(),
            Some("Reviewed the admission queue")
        );
        Ok(())
    }

    #[test]
    fn completed_check_names_its_exchange_without_revising_on_replay() -> anyhow::Result<()> {
        use crate::session::state_machine::SessionPhase;

        let exchange = crate::storage::test::running_exchange("check-owner");
        let id = exchange.id.clone();
        let run: crate::checks::CheckRun = serde_json::from_value(serde_json::json!({
            "id":"check-result", "owner":crate::timeline::TimelineOwner::exchange(&exchange),
            "revision":1, "shell":"system", "executable":null, "workspace":".",
            "environment_digest":"test", "started_at_ms":1, "completed_at_ms":2,
            "state":"passed", "progress":crate::plan::execution::SemanticProgress::default(),
            "workspace_identity":null, "workspace_digest":{}, "commands":[]
        }))?;
        let mut timeline = TimelineStream::new(exchange.session_id.clone());
        timeline.update_live(Some(exchange), SessionPhase::Idle, false)?;
        let patch = timeline.update_checks(&run, None)?;
        assert!(matches!(
            patch.operation.as_slice(),
            [TimelineOperation::Replace { index: 0, entry }] if entry.changed_exchange.as_deref() == Some(id.as_str())
        ));
        let replay = timeline.update_checks(&run, None)?;
        assert!(replay.is_empty());
        assert_eq!(replay.revision, patch.revision);
        Ok(())
    }

    /// Keep same-run progress through handoff without lending it to another run.
    #[test]
    fn check_tree_survives_handoff_until_successor_starts() {
        use crate::checks::{CheckActivity, CheckCommandActivity, CheckState};
        let entry = |run: &str, first: CheckState, second: CheckState| TimelineEntry::Status {
            id: "status".into(),
            created_at_ms: 0,
            status: crate::session::state_machine::SessionPhase::Idle,
            status_thoughts: false,
            agents: Vec::new(),
            checks: Some(
                CheckActivity {
                    run_id: run.into(),
                    duration_ms: 0,
                    started_at_ms: Some(0),
                    completed_count: usize::from(first == CheckState::Passed),
                    total_count: 2,
                    command_list: [("first", first), ("second", second)]
                        .into_iter()
                        .map(|(title, state)| CheckCommandActivity {
                            file: None,
                            title: title.into(),
                            selection: None,
                            state,
                            started_at_ms: Some(0),
                            completed_at_ms: None,
                            output_line: Some("Retained output".into()),
                            progress: None,
                        })
                        .collect(),
                }
                .into(),
            ),
        };
        let mut stream = TimelineStream::new("session".into());
        stream
            .initialize(vec![entry(
                "first-run",
                CheckState::Running,
                CheckState::Pending,
            )])
            .unwrap();
        assert!(
            stream
                .reconcile(vec![entry(
                    "first-run",
                    CheckState::Passed,
                    CheckState::Pending
                )])
                .unwrap()
                .is_empty()
        );
        let patch = stream
            .reconcile(vec![entry(
                "first-run",
                CheckState::Passed,
                CheckState::Running,
            )])
            .unwrap();
        assert!(!patch.is_empty());
        let patch = stream
            .reconcile(vec![entry(
                "second-run",
                CheckState::Pending,
                CheckState::Pending,
            )])
            .unwrap();
        assert!(!patch.is_empty());
        let TimelineEntry::Status {
            checks: Some(checks),
            ..
        } = &stream.entry_list[0]
        else {
            panic!("missing status")
        };
        assert_eq!(checks.first_running().unwrap().run_id, "second-run");
        assert!(
            checks
                .commands()
                .all(|command| command.state == CheckState::Pending)
        );
    }

    #[test]
    fn equal_reconciliation_installs_recovered_runtime_state() -> anyhow::Result<()> {
        let make_entry = |output_store: &str| {
            let mut exchange = crate::storage::test::running_exchange("retained-reconcile");
            exchange.output_store = Some(output_store.into());
            TimelineEntry::Exchange {
                id: exchange.id.clone(),
                created_at_ms: exchange.created_at_ms,
                exchange: Box::new(exchange),
                agent_by_id: Default::default(),
            }
        };
        let mut stream = TimelineStream::new("session".into());
        stream.initialize(vec![make_entry("first")])?;
        let patch = stream.reconcile(vec![make_entry("recovered")])?;
        assert!(patch.is_empty());
        assert_eq!(patch.revision, patch.base_revision);
        let exchange = stream.projected_exchange(0, "retained-reconcile").unwrap();
        assert_eq!(
            exchange.output_store.as_deref(),
            Some(std::path::Path::new("recovered"))
        );
        Ok(())
    }

    #[test]
    fn reconciliation_preserves_patch_order_across_moves_removals_and_replacements() {
        let entry = |id: &str, name: &str| TimelineEntry::SessionEvent {
            id: id.into(),
            created_at_ms: 0,
            event: crate::timeline::SessionEventRecord {
                id: id.into(),
                session_id: "session".into(),
                owner: crate::timeline::TimelineOwner::session("session"),
                created_at_ms: 0,
                detail: crate::timeline::SessionEventKind::Renamed { name: name.into() },
            },
        };
        let original = vec![
            entry("first", "original"),
            entry("removed", "removed"),
            entry("last", "last"),
            entry("other", "other"),
        ];
        let mut replica: Vec<_> = original
            .iter()
            .map(|entry| crate::codec::to_value(entry).unwrap())
            .collect();
        let mut stream = TimelineStream::new("session".into());
        stream.initialize(original).unwrap();
        let next = vec![
            entry("other", "other"),
            entry("last", "last"),
            entry("first", "changed"),
            entry("new", "new"),
        ];
        let expected: Vec<_> = next
            .iter()
            .map(|entry| crate::codec::to_value(entry).unwrap())
            .collect();
        let patch = stream.reconcile(next).unwrap();
        for operation in patch.operation {
            match operation {
                TimelineOperation::Remove { index, .. } => {
                    replica.remove(index);
                }
                TimelineOperation::Insert { index, entry } => {
                    let entry = stream.entry(&entry.id).expect("inserted entry");
                    replica.insert(index, crate::codec::to_value(entry).unwrap())
                }
                TimelineOperation::Replace { index, entry } => {
                    let entry = stream.entry(&entry.id).expect("replaced entry");
                    replica[index] = crate::codec::to_value(entry).unwrap()
                }
                _ => panic!("reconciliation emitted a streaming operation"),
            }
        }
        assert_eq!(replica, expected);
        let unchanged = vec![
            entry("other", "other"),
            entry("last", "last"),
            entry("first", "changed"),
            entry("new", "new"),
        ];
        assert!(stream.reconcile(unchanged).unwrap().is_empty());
        assert!(stream.value_list.iter().all(serde_json::Value::is_null));
    }
}
