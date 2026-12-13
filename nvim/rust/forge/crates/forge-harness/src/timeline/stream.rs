use anyhow::{Context, Result, ensure};
use serde::Serialize;
use serde_json::Value;
use std::collections::{BTreeSet, HashMap};

use crate::exchange::ExchangeResumePredecessor;

use super::{ExchangeLocation, ExchangeSlot, TimelineEntry};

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
        activity: forge_exchange::discussion::CommentAnswerActivity,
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
                activity: forge_exchange::discussion::CommentAnswerActivity::from_exchange(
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

        let Some(status_index) = self.live_status_index(status_thoughts) else {
            return Ok(None);
        };
        if exchange.session_id != self.session_id
            || exchange.agent_id != forge_thread_identity::primary_agent_id(&self.session_id)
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
        let insertion = self.insertion_index(&entry);
        self.upsert(entry, Value::Null, insertion, &mut operation);
        self.update_live_status(status_index + 1, status, &mut operation);
        self.revision += 1;
        Ok(Some(TimelinePatch {
            session_id: self.session_id.clone(),
            base_revision,
            revision: self.revision,
            operation,
        }))
    }

    /// Append the owner's committed steering rows to the retained timeline root.
    pub(crate) fn publish_parked_steering(
        &mut self,
        scope: &crate::provider::InvocationScope,
        source: &crate::exchange::Exchange,
        source_start: usize,
        status: &crate::session::state_machine::SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelinePatch>> {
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
        let projected_tail = source_start
            .checked_sub(1)
            .and_then(|position| exchange.source_node(position));
        let committed_tail = source_start
            .checked_sub(1)
            .and_then(|position| source.source_node(position));
        // Trailing derived rows can move when the newly committed source changes their anchor.
        if exchange.source_node_count() != source_start
            || projected_tail.map(ExchangeNode::id) != committed_tail.map(ExchangeNode::id)
            || !exchange.is_waiting()
            || exchange
                .turn
                .last()
                .is_none_or(|turn| &turn.provider().scope != scope)
            || exchange.node_list.last().map(ExchangeNode::id)
                != projected_tail.map(ExchangeNode::id)
        {
            return Ok(None);
        }
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        let rows = (source_start..source.source_node_count())
            .map(|position| {
                source
                    .source_node(position)
                    .filter(|node| matches!(node, ExchangeNode::ExchangeInput { .. }))
                    .context("steering transfer published a non-input row")
            })
            .collect::<Result<Vec<_>>>()?;
        let mut adopted_inputs = Vec::with_capacity(rows.len());
        for row in rows {
            adopted_inputs.push(row.id().to_owned());
            exchange.append_content_node(row.clone());
        }
        let mut patch = self.publish_scoped_exchange_change(
            index,
            id,
            !adopted_inputs.is_empty(),
            Some((status_index, status)),
        );
        if !adopted_inputs.is_empty()
            && let Some(TimelineOperation::Replace { entry, .. }) = patch.operation.first_mut()
        {
            entry.adopted_inputs = adopted_inputs;
        }
        Ok(Some(patch))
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
        if turn.id() != edit.turn_id
            || (turn.state() != crate::turn::TurnState::Running) != edit.turn_settled
            || exchange.node_list.len() != exchange.source_node_count()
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
            || agent.parent_exchange_id != source.id
            || agent.child_agent_id != run.id
            || !super::agent_owns_exchange(&run, &child)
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
            (exchange.usage(), exchange.model_throughput_measurement())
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

    pub(crate) fn update_exchange_usage(
        &mut self,
        exchange_id: &str,
        turn_count: usize,
        elapsed_ms: u64,
        mutation: crate::exchange::UsageMutation,
    ) -> Result<Option<TimelinePatch>> {
        self.update_measurement(exchange_id, turn_count, |exchange| {
            exchange.project_usage(mutation, elapsed_ms)
        })
    }

    pub(crate) fn update_exchange_context(
        &mut self,
        change: &crate::exchange::metrics::context::ContextChange,
    ) -> Result<Option<TimelinePatch>> {
        self.update_measurement(
            change.address.scope.exchange_id.as_str(),
            change.turn_count,
            |exchange| exchange.project_context(change),
        )
    }

    fn update_measurement(
        &mut self,
        exchange_id: &str,
        turn_count: usize,
        apply: impl FnOnce(&mut crate::exchange::Exchange) -> bool,
    ) -> Result<Option<TimelinePatch>> {
        let Some(owner) = self.exchange_owner.get(exchange_id) else {
            if let Some(exchange) = self
                .latest_completed
                .as_mut()
                .filter(|exchange| exchange.id == exchange_id)
                && exchange.turn.len() == turn_count
            {
                apply(exchange);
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
                exchange.model_throughput_measurement(),
                exchange.context_endpoints(),
            )
        };
        let previous = heading(exchange);
        if !apply(exchange) {
            return Ok(None);
        }
        let changed = previous != heading(exchange);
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
    pub(crate) fn update_exchange_compaction_with_context(
        &mut self,
        source: &crate::exchange::Exchange,
        position: usize,
        status: &crate::session::state_machine::SessionPhase,
        status_thoughts: bool,
        context: Option<&crate::exchange::metrics::context::ContextChange>,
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
        if context.is_some_and(|change| !change.matches(exchange)) {
            return Ok(None);
        }
        let Some(changed) = exchange.project_compaction(source, position)? else {
            return Ok(None);
        };
        let before = exchange.context_endpoints();
        if let Some(change) = context {
            exchange.project_context(change);
        }
        let mut operation = Vec::new();
        if changed || before != exchange.context_endpoints() {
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
        if !exchange.project_tool_metadata(source, update) {
            return Ok(None);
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

    /// Apply late output to its original certified background command while resident.
    pub(crate) fn update_resident_tool_output(
        &mut self,
        call: crate::turn::ToolAddress,
        update: &forge_provider_api::TextUpdate,
    ) -> Result<Option<TimelinePatch>> {
        use forge_provider_api::TextUpdate;

        let exchange_id = call.turn.scope.exchange_id.to_string();
        let Some((_, tool, execution)) = self
            .retained_exchange(&exchange_id)
            .and_then(|exchange| exchange.tool_history_record(&call))
        else {
            return Ok(None);
        };
        if !execution.is_running_background(tool) {
            return Ok(None);
        }
        match update {
            TextUpdate::Append(delta) if !delta.is_empty() => self.append_owned_tool_output(
                &exchange_id,
                call,
                tool.output.len(),
                delta.clone(),
                None,
            ),
            TextUpdate::Replace(text) => {
                if tool.output == text.as_str() {
                    return Ok(None);
                }
                let output = crate::turn::ToolOutputText::from(text.as_str());
                self.replace_owned_tool_output(&exchange_id, call, output, None)
            }
            TextUpdate::Append(_) => Ok(None),
        }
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
            if tool.output.len() == output.len() && tool.output.digest() == output.digest() {
                changed = false;
            } else if !replacement.matches_prefix(&tool.output) {
                return Ok(None);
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
            message.kind().is_assistant_prose()
                && message.has_visible_text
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
        let Some((turn_id, _, _)) = exchange.tool_history_record(&output.call) else {
            return Ok(None);
        };
        if turn_id != output.turn_id {
            return Ok(None);
        }
        self.append_owned_tool_output(
            &exchange.id,
            output.call,
            output.offset,
            output.delta,
            Some(exchange.metrics.observed_elapsed_ms),
        )
    }

    /// Extend only the addressed tool in the original timeline owner.
    fn append_owned_tool_output(
        &mut self,
        exchange_id: &str,
        call: crate::turn::ToolAddress,
        offset: usize,
        delta: String,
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
        let Some(turn) = target.turn_by_address(&call.turn) else {
            return Ok(None);
        };
        let turn_id = turn.id().to_owned();
        let base_revision = self.revision;
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        if !target.append_projected_tool_output(&turn_id, &call.item_id, offset, &delta) {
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
                call,
                offset,
                delta,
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

    pub(crate) fn latest_executed_root_exchange(&self) -> Option<&crate::exchange::Exchange> {
        self.root_exchanges()
            .rev()
            .find(|exchange| !exchange.turn.is_empty())
            .or(self
                .latest_completed
                .as_ref()
                .filter(|exchange| !exchange.turn.is_empty()))
    }

    /// Get whether the timeline still owns the exchange's active presentation.
    pub(crate) fn owns_live_exchange(&self, exchange_id: &str) -> bool {
        self.live_exchange(exchange_id).is_some()
    }

    /// Borrow a live exchange by its owner key.
    pub(crate) fn live_exchange(&self, exchange_id: &str) -> Option<&crate::exchange::Exchange> {
        let owner = self.exchange_owner.get(exchange_id)?;
        owner
            .exchange(self.entry_list.get(owner.entry)?, exchange_id)
            .filter(|exchange| !exchange.is_finished())
    }

    pub(crate) fn latest_completed_exchange(&self, id: &str) -> Option<&crate::exchange::Exchange> {
        self.latest_completed
            .as_ref()
            .filter(|exchange| exchange.id == id)
    }

    pub(crate) fn discard_completed_exchange(&mut self, id: &str) {
        drop(self.take_completed_exchange(id));
    }

    pub(crate) fn take_completed_exchange(
        &mut self,
        id: &str,
    ) -> Option<crate::exchange::Exchange> {
        if self.latest_completed_exchange(id).is_some() {
            self.latest_completed.take()
        } else {
            None
        }
    }

    /// Borrow the exchange already held by this timeline, including a settled child.
    pub(crate) fn retained_exchange(&self, id: &str) -> Option<&crate::exchange::Exchange> {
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

    /// Rebuild managed routes from committed owner records when an incremental patch misses.
    pub(crate) fn reconcile_managed_agents(
        &mut self,
        runs: Vec<crate::agent::Agent>,
        updates: Vec<crate::exchange::Exchange>,
        parent: Option<&crate::exchange::Exchange>,
        status: crate::session::state_machine::SessionPhase,
        status_thoughts: bool,
    ) -> Result<TimelinePatch> {
        let mut children = self
            .managed_agent_index
            .keys()
            .filter_map(|run| self.agent_exchanges(run))
            .flatten()
            .map(|exchange| (exchange.id.clone(), exchange.clone()))
            .collect::<HashMap<_, _>>();
        children.extend(
            updates
                .into_iter()
                .map(|exchange| (exchange.id.clone(), exchange)),
        );
        let mut entries = Vec::with_capacity(self.entry_list.len());
        let mut active_checks = None;
        let mut parent_present = false;
        for entry in &self.entry_list {
            match entry {
                TimelineEntry::AgentLifecycle { .. } => {}
                TimelineEntry::Status { checks, .. } => active_checks = checks.clone(),
                TimelineEntry::Exchange {
                    id,
                    created_at_ms,
                    exchange,
                    agent_by_id,
                } => {
                    let selected = parent.filter(|parent| parent.id == exchange.id);
                    parent_present |= selected.is_some();
                    entries.push(TimelineEntry::Exchange {
                        id: id.clone(),
                        created_at_ms: *created_at_ms,
                        exchange: Box::new(selected.unwrap_or(exchange.as_ref()).clone()),
                        agent_by_id: agent_by_id
                            .iter()
                            .filter(|(_, entry)| {
                                !matches!(entry, TimelineEntry::AgentLifecycle { .. })
                            })
                            .map(|(id, entry)| (id.clone(), entry.clone()))
                            .collect(),
                    });
                }
                _ => entries.push(entry.clone()),
            }
        }
        if !parent_present && let Some(parent) = parent.filter(|parent| !parent.is_finished()) {
            entries.push(TimelineEntry::Exchange {
                id: parent.id.clone(),
                created_at_ms: parent.created_at_ms,
                exchange: Box::new(parent.clone()),
                agent_by_id: HashMap::new(),
            });
        }
        let mut children = children.into_values().collect::<Vec<_>>();
        children.sort_by(|left, right| {
            (left.created_at_ms, left.ordinal, &left.id).cmp(&(
                right.created_at_ms,
                right.ordinal,
                &right.id,
            ))
        });
        super::project_agent_tree(&mut entries, runs, children);
        entries.sort_by(|left, right| left.order_key().cmp(&right.order_key()));
        let agents = super::running_agents(&entries, status_thoughts);
        entries.push(TimelineEntry::Status {
            id: format!("{}:status", self.session_id),
            created_at_ms: 0,
            checks: active_checks,
            agents,
            status,
            status_thoughts,
        });
        self.reconcile(entries)
    }

    /// Apply committed workflow notices to the attached exchanges and session status.
    pub(crate) fn reconcile_resident_tasks(
        &mut self,
        admission: &crate::storage::admission::SessionAdmission,
        status: crate::session::state_machine::SessionPhase,
        checks: Option<crate::checks::CheckStatus>,
        status_thoughts: bool,
        document_changed: bool,
    ) -> Result<TimelinePatch> {
        let owner_ids = self
            .root_exchanges()
            .map(|exchange| exchange.id.as_str())
            .collect();
        let mut owned: HashMap<String, Vec<_>> = HashMap::new();
        let mut entries: Vec<_> = self
            .entry_list
            .iter()
            .filter(|entry| {
                !matches!(
                    entry,
                    TimelineEntry::Status { .. }
                        | TimelineEntry::SessionEvent {
                            event: super::SessionEventRecord {
                                detail: super::SessionEventKind::TaskFinished {
                                    outcome: crate::task::TaskOutcome {
                                        state: crate::task::TaskOutcomeState::Cancelled,
                                        ..
                                    }
                                },
                                ..
                            },
                            ..
                        }
                )
            })
            .cloned()
            .collect();
        for event in admission.task_notices(&owner_ids)? {
            if let Some(exchange_id) = event.owner.exchange_id() {
                owned.entry(exchange_id.to_owned()).or_default().push(event);
            } else {
                entries.push(TimelineEntry::SessionEvent {
                    id: event.id.clone(),
                    created_at_ms: event.created_at_ms,
                    event,
                });
            }
        }
        let terminal_prefix = format!("{}:terminal:", self.session_id);
        for entry in &mut entries {
            let TimelineEntry::Exchange { exchange, .. } = entry else {
                continue;
            };
            if exchange.is_finished() {
                continue;
            }
            let notices = owned.remove(&exchange.id).unwrap_or_default();
            let previous_len = exchange.node_list.len();
            exchange.node_list.retain(|node| match node {
                crate::exchange::ExchangeNode::TimelineEvent { event }
                    if event.id().starts_with(&terminal_prefix) =>
                {
                    notices.iter().any(|notice| notice.id == event.id())
                }
                _ => true,
            });
            if exchange.node_list.len() != previous_len {
                exchange.reanchor_content();
            }
            super::ownership::insert_session_events(
                exchange,
                notices.into_iter().map(|event| {
                    std::sync::Arc::new(super::TimelineEvent::Session {
                        event: Box::new(event),
                    })
                }),
            )?;
        }
        entries.sort_by(|left, right| left.order_key().cmp(&right.order_key()));
        let agents = super::running_agents(&entries, status_thoughts);
        entries.push(TimelineEntry::Status {
            id: format!("{}:status", self.session_id),
            created_at_ms: 0,
            status,
            status_thoughts,
            agents,
            checks,
        });
        self.reconcile_presentation(entries, document_changed)
    }

    /// Apply committed task notices to addressed completed exchanges still on the live timeline.
    pub(crate) fn refresh_settled_task_notices(
        &mut self,
        resident: Vec<(&str, Vec<super::SessionEventRecord>)>,
        indexed_changed: bool,
    ) -> Result<TimelinePatch> {
        let base_revision = self.revision;
        let terminal_prefix = format!("{}:terminal:", self.session_id);
        let mut operation = Vec::new();
        for (id, notices) in resident {
            let Some(index) = self.entry_position(id) else {
                continue;
            };
            let TimelineEntry::Exchange { exchange, .. } = &mut self.entry_list[index] else {
                continue;
            };
            ensure!(
                exchange.is_finished(),
                "task notice refresh belongs to a settled exchange"
            );
            let tail = super::TimelineOwner::exchange(exchange);
            let mut notices = notices
                .into_iter()
                .filter(|event| {
                    !matches!(event.detail, super::SessionEventKind::TaskStarted { .. })
                })
                .map(|mut event| {
                    event.owner = tail.clone();
                    (event.id.clone(), event)
                })
                .collect::<HashMap<_, _>>();
            let previous_len = exchange.node_list.len();
            exchange.node_list.retain(|node| {
                let crate::exchange::ExchangeNode::TimelineEvent { event } = node else {
                    return true;
                };
                if let Some(updated) = notices.get_mut(event.id()) {
                    updated.owner = event.owner().clone();
                    return true;
                }
                !event.id().starts_with(&terminal_prefix)
            });
            let removed = previous_len != exchange.node_list.len();
            if removed {
                exchange.reanchor_content();
            }
            if removed || !notices.is_empty() {
                super::ownership::insert_session_events(
                    exchange,
                    notices.into_values().map(|event| {
                        std::sync::Arc::new(super::TimelineEvent::Session {
                            event: Box::new(event),
                        })
                    }),
                )?;
                self.publish_entry_change(index, &mut operation);
            }
        }
        if indexed_changed || !operation.is_empty() {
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
            operation,
        })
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
                && exchange.agent_id == forge_thread_identity::primary_agent_id(&self.session_id),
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
                let insertion = self.insertion_index(&entry);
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

    /// Status travels with the stream for atomic publication but has no chronological rank.
    fn insertion_index(&self, entry: &TimelineEntry) -> usize {
        let entries = match self.entry_list.as_slice() {
            [entries @ .., TimelineEntry::Status { .. }] => entries,
            entries => entries,
        };
        let key = entry.order_key();
        if entries.last().is_none_or(|last| last.order_key() <= key) {
            return entries.len();
        }
        entries.partition_point(|current| current.order_key() <= key)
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
                self.entry_list[index] = entry;
                self.value_list[index] = value;
                operation.push(TimelineOperation::Replace {
                    index,
                    entry: publication,
                });
                self.entry_list[index].index_exchanges(index, &mut self.exchange_owner);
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
        self.managed_agent_index.clear();
        self.root_exchanges.clear();
        self.root_responses.clear();
        self.agent_responses.clear();
        self.ticking.clear();
        for (index, entry) in self.entry_list.iter().enumerate() {
            entry.index_exchanges(index, &mut self.exchange_owner);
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
                let insertion = self.insertion_index(&entry);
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
    use super::{TimelineOperation, TimelineStream};
    use crate::exchange::ExchangeObservation as _;
    use crate::timeline::TimelineEntry;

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
        let TimelineEntry::Exchange { agent_by_id, .. } = &mut entry else {
            unreachable!("delegation fixture has a root exchange");
        };

        let TimelineEntry::AgentLifecycle { run, exchange, .. } =
            agent_by_id.get_mut("child-0").unwrap()
        else {
            unreachable!("delegation fixture has a managed child");
        };
        let retained = &mut exchange[0];
        retained.agent_id.clone_from(&run.id);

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

        assert_eq!(
            crate::codec::to_value(retained)?,
            crate::codec::to_value(&source)?
        );
        assert_eq!(retained.elapsed(9_000), retained.elapsed(90));
        let TimelineEntry::Exchange { agent_by_id, .. } = &stream.entry_list[0] else {
            unreachable!("retained parent");
        };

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
}
