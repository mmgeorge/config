//! Publish committed exchange changes through the session timeline.

use std::sync::Arc;

use crate::error::{Context, Result, ensure};
use crate::history::RetainedCompaction;
use crate::session::checks::CheckStatus;
use crate::session::input::UserInputContent;
use crate::session::provider::{ApprovalScope, PermissionApprovalEvent, PermissionDecision};
use crate::session::questions::QuestionRows;
use crate::session::phase::SessionPhase;
use crate::session::{
    Exchange, ExchangeClock, ExchangeInput, ExchangeNode, ExchangeOpening, ExchangeState,
    HistoryDisposition,
};
use forge_transcript::update::{EntryChange, TimelineOperation};

use super::{EntryEdits, Records};
use super::super::change::{StatusNotification, TimelineChange};
use super::super::{SessionTimeline, TimelineEntry, running_agents};

impl SessionTimeline {
    /// Insert an addressed, committed root opening into chronological transcript order.
    pub(crate) fn admit_root_exchange(
        &mut self,
        exchange: Arc<Exchange>,
        status: &SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelineChange>> {
        self.empty_history = None;
        self.fork_prefix = None;
        let records = &mut self.records;

        if !records.has_live_status(status_thoughts) {
            return Ok(None);
        }
        if exchange.session_id != records.session_id
            || exchange.agent_id != forge_thread_identity::primary_agent_id(&records.session_id)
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
            || records.entry_index.contains_key(&exchange.id)
            || records
                .latest_root_exchange()
                .is_some_and(|previous| previous.ordinal >= exchange.ordinal)
        {
            return Ok(None);
        }
        ensure!(
            records.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );

        let mut operation = Vec::new();
        let entry = TimelineEntry::Exchange {
            id: exchange.id.clone(),
            created_at_ms: exchange.created_at_ms,
            exchange,
            agent_summaries: Vec::new(),
        };
        let insertion = records.insertion_index(&entry);
        records.upsert(entry, insertion, &mut operation);
        let status_update = records.update_live_status(status);
        let edits = records.patch(operation, status_update);
        Ok(Some(self.render(edits)))
    }

    /// Install a committed resume or steering transfer on the exact waiting record it changed.
    pub(crate) fn append_turn_input(
        &mut self,
        previous: &Arc<Exchange>,
        source: &Arc<Exchange>,
        restarted: Vec<String>,
        status: &SessionPhase,
    ) -> Result<Option<TimelineChange>> {
        let records = &mut self.records;
        let Some(index) = records.exchange_position(&source.id) else {
            return Ok(None);
        };
        let TimelineEntry::Exchange { exchange, .. } = &mut records.entry_list[index] else {
            return Ok(None);
        };
        // Questions, derived rows and changed ownership require a full refresh.
        if !Arc::ptr_eq(exchange, previous)
            || records.status.is_none()
            || previous.elicitation().is_some()
            || source.elicitation().is_some()
            || previous.metrics.awaiting_user()
            || source.metrics.awaiting_user()
            || previous.input_message_id != source.input_message_id
        {
            return Ok(None);
        }
        ensure!(records.revision < forge_buffer::MAX_COUNTER, "timeline revision exhausted");
        let start = previous.source_node_count();
        let change = if start != source.source_node_count() {
            // Appending input can shift a trailing notice to a new anchor.
            let last = start.checked_sub(1).and_then(|index| previous.source_node(index));
            if previous.node_list.last().map(ExchangeNode::id) != last.map(ExchangeNode::id) {
                return Ok(None);
            }
            let ids = (start..source.source_node_count())
                .map(|index| match source.source_node(index) {
                    Some(ExchangeNode::ExchangeInput { prompt }) => Ok(prompt.id.clone()),
                    _ => crate::error::bail!("steering transfer published a non-input row"),
                })
                .collect::<Result<Vec<_>>>()?;
            Some(EntryChange::Accepted { ids, transcript_changed: true })
        } else if !restarted.is_empty() {
            Some(EntryChange::Consumed { ids: restarted, transcript_changed: true })
        } else if previous.clock != source.clock
            || previous.collection != source.collection
            || previous.awaiting_input() != source.awaiting_input()
        {
            Some(EntryChange::Content)
        } else {
            None
        };
        *exchange = Arc::clone(source);
        let operation = change.into_iter().map(|change| records.replace_entry(index, change)).collect();
        let status_update = records.update_live_status(status);
        let edits = records.patch(operation, status_update);
        Ok(Some(self.render(edits)))
    }

    /// The receipt's placement belongs to the exact exchange used to record it.
    pub(crate) fn can_append_input(&self, source: &Exchange) -> bool {
        self.records.status.is_some()
            && self.exchange(&source.id).is_some_and(|entry| std::ptr::eq(source, entry))
            && source.state() == ExchangeState::Running
            && source.collection.is_none()
            && !source.cancellation_requested
            && !source.awaiting_input()
            && !source.metrics.waiting_for_agent()
            && source.node_list.len() == source.source_node_count()
    }

    /// Publish the input already installed in the shared exchange.
    pub(crate) fn publish_input(
        &mut self,
        exchange_id: &str,
        input: &ExchangeInput,
        transcript_changed: bool,
        status: &SessionPhase,
    ) -> Result<TimelineChange> {
        let records = &mut self.records;
        let index = records.exchange_position(exchange_id).context("missing input exchange")?;
        ensure!(records.revision < forge_buffer::MAX_COUNTER, "timeline revision exhausted");
        let mut operation = Vec::new();
        if !input.is_check_result() {
            let change = EntryChange::Accepted { ids: vec![input.id.clone()], transcript_changed };
            operation.push(records.replace_entry(index, change));
        } else if transcript_changed {
            operation.push(records.replace_entry(index, EntryChange::Content));
        }
        let status = records.update_live_status(status);
        let edits = records.patch(operation, status);
        Ok(self.render(edits))
    }

    /// Swap in a committed plan change when the timeline still holds its exact starting point.
    pub(in crate::session) fn replace_plan_rows(
        &mut self,
        previous: &Arc<Exchange>,
        source: &Arc<Exchange>,
        status: &SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelineChange>> {
        let records = &mut self.records;
        if !records.has_live_status(status_thoughts) || source.elicitation().is_some() {
            return Ok(None);
        }
        let Some(index) = records.exchange_position(&source.id) else {
            return Ok(None);
        };
        let TimelineEntry::Exchange { exchange, .. } = &mut records.entry_list[index] else {
            return Ok(None);
        };
        if !Arc::ptr_eq(exchange, previous) {
            return Ok(None);
        }
        ensure!(records.revision < forge_buffer::MAX_COUNTER, "timeline revision exhausted");
        *exchange = Arc::clone(source);
        let operation = vec![records.replace_entry(index, EntryChange::Content)];
        let status_update = records.update_live_status(status);
        let edits = records.patch(operation, status_update);
        Ok(Some(self.render(edits)))
    }

    /// Publish the changed status and any rows affected by a live approval decision.
    pub(crate) fn publish_approval(
        &mut self,
        exchange: &Exchange,
        event: &PermissionApprovalEvent,
        activity_changed: bool,
        status: &SessionPhase,
    ) -> Result<Option<TimelineChange>> {

        let records = &mut self.records;
        let Some(index) = records.exchange_position(&exchange.id) else {
            return Ok(None);
        };
        ensure!(records.revision < forge_buffer::MAX_COUNTER, "timeline revision exhausted");
        let tool_changed = match event {
            PermissionApprovalEvent::Requested(_) => false,
            PermissionApprovalEvent::Resolved(resolution) => {
                matches!(resolution.scope, ApprovalScope::Item { .. })
                    && resolution.targets.iter().any(|target| {
                        !matches!(target.decision, PermissionDecision::Allow { .. })
                    })
            }
            PermissionApprovalEvent::Cancelled(cancellation) => {
                matches!(cancellation.scope, ApprovalScope::Item { .. })
            }
        };
        let redraw = tool_changed || (activity_changed && exchange.execution_started_at_ms().is_some());
        let operation = if redraw {
            Some(records.replace_entry(index, EntryChange::Content))
        } else if activity_changed {
            Some(TimelineOperation::ClockPaused {
                exchange_id: exchange.id.as_str().into(),
            })
        } else {
            None
        };
        let status = records.update_live_status(status);
        let edits = records.patch(operation.into_iter().collect(), status);
        Ok(Some(self.render(edits)))
    }

    /// Publish the clock and question rows after the active waits changed.
    pub(crate) fn publish_question_wait(
        &mut self,
        exchange: &Exchange,
        rows_changed: bool,
        status: &SessionPhase,
    ) -> Result<Option<TimelineChange>> {
        let records = &mut self.records;
        let Some(index) = records.exchange_position(&exchange.id) else {
            return Ok(None);
        };
        ensure!(records.revision < forge_buffer::MAX_COUNTER, "timeline revision exhausted");
        let mut operation = Vec::new();
        if rows_changed || exchange.execution_started_at_ms().is_some() {
            operation.push(records.replace_entry(index, EntryChange::Full));
        } else {
            operation.push(TimelineOperation::ClockPaused {
                exchange_id: exchange.id.as_str().into(),
            });
        }
        let status = records.update_live_status(status);
        let edits = records.patch(operation, status);
        Ok(Some(self.render(edits)))
    }

    /// Publish a durable compaction row while preserving the current foreground status.
    pub(crate) fn update_retained_exchange_compaction(
        &mut self,
        status_root: (&str, ExchangeState),
        edit: &RetainedCompaction,
        settled_phase: Option<SessionPhase>,
        status_thoughts: bool,
    ) -> Result<Option<TimelineChange>> {
        let edits = self.records.update_compaction(status_root, edit, settled_phase, status_thoughts)?;
        Ok(edits.map(|edits| self.render(edits)))
    }

    /// Publish the clock and stop labels already applied to the shared exchange.
    pub(crate) fn publish_exchange_pause(
        &mut self,
        exchange: &Exchange,
        changed: bool,
        status: SessionPhase,
        status_thoughts: bool,
    ) -> Result<TimelineChange> {
        let records = &mut self.records;
        let index = records
            .exchange_position(&exchange.id)
            .context("missing paused exchange")?;
        let operation = if !changed {
            Vec::new()
        } else if exchange.execution_started_at_ms().is_some() {
            vec![records.replace_entry(index, EntryChange::Full)]
        } else {
            vec![TimelineOperation::ClockPaused {
                exchange_id: exchange.id.as_str().into(),
            }]
        };
        let status = records.refresh_status(status, status_thoughts);
        let edits = records.patch(operation, status);
        Ok(self.render(edits))
    }

    /// Copy only the paused clock and labels while the staged exchange awaits settlement.
    pub(crate) fn copy_exchange_pause(
        &mut self,
        source: &Exchange,
        previous: ExchangeClock,
        status: &SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelineChange>> {
        let records = &mut self.records;
        let Some(index) = records.exchange_position(&source.id) else {
            return Ok(None);
        };
        if !records.has_live_status(status_thoughts) {
            return Ok(None);
        }
        let TimelineEntry::Exchange { exchange, .. } = &mut records.entry_list[index] else {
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
            records.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        let changed = exchange.clock != source.clock
            || exchange.metrics.user_wait_resume != source.metrics.user_wait_resume
            || exchange.collection != source.collection
            || exchange.cancellation_requested != source.cancellation_requested;
        if changed {
            let exchange = Arc::make_mut(exchange);
            exchange.clock = source.clock;
            exchange.metrics.user_wait_resume = source.metrics.user_wait_resume;
            exchange.collection = source.collection;
            exchange.cancellation_requested = source.cancellation_requested;
        }
        let operation = changed
            .then(|| TimelineOperation::ClockPaused {
                exchange_id: source.id.as_str().into(),
            })
            .into_iter()
            .collect();
        let status_update = records.update_live_status(status);
        let edits = records.patch(operation, status_update);
        Ok(Some(self.render(edits)))
    }

    /// Publish a status computed by a caller that left the retained root exchange unchanged.
    pub(crate) fn publish_root_status(
        &mut self,
        source: &Exchange,
        status: &SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelineChange>> {
        let records = &mut self.records;
        if !records.has_live_status(status_thoughts) {
            return Ok(None);
        }
        let Some(index) = records.exchange_position(&source.id) else {
            return Ok(None);
        };
        let TimelineEntry::Exchange { exchange, .. } = &records.entry_list[index] else {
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
                    .map(ExchangeNode::id)
                    != source
                        .source_node(tail)
                        .map(ExchangeNode::id)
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
            records.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );

        let status_update = records.update_live_status(status);
        let edits = records.patch(Vec::new(), status_update);
        Ok(Some(self.render(edits)))
    }

    pub(crate) fn hide_exchange(
        &mut self,
        exchange: &Exchange,
        status: SessionPhase,
        status_thoughts: bool,
    ) -> Result<TimelineChange> {
        let records = &mut self.records;
        ensure!(
            exchange.is_finished()
                && exchange.session_id == records.session_id
                && exchange.agent_id == forge_thread_identity::primary_agent_id(&records.session_id),
            "indexed settlement requires a completed root exchange"
        );
        let position = records.entry_position(&exchange.id);
        if let Some(index) = position {
            ensure!(
                records.root_exchanges.contains(&index),
                "indexed settlement lost its root entry"
            );
        }
        ensure!(records.revision < forge_buffer::MAX_COUNTER, "timeline revision exhausted");
        let status = records.refresh_status(status, status_thoughts);
        let mut operation = Vec::new();
        if let Some(index) = position {
            records.entry_list.remove(index);
            records.reindex();
            operation.push(TimelineOperation::Remove {
                index,
                id: exchange.id.clone(),
            });
        } else {
            // A saved page can include the opening before it reaches the live list.
            self.history_revision += 1;
        }
        records.removed_exchange.insert(exchange.id.clone());
        let edits = records.entry_edits(operation, status, true);
        Ok(self.render(edits))
    }

    /// Toggles the current status preview while retaining streamed messages and phase state.
    pub(crate) fn set_status_thoughts(&mut self, enabled: bool) -> Result<TimelineChange> {
        let records = &mut self.records;
        let mut status_update = None;
        if records
            .status
            .as_ref()
            .is_some_and(|state| state.status_thoughts != enabled)
        {
            ensure!(
                records.revision < forge_buffer::MAX_COUNTER,
                "timeline revision exhausted"
            );
            let running =
                running_agents(records.live_children.values().map(Arc::as_ref), enabled);
            let state = records.status.as_mut().expect("validated live status");
            state.status_thoughts = enabled;
            state.agents = running;
            status_update = Some(StatusNotification::from(&*state));
        }
        let edits = records.patch(Vec::new(), status_update);
        Ok(self.render(edits))
    }

    /// Publish a committed question change without replacing its exchange or session status.
    pub(crate) fn update_question_rows(
        &mut self,
        exchange_id: &str,
        questions: QuestionRows,
    ) -> Result<()> {
        let records = &mut self.records;
        let index = records
            .exchange_position(exchange_id)
            .context("question exchange is missing")?;
        ensure!(
            records.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        let TimelineEntry::Exchange { exchange, .. } = &mut records.entry_list[index] else {
            crate::error::bail!("timeline lost the question exchange");
        };
        if !questions.apply_shared(exchange) {
            return Ok(());
        }
        let operation = records.replace_entry(index, EntryChange::Full);
        let edits = records.patch(vec![operation], None);
        self.render(edits);
        Ok(())
    }

    /// Publish admission queue changes without adding a check result to history.
    pub(crate) fn update_check_queue(
        &mut self,
        activity: Option<CheckStatus>,
    ) -> Result<TimelineChange> {
        let records = &mut self.records;
        ensure!(
            records.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        let status_update = records.append_check_status(activity);
        let edits = records.patch(Vec::new(), status_update);
        Ok(self.render(edits))
    }
}

impl Records {
    fn update_compaction(
        &mut self,
        status_root: (&str, ExchangeState),
        edit: &RetainedCompaction,
        settled_phase: Option<SessionPhase>,
        status_thoughts: bool,
    ) -> Result<Option<EntryEdits>> {
        let (status_root_id, status_root_state) = status_root;
        let Some(root_index) = self.exchange_position(status_root_id) else {
            return Ok(None);
        };
        if !self.entry_list[root_index]
            .exchange()
            .is_some_and(|exchange| {
                exchange.session_id == self.session_id && exchange.state() == status_root_state
            })
        {
            return Ok(None);
        }
        if !self.has_live_status(status_thoughts) {
            return Ok(None);
        }
        let exchange_id = &edit.exchange_id;
        let Some(index) = self.exchange_position(exchange_id) else {
            return Ok(None);
        };
        let Some(exchange) = self.entry_list[index].exchange_mut() else {
            return Ok(None);
        };
        if exchange.session_id != self.session_id
            || !exchange.is_finished()
            || !exchange.matches_compaction(&edit.node, &edit.predecessor)
        {
            return Ok(None);
        }
        let settled = if exchange_id == status_root_id {
            let Some(phase) = settled_phase.filter(|_| exchange.collection.is_none()) else {
                return Ok(None);
            };
            Some(phase)
        } else {
            None
        };
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        let Some((_, changed)) = exchange.update_compaction(&edit.node) else {
            return Ok(None);
        };
        let phase = settled.map(|phase| {
            exchange
                .compaction_started_at_ms()
                .map_or(phase, |started_at_ms| SessionPhase::Compacting {
                    started_at_ms,
                    turn_waiting: false,
                })
        });
        let mut operation = Vec::new();
        if changed {
            operation.push(self.replace_entry(index, EntryChange::Content));
        }
        let status_update = phase
            .as_ref()
            .and_then(|phase| self.update_live_status(phase));
        Ok(Some(self.patch(operation, status_update)))
    }
}

#[cfg(test)]
mod test {
    use super::{SessionTimeline, TimelineOperation};
    use crate::session::timeline::TimelineEntry;

    #[test]
    fn repeated_question_rows_keep_the_active_exchange_shared() -> crate::error::Result<()> {
        use std::sync::Arc;
        use crate::session::{ExchangeNode, questions::QuestionRows};

        let mut exchange = crate::history::test::running_exchange("garden");
        exchange.node_list.push(ExchangeNode::question_row(
            "planting",
            forge_plan::PlanQuestionSet { id: "planting".into(), questions: Vec::new() },
            Some("Next spring".into()),
        ));
        exchange.reanchor_content();
        let active = Arc::new(exchange);
        let mut timeline = SessionTimeline::new(active.session_id.clone());
        timeline.initialize(vec![TimelineEntry::Exchange {
            id: active.id.clone(),
            created_at_ms: active.created_at_ms,
            exchange: Arc::clone(&active),
            agent_summaries: Default::default(),
        }])?;
        let repeated = QuestionRows::from_current(&active, &active);
        timeline.update_question_rows(&active.id, repeated)?;
        assert!(std::ptr::eq(timeline.exchange(&active.id).unwrap(), active.as_ref()));
        Ok(())
    }

    // Transcript clients cannot observe an exchange Arc retained before a question refresh.
    #[test]
    fn committed_answer_preserves_streamed_content_and_the_retained_snapshot()
    -> crate::error::Result<()> {
        use crate::session::ExchangeNode;
        use crate::session::questions::QuestionRows;
        use forge_exchange::question::{
            AnswerRoute, QuestionAnswer, QuestionContent, QuestionId, QuestionRecord,
            QuestionRequirement, QuestionResolution,
        };
        use forge_exchange::turn::test_support::{self, ObserveEvent as _};
        use std::sync::Arc;

        let mut exchange = crate::history::test::running_exchange("seedlings");
        let address = test_support::address(&exchange, "planting");
        exchange.start_turn(address.clone(), 30)?;
        let streamed = "The raised bed has room for six seedlings.";
        let message = test_support::message(
            &address,
            "bed-capacity",
            Some(forge_provider_api::AgentMessageRole::Commentary),
            streamed,
        );
        assert!(exchange.observe_event(&message, 31)?);
        let mut question = QuestionRecord {
            id: QuestionId::for_operation("planting-bed", 0),
            exchange_id: exchange.id.clone(),
            task_id: None,
            phase: None,
            requirement: QuestionRequirement::Required,
            answer_route: AnswerRoute::ToolResult,
            content: QuestionContent {
                revision: 1,
                header: "Planting bed".into(),
                question: "Which bed should hold the seedlings?".into(),
                options: Vec::new(),
            },
            previous: Vec::new(),
            resolution: QuestionResolution::Pending,
            discussion: Vec::new(),
        };
        let id = exchange.id.clone();
        let mut timeline = SessionTimeline::new(exchange.session_id.clone());
        timeline.initialize(vec![TimelineEntry::Exchange {
            id: id.clone(),
            created_at_ms: exchange.created_at_ms,
            exchange: Arc::new(exchange),
            agent_summaries: Default::default(),
        }])?;
        let pending = QuestionRows::for_exchange(
            timeline.exchange(&id).unwrap(),
            std::slice::from_ref(&question),
        )?
        .unwrap();
        timeline.update_question_rows(&id, pending)?;
        let retained = Arc::clone(timeline.live_exchange(&id).unwrap());

        question.resolution = QuestionResolution::Answered {
            answer: QuestionAnswer::Other {
                text: "Use the raised bed.".into(),
            },
            message_id: "choose-raised-bed".into(),
        };
        let answered = QuestionRows::for_exchange(&retained, &[question])?.unwrap();
        timeline.update_question_rows(&id, answered)?;

        let current = timeline.exchange(&id).unwrap();
        for (exchange, expected_answer) in [
            (retained.as_ref(), None),
            (current, Some("Use the raised bed.")),
        ] {
            let mut nodes = exchange.node_list.iter();
            let message = exchange.message_for_node(nodes.next().unwrap()).unwrap();
            assert_eq!(message.text(), streamed);
            assert!(matches!(
                nodes.next(),
                Some(ExchangeNode::QuestionPresented { answer, .. })
                    if answer.as_deref() == expected_answer
            ));
            assert!(nodes.next().is_none());
        }
        Ok(())
    }

    #[test]
    fn historical_compaction_replaces_one_retained_row_and_preserves_foreground_status()
    -> crate::error::Result<()> {
        use crate::history::RetainedCompaction;
        use crate::session::provider::{Compaction, CompactionState};
        use crate::session::phase::SessionPhase;
        use crate::session::{CompactionPredecessor, ExchangeNode, ExchangeOutcome, ExchangeState};

        let mut prior = crate::history::test::running_exchange("prior-compaction");
        let foreground = crate::history::test::running_exchange("foreground");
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
        let node = ExchangeNode::compaction(&prior.id, compaction.clone(), 44);
        let tail = node.id().to_owned();
        compaction.id = "new-operation".into();
        let late_compaction = ExchangeNode::compaction(&prior.id, compaction, 45);
        let session_id = foreground.session_id.clone();
        let prior_id = prior.id.clone();

        let foreground_id = foreground.id.clone();
        let phase = SessionPhase::Compacting {
            started_at_ms: 42,
            turn_waiting: true,
        };
        let entry = |exchange: crate::session::Exchange| TimelineEntry::Exchange {
            id: exchange.id.clone(),
            created_at_ms: exchange.created_at_ms,
            exchange: exchange.into(),
            agent_summaries: Default::default(),
        };
        let mut stream = SessionTimeline::new(session_id.clone());
        stream.initialize_with_status(
            vec![entry(prior), entry(foreground)],
            Some(crate::session::timeline::StatusState {
                id: format!("{session_id}:status"),
                status: phase.clone(),
                status_thoughts: false,
                agents: Vec::new(),
                checks: None,
            }),
        )?;
        let edit = RetainedCompaction {
            exchange_id: prior_id.clone(),
            node,
            predecessor,
        };
        let status_root = (foreground_id.as_str(), ExchangeState::Running);
        let patch = stream
            .records.update_compaction(status_root, &edit, None, false)?
            .expect("compatible historical compaction");
        assert!(matches!(
            patch.operation.as_slice(),
            [TimelineOperation::Replace { index: 0, .. }]
        ));
        assert!(matches!(stream.records.status(), Some(state) if state.status == phase));
        let retained = stream.records.exchange(&prior_id).unwrap();

        let compaction = retained.compactions().next().unwrap();
        assert_eq!(compaction.state, CompactionState::Completed);
        assert_eq!(compaction.completed_at_ms, Some(44));
        let revision = stream.revision();
        assert!(
            stream
                .records.update_compaction(status_root, &edit, None, false)?
                .expect("duplicate follows the same route")
                .change.is_empty()
        );
        let mut append = RetainedCompaction {
            exchange_id: prior_id.clone(),
            node: late_compaction,
            predecessor: CompactionPredecessor::Tail(Some("stale tail".into())),
        };
        assert!(
            stream
                .records.update_compaction(status_root, &append, None, false)?
                .is_none()
        );
        assert_eq!(stream.revision(), revision);
        append.predecessor = CompactionPredecessor::Tail(Some(tail));
        let patch = stream
            .records.update_compaction(status_root, &append, None, false)?
            .expect("matched tail admits a late compaction");
        assert!(matches!(
            patch.operation.as_slice(),
            [TimelineOperation::Replace { index: 0, .. }]
        ));
        assert!(matches!(stream.records.status(), Some(state) if state.status == phase));
        let retained = stream.records.exchange(&prior_id).unwrap();
        assert_eq!(retained.compactions().count(), 2);
        Ok(())
    }
}
