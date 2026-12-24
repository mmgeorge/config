//! Keep one exchange available to the session across provider turns.
//!
//! The session keeps the record in its timeline. The active turn shares that allocation
//! and returns its final edits when it finishes.

use std::sync::{Arc, atomic::Ordering};

use forge_protocol::message::SessionEvent;
use forge_provider_api::ProviderEvent;

use crate::error::{Context, Result};
use crate::session::provider::{HarnessEvent, ProviderInput};
use crate::session::timeline::{SessionTimeline, TimelineChange};
use crate::session::{Exchange, ExchangeCollection, ExchangeState};

use super::{Session, SessionUpdate, reported_edits};

/// Identify the input that can start the next turn of an open exchange.
pub(super) enum WaitFor {
    /// A required question still needs its answer delivered to the provider.
    QuestionAnswer,
    /// A pending check can supply the next input to this exchange.
    CheckResults,
}

/// Share the session's exchange while a provider turn is running.
pub(crate) struct ActiveExchange {
    record: Option<Arc<Exchange>>,
}

/// Keep the checkpoint, permissions and last input across turns of the same exchange.
pub(super) struct ExchangeRuntime {
    turn_status: Option<forge_provider_api::SanitizedMessage>,
    pub(super) access_label: Option<&'static str>,
    pub(super) task_permit: Option<crate::session::tasks::TaskPermit>,
    pub(super) checkpoint: Option<crate::session::checkpoints::CheckpointTask>,
    pub(super) tool_gate: Option<crate::session::checkpoints::ToolGate>,
    pub(super) exchange_id: forge_provider_api::ExchangeId,
    state: ExchangeRunState,
    pub(super) last_turn_input: Option<(crate::session::provider::InvocationScope, ProviderInput)>,
    /// Whether Stop may still restore the opening prompt, subject to native send evidence.
    pub(super) can_restore_prompt: bool,
}

/// Track who may continue an exchange independently of its elapsed-time clock.
#[derive(Clone, Copy, Eq, PartialEq)]
enum ExchangeRunState {
    /// The session is starting, running or stopping a turn.
    Foreground,
    /// The same exchange can accept an answer, check result or restart.
    Waiting,
    /// Only the original closing checkpoint still needs the runtime.
    Closing,
}

/// Read the turn that can receive input or checks after applying queued events.
pub(super) struct CurrentTurn {
    pub(super) exchange: Option<Arc<Exchange>>,
    pub(super) waiting_for_checks: bool,
}

impl CurrentTurn {
    /// Skip the previous provider call while its checks are still running.
    pub(super) fn steering_scope(&self) -> Option<&crate::session::provider::InvocationScope> {
        if self.waiting_for_checks {
            return None;
        }
        Some(&self.exchange.as_ref()?.turn.last()?.provider().scope)
    }
}

impl Session {
    /// Apply pending events before choosing the turn for input, a check or Stop.
    pub(super) fn drain_events_and_read_turn(&mut self) -> Result<(Vec<SessionEvent>, CurrentTurn)> {
        let events = self.drain_session_events()?;
        let exchange = self.current_exchange()?;
        let waiting_for_checks = match &exchange {
            Some(exchange) if exchange.is_waiting() => {
                self.observer.check_runner.has_pending_checks(&exchange.id)?
            }
            _ => false,
        };
        Ok((events, CurrentTurn { exchange, waiting_for_checks }))
    }

    /// Revalidate a selected waiting exchange without silently continuing a different request.
    pub(crate) fn can_resume_exchange(
        &self,
        target: &crate::session::provider::ExchangeId,
    ) -> Result<bool> {
        let Some(selected) = self.live_exchange(target.as_str())? else {
            return Ok(false);
        };
        crate::error::ensure!(
            self.current_exchange()?
                .is_some_and(|current| current.id == selected.id)
                && SessionTimeline::lock(&self.observer.timeline)?
                    .can_resume(&selected.id),
            "waiting exchange changed before reconfiguration dispatch"
        );
        Ok(true)
    }

    /// Refresh the status after a committed queue change while no exchange runs.
    ///
    /// Between turns the status shows the next queued turn as already `Working`
    /// (`hand_off_phase`). An input command, such as an edit reservation or a removal, can
    /// withdraw that message without any exchange event, and the status would keep predicting
    /// a turn that never starts. A running exchange owns the status, so nothing changes then.
    pub(crate) fn refresh_idle_status(&mut self) -> Result<Vec<SessionEvent>> {
        if self.current_exchange()?.is_some() {
            return Ok(Vec::new());
        }
        Ok(self.publish_idle_status()?.document_event()?.into_iter().collect())
    }

    /// Capture the unfinished exchange before collecting work for a task mutation.
    pub(crate) fn task_notice_placement(
        &self,
    ) -> Result<Option<crate::session::timeline::TimelinePlacement>> {
        Ok(self
            .current_exchange()?
            .as_deref()
            .map(crate::session::timeline::TimelinePlacement::exchange))
    }

    pub(crate) fn background_interrupt_scope(
        &self,
    ) -> Result<Option<crate::session::provider::InvocationScope>> {
        Ok(self.current_exchange()?
            .as_deref()
            .and_then(Exchange::background_interrupt_scope)
            .cloned())
    }

    /// Get the current exchange that still owns an undelivered check result.
    pub(crate) fn exchange_awaiting_checks(
        &self,
    ) -> Result<Option<crate::session::provider::ExchangeId>> {
        let exchange_id = match self.waiting_exchange_id() {
            Some(id) => Some(id.to_owned()),
            None => SessionTimeline::lock(&self.observer.timeline)?
                .running_root_exchange_id()
                .map(str::to_owned),
        };
        let Some(exchange_id) = exchange_id else {
            return Ok(None);
        };
        Ok(self
            .observer.check_runner.has_pending_checks(&exchange_id)?
            .then(|| crate::session::provider::ExchangeId::from(exchange_id.as_str())))
    }

    /// Restore the two fields changed by a question while the turn was waiting.
    pub(super) fn restore_question_state(
        &self,
        exchange: &mut crate::session::Exchange,
    ) -> Result<()> {
        let timeline = super::SessionTimeline::lock(&self.observer.timeline)?;
        if let Some(current) = timeline.exchange(&exchange.id) {
            exchange.set_elicitation(current.elicitation().cloned());
            exchange.set_awaiting_input(current.awaiting_input());
        }
        Ok(())
    }

    /// Prefer the exchange waiting for input over a newer queued opening.
    pub(super) fn current_exchange(&self) -> Result<Option<Arc<Exchange>>> {
        let timeline = SessionTimeline::lock(&self.observer.timeline)?;
        Ok(self.waiting_exchange_id()
            .and_then(|id| timeline.live_exchange(id))
            .or_else(|| timeline.unfinished_exchange())
            .cloned())
    }

    pub(crate) fn waiting_exchange_id(&self) -> Option<&str> {
        let runtime = self.exchange_runtime.as_ref()?;
        (runtime.state == ExchangeRunState::Waiting).then(|| runtime.exchange_id.as_str())
    }

    pub(super) fn waiting_exchange(&self) -> Result<Option<Arc<Exchange>>> {
        let Some(id) = self.waiting_exchange_id() else {
            return Ok(None);
        };
        self.live_exchange(id)
    }

    pub(super) fn live_exchange(&self, id: &str) -> Result<Option<Arc<Exchange>>> {
        Ok(SessionTimeline::lock(&self.observer.timeline)?
            .live_exchange(id)
            .filter(|exchange| exchange.session_id == self.info.id)
            .cloned())
    }

    pub(super) fn finalizing_exchange(&self) -> Result<Option<Arc<Exchange>>> {
        Ok(SessionTimeline::lock(&self.observer.timeline)?.finalizing_exchange().cloned())
    }

    /// Include completed records so late acknowledgements can't reopen a stopped exchange.
    pub(super) fn exchange_for_settlement(&self, id: &str) -> Result<Option<Exchange>> {
        Ok(SessionTimeline::lock(&self.observer.timeline)?.exchange(id).cloned())
    }

    pub(super) fn begin_exchange_runtime(&mut self, exchange: &Exchange, now_ms: i64) -> Result<()> {
        self.require_restore_recovered()?;
        self.reported_edits = Some(reported_edits::RootEdits::open(exchange));
        let tool_gate = self
            .checkpoint
            .as_ref()
            .map(|_| crate::session::checkpoints::ToolGate::new());
        let checkpoint = self.checkpoint.clone().map(|checkpoint| {
            let objects = self.store.objects.clone();
            let repositories = Arc::clone(&self.runtime.repositories);
            let session_id = self.info.id.clone();
            crate::session::checkpoints::CheckpointTask(tokio::spawn(async move {
                checkpoint
                    .capture(&objects, &repositories, &session_id, now_ms)
                    .await
                    .map_err(|source| {
                        crate::session::checkpoints::CheckpointCaptureError::SnapshotCapture {
                            source: Box::new(source),
                        }
                    })
            }))
        });
        let mut runtime = self.exchange_resources(exchange)?;
        runtime.checkpoint = checkpoint;
        runtime.tool_gate = tool_gate;
        // A paused task still needs its starting exchange after an interrupt.
        runtime.can_restore_prompt = !matches!(
            exchange.opening,
            crate::session::ExchangeOpening::TaskStarted { .. }
        );
        self.exchange_runtime = Some(runtime);
        Ok(())
    }

    pub(super) fn resume_exchange_runtime(&mut self, exchange: &Exchange) -> Result<()> {
        self.require_restore_recovered()?;
        if self
            .reported_edits
            .as_ref()
            .is_some_and(|edits| edits.exchange_id.as_str() != exchange.id)
        {
            self.reported_edits = None;
        }
        self.exchange_runtime = Some(self.exchange_resources(exchange)?);
        Ok(())
    }

    pub(super) fn exchange_resources(&self, exchange: &Exchange) -> Result<ExchangeRuntime> {
        Ok(ExchangeRuntime {
            turn_status: None,
            access_label: None,
            task_permit: self
                .tasks
                .current()?
                .filter(|task| task.entry_accepted())
                .map(|task| task.permit()),
            checkpoint: None,
            tool_gate: None,
            exchange_id: exchange.id.as_str().into(),
            state: ExchangeRunState::Foreground,
            last_turn_input: None,
            can_restore_prompt: false,
        })
    }

    /// Keep the last checkpoint and question changes when the provider yields to the session.
    pub(super) fn wait_for_next_turn(
        &self,
        active: &mut ActiveExchange,
        runtime: &mut ExchangeRuntime,
    ) -> Result<()> {
        self.retain_exchange(active)?;
        runtime.state = ExchangeRunState::Waiting;
        Ok(())
    }

    /// Keep committed changes available even if publishing the document failed.
    pub(super) fn retain_exchange(&self, active: &mut ActiveExchange) -> Result<()> {
        let mut timeline = SessionTimeline::lock(&self.observer.timeline)?;
        active.share(&mut timeline)?.context("active exchange is missing from the session")?;
        Ok(())
    }

    /// Release delivery rights after a successful close. A deferred checkpoint keeps its resources.
    pub(super) fn finish_exchange_runtime(&mut self, exchange: &Exchange) {
        if exchange.state() == ExchangeState::Finalizing {
            if let Some(runtime) = self.exchange_runtime.as_mut()
                .filter(|runtime| runtime.exchange_id.as_str() == exchange.id)
            {
                runtime.state = ExchangeRunState::Closing;
            }
        } else {
            self.release_exchange_runtime(&exchange.id);
        }
    }

    pub(super) fn release_exchange_runtime(&mut self, id: &str) {
        self.exchange_runtime.take_if(|runtime| runtime.exchange_id.as_str() == id);
    }
}

impl ActiveExchange {
    pub(crate) fn new(record: impl Into<Arc<Exchange>>) -> Self {
        Self { record: Some(record.into()) }
    }

    pub(crate) fn record(&self) -> &Exchange {
        self.record.as_deref().expect("foreground exchange")
    }

    /// Borrow the exchange held by the session.
    pub(super) fn record_mut(&mut self) -> &mut Exchange {
        Arc::make_mut(self.shared_mut())
    }

    pub(super) fn shared_mut(&mut self) -> &mut Arc<Exchange> {
        self.record.as_mut().expect("foreground exchange")
    }

    /// Release the foreground reference while the session holds the timeline lock.
    /// Restore it even when the provider event fails validation.
    pub(super) fn update<T>(
        &mut self,
        timeline: &mut SessionTimeline,
        apply: impl FnOnce(&mut Exchange) -> Result<T>,
    ) -> Result<T> {
        let Some(shared) = self.share(timeline)? else {
            return apply(self.record_mut());
        };
        self.record.take();
        let result = apply(Arc::make_mut(shared));
        self.record = Some(Arc::clone(shared));
        result
    }

    /// Keep question, plan and check rows that changed independently of the foreground.
    fn share<'a>(&mut self, timeline: &'a mut SessionTimeline) -> Result<Option<&'a mut Arc<Exchange>>> {
        let Some(shared) = timeline.exchange_mut(&self.record().id) else {
            return Ok(None);
        };
        if !Arc::ptr_eq(shared, self.shared_mut()) {
            super::timeline::events::merge_rows(shared, self.record_mut(), None)?;
            *shared = Arc::clone(self.shared_mut());
        }
        Ok(Some(shared))
    }

    pub(crate) fn stop_and_hide(
        &mut self,
        store: &mut crate::history::HistoryStore,
        now_ms: i64,
    ) -> Result<()> {
        store.stop_and_hide_exchange(self.record_mut(), now_ms, &[])
    }

    pub(crate) fn prepare_failure(&mut self, error: Option<String>) {
        self.record_mut().set_awaiting_input(false);
        self.record_mut().finalization_error = error;
    }

    pub(crate) fn set_finalization_error(&mut self, diagnostic: String) {
        self.record_mut().finalization_error = Some(diagnostic);
    }

    pub(crate) fn append_checkpoint_diagnostic(&mut self, diagnostic: String) {
        match &mut self.record_mut().finalization_error {
            Some(original) => {
                original.push('\n');
                original.push_str(&diagnostic);
            }
            None => self.record_mut().finalization_error = Some(diagnostic),
        }
    }
}

impl ExchangeRuntime {
    pub(super) fn begin_turn(&mut self) {
        self.state = ExchangeRunState::Foreground;
    }

    pub(super) fn update_turn_status(
        &mut self,
        exchange: &Exchange,
        observation: &HarnessEvent,
    ) -> Option<SessionUpdate> {
        use forge_provider_api::{FinishedItem, ItemEvent, ItemStart, TurnEvent};
        let HarnessEvent::Native { event, scope, .. } = observation else {
            return None;
        };
        // Background output from an earlier turn must not clear the current pause.
        let turn = exchange.turn.last()?;
        if scope.invocation()? != &turn.provider().scope {
            return None;
        }
        let next = match event.as_ref() {
            ProviderEvent::Turn {
                event: TurnEvent::Status(message),
                ..
            } if turn.state() == forge_exchange::turn::TurnState::Running => message.as_ref(),
            ProviderEvent::Turn {
                event: TurnEvent::Completed(_),
                ..
            } => None,
            ProviderEvent::Item {
                event:
                    ItemEvent::Started(ItemStart::UserMessage(_))
                    | ItemEvent::Completed(FinishedItem::UserMessage(_)),
                ..
            } => return None,
            ProviderEvent::Item { .. } => None,
            _ => return None,
        };
        if self.turn_status.as_ref() == next {
            return None;
        }
        self.turn_status = next.cloned();
        Some(SessionUpdate::TurnStatus {
            message: next.cloned(),
        })
    }

    pub(super) fn tools_blocked(&self) -> bool {
        self.tool_gate.as_ref().is_some_and(|gate| !gate.ready())
    }
}

impl Drop for ExchangeRuntime {
    fn drop(&mut self) {
        if let Some(gate) = &self.tool_gate {
            gate.complete(Err(
                crate::session::checkpoints::CheckpointGateError::GateClosed,
            ));
        }
    }
}

impl Session {
    pub(super) fn refresh_indexed_exchange(&self, exchange_id: &str) -> Result<TimelineChange> {
        self.check_history_writer()?;
        SessionTimeline::lock(&self.observer.timeline)?
            .refresh_indexed_exchange(&self.store, exchange_id)
    }

    pub(super) fn check_history_writer(&self) -> Result<()> {
        if let Some(failure) = self.store.history_write_failure(&self.info.id) {
            return Err(failure.into());
        }
        Ok(())
    }

    pub(super) fn update_live_exchange(&self, exchange: Exchange) -> Result<TimelineChange> {
        self.publish_exchange(&mut Arc::new(exchange))
    }

    /// Merge question and task rows once, keeping the exchange shared with session readers.
    pub(super) fn publish_exchange(&self, exchange: &mut Arc<Exchange>) -> Result<TimelineChange> {
        self.attach_exchange_notices(exchange)?;
        let status = self.exchange_status(Some(exchange))?;
        let questions = self.live_question_rows(exchange)?;
        let settled = exchange.is_finished().then(|| exchange.id.clone());
        let patch = SessionTimeline::lock(&self.observer.timeline)?
            .update_live_with_questions(
                Some(exchange),
                status,
                self.observer.status_thoughts.load(Ordering::Relaxed),
                questions,
            )?;
        if let Some(id) = settled {
            self.observer
                .session_cache
                .release_task_notices(&id)?;
        }
        Ok(patch)
    }

    /// Replace the staged plan rows, keeping any questions or notices added during the write.
    pub(super) fn update_plan_rows(
        &self,
        previous: &Arc<Exchange>,
        active: &mut ActiveExchange,
    ) -> Result<TimelineChange> {
        let status = self.exchange_status(Some(active.record()))?;
        let patch = SessionTimeline::lock(&self.observer.timeline)?.replace_plan_rows(
            previous,
            active.shared_mut(),
            &status,
            self.observer.status_thoughts.load(Ordering::Relaxed),
        )?;
        match patch {
            Some(patch) => Ok(patch),
            None => self.publish_exchange(active.shared_mut()),
        }
    }

    /// Redraw after an entry changes sections or moves within a section.
    pub(super) fn refresh_live_exchange(&self, active: &mut ActiveExchange) -> Result<TimelineChange> {
        let exchange = active.record();
        let phase = self.exchange_status(Some(exchange))?;
        let patch = SessionTimeline::lock(&self.observer.timeline)?
            .refresh_exchange(&exchange.id, &phase)?;
        match patch {
            Some(patch) => Ok(patch),
            None => self.publish_exchange(active.shared_mut()),
        }
    }

    pub(crate) fn timeline(&self) -> Arc<std::sync::Mutex<SessionTimeline>> {
        Arc::clone(&self.observer.timeline)
    }

    /// Reconcile durable state into the next session-local timeline revision.
    pub(super) fn reconcile_timeline(&self) -> Result<TimelineChange> {
        let retained = SessionTimeline::lock(&self.observer.timeline)?.live_root_exchange_ids();
        let mut snapshot = self.observer.reconcile(self, &retained)?;
        let retired = snapshot.retired_task_notices.take();
        let (entries, status) = snapshot.into_timeline();
        SessionTimeline::lock(&self.observer.timeline)?
            .reconcile_with_status_thoughts(
                &self.store,
                entries,
                Some(status),
                self.observer.status_thoughts.load(Ordering::Relaxed),
                retired,
            )
    }

    pub(super) fn update_exchange_status(&self, exchange: &Exchange) -> Result<TimelineChange> {
        let status = self.exchange_status(Some(exchange))?;
        let status_thoughts = self.observer.status_thoughts.load(Ordering::Relaxed);
        let patch = SessionTimeline::lock(&self.observer.timeline)?
            .publish_root_status(exchange, &status, status_thoughts)?;
        match patch {
            Some(patch) => Ok(patch),
            None => self.update_live_exchange(exchange.clone()),
        }
    }

    pub(super) fn publish_idle_status(&mut self) -> Result<TimelineChange> {
        let status = self.exchange_status(None)?;
        SessionTimeline::lock(&self.observer.timeline)?
            .update_live_with_questions(
                None,
                status,
                self.observer.status_thoughts.load(Ordering::Relaxed),
                None,
            )
    }

    /// Freeze the exchange clock before the turn starts finalization.
    pub(super) fn pause_exchange(&self, active: &mut ActiveExchange) -> Result<TimelineChange> {
        self.update_paused_exchange(active, Exchange::pause)
    }

    /// Freeze the clock and publish the next turn's waiting state together.
    pub(super) fn pause_for_next_turn(
        &self,
        active: &mut ActiveExchange,
        input: WaitFor,
    ) -> Result<TimelineChange> {
        let mut timeline = SessionTimeline::lock(&self.observer.timeline)?;
        let exchange = active.record_mut();
        exchange.pause(self.clock.now_ms());
        if matches!(input, WaitFor::QuestionAnswer) {
            exchange.set_awaiting_input(true);
        }
        self.attach_exchange_notices(active.shared_mut())?;
        let exchange = active.record();
        let status = self.exchange_status(Some(exchange))?;
        let questions = self.live_question_rows(exchange)?;
        timeline.update_live_with_questions(
            Some(active.shared_mut()),
            status,
            self.observer.status_thoughts.load(Ordering::Relaxed),
            questions,
        )
    }

    /// Edit only the clock, its resume flag, or the collection and cancellation labels.
    ///
    /// Measure time and publish under one lock so a concurrent resize cannot draw a
    /// later running time before installing the pause.
    pub(super) fn update_paused_exchange(
        &self,
        active: &mut ActiveExchange,
        update: impl FnOnce(&mut Exchange, i64),
    ) -> Result<TimelineChange> {
        let mut timeline = SessionTimeline::lock(&self.observer.timeline)?;
        let now_ms = self.clock.now_ms();
        let status_thoughts = self.observer.status_thoughts.load(Ordering::Relaxed);
        if timeline
            .exchange(&active.record().id)
            .is_some_and(|exchange| std::ptr::eq(exchange, active.record()))
        {
            crate::error::ensure!(
                timeline.revision() < forge_buffer::MAX_COUNTER,
                "timeline revision exhausted"
            );
            let (changed, status) = active.update(&mut timeline, |exchange| {
                let before = pause_fields(exchange);
                update(exchange, now_ms);
                let status = self.exchange_status(Some(exchange)).inspect_err(|_| {
                    (
                        exchange.clock,
                        exchange.metrics.user_wait_resume,
                        exchange.collection,
                        exchange.cancellation_requested,
                    ) = before;
                })?;
                Ok((before != pause_fields(exchange), status))
            })?;
            return timeline.publish_exchange_pause(
                active.record(),
                changed,
                status,
                status_thoughts,
            );
        }

        // A staged record may also hold changes that must wait for finalization.
        let exchange = active.record_mut();
        let previous = exchange.clock;
        update(exchange, now_ms);
        let status = self.exchange_status(Some(exchange))?;
        if let Some(patch) =
            timeline.copy_exchange_pause(exchange, previous, &status, status_thoughts)?
        {
            return Ok(patch);
        }
        self.attach_exchange_notices(active.shared_mut())?;
        let questions = self.live_question_rows(active.record())?;
        timeline.update_live_with_questions(
            Some(active.shared_mut()),
            status,
            status_thoughts,
            questions,
        )
    }

    fn attach_exchange_notices(&self, exchange: &mut Arc<Exchange>) -> Result<()> {
        let notices = self.observer.session_cache.exchange_task_notices(&exchange.id)?;
        if !notices.is_empty() {
            crate::session::timeline::events::insert_task_notices(Arc::make_mut(exchange), notices)?;
        }
        Ok(())
    }

    /// Place the question store's current rows alongside the proposed source update.
    ///
    /// A live update otherwise rebuilds the presented exchange from its record and carries the
    /// question rows over from the previous frame, so an answer the store accepted while the turn
    /// that asked runs, such as one returned to a waiting `question_ask`, kept reading `Awaiting
    /// answer` until the next full snapshot. `None` means no question belongs to the exchange.
    fn live_question_rows(
        &self,
        exchange: &Exchange,
    ) -> Result<Option<crate::session::questions::QuestionRows>> {
        let questions = self.observer.questions.exchange_questions(&exchange.id)?;
        crate::session::questions::QuestionRows::for_exchange(exchange, &questions)
    }

    pub(super) fn exchange_status(
        &self,
        exchange: Option<&Exchange>,
    ) -> Result<crate::session::phase::SessionPhase> {
        let runtime = self.observer.session_cache.runtime()?;
        let mut status = crate::session::phase::SessionPhase::resolve(
            runtime.active_plan(),
            exchange,
        );
        let waiting = if matches!(
            status,
            crate::session::phase::SessionPhase::Idle
                | crate::session::phase::SessionPhase::Paused { .. }
        ) && let Some(exchange) =
            exchange.filter(|exchange| exchange.is_waiting() && !exchange.cancellation_requested)
        {
            self.observer.check_runner.has_pending_checks(&exchange.id)?
        } else {
            false
        };
        if waiting {
            status =
                crate::session::phase::SessionPhase::working_between_turns(exchange);
        }
        if let Some(task) = &runtime.active_task {
            match &task.workflow {
                crate::session::tasks::WorkflowSnapshot::Implement { execution } => {
                    status.apply_execution(&execution.record)
                }
                _ if task.status() == crate::session::tasks::TaskStatus::Paused => {
                    status = status.paused()
                }
                _ => {}
            }
        }
        Ok(self
            .observer
            .hand_off_phase(runtime.active_task.as_ref(), status)?
            .blocked_by(runtime.active_task.as_ref()))
    }

    #[cfg(test)]
    pub(super) async fn test_open_exchange(&mut self, text: &str, now_ms: i64) -> Result<Exchange> {
        let mut updates = Vec::new();
        let opening = crate::session::ExchangeOpening::user_text(text.to_owned());
        let mut exchange = self.new_exchange(text, opening, now_ms, &mut updates)?;
        exchange.metrics.live_edits = Some(Default::default());
        self.store.save_allocated_exchange_opening(&mut exchange, None, None)?;
        self.pending_updates(updates)?.publish().await?;
        Ok(exchange)
    }
}

fn pause_fields(
    exchange: &Exchange,
) -> (crate::session::ExchangeClock, bool, Option<ExchangeCollection>, bool) {
    (
        exchange.clock,
        exchange.metrics.user_wait_resume,
        exchange.collection,
        exchange.cancellation_requested,
    )
}
