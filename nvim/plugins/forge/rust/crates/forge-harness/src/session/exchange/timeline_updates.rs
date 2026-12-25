//! Update the shared exchange and its transcript under the timeline lock.

use std::sync::{Arc, atomic::Ordering};

use forge_protocol::message::SessionEvent;

use crate::error::{Context, Result};
use crate::session::{ActiveExchange, Exchange, ExchangeCollection, Session};
use crate::session::timeline::{SessionTimeline, TimelineChange};
use crate::session::view::{SessionMetadata, TimelineSnapshot};
use crate::workspace::WorkspaceKind;

impl ActiveExchange {
    /// Release the request reference while the session holds the timeline lock.
    /// Restore it even when the provider event fails validation.
    pub(in crate::session) fn update<T>(
        &mut self,
        timeline: &mut SessionTimeline,
        apply: impl FnOnce(&mut Exchange) -> Result<T>,
    ) -> Result<T> {
        let Some(shared) = self.share(timeline)? else {
            return apply(self.record_mut());
        };
        self.release_record();
        let result = apply(Arc::make_mut(shared));
        self.attach(Arc::clone(shared));
        result
    }

    /// Keep question, plan and check rows that changed independently of the request.
    fn share<'a>(&mut self, timeline: &'a mut SessionTimeline) -> Result<Option<&'a mut Arc<Exchange>>> {
        let Some(shared) = timeline.exchange_mut(&self.record().id) else {
            return Ok(None);
        };
        if !Arc::ptr_eq(shared, self.shared_mut()) {
            crate::session::timeline::events::merge_rows(shared, self.record_mut(), None)?;
            *shared = Arc::clone(self.shared_mut());
        }
        Ok(Some(shared))
    }
}

impl Session {
    /// Keep committed changes available even if publishing the document failed.
    pub(in crate::session) fn retain_exchange(&self, active: &mut ActiveExchange) -> Result<()> {
        let mut timeline = SessionTimeline::lock(&self.view.timeline)?;
        active.share(&mut timeline)?.context("active exchange is missing from the session")?;
        Ok(())
    }

    pub(in crate::session) fn refresh_indexed_exchange(&self, exchange_id: &str) -> Result<TimelineChange> {
        self.check_history_writer()?;
        SessionTimeline::lock(&self.view.timeline)?
            .refresh_indexed_exchange(&self.store, exchange_id)
    }

    pub(in crate::session) fn check_history_writer(&self) -> Result<()> {
        if let Some(failure) = self.store.history_write_failure(&self.info.id) {
            return Err(failure.into());
        }
        Ok(())
    }

    pub(in crate::session) fn update_live_exchange(&self, exchange: Exchange) -> Result<TimelineChange> {
        self.update_shared_exchange(&mut Arc::new(exchange))
    }

    /// Merge question and task rows once, keeping the exchange shared with session readers.
    pub(in crate::session) fn update_shared_exchange(&self, exchange: &mut Arc<Exchange>) -> Result<TimelineChange> {
        self.attach_exchange_notices(exchange)?;
        let status = self.exchange_status(Some(exchange))?;
        let questions = self.live_question_rows(exchange)?;
        let settled = exchange.is_finished().then(|| exchange.id.clone());
        let patch = SessionTimeline::lock(&self.view.timeline)?
            .update_live_with_questions(
                Some(exchange),
                status,
                self.view.status_thoughts.load(Ordering::Relaxed),
                questions,
            )?;
        if let Some(id) = settled {
            self.view
                .session_cache
                .release_task_notices(&id)?;
        }
        Ok(patch)
    }

    /// Replace the staged plan rows, keeping any questions or notices added during the write.
    pub(in crate::session) fn update_plan_rows(
        &self,
        previous: &Arc<Exchange>,
        active: &mut ActiveExchange,
    ) -> Result<TimelineChange> {
        let status = self.exchange_status(Some(active.record()))?;
        let patch = SessionTimeline::lock(&self.view.timeline)?.replace_plan_rows(
            previous,
            active.shared_mut(),
            &status,
            self.view.status_thoughts.load(Ordering::Relaxed),
        )?;
        match patch {
            Some(patch) => Ok(patch),
            None => self.update_shared_exchange(active.shared_mut()),
        }
    }

    /// Redraw after an entry changes sections or moves within a section.
    pub(in crate::session) fn refresh_live_exchange(&self, active: &mut ActiveExchange) -> Result<TimelineChange> {
        let exchange = active.record();
        let phase = self.exchange_status(Some(exchange))?;
        let patch = SessionTimeline::lock(&self.view.timeline)?
            .refresh_exchange(&exchange.id, &phase)?;
        match patch {
            Some(patch) => Ok(patch),
            None => self.update_shared_exchange(active.shared_mut()),
        }
    }

    pub(crate) fn timeline(&self) -> Arc<std::sync::Mutex<SessionTimeline>> {
        Arc::clone(&self.view.timeline)
    }

    /// Reconcile durable state into the next session-local timeline revision.
    pub(in crate::session) fn reconcile_timeline(&self) -> Result<TimelineChange> {
        let retained = SessionTimeline::lock(&self.view.timeline)?.live_root_exchange_ids();
        let TimelineSnapshot { entries, status, retired_notices } = self.view.reconcile(
            &self.store, &self.info, self.snapshot_metadata(), &retained,
        )?;
        SessionTimeline::lock(&self.view.timeline)?
            .reconcile_with_status_thoughts(
                &self.store,
                entries,
                Some(status),
                self.view.status_thoughts.load(Ordering::Relaxed),
                retired_notices,
            )
    }

    /// Capture the session metadata for the next view revision.
    pub(in crate::session) fn snapshot_metadata(&self) -> SessionMetadata {
        SessionMetadata {
            revision: self.view.snapshot_revision.fetch_add(1, Ordering::Relaxed) + 1,
            capability: self.capability.clone(),
            manifest: self.latest_manifest.clone(),
            no_checkpoint: !self.info.git_checkpoints_enabled()
                || matches!(self.runtime.workspace_kind, WorkspaceKind::Untracked(_)),
            context_usage: self.info.context_usage.clone(),
            compaction_started_at_ms: self.standalone_compaction_start(),
        }
    }

    pub(in crate::session) fn update_exchange_status(&self, exchange: &Exchange) -> Result<TimelineChange> {
        let status = self.exchange_status(Some(exchange))?;
        let status_thoughts = self.view.status_thoughts.load(Ordering::Relaxed);
        let patch = SessionTimeline::lock(&self.view.timeline)?
            .update_root_status(exchange, &status, status_thoughts)?;
        match patch {
            Some(patch) => Ok(patch),
            None => self.update_live_exchange(exchange.clone()),
        }
    }

    /// Clear the predicted working status when the next queued input is withdrawn.
    pub(crate) fn refresh_idle_status(&mut self) -> Result<Vec<SessionEvent>> {
        if self.current_exchange()?.is_some() {
            return Ok(Vec::new());
        }
        Ok(self.idle_status_change()?.document_event()?.into_iter().collect())
    }

    pub(in crate::session) fn idle_status_change(&mut self) -> Result<TimelineChange> {
        let status = self.exchange_status(None)?;
        SessionTimeline::lock(&self.view.timeline)?
            .update_live_with_questions(
                None,
                status,
                self.view.status_thoughts.load(Ordering::Relaxed),
                None,
            )
    }

    /// Freeze the exchange clock before the turn starts finalization.
    pub(in crate::session) fn pause_exchange(&self, active: &mut ActiveExchange) -> Result<TimelineChange> {
        self.update_paused_exchange(active, Exchange::pause)
    }

    /// Freeze the clock and redraw the waiting exchange in the same timeline revision.
    pub(in crate::session) fn pause_for_next_turn(
        &self,
        active: &mut ActiveExchange,
    ) -> Result<TimelineChange> {
        let mut timeline = SessionTimeline::lock(&self.view.timeline)?;
        active.record_mut().pause(self.clock.now_ms());
        self.attach_exchange_notices(active.shared_mut())?;
        let exchange = active.record();
        let status = self.exchange_status(Some(exchange))?;
        let questions = self.live_question_rows(exchange)?;
        timeline.update_live_with_questions(
            Some(active.shared_mut()),
            status,
            self.view.status_thoughts.load(Ordering::Relaxed),
            questions,
        )
    }

    /// Edit only the clock, its resume flag, or the collection and cancellation labels.
    ///
    /// Measure time and publish under one lock so a concurrent resize cannot draw a
    /// later running time before installing the pause.
    pub(in crate::session) fn update_paused_exchange(
        &self,
        active: &mut ActiveExchange,
        update: impl FnOnce(&mut Exchange, i64),
    ) -> Result<TimelineChange> {
        let mut timeline = SessionTimeline::lock(&self.view.timeline)?;
        let now_ms = self.clock.now_ms();
        let status_thoughts = self.view.status_thoughts.load(Ordering::Relaxed);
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
            return timeline.update_exchange_pause(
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
        let notices = self.view.session_cache.exchange_task_notices(&exchange.id)?;
        if !notices.is_empty() {
            crate::session::timeline::events::insert_task_notices(Arc::make_mut(exchange), notices)?;
        }
        Ok(())
    }

    /// Include answers accepted while the provider was still processing the question.
    fn live_question_rows(
        &self,
        exchange: &Exchange,
    ) -> Result<Option<crate::session::questions::QuestionRows>> {
        let questions = self.view.questions.exchange_questions(&exchange.id)?;
        crate::session::questions::QuestionRows::for_exchange(exchange, &questions)
    }

    pub(in crate::session) fn exchange_status(
        &self,
        exchange: Option<&Exchange>,
    ) -> Result<crate::session::phase::SessionPhase> {
        let runtime = self.view.session_cache.runtime()?;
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
            self.view.check_runner.has_pending_checks(&exchange.id)?
        } else {
            false
        };
        if waiting {
            status =
                crate::session::phase::SessionPhase::working_between_turns(exchange);
        }
        if let Some(task) = &runtime.active_task {
            match &task.workflow {
                crate::task::WorkflowSnapshot::Implement { execution } => {
                    status.apply_execution(&execution.record)
                }
                _ if task.status() == crate::task::TaskStatus::Paused => {
                    status = status.paused()
                }
                _ => {}
            }
        }
        Ok(self
            .view
            .hand_off_phase(runtime.active_task.as_ref(), status)?
            .blocked_by(runtime.active_task.as_ref()))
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
