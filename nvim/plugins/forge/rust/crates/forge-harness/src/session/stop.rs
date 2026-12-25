//! Stop provider work and settle the affected exchange and task.

use super::*;
use crate::session::ExchangeOutcome;
use crate::session::command::CancellationOutcome;
use crate::session::questions::QuestionRecord;
use crate::session::timeline::{SessionEventKind, SessionEventRecord, TimelinePlacement};

impl Session {
    /// Apply positive collection evidence without inventing an additional native terminal event.
    pub(crate) fn finish_turn_collection(
        &mut self,
        target: Option<&crate::session::provider::ExchangeId>,
        collection: Option<crate::session::ExchangeCollection>,
    ) -> Result<Vec<SessionEvent>> {
        let events = self.drain_session_events()?;
        if let Some(target) = target
            && self.removed_exchange_id.as_ref() != Some(target)
            && let Some(selected) = self.live_exchange(target.as_str())?
            && selected.collection.is_some()
        {
            self.update_collection_status(selected, collection)?;
        }
        Ok(events)
    }

    /// Cancel pending work unless the provider has already finished the exchange.
    /// Pause a task only if it has a turn to stop. See [`interrupt_pauses`].
    pub(crate) fn cancel_pending_work(
        &mut self,
        target: Option<&crate::session::provider::ExchangeId>,
    ) -> Result<(Option<Arc<Exchange>>, Vec<SessionEvent>)> {
        let mut events = self.drain_session_events()?;
        if let Some(task) = self.tasks.current()?
            && interrupt_pauses(task.status())
        {
            self.tasks.pause(&mut self.store, &task.revision, self.clock.now_ms())?;
            self.add_task_pause_events(&mut events)?;
        }
        let Some(target) = target else {
            return Ok((None, events));
        };
        let Some(mut exchange) = self.live_exchange(target.as_str())? else {
            return Ok((None, events));
        };
        crate::error::ensure!(
            self.current_exchange()?.is_some_and(|current| current.id == exchange.id),
            "selected cancellation exchange changed"
        );
        self.cancel_exchange_questions(&exchange.id)?;
        Arc::make_mut(&mut exchange).set_awaiting_input(false);
        match exchange.state() {
            ExchangeState::Queued => {
                Arc::make_mut(&mut exchange).finish(
                    ExchangeOutcome::Cancelled,
                    self.clock.now_ms(),
                )?;
                self.store.save_exchange_close(&exchange, &[])?;
                self.save_turn_metadata()?;
                events.push(self.event(
                    forge_protocol::contract::SessionEventName::ExchangeComplete,
                    ExchangeStatus {
                        id: &exchange.id,
                        state: exchange.state(),
                    },
                )?);
                events.extend(self.update_shared_exchange(&mut exchange)?.document_event()?);
                Ok((None, events))
            }
            ExchangeState::Running => {
                let outcome = ExchangeOutcome::Cancelled;
                let now = self.clock.now_ms();
                Arc::make_mut(&mut exchange).begin_finalization(outcome, now)?;
                Ok((Some(exchange), events))
            }
            ExchangeState::Finalizing => Ok((Some(exchange), events)),
            ExchangeState::Complete
            | ExchangeState::Failed
            | ExchangeState::Cancelled
            | ExchangeState::Interrupted
            | ExchangeState::Unknown => {
                unreachable!("terminal cancellation targets were preserved before transition")
            }
        }
    }

    /// Record cancellation before interrupting the provider and collecting its work.
    pub(crate) fn stop_exchange(
        &mut self,
        mut request: Option<&mut InputRequest>,
        restored_input: Option<&str>,
    ) -> Result<(CancellationOutcome, Vec<SessionEvent>)> {
        let mut events = self.drain_session_events()?;
        if let Some(stream) = request.as_mut().and_then(|request| request.stream.as_deref_mut()) {
            events.extend(self.drain_agent_events_before_stop(stream)?);
        }
        let selected = self.exchange.as_ref().and_then(|active| active.shared());
        let unrecorded_provider_work = request.is_some_and(|request| {
            request.needs_checkpoint(selected.map(Arc::as_ref))
        });
        let exchange_to_stop = match selected {
            Some(exchange) => Some(exchange.as_ref().clone()),
            None => self.current_exchange()?.map(Arc::unwrap_or_clone),
        };
        let outcome = if let Some(mut exchange) = exchange_to_stop {
            let exchange_id = exchange.id.clone();
            let pending_message_ids = self.view.input.pending.steering_ids(&exchange.id);
            let pending_inputs = self.view.input.pending.clone();
            let check_runner = self.view.check_runner.clone();
            let restore_prompt = restored_input.is_some()
                && exchange.input_message_id.as_deref() == restored_input;
            let outcome = if restore_prompt || exchange.is_empty_task_follow_up() {
                check_runner.commit_exchange_stop(&exchange_id, &pending_inputs, || {
                    self.store.stop_and_hide_exchange(
                        &mut exchange,
                        self.clock.now_ms(),
                        &pending_message_ids,
                    )
                })?;
                self.cancel_exchange_questions(&exchange.id)?;
                if restore_prompt {
                    self.clear_name_for_removed_prompt(&exchange)?;
                }
                self.removed_exchange_id = Some(exchange_id.as_str().into());
                events.extend(self.hide_exchange(&exchange)?.document_event()?);
                if restore_prompt {
                    CancellationOutcome::Retracted {
                        exchange: exchange_id.clone().into(),
                    }
                } else {
                    CancellationOutcome::Cancelled {
                        exchange: exchange_id.clone().into(),
                    }
                }
            } else {
                exchange.cancellation_requested = true;
                exchange.stop_unrecorded_provider_work = unrecorded_provider_work;
                // Stop can commit outside normal request finalization.
                // Freeze the visible children before writing the single Stop settlement transaction.
                events.extend(self.retire_agents(&exchange_id)?);
                let defer_close =
                    exchange.checkpoint_before.is_some() && exchange.checkpoint_after.is_none();
                let children = self.child_summaries(&exchange.id)?;
                let settled_children = self.prepare_child_settlement(&mut exchange, &children)?;
                let store = &mut self.store;
                exchange.commit_finish(
                    ExchangeOutcome::Cancelled,
                    self.clock.now_ms(),
                    |stopped| {
                        check_runner.commit_exchange_stop(&exchange_id, &pending_inputs, || {
                            store.save_stopped_exchange(
                                stopped,
                                &pending_message_ids,
                                defer_close,
                                &settled_children,
                            )
                        })
                    },
                )?;
                self.cancel_exchange_questions(&exchange.id)?;
                events.push(self.event(
                    forge_protocol::contract::SessionEventName::ExchangeComplete,
                    ExchangeStatus {
                        id: &exchange.id,
                        state: exchange.state(),
                    },
                )?);
                let change = if defer_close {
                    self.close_after_checkpoint(exchange)?
                } else {
                    self.remember_following_usage(&exchange);
                    self.update_live_exchange(exchange)?
                };
                events.extend(change.document_event()?);
                CancellationOutcome::Cancelled {
                    exchange: exchange_id.clone().into(),
                }
            };
            self.review_approval_reject(&exchange_id, "planning exchange was stopped")?;
            if !self.stopped_close_pending() {
                self.release_exchange(&exchange_id);
            }
            outcome
        } else {
            CancellationOutcome::Stopped
        };
        Ok((outcome, events))
    }

    /// Apply child events that arrived before Stop freezes their summaries in history.
    fn drain_agent_events_before_stop(&mut self, stream: &mut ProviderStream) -> Result<Vec<SessionEvent>> {
        stream.drain_events()?;
        let mut events = Vec::new();
        for _ in 0..stream.pending_events.len() {
            let item = stream.pending_events.pop_front().expect("queued provider event");
            let child = match &item {
                QueueItem::HostFileChange { .. } => true,
                QueueItem::Event(event @ HarnessEvent::Native { .. }) => {
                    !event.scope().thread().is_root() || agent_events::is_lifecycle(event)
                }
                _ => false,
            };
            if child {
                events.extend(self.apply_session_event(item)?);
            } else {
                stream.pending_events.push_back(item);
            }
        }
        Ok(events)
    }

    /// Apply replies and approval cancellations after the provider has stopped writing.
    /// A closed exchange may still need the provider's rewind checkpoint.
    pub(crate) fn drain_stopped_events(
        &mut self,
        request: Option<&mut InputRequest>,
    ) -> Result<Vec<SessionEvent>> {
        let Some(stream) = request.and_then(|input| input.stream.as_deref_mut()) else {
            return self.drain_session_events();
        };
        stream.event_claim = None;
        let exchange_id = stream.scope.exchange_id.as_str();
        let mut boundary = None;
        let mut events = Vec::new();
        let queued = stream.pending_events.drain(..).map(Ok)
            .chain(std::iter::from_fn(|| stream.events.try_next().transpose()))
            .chain(stream.session_events.drain()?.into_iter().map(Ok));
        for item in queued {
            let item = match item {
                Ok(item) => item,
                Err(error) => {
                    tracing::warn!(%error, "provider stream failed during Stop");
                    continue;
                }
            };
            if !self.stopped_close_pending()
                && let QueueItem::Event(event @ HarnessEvent::Native { event: native, .. }) = &item
                && let ProviderEvent::Turn {
                    event: forge_provider_api::TurnEvent::Completed(completed), ..
                } = native.as_ref()
                && let Some(checkpoint) = completed.result().checkpoint_id()
                && let Some(address) = event.turn()
                && SessionTimeline::lock(&self.view.timeline)?.exchange(exchange_id)
                    .is_some_and(|exchange| exchange.has_turn(&address))
            {
                boundary = Some((address.scope.turn_id, checkpoint.clone()));
                continue;
            }
            events.extend(self.apply_session_event(item)?);
        }
        if let Some((turn_id, checkpoint)) = boundary {
            self.store.save_stopped_turn_boundary(
                &self.info.id, exchange_id, turn_id.as_str(), &checkpoint,
            )?;
        }
        Ok(events)
    }

    pub(super) fn hide_exchange(&self, exchange: &Exchange) -> Result<TimelineChange> {
        let status = self.exchange_status(None)?;
        let patch = SessionTimeline::lock(&self.view.timeline)?
            .hide_exchange(
                exchange,
                status,
                self.view.status_thoughts.load(Ordering::Relaxed),
            )?;
        self.view
            .session_cache
            .release_task_notices(&exchange.id)?;
        Ok(patch)
    }

    /// Commit an explicit task pause with the task's existing replay receipt.
    pub(crate) fn commit_task_pause(
        &mut self,
        id: &crate::session::command::CommandId,
        command: &crate::session::command::TaskCommand,
        task: &crate::task::Task,
        events: &mut Vec<SessionEvent>,
    ) -> Result<crate::session::command::TaskCommandOutcome> {
        let outcome = self.tasks.save_local_change(
            &mut self.store,
            id,
            command,
            &task.permit(),
            self.clock.now_ms(),
            None,
        )?;
        self.add_task_pause_events(events)?;
        Ok(outcome)
    }

    fn add_task_pause_events(&mut self, events: &mut Vec<SessionEvent>) -> Result<()> {
        events.push(self.event(
            forge_protocol::contract::SessionEventName::SessionChanged,
            crate::session::event::EventDetails::Session {
                snapshot: &self.live_snapshot()?,
            },
        )?);
        // A paused task with no open exchange has no later settlement to refresh its status.
        events.extend(self.refresh_idle_status()?);
        Ok(())
    }

    /// Read the selected exchange's committed cancellation result without retargeting.
    pub(crate) fn cancellation_outcome(
        &self,
        target: Option<&crate::session::provider::ExchangeId>,
    ) -> Result<CancellationOutcome> {
        let Some(target) = target else {
            return Ok(CancellationOutcome::NoWork);
        };
        if self.removed_exchange_id.as_ref() == Some(target) {
            return Ok(CancellationOutcome::Retracted {
                exchange: target.clone(),
            });
        }
        let timeline = SessionTimeline::lock(&self.view.timeline)?;
        let exchange = timeline
            .exchange(target.as_str())
            .context("cancelled exchange is missing from the session")?;
        if exchange.state() == ExchangeState::Cancelled {
            return Ok(CancellationOutcome::Cancelled {
                exchange: target.clone(),
            });
        }
        crate::error::ensure!(
            exchange.is_finished(),
            "cancellation has not settled its selected exchange"
        );
        Ok(CancellationOutcome::NoWork)
    }

    /// Get whether a collected exchange remains finalizing with no task left to resume it.
    pub(crate) fn closing_exchange_without_task(&self) -> Result<bool> {
        Ok(self.tasks.current()?.is_none()
            && self
                .current_exchange()?
                .is_some_and(|exchange| exchange.state() == ExchangeState::Finalizing))
    }

    /// Clear the stop label once the command that stopped the waiting exchange commits.
    fn clear_collection_status(&mut self) -> Result<Vec<SessionEvent>> {
        let Some(exchange) = self
            .current_exchange()?
            .filter(|exchange| exchange.is_waiting() && exchange.collection.is_some())
        else {
            return Ok(Vec::new());
        };
        let patch = self.update_collection_status(exchange, None)?;
        Ok(patch.document_event()?.into_iter().collect())
    }

    fn update_collection_status(
        &self,
        exchange: Arc<Exchange>,
        collection: Option<crate::session::ExchangeCollection>,
    ) -> Result<crate::session::timeline::TimelineChange> {
        self.update_paused_exchange(&mut ActiveExchange::new(exchange), |exchange, _| {
            exchange.collection = collection;
        })
    }

    /// Close the waiting exchange when a task is cleared. A paused task can still resume it.
    pub(crate) fn close_exchange_after_task_change(&mut self) -> Result<Vec<SessionEvent>> {
        if self.tasks.current()?.is_some() {
            return self.clear_collection_status();
        }
        let Some(exchange) = self.current_exchange()?.filter(|exchange| exchange.is_waiting()) else {
            return Ok(Vec::new());
        };
        self.close_waiting_exchange(Arc::unwrap_or_clone(exchange), ExchangeOutcome::Cancelled)
    }

    /// Record a failed restart once the interrupted turn and its command have both stopped.
    pub(crate) fn fail_waiting_exchange(
        &mut self,
        reason: &str,
        target: Option<&crate::session::provider::ExchangeId>,
    ) -> Result<Vec<SessionEvent>> {
        let Some(exchange) = self.current_exchange()?.filter(|exchange| {
            exchange.is_waiting()
                && target.map_or(exchange.collection.is_some(), |id| {
                    id.as_str() == exchange.id
                })
        }) else {
            return Ok(Vec::new());
        };
        if target.is_some() && self.view.check_runner.has_pending_checks(&exchange.id)? {
            return self.clear_collection_status();
        }
        let mut exchange = Arc::unwrap_or_clone(exchange);
        exchange.collection = None;
        exchange.finalization_error = Some(reason.to_owned());
        self.close_waiting_exchange(exchange, ExchangeOutcome::Failed)
    }

    /// Save a task or settings change before notifying the editor.
    fn close_waiting_exchange(
        &mut self,
        mut exchange: Exchange,
        outcome: ExchangeOutcome,
    ) -> Result<Vec<SessionEvent>> {
        self.cancel_exchange_questions(&exchange.id)?;
        exchange.set_awaiting_input(false);
        let notices = self.view.session_cache.exchange_task_notices(&exchange.id)?;
        crate::session::timeline::events::insert_task_notices(&mut exchange, notices)?;
        let removed = self.finish_or_remove_exchange(&mut exchange, outcome, self.clock.now_ms())?;
        self.save_turn_metadata()?;
        let mut events = Vec::new();
        if removed {
            events.extend(self.hide_exchange(&exchange)?.document_event()?);
            return Ok(events);
        }
        events.push(self.event(
            if exchange.is_finished() {
                forge_protocol::contract::SessionEventName::ExchangeComplete
            } else {
                forge_protocol::contract::SessionEventName::ExchangeUpdated
            },
            ExchangeStatus {
                id: &exchange.id,
                state: exchange.state(),
            },
        )?);
        events.extend(self.update_live_exchange(exchange)?.document_event()?);
        Ok(events)
    }
}

/// Report whether cancelling or shutting down pauses a task in this status.
///
/// An interrupt stops a task's admitted or pending attempt, and a repeated interrupt keeps a paused
/// task paused. A task that waits for the user's answer or plan review, or is blocked on a recorded
/// constraint, has no turn to stop, so pausing it would only turn `plan · review` into
/// `plan · review · paused` and demand an explicit resume before the review could proceed, both
/// after a stray `Ctrl-C` and across every host restart.
pub(crate) fn interrupt_pauses(status: crate::task::TaskStatus) -> bool {
    use crate::task::TaskStatus;
    match status {
        TaskStatus::Running | TaskStatus::Paused => true,
        TaskStatus::Waiting
        | TaskStatus::Blocked
        | TaskStatus::Completed
        | TaskStatus::Cancelled
        | TaskStatus::Failed => false,
    }
}

impl Session {
    /// Carry committed provider cumulative usage forward to the next root exchange.
    pub(super) fn remember_following_usage(&mut self, exchange: &Exchange) {
        if exchange.session_id == self.info.id && exchange.is_finished() {
            self.following_usage = Some((
                exchange.id.clone(),
                exchange.metrics.following_usage_baseline(),
            ));
            self.fork_checkpoint = exchange.turn.last().and_then(|turn| {
                let checkpoint_id = turn.provider_boundary()?.as_str().to_owned();
                let provider_session_id = self.info.provider_session_id.clone()?;
                Some(forge_history::fork::ForkCheckpoint {
                    exchange_id: exchange.id.parse().ok()?,
                    turn_id: turn.id().parse().ok()?,
                    native: forge_history::fork::NativeBoundary {
                        provider_session_id,
                        checkpoint_id: Some(checkpoint_id),
                    },
                })
            });
        }
    }

    /// Finish an exchange and report whether it was removed from history.
    ///
    /// Keep user input even when the provider returned nothing. A continuation that added
    /// no output would leave an empty heading, so remove it along with its notice.
    pub(super) fn finish_or_remove_exchange(
        &mut self,
        exchange: &mut Exchange,
        outcome: ExchangeOutcome,
        now_ms: i64,
    ) -> Result<bool> {
        self.review_approval_reject(&exchange.id, "planning exchange was displaced")?;
        if exchange.is_empty_task_follow_up() {
            self.store
                .stop_and_hide_exchange(exchange, now_ms, &[])?;
            self.release_exchange(&exchange.id);
            return Ok(true);
        }
        if exchange.checkpoint_before.is_some() {
            exchange.begin_finalization(outcome, now_ms)?;
        } else {
            let task_close = self.task_owns_question_gate(exchange)?;
            let children = self.child_summaries(&exchange.id)?;
            self.apply_exchange_totals(exchange, &children)?;
            exchange.commit_finish(outcome, now_ms, |closed| {
                if task_close {
                    self.store.exchange_close_commit(closed, None, &[], |active, workspace_changed| {
                        crate::session::tasks::task_outcome_apply(active, closed, workspace_changed, None, None)
                    })?;
                    Ok(())
                } else {
                    self.store.save_exchange_close(closed, &[])
                }
            })?;
            self.remember_following_usage(exchange);
        }
        self.finish_displaced_exchange(exchange);
        Ok(false)
    }

    /// Discard only cancelled check results. Checks still running must finish before new work.
    pub(super) fn retire_superseded_check_results(&mut self, exchange: &Exchange) -> Result<()> {
        if exchange.collection.is_none() {
            return Ok(());
        }
        let waiting = self.exchange_awaiting_checks()?;
        if waiting.as_ref().map(|id| id.as_str()) != Some(exchange.id.as_str())
            || !self
                .view.check_runner
                .exchange_owes_only_retired_checks(&exchange.id)?
        {
            return Ok(());
        }
        let pending_inputs = self.view.input.pending.clone();
        let runner = self.view.check_runner.clone();
        runner.commit_exchange_stop(&exchange.id, &pending_inputs, || {
            self.store
                .remove_collected_check_results(&exchange.session_id, &exchange.id)
        })?;
        Ok(())
    }

    /// Close required questions whose tools can no longer receive answers.
    pub(super) fn cancel_exchange_questions(&mut self, exchange_id: &str) -> Result<()> {
        let lost = self.view.questions.cancel_chat(Some(exchange_id))?;
        self.report_lost_questions(&lost).map(drop)
    }

    /// Stop live question waits before collecting the provider. A task command must
    /// wait until its task change succeeds before reporting which questions were lost.
    pub(super) fn cancel_open_questions(&self) -> Result<Vec<QuestionRecord>> {
        if self.is_provisional() {
            return Ok(Vec::new());
        }
        let active = self.current_exchange()?;
        self.view.questions.cancel_chat(active.as_ref().map(|exchange| exchange.id.as_str()))
    }

    /// Record lost questions only for a task the user can still resume.
    pub(super) fn report_lost_questions(&mut self, lost: &[QuestionRecord]) -> Result<Vec<String>> {
        let Some(task) = self.tasks.current()? else {
            return Ok(Vec::new());
        };
        let now_ms = self.clock.now_ms();
        let mut placements = std::collections::HashMap::<&str, TimelinePlacement>::new();
        for question in lost.iter().filter(|question| question.task_id.as_deref() == Some(task.id.as_str())) {
            let placement = if let Some(placement) = placements.get(question.exchange_id.as_str()) {
                placement.clone()
            } else {
                let timeline = SessionTimeline::lock(&self.view.timeline)?;
                let placement = timeline
                    .exchange(&question.exchange_id)
                    .map(TimelinePlacement::exchange)
                    .unwrap_or_else(|| TimelinePlacement::Exchange {
                        session_id: self.info.id.clone(),
                        exchange_id: question.exchange_id.clone(),
                        node_count: 0,
                    });
                placements.insert(question.exchange_id.as_str(), placement.clone());
                placement
            };
            self.store.save_session_event(&SessionEventRecord {
                id: format!("{}:question-lost:{}", self.info.id, question.id.as_str()),
                session_id: self.info.id.clone(),
                placement,
                created_at_ms: now_ms,
                detail: SessionEventKind::TaskAdvancement {
                    message: lost_question_message(&question.content.header),
                },
            })?;
        }
        Ok(placements.into_keys().map(str::to_owned).collect())
    }
}

/// Name a question whose turn stopped before it was answered, and how the task continues.
fn lost_question_message(header: &str) -> String {
    format!(
        "Question lost: {header}. Its turn stopped before you answered; type the answer as a \
         prompt, then run /task resume to continue"
    )
}
