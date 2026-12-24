//! Stop provider work and settle the affected exchange and task.

use super::turn::cancellation;
use super::*;
use crate::session::ExchangeOutcome;
use crate::session::command::CancellationOutcome;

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
            self.publish_collection_transition(selected, collection)?;
        }
        Ok(events)
    }

    /// Cancel local/waiting work after foreground and native collection have settled.
    /// Preserve terminal history if natural completion won before this transition.
    ///
    /// Only a task with a turn to stop pauses; see [`interrupt_pauses`].
    pub(crate) fn cancel_pending_work(
        &mut self,
        target: Option<&crate::session::provider::ExchangeId>,
    ) -> Result<(Option<PriorFinalization>, Vec<SessionEvent>)> {
        let mut events = self.drain_session_events()?;
        if let Some(task) = self.tasks.current()?
            && interrupt_pauses(task.status())
        {
            self.tasks.pause(&mut self.store, &task.revision, self.clock.now_ms())?;
            events.push(self.event(
                forge_protocol::contract::SessionEventName::SessionChanged,
                SessionChanged {
                    snapshot: &self.observer.publish_live(self)?,
                },
            )?);
            // With no exchange to settle, nothing else republishes the live status, and the
            // hand-off it predicted, such as the `Working` that reads until a reserved check run
            // starts, would outlast the pause. An exchange still open republishes it as it settles.
            events.extend(self.refresh_idle_status()?);
        }
        let Some(target) = target else {
            return Ok((None, events));
        };
        let Some(exchange) = self.live_exchange(target.as_str())? else {
            return Ok((None, events));
        };
        cancellation::validate_target(self.current_exchange()?.as_deref(), &exchange)?;
        let mut exchange = Arc::unwrap_or_clone(exchange);
        self.retire_stopped_questions(Some(&exchange.id))?;
        exchange.set_awaiting_input(false);
        match exchange.state() {
            ExchangeState::Queued => {
                exchange.finish(
                    ExchangeOutcome::Cancelled,
                    self.clock.now_ms(),
                )?;
                {
                    self.store.save_exchange_close(&exchange, &[])?;
                }
                self.save_turn_metadata()?;
                events.push(self.event(
                    forge_protocol::contract::SessionEventName::ExchangeComplete,
                    ExchangeStatus {
                        id: &exchange.id,
                        state: exchange.state(),
                    },
                )?);
                events.extend(self.update_live_exchange(exchange)?.document_event()?);
                Ok((None, events))
            }
            ExchangeState::Running => {
                let outcome = ExchangeOutcome::Cancelled;
                let now = self.clock.now_ms();
                exchange.begin_finalization(outcome, now)?;
                Ok((Some(self.retain_prior_finalization(exchange)), events))
            }
            ExchangeState::Finalizing => {
                Ok((Some(self.retain_prior_finalization(exchange)), events))
            }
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
        foreground: Option<&Exchange>,
        restored_input: Option<&str>,
        unrecorded_provider_work: bool,
    ) -> Result<(CancellationOutcome, Vec<SessionEvent>)> {
        let mut events = self.drain_session_events()?;
        let exchange_to_stop = match foreground {
            Some(foreground) => Some(foreground.clone()),
            None => self.current_exchange()?.map(Arc::unwrap_or_clone),
        };
        let outcome = if let Some(mut exchange) = exchange_to_stop {
            let exchange_id = exchange.id.clone();
            let pending_message_ids = self.observer.input.pending.steering_ids(&exchange.id);
            let pending_inputs = self.observer.input.pending.clone();
            let check_runner = self.observer.check_runner.clone();
            let restore_prompt = restored_input.is_some()
                && exchange.input_message_id.as_deref() == restored_input;
            let outcome = if restore_prompt || exchange.is_output_free_continuation() {
                check_runner.commit_exchange_stop(&exchange_id, &pending_inputs, || {
                    self.store.stop_and_hide_exchange(
                        &mut exchange,
                        self.clock.now_ms(),
                        &pending_message_ids,
                    )
                })?;
                self.interrupt_chat_questions(&exchange.id)?;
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
                // Stop can commit outside normal foreground finalization.
                // Freeze the visible children before writing the single Stop settlement transaction.
                events.extend(self.retire_foreground_children(&exchange_id)?);
                let defer_close =
                    exchange.checkpoint_before.is_some() && exchange.checkpoint_after.is_none();
                let settled_children = self.prepare_child_settlement(&mut exchange)?;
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
                self.interrupt_chat_questions(&exchange.id)?;
                events.push(self.event(
                    forge_protocol::contract::SessionEventName::ExchangeComplete,
                    ExchangeStatus {
                        id: &exchange.id,
                        state: exchange.state(),
                    },
                )?);
                if defer_close {
                    self.stopped_exchange = Some(Box::new(exchange.clone()));
                } else {
                    self.remember_following_usage(&exchange);
                }
                events.extend(self.update_live_exchange(exchange)?.document_event()?);
                CancellationOutcome::Cancelled {
                    exchange: exchange_id.clone().into(),
                }
            };
            self.review_approval_reject(&exchange_id, "planning exchange was stopped")?;
            self.release_exchange_runtime(&exchange_id);
            outcome
        } else {
            CancellationOutcome::Stopped
        };
        Ok((outcome, events))
    }

    pub(super) fn hide_exchange(&self, exchange: &Exchange) -> Result<TimelineChange> {
        let status = self.exchange_status(None)?;
        let patch = SessionTimeline::lock(&self.observer.timeline)?
            .hide_exchange(
                exchange,
                status,
                self.observer.status_thoughts.load(Ordering::Relaxed),
            )?;
        self.observer
            .session_cache
            .release_task_notices(&exchange.id)?;
        Ok(patch)
    }

    /// Commit an explicit task pause with the task's existing replay receipt.
    pub(crate) fn commit_task_pause(
        &mut self,
        id: &crate::session::command::CommandId,
        command: &crate::session::command::TaskCommand,
        task: &crate::session::tasks::Task,
        events: &mut Vec<SessionEvent>,
    ) -> Result<crate::session::command::TaskCommandOutcome> {
        let outcome = self.tasks.commit_local_control(
            &mut self.store,
            id,
            command,
            &task.permit(),
            self.clock.now_ms(),
            None,
        )?;
        events.push(self.event(
            forge_protocol::contract::SessionEventName::SessionChanged,
            SessionChanged {
                snapshot: &self.observer.publish_live(self)?,
            },
        )?);
        events.extend(self.refresh_idle_status()?);
        Ok(outcome)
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
        let timeline = SessionTimeline::lock(&self.observer.timeline)?;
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
        let patch = self.publish_collection_transition(exchange, None)?;
        Ok(patch.document_event()?.into_iter().collect())
    }

    fn publish_collection_transition(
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
        if target.is_some() && self.observer.check_runner.has_pending_checks(&exchange.id)? {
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
        self.retire_stopped_questions(Some(&exchange.id))?;
        exchange.set_awaiting_input(false);
        let notices = self.observer.session_cache.exchange_task_notices(&exchange.id)?;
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
pub(crate) fn interrupt_pauses(status: crate::session::tasks::TaskStatus) -> bool {
    use crate::session::tasks::TaskStatus;
    match status {
        TaskStatus::Ready | TaskStatus::Running | TaskStatus::Stopping | TaskStatus::Paused => true,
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
        if exchange.is_output_free_continuation() {
            self.store
                .stop_and_hide_exchange(exchange, now_ms, &[])?;
            self.release_exchange_runtime(&exchange.id);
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
                    self.store.exchange_close_commit(closed, None, None, None)?;
                    Ok(())
                } else {
                    self.store.save_exchange_close(closed, &[])
                }
            })?;
            self.remember_following_usage(exchange);
        }
        self.finish_exchange_runtime(exchange);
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
                .observer.check_runner
                .exchange_owes_only_retired_checks(&exchange.id)?
        {
            return Ok(());
        }
        let pending_inputs = self.observer.input.pending.clone();
        let runner = self.observer.check_runner.clone();
        runner.commit_exchange_stop(&exchange.id, &pending_inputs, || {
            self.store
                .remove_collected_check_results(&exchange.session_id, &exchange.id)
        })?;
        Ok(())
    }
}
