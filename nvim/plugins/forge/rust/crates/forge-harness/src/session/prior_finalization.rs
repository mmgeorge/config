//! Retain and finalize an older exchange without borrowing the session state across I/O.
use super::*;

pub(crate) struct PriorFinalization {
    exchange: Exchange,
    scope: Option<crate::session::provider::InvocationScope>,
    owns_settlement: bool,
}

pub(crate) enum PriorFinalizationAction {
    Ready,
    Wait(PreviousExchangeWait),
    Initial(PriorInitialJob),
    Final(Box<PriorFinalJob>),
}

pub(crate) struct PreviousExchangeWait {
    provider_events: Arc<crate::session::provider::threads::EventQueue>,
    cancellation: Arc<TurnCancellationSignal>,
    settlement: Arc<tokio::sync::Notify>,
}

impl PreviousExchangeWait {
    pub(crate) async fn run(self) -> Result<()> {
        tokio::select! {
            biased;
            () = self.cancellation.cancelled() => Err(TurnCancelledError.into()),
            () = self.settlement.notified() => Ok(()),
            result = self.provider_events.notified() => result.map_err(crate::error::HarnessError::from),
        }
    }
}

pub(crate) struct PriorInitialJob {
    task: crate::session::checkpoints::CheckpointTask,
}

pub(crate) struct PriorFinalJob {
    capture: checkpoint_settlement::FinalCheckpointJob,
    cancellation: Arc<TurnCancellationSignal>,
}

impl PriorFinalJob {
    pub(crate) async fn run(self) -> Result<checkpoint_settlement::FinalCheckpointResult> {
        tokio::select! {
            biased;
            () = self.cancellation.cancelled() => Err(TurnCancelledError.into()),
            result = self.capture.run() => result,
        }
    }
}

impl PriorInitialJob {
    pub(crate) async fn run(mut self) -> Result<crate::session::checkpoints::CheckpointRecord> {
        (&mut self.task.0)
            .await
            .context("prior checkpoint worker failed")?
            .map_err(crate::error::HarnessError::from)
    }
}

impl Session {
    /// Capture the older exchange and retain its settlement fence.
    pub(crate) fn begin_prior_finalization(&mut self) -> Result<Option<PriorFinalization>> {
        let Some(exchange) = self.finalizing_exchange()? else {
            return Ok(None);
        };
        Ok(Some(self.retain_prior_finalization(Arc::unwrap_or_clone(exchange))))
    }

    /// Transfer the selected exchange to its closing operation.
    pub(super) fn retain_prior_finalization(&mut self, exchange: Exchange) -> PriorFinalization {
        let scope = exchange
            .turn
            .last()
            .map(|turn| turn.provider().scope.clone());
        let owns_settlement = scope
            .as_ref()
            .is_none_or(|scope| !self.turn_settlement.is_settling(scope));
        if owns_settlement && let Some(scope) = &scope {
            self.turn_settlement.begin_settlement(scope);
        }
        PriorFinalization {
            exchange,
            scope,
            owns_settlement,
        }
    }

    /// Recheck observations and capture exactly one owned prerequisite.
    pub(crate) fn advance_prior_finalization(
        &mut self,
        state: &mut PriorFinalization,
        events: &mut Vec<SessionEvent>,
    ) -> Result<PriorFinalizationAction> {
        crate::error::ensure!(
            !self.turn_cancellation.is_requested(),
            "prior finalization cancelled"
        );
        for observation in self.observer.session_events().drain()? {
            events.extend(self.observe_session_event(observation)?);
        }
        if let Some(mut current) = self.exchange_for_settlement(&state.exchange.id)? {
            preserve_local_settlement(&state.exchange, &mut current);
            state.exchange = current;
        }
        if state.exchange.is_finished() {
            if !state.owns_settlement {
                return Ok(PriorFinalizationAction::Ready);
            }
            return self.finish_prior_finalization(state, events);
        }
        if let Some(scope) = &state.scope
            && !state.owns_settlement
        {
            if !self.turn_settlement.is_settling(scope) {
                self.turn_settlement.begin_settlement(scope);
                state.owns_settlement = true;
            } else {
                return Ok(PriorFinalizationAction::Wait(PreviousExchangeWait {
                    provider_events: self.observer.session_events(),
                    cancellation: self.turn_cancellation.capture(),
                    settlement: self.turn_settlement.settlement_notification(),
                }));
            }
        }
        let outcome = state
            .exchange
            .finalization_outcome()
            .context("prior finalization outcome is missing")?;
        if let Some(runtime) = self
            .exchange_runtime
            .as_mut()
            .filter(|runtime| runtime.exchange_id.as_str() == state.exchange.id)
        {
            if outcome == crate::session::ExchangeOutcome::Cancelled && runtime.tools_blocked() {
                runtime
                    .tool_gate
                    .as_ref()
                    .expect("blocked tool gate")
                    .complete(Err(
                        crate::session::checkpoints::CheckpointGateError::GateClosed,
                    ));
                runtime.checkpoint.take();
                state.exchange.finalization_error = None;
                return self.close_prior_without_checkpoint(state, outcome, events);
            }
            if let Some(task) = runtime.checkpoint.take() {
                return Ok(PriorFinalizationAction::Initial(PriorInitialJob { task }));
            }
        }
        if self.checkpoint.is_none() {
            return self.close_prior_without_checkpoint(state, outcome, events);
        }
        let capture = self.prepare_final_checkpoint(&state.exchange, outcome)?;
        Ok(PriorFinalizationAction::Final(Box::new(PriorFinalJob {
            capture,
            cancellation: self.turn_cancellation.capture(),
        })))
    }

    /// Persist a completed baseline only to the runtime that admitted it.
    pub(crate) fn apply_prior_initial(
        &mut self,
        state: &mut PriorFinalization,
        result: Result<crate::session::checkpoints::CheckpointRecord>,
    ) -> Result<()> {
        let mut runtime = self
            .exchange_runtime
            .take()
            .context("prior runtime disappeared")?;
        let applied = if runtime.exchange_id.as_str() == state.exchange.id {
            self.finish_initial_checkpoint(&mut runtime, &mut state.exchange, result)
        } else {
            Err(crate::error::HarnessError::Rejected(
                "prior checkpoint crossed exchange ownership".to_string(),
            ))
        };
        self.exchange_runtime = Some(runtime);
        applied
    }

    /// Commit the capture or close with an unavailable workspace comparison.
    pub(crate) fn apply_prior_final(
        &mut self,
        state: &mut PriorFinalization,
        result: Result<checkpoint_settlement::FinalCheckpointResult>,
        events: &mut Vec<SessionEvent>,
    ) -> Result<PriorFinalizationAction> {
        if result.as_ref().is_err_and(|error| {
            matches!(error.kind(), crate::error::HarnessError::TurnCancelledError(_))
        }) {
            return Err(TurnCancelledError.into());
        }
        let committed =
            checkpoint_settlement::FinalCheckpointCommit::from_capture(result, |capture| {
                self.commit_final_checkpoint(&mut state.exchange, capture)
            })?;
        let Some(diagnostic) = committed.unavailable_reason() else {
            return self.finish_prior_finalization(state, events);
        };
        let outcome = state
            .exchange
            .finalization_outcome()
            .context("prior finalization outcome is missing")?;
        state.exchange.finalization_error = Some(diagnostic);
        self.close_prior_without_checkpoint(state, outcome, events)
    }

    /// Commit a prior outcome that needs no closing workspace checkpoint.
    fn close_prior_without_checkpoint(
        &mut self,
        state: &mut PriorFinalization,
        outcome: crate::session::ExchangeOutcome,
        events: &mut Vec<SessionEvent>,
    ) -> Result<PriorFinalizationAction> {
        let settled_children = self.prepare_child_settlement(&mut state.exchange)?;
        let now_ms = self.clock.now_ms();
        let task_close = self.task_owns_question_gate(&state.exchange)?;
        let store = &mut self.store;
        state.exchange.commit_finish(outcome, now_ms, |closed| {
            if task_close {
                store.exchange_close_commit_with_children(
                    closed,
                    None,
                    None,
                    None,
                    &settled_children,
                )?;
                Ok(())
            } else {
                store.save_exchange_close(closed, &settled_children)
            }
        })?;
        self.reported_edits.take();
        self.workspace_baseline.take();
        self.remember_following_usage(&state.exchange);
        self.finish_prior_finalization(state, events)
    }

    fn finish_prior_finalization(
        &mut self,
        state: &mut PriorFinalization,
        events: &mut Vec<SessionEvent>,
    ) -> Result<PriorFinalizationAction> {
        self.release_exchange_runtime(&state.exchange.id);
        if state.owns_settlement
            && let Some(scope) = &state.scope
        {
            self.turn_settlement.end_settlement(scope);
        }
        self.save_turn_metadata()?;
        events.push(self.event(
            forge_protocol::contract::SessionEventName::ExchangeComplete,
            ExchangeStatus {
                id: &state.exchange.id,
                state: state.exchange.state(),
            },
        )?);
        events.extend(self.update_live_exchange(state.exchange.clone())?.document_event()?);
        Ok(PriorFinalizationAction::Ready)
    }

    /// Release an uncompleted prior exchange's settlement fence, then persist its failure.
    ///
    /// The fence is released before the save, so a failed save cannot leave later admissions
    /// waiting on a settlement nobody advances; the exchange stays finalizing either way. A
    /// repeated call releases nothing, because the fence may belong to a later finalizer by then.
    pub(crate) fn abort_prior_finalization(
        &mut self,
        state: &mut PriorFinalization,
        error: &crate::error::HarnessError,
    ) -> Result<()> {
        if state.owns_settlement
            && let Some(scope) = &state.scope
        {
            self.turn_settlement.end_settlement(scope);
        }
        state.owns_settlement = false;
        state.exchange.finalization_error = Some(crate::error::display_error_chain(error));
        self.store
            .begin_exchange_close(&state.exchange, self.clock.now_ms())
    }
}

fn preserve_local_settlement(
    prior: &crate::session::Exchange,
    latest: &mut crate::session::Exchange,
) {
    if prior.state() == crate::session::ExchangeState::Finalizing
        && latest.state() == crate::session::ExchangeState::Running
    {
        latest.phase = prior.phase.clone();
    }
    if latest.checkpoint_before.is_none() {
        latest
            .checkpoint_before
            .clone_from(&prior.checkpoint_before);
        latest.check_scope_id.clone_from(&prior.check_scope_id);
    }
}
