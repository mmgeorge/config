//! Retain and finalize an older exchange without borrowing the broker across I/O.
use super::*;

pub(crate) struct PriorFinalization {
    exchange: Exchange,
    scope: Option<crate::provider::InvocationScope>,
    owns_settlement: bool,
}

pub(crate) enum PriorFinalizationAction {
    Ready,
    Wait(PriorObservationJob),
    Initial(PriorInitialJob),
    Final(Box<PriorFinalJob>),
}

pub(crate) struct PriorObservationJob {
    inbox: Arc<crate::provider::session_execution::SessionObservationInbox>,
    cancellation: Arc<TurnCancellationSignal>,
    settlement: Arc<tokio::sync::Notify>,
}

impl PriorObservationJob {
    pub(crate) async fn run(self) -> Result<()> {
        tokio::select! {
            biased;
            () = self.cancellation.cancelled() => Err(TurnCancelled.into()),
            () = self.settlement.notified() => Ok(()),
            result = self.inbox.notified() => result.map_err(crate::error::HarnessError::from),
        }
    }
}

pub(crate) struct PriorInitialJob {
    task: crate::checkpoint::CheckpointTask,
}

pub(crate) struct PriorFinalJob {
    capture: checkpoint_settlement::FinalCheckpointJob,
    cancellation: Arc<TurnCancellationSignal>,
}

impl PriorFinalJob {
    pub(crate) async fn run(self) -> Result<checkpoint_settlement::FinalCheckpointResult> {
        tokio::select! {
            biased;
            () = self.cancellation.cancelled() => Err(TurnCancelled.into()),
            result = self.capture.run() => result,
        }
    }
}

impl PriorInitialJob {
    pub(crate) async fn run(mut self) -> Result<crate::checkpoint::CheckpointRecord> {
        (&mut self.task.0)
            .await
            .context("prior checkpoint worker failed")?
            .map_err(crate::error::HarnessError::from)
    }
}

impl HarnessBroker {
    /// Capture the older exchange and retain its settlement fence.
    pub(crate) fn begin_prior_finalization(&mut self) -> Result<Option<PriorFinalization>> {
        let Some(exchange) = self.owner_finalizing_exchange()? else {
            return Ok(None);
        };
        Ok(Some(self.retain_prior_finalization(exchange)))
    }

    /// Transfer the selected resident exchange to its closing operation.
    pub(super) fn retain_prior_finalization(&mut self, exchange: Exchange) -> PriorFinalization {
        let scope = exchange
            .turn
            .last()
            .map(|turn| turn.provider().scope.clone());
        let owns_settlement = scope
            .as_ref()
            .is_none_or(|scope| !self.host_settlement.is_settling(scope));
        if owns_settlement && let Some(scope) = &scope {
            self.host_settlement.begin_settlement(scope);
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
        if let Some(mut current) = self.retained_settlement_exchange(&state.exchange.id)? {
            super::host_settlement::preserve_local_settlement(&state.exchange, &mut current);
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
            if !self.host_settlement.is_settling(scope) {
                self.host_settlement.begin_settlement(scope);
                state.owns_settlement = true;
            } else {
                return Ok(PriorFinalizationAction::Wait(PriorObservationJob {
                    inbox: self.observer.session_events(),
                    cancellation: self.turn_cancellation.capture(),
                    settlement: self.host_settlement.settlement_notification(),
                }));
            }
        }
        let outcome = state
            .exchange
            .finalization_outcome()
            .context("prior finalization outcome is missing")?;
        if let Err(error) = self
            .require_settled_resident_descendants(&state.exchange)
            .context("prior exchange finalization requires settled child work")
        {
            state.exchange.finalization_error = Some(crate::broker::display_error_chain(&error));
            self.store
                .save_event_finalization(&state.exchange, self.clock.now_ms())?;
            return Err(error);
        }
        if let Some(runtime) = self
            .exchange_runtime
            .as_mut()
            .filter(|runtime| runtime.exchange_id == state.exchange.id)
        {
            if outcome == crate::exchange::ExchangeOutcome::Cancelled && runtime.tools_blocked() {
                runtime
                    .tool_gate
                    .as_ref()
                    .expect("blocked tool gate")
                    .complete(Err(crate::checkpoint::CheckpointGateError::OwnerEnded));
                runtime.checkpoint.take();
                state.exchange.finalization_error = None;
                return self.close_prior_without_checkpoint(state, outcome, events);
            }
            if let Some(task) = runtime.checkpoint.take() {
                return Ok(PriorFinalizationAction::Initial(PriorInitialJob { task }));
            }
        }
        if self.checkpoint.is_none() {
            let mut changes = crate::exchange::ProviderDiffBuilder::default();
            self.visit_provider_exchanges(&state.exchange, |_, exchange| changes.record(exchange))?;
            state.exchange.attributed_diff_text = changes.finish();
            state.exchange.attributed_matches_checkpoint = false;
            return self.close_prior_without_checkpoint(state, outcome, events);
        }
        match self.prepare_final_checkpoint(&state.exchange, outcome) {
            Ok(capture) => Ok(PriorFinalizationAction::Final(Box::new(PriorFinalJob {
                capture,
                cancellation: self.turn_cancellation.capture(),
            }))),
            Err(error) => {
                state.exchange.finalization_error =
                    Some(crate::broker::display_error_chain(&error));
                self.close_prior_without_checkpoint(state, outcome, events)
            }
        }
    }

    /// Persist a completed baseline only to the runtime that admitted it.
    pub(crate) fn apply_prior_initial(
        &mut self,
        state: &mut PriorFinalization,
        result: Result<crate::checkpoint::CheckpointRecord>,
    ) -> Result<()> {
        let mut runtime = self
            .exchange_runtime
            .take()
            .context("prior runtime disappeared")?;
        let applied = if runtime.exchange_id == state.exchange.id {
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
            matches!(error.kind(), crate::error::HarnessError::TurnCancelled(_))
        }) {
            return Err(TurnCancelled.into());
        }
        let diagnostic = match result
            .and_then(|capture| self.commit_final_checkpoint(&mut state.exchange, capture))
        {
            Ok(checkpoint_settlement::FinalCheckpointCommit::Committed(_)) => {
                return self.finish_prior_finalization(state, events);
            }
            Ok(checkpoint_settlement::FinalCheckpointCommit::Stale) => {
                "closing checkpoint became stale".to_owned()
            }
            Err(error) if state.exchange.is_finished() => return Err(error),
            Err(error) => crate::broker::display_error_chain(&error),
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
        outcome: crate::exchange::ExchangeOutcome,
        events: &mut Vec<SessionEvent>,
    ) -> Result<PriorFinalizationAction> {
        self.require_settled_resident_descendants(&state.exchange)?;
        self.prepare_agent_totals(&mut state.exchange)?;
        let now_ms = self.clock.now_ms();
        let task_close = self.task_owns_question_gate(&state.exchange)?;
        {
            let observed_children = self
                .observed_children
                .settled_children(&state.exchange.id)?;
            let store = &mut self.store;
            state.exchange.commit_finish(outcome, now_ms, |closed, _| {
                if task_close {
                    store.exchange_close_commit_with_children(
                        closed,
                        None,
                        None,
                        None,
                        &observed_children,
                    )?;
                    Ok(())
                } else {
                    store.save_event_exchange_close_with_children(closed, &observed_children)
                }
            })?;
        }
        self.reported_edits.take();
        self.resident_workspace_baseline.take();
        self.remember_following_usage(&state.exchange);
        self.finish_prior_finalization(state, events)
    }

    fn finish_prior_finalization(
        &mut self,
        state: &mut PriorFinalization,
        events: &mut Vec<SessionEvent>,
    ) -> Result<PriorFinalizationAction> {
        if self
            .exchange_runtime
            .as_ref()
            .is_some_and(|runtime| runtime.exchange_id == state.exchange.id)
        {
            self.exchange_runtime = None;
        }
        if state.owns_settlement
            && let Some(scope) = &state.scope
        {
            self.host_settlement.end_settlement(scope);
        }
        self.save_session_completion_metadata()?;
        events.push(self.event(
            forge_protocol::contract::SessionEventName::ExchangeComplete,
            ExchangeStatus {
                id: &state.exchange.id,
                state: state.exchange.state(),
            },
        )?);
        {
            self.publish_indexed_settlement(state.exchange.clone(), events)?;
        }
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
            self.host_settlement.end_settlement(scope);
        }
        state.owns_settlement = false;
        state.exchange.finalization_error = Some(crate::broker::display_error_chain(error));
        self.store
            .save_event_finalization(&state.exchange, self.clock.now_ms())
    }
}
