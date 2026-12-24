//! Close a staged exchange when the turn fails before the provider starts.

use super::*;

/// Stop the thread and finish or cancel the opening checkpoint.
pub(crate) struct StartCleanupJob {
    registry: Arc<crate::session::provider::ProviderRuntime>,
    session_id: crate::session::provider::SessionId,
    baseline: StartBaseline,
    stop_provider: bool,
}

/// Keep the provider and checkpoint results independent so neither hides the other's error.
pub(crate) struct StartCleanupResult {
    engine: Result<(), ProviderError>,
    baseline: StartBaselineResult,
}

enum StartBaseline {
    Capture(Option<crate::session::checkpoints::CheckpointTask>),
    Abort(AbortedBaseline),
}

enum StartBaselineResult {
    Captured(Option<Result<Box<crate::session::checkpoints::CheckpointRecord>>>),
    Aborted(std::result::Result<(), crate::session::checkpoints::CheckpointCaptureError>),
}

impl StartCleanupJob {
    /// Wait for provider shutdown and the initial checkpoint together.
    pub(crate) async fn run(mut self) -> StartCleanupResult {
        let baseline = async {
            match &mut self.baseline {
                StartBaseline::Abort(task) => {
                    StartBaselineResult::Aborted(task.collect().await)
                }
                StartBaseline::Capture(task) => {
                    StartBaselineResult::Captured(match task.as_mut() {
                        Some(task) => Some(
                            (&mut task.0)
                                .await
                                .context("opening checkpoint worker failed")
                                .and_then(|result| {
                                    result
                                        .map(Box::new)
                                        .map_err(crate::error::HarnessError::from)
                                }),
                        ),
                        None => None,
                    })
                }
            }
        };
        let native = async {
            if self.stop_provider {
                self.registry.fence(&self.session_id).await
            } else {
                Ok(())
            }
        };
        let (engine, baseline) = tokio::join!(native, baseline);
        StartCleanupResult { engine, baseline }
    }
}

impl Session {
    /// Close the staged turn after all startup jobs stop.
    pub(super) fn close_staged_turn(
        &mut self,
        start: &mut TurnStart,
    ) -> Result<ForegroundAction> {
        if start.stop_status() == Some(start::StopStatus::Pending) {
            return Ok(ForegroundAction::Wait);
        }
        let collected = start.stop_status() == Some(start::StopStatus::Confirmed);
        let failure = start
            .failure
            .as_mut()
            .context("turn startup error is missing")?;
        let stop_provider = !collected && failure.recovery != Recovery::Keep;
        failure.step = FailureStep::CloseExchange;

        if start.reset_check_setup {
            self.check_setup = false;
            start.reset_check_setup = false;
        }
        if let Some(mut prior) = start.prior_finalization.take()
            && let Err(error) = self.abort_prior_finalization(&mut prior, &failure.original)
        {
            failure
                .secondary
                .push(error.context("abort prior finalization"));
        }
        failure.opening_events.append(&mut start.events);
        let Some(staged) = start.staged_turn.as_mut() else {
            return self.report_foreground_failure(start);
        };
        if let Err(error) = staged.submission.failed(format!("{:#}", failure.original)) {
            failure
                .secondary
                .push(error.context("record rejected input"));
        }
        if matches!(
            failure.original.kind(),
            crate::error::HarnessError::TurnCancelledError(_)
        ) && let Err(error) = staged.submission.cancel()
        {
            failure
                .secondary
                .push(error.context("cancel unsubmitted input"));
        }
        let registry = self.provider_threads();
        let baseline = match self.exchange_runtime.as_mut() {
            Some(runtime)
                if runtime.exchange_id.as_str() == staged.exchange.id
                    && runtime.tools_blocked()
                    && runtime.checkpoint.is_some() =>
            {
                runtime
                    .tool_gate
                    .as_ref()
                    .context("blocked staged baseline has no tool gate")?
                    .complete(Err(
                        crate::session::checkpoints::CheckpointGateError::GateClosed,
                    ));
                StartBaseline::Abort(AbortedBaseline::new(
                    runtime.checkpoint.take(),
                    registry.clone(),
                ))
            }
            Some(runtime) if runtime.exchange_id.as_str() == staged.exchange.id => {
                StartBaseline::Capture(runtime.checkpoint.take())
            }
            Some(_) => {
                failure
                    .secondary
                    .push("staged turn belongs to another exchange".into());
                failure.baseline_cleanup = FailureBaselinePhase::Failed;
                StartBaseline::Capture(None)
            }
            None => StartBaseline::Capture(None),
        };
        failure.step = FailureStep::ClosingStagedTurn;
        Ok(ForegroundAction::Run(ForegroundJob::StartCleanup(
            StartCleanupJob {
                registry,
                session_id: crate::session::provider::SessionId::from(self.info.id.as_str()),
                baseline,
                stop_provider,
            },
        )))
    }

    /// Apply the joined staged baseline and retain any typed engine cleanup error.
    pub(crate) fn staged_turn_closed(
        &mut self,
        foreground: &mut ForegroundTurn,
        result: StartCleanupResult,
    ) -> Result<ForegroundAction> {
        let ForegroundTurn::Starting(start) = foreground else {
            crate::error::bail!("turn advanced beyond startup during cleanup");
        };
        let failure = start
            .failure
            .as_mut()
            .context("turn startup error is missing")?;
        crate::error::ensure!(
            failure.step == FailureStep::ClosingStagedTurn,
            "unexpected result while closing the staged turn"
        );
        failure.step = FailureStep::CloseExchange;
        if let Err(error) = result.engine {
            if failure.cleanup.is_some() {
                failure.secondary.push(error.into());
            } else {
                failure.cleanup = Some(error);
            }
        }
        let checkpoint = match result.baseline {
            StartBaselineResult::Captured(checkpoint) => {
                checkpoint.map(|result| result.map(|checkpoint| *checkpoint))
            }
            StartBaselineResult::Aborted(collected) => {
                let staged = start
                    .staged_turn
                    .as_mut()
                    .context("failed staged baseline lost its exchange")?;
                if let Err(error) = collected {
                    failure.secondary.push(
                        crate::HarnessError::from(error)
                            .context("collect failed opening checkpoint"),
                    );
                }
                let outcome = failure.outcome();
                let exchange = Arc::make_mut(&mut staged.exchange);
                exchange.set_awaiting_input(false);
                self.retire_stopped_questions(Some(&exchange.id))?;
                exchange.finalization_error =
                    (outcome == ExchangeOutcome::Failed).then(|| format!("{:#}", failure.original));
                self.finish_failed_exchange(exchange, outcome)?;
                None
            }
        };
        if let Some(checkpoint) = checkpoint {
            let staged = start
                .staged_turn
                .as_mut()
                .context("staged exchange disappeared")?;
            let Some(mut runtime) = self.exchange_runtime.take() else {
                failure
                    .secondary
                    .push("staged checkpoint runtime disappeared".into());
                failure.baseline_cleanup = FailureBaselinePhase::Failed;
                return self.advance_start_failure(start);
            };
            let applied = if runtime.exchange_id.as_str() == staged.exchange.id {
                self.finish_initial_checkpoint(&mut runtime, Arc::make_mut(&mut staged.exchange), checkpoint)
            } else {
                Err(crate::error::HarnessError::Rejected(
                    "staged checkpoint crossed exchange ownership".to_string(),
                ))
            };
            self.exchange_runtime = Some(runtime);
            if let Err(error) = applied {
                failure
                    .secondary
                    .push(error.context("staged baseline cleanup"));
                failure.baseline_cleanup = FailureBaselinePhase::Failed;
            }
        }
        start.engine = None;
        self.advance_start_failure(start)
    }

    fn advance_start_failure(
        &mut self,
        start: &mut TurnStart,
    ) -> Result<ForegroundAction> {
        let failure = start
            .failure
            .as_mut()
            .context("turn startup error is missing")?;
        let Some(staged) = start.staged_turn.as_mut() else {
            return self.report_foreground_failure(start);
        };
        if failure.step == FailureStep::SavingCheckpoint {
            return Ok(ForegroundAction::Wait);
        }
        if matches!(
            failure.original.kind(),
            crate::error::HarnessError::TurnWithdrawnError(_)
        ) && staged.exchange.execution_started_at_ms().is_none()
            && matches!(
                staged.submission.record()?.send_state,
                crate::session::provider::submission::SubmissionStatus::Prepared
            )
        {
            staged.submission.cancel()?;
            self.store
                .stop_and_hide_exchange(Arc::make_mut(&mut staged.exchange), self.clock.now_ms(), &[])?;
            self.clear_name_for_removed_prompt(&staged.exchange)?;
            self.release_exchange_runtime(&staged.exchange.id);
            failure.updates.push(SessionUpdate::DocumentChanged(
                self.hide_exchange(&staged.exchange)?,
            ));
            start.staged_turn = None;
            return self.report_foreground_failure(start);
        }
        if !staged.exchange.is_finished() && matches!(failure.baseline_cleanup, FailureBaselinePhase::Failed) {
            let outcome = failure.outcome();
            if let Err(error) = Arc::make_mut(&mut staged.exchange)
                .begin_finalization(outcome, self.clock.now_ms())
            {
                failure
                    .secondary
                    .push(crate::HarnessError::from(error).context("mark staged failure"));
            }
            Arc::make_mut(&mut staged.exchange).finalization_error = Some(
                failure
                    .secondary
                    .last()
                    .map(|error| format!("{error:#}"))
                    .unwrap_or_else(|| "staged checkpoint unavailable".into()),
            );
            if let Err(error) = self.persist_failed_exchange(&staged.exchange, self.clock.now_ms())
            {
                failure
                    .secondary
                    .push(error.context("persist staged failure"));
            }
        }
        if !staged.exchange.is_finished() && !matches!(failure.baseline_cleanup, FailureBaselinePhase::Failed) {
            let prepared = self.close_failed_exchange(
                Arc::make_mut(&mut staged.exchange), failure.outcome(), None,
            );
            match prepared {
                Ok(Some(job)) => {
                    failure.step = FailureStep::SavingCheckpoint;
                    return Ok(ForegroundAction::Run(
                        ForegroundJob::StartFailureCheckpoint(Box::new(job)),
                    ));
                }
                Ok(None) => {}
                Err(error) => {
                    Arc::make_mut(&mut staged.exchange).finalization_error =
                        Some(crate::error::display_error_chain(&error));
                    failure
                        .secondary
                        .push(error.context("finalize staged exchange"));
                }
            }
        }
        self.release_exchange_runtime(&staged.exchange.id);
        // Failure publication may own a diagnostic that storage could not save. At this point
        // all staged checkpoint work has ended, so transfer that source to the presentation.
        let exchange = start
            .staged_turn
            .take()
            .expect("exchange checked above")
            .exchange;
        let patch = self.update_live_exchange(Arc::unwrap_or_clone(exchange));
        match patch {
            Ok(patch) => failure
                .updates
                .push(SessionUpdate::DocumentChanged(patch)),
            Err(error) => tracing::warn!(%error, "could not present failed exchange"),
        }
        self.report_foreground_failure(start)
    }

    /// Save the checkpoint if the exchange still matches the captured revision.
    pub(crate) fn finish_start_failure_checkpoint(
        &mut self,
        foreground: &mut ForegroundTurn,
        result: Result<checkpoint_settlement::FinalCheckpointResult>,
    ) -> Result<ForegroundAction> {
        let ForegroundTurn::Starting(start) = foreground else {
            crate::error::bail!("turn advanced beyond startup during checkpoint capture");
        };
        let failure = start
            .failure
            .as_mut()
            .context("turn startup error is missing")?;
        crate::error::ensure!(
            failure.step == FailureStep::SavingCheckpoint,
            "unexpected staged failure checkpoint"
        );
        failure.step = FailureStep::CloseExchange;
        let staged = start
            .staged_turn
            .as_mut()
            .context("staged exchange disappeared")?;
        let committed =
            checkpoint_settlement::FinalCheckpointCommit::from_capture(result, |capture| {
                self.commit_final_checkpoint(Arc::make_mut(&mut staged.exchange), capture)
            })?;
        if let Some(diagnostic) = committed.unavailable_reason() {
            tracing::warn!(exchange_id = staged.exchange.id, %diagnostic);
            if let Some(outcome) = staged.exchange.finalization_outcome() {
                Arc::make_mut(&mut staged.exchange).finalization_error = Some(diagnostic);
                self.finish_failed_exchange(Arc::make_mut(&mut staged.exchange), outcome)?;
            }
        }
        self.advance_start_failure(start)
    }
}
