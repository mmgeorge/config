//! Finish provider cleanup and restore or close a failed turn before reporting its error.
use crate::session::ExchangeOutcome;
use crate::session::recovery::{BlockReason, Recovery};

use crate::session::checkpoint_settlement::FinalCheckpointJob;
use super::*;

mod start_failure;
pub(crate) use start_failure::{StartCleanupJob, StartCleanupResult};

/// Preserve the first failure and any distinct cleanup or presentation failure.
pub(crate) struct ForegroundFailure {
    recovery: Recovery,
    original: crate::error::HarnessError,
    cleanup: Option<ProviderError>,
    secondary: Vec<crate::HarnessError>,
    step: FailureStep,
    updates: Vec<SessionUpdate>,
    opening_events: Vec<SessionEvent>,
    baseline_cleanup: FailureBaselinePhase,
    acknowledgment: FailureAcknowledgment,
}

#[derive(Clone, Copy, Eq, PartialEq)]
enum FailureStep {
    WaitForStartJobs,
    ClosingStagedTurn,
    CloseExchange,
    SavingCheckpoint,
    RestorePrompt,
    Report,
}

impl ForegroundFailure {
    fn new(original: crate::HarnessError, recovery: Recovery, step: FailureStep) -> Self {
        Self {
            recovery,
            original,
            cleanup: None,
            secondary: Vec::new(),
            step,
            updates: Vec::new(),
            opening_events: Vec::new(),
            baseline_cleanup: FailureBaselinePhase::Unexamined,
            acknowledgment: FailureAcknowledgment::NotRequired,
        }
    }

    fn outcome(&self) -> ExchangeOutcome {
        match self.original.kind() {
            crate::HarnessError::TurnCancelledError(_) => ExchangeOutcome::Cancelled,
            _ => ExchangeOutcome::Failed,
        }
    }
}

/// A stopped thread keeps the invocation until the session acknowledges its result.
/// Closing the thread or failing before submission leaves nothing to acknowledge.
enum FailureAcknowledgment {
    NotRequired,
    Required,
    Pending,
}

enum FailureBaselinePhase {
    Unexamined,
    Pending,
    Complete,
    Failed,
}

/// Collect a failed pre-baseline owner before optional cancellation rollback, without the session state lock.
pub(crate) struct FailureBaselineJob {
    provider: Arc<Provider>,
    exchange_id: String,
    baseline: AbortedBaseline,
    policy: FailureBaselinePolicy,
}

enum FailureBaselinePolicy {
    Retain,
    NeverConsumed {
        submission: Arc<crate::session::provider::submission::Submission>,
        attempt: forge_provider_api::SendAttemptId,
    },
    Withdrawn {
        submission: Arc<crate::session::provider::submission::Submission>,
        attempt: forge_provider_api::SendAttemptId,
    },
    Retract {
        context: forge_provider_api::OperationContext,
        request: forge_provider_api::InputRetractRequest,
    },
}

enum BaselineDisposition {
    Retracted,
    Retained,
}

/// Carry the captured exchange identity and collection/rollback result back to its owner.
pub(crate) struct FailureBaselineResult {
    exchange_id: String,
    outcome: Result<BaselineDisposition>,
}

/// Transfer an uncollected baseline to the registry if its foreground waiter disappears.
struct AbortedBaseline {
    task: Option<crate::session::checkpoints::CheckpointTask>,
    registry: Arc<crate::session::provider::ProviderRuntime>,
}

impl AbortedBaseline {
    /// Stop the baseline while retaining its handle until an explicit join.
    fn new(
        task: Option<crate::session::checkpoints::CheckpointTask>,
        registry: Arc<crate::session::provider::ProviderRuntime>,
    ) -> Self {
        if let Some(task) = &task {
            task.0.abort();
        }
        Self { task, registry }
    }

    /// Bound foreground waiting while leaving incomplete work owned for drop recovery.
    async fn collect(
        &mut self,
    ) -> std::result::Result<(), crate::session::checkpoints::CheckpointCaptureError> {
        let Some(task) = self.task.as_mut() else {
            return Ok(());
        };
        match tokio::time::timeout(std::time::Duration::from_secs(30), Self::join(task)).await {
            Ok(result) => {
                self.task.take();
                result
            }
            Err(source) => {
                Err(crate::session::checkpoints::CheckpointCaptureError::CollectionDeadline { source })
            }
        }
    }

    /// Treat requested task cancellation as collected, while preserving worker failures.
    async fn join(
        task: &mut crate::session::checkpoints::CheckpointTask,
    ) -> std::result::Result<(), crate::session::checkpoints::CheckpointCaptureError> {
        match (&mut task.0).await {
            Ok(result) => result.map(|_| ()),
            Err(error) if error.is_cancelled() => Ok(()),
            Err(source) => {
                Err(crate::session::checkpoints::CheckpointCaptureError::WorkerJoin { source })
            }
        }
    }
}

impl Drop for AbortedBaseline {
    fn drop(&mut self) {
        let Some(mut task) = self.task.take() else {
            return;
        };
        if let Err(error) = self.registry.retain_cleanup(
            crate::session::provider::threads::CleanupWorkKind::CheckpointCollection,
            async move {
                Self::join(&mut task).await.map_err(
                    crate::session::provider::threads::CleanupWorkError::Checkpoint,
                )
            },
        ) {
            self.registry.record_cleanup_failure(error);
        }
    }
}

impl FailureBaselineJob {
    /// Join the aborted baseline before requesting provider rollback or releasing the host.
    pub(crate) async fn run(mut self) -> FailureBaselineResult {
        let outcome = async {
            self.baseline.collect().await?;
            match self.policy {
                FailureBaselinePolicy::Retain => Ok(BaselineDisposition::Retained),
                FailureBaselinePolicy::NeverConsumed {
                    submission,
                    attempt,
                } => {
                    let record = submission.record()?;
                    Ok(
                        if record.attempt_id == attempt
                            && record.send_state
                                == crate::session::provider::submission::SubmissionStatus::Cancelled
                        {
                            BaselineDisposition::Retracted
                        } else {
                            BaselineDisposition::Retained
                        },
                    )
                }
                FailureBaselinePolicy::Withdrawn {
                    submission,
                    attempt,
                } => {
                    let record = submission.record()?;
                    Ok(
                        if record.attempt_id == attempt
                            && matches!(
                                record.send_state,
                                crate::session::provider::submission::SubmissionStatus::Accepted { .. }
                            )
                        {
                            BaselineDisposition::Retracted
                        } else {
                            BaselineDisposition::Retained
                        },
                    )
                }
                FailureBaselinePolicy::Retract { context, request } => {
                    let thread = request.scope.thread();
                    let outcome = tokio::time::timeout(
                        std::time::Duration::from_secs(30),
                        self.provider.input_retract(context, &thread, request),
                    )
                    .await
                    .context("native cancelled-turn rollback timed out")??;
                    Ok(match outcome {
                        forge_provider_api::InputRetractOutcome::Retracted { .. }
                        | forge_provider_api::InputRetractOutcome::NeverConsumed => {
                            BaselineDisposition::Retracted
                        }
                        forge_provider_api::InputRetractOutcome::Unavailable(_)
                        | forge_provider_api::InputRetractOutcome::Unknown => {
                            BaselineDisposition::Retained
                        }
                    })
                }
            }
        }
        .await;
        FailureBaselineResult {
            exchange_id: self.exchange_id,
            outcome,
        }
    }
}

#[derive(Debug)]
pub struct TurnExecutionError {
    original_message: String,
    pub(crate) cleanup: Option<ProviderError>,
    secondary: Vec<crate::HarnessError>,
}

impl std::fmt::Display for TurnExecutionError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.original_message)?;
        if let Some(cleanup) = &self.cleanup {
            write!(f, ": {cleanup}")?;
        }
        for error in &self.secondary {
            write!(f, "\n{error:#}")?;
        }
        Ok(())
    }
}

impl std::error::Error for TurnExecutionError {}

impl Session {
    fn commit_failed_exchange(
        &mut self,
        exchange: &Exchange,
        now_ms: i64,
        settled_children: &[crate::history::SettledChild],
    ) -> Result<()> {
        self.store.save_foreground_failure(
            exchange,
            now_ms,
            settled_children,
        )?;
        self.remember_following_usage(exchange);
        Ok(())
    }

    fn persist_failed_exchange(&mut self, exchange: &Exchange, now_ms: i64) -> Result<()> {
        let children = self.child_summaries(&exchange.id)?;
        let settled_children = self.child_routes.settled_children(children)?;
        self.commit_failed_exchange(exchange, now_ms, &settled_children)?;
        self.store.publish_exchange_membership(exchange)
    }

    pub(crate) fn finish_failed_exchange(
        &mut self,
        exchange: &mut Exchange,
        outcome: ExchangeOutcome,
    ) -> Result<()> {
        let settled_children = self.prepare_child_settlement(exchange)?;
        let now_ms = self.clock.now_ms();
        exchange.commit_finish(outcome, now_ms, |settled| {
            self.commit_failed_exchange(settled, now_ms, &settled_children)
        })?;
        self.reported_edits.take();
        self.workspace_baseline.take();
        self.store.publish_exchange_membership(exchange)
    }

    /// Settle remaining tools before saving the failure and taking the last checkpoint.
    fn close_failed_exchange(
        &mut self,
        exchange: &mut Exchange,
        outcome: ExchangeOutcome,
        running: Option<&ForegroundFailure>,
    ) -> Result<Option<FinalCheckpointJob>> {
        let now_ms = self.clock.now_ms();
        exchange.begin_finalization(outcome, now_ms)?;
        if let Some(failure) = running
            && matches!(failure.original.kind(),
                crate::error::HarnessError::ProviderError(error) if error.message().is_some())
        {
            let mut diagnostic = format!("{:#}", failure.original);
            if let Some(cleanup) = &failure.cleanup {
                diagnostic.push_str(&format!("\nnative cleanup failed: {cleanup}"));
            }
            exchange.finalization_error = Some(diagnostic);
        }
        exchange.settle_running_turns(outcome, now_ms)?;
        self.persist_failed_exchange(exchange, now_ms)?;
        if running.is_some() && let Some(turn) = exchange.turn.last() {
            self.turn_settlement.begin_settlement(&turn.provider().scope);
        }
        if self.checkpoint.is_none() {
            self.finish_failed_exchange(exchange, outcome)?;
            return Ok(None);
        }
        self.prepare_final_checkpoint(exchange, outcome).map(Some)
    }

    /// Stop the provider and wait for its outstanding work before reporting the error.
    pub(crate) fn fail_foreground(
        &mut self,
        transaction: &mut RunningTurn,
        error: crate::error::HarnessError,
    ) -> Result<ForegroundAction> {
        let recovery = Recovery::foreground(&error);
        self.fail_foreground_with(transaction, error, recovery)
    }

    /// Collect an attempted turn according to the evidence at the failing operation.
    pub(in crate::session) fn fail_foreground_with(
        &mut self,
        transaction: &mut RunningTurn,
        error: crate::error::HarnessError,
        mut recovery: Recovery,
    ) -> Result<ForegroundAction> {
        // Cancellation revokes the old task authority before its final worker results drain.
        // Preserve scoped cancellation instead of closing the binding for that expected revocation.
        let error = if matches!(
            transaction.collection,
            Some(ForegroundCollection::Cancel(_))
        ) && (matches!(error.kind(), crate::error::HarnessError::StaleTaskError(_))
            || matches!(
                error.kind(),
                crate::error::HarnessError::ProviderError(provider_error)
                    if provider_error.is_clean_cancellation()
            )) {
            recovery = Recovery::Interrupt;
            TurnCancelledError.into()
        } else {
            error
        };
        if matches!(error.kind(), crate::error::HarnessError::TurnCancelledError(_))
            && transaction.collection.is_none()
        {
            transaction.collection = Some(ForegroundCollection::Cancel(
                crate::session::command::CancelledInputPolicy::RestoreIfUnconsumed,
            ));
        }
        transaction.reject_callbacks();
        if transaction.failure_cleanup_active {
            if matches!(error.kind(), crate::error::HarnessError::TurnCancelledError(_))
                && matches!(
                    transaction.collection,
                    Some(ForegroundCollection::Cancel(_))
                )
            {
                return Ok(ForegroundAction::Wait);
            }
            let message = error.context("additional foreground failure");
            if let Some(failure) = &mut transaction.failure {
                failure.secondary.push(message);
            } else {
                transaction.failure_secondary.push(message);
            }
            return Ok(ForegroundAction::Wait);
        }
        transaction.failure_cleanup_active = true;
        transaction.draining_events = true;
        // Restart waits for every input to settle. Refuse pending steering now so an
        // unread request cannot wait for the same failed turn to restart.
        transaction.steering.active.retire();
        transaction.native.cancellation.stop_work();
        let native = transaction.native.take_task();
        Ok(ForegroundAction::RunCleanup(
            ForegroundJob::CleanupForeground {
                recovery,
                engine: transaction.engine.clone(),
                native,
                original: error,
                scope: transaction.context.scope.clone(),
            },
        ))
    }

    /// Reuse the confirmed stop so failure cleanup keeps the provider reader open.
    pub(crate) fn settle_collected_cancellation(
        &mut self,
        foreground: &mut ForegroundTurn,
    ) -> Result<ForegroundAction> {
        let ForegroundTurn::Active { phase: TurnPhase::Running, transaction, .. } = foreground else {
            crate::error::bail!("cancelled turn is no longer running");
        };
        transaction.reject_callbacks();
        transaction.failure_cleanup_active = true;
        transaction.draining_events = true;
        self.complete_foreground_cleanup(foreground, TurnCancelledError.into(), Recovery::Keep, Ok(()))
    }

    /// Acknowledge the invocation after failure checkpoints and publications finish.
    fn acknowledge_failed_turn(
        &mut self,
        foreground: &mut ForegroundTurn,
    ) -> Result<Option<ForegroundAction>> {
        let ForegroundTurn::Active { transaction, start, .. } = foreground
        else {
            return Ok(None);
        };
        let Some(failure) = start.failure.as_mut() else {
            return Ok(None);
        };
        if !matches!(
            failure.acknowledgment,
            FailureAcknowledgment::Required
        ) || failure.cleanup.is_some()
        {
            return Ok(None);
        }
        failure.acknowledgment = FailureAcknowledgment::NotRequired;
        let cell = transaction.settlement.clone();
        let prepared = (|| -> Result<bool, ProviderError> {
            if cell.checkout()?.ticket().is_none() {
                return Ok(false);
            }
            cell.seal_mutations(&[])?;
            Ok(true)
        })();
        match prepared {
            Ok(false) => Ok(None),
            Ok(true) => {
                failure.acknowledgment = FailureAcknowledgment::Pending;
                Ok(Some(ForegroundAction::Run(
                    ForegroundJob::AcknowledgeTurn {
                        cell,
                        requirement: SettlementRequirement::Native,
                        unsent: Vec::new(),
                    },
                )))
            }
            Err(error) => {
                failure.secondary.push(
                    crate::HarnessError::from(error).context("read stopped turn for acknowledgment"),
                );
                Ok(None)
            }
        }
    }

    /// Resume failure handling after the provider replies.
    pub(crate) fn finish_failure_acknowledgment(
        &mut self,
        foreground: &mut ForegroundTurn,
        result: Result<(), crate::session::provider::threads::SettlementError>,
    ) -> Result<ForegroundAction> {
        let failure = match foreground {
            ForegroundTurn::Active { start, .. } => start.failure.as_mut(),
            ForegroundTurn::Starting(_)
            | ForegroundTurn::Done(_)
            | ForegroundTurn::Transitioning => None,
        }
        .context("turn acknowledgment arrived without a pending failure")?;
        crate::error::ensure!(
            matches!(failure.acknowledgment, FailureAcknowledgment::Pending),
            "unexpected turn acknowledgment"
        );
        failure.acknowledgment = FailureAcknowledgment::NotRequired;
        if let Err(error) = result {
            failure
                .secondary
                .push(crate::HarnessError::from(error).context("acknowledge stopped turn"));
        }
        self.finish_foreground_failure(foreground)
    }

    /// Create the native rollback request for the exact cancelled submission and history boundary.
    fn output_free_retraction(
        transaction: &RunningTurn,
    ) -> Result<Option<FailureBaselinePolicy>> {
        let Some((scope, boundary)) = &transaction.retraction_boundary else {
            return Ok(None);
        };
        let Some(submission) = &transaction.request.submission else {
            return Ok(None);
        };
        let Some(handoff) = transaction
            .request
            .send_tracker
            .observer()
            .current()
            .map_err(|error| crate::HarnessError::External(Box::new(error)))?
        else {
            return Ok(None);
        };
        let record = submission.record()?;
        if scope != &transaction.context.scope
            || handoff.scope() != scope
            || handoff.attempt_id() != &record.attempt_id
            || handoff.submission_id() != submission.receipt_id()
        {
            return Ok(None);
        }
        let operation = crate::session::provider::operation::OperationControl::new(
            forge_provider_api::ProviderOperation::InputRetract,
            forge_provider_api::OperationId::new(format!(
                "retract:{}:{}",
                submission.id(),
                record.attempt_id.as_str()
            ))?,
        )?;
        Ok(Some(FailureBaselinePolicy::Retract {
            context: operation.context(),
            request: forge_provider_api::InputRetractRequest {
                scope: scope.clone(),
                submission_id: submission.receipt_id().clone(),
                attempt_id: record.attempt_id.clone(),
                boundary: boundary.clone(),
                authorization: forge_provider_api::RetractionAuthorization::OutputFreeCancellation,
            },
        }))
    }

    /// Start cleanup even if the provider has not accepted the turn yet.
    pub(crate) fn fail_turn(
        &mut self,
        foreground: &mut ForegroundTurn,
        error: crate::error::HarnessError,
    ) -> Result<ForegroundAction> {
        foreground.reject_callbacks();
        match foreground {
            ForegroundTurn::Starting(start) => {
                let error = if start.stop_requested()
                    && matches!(
                        error.kind(),
                        crate::error::HarnessError::ProviderError(provider_error)
                            if provider_error.is_clean_cancellation()
                    ) {
                    TurnCancelledError.into()
                } else {
                    error
                };
                if let Some(failure) = &mut start.failure {
                    if matches!(
                        failure.original.kind(),
                        crate::error::HarnessError::TurnCancelledError(_)
                    ) && matches!(error.kind(), crate::error::HarnessError::TurnCancelledError(_))
                    {
                        return Ok(ForegroundAction::Wait);
                    }
                    failure
                        .secondary
                        .push(error.context("additional turn startup error"));
                    return Ok(ForegroundAction::Wait);
                }
                let recovery = Recovery::turn_start(&error);
                start.failure = Some(ForegroundFailure::new(
                    error, recovery, FailureStep::WaitForStartJobs,
                ));
                Ok(ForegroundAction::WaitForPublicationDrain)
            }
            ForegroundTurn::Active { transaction, start, .. } => {
                if let Some(failure) = &mut start.failure {
                    failure
                        .secondary
                        .push(error.context("additional foreground failure"));
                    Ok(ForegroundAction::Wait)
                } else {
                    self.fail_foreground(transaction, error)
                }
            }
            ForegroundTurn::Done(_) | ForegroundTurn::Transitioning => Err(error),
        }
    }

    /// Record typed cleanup separately and retain all observations accepted before closure.
    pub(crate) fn complete_foreground_cleanup(
        &mut self,
        foreground: &mut ForegroundTurn,
        original: crate::error::HarnessError,
        recovery: Recovery,
        cleanup: Result<(), ProviderError>,
    ) -> Result<ForegroundAction> {
        let (transaction, _start) = match foreground {
            ForegroundTurn::Active { transaction, start, .. } => (transaction, start),
            _ => crate::error::bail!("cleanup completed without its foreground owner"),
        };
        if transaction.failure.is_none() {
            let acknowledgment =
                if cleanup.is_ok() && matches!(recovery, Recovery::Keep | Recovery::Interrupt) {
                    FailureAcknowledgment::Required
                } else {
                    FailureAcknowledgment::NotRequired
                };
            transaction.failure = Some(ForegroundFailure {
                cleanup: cleanup.err(),
                secondary: std::mem::take(&mut transaction.failure_secondary),
                acknowledgment,
                ..ForegroundFailure::new(original, recovery, FailureStep::CloseExchange)
            });
        }
        if let Err(error) = self.collect_foreground_observations(transaction) {
            transaction
                .failure
                .as_mut()
                .expect("foreground cleanup installs its failure before draining observations")
                .secondary
                .push(error.context("foreground observation drain failed"));
        }
        self.advance_foreground_failure(foreground)
    }

    /// Advance to failure publication after retained observations have been applied.
    pub(crate) fn advance_foreground_failure(
        &mut self,
        foreground: &mut ForegroundTurn,
    ) -> Result<ForegroundAction> {
        let (transaction, start) = match foreground {
            ForegroundTurn::Active { transaction, start, .. } => (transaction, start),
            _ => crate::error::bail!("failure observations have no foreground owner"),
        };
        if transaction.failure.is_none() {
            return Ok(ForegroundAction::Wait);
        }
        if transaction.pending_session_observations.is_empty()
            && let Err(error) = self.collect_foreground_observations(transaction)
        {
            transaction
                .failure
                .as_mut()
                .expect("foreground failure was checked before refilling observations")
                .secondary
                .push(error.context("foreground observation drain failed"));
        }
        if !transaction.pending_session_observations.is_empty()
            || transaction.observation_publication_in_flight
        {
            return Ok(ForegroundAction::Wait);
        }
        start.events.extend(
            self.retire_foreground_children(&transaction.context.exchange.record().id)?,
        );
        if let Some(action) = self.resolve_cancelled_input(transaction, start)? {
            return Ok(action);
        }
        let failure = transaction.failure.as_mut().expect("failure checked above");
        if transaction
            .context
            .runtime
            .as_ref()
            .is_some_and(|runtime| runtime.checkpoint.is_some())
        {
            return Ok(ForegroundAction::Wait);
        }
        if failure.step == FailureStep::SavingCheckpoint {
            return Ok(ForegroundAction::Wait);
        }
        let interaction = &mut transaction.context.exchange;
        if failure.step == FailureStep::CloseExchange
            && !matches!(failure.original.kind(), crate::HarnessError::TurnWithdrawnError(_))
            && !interaction.record().is_finished()
        {
            let result = self.close_failed_exchange(
                interaction.record_mut(), failure.outcome(), Some(failure),
            );
            match result {
                Ok(Some(job)) => {
                    failure.step = FailureStep::SavingCheckpoint;
                    return Ok(ForegroundAction::Run(ForegroundJob::FailureCheckpoint(Box::new(job))));
                }
                Ok(None) => {}
                Err(error) => {
                    interaction.append_checkpoint_diagnostic(crate::error::display_error_chain(&error));
                    failure.secondary.push(error.context("finalize failed exchange"));
                }
            }
            if let Some(turn) = interaction.record().turn.last() {
                self.turn_settlement.end_settlement(&turn.provider().scope);
            }
        }
        failure.step = FailureStep::Report;
        if start.submission.is_none()
            && let Some(finalization) = transaction.finalization.take()
        {
            start.submission = finalization.submission;
            start.events.extend(finalization.events);
        }
        failure.opening_events.append(&mut start.events);
        if !matches!(
            failure.original.kind(),
            crate::error::HarnessError::TurnWithdrawnError(_)
        ) {
            let interaction = transaction.context.exchange.record();
            let patch = (|| {
                let exchange = self
                    .exchange_for_settlement(&interaction.id)?
                    .filter(|exchange| exchange.is_finished() && !interaction.is_finished())
                    .unwrap_or_else(|| interaction.clone());
                self.update_live_exchange(exchange)
            })();
            match patch {
                Ok(timeline) => failure
                    .updates
                    .push(SessionUpdate::DocumentChanged(timeline)),
                Err(error) => tracing::warn!(%error, "could not present failed exchange"),
            }
        }
        start.failure = transaction.failure.take();
        self.report_foreground_failure(start)
    }

    /// Wait for the stop result before deciding whether the prompt can be restored.
    fn resolve_cancelled_input(
        &mut self,
        transaction: &mut RunningTurn,
        start: &TurnStart,
    ) -> Result<Option<ForegroundAction>> {
        // Restoration deletes the exchange as if the provider never saw its prompt. A collection
        // that failed proves nothing about what the provider consumed, so the exchange stays.
        let restores_prompt = super::cancellation::restores_prompt(transaction)
            && start.stop_status() != Some(start::StopStatus::Failed);
        let native_retraction = if !restores_prompt {
            None
        } else if let Some(withdrawn) = &transaction.withdrawn_input
            && let Some(submission) = &transaction.request.submission
            && withdrawn.submission_id() == submission.receipt_id()
            && withdrawn.attempt_id() == &submission.record()?.attempt_id
        {
            Some(FailureBaselinePolicy::Withdrawn {
                submission: submission.clone(),
                attempt: withdrawn.attempt_id().clone(),
            })
        } else if self.capability.native_turn_rollback {
            Self::output_free_retraction(transaction)?
        } else {
            None
        };
        let failure = transaction.failure.as_mut().expect("failure checked before cancellation");
        match failure.baseline_cleanup {
            FailureBaselinePhase::Complete => return Ok(None),
            FailureBaselinePhase::Pending => return Ok(Some(ForegroundAction::Wait)),
            FailureBaselinePhase::Unexamined | FailureBaselinePhase::Failed => {}
        }
        if restores_prompt && start.stop_status() == Some(start::StopStatus::Pending) {
            return Ok(Some(ForegroundAction::Wait));
        }
        let cancelled = failure.outcome() == ExchangeOutcome::Cancelled;
        let can_restore = cancelled && failure.cleanup.is_none() && restores_prompt;
        let never_consumed = if can_restore
            && let Some(submission) = &transaction.request.submission
            && matches!(
                submission.retire_prepared()?,
                crate::session::provider::submission::SubmissionRetirement::Cancelled
            )
        {
            Some((submission.clone(), submission.record()?.attempt_id.clone()))
        } else {
            None
        };
        let rollback = native_retraction.filter(|_| can_restore && never_consumed.is_none());
        let (baseline_blocked, baseline_committed) =
            transaction
                .context
                .runtime
                .as_ref()
                .map_or((false, false), |runtime| {
                    (
                        runtime.tools_blocked() && (runtime.checkpoint.is_some() || cancelled),
                        !runtime.tools_blocked() && runtime.checkpoint.is_none(),
                    )
                });
        let settles_now = never_consumed.is_some() || baseline_blocked;
        if !(settles_now || (rollback.is_some() && baseline_committed)) {
            return Ok(None);
        }
        let runtime = transaction.context.runtime.as_mut()
            .context("cancelled turn has no checkpoint runtime")?;
        if let Some(gate) = &runtime.tool_gate {
            gate.complete(Err(crate::session::checkpoints::CheckpointGateError::GateClosed));
        }
        let baseline = AbortedBaseline::new(runtime.checkpoint.take(), self.provider_threads());
        let policy = match (never_consumed, rollback) {
            (Some((submission, attempt)), _) => FailureBaselinePolicy::NeverConsumed {
                submission,
                attempt,
            },
            (None, Some(policy)) => policy,
            (None, None) => FailureBaselinePolicy::Retain,
        };
        failure.baseline_cleanup = FailureBaselinePhase::Pending;
        let interaction = &mut transaction.context.exchange;
        if settles_now {
            // Join the checkpoint worker even if saving the failed turn also fails.
            if let Err(error) = self.close_before_tools_started(interaction, failure) {
                failure.secondary.push(error.context("settle failed pre-baseline exchange"));
            }
            failure.step = FailureStep::Report;
        }
        Ok(Some(ForegroundAction::Run(ForegroundJob::FailureBaseline(
            FailureBaselineJob {
                provider: self.provider_runtime.provider.clone(),
                exchange_id: interaction.record().id.clone(),
                baseline,
                policy,
            },
        ))))
    }

    fn close_before_tools_started(
        &mut self,
        interaction: &mut ActiveExchange,
        failure: &ForegroundFailure,
    ) -> Result<()> {
        let outcome = failure.outcome();
        if outcome == ExchangeOutcome::Cancelled {
            self.interrupt_chat_questions(&interaction.record().id)?;
        } else {
            self.retire_stopped_questions(Some(&interaction.record().id))?;
        }
        interaction.prepare_failure(match &failure.cleanup {
            Some(cleanup) => Some(format!(
                "{:#}; native cleanup failed: {cleanup}", failure.original
            )),
            None => (outcome == ExchangeOutcome::Failed).then(|| format!("{:#}", failure.original)),
        });
        self.finish_failed_exchange(interaction.record_mut(), outcome)
    }

    /// Apply collection or cancellation proof only to the failed exchange that owns the baseline.
    pub(crate) fn complete_failure_baseline(
        &mut self,
        foreground: &mut ForegroundTurn,
        result: FailureBaselineResult,
    ) -> Result<ForegroundAction> {
        let transaction = match foreground {
            ForegroundTurn::Active { transaction, .. } => transaction,
            _ => crate::error::bail!("baseline collection has no foreground owner"),
        };
        let failure = transaction
            .failure
            .as_mut()
            .context("baseline collection failure owner is missing")?;
        crate::error::ensure!(
            matches!(failure.baseline_cleanup, FailureBaselinePhase::Pending)
                && transaction.context.exchange.record().id == result.exchange_id,
            "baseline collection result crosses foreground ownership"
        );
        failure.baseline_cleanup = FailureBaselinePhase::Complete;
        match result.outcome {
            Ok(BaselineDisposition::Retracted) => {
                transaction
                    .context
                    .exchange
                    .stop_and_hide(&mut self.store, self.clock.now_ms())?;
                self.clear_name_for_removed_prompt(transaction.context.exchange.record())?;
                self.removed_exchange_id = Some(result.exchange_id.as_str().into());
                transaction.context.runtime.take();
                failure.original = TurnWithdrawnError {
                    prompt: transaction.context.exchange.record().prompt.clone(),
                }
                .into();
                failure.updates.push(SessionUpdate::DocumentChanged(
                    self.hide_exchange(transaction.context.exchange.record())?,
                ));
            }
            Ok(BaselineDisposition::Retained) => {}
            Err(error) => failure
                .secondary
                .push(error.context("collect failed baseline or roll back cancelled native turn")),
        }
        self.advance_foreground_failure(foreground)
    }

    /// Commit the final failure checkpoint or retry if its revision became stale.
    pub(crate) fn complete_foreground_failure_checkpoint(
        &mut self,
        foreground: &mut ForegroundTurn,
        result: Result<checkpoint_settlement::FinalCheckpointResult>,
    ) -> Result<ForegroundAction> {
        let transaction = match foreground {
            ForegroundTurn::Active { transaction, .. } => transaction,
            _ => crate::error::bail!("failure checkpoint has no foreground owner"),
        };
        let failure = transaction
            .failure
            .as_mut()
            .context("failure checkpoint state missing")?;
        crate::error::ensure!(
            failure.step == FailureStep::SavingCheckpoint,
            "unexpected failure checkpoint result"
        );
        failure.step = FailureStep::CloseExchange;
        let exchange = &mut transaction.context.exchange;
        let committed =
            checkpoint_settlement::FinalCheckpointCommit::from_capture(result, |capture| {
                self.commit_final_checkpoint(exchange.record_mut(), capture)
            })?;
        if let Some(diagnostic) = committed.unavailable_reason() {
            tracing::warn!(exchange_id = exchange.record().id, %diagnostic);
            if let Some(outcome) = exchange.record().finalization_outcome() {
                exchange.append_checkpoint_diagnostic(diagnostic);
                if let Err(error) = self.finish_failed_exchange(exchange.record_mut(), outcome) {
                    failure
                        .secondary
                        .push(error.context("close failed exchange"));
                }
            }
        }
        if let Some(turn) = exchange.record().turn.last() {
            self.turn_settlement.end_settlement(&turn.provider().scope);
        }
        failure.step = FailureStep::Report;
        self.advance_foreground_failure(foreground)
    }

    /// Join the baseline worker without admitting any successor during cleanup.
    pub(crate) fn apply_foreground_failure_checkpoint(
        &mut self,
        transaction: &mut RunningTurn,
        result: Result<crate::session::checkpoints::CheckpointRecord>,
    ) -> Result<ForegroundAction> {
        let runtime = transaction
            .context
            .runtime
            .as_mut()
            .context("failure runtime is missing")?;
        if let Err(error) = self.finish_initial_checkpoint(
            runtime,
            transaction.context.exchange.record_mut(),
            result,
        ) {
            let message = error.context("initial checkpoint failed during cleanup");
            if let Some(failure) = &mut transaction.failure {
                failure.secondary.push(message);
            } else {
                transaction.failure_secondary.push(message);
            }
        }
        Ok(ForegroundAction::Wait)
    }

    /// Publish the error before releasing the input.
    fn report_foreground_failure(
        &mut self,
        start: &mut TurnStart,
    ) -> Result<ForegroundAction> {
        if start.reset_check_setup {
            self.check_setup = false;
            start.reset_check_setup = false;
        }
        let failure = start
            .failure
            .as_mut()
            .context("failure state missing")?;
        if !failure.opening_events.is_empty() {
            return Ok(ForegroundAction::Run(
                ForegroundJob::PublishEvents(TurnPublication::StartFailure, std::mem::take(
                    &mut failure.opening_events,
                )),
            ));
        }
        if let Some(discussion) = start.question_discussion.take()
            && let Err(error) = self.finish_question_discussion(discussion)
        {
            failure
                .secondary
                .push(error.context("restore question state"));
        }
        if matches!(
            failure.original.kind(),
            crate::error::HarnessError::TurnWithdrawnError(_)
        ) {
            failure.step = FailureStep::RestorePrompt;
            return Ok(ForegroundAction::WaitForPublicationDrain);
        }
        self.event_sink = start.sink.clone();
        // The transcript's cancelled heading reports a requested stop or reconfiguration.
        if !matches!(
            failure.original.kind(),
            crate::error::HarnessError::TurnCancelledError(_)
        ) {
            let diagnostic = updates::DiagnosticView {
                kind: forge_provider_api::ProviderErrorKind::Unknown,
                message: forge_provider_api::SanitizedMessage::new(
                    failure.original.display_message(),
                )
                .expect("host diagnostic is nonempty"),
                severity: updates::DiagnosticSeverity::Error,
                scope: crate::session::provider::EventScope::Binding {
                    thread_id: forge_provider_api::ThreadId::from(
                        crate::session::provider::ThreadIdentity::root(&self.info.id),
                    ),
                },
                native_scope: forge_provider_api::WarningScope::Provider,
            };
            failure.updates.push(SessionUpdate::Diagnostic { diagnostic });
        }
        Ok(self.publish_failure_updates(failure))
    }

    /// Forward the committed failure updates before releasing the failed owner.
    fn publish_failure_updates(&mut self, failure: &mut ForegroundFailure) -> ForegroundAction {
        match self.pending_updates(std::mem::take(&mut failure.updates)) {
            Ok(pending_updates) => {
                ForegroundAction::RunCleanup(ForegroundJob::Publish(TurnPublication::Failure, pending_updates))
            }
            Err(error) => {
                failure
                    .secondary
                    .push(error.context("prepare failure publication"));
                ForegroundAction::WaitForPublicationDrain
            }
        }
    }

    /// Report the error after publishing the opening events.
    pub(crate) fn start_failure_events_sent(
        &mut self,
        foreground: &mut ForegroundTurn,
        result: Result<()>,
    ) -> Result<ForegroundAction> {
        let start = match foreground {
            ForegroundTurn::Starting(start)
            | ForegroundTurn::Active { start, .. } => start,
            ForegroundTurn::Done(_) | ForegroundTurn::Transitioning => {
                crate::error::bail!("opening events arrived without a pending failure")
            }
        };
        if let Err(error) = result {
            start
                .failure
                .as_mut()
                .context("failure state missing")?
                .secondary
                .push(error.context("publish opening events"));
        }
        self.report_foreground_failure(start)
    }

    /// Restore a retracted host snapshot after every already-started service job has joined.
    fn restore_retracted_submission(
        &mut self,
        start: &mut TurnStart,
    ) -> Result<ForegroundAction> {
        let failure = start
            .failure
            .as_mut()
            .context("failure state missing")?;
        if let Some(snapshot) = start.submission.take() {
            if let Err(error) = self.restore_prompt(snapshot) {
                failure
                    .secondary
                    .push(error.context("restore retracted control state"));
            }
        } else {
            failure
                .secondary
                .push("retracted prompt snapshot is missing".into());
        }
        failure.step = FailureStep::Report;
        self.event_sink = start.sink.clone();
        Ok(self.publish_failure_updates(failure))
    }

    /// Wait for the session to finish publishing the failure before responding.
    pub(crate) fn foreground_failure_published(
        &mut self,
        foreground: &mut ForegroundTurn,
        result: Result<()>,
    ) -> Result<ForegroundAction> {
        let start = match foreground {
            ForegroundTurn::Starting(start)
            | ForegroundTurn::Active { start, .. } => start,
            ForegroundTurn::Done(_) | ForegroundTurn::Transitioning => {
                crate::error::bail!("failure publication has no owner")
            }
        };
        let failure = start
            .failure
            .as_mut()
            .context("failure state missing")?;
        if let Err(error) = result {
            failure.secondary.push(error.context("failure publication"));
        }
        Ok(ForegroundAction::WaitForPublicationDrain)
    }

    /// Release the owner only after cleanup, presentation and service job collection.
    pub(crate) fn finish_foreground_failure(
        &mut self,
        foreground: &mut ForegroundTurn,
    ) -> Result<ForegroundAction> {
        let start = match foreground {
            ForegroundTurn::Starting(start)
            | ForegroundTurn::Active { start, .. } => start,
            ForegroundTurn::Done(_) | ForegroundTurn::Transitioning => {
                crate::error::bail!("failure drain has no owner")
            }
        };
        match start.failure.as_ref().map(|failure| failure.step) {
            Some(FailureStep::WaitForStartJobs) => return self.close_staged_turn(start),
            Some(FailureStep::RestorePrompt) => return self.restore_retracted_submission(start),
            _ => {}
        }
        if let Some(action) = self.acknowledge_failed_turn(foreground)? {
            return Ok(action);
        }
        let restarting = match &*foreground {
            ForegroundTurn::Starting(start)
            | ForegroundTurn::Active { start, .. } => {
                start.restarting()
            }
            ForegroundTurn::Done(_) | ForegroundTurn::Transitioning => false,
        };
        let failed_task = match &*foreground {
            ForegroundTurn::Active { transaction, .. } => {
                transaction.context.task.as_ref().map(|task| task.permit.clone())
            }
            ForegroundTurn::Starting(start) => match &start.kind {
                crate::session::input::InputKind::TaskEntry { revision, .. }
                | crate::session::input::InputKind::TaskContinuation { revision, .. } => self
                    .tasks
                    .current()?
                    .filter(|task| &task.revision == revision)
                    .map(|task| task.permit()),
                _ => None,
            },
            ForegroundTurn::Done(_) | ForegroundTurn::Transitioning => None,
        };
        if !restarting && let Some(permit) = failed_task {
            let _ = self.tasks.observe_foreground_failure(
                &mut self.store,
                &permit,
                self.clock.now_ms(),
            )?;
        }
        let settlement = match &*foreground {
            ForegroundTurn::Active { transaction, .. } => {
                Some(transaction.settlement.clone())
            }
            ForegroundTurn::Starting(_)
            | ForegroundTurn::Done(_)
            | ForegroundTurn::Transitioning => None,
        };
        let collected = match settlement {
            Some(settlement) if self.turn_settlement.pending().is_some() => {
                self.turn_settlement.fail(&settlement)
            }
            _ => Ok(()),
        };
        // Steering admitted before the lane closed and never read by the native turn stays
        // `Prepared`. Release it now: its delivery observes the closed lane and returns the
        // message to the queue, rather than waiting for a transaction that a restart retains.
        if let ForegroundTurn::Active { transaction, .. } = &mut *foreground
        {
            transaction.steering.discard_unsent();
        }
        let start = match foreground {
            ForegroundTurn::Starting(start)
            | ForegroundTurn::Active { start, .. } => start,
            _ => unreachable!("failure owner checked above"),
        };
        let mut failure = start.failure.take().context("failure state missing")?;
        if let Err(error) = collected {
            if failure.recovery != Recovery::Block(BlockReason::Storage) {
                failure.recovery = Recovery::Block(BlockReason::Host);
            }
            failure
                .secondary
                .push(error.context("collect failed host settlement"));
        }
        self.event_sink = None;
        // After a confirmed stop, cancellation or withdrawal finishes the turn.
        // Treating either as a provider failure would prevent queued input from starting.
        if start.stop_status() == Some(start::StopStatus::Confirmed)
            && failure.cleanup.is_none()
            && failure.secondary.is_empty()
        {
            let response = if let crate::error::HarnessError::TurnWithdrawnError(retracted) =
                failure.original.kind()
            {
                Some(
                    ProtocolError::new("turn_retracted", retracted.to_string())
                        .with_details(retracted)
                        .expect("retracted prompt contains only text"),
                )
            } else if matches!(
                failure.original.kind(),
                crate::error::HarnessError::TurnCancelledError(_)
            ) {
                Some(ProtocolError::new(
                    if start.restarting() {
                        "turn_reconfigured"
                    } else {
                        "turn_cancelled"
                    },
                    failure.original.to_string(),
                ))
            } else {
                None
            };
            if let Some(response) = response {
                let result = ForegroundResult {
                    response: Err(response),
                    event: std::mem::take(&mut start.events),
                };
                *foreground = ForegroundTurn::Done(result);
                return Ok(ForegroundAction::Finish);
            }
        }
        let recovery = failure
            .recovery
            .settled(failure.cleanup.as_ref(), &failure.secondary);
        let error = if failure.cleanup.is_some() || !failure.secondary.is_empty() {
            let original_message = format!("{:#}", failure.original);
            failure.original.context(TurnExecutionError {
                original_message,
                cleanup: failure.cleanup,
                secondary: failure.secondary,
            })
        } else {
            failure.original
        };
        Ok(ForegroundAction::FinishFailure(error, recovery))
    }
}
