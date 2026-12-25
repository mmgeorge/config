//! Finish provider cleanup and restore or close a failed turn before reporting its error.
use crate::session::ExchangeOutcome;
use crate::session::recovery::{BlockReason, Recovery};

use crate::session::checkpoint_settlement::FinalCheckpointJob;
use super::*;

mod failed_start;
pub(crate) use failed_start::{StartCleanupJob, StartCleanupResult};

impl ProviderStream {
    /// Verify saved tool changes and release the provider reply even when validation fails.
    pub(in crate::session) fn finish_cancelled_tools(&self) -> Result<()> {
        let saved = self.settlement.seal_mutations(&[])
            .and_then(|()| self.settlement.validate_mutations());
        let released = self.settlement.checkout().map(|mut checkout| drop(checkout.take()));
        crate::HarnessError::collect_failures([
            saved.context("a tool change could not be confirmed"),
            released.context("release the cancelled provider reply"),
        ])
    }
}

/// Preserve the first failure and any distinct cleanup or presentation failure.
pub(crate) struct ExchangeFailure {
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
    WaitingForCleanup,
    WaitForStartJobs,
    ClosingStagedTurn,
    CloseExchange,
    SavingCheckpoint,
    RestorePrompt,
    Report,
}

impl ExchangeFailure {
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

enum BaselineStatus {
    Retracted,
    Retained,
}

/// Carry the captured exchange identity and collection/rollback result back to its owner.
pub(crate) struct FailureBaselineResult {
    exchange_id: String,
    outcome: Result<BaselineStatus>,
}

/// Transfer an uncollected baseline to the registry if its request waiter disappears.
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

    /// Bound request waiting while leaving incomplete work owned for drop recovery.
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
                FailureBaselinePolicy::Retain => Ok(BaselineStatus::Retained),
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
                            BaselineStatus::Retracted
                        } else {
                            BaselineStatus::Retained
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
                            BaselineStatus::Retracted
                        } else {
                            BaselineStatus::Retained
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
                            BaselineStatus::Retracted
                        }
                        forge_provider_api::InputRetractOutcome::Unavailable(_)
                        | forge_provider_api::InputRetractOutcome::Unknown => {
                            BaselineStatus::Retained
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

impl Session {
    fn commit_failed_exchange(
        &mut self,
        exchange: &Exchange,
        now_ms: i64,
        settled_children: &[forge_history::exchange::agent::AgentRecord<'_>],
    ) -> Result<()> {
        self.store.save_exchange_failure(
            exchange,
            now_ms,
            settled_children,
        )?;
        self.remember_following_usage(exchange);
        Ok(())
    }

    fn persist_failed_exchange(&mut self, exchange: &Exchange, now_ms: i64) -> Result<()> {
        let children = self.child_summaries(&exchange.id)?;
        let settled_children = self.child_routes.settled_children(&children)?;
        self.commit_failed_exchange(exchange, now_ms, &settled_children)?;
        self.store.update_exchange_cache(exchange)
    }

    pub(crate) fn finish_failed_exchange(
        &mut self,
        exchange: &mut Exchange,
        outcome: ExchangeOutcome,
    ) -> Result<()> {
        let children = self.child_summaries(&exchange.id)?;
        let settled_children = self.prepare_child_settlement(exchange, &children)?;
        let now_ms = self.clock.now_ms();
        exchange.commit_finish(outcome, now_ms, |settled| {
            self.commit_failed_exchange(settled, now_ms, &settled_children)
        })?;
        self.edits.take();
        self.workspace_baseline.take();
        self.store.update_exchange_cache(exchange)
    }

    /// Settle remaining tools before saving the failure and taking the last checkpoint.
    fn close_failed_exchange(
        &mut self,
        exchange: &mut Exchange,
        outcome: ExchangeOutcome,
        running: Option<&ExchangeFailure>,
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
        exchange.finish_open_turns(outcome, now_ms)?;
        self.persist_failed_exchange(exchange, now_ms)?;
        if self.checkpoint.is_none() {
            self.finish_failed_exchange(exchange, outcome)?;
            return Ok(None);
        }
        self.prepare_final_checkpoint(exchange, outcome).map(Some)
    }

    /// Stop the provider and wait for its outstanding work before reporting the error.
    pub(super) fn fail_request(
        &mut self,
        stream: &mut ProviderStream,
        error: crate::error::HarnessError,
    ) -> Result<ExchangeAction> {
        let recovery = Recovery::input_error(&error);
        self.start_failure_cleanup(stream, error, recovery)
    }

    /// Collect an attempted turn according to the evidence at the failing operation.
    pub(in crate::session) fn start_failure_cleanup(
        &mut self,
        stream: &mut ProviderStream,
        error: crate::error::HarnessError,
        mut recovery: Recovery,
    ) -> Result<ExchangeAction> {
        // Cancellation revokes the old task authority before its final worker results drain.
        // Preserve scoped cancellation instead of closing the binding for that expected revocation.
        let error = if matches!(
            stream.collection,
            Some(StopReason::Cancel(_))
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
            && stream.collection.is_none()
        {
            stream.collection = Some(StopReason::Cancel(
                crate::session::command::CancelledInputPolicy::RestoreIfUnconsumed,
            ));
        }
        stream.reject_callbacks();
        if let Some(failure) = &mut stream.failure {
            if matches!(error.kind(), crate::error::HarnessError::TurnCancelledError(_))
                && matches!(
                    stream.collection,
                    Some(StopReason::Cancel(_))
                )
            {
                return Ok(ExchangeAction::Wait);
            }
            failure
                .secondary
                .push(error.context("additional request failure"));
            return Ok(ExchangeAction::Wait);
        }
        stream.failure = Some(ExchangeFailure::new(
            error, recovery, FailureStep::WaitingForCleanup,
        ));
        stream.draining_events = true;
        // Restart waits for every input to settle. Refuse pending steering now so an
        // unread request cannot wait for the same failed turn to restart.
        stream.steering.active.retire();
        stream.cancellation.stop_work();
        let native = stream.state.take_task();
        Ok(ExchangeAction::RunCleanup(
            ExchangeJob::CancelProvider {
                recovery,
                engine: stream.engine.clone(),
                native,
                scope: stream.scope.clone(),
            },
        ))
    }

    /// Reuse the confirmed stop so failure cleanup keeps the provider reader open.
    pub(super) fn settle_collected_cancellation(
        &mut self,
        active: &mut ActiveExchange,
        input_request: &mut InputRequest,
    ) -> Result<ExchangeAction> {
        let stream = input_request.stream.as_deref_mut().context("missing provider stream")?;
        stream.reject_callbacks();
        crate::error::ensure!(
            stream.failure.is_none(),
            "cancelled turn is already handling a failure"
        );
        stream.failure = Some(ExchangeFailure::new(
            TurnCancelledError.into(), Recovery::Keep, FailureStep::WaitingForCleanup,
        ));
        stream.draining_events = true;
        self.provider_stopped(active, input_request, Ok(()))
    }

    /// Acknowledge the invocation after failure checkpoints and editor updates finish.
    fn acknowledge_failed_turn(
        &mut self,
        input_request: &mut InputRequest,
    ) -> Result<Option<ExchangeAction>> {
        let start = &mut input_request.start;
        let Some(stream) = &input_request.stream else {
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
        let cell = stream.settlement.clone();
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
                Ok(Some(ExchangeAction::Run(
                    ExchangeJob::AcknowledgeTurn {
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
    pub(super) fn finish_failure_acknowledgment(
        &mut self,
        input_request: &mut InputRequest,
        result: Result<(), crate::session::provider::threads::SettlementError>,
    ) -> Result<ExchangeAction> {
        let failure = input_request.start.failure.as_mut()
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
        self.finish_failure(input_request)
    }

    /// Create the native rollback request for the exact cancelled submission and history boundary.
    fn output_free_retraction(
        stream: &ProviderStream,
    ) -> Result<Option<FailureBaselinePolicy>> {
        let Some((scope, boundary)) = &stream.retraction_boundary else {
            return Ok(None);
        };
        let Some(submission) = &stream.prompt.request.submission else {
            return Ok(None);
        };
        let Some(handoff) = stream
            .prompt
            .request
            .send_tracker
            .subscribe()
            .current()
            .map_err(|error| crate::HarnessError::External(Box::new(error)))?
        else {
            return Ok(None);
        };
        let record = submission.record()?;
        if scope != &stream.scope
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
    pub(super) fn fail_turn(
        &mut self,
        input_request: &mut InputRequest,
        error: crate::error::HarnessError,
    ) -> Result<ExchangeAction> {
        input_request.reject_callbacks();
        let start = &mut input_request.start;
        if let Some(stream) = input_request.stream.as_mut() {
            if let Some(failure) = &mut start.failure {
                failure.secondary.push(error.context("additional request failure"));
                return Ok(ExchangeAction::Wait);
            }
            return self.fail_request(stream, error);
        }
        let error = if start.stop_requested()
            && matches!(error.kind(), crate::error::HarnessError::ProviderError(provider_error)
                if provider_error.is_clean_cancellation())
        {
            TurnCancelledError.into()
        } else {
            error
        };
        if let Some(failure) = &mut start.failure {
            if !matches!((failure.original.kind(), error.kind()), (
                crate::HarnessError::TurnCancelledError(_), crate::HarnessError::TurnCancelledError(_)
            )) {
                failure.secondary.push(error.context("additional turn startup error"));
            }
            return Ok(ExchangeAction::Wait);
        }
        let recovery = Recovery::turn_start(&error);
        start.failure = Some(ExchangeFailure::new(error, recovery, FailureStep::WaitForStartJobs));
        Ok(ExchangeAction::WaitForUpdates)
    }

    /// Record the provider cleanup result before draining events or closing the exchange.
    pub(super) fn provider_stopped(
        &mut self,
        active: &mut ActiveExchange,
        input_request: &mut InputRequest,
        cleanup: Result<(), ProviderError>,
    ) -> Result<ExchangeAction> {
        let stream = input_request.stream.as_deref_mut().context("missing provider stream")?;
        let failure = stream
            .failure
            .as_mut()
            .context("cleanup completed without a recorded failure")?;
        crate::error::ensure!(
            failure.step == FailureStep::WaitingForCleanup,
            "cleanup completed after failure cleanup had finished"
        );
        if cleanup.is_ok() && matches!(failure.recovery, Recovery::Keep | Recovery::Interrupt) {
            failure.acknowledgment = FailureAcknowledgment::Required;
        }
        failure.cleanup = cleanup.err();
        failure.step = FailureStep::CloseExchange;
        if let Err(error) = stream.drain_events() {
            stream
                .failure
                .as_mut()
                .expect("failure remains installed while draining events")
                .secondary
                .push(error.context("request event drain failed"));
        }
        self.finish_failed_call(active, input_request)
    }

    /// Report the failure after draining pending events.
    pub(super) fn finish_failed_call(
        &mut self,
        active: &mut ActiveExchange,
        input_request: &mut InputRequest,
    ) -> Result<ExchangeAction> {
        let start = &mut input_request.start;
        let stream = input_request.stream.as_deref_mut().context("missing provider stream")?;
        let Some(failure) = &stream.failure else {
            return Ok(ExchangeAction::Wait);
        };
        if failure.step == FailureStep::WaitingForCleanup {
            return Ok(ExchangeAction::Wait);
        }
        if stream.pending_events.is_empty()
            && let Err(error) = stream.drain_events()
        {
            stream
                .failure
                .as_mut()
                .expect("request failure was checked before reading more events")
                .secondary
                .push(error.context("request event drain failed"));
        }
        if !stream.pending_events.is_empty()
            || stream.sending_events
        {
            return Ok(ExchangeAction::Wait);
        }
        start.events.extend(
            self.retire_agents(&active.record().id)?,
        );
        if let Some(action) = self.resolve_cancelled_input(active, stream, start)? {
            return Ok(action);
        }
        let failure = stream.failure.as_mut().expect("failure checked above");
        if stream.checkpoint.is_some() {
            return Ok(ExchangeAction::Wait);
        }
        if failure.step == FailureStep::SavingCheckpoint {
            return Ok(ExchangeAction::Wait);
        }
        let interaction = &mut *active;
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
                    return Ok(ExchangeAction::Run(ExchangeJob::FailureCheckpoint(Box::new(job))));
                }
                Ok(None) => {}
                Err(error) => {
                    interaction.append_checkpoint_diagnostic(crate::error::display_error_chain(&error));
                    failure.secondary.push(error.context("finalize failed exchange"));
                }
            }
        }
        failure.step = FailureStep::Report;
        if start.submission.is_none()
            && let Some(finalization) = stream.finalization.take()
        {
            start.submission = finalization.submission;
            start.events.extend(finalization.events);
        }
        failure.opening_events.append(&mut start.events);
        if !matches!(
            failure.original.kind(),
            crate::error::HarnessError::TurnWithdrawnError(_)
        ) {
            let patch = (|| {
                let mut exchange = self.timeline_exchange(&active.record().id)?
                    .filter(|exchange| exchange.is_finished() && !active.record().is_finished())
                    .unwrap_or_else(|| Arc::clone(active.shared_mut()));
                self.update_shared_exchange(&mut exchange)
            })();
            match patch {
                Ok(timeline) => failure
                    .updates
                    .push(SessionUpdate::DocumentChanged(timeline)),
                Err(error) => tracing::warn!(%error, "could not present failed exchange"),
            }
        }
        start.failure = stream.failure.take();
        self.report_failure(start)
    }

    /// Wait for the stop result before deciding whether the prompt can be restored.
    fn resolve_cancelled_input(
        &mut self,
        active: &mut ActiveExchange,
        stream: &mut ProviderStream,
        start: &InputStart,
    ) -> Result<Option<ExchangeAction>> {
        // Restoration deletes the exchange as if the provider never saw its prompt. A collection
        // that failed proves nothing about what the provider consumed, so the exchange stays.
        let restores_prompt = stream.should_restore_prompt(active)
            && start.stop_status() != Some(start::StopStatus::Failed);
        let native_retraction = if !restores_prompt {
            None
        } else if let Some(withdrawn) = &stream.withdrawn_input
            && let Some(submission) = &stream.prompt.request.submission
            && withdrawn.submission_id() == submission.receipt_id()
            && withdrawn.attempt_id() == &submission.record()?.attempt_id
        {
            Some(FailureBaselinePolicy::Withdrawn {
                submission: submission.clone(),
                attempt: withdrawn.attempt_id().clone(),
            })
        } else if self.capability.native_turn_rollback {
            Self::output_free_retraction(stream)?
        } else {
            None
        };
        let failure = stream.failure.as_mut().expect("failure checked before cancellation");
        match failure.baseline_cleanup {
            FailureBaselinePhase::Complete => return Ok(None),
            FailureBaselinePhase::Pending => return Ok(Some(ExchangeAction::Wait)),
            FailureBaselinePhase::Unexamined | FailureBaselinePhase::Failed => {}
        }
        if restores_prompt && start.stop_status() == Some(start::StopStatus::Pending) {
            return Ok(Some(ExchangeAction::Wait));
        }
        let cancelled = failure.outcome() == ExchangeOutcome::Cancelled;
        let can_restore = cancelled && failure.cleanup.is_none() && restores_prompt;
        let never_consumed = if can_restore
            && let Some(submission) = &stream.prompt.request.submission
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
        let tools_blocked = active.tools_blocked();
        let baseline_blocked = tools_blocked && (stream.checkpoint.is_some() || cancelled);
        let baseline_committed = !tools_blocked && stream.checkpoint.is_none();
        let settles_now = never_consumed.is_some() || baseline_blocked;
        if !(settles_now || (rollback.is_some() && baseline_committed)) {
            return Ok(None);
        }
        active.close_tool_gate();
        let baseline = AbortedBaseline::new(stream.checkpoint.take(), self.provider_threads());
        let policy = match (never_consumed, rollback) {
            (Some((submission, attempt)), _) => FailureBaselinePolicy::NeverConsumed {
                submission,
                attempt,
            },
            (None, Some(policy)) => policy,
            (None, None) => FailureBaselinePolicy::Retain,
        };
        failure.baseline_cleanup = FailureBaselinePhase::Pending;
        let interaction = &mut *active;
        if settles_now {
            // Join the checkpoint worker even if saving the failed turn also fails.
            if let Err(error) = self.close_before_tools_started(interaction, failure) {
                failure.secondary.push(error.context("settle failed pre-baseline exchange"));
            }
            failure.step = FailureStep::Report;
        }
        Ok(Some(ExchangeAction::Run(ExchangeJob::FailureBaseline(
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
        failure: &ExchangeFailure,
    ) -> Result<()> {
        let outcome = failure.outcome();
        self.cancel_exchange_questions(&interaction.record().id)?;
        let exchange = interaction.record_mut();
        exchange.set_awaiting_input(false);
        exchange.finalization_error = match &failure.cleanup {
            Some(cleanup) => Some(format!(
                "{:#}; native cleanup failed: {cleanup}", failure.original
            )),
            None => (outcome == ExchangeOutcome::Failed).then(|| format!("{:#}", failure.original)),
        };
        self.finish_failed_exchange(exchange, outcome)
    }

    /// Apply collection or cancellation proof only to the failed exchange that owns the baseline.
    pub(super) fn complete_failure_baseline(
        &mut self,
        active: &mut ActiveExchange,
        input_request: &mut InputRequest,
        result: FailureBaselineResult,
    ) -> Result<ExchangeAction> {
        let stream = input_request.stream.as_deref_mut().context("missing provider stream")?;
        let failure = stream
            .failure
            .as_mut()
            .context("baseline collection failure owner is missing")?;
        crate::error::ensure!(
            matches!(failure.baseline_cleanup, FailureBaselinePhase::Pending)
                && active.record().id == result.exchange_id,
            "baseline collection result crosses request ownership"
        );
        failure.baseline_cleanup = FailureBaselinePhase::Complete;
        match result.outcome {
            Ok(BaselineStatus::Retracted) => {
                self.store.stop_and_hide_exchange(active.record_mut(), self.clock.now_ms(), &[])?;
                self.clear_name_for_removed_prompt(active.record())?;
                self.removed_exchange_id = Some(result.exchange_id.as_str().into());
                failure.original = TurnWithdrawnError {
                    prompt: active.record().prompt.clone(),
                }
                .into();
                failure.updates.push(SessionUpdate::DocumentChanged(
                    self.hide_exchange(active.record())?,
                ));
            }
            Ok(BaselineStatus::Retained) => {}
            Err(error) => failure
                .secondary
                .push(error.context("collect failed baseline or roll back cancelled native turn")),
        }
        self.finish_failed_call(active, input_request)
    }

    /// Commit the final failure checkpoint or retry if its revision became stale.
    pub(super) fn save_failure_checkpoint(
        &mut self,
        active: &mut ActiveExchange,
        input_request: &mut InputRequest,
        result: Result<checkpoint_settlement::FinalCheckpointResult>,
    ) -> Result<ExchangeAction> {
        let stream = input_request.stream.as_deref_mut().context("missing provider stream")?;
        let failure = stream
            .failure
            .as_mut()
            .context("failure checkpoint state missing")?;
        crate::error::ensure!(
            failure.step == FailureStep::SavingCheckpoint,
            "unexpected failure checkpoint result"
        );
        failure.step = FailureStep::CloseExchange;
        let exchange = &mut *active;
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
        failure.step = FailureStep::Report;
        self.finish_failed_call(active, input_request)
    }

    /// Join the baseline worker without admitting any successor during cleanup.
    pub(super) fn save_failure_baseline(
        &mut self,
        active: &mut ActiveExchange,
        stream: &mut ProviderStream,
        result: Result<crate::session::checkpoints::CheckpointRecord>,
    ) -> Result<ExchangeAction> {
        let failure = stream
            .failure
            .as_mut()
            .context("failure is missing while handling an initial checkpoint")?;
        stream.checkpoint.take();
        if let Err(error) = self.save_active_checkpoint(active, result) {
            failure
                .secondary
                .push(error.context("initial checkpoint failed during cleanup"));
        }
        Ok(ExchangeAction::Wait)
    }

    /// Publish the error before releasing the input.
    fn report_failure(
        &mut self,
        start: &mut InputStart,
    ) -> Result<ExchangeAction> {
        if start.reset_check_setup {
            self.check_setup = false;
            start.reset_check_setup = false;
        }
        let failure = start
            .failure
            .as_mut()
            .context("failure state missing")?;
        if !failure.opening_events.is_empty() {
            return Ok(ExchangeAction::Run(
                ExchangeJob::SendOpeningError(std::mem::take(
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
            return Ok(ExchangeAction::WaitForUpdates);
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
        Ok(self.send_failure_updates(failure))
    }

    /// Send the failure details before releasing the exchange.
    fn send_failure_updates(&mut self, failure: &mut ExchangeFailure) -> ExchangeAction {
        match self.pending_updates(std::mem::take(&mut failure.updates)) {
            Ok(pending_updates) => {
                ExchangeAction::RunCleanup(ExchangeJob::SendFailure(pending_updates))
            }
            Err(error) => {
                failure
                    .secondary
                    .push(error.context("collect editor updates after failure"));
                ExchangeAction::WaitForUpdates
            }
        }
    }

    /// Report the error after sending the opening events.
    pub(super) fn start_failure_events_sent(
        &mut self,
        input_request: &mut InputRequest,
        result: Result<()>,
    ) -> Result<ExchangeAction> {
        let start = &mut input_request.start;
        if let Err(error) = result {
            start
                .failure
                .as_mut()
                .context("failure state missing")?
                .secondary
                .push(error.context("publish opening events"));
        }
        self.report_failure(start)
    }

    /// Restore the prompt after the last worker that could change it has stopped.
    fn restore_retracted_submission(
        &mut self,
        start: &mut InputStart,
    ) -> Result<ExchangeAction> {
        let failure = start
            .failure
            .as_mut()
            .context("failure state missing")?;
        if let Some(snapshot) = start.submission.take() {
            if let Err(error) = self.restore_prompt(snapshot) {
                failure
                    .secondary
                    .push(error.context("restore the unsent prompt"));
            }
        } else {
            failure
                .secondary
                .push("retracted prompt snapshot is missing".into());
        }
        failure.step = FailureStep::Report;
        self.event_sink = start.sink.clone();
        Ok(self.send_failure_updates(failure))
    }

    /// Wait for the session to finish publishing the failure before responding.
    pub(super) fn failure_sent(
        &mut self,
        input_request: &mut InputRequest,
        result: Result<()>,
    ) -> Result<ExchangeAction> {
        let start = &mut input_request.start;
        let failure = start
            .failure
            .as_mut()
            .context("failure state missing")?;
        if let Err(error) = result {
            failure.secondary.push(error.context("send editor updates after failure"));
        }
        Ok(ExchangeAction::WaitForUpdates)
    }

    /// Release the owner only after cleanup, presentation and service job collection.
    pub(super) fn finish_failure(
        &mut self,
        input_request: &mut InputRequest,
    ) -> Result<ExchangeAction> {
        let start = &mut input_request.start;
        match start.failure.as_ref().map(|failure| failure.step) {
            Some(FailureStep::WaitForStartJobs) => return self.close_staged_turn(start),
            Some(FailureStep::RestorePrompt) => return self.restore_retracted_submission(start),
            _ => {}
        }
        if let Some(action) = self.acknowledge_failed_turn(input_request)? {
            return Ok(action);
        }
        let start = &mut input_request.start;
        let failed_task = match &input_request.stream {
            Some(stream) => stream.task.as_ref().map(|task| task.permit.clone()),
            None => match &start.kind {
                crate::session::input::InputKind::TaskEntry { revision, .. }
                | crate::session::input::InputKind::TaskFollowUp { revision, .. } => self
                    .tasks
                    .current()?
                    .filter(|task| &task.revision == revision)
                    .map(|task| task.permit()),
                _ => None,
            },
        };
        if !start.pausing() && let Some(permit) = failed_task {
            let _ = self.tasks.record_exchange_failure(
                &mut self.store,
                &permit,
                self.clock.now_ms(),
            )?;
        }
        let collected = match &mut input_request.stream {
            Some(stream) => {
                // Release unsent steering so the queue can reclaim it before reconfiguration.
                stream.steering.discard_unsent();
                stream.finish_cancelled_tools()
            }
            None => Ok(()),
        };
        let mut failure = start.failure.take().context("failure state missing")?;
        if let Err(error) = collected {
            if failure.recovery != Recovery::Block(BlockReason::Storage) {
                failure.recovery = Recovery::Block(BlockReason::Host);
            }
            failure
                .secondary
                .push(error.context("finish tool changes for a failed input"));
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
                    if start.pausing() {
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
                let result = ExchangeResult {
                    response: Err(response),
                    event: std::mem::take(&mut start.events),
                };
                return Ok(ExchangeAction::Finish(Box::new(result)));
            }
        }
        let recovery = failure
            .recovery
            .settled(failure.cleanup.as_ref(), &failure.secondary);
        let error = if failure.cleanup.is_some() || !failure.secondary.is_empty() {
            let original_message = format!("{:#}", failure.original);
            failure.original.context(crate::HarnessError::TurnExecutionError {
                original_message,
                cleanup: failure.cleanup.map(Box::new),
                secondary: failure.secondary,
            })
        } else {
            failure.original
        };
        Ok(ExchangeAction::FinishFailure(error, recovery))
    }
}

impl ActiveExchange {
    fn append_checkpoint_diagnostic(&mut self, diagnostic: String) {
        match &mut self.record_mut().finalization_error {
            Some(original) => {
                original.push('\n');
                original.push_str(&diagnostic);
            }
            None => self.record_mut().finalization_error = Some(diagnostic),
        }
    }
}
