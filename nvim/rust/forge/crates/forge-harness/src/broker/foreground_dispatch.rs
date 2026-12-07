use super::*;

/// Describe how far a turn's provider send has progressed, for owners that must not stop it mid-send.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum DispatchStage {
    /// The journal still records the input as `Prepared`, so stopping the turn prevents the send.
    Unsent,
    /// The submission is running and the provider has not yet reported the turn's native start.
    /// Stopping the turn now interrupts a send whose delivery is then unknown, or one the provider
    /// still runs after the stop.
    InFlight,
    /// The send ended without confirmation, so the turn fails and its provider generation with it.
    Lost,
    /// The provider started the turn its send dispatched, or the turn has no send left.
    Settled,
}

/// Own a foreground request across admission, native execution and host settlement.
pub(crate) enum TurnTransaction {
    Admitting(Box<ForegroundAdmission>),
    Running {
        transaction: Box<ForegroundTransaction>,
        admission: Box<ForegroundAdmission>,
    },
    Finalizing {
        transaction: Box<ForegroundTransaction>,
        admission: Box<ForegroundAdmission>,
    },
    Done(DispatchResult),
    /// An internal, synchronous ownership transfer between dispatch phases.
    Transitioning,
}

/// Retain the original request and rollback authority while admission is staged.
pub(crate) struct ForegroundAdmission {
    pub(crate) request: Request,
    pub(crate) sink: Option<publication::SessionUpdateSink>,
    pub(crate) submission: Option<PromptSubmission>,
    /// Retain this admission's native receipt instead of borrowing the broker's next-input slot.
    pub(super) input_submission: Option<Arc<crate::provider::submission::Submission>>,
    pub(crate) text: String,
    attachments: Vec<crate::attachment::InputAttachment>,
    pub(crate) purpose: crate::input::InputPurpose,
    check_owner: Option<crate::provider::ExchangeId>,
    /// Typed Harness input of a queued Harness message; `text` is then only its label.
    turn: Option<forge_provider_api::forge::TurnInput>,
    pub(crate) command: Option<crate::task::command::SessionCommand>,
    pub(crate) command_result: Option<Result<(Value, Vec<SessionEvent>)>>,
    pub(crate) command_response: Option<DispatchResult>,
    pub(crate) command_delivery: Option<PendingProviderDelivery>,
    pub(crate) admission_published: bool,
    task_preparation: Option<(crate::task::TaskPermit, crate::task::ExecutionEntry)>,
    task_model_selection: Option<crate::settings::ValidatedModelSelection>,
    task_configuration: Option<TaskInvocationConfiguration>,
    task_compaction: Option<TaskCompaction>,
    task_compaction_job: Option<TaskCompactionJob>,
    task_compacted: bool,
    task_compaction_failure: Option<anyhow::Error>,
    pub(crate) workspace_prepared: bool,
    pub(crate) automatic_check_owner: Option<String>,
    pub(crate) completion_checks: Option<crate::checks::owner::AutomaticCheckRequest>,
    pub(crate) prior_finalization: Option<prior_finalization::PriorFinalization>,
    prior_checked: bool,
    pub(crate) question_catalog: Option<Vec<crate::provider::ProviderModel>>,
    pub(crate) question_discussion: Option<QuestionDiscussion>,
    pub(crate) clarification: Option<ClarificationContext>,
    pub(crate) planning: Option<PlanningContext>,
    pub(crate) reset_check_setup: bool,
    pub(crate) events: Vec<SessionEvent>,
    pub(crate) failure: Option<foreground_failure::ForegroundFailure>,
    pub(crate) staged_interaction: Option<StagedInteraction>,
    local_interaction: Option<(PromptMode, Option<ExchangeAdmission>, ProviderInput)>,
    pub(crate) provider_prepared: bool,
    pub(crate) engine: Option<Arc<crate::provider::session_execution::SessionExecution>>,
    phase: AdmissionPhase,
    collection: Option<AdmissionCollection>,
}

#[derive(Clone, Copy)]
enum AdmissionCollection {
    Collecting(ForegroundCollection),
    Collected(ForegroundCollection),
    /// The owner's collection ended without proving the provider idle.
    Failed(ForegroundCollection),
}

#[derive(Clone, Copy, Eq, PartialEq, serde::Serialize)]
#[serde(rename_all = "snake_case")]
enum AdmissionPhase {
    Begin,
    Waiting,
    Catalog,
    TaskCatalog,
    PermissionPublishing,
    AdmissionForwarding,
    CompactStart,
    CompactRunning,
    CompactFinish,
    Workspace,
    Prior,
    ProviderPrepare,
    Publishing,
    Prepared,
}

/// Owner-local metadata for diagnosing admission, native, and settlement waits.
#[derive(Default, Eq, PartialEq, serde::Serialize)]
pub(crate) struct TurnWaitDetails {
    exchange_id: Option<String>,
    turn_id: Option<forge_provider_api::TurnId>,
    admission_phase: Option<AdmissionPhase>,
    finalization_phase: Option<foreground_finalization::FinalizationPhase>,
    native_open: bool,
    native_completion_observed: bool,
    native_result_parked: bool,
    collection_requested: bool,
    pending_observations: usize,
    observation_publication_in_flight: bool,
}

impl TurnTransaction {
    /// Observe acceptance of the exact input prepared for a replacement foreground.
    pub(crate) fn prepared_acceptance(&self) -> Option<tokio::sync::watch::Receiver<bool>> {
        let Self::Admitting(admission) = self else {
            return None;
        };
        admission
            .staged_interaction
            .as_ref()
            .map(|staged| staged.submission.acceptance())
    }

    /// Capture the current wait using only state owned by the exchange driver.
    pub(crate) fn wait_details(&self) -> TurnWaitDetails {
        match self {
            Self::Admitting(admission) => {
                let staged = admission.staged_interaction.as_ref();
                TurnWaitDetails {
                    exchange_id: staged.map(|staged| staged.exchange.id.clone()),
                    turn_id: staged
                        .and_then(|staged| staged.reservation.as_ref())
                        .map(|reservation| reservation.scope.turn_id.clone()),
                    admission_phase: Some(admission.phase),
                    collection_requested: admission.collection.is_some(),
                    ..TurnWaitDetails::default()
                }
            }
            Self::Running { transaction, .. } | Self::Finalizing { transaction, .. } => {
                let latest_turn = transaction.state.interaction.turn.last();
                TurnWaitDetails {
                    exchange_id: Some(transaction.state.interaction.id.clone()),
                    turn_id: Some(latest_turn.map_or_else(
                        || transaction.state.scope.turn_id.clone(),
                        |turn| turn.provider().scope.turn_id.clone(),
                    )),
                    finalization_phase: transaction.finalization.as_ref().map(|work| work.phase()),
                    native_open: transaction.native_open,
                    native_completion_observed: latest_turn
                        .is_some_and(|turn| turn.completed().is_some()),
                    native_result_parked: transaction.native_ready_parked
                        || transaction.native_ready_awaits_children,
                    collection_requested: transaction.collection.is_some(),
                    pending_observations: transaction.pending_session_observations.len(),
                    observation_publication_in_flight: transaction
                        .observation_publication_in_flight,
                    ..TurnWaitDetails::default()
                }
            }
            Self::Done(_) | Self::Transitioning => TurnWaitDetails::default(),
        }
    }

    /// Get whether the owner has revoked admission for this foreground's invocation work.
    pub(crate) fn collection_requested(&self) -> bool {
        match self {
            Self::Admitting(admission) => admission.collection.is_some(),
            Self::Running { transaction, .. } | Self::Finalizing { transaction, .. } => {
                transaction.collection.is_some()
            }
            Self::Done(_) | Self::Transitioning => false,
        }
    }

    /// Capture the latest admitted invocation in this foreground's explicit execution chain.
    pub(crate) fn invocation_scope(
        &self,
    ) -> Result<Option<crate::provider::InvocationScope>, ProviderError> {
        let transaction = match self {
            Self::Running { transaction, .. } | Self::Finalizing { transaction, .. } => transaction,
            Self::Admitting(admission) => {
                return Ok(admission
                    .staged_interaction
                    .as_ref()
                    .and_then(|staged| staged.reservation.as_ref())
                    .map(|reservation| reservation.scope.clone()));
            }
            Self::Done(_) | Self::Transitioning => return Ok(None),
        };
        let scope = transaction
            .engine
            .active_invocation_scope()?
            .unwrap_or_else(|| transaction.state.scope.clone());
        if scope.owner() != transaction.state.scope.owner()
            || scope.exchange_id != transaction.state.scope.exchange_id
        {
            return Err(ProviderError::Failure(
                forge_provider_api::ProviderFailure::new(
                    forge_provider_api::ProviderOperation::TurnInterrupt,
                    forge_provider_api::ProviderFailureKind::WrongInvocation,
                ),
            ));
        }
        Ok(Some(scope))
    }

    /// Static diagnostic label; never includes command or provider payloads.
    pub(crate) fn diagnostic_name(&self) -> &'static str {
        match self {
            Self::Admitting(..) => "Admitting",
            Self::Running { .. } => "Running",
            Self::Finalizing { .. } => "Finalizing",
            Self::Done(..) => "Done",
            Self::Transitioning => "Transitioning",
        }
    }

    /// Admit steering only while this foreground can still consume native input.
    pub(crate) fn accepts_steering(&self) -> bool {
        matches!(self, Self::Running { transaction, .. } if transaction.accepts_steering())
    }

    /// Authorize native work only while the owner admits effects for this exact foreground.
    pub(crate) fn authorize_submission(&mut self) {
        match self {
            Self::Running { transaction, .. } | Self::Finalizing { transaction, .. } => {
                if transaction.collection.is_none() && !transaction.failure_cleanup_active {
                    transaction.native.authorize_submission();
                }
            }
            Self::Admitting(_) | Self::Done(_) | Self::Transitioning => {}
        }
    }

    /// Capture the publication owner for one short broker state step.
    pub(crate) fn publication_sink(&self) -> Result<publication::SessionUpdateSink> {
        match self {
            Self::Admitting(admission)
            | Self::Running { admission, .. }
            | Self::Finalizing { admission, .. } => admission
                .sink
                .clone()
                .context("foreground publication sink is detached"),
            Self::Done(_) | Self::Transitioning => {
                anyhow::bail!("foreground publication owner is unavailable")
            }
        }
    }

    /// Determine whether the foreground permits native draft withdrawal before collection starts.
    pub(crate) fn output_free(&self) -> bool {
        match self {
            Self::Running { transaction, .. } | Self::Finalizing { transaction, .. } => transaction
                .state
                .runtime
                .as_ref()
                .is_some_and(|runtime| runtime.retraction_eligibility.is_output_free()),
            Self::Admitting(_) | Self::Done(_) | Self::Transitioning => false,
        }
    }

    /// Retire the opening user prompt if the submission journal proves it never sent.
    pub(crate) fn stop_unsent_prompt(
        &self,
    ) -> Result<Option<(String, forge_provider_api::SubmissionId)>> {
        let submission = match self {
            Self::Admitting(admission) => admission
                .staged_interaction
                .as_ref()
                .map(|staged| &staged.submission)
                .or(admission.input_submission.as_ref()),
            Self::Running { transaction, .. } | Self::Finalizing { transaction, .. }
                if self.output_free() || self.dispatch_stage() == DispatchStage::Unsent =>
            {
                transaction.request.submission.as_ref()
            }
            Self::Running { .. }
            | Self::Finalizing { .. }
            | Self::Done(_)
            | Self::Transitioning => None,
        };
        let Some(submission) = submission else {
            return Ok(None);
        };
        let record = submission.record()?;
        if !record.is_user_input() || record.task_receipt.is_some() {
            return Ok(None);
        }
        let Some(input_id) = record.input_message_id else {
            return Ok(None);
        };
        let retirement = submission.retire_prepared_for_restoration(&record.attempt_id)?;
        Ok(
            (retirement == crate::provider::submission::SubmissionRetirement::Cancelled)
                .then(|| (input_id, submission.receipt_id().clone())),
        )
    }

    /// Name this turn's send, which a Stop that keeps the provider leaves for it to answer.
    ///
    /// The provider can acknowledge the send until the Stop's interrupt settles, so a copy the
    /// Stop queues for it stays unsettled until then.
    pub(crate) fn interrupted_send(&self) -> Option<forge_provider_api::SubmissionId> {
        let (Self::Running { transaction, .. } | Self::Finalizing { transaction, .. }) = self
        else {
            return None;
        };
        transaction
            .request
            .submission
            .as_ref()
            .map(|submission| submission.receipt_id().clone())
    }

    /// Name this turn's send once the provider acknowledged it.
    ///
    /// A Stop that met the send in flight queued a copy for resend. The owner reads this after
    /// the Stop's interrupt settled, and withdraws that copy when the provider took the prompt.
    pub(crate) fn acknowledged_send(&self) -> Result<Option<forge_provider_api::SubmissionId>> {
        let (Self::Running { transaction, .. } | Self::Finalizing { transaction, .. }) = self
        else {
            return Ok(None);
        };
        let Some(submission) = transaction.request.submission.as_ref() else {
            return Ok(None);
        };
        Ok(matches!(
            submission.record()?.delivery,
            crate::provider::submission::SubmissionState::Accepted { .. }
        )
        .then(|| submission.receipt_id().clone()))
    }

    /// Identify an opening draft whose exact send still lacks a provider acknowledgment.
    pub(crate) fn unconfirmed_opening_send(
        &self,
    ) -> Result<Option<forge_provider_api::SubmissionId>> {
        let (Self::Running { transaction, .. } | Self::Finalizing { transaction, .. }) = self
        else {
            return Ok(None);
        };
        let Some(submission) = &transaction.request.submission else {
            return Ok(None);
        };
        let Some(opening) = &transaction.state.interaction.input_message_id else {
            return Ok(None);
        };
        let record = submission.record()?;
        Ok((record.is_user_input()
            && record.input_message_id.as_ref() == Some(opening)
            && !matches!(
                record.delivery,
                crate::provider::submission::SubmissionState::Accepted { .. }
            ))
        .then(|| submission.receipt_id().clone()))
    }

    /// Name the opening user input whose acceptance a terminating Stop cannot rely on.
    ///
    /// An adapter confirms an input when it hands it to the provider, which can be a moment
    /// before the provider begins the turn. A Stop that ends the provider process in that
    /// moment loses the input although its receipt says `Accepted`: Copilot, stopped 80 ms
    /// after a queued prompt started, restarted without it. The input is unproven until the
    /// provider reports the turn's start or any output for it.
    pub(crate) fn stop_unproven_prompt(&self) -> Result<Option<String>> {
        let (Self::Running { transaction, .. } | Self::Finalizing { transaction, .. }) = self
        else {
            return Ok(None);
        };
        if !self.output_free() || self.dispatch_stage() != DispatchStage::InFlight {
            return Ok(None);
        }
        let Some(submission) = transaction.request.submission.as_ref() else {
            return Ok(None);
        };
        let record = submission.record()?;
        Ok(record
            .input_message_id
            .clone()
            .filter(|_| record.is_user_input() && record.task_receipt.is_none()))
    }

    /// Get how far this turn's provider send has progressed.
    pub(crate) fn dispatch_stage(&self) -> DispatchStage {
        match self {
            Self::Admitting(_) => DispatchStage::Unsent,
            Self::Running { transaction, .. } | Self::Finalizing { transaction, .. } => {
                match transaction.request.dispatch.observer().current() {
                    // Only the journal proves the adapter has not crossed the send boundary; a
                    // turn without a readable `Prepared` record may already be sending.
                    Ok(None) => match transaction
                        .request
                        .submission
                        .as_ref()
                        .map(|submission| submission.record())
                    {
                        Some(Ok(record))
                            if matches!(
                                record.delivery,
                                crate::provider::submission::SubmissionState::Prepared
                            ) =>
                        {
                            DispatchStage::Unsent
                        }
                        Some(Ok(_) | Err(_)) | None => DispatchStage::InFlight,
                    },
                    // The confirmation is the adapter's own report that it handed the input to
                    // the provider, which may still be taking it in: Copilot begins the turn a
                    // moment after it accepts the input, and an abort in that moment reaches it
                    // before the turn it then runs anyway. Only the native start the provider
                    // reports for this invocation, output of the turn, or the end of native
                    // work settles the send. Claude Code reports reasoning before the turn's
                    // start, so output counts.
                    Ok(Some(_))
                        if matches!(self, Self::Running { .. })
                            && self.output_free()
                            && !self.invocation_scope().ok().flatten().is_some_and(|scope| {
                                transaction
                                    .state
                                    .interaction
                                    .turn
                                    .iter()
                                    .any(|turn| turn.provider().scope == scope)
                            }) =>
                    {
                        DispatchStage::InFlight
                    }
                    Ok(Some(_)) => DispatchStage::Settled,
                    Err(_) => DispatchStage::Lost,
                }
            }
            Self::Done(_) | Self::Transitioning => DispatchStage::Settled,
        }
    }

    /// Determine whether Stop leaves this foreground with a possible native send but no checkpoint.
    pub(crate) fn stop_unrecorded_provider_work(&self) -> bool {
        if self.dispatch_stage() == DispatchStage::Unsent {
            return false;
        }
        let (Self::Running { transaction, .. } | Self::Finalizing { transaction, .. }) = self
        else {
            return true;
        };
        let Some(scope) = self.invocation_scope().ok().flatten() else {
            return true;
        };
        !transaction.state.interaction.turn.iter().any(|turn| {
            turn.provider().scope == scope
                && turn
                    .completed()
                    .is_some_and(|completed| completed.result().checkpoint_id().is_some())
        })
    }

    /// Get the scoped handoff observer once native request preparation has an invocation identity.
    /// Pending host admission and immediate local commands have no native handoff to observe.
    pub(crate) fn dispatch_observer(
        &self,
    ) -> Option<(
        crate::provider::InvocationScope,
        crate::provider::DispatchObserver,
    )> {
        match self {
            Self::Running { transaction, .. } | Self::Finalizing { transaction, .. } => Some((
                transaction.state.scope.clone(),
                transaction.request.dispatch.observer(),
            )),
            Self::Admitting(_) | Self::Done(_) | Self::Transitioning => None,
        }
    }

    /// Attach resolved files to this request before admission begins.
    pub(crate) fn set_attachments(
        &mut self,
        attachments: Vec<crate::attachment::InputAttachment>,
    ) -> Result<()> {
        let Self::Admitting(admission) = self else {
            anyhow::bail!("attachments arrived after admission");
        };
        anyhow::ensure!(
            matches!(admission.phase, AdmissionPhase::Begin),
            "attachments arrived after admission began"
        );
        admission.attachments = attachments;
        Ok(())
    }

    /// Poll the owned phase without retaining the broker lock.
    pub(crate) async fn next(&mut self) -> Result<ForegroundSignal> {
        match self {
            Self::Admitting(admission)
                if admission.failure.is_some() || admission.collection.is_some() =>
            {
                std::future::pending().await
            }
            Self::Admitting(admission) => match admission.phase {
                AdmissionPhase::Begin => {
                    admission.phase = AdmissionPhase::Waiting;
                    Ok(ForegroundSignal::AdmissionRequested)
                }
                AdmissionPhase::Prepared => {
                    admission.phase = AdmissionPhase::Waiting;
                    Ok(ForegroundSignal::AdmissionPrepared)
                }
                AdmissionPhase::Waiting
                | AdmissionPhase::Catalog
                | AdmissionPhase::TaskCatalog
                | AdmissionPhase::PermissionPublishing
                | AdmissionPhase::AdmissionForwarding
                | AdmissionPhase::CompactStart
                | AdmissionPhase::CompactRunning
                | AdmissionPhase::CompactFinish
                | AdmissionPhase::Workspace
                | AdmissionPhase::Prior
                | AdmissionPhase::ProviderPrepare
                | AdmissionPhase::Publishing => std::future::pending().await,
            },
            Self::Running { transaction, .. } => transaction.next().await,
            Self::Finalizing { transaction, .. } => {
                if transaction
                    .finalization
                    .as_ref()
                    .is_some_and(|finalization| finalization.goal_waiting_questions)
                {
                    transaction.question_enabled = true;
                }
                if !transaction.failure_cleanup_active
                    && !transaction.observation_publication_in_flight
                    && !transaction.pending_session_observations.is_empty()
                {
                    Ok(ForegroundSignal::SessionObservationsReady)
                } else if !transaction.failure_cleanup_active
                    && !transaction.observation_publication_in_flight
                    && transaction.pending_session_observations.is_empty()
                    && transaction
                        .finalization
                        .as_mut()
                        .is_some_and(|finalization| finalization.take_effect_request())
                {
                    Ok(ForegroundSignal::FinalizeEffectsRequested)
                } else if !transaction.failure_cleanup_active
                    && !transaction.observation_publication_in_flight
                    && transaction.pending_session_observations.is_empty()
                    && transaction
                        .finalization
                        .as_mut()
                        .is_some_and(|finalization| finalization.take_check_request())
                {
                    Ok(ForegroundSignal::FinalizeChecksRequested)
                } else if !transaction.failure_cleanup_active
                    && !transaction.observation_publication_in_flight
                    && transaction.pending_session_observations.is_empty()
                    && transaction
                        .finalization
                        .as_mut()
                        .is_some_and(|finalization| finalization.take_check_continuation_request())
                {
                    Ok(ForegroundSignal::FinalizeCheckContinuationRequested)
                } else {
                    transaction.next().await
                }
            }
            Self::Done(_) => anyhow::bail!("settled foreground dispatch cannot be polled"),
            Self::Transitioning => anyhow::bail!("foreground dispatch is transferring ownership"),
        }
    }
}

/// Own catalog I/O while the broker remains available to session observers.
pub(crate) struct QuestionModelCatalogJob {
    provider: Arc<Provider>,
    request: ProviderCatalogRequest,
}

/// Acquire the exact session execution owner without retaining broker state.
pub(crate) struct ProviderPrepareJob {
    cancellation: Arc<TurnCancellationSignal>,
    registry: Arc<crate::provider::session_execution::SessionExecutionRegistry>,
    owner: crate::provider::ThreadOwner,
}

/// Retain presentation context while a temporary question-model selection is active.
pub(crate) struct QuestionDiscussion {
    pub(crate) visible_text: String,
    previous_usage: Option<crate::session::ContextUsage>,
}

/// Preserve the task and document evidence used by planning postprocessing.
pub(crate) struct PlanningContext {
    pub(crate) plan_id: String,
    pub(crate) permit: crate::task::TaskPermit,
    pub(crate) before_version: u64,
    pub(crate) discussion: bool,
    /// True when the turn configures project checks before planning can start.
    pub(crate) configures_checks: bool,
}

/// Retain the clarification owner for post-turn continuation.
pub(crate) enum ClarificationContext {
    Interaction,
    Plan { plan_id: String },
}

/// Own the admitted exchange and its submission until provider setup is complete.
pub(crate) struct StagedInteraction {
    pub(crate) exchange: Exchange,
    pub(crate) new_runtime: bool,
    pub(crate) mode: PromptMode,
    pub(crate) input: ProviderInput,
    pub(crate) submission: Arc<crate::provider::submission::Submission>,
    pub(super) resumed_user_steer: bool,
    pub(super) reservation: Option<ForegroundReservation>,
    task_configuration: Option<TaskInvocationConfiguration>,
    pub(crate) events: Vec<SessionEvent>,
    pub(crate) effects: Vec<AppliedProviderEvent>,
}

/// Keep the executor model on its selected invocation instead of persisted session defaults.
///
/// Approval is not part of this override: the accepted review answer becomes the session's
/// approval mode, so every later task invocation and the winbar observe the same policy.
struct TaskInvocationConfiguration {
    model: Option<crate::settings::ValidatedModelSelection>,
}

impl TaskInvocationConfiguration {
    /// Apply frozen task choices to one request while preserving saved session defaults.
    fn apply(&self, session: &HarnessSession, request: &mut ProviderRequest) {
        if let Some(selection) = self.model.as_ref() {
            let mut selected = session.clone();
            selection.apply(&mut selected);
            request.model = selected.model;
            request.effort = selected.effort;
            request.context_window = selected.context_window;
            request.service_tier = selected.service_tier;
        }
    }
}

/// Retain owner-issued cancellation authority before any native execution future is polled.
pub(super) struct ForegroundReservation {
    pub(super) scope: crate::provider::InvocationScope,
    pub(super) engine: Arc<crate::provider::session_execution::SessionExecution>,
}

impl ForegroundAdmission {
    /// Retain the owner's collection start without starting independent native cleanup.
    pub(super) fn begin_owner_collection(
        &mut self,
        disposition: ForegroundCollection,
    ) -> Result<()> {
        self.record_owner_collection(AdmissionCollection::Collecting(disposition))
    }

    /// Record the owner's positive native collection evidence before settling this admission.
    pub(super) fn complete_owner_collection(
        &mut self,
        disposition: ForegroundCollection,
    ) -> Result<()> {
        self.record_owner_collection(AdmissionCollection::Collected(disposition))
    }

    fn record_owner_collection(&mut self, next: AdmissionCollection) -> Result<()> {
        let disposition = match &next {
            AdmissionCollection::Collecting(disposition)
            | AdmissionCollection::Collected(disposition)
            | AdmissionCollection::Failed(disposition) => disposition,
        };
        if let Some(
            AdmissionCollection::Collecting(prior)
            | AdmissionCollection::Collected(prior)
            | AdmissionCollection::Failed(prior),
        ) = &self.collection
        {
            anyhow::ensure!(prior == disposition, "admission collection owner changed");
        }
        self.collection = Some(next);
        Ok(())
    }

    /// Record that the owner's collection ended without proving the provider idle.
    ///
    /// Only a collection still in progress fails: positive evidence already recorded stands, and
    /// a turn the owner never collected has nothing to release.
    pub(super) fn fail_owner_collection(&mut self) {
        if let Some(AdmissionCollection::Collecting(disposition)) = self.collection {
            self.collection = Some(AdmissionCollection::Failed(disposition));
        }
    }

    /// Report whether the owner started collecting this admission, whatever the result.
    pub(super) fn owner_collection_requested(&self) -> bool {
        self.collection.is_some()
    }

    /// Report whether the owner's collection ended without proving the provider idle.
    ///
    /// Settlement must then treat the native turn's input as possibly consumed.
    pub(super) fn owner_collection_failed(&self) -> bool {
        matches!(self.collection, Some(AdmissionCollection::Failed(_)))
    }

    /// Report whether the owner still retains native collection work.
    pub(super) fn owner_collection_pending(&self) -> bool {
        matches!(self.collection, Some(AdmissionCollection::Collecting(_)))
    }

    /// Identify internal reconfiguration without presenting it as user cancellation.
    pub(super) fn owner_collection_restarts(&self) -> bool {
        matches!(
            self.collection,
            Some(
                AdmissionCollection::Collecting(ForegroundCollection::Restart)
                    | AdmissionCollection::Collected(ForegroundCollection::Restart)
                    | AdmissionCollection::Failed(ForegroundCollection::Restart)
            )
        )
    }

    /// Report positive collection evidence before skipping a duplicate native fence.
    pub(super) fn owner_collection_complete(&self) -> bool {
        matches!(self.collection, Some(AdmissionCollection::Collected(_)))
    }

    /// Transfer rollback authority exactly once into the host finalization envelope.
    pub(crate) fn take_submission(&mut self) -> Result<PromptSubmission> {
        self.submission
            .take()
            .context("prompt submission authority already transferred")
    }

    /// Decide whether question selection needs I/O.
    pub(crate) fn requires_question_catalog(&self, broker: &HarnessBroker) -> Result<bool> {
        if self.command.is_some() {
            return Ok(false);
        }
        if !matches!(
            self.purpose,
            crate::input::InputPurpose::Question { .. }
                | crate::input::InputPurpose::Clarification { .. }
        ) && !broker.questions.snapshot()?.required_pending()
        {
            return Ok(false);
        }
        let selection = crate::settings::SettingsStore::read_only(&broker.data_root)?
            .get(
                &broker.session.workspace,
                &broker.session.id,
                &broker.session.provider,
            )?
            .ask_model()?;
        Ok(selection.model.is_some())
    }
}

impl QuestionModelCatalogJob {
    pub(crate) async fn run(self) -> Result<Vec<crate::provider::ProviderModel>> {
        let context = self.provider.query_context(&self.request).await?;
        self.provider.model_list(context).await.map_err(Into::into)
    }
}

impl ProviderPrepareJob {
    pub(crate) async fn run(
        self,
    ) -> Result<Arc<crate::provider::session_execution::SessionExecution>> {
        tokio::select! {
            biased;
            () = self.cancellation.cancelled() => Err(TurnCancelled.into()),
            engine = self.registry.owner(self.owner) => Ok(engine?),
        }
    }
}

impl HarnessBroker {
    /// Capture an owner's validated queued input without leaving mutable next-input state behind.
    pub(crate) fn begin_queued_input_dispatch(
        &mut self,
        message: crate::input::InputMessage,
        submission: Arc<crate::provider::submission::Submission>,
        attachments: Vec<crate::attachment::InputAttachment>,
        sink: publication::SessionUpdateSink,
        check_owner: Option<crate::provider::ExchangeId>,
    ) -> Result<TurnTransaction> {
        let turn = message.turn().cloned();
        let previous_purpose = std::mem::replace(&mut self.input_purpose, message.purpose);
        let previous_submission = self.input_submission.take();
        let scoped = sink.clone();
        let result = self.with_publication_sink(&scoped, |broker| {
            broker.begin_foreground_dispatch_inner(
                Request {
                    id: 0,
                    method: "session.prompt.submit".into(),
                    params: json!({"text":message.text}),
                },
                sink,
                turn,
            )
        });
        self.input_purpose = previous_purpose;
        self.input_submission = previous_submission;
        let mut dispatch = result?;
        dispatch.set_attachments(attachments)?;
        let TurnTransaction::Admitting(admission) = &mut dispatch else {
            unreachable!("queued input begins at foreground admission")
        };
        admission.input_submission = Some(submission);
        admission.check_owner = check_owner;
        Ok(dispatch)
    }

    /// Preserve a local caller's explicit mode, input and exchange admission.
    pub(super) fn begin_local_interaction_dispatch(
        &mut self,
        text: String,
        mode: PromptMode,
        display: Option<ExchangeAdmission>,
        input: ProviderInput,
        sink: publication::SessionUpdateSink,
    ) -> Result<TurnTransaction> {
        let request = Request {
            id: 0,
            method: "session.prompt.submit".into(),
            params: json!({"text":text}),
        };
        let mut request = request;
        if let Some((document, token)) = &self.prompt_admission {
            request.params["_prompt_admission"] = json!({"document":document,"token":token});
        }
        let mut dispatch = self.begin_foreground_dispatch(request, sink)?;
        let TurnTransaction::Admitting(admission) = &mut dispatch else {
            unreachable!()
        };
        admission.command = None;
        admission.automatic_check_owner = display
            .as_ref()
            .and_then(|display| display.automatic_owner.clone());
        admission.local_interaction = Some((mode, display, input));
        if matches!(mode, PromptMode::Plan | PromptMode::PlanDiscussion) {
            let task = self
                .task_controller
                .current()?
                .context("planning requires an active task")?;
            admission.planning = self.planning_context(&task, mode)?;
        }
        admission.phase = AdmissionPhase::Prepared;
        Ok(dispatch)
    }

    /// Admit a review answer with its original display text and restricted prompt mode.
    pub(crate) fn begin_review_question_dispatch(
        &mut self,
        context: String,
        question: String,
        sink: publication::SessionUpdateSink,
    ) -> Result<TurnTransaction> {
        let request = Request {
            id: 0,
            method: "session.prompt.submit".into(),
            params: json!({"text":question}),
        };
        let mut dispatch = self.begin_foreground_dispatch(request, sink)?;
        let TurnTransaction::Admitting(admission) = &mut dispatch else {
            unreachable!()
        };
        // The question's stance applies to this one forked turn, so it is the kind's fixed
        // instruction rather than a tracked context section; the user's question stays unwrapped.
        admission.local_interaction = Some((
            PromptMode::PlanQuestion,
            Some(ExchangeAdmission::chat(question)),
            ProviderInput::kind(forge_provider_api::forge::TurnKind::PlanReviewQuestion {
                input: forge_provider_api::PromptInput::Text(admission.text.clone()),
                context,
            }),
        ));
        admission.phase = AdmissionPhase::Prepared;
        Ok(dispatch)
    }

    /// Stage an owner-authorized selected continuation without deciding whether it should resume.
    pub(crate) fn begin_selected_continuation_dispatch(
        &mut self,
        selected: &crate::provider::ExchangeId,
        text: String,
        steering: Option<&[crate::exchange::command::InputId]>,
        sink: publication::SessionUpdateSink,
    ) -> Result<Option<TurnTransaction>> {
        anyhow::ensure!(
            self.prompt_admission.is_none(),
            "another prompt admission is active"
        );
        let previous_purpose = std::mem::take(&mut self.input_purpose);
        let previous_submission = self.input_submission.take();
        let result = (|| {
            let request = Request {
                id: 0,
                method: "session.prompt.submit".into(),
                params: json!({"text":text.clone()}),
            };
            let mut dispatch = self.begin_foreground_dispatch(request, sink)?;
            let resume = self.prepare_selected_continuation(selected, text, steering)?;
            let TurnTransaction::Admitting(admission) = &mut dispatch else {
                unreachable!()
            };
            match resume {
                configuration::SelectedContinuation::NoWork => Ok(None),
                configuration::SelectedContinuation::Staged {
                    mut interaction,
                    clarification,
                    planning,
                } => {
                    let owner = crate::provider::ThreadOwner::root(&self.session.id);
                    let engine = self
                        .execution_registry()
                        .existing_owner(&owner)?
                        .context("selected continuation has no retained execution owner")?;
                    let scope = crate::provider::InvocationScope::new(
                        owner,
                        interaction.exchange.id.clone(),
                    );
                    engine.reserve_invocation(scope.clone(), interaction.submission.clone())?;
                    interaction.reservation = Some(ForegroundReservation { scope, engine });
                    admission.staged_interaction = Some(*interaction);
                    admission.clarification = clarification;
                    admission.planning = planning;
                    admission.phase = AdmissionPhase::Prepared;
                    Ok(Some(dispatch))
                }
            }
        })();
        self.input_purpose = previous_purpose;
        self.input_submission = previous_submission;
        result
    }

    /// Start the owned exchange runtime after previous finalization has drained.
    pub(crate) fn activate_staged_runtime(
        &mut self,
        admission: &mut ForegroundAdmission,
    ) -> Result<()> {
        anyhow::ensure!(
            self.store
                .exchange_in_state(&self.session.id, ExchangeState::Finalizing)?
                .is_none(),
            "previous exchange finalization is still pending"
        );
        if self
            .turn_cancellation
            .submission_flag()
            .load(Ordering::Acquire)
        {
            return Err(TurnCancelled.into());
        }
        let staged = admission
            .staged_interaction
            .as_mut()
            .context("interaction admission is missing")?;
        if staged.new_runtime {
            self.begin_exchange_runtime(&mut staged.exchange, self.clock.now_ms())?;
            staged.new_runtime = false;
        } else if self
            .exchange_runtime
            .as_ref()
            .is_none_or(|runtime| runtime.exchange_id != staged.exchange.id)
        {
            self.resume_exchange_runtime(&staged.exchange)?;
        }
        Ok(())
    }

    /// Schedule provider preparation only after prior exchange finalization and runtime setup.
    pub(crate) fn start_foreground_provider_prepare(
        &mut self,
        admission: &mut ForegroundAdmission,
    ) -> Result<ForegroundAction> {
        anyhow::ensure!(
            matches!(admission.phase, AdmissionPhase::Waiting),
            "provider preparation is not ready"
        );
        let staged = admission
            .staged_interaction
            .as_ref()
            .context("interaction admission is missing")?;
        anyhow::ensure!(
            self.store
                .exchange_in_state(&self.session.id, ExchangeState::Finalizing)?
                .is_none(),
            "previous exchange finalization is still pending"
        );
        let runtime = self
            .exchange_runtime
            .as_ref()
            .context("interaction runtime is missing")?;
        anyhow::ensure!(
            runtime.exchange_id == staged.exchange.id,
            "provider preparation crosses exchange ownership"
        );
        if let Some(permit) = &runtime.task_permit {
            permit.validate(self.task_controller.current()?.as_ref())?;
        }
        let job = self.prepare_provider_turn_job();
        admission.phase = AdmissionPhase::ProviderPrepare;
        Ok(ForegroundAction::Effect(ForegroundJob::ProviderPrepare(
            job,
        )))
    }

    /// Capture execution-owner acquisition after earlier exchange finalization is complete.
    pub(crate) fn prepare_provider_turn_job(&mut self) -> ProviderPrepareJob {
        let registry = self.execution_registry();
        ProviderPrepareJob {
            cancellation: self.turn_cancellation.capture(),
            registry,
            owner: crate::provider::ThreadOwner::root(&self.session.id),
        }
    }

    /// Allocate the native submission and apply the exchange's durable admission.
    pub(super) fn stage_foreground_interaction(
        &mut self,
        text: &str,
        mode: PromptMode,
        admission: Option<&ExchangeAdmission>,
        input: ProviderInput,
    ) -> Result<StagedInteraction> {
        self.stage_selected_foreground_interaction(text, mode, admission, input, None)
    }

    /// Preserve an owner-captured continuation target through durable turn admission.
    pub(super) fn stage_selected_foreground_interaction(
        &mut self,
        text: &str,
        mode: PromptMode,
        admission: Option<&ExchangeAdmission>,
        input: ProviderInput,
        selected: Option<&crate::provider::ExchangeId>,
    ) -> Result<StagedInteraction> {
        self.stage_foreground_with_decision(text, mode, admission, input, selected, None)
    }

    /// Stage the exact exchange continued by a retained answer or review decision.
    pub(super) fn stage_terminal_foreground_interaction(
        &mut self,
        text: &str,
        mode: PromptMode,
        exchange_id: &crate::provider::ExchangeId,
        input: ProviderInput,
        decision: crate::storage::TerminalExchangeDecision<'_>,
    ) -> Result<StagedInteraction> {
        self.stage_foreground_with_decision(
            text,
            mode,
            None,
            input,
            Some(exchange_id),
            Some(decision),
        )
    }

    fn stage_foreground_with_decision(
        &mut self,
        text: &str,
        mode: PromptMode,
        admission: Option<&ExchangeAdmission>,
        input: ProviderInput,
        selected: Option<&crate::provider::ExchangeId>,
        decision: Option<crate::storage::TerminalExchangeDecision<'_>>,
    ) -> Result<StagedInteraction> {
        let submission = match self.input_submission.take() {
            Some(submission) => submission,
            None => self.submission_store.prepare(
                &self.provider_request(input.clone(), mode)?,
                self.provider.descriptor().kind.clone(),
            )?,
        };
        let user_opening = match admission {
            Some(admission)
                if matches!(
                    admission.opening,
                    crate::exchange::ExchangeOpening::User { .. }
                ) =>
            {
                let content = crate::question::input_content(
                    input.turn(),
                    text,
                    &self.questions.snapshot()?,
                )?;
                Some(crate::exchange::ExchangeOpening::User { content })
            }
            Some(_) | None => None,
        };
        let (exchange, new_runtime, events, effects) = self.stage_admit_interaction(
            text,
            mode,
            admission,
            user_opening,
            selected,
            &input,
            &submission,
            decision,
        )?;
        Ok(StagedInteraction {
            exchange,
            new_runtime,
            mode,
            input,
            submission,
            resumed_user_steer: false,
            reservation: None,
            task_configuration: None,
            events,
            effects,
        })
    }

    /// Select question discussion against the current question and model settings.
    pub(crate) fn prepare_question_discussion(
        &mut self,
        admission: &ForegroundAdmission,
    ) -> Result<Option<QuestionDiscussion>> {
        let snapshot = self.questions.snapshot()?;
        if !matches!(
            admission.purpose,
            crate::input::InputPurpose::Question { .. }
                | crate::input::InputPurpose::Clarification { .. }
        ) && !snapshot.required_pending()
        {
            return Ok(None);
        }
        let selection = crate::settings::SettingsStore::read_only(&self.data_root)?
            .get(
                &self.session.workspace,
                &self.session.id,
                &self.session.provider,
            )?
            .ask_model()?;
        let catalog = match (&selection.model, &admission.question_catalog) {
            (Some(_), Some(catalog)) => catalog.as_slice(),
            (Some(_), None) => {
                anyhow::bail!("question model selection changed before catalog admission")
            }
            (None, _) => &[],
        };
        let selected = selection.resolve(&self.session, catalog)?;
        let visible_text = if let crate::input::InputPurpose::Question {
            question_id,
            message_kind,
            ..
        } = &admission.purpose
        {
            let question = snapshot
                .questions
                .iter()
                .find(|question| &question.id == question_id)
                .context("question discussion source is missing")?;
            let label = match message_kind {
                crate::question::QuestionMessageKind::Clarification => "Clarification",
                crate::question::QuestionMessageKind::Answer => "Answer",
                crate::question::QuestionMessageKind::Correction => "Correction",
                crate::question::QuestionMessageKind::Reply => "Reply",
            };
            format!("{label}: {}", question.content.header)
        } else {
            admission.text.clone()
        };
        let discussion = QuestionDiscussion {
            visible_text,
            previous_usage: self.session.context_usage.clone(),
        };
        self.question_model = Some(selected);
        self.question_discussion = true;
        Ok(Some(discussion))
    }

    /// Restore requested-model inheritance while leaving actual execution model unconfirmed.
    pub(crate) fn finish_question_discussion(
        &mut self,
        discussion: QuestionDiscussion,
    ) -> Result<()> {
        self.question_discussion = false;
        self.question_model = None;
        self.session.resolved_model = None;
        self.session.context_usage = discussion.previous_usage;
        self.save_session()
    }

    /// Apply one admission result under the broker lock and schedule owned I/O.
    pub(crate) fn step_foreground_admission(
        &mut self,
        admission: &mut ForegroundAdmission,
        signal: ForegroundSignal,
    ) -> Result<ForegroundAction> {
        match signal {
            ForegroundSignal::AdmissionRequested => {
                anyhow::ensure!(
                    matches!(admission.phase, AdmissionPhase::Waiting),
                    "unexpected admission request"
                );
                if admission.staged_interaction.is_some() {
                    admission.phase = AdmissionPhase::Prepared;
                    return Ok(ForegroundAction::Wait);
                }
                if let Some(command) = admission.command.take() {
                    admission.command_result = Some(self.commit_session_command(command));
                    admission.phase = AdmissionPhase::Prepared;
                    return Ok(ForegroundAction::Wait);
                }
                if matches!(&admission.purpose, crate::input::InputPurpose::User)
                    && admission.turn.is_none()
                    && admission.text.trim() == "/plan"
                {
                    admission.command_result = Some(self.observer.list_replanning_choices());
                    admission.phase = AdmissionPhase::Prepared;
                    return Ok(ForegroundAction::Wait);
                }
                if matches!(&admission.purpose, crate::input::InputPurpose::User)
                    && self
                        .current_plan_id()?
                        .as_deref()
                        .map(|id| self.store.load_plan(id))
                        .transpose()?
                        .flatten()
                        .is_some_and(|plan| plan.state == PlanState::ConfiguringChecks)
                    && self.find_active_interaction_elicitation()?.is_none()
                    && !self.questions.snapshot()?.required_pending()
                {
                    let snapshot = serde_json::to_value(self.snapshot()?)?;
                    let result = self.advance_configured_plan_now((snapshot, Vec::new()))?;
                    let still_configuring = self
                        .current_plan_id()?
                        .as_deref()
                        .map(|id| self.store.load_plan(id))
                        .transpose()?
                        .flatten()
                        .is_some_and(|plan| plan.state == PlanState::ConfiguringChecks);
                    if !still_configuring {
                        admission.command_result = Some(Ok(result));
                        admission.phase = AdmissionPhase::Prepared;
                        return Ok(ForegroundAction::Wait);
                    }
                }
                if admission.requires_question_catalog(self)? {
                    let job = self.prepare_question_model_catalog()?;
                    admission.phase = AdmissionPhase::Catalog;
                    return Ok(ForegroundAction::Effect(ForegroundJob::QuestionCatalog(
                        Box::new(job),
                    )));
                }
                admission.phase = AdmissionPhase::Prepared;
                Ok(ForegroundAction::Wait)
            }
            ForegroundSignal::QuestionCatalog(result)
                if matches!(admission.phase, AdmissionPhase::TaskCatalog) =>
            {
                let catalog = result?;
                let (permit, preparation) = admission
                    .task_preparation
                    .as_ref()
                    .context("task preparation is missing")?;
                permit.validate(self.task_controller.current()?.as_ref())?;
                admission.task_model_selection =
                    Some(crate::settings::ValidatedModelSelection::executor(
                        &preparation.executor,
                        self.session.service_tier,
                        &self.capability,
                        &catalog,
                    )?);
                admission.phase = AdmissionPhase::Prepared;
                Ok(ForegroundAction::Wait)
            }
            ForegroundSignal::QuestionCatalog(result) => {
                anyhow::ensure!(
                    matches!(admission.phase, AdmissionPhase::Catalog),
                    "unexpected question catalog"
                );
                let catalog = result?;
                if admission.requires_question_catalog(self)? {
                    admission.question_catalog = Some(catalog);
                }
                admission.phase = AdmissionPhase::Prepared;
                Ok(ForegroundAction::Wait)
            }
            ForegroundSignal::AdmissionEventsForwarded(result) => {
                anyhow::ensure!(
                    matches!(admission.phase, AdmissionPhase::AdmissionForwarding),
                    "unexpected admission event acknowledgment"
                );
                result?;
                admission.phase = AdmissionPhase::Prepared;
                Ok(ForegroundAction::Wait)
            }
            ForegroundSignal::PermissionPublished(result) => {
                anyhow::ensure!(
                    matches!(admission.phase, AdmissionPhase::PermissionPublishing),
                    "unexpected permission publication"
                );
                admission.events.extend(result?);
                admission.phase = AdmissionPhase::Prepared;
                Ok(ForegroundAction::Wait)
            }
            ForegroundSignal::PublicationDelivered(events)
                if matches!(
                    admission.phase,
                    AdmissionPhase::CompactStart | AdmissionPhase::CompactFinish
                ) =>
            {
                admission.events.extend(events);
                if admission.failure.is_some() {
                    return Ok(ForegroundAction::Wait);
                }
                if matches!(admission.phase, AdmissionPhase::CompactFinish) {
                    if let Some(error) = admission.task_compaction_failure.take() {
                        return Err(error);
                    }
                    admission.task_compacted = true;
                }
                admission.phase = AdmissionPhase::Prepared;
                Ok(ForegroundAction::Wait)
            }
            ForegroundSignal::PriorObservationReady(result) => {
                anyhow::ensure!(
                    matches!(admission.phase, AdmissionPhase::Prior),
                    "unexpected prior observation"
                );
                if let Err(error) = result {
                    return Err(self.abort_admission_prior(admission, error));
                }
                admission.phase = AdmissionPhase::Prepared;
                Ok(ForegroundAction::Wait)
            }
            ForegroundSignal::PriorInitialCompleted(result) => {
                anyhow::ensure!(
                    matches!(admission.phase, AdmissionPhase::Prior),
                    "unexpected prior checkpoint"
                );
                let applied = self.apply_prior_initial(
                    admission
                        .prior_finalization
                        .as_mut()
                        .context("prior finalization missing")?,
                    result,
                );
                if let Err(error) = applied {
                    return Err(self.abort_admission_prior(admission, error));
                }
                admission.phase = AdmissionPhase::Prepared;
                Ok(ForegroundAction::Wait)
            }
            ForegroundSignal::PriorFinalCompleted(result) => {
                anyhow::ensure!(
                    matches!(admission.phase, AdmissionPhase::Prior),
                    "unexpected prior final capture"
                );
                let outcome = self.apply_prior_final(
                    admission
                        .prior_finalization
                        .as_mut()
                        .context("prior finalization missing")?,
                    result,
                    &mut admission.events,
                );
                match outcome {
                    Ok(action) => self.schedule_prior_action(admission, action),
                    Err(error) => Err(self.abort_admission_prior(admission, error)),
                }
            }
            ForegroundSignal::AdmissionWorkspaceCompleted(result) => {
                anyhow::ensure!(
                    matches!(admission.phase, AdmissionPhase::Workspace),
                    "unexpected workspace preparation result"
                );
                self.complete_foreground_workspace(admission, *result)?;
                admission.phase = AdmissionPhase::Prepared;
                Ok(ForegroundAction::Wait)
            }
            ForegroundSignal::TaskCompacted(result) => {
                anyhow::ensure!(
                    matches!(admission.phase, AdmissionPhase::CompactRunning),
                    "unexpected task compaction result"
                );
                let state = admission
                    .task_compaction
                    .take()
                    .context("task compaction state is missing")?;
                let (delivery, failure) =
                    self.apply_task_compaction(state, *result, admission.failure.is_none())?;
                admission.task_compaction_failure = failure;
                admission.phase = AdmissionPhase::CompactFinish;
                Ok(ForegroundAction::Effect(ForegroundJob::Publication(
                    delivery,
                )))
            }
            ForegroundSignal::CommandEventsForwarded(result) => {
                anyhow::ensure!(
                    matches!(admission.phase, AdmissionPhase::Publishing),
                    "unexpected command event acknowledgment"
                );
                result?;
                let delivery = admission
                    .command_delivery
                    .take()
                    .context("command acceptance delivery is missing")?;
                Ok(ForegroundAction::Effect(ForegroundJob::CommandPublication(
                    delivery,
                )))
            }
            ForegroundSignal::CommandPublished(result) => {
                anyhow::ensure!(
                    matches!(admission.phase, AdmissionPhase::Publishing)
                        && admission.command_response.is_some(),
                    "unexpected command publication"
                );
                admission.events.extend(result?);
                admission.admission_published = true;
                admission.phase = AdmissionPhase::Prepared;
                Ok(ForegroundAction::Wait)
            }
            ForegroundSignal::PublicationDelivered(events) => {
                anyhow::ensure!(
                    matches!(admission.phase, AdmissionPhase::Publishing),
                    "unexpected admission publication"
                );
                admission.events.extend(events);
                admission.admission_published = true;
                admission.phase = AdmissionPhase::Prepared;
                Ok(ForegroundAction::Wait)
            }
            ForegroundSignal::ProviderPrepared(result) => {
                anyhow::ensure!(
                    matches!(admission.phase, AdmissionPhase::ProviderPrepare),
                    "unexpected provider preparation"
                );
                let engine = result?;
                if admission.failure.is_some() {
                    admission.engine = Some(engine);
                    return Ok(ForegroundAction::Wait);
                }
                let staged = admission
                    .staged_interaction
                    .as_ref()
                    .context("interaction admission is missing")?;
                let runtime = self
                    .exchange_runtime
                    .as_ref()
                    .context("interaction runtime is missing")?;
                anyhow::ensure!(
                    runtime.exchange_id == staged.exchange.id,
                    "provider preparation owner changed"
                );
                if let Some(permit) = &runtime.task_permit {
                    permit.validate(self.task_controller.current()?.as_ref())?;
                }
                admission.provider_prepared = true;
                admission.engine = Some(engine);
                admission.phase = AdmissionPhase::Prepared;
                Ok(ForegroundAction::Wait)
            }
            signal => anyhow::bail!(
                "unexpected {} signal during foreground admission",
                signal.diagnostic_name()
            ),
        }
    }

    /// Capture the catalog request required by question-model selection.
    pub(crate) fn prepare_question_model_catalog(&self) -> Result<QuestionModelCatalogJob> {
        Ok(QuestionModelCatalogJob {
            provider: self.provider.clone(),
            request: self.provider_catalog_request()?,
        })
    }

    /// Match legacy command routing, which does not resolve unused file attachments.
    pub(crate) fn foreground_requires_attachments(&self, request: &Request) -> Result<bool> {
        if !matches!(self.input_purpose, crate::input::InputPurpose::User) {
            return Ok(true);
        }
        let text = required_text(&request.params, "text")?;
        let operation = request
            .params
            .get("operation_id")
            .and_then(Value::as_str)
            .or(self.active_operation_id.as_deref());
        Ok(crate::task::command::SessionCommand::parse_text(&text, operation)?.is_none())
    }

    /// Capture prompt admission without retaining a broker borrow across external work.
    pub(crate) fn begin_foreground_dispatch(
        &mut self,
        request: Request,
        sink: publication::SessionUpdateSink,
    ) -> Result<TurnTransaction> {
        let scoped = sink.clone();
        self.with_publication_sink(&scoped, |broker| {
            broker.begin_foreground_dispatch_inner(request, sink, None)
        })
    }

    fn begin_foreground_dispatch_inner(
        &mut self,
        request: Request,
        sink: publication::SessionUpdateSink,
        turn: Option<forge_provider_api::forge::TurnInput>,
    ) -> Result<TurnTransaction> {
        anyhow::ensure!(
            RuntimeMethod::decode(&request.method)? == RuntimeMethod::SessionPromptSubmit,
            "foreground dispatch requires a prompt submission"
        );
        self.require_restore_recovered()?;
        let text = required_text(&request.params, "text")?;
        let command =
            if turn.is_none() && matches!(self.input_purpose, crate::input::InputPurpose::User) {
                let operation_id = request
                    .params
                    .get("operation_id")
                    .and_then(Value::as_str)
                    .or(self.active_operation_id.as_deref());
                crate::task::command::SessionCommand::parse_text(&text, operation_id)?
            } else {
                None
            };
        let submission = self.begin_prompt_submission(&request.params)?;
        let purpose = std::mem::take(&mut self.input_purpose);
        Ok(TurnTransaction::Admitting(Box::new(ForegroundAdmission {
            request,
            sink: Some(sink),
            submission: Some(submission),
            input_submission: self.input_submission.take(),
            text,
            attachments: Vec::new(),
            purpose,
            check_owner: None,
            turn,
            command,
            command_result: None,
            command_response: None,
            command_delivery: None,
            admission_published: false,
            task_preparation: None,
            task_model_selection: None,
            task_configuration: None,
            task_compaction: None,
            task_compaction_job: None,
            task_compacted: false,
            task_compaction_failure: None,
            workspace_prepared: false,
            prior_finalization: None,
            prior_checked: false,
            question_catalog: None,
            question_discussion: None,
            clarification: None,
            planning: None,
            reset_check_setup: false,
            automatic_check_owner: None,
            completion_checks: None,
            events: Vec::new(),
            staged_interaction: None,
            local_interaction: None,
            provider_prepared: false,
            engine: None,
            failure: None,
            phase: AdmissionPhase::Begin,
            collection: None,
        })))
    }

    /// Return only a fully settled foreground response.
    pub(crate) fn finish_foreground(
        &mut self,
        dispatch: TurnTransaction,
    ) -> Result<DispatchResult> {
        match dispatch {
            TurnTransaction::Done(result) => Ok(result),
            _ => anyhow::bail!("foreground dispatch has not settled"),
        }
    }
}

/// Own tool scopes and task provenance captured for an admitted provider turn.
pub(crate) struct ForegroundProviderContext {
    pub(crate) request: ProviderRequest,
    pub(crate) repository_lease: crate::tools::repository::RepositoryToolLease,
    pub(crate) inspection_lease: crate::tools::session::InspectionLease,
    pub(crate) lsp_lease: crate::tools::lsp::LspLease,
    pub(crate) task_permit: Option<crate::task::TaskPermit>,
    pub(crate) execution_id: Option<String>,
    pub(crate) entry_id: Option<crate::task::TaskInputId>,
}

impl HarnessBroker {
    /// Capture provider-facing tools and their task authority before releasing the broker.
    pub(crate) fn prepare_foreground_provider_context(
        &mut self,
        staged: &StagedInteraction,
    ) -> Result<ForegroundProviderContext> {
        // A user message during plan review is a plan discussion; its rules are the kind's fixed
        // instructions, so the user's words reach the model unmodified. The plan task section
        // names the plan, so no active-plan line is needed.
        let input = self.plan_turn_input(staged.input.clone(), staged.mode)?;
        let mut request = self.provider_request(input, staged.mode)?;
        if let Some(configuration) = staged.task_configuration.as_ref() {
            configuration.apply(&self.session, &mut request);
        }
        request.submission = Some(staged.submission.clone());
        let owner = crate::provider::ThreadOwner::root(&self.session.id);
        if let Some(feedback) = self.permission_coordinator.take_timeout_feedback(&owner)? {
            request
                .input
                .push_notice(forge_provider_api::forge::Notice::PermissionTimeout {
                    feedback: feedback.feedback(),
                });
        }
        let policy = request
            .control_context
            .as_ref()
            .and_then(|context| context.permission_snapshot.as_ref())
            .context("foreground permission authority is missing")?
            .compiled();
        let (repository, repository_lease) = crate::tools::repository::RepositoryToolScope::open(
            self.session.id.clone(),
            staged.exchange.id.clone(),
            PathBuf::from(&self.session.workspace),
            policy.clone(),
            self.turn_cancellation.requested_flag(),
            Arc::clone(&self.repositories),
            Arc::clone(&self.diff),
        )?;
        let (harness, inspection_lease) = crate::tools::session::HarnessInspectionScope::open(
            self.session.clone(),
            self.data_root.clone(),
            self.permission_store
                .read()
                .map_err(|_| anyhow::anyhow!("permission store lock poisoned"))?
                .open()
                .0,
            policy.clone(),
            self.turn_cancellation.requested_flag(),
            self.trace.clone(),
        )?;
        let (lsp, lsp_lease) = self.lsp.scope(
            self.session.id.clone(),
            staged.exchange.id.clone(),
            self.data_root.clone(),
            PathBuf::from(&self.session.workspace),
            policy,
            self.turn_cancellation.subscribe(),
        );
        if let Some(context) = &mut request.control_context {
            context.lsp = Some(lsp);
            context.repository = Some(repository);
            context.harness = Some(harness);
            context.has_active_elicitation |= staged.exchange.elicitation().is_some();
        }
        let input_id = staged.submission.record()?.input_message_id;
        let task = self.task_controller.current()?.filter(|task| {
            (task.kind() != crate::task::TaskKind::Implement
                || staged.mode == PromptMode::ExecutePlan)
                && (task.entry_accepted()
                    || task
                        .entry
                        .as_ref()
                        .is_some_and(|entry| Some(entry.id.as_str()) == input_id.as_deref()))
        });
        let task_permit = task.as_ref().map(|task| task.permit());
        let execution_id = task.as_ref().and_then(|task| match &task.workflow {
            crate::task::WorkflowSnapshot::Implement { execution } => {
                Some(execution.record.id.clone())
            }
            _ => None,
        });
        let entry_id = task
            .as_ref()
            .and_then(|task| task.entry.as_ref())
            .map(|entry| entry.id.clone());
        self.trace.record(
            &self.session.id,
            "model.requested",
            serde_json::to_value(&request)?,
        );
        Ok(ForegroundProviderContext {
            request,
            repository_lease,
            inspection_lease,
            lsp_lease,
            task_permit,
            execution_id,
            entry_id,
        })
    }
}

impl HarnessBroker {
    /// Continue a detached required tool answer under its original exchange and task authority.
    fn prepare_required_question_continuation(
        &mut self,
        admission: &mut ForegroundAdmission,
    ) -> Result<Option<StagedInteraction>> {
        let crate::input::InputPurpose::Question {
            question_id,
            message_kind: crate::question::QuestionMessageKind::Answer,
            ..
        } = &admission.purpose
        else {
            return Ok(None);
        };
        let snapshot = self.questions.snapshot()?;
        let question = snapshot
            .questions
            .iter()
            .find(|question| &question.id == question_id)
            .context("required answer source is missing")?;
        if question.requirement != crate::question::QuestionRequirement::Required
            || question.delivery != crate::question::QuestionDelivery::ToolResult
        {
            return Ok(None);
        }
        // Validate the original owner before changing exchange or model state.
        let mut exchange = self
            .store
            .latest_exchange(&self.session.id)?
            .context("required answer lost its originating exchange")?;
        anyhow::ensure!(
            exchange.id == question.exchange_id,
            "required answer cannot replace a newer exchange"
        );
        let task = self.task_controller.current()?;
        anyhow::ensure!(
            task.as_ref().map(|task| task.id.as_str()) == question.task_id.as_deref(),
            "required answer task authority changed"
        );
        anyhow::ensure!(
            task.as_ref().is_none_or(|task| task.entry_accepted()
                && matches!(
                    task.status(),
                    crate::task::TaskStatus::Running | crate::task::TaskStatus::Waiting
                )),
            "required answer task is no longer active"
        );
        let indexed = self.store.uses_event_history();
        if !indexed {
            exchange.continue_required_question(question, self.clock.now_ms())?;
        }
        let mode = match task.as_ref().map(|task| &task.workflow) {
            Some(crate::task::WorkflowSnapshot::Plan { plan })
                if plan.artifact.state == PlanState::ConfiguringChecks =>
            {
                self.check_setup = true;
                admission.reset_check_setup = true;
                PromptMode::Chat
            }
            Some(crate::task::WorkflowSnapshot::Plan { plan })
                if plan.artifact.state == PlanState::AwaitingReview =>
            {
                PromptMode::PlanDiscussion
            }
            Some(crate::task::WorkflowSnapshot::Plan { .. }) => PromptMode::Plan,
            Some(crate::task::WorkflowSnapshot::Implement { .. }) => PromptMode::ExecutePlan,
            Some(crate::task::WorkflowSnapshot::Goal { .. }) => PromptMode::GoalContinuation,
            None => PromptMode::Chat,
        };
        if let Some(task) = task.as_ref() {
            admission.planning = self.planning_context(task, mode)?;
        }

        let text = admission.text.clone();
        let input = match &admission.purpose {
            crate::input::InputPurpose::Question {
                reply,
                additional_replies,
                ..
            } => ProviderInput::question_replies(reply, additional_replies),
            _ => ProviderInput::from_user_text(text.clone()),
        };
        // The explicit recorded answer authorizes continuation. Preserve the previous
        // close and bind the authorization to this exact prepared input.
        let staged = if indexed {
            let selected = crate::provider::ExchangeId::from(exchange.id);
            self.stage_terminal_foreground_interaction(
                &text,
                mode,
                &selected,
                input,
                crate::storage::TerminalExchangeDecision::RequiredAnswer(question),
            )
        } else {
            self.store.save_exchange(&exchange)?;
            self.stage_foreground_interaction(&text, mode, None, input)
        }?;
        Ok(Some(staged))
    }

    /// Normalize a prompt into the same exchange mode and origin as legacy admission.
    fn normalize_foreground_interaction(
        &mut self,
        admission: &mut ForegroundAdmission,
    ) -> Result<StagedInteraction> {
        let text = admission.text.clone();
        if let Some(owner) = &admission.check_owner {
            let mode = self.task_prompt_mode()?;
            if let Some(task) = self.task_controller.current()? {
                admission.planning = self.planning_context(&task, mode)?;
            }
            let mut staged = self.stage_selected_foreground_interaction(
                &text,
                mode,
                None,
                ProviderInput::from_user_text(text.clone()),
                Some(owner),
            )?;
            staged.resumed_user_steer = true;
            return Ok(staged);
        }
        let status_diff = admission
            .turn
            .as_ref()
            .filter(|turn| {
                matches!(
                    turn.kind(),
                    forge_provider_api::forge::TurnKind::StatusDiff { .. }
                )
            })
            .cloned();
        if let crate::input::InputPurpose::CheckResult { exchange_id, .. } = &admission.purpose {
            let target = crate::provider::ExchangeId::from(exchange_id.clone());
            let turn = admission
                .turn
                .clone()
                .context("check completion lost its typed result")?;
            if !self.store.uses_event_history() {
                let mut exchange = self
                    .store
                    .load_exchange(exchange_id)?
                    .context("check result exchange is missing")?;
                exchange.continue_check_result(self.clock.now_ms())?;
                let content =
                    crate::question::input_content(&turn, &text, &self.questions.snapshot()?)?;
                let (intent, label) = content.exchange_input();
                exchange.append_input(intent, label, self.clock.now_ms())?;
                self.store.save_exchange(&exchange)?;
            }
            let mode = self.task_prompt_mode()?;
            if let Some(task) = self.task_controller.current()? {
                admission.planning = self.planning_context(&task, mode)?;
            }
            return self.stage_selected_foreground_interaction(
                &text,
                mode,
                None,
                ProviderInput::new(turn),
                Some(&target),
            );
        }
        if let Some(staged) = self.prepare_selected_clarification(admission)? {
            return Ok(staged);
        }
        if let Some(staged) = self.prepare_required_question_continuation(admission)? {
            return Ok(staged);
        }
        if let Some(discussion) = self.prepare_question_discussion(admission)? {
            let visible = discussion.visible_text.clone();
            admission.question_discussion = Some(discussion);
            let input = match &admission.purpose {
                crate::input::InputPurpose::Question {
                    reply,
                    additional_replies,
                    ..
                } => ProviderInput::question_replies(reply, additional_replies),
                _ => status_diff
                    .map_or_else(|| ProviderInput::from_user_text(text), ProviderInput::new),
            };
            return self.stage_foreground_interaction(
                &visible,
                PromptMode::Chat,
                Some(&ExchangeAdmission::chat(visible.clone())),
                input,
            );
        }
        if matches!(
            &admission.purpose,
            crate::input::InputPurpose::QuestionContinuation { .. }
                | crate::input::InputPurpose::ExplicitQuestionContinuation { .. }
        ) {
            anyhow::ensure!(
                self.task_controller.current()?.is_none(),
                "question continuation cannot replace an active task"
            );
            let input = admission.turn.clone().map_or_else(
                || ProviderInput::from_user_text(text.clone()),
                ProviderInput::new,
            );
            return self.stage_foreground_interaction(
                &text,
                PromptMode::Chat,
                Some(&ExchangeAdmission::chat(text.clone())),
                input,
            );
        }
        let task_input = match &admission.purpose {
            crate::input::InputPurpose::TaskEntry {
                revision, start, ..
            } => Some((
                revision,
                match start {
                    Some(start) => crate::exchange::ExchangeOpening::TaskStarted {
                        start: start.clone(),
                    },
                    None => {
                        crate::exchange::ExchangeOpening::task_continuation("The task was resumed")
                    }
                },
            )),
            crate::input::InputPurpose::TaskContinuation {
                revision, reason, ..
            } => Some((
                revision,
                crate::exchange::ExchangeOpening::task_continuation(reason.clone()),
            )),
            _ => None,
        };
        if let Some((revision, origin)) = task_input {
            let task = self
                .task_controller
                .current()?
                .context("task input was cleared before dispatch")?;
            anyhow::ensure!(
                &task.revision == revision,
                "task input was replaced before dispatch"
            );
            let task_entry = if matches!(
                &admission.purpose,
                crate::input::InputPurpose::TaskEntry { .. }
            ) {
                task.entry.as_ref()
            } else {
                None
            };
            let review = task_entry.and_then(|entry| entry.review_exchange.as_ref());
            if let Some(expected) = review
                && !self.store.uses_event_history()
            {
                let mut exchange = self
                    .store
                    .latest_exchange(&self.session.id)?
                    .context("review exchange is missing")?;
                anyhow::ensure!(
                    &exchange.id == expected,
                    "review exchange changed before revision dispatch"
                );
                exchange.revise_plan(self.clock.now_ms())?;
                self.store.save_exchange(&exchange)?;
            }
            // A review decision that starts its own exchange names the decision, not a resume.
            let origin = match (&origin, task.entry.as_ref()) {
                (crate::exchange::ExchangeOpening::TaskContinuation { .. }, Some(entry))
                    if review.is_none()
                        && matches!(
                            &admission.purpose,
                            crate::input::InputPurpose::TaskEntry { start: None, .. }
                        )
                        && matches!(
                            entry.instruction.kind(),
                            forge_provider_api::forge::TurnKind::PlanReview { .. }
                        ) =>
                {
                    crate::exchange::ExchangeOpening::task_continuation(entry.instruction.label())
                }
                _ => origin,
            };
            let mut exchange_admission = ExchangeAdmission::chat(text.clone());
            exchange_admission.opening = origin;
            if review.is_none()
                && task_entry
                    .is_some_and(|entry| PlanPrompt::is_revision_request(&entry.instruction))
            {
                let plan_id = match &task.workflow {
                    crate::task::WorkflowSnapshot::Plan { plan } => &plan.artifact.id,
                    crate::task::WorkflowSnapshot::Implement { execution } => {
                        &execution.record.plan_id
                    }
                    crate::task::WorkflowSnapshot::Goal { .. } => {
                        anyhow::bail!("revision entry requires a plan")
                    }
                };
                exchange_admission.plan_event_id = self
                    .store
                    .unanchored_revision_request(&self.session.id, plan_id)?;
            }
            let mode = match &task.workflow {
                crate::task::WorkflowSnapshot::Plan { plan }
                    if plan.artifact.state == PlanState::ConfiguringChecks =>
                {
                    self.check_setup = true;
                    admission.reset_check_setup = true;
                    PromptMode::Chat
                }
                crate::task::WorkflowSnapshot::Plan { plan }
                    if plan.artifact.state == PlanState::AwaitingReview =>
                {
                    PromptMode::PlanDiscussion
                }
                crate::task::WorkflowSnapshot::Plan { .. } => PromptMode::Plan,
                _ if task.kind() == crate::task::TaskKind::Implement => PromptMode::ExecutePlan,
                _ => PromptMode::GoalContinuation,
            };
            admission.planning = self.planning_context(&task, mode)?;
            // The queued message's text is only a label; the task holds the typed input.
            let typed = admission.turn.clone().or_else(|| match &admission.purpose {
                crate::input::InputPurpose::TaskEntry { .. } => {
                    task.entry.as_ref().map(|entry| entry.instruction.clone())
                }
                _ => task
                    .turn
                    .as_ref()
                    .and_then(|turn| turn.continuation.as_ref())
                    .and_then(|continuation| continuation.work.instruction().cloned()),
            });
            let input = typed.map_or_else(
                || ProviderInput::from_user_text(text.clone()),
                ProviderInput::new,
            );
            if let Some(review) = review
                && self.store.uses_event_history()
            {
                return self.stage_terminal_foreground_interaction(
                    &text,
                    mode,
                    &crate::provider::ExchangeId::from(review.as_str()),
                    input,
                    crate::storage::TerminalExchangeDecision::PlanReview { task: &task },
                );
            }
            return self.stage_foreground_interaction(
                &text,
                mode,
                review.is_none().then_some(&exchange_admission),
                input,
            );
        }
        anyhow::ensure!(
            matches!(&admission.purpose, crate::input::InputPurpose::User),
            "unsupported prompt purpose"
        );
        if status_diff.is_none() && text.split_whitespace().next() == Some("/tui") {
            return Err(super::PromptRefused(
                "Submit /tui directly in the composer to toggle tui-test.".into(),
            )
            .into());
        }
        if status_diff.is_none()
            && matches!(
                text.split_whitespace().next(),
                Some(
                    "/read"
                        | "/write"
                        | "/mode"
                        | "/ask"
                        | "/deny"
                        | "/allow"
                        | "/yolo"
                        | "/clear"
                        | "/plan"
                )
            )
        {
            return Err(super::PromptRefused(
                "Use /read full, /write, /write full, /ask, /deny, /allow, or /yolo".into(),
            )
            .into());
        }
        // A message during an Execute task is an execution discussion: the turn carries the
        // execute task section and plan tools whatever the execution's state, so the model
        // never reads "no task" while the editor shows the execution. Tools that change the
        // execution still refuse while it is paused, blocked, or waiting for its entry.
        if self
            .task_controller
            .current()?
            .is_some_and(|task| task.kind() == crate::task::TaskKind::Implement)
        {
            return self.stage_foreground_interaction(
                &text,
                PromptMode::ExecutePlan,
                Some(&ExchangeAdmission::chat(text.clone())),
                status_diff.map_or_else(|| ProviderInput::parse(&text), ProviderInput::new),
            );
        }
        // A task that is not running takes a typed prompt as conversation: a paused task, one
        // whose entry was not accepted, and a plan whose generation stopped at its limits. The
        // stopped plan once refused the prompt as a failed turn, which restarted the provider and
        // left the prompt failed in a paused queue; the model now reads it, and `/plan retry`
        // resumes planning with it in the conversation.
        if self.task_controller.current()?.is_some_and(|task| {
            task.status() == crate::task::TaskStatus::Paused
                || !task.entry_accepted()
                || matches!(&task.workflow, crate::task::WorkflowSnapshot::Plan { plan }
                    if plan.artifact.state == PlanState::Failed)
        }) {
            return self.stage_foreground_interaction(
                &text,
                PromptMode::Chat,
                Some(&ExchangeAdmission::chat(text.clone())),
                status_diff.map_or_else(|| ProviderInput::parse(&text), ProviderInput::new),
            );
        }
        let active_plan = self
            .current_plan_id()?
            .as_deref()
            .map(|id| self.store.load_plan(id))
            .transpose()?
            .flatten();
        if active_plan
            .as_ref()
            .is_some_and(|plan| plan.state == PlanState::AwaitingInput)
            || self.find_active_interaction_elicitation()?.is_some()
        {
            return Err(super::PromptRefused(
                "question clarification requires an explicit source and question revision".into(),
            )
            .into());
        }
        if let Some(plan) = active_plan
            .as_ref()
            .filter(|plan| plan.state == PlanState::ConfiguringChecks)
        {
            let exchange_admission = ExchangeAdmission::chat(text.clone());
            self.check_setup = true;
            admission.reset_check_setup = true;
            let prompt = PlanPrompt::checks_setup(&plan.request);
            if let Some(task) = self.task_controller.current()? {
                admission.planning = self.planning_context(&task, PromptMode::Chat)?;
            }
            return self.stage_foreground_interaction(
                &prompt.label(),
                PromptMode::Chat,
                Some(&exchange_admission),
                ProviderInput::new(prompt),
            );
        }
        let mode = if self.current_task_is_plan()?
            && active_plan.as_ref().is_some_and(|plan| {
                matches!(plan.state, PlanState::Generating | PlanState::Revising)
            }) {
            PromptMode::Plan
        } else if self.current_task_is_plan()?
            && active_plan
                .as_ref()
                .is_some_and(|plan| plan.state == PlanState::AwaitingReview)
        {
            PromptMode::PlanDiscussion
        } else {
            PromptMode::Chat
        };
        if mode == PromptMode::PlanDiscussion {
            let task = self
                .task_controller
                .current()?
                .context("planning requires an active task")?;
            admission.planning = self.planning_context(&task, mode)?;
        }
        // In Plan and plan-discussion modes the `<task kind="plan">` section names the plan, so
        // the user's message is sent as typed.
        let input = status_diff.map_or_else(|| ProviderInput::parse(&text), ProviderInput::new);
        self.stage_foreground_interaction(
            &text,
            mode,
            Some(&ExchangeAdmission::chat(text.clone())),
            input,
        )
    }
}

impl HarnessBroker {
    /// Advance admission only after each owned presentation and preparation has completed.
    pub(crate) fn admit_prepared_foreground(
        &mut self,
        dispatch: &mut TurnTransaction,
    ) -> Result<ForegroundAction> {
        let TurnTransaction::Admitting(admission) = dispatch else {
            anyhow::bail!("foreground admission has no owner");
        };
        if admission.collection.is_some() {
            return Ok(ForegroundAction::Wait);
        }
        if admission.command_result.is_some() {
            let action = self.prepare_foreground_command(admission)?;
            admission.phase = AdmissionPhase::Publishing;
            return Ok(action);
        }
        if admission.command_response.is_some() && admission.admission_published {
            let mut response = admission
                .command_response
                .take()
                .expect("response checked above");
            response.event.append(&mut admission.events);
            *dispatch = TurnTransaction::Done(response);
            return Ok(ForegroundAction::Finish);
        }
        if admission.staged_interaction.is_none()
            && matches!(&admission.purpose, crate::input::InputPurpose::User)
            && admission.turn.is_none()
            && !self.questions.snapshot()?.required_pending()
        {
            if admission.text == "/clear" {
                admission.command_result = Some(self.new_session_now(Value::Null));
                admission.phase = AdmissionPhase::Prepared;
                return Ok(ForegroundAction::Wait);
            }
            let change = match admission.text.as_str() {
                "/read full" => Some(crate::task::PermissionChange::ToggleReadScope),
                "/write" => Some(crate::task::PermissionChange::ToggleWriteEnabled),
                "/write full" => Some(crate::task::PermissionChange::ToggleWriteScope),
                "/ask" => Some(crate::task::PermissionChange::SetApproval {
                    mode: ApprovalMode::Ask,
                }),
                "/deny" => Some(crate::task::PermissionChange::SetApproval {
                    mode: ApprovalMode::Deny,
                }),
                "/allow" => Some(crate::task::PermissionChange::SetApproval {
                    mode: ApprovalMode::Allow,
                }),
                "/yolo" => Some(crate::task::PermissionChange::ToggleYolo),
                _ => None,
            };
            if let Some(change) = change {
                let captured = self.prepare_permission_configuration(&json!({"change": change}))?;
                let result = self.commit_permission_configuration(captured)?;
                admission.command_result = Some(Ok((result.value, Vec::new())));
                admission.phase = AdmissionPhase::PermissionPublishing;
                return Ok(ForegroundAction::Effect(
                    ForegroundJob::PermissionPublication(result.delivery),
                ));
            }
        }
        if admission.staged_interaction.is_none() {
            if let Some(task) = self.task_controller.current()? {
                let input_id = self
                    .input_submission
                    .as_ref()
                    .map(|submission| submission.record())
                    .transpose()?
                    .and_then(|record| record.input_message_id);
                if let Some(preparation) = task
                    .entry
                    .as_ref()
                    // The admitted input names its task entry by purpose; the native receipt
                    // carries the same identity once the input queue has recorded it.
                    .filter(|entry| {
                        input_id.as_deref() == Some(entry.id.as_str())
                            || matches!(&admission.purpose,
                                crate::input::InputPurpose::TaskEntry { id, .. } if id == &entry.id)
                    })
                    .and_then(|entry| entry.execution.clone())
                {
                    let permit = task.permit();
                    if admission.task_preparation.is_none() {
                        admission.task_preparation = Some((permit.clone(), preparation.clone()));
                    }
                    let (captured, saved) = admission
                        .task_preparation
                        .as_ref()
                        .expect("preparation captured");
                    captured.validate(Some(&task))?;
                    anyhow::ensure!(saved == &preparation, "task execution preparation changed");
                    if preparation.executor.enabled && admission.task_model_selection.is_none() {
                        anyhow::ensure!(
                            self.capability.model_selection,
                            "current provider does not support model selection"
                        );
                        let job = self.prepare_question_model_catalog()?;
                        admission.phase = AdmissionPhase::TaskCatalog;
                        return Ok(ForegroundAction::Effect(ForegroundJob::QuestionCatalog(
                            Box::new(job),
                        )));
                    }
                    if preparation.compact && !admission.task_compacted {
                        if let Some(job) = admission.task_compaction_job.take() {
                            admission.phase = AdmissionPhase::CompactRunning;
                            return Ok(ForegroundAction::Effect(ForegroundJob::TaskCompaction(
                                Box::new(job),
                            )));
                        }
                        let (state, job, delivery) =
                            self.prepare_task_compaction(permit.clone())?;
                        admission.task_compaction = Some(state);
                        admission.task_compaction_job = Some(job);
                        admission.phase = AdmissionPhase::CompactStart;
                        return Ok(ForegroundAction::Effect(ForegroundJob::Publication(
                            delivery,
                        )));
                    }
                    // The review answer governs every invocation of the task, including
                    // continuations, Verify, and resumed phases, so it becomes the session's
                    // approval mode through the permission authority that `/allow` uses. A
                    // per-invocation override would revert after the entry turn and leave the
                    // winbar showing a mode that no longer applied.
                    if self.session.approval_mode != preparation.approval_mode {
                        let captured = self.prepare_permission_configuration(&json!({
                            "change": crate::task::PermissionChange::SetApproval {
                                mode: preparation.approval_mode,
                            },
                        }))?;
                        let result = self.commit_permission_configuration(captured)?;
                        admission.phase = AdmissionPhase::PermissionPublishing;
                        return Ok(ForegroundAction::Effect(
                            ForegroundJob::PermissionPublication(result.delivery),
                        ));
                    }
                    admission.task_configuration = Some(TaskInvocationConfiguration {
                        model: if preparation.executor.enabled {
                            Some(
                                admission
                                    .task_model_selection
                                    .take()
                                    .context("executor model selection is not prepared")?,
                            )
                        } else {
                            None
                        },
                    });
                    self.task_controller.apply(
                        &mut self.store,
                        &permit,
                        crate::task::TaskEvent::EntryPreparationFinished,
                        self.clock.now_ms(),
                    )?;
                    admission.task_preparation = None;
                }
            }
            let previous = std::mem::replace(
                &mut self.submitted_attachments,
                admission.attachments.clone(),
            );
            let plan_before = self.store.list_plan(&self.session.id)?;
            let execution_before = self.store.list_plan_execution(&self.session.id)?;
            let staged = if let Some((mode, display, input)) = admission.local_interaction.take() {
                self.stage_foreground_interaction(&admission.text, mode, display.as_ref(), input)
            } else {
                self.normalize_foreground_interaction(admission)
            };
            self.submitted_attachments = previous;
            if let Some(submission) = admission.submission.as_mut() {
                submission.snapshot.plan = super::PromptArtifactChange::capture(
                    plan_before,
                    self.store.list_plan(&self.session.id)?,
                    |plan| &plan.id,
                )?;
                submission.snapshot.execution = super::PromptArtifactChange::capture(
                    execution_before,
                    self.store.list_plan_execution(&self.session.id)?,
                    |execution| &execution.id,
                )?;
            }
            let mut staged = match staged {
                // A refused prompt settles like a rejected command: no turn ran, so none fails
                // and the provider is not restarted, and the response carries the reason.
                Err(error) if error.is::<super::PromptRefused>() => {
                    admission.command_result = Some(Err(error));
                    let action = self.prepare_foreground_command(admission)?;
                    admission.phase = AdmissionPhase::Publishing;
                    return Ok(action);
                }
                staged => staged?,
            };
            if !admission.attachments.is_empty() {
                staged.input = staged.input.with_attachments(admission.attachments.clone());
            }
            staged.task_configuration = admission.task_configuration.take();
            admission.staged_interaction = Some(staged);
        }
        if !admission.admission_published {
            let staged = admission.staged_interaction.as_mut().expect("staged above");
            admission.events.append(&mut staged.events);
            let effects = std::mem::take(&mut staged.effects);
            let delivery =
                self.prepare_provider_delivery(AppliedProviderEvent::Effects(effects))?;
            admission.phase = AdmissionPhase::Publishing;
            return Ok(ForegroundAction::Effect(ForegroundJob::Publication(
                delivery,
            )));
        }
        if !admission.provider_prepared {
            if !admission.prior_checked {
                if admission.prior_finalization.is_none() {
                    admission.prior_finalization = self.begin_prior_finalization()?;
                }
                if let Some(state) = admission.prior_finalization.as_mut() {
                    let action = self.advance_prior_finalization(state, &mut admission.events);
                    return match action {
                        Ok(action) => self.schedule_prior_action(admission, action),
                        Err(error) => Err(self.abort_admission_prior(admission, error)),
                    };
                }
                admission.prior_checked = true;
            }
            if !admission.events.is_empty() {
                let events = std::mem::take(&mut admission.events);
                admission.phase = AdmissionPhase::AdmissionForwarding;
                return Ok(ForegroundAction::Effect(ForegroundJob::AdmissionEvents(
                    events,
                )));
            }
            self.activate_staged_runtime(admission)?;
            if !admission.workspace_prepared {
                if let Some(action) = self.prepare_foreground_workspace(admission)? {
                    admission.phase = AdmissionPhase::Workspace;
                    return Ok(action);
                }
                admission.workspace_prepared = true;
            }
            return self.start_foreground_provider_prepare(admission);
        }
        let engine = admission
            .engine
            .as_ref()
            .context("prepared provider engine is missing")?
            .clone();
        let transaction =
            self.construct_foreground_transaction(&mut admission.staged_interaction, engine)?;
        admission.engine.take();
        let TurnTransaction::Admitting(admission) =
            std::mem::replace(dispatch, TurnTransaction::Transitioning)
        else {
            unreachable!();
        };
        *dispatch = TurnTransaction::Running {
            transaction: Box::new(transaction),
            admission,
        };
        Ok(ForegroundAction::Wait)
    }
}

/// Retain the durable compaction record and task authority while native work runs.
pub(crate) struct TaskCompaction {
    permit: crate::task::TaskPermit,
    compaction: crate::provider::Compaction,
    record: SessionEventRecord,
}

pub(crate) struct TaskCompactionJob {
    provider: Arc<Provider>,
    request: crate::provider::ProviderCompactionRequest,
}

impl TaskCompactionJob {
    pub(crate) async fn run(
        self,
    ) -> Result<crate::provider::Compaction, crate::provider::ProviderError> {
        self.provider.thread_compact(self.request).await
    }
}

impl HarnessBroker {
    /// Persist the start of task-entry compaction and return its unlocked native job.
    pub(crate) fn prepare_task_compaction(
        &mut self,
        permit: crate::task::TaskPermit,
    ) -> Result<(TaskCompaction, TaskCompactionJob, PendingProviderDelivery)> {
        permit.validate(self.task_controller.current()?.as_ref())?;
        anyhow::ensure!(
            self.capability.native_compact,
            "current provider does not support context compaction"
        );
        let thread_id = self
            .session
            .provider_session_id
            .clone()
            .context("current session has no provider conversation to compact")?;
        let now = self.clock.now_ms();
        let compaction = crate::provider::Compaction {
            id: Uuid::new_v4().to_string(),
            thread_id,
            state: crate::provider::CompactionState::Running,
            manual: true,
            started_at_ms: Some(now),
            completed_at_ms: None,
            result: crate::provider::CompactionResult {
                context_tokens_before: self.session.context_usage.as_ref().map(|usage| usage.used),
                ..Default::default()
            },
        };
        let record = SessionEventRecord {
            id: format!("{}:compaction:{}", self.session.id, compaction.id),
            session_id: self.session.id.clone(),
            owner: crate::timeline::TimelineOwner::session(&self.session.id),
            created_at_ms: now,
            detail: SessionEventKind::Compaction {
                compaction: compaction.clone().into(),
            },
        };
        let request = crate::provider::ProviderCompactionRequest {
            id: compaction.id.clone(),
            request: self.provider_request(ProviderInput::from_user_text(""), PromptMode::Chat)?,
        };
        self.store.save_session_event(&record)?;
        let patch = self.reconcile_timeline()?;
        let delivery = self.prepare_provider_delivery(AppliedProviderEvent::Timeline(patch))?;
        Ok((
            TaskCompaction {
                permit,
                compaction,
                record,
            },
            TaskCompactionJob {
                provider: self.provider.clone(),
                request,
            },
            delivery,
        ))
    }

    /// Persist compaction result and fence task/session authority before applying native metadata.
    pub(crate) fn apply_task_compaction(
        &mut self,
        mut state: TaskCompaction,
        result: Result<crate::provider::Compaction, crate::provider::ProviderError>,
        allow_metadata: bool,
    ) -> Result<(PendingProviderDelivery, Option<anyhow::Error>)> {
        state.compaction.completed_at_ms = Some(self.clock.now_ms());
        let evidence = match result {
            Ok(evidence) => evidence,
            Err(error) => {
                state.compaction.state = crate::provider::CompactionState::Failed;
                state.compaction.result.error = Some(crate::provider::lifecycle_error::diagnostic(
                    forge_provider_api::ProviderOperation::ThreadCompact,
                    &error,
                ));
                state.record.detail = SessionEventKind::Compaction {
                    compaction: state.compaction.into(),
                };
                self.store.save_session_event(&state.record)?;
                let patch = self.reconcile_timeline()?;
                return Ok((
                    self.prepare_provider_delivery(AppliedProviderEvent::Timeline(patch))?,
                    Some(error.into()),
                ));
            }
        };
        let authority = state
            .permit
            .validate(self.task_controller.current()?.as_ref())
            .and_then(|()| {
                anyhow::ensure!(
                    self.session.provider_session_id.as_deref()
                        == Some(state.compaction.thread_id.as_str()),
                    "provider conversation changed during task compaction"
                );
                Ok(())
            });
        let settlement =
            super::compaction::apply_compaction_evidence(&mut state.compaction, evidence);
        state.record.detail = SessionEventKind::Compaction {
            compaction: state.compaction.clone().into(),
        };
        self.store.save_session_event(&state.record)?;
        let failure = authority
            .err()
            .or_else(|| settlement.err().map(anyhow::Error::from));
        if failure.is_some() || !allow_metadata {
            let patch = self.reconcile_timeline()?;
            return Ok((
                self.prepare_provider_delivery(AppliedProviderEvent::Timeline(patch))?,
                failure,
            ));
        }
        self.apply_compaction_context(&state.compaction);
        self.save_session()?;
        let snapshot = self.snapshot()?;
        let patch = self.reconcile_timeline()?;
        let delivery = self.prepare_provider_delivery(AppliedProviderEvent::Effects(vec![
            AppliedProviderEvent::Timeline(patch),
            AppliedProviderEvent::Update(SessionUpdate::ContextCompacted {
                snapshot: Box::new(snapshot),
            }),
        ]))?;
        Ok((delivery, None))
    }
}

impl HarnessBroker {
    fn abort_admission_prior(
        &mut self,
        admission: &mut ForegroundAdmission,
        error: anyhow::Error,
    ) -> anyhow::Error {
        if let Some(mut prior) = admission.prior_finalization.take()
            && let Err(cleanup) = self.abort_prior_finalization(&mut prior, &error)
        {
            return error.context(format!("prior finalization cleanup failed: {cleanup:#}"));
        }
        error
    }

    fn schedule_prior_action(
        &mut self,
        admission: &mut ForegroundAdmission,
        action: prior_finalization::PriorFinalizationAction,
    ) -> Result<ForegroundAction> {
        use prior_finalization::PriorFinalizationAction;
        let job = match action {
            PriorFinalizationAction::Ready => {
                // Several exchanges can await finalization, such as an interrupted
                // exchange and an admission whose baseline capture then failed. Leave
                // the check open so the next pass settles any remaining one before
                // `activate_staged_runtime` requires that none is pending.
                admission.prior_finalization = None;
                admission.phase = AdmissionPhase::Prepared;
                return Ok(ForegroundAction::Wait);
            }
            PriorFinalizationAction::Wait(job) => ForegroundJob::PriorObservation(job),
            PriorFinalizationAction::Initial(job) => ForegroundJob::PriorInitial(job),
            PriorFinalizationAction::Final(job) => ForegroundJob::PriorFinal(job),
        };
        admission.phase = AdmissionPhase::Prior;
        Ok(ForegroundAction::Effect(job))
    }
}

impl HarnessBroker {
    /// Capture planning postprocessing evidence for a planning, plan-discussion, or check-setup
    /// turn of a Plan task. Check setup runs in Chat mode, yet its completion must still advance
    /// the retained plan, so setup turns carry their starting configuration digest.
    pub(super) fn planning_context(
        &self,
        task: &crate::task::Task,
        mode: PromptMode,
    ) -> Result<Option<PlanningContext>> {
        let crate::task::WorkflowSnapshot::Plan { plan } = &task.workflow else {
            return Ok(None);
        };
        let configures_checks = plan.artifact.state == PlanState::ConfiguringChecks;
        if !configures_checks && !matches!(mode, PromptMode::Plan | PromptMode::PlanDiscussion) {
            return Ok(None);
        }
        let plan_id = plan.artifact.id.clone();
        let before_version = self
            .plan_file
            .read_working_document(&self.session.id, &plan_id)?
            .version;
        Ok(Some(PlanningContext {
            plan_id,
            permit: task.permit(),
            before_version,
            discussion: plan.artifact.state == PlanState::AwaitingReview,
            configures_checks,
        }))
    }
}

impl HarnessBroker {
    /// Capture publications for one serialized state step and restore the previous owner.
    pub(crate) fn with_publication_sink<T>(
        &mut self,
        sink: &publication::SessionUpdateSink,
        apply: impl FnOnce(&mut Self) -> Result<T>,
    ) -> Result<T> {
        let previous = self.event_sink.replace(sink.clone());
        let result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| apply(self)));
        self.event_sink = previous;
        match result {
            Ok(result) => result,
            Err(panic) => std::panic::resume_unwind(panic),
        }
    }
}

impl HarnessBroker {
    /// Record the external prompt boundary before attachment or admission work begins.
    pub(crate) fn trace_foreground_request(&mut self, request: &Request) {
        self.timeline_reconciled_after_dispatch = false;
        self.active_operation_id = None;
        self.trace.record(
            &self.session.id,
            "lua.rpc.received",
            json!({ "request_id": request.id, "method": request.method }),
        );
        self.record_plan_trace(
            "request_received",
            json!({ "request_id": request.id, "method": request.method }),
        );
    }

    /// Record the final owned prompt response after its ordered events have been delivered.
    pub(crate) fn trace_foreground_response(&self, id: u64, result: &DispatchResult) {
        if let Some(failure) = result.response.error() {
            if failure.code == "turn_retracted" {
                return;
            }
            self.record_plan_trace(
                "request_failed",
                json!({ "request_id": id, "code": failure.code }),
            );
            self.trace.record(
                &self.session.id,
                "lua.rpc.failed",
                json!({ "request_id": id, "code": failure.code }),
            );
        } else {
            self.trace.record(
                &self.session.id,
                "lua.rpc.completed",
                json!({ "request_id": id }),
            );
            self.record_plan_trace(
                "request_succeeded",
                json!({ "request_id": id, "event_count": result.event.len() }),
            );
        }
    }

    pub(crate) fn trace_foreground_error(&self, id: u64, error: &anyhow::Error) {
        if error.is::<TurnRetracted>() {
            return;
        }
        let code = super::request_failure_code(error);
        self.record_plan_trace("request_failed", json!({ "request_id": id, "code": code }));
        self.trace.record(
            &self.session.id,
            "lua.rpc.failed",
            json!({ "request_id": id, "code": code }),
        );
    }
}

impl HarnessBroker {
    /// Drop approval-timeout feedback that a normally completed exchange already answered.
    ///
    /// The provider receives an expiry as the tool's rejection inside the running turn. When
    /// that turn then completes normally, the model has already answered it, and a continuation
    /// would start a second exchange that repeats the answer. The exchange's own transcript keeps
    /// the timed-out request beside its tool row.
    pub(crate) fn discard_answered_timeout_feedback(
        &self,
        interaction: &crate::exchange::Exchange,
    ) -> Result<()> {
        if interaction.state() != crate::exchange::ExchangeState::Complete
            || !crate::task::latest_turn_completed_normally(interaction)
        {
            return Ok(());
        }
        let turns = interaction
            .turn
            .iter()
            .map(|turn| {
                (
                    turn.provider().thread_id.clone(),
                    turn.provider().turn_id.clone(),
                )
            })
            .collect::<Vec<_>>();
        self.permission_coordinator
            .discard_settled_timeout_feedback(
                &crate::provider::ThreadOwner::root(&self.session.id),
                &turns,
            )
    }

    /// Stage approval-timeout feedback without borrowing broker state across provider work.
    pub(crate) fn begin_approval_timeout_dispatch(
        &mut self,
        sink: publication::SessionUpdateSink,
    ) -> Result<(Option<TurnTransaction>, PendingProviderDelivery)> {
        let owner = crate::provider::ThreadOwner::root(&self.session.id);
        let feedback = self.permission_coordinator.take_timeout_feedback(&owner)?;
        let mut dispatch = None;
        if let Some(feedback) = feedback {
            let display = feedback.display(&self.store.list_exchange(&self.session.id)?)?;
            let feedback = feedback.feedback();
            if let Some(task) = self.task_controller.current()? {
                if matches!(
                    task.status(),
                    crate::task::TaskStatus::Running | crate::task::TaskStatus::Waiting
                ) {
                    let exchange = self
                        .store
                        .latest_exchange(&self.session.id)?
                        .context("task has no completed turn")?;
                    self.task_controller.reserve_continuation(
                        &mut self.store,
                        &task.permit(),
                        crate::task::TaskTurnId {
                            exchange_ordinal: exchange.ordinal,
                            turn_ordinal: exchange.turn.len(),
                        },
                        ProviderInput::kind(
                            forge_provider_api::forge::TurnKind::PermissionTimeout {
                                feedback: feedback.clone(),
                            },
                        )
                        .normalized(),
                        crate::task::TaskContinuationNotice {
                            reason: "An approval timed out".into(),
                            display: Some(display),
                        },
                        self.clock.now_ms(),
                    )?;
                }
            } else {
                anyhow::ensure!(
                    self.prompt_admission.is_none(),
                    "another prompt admission is active"
                );
                let previous_purpose = std::mem::take(&mut self.input_purpose);
                let previous_submission = self.input_submission.take();
                let staged = (|| {
                    let request = Request {
                        id: 0,
                        method: "session.prompt.submit".into(),
                        params: json!({"text":feedback.clone()}),
                    };
                    let mut owned = self.begin_foreground_dispatch(request, sink.clone())?;
                    let mut admission = ExchangeAdmission::chat(display.clone());
                    admission.opening = crate::exchange::ExchangeOpening::task_continuation(
                        "An approval timed out",
                    );
                    let interaction = self.stage_foreground_interaction(
                        &display,
                        PromptMode::Chat,
                        Some(&admission),
                        ProviderInput::kind(
                            forge_provider_api::forge::TurnKind::PermissionTimeout {
                                feedback: feedback.clone(),
                            },
                        ),
                    )?;
                    let TurnTransaction::Admitting(state) = &mut owned else {
                        unreachable!()
                    };
                    state.staged_interaction = Some(interaction);
                    state.phase = AdmissionPhase::Prepared;
                    Ok::<_, anyhow::Error>(owned)
                })();
                self.input_purpose = previous_purpose;
                self.input_submission = previous_submission;
                dispatch = Some(staged?);
            }
        }
        self.refresh_input_schedule()?;
        let patch = self.reconcile_after_dispatch()?;
        let delivery = self.prepare_provider_delivery(AppliedProviderEvent::Timeline(patch))?;
        Ok((dispatch, delivery))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::SessionStore;

    /// Recover an admitted opening when its owner exits before requesting the native turn.
    #[tokio::test]
    async fn indexed_opening_before_turn_request_settles_at_restore() -> Result<()> {
        use crate::input::{
            InputAction, InputDraft, InputIntent, InputMessage, InputOperation, InputPurpose,
            InputRoute,
        };
        use crate::provider::submission::{SubmissionOrigin, SubmissionState};

        if !crate::storage::database::EVENT_HISTORY_ACTIVE {
            return Ok(());
        }
        let workspace = tempfile::tempdir()?;
        let data = tempfile::tempdir()?;
        let initialize = |client, session: Option<&str>| {
            serde_json::from_value(json!({
                "client_id": client, "workspace": workspace.path(), "data_root": data.path(),
                "session_id": session, "provider": {"kind":"mock", "command":[]},
                "model": "mock-model", "effort": "low",
            }))
        };
        let mut broker = HarnessBroker::initialize(initialize("first", None)?)?;
        let session = broker.session.id.clone();
        let queue = broker.observer().input.clone();
        let input = crate::exchange::command::InputId::new("opening-input")?;
        let text = "Retain this interrupted opening";
        let admitted = queue.apply(InputOperation {
            id: "submit-opening".into(),
            control_revision: queue.snapshot()?.control_revision,
            after_control: None,
            action: InputAction::Submit {
                message: Box::new(InputMessage::queued(InputDraft {
                    id: input.as_str().into(),
                    text: text.into(),
                    purpose: InputPurpose::User,
                    attachments: Vec::new(),
                    config: None,
                    intent: InputIntent::Auto,
                })),
            },
        })?;
        let revision = admitted.upsert.first().context("admitted input")?.revision;
        let message = queue
            .claim(input.as_str(), revision, InputRoute::Turn)?
            .context("claimed input")?
            .message;
        let request = broker
            .input_submission_request(ProviderInput::from_message(&message), PromptMode::Chat)?;
        let submission = broker.submission_store.prepare_input_request(
            &request,
            broker.provider.descriptor().kind.clone(),
            SubmissionOrigin::QueuedInput(input.clone()),
        )?;
        queue.delivery(
            input.as_str(),
            Some(crate::input::InputDelivery::Delivering),
            Some(submission.id().into()),
            None,
        )?;

        let (sink, _stream) = publication::channel();
        let mut dispatch = broker.begin_queued_input_dispatch(
            message,
            submission.clone(),
            Vec::new(),
            sink,
            None,
        )?;
        let requested = dispatch.next().await?;
        assert!(matches!(&requested, ForegroundSignal::AdmissionRequested));
        assert!(matches!(
            broker.step_foreground(&mut dispatch, requested)?,
            ForegroundAction::Wait
        ));
        let prepared = dispatch.next().await?;
        assert!(matches!(&prepared, ForegroundSignal::AdmissionPrepared));
        assert!(matches!(
            broker.step_foreground(&mut dispatch, prepared)?,
            ForegroundAction::Effect(ForegroundJob::Publication(_))
        ));
        let TurnTransaction::Admitting(admission) = &dispatch else {
            anyhow::bail!("opening must still own foreground admission");
        };
        let exchange = admission
            .staged_interaction
            .as_ref()
            .context("committed opening")?
            .exchange
            .id
            .clone();
        let connection = crate::storage::test::raw_connection(data.path())?;
        let count = |kind: &str| -> Result<i64> {
            Ok(connection.query_row(
                "SELECT count(*) FROM session_event WHERE session_id = ?1 AND exchange_id = ?2 AND kind = ?3",
                (&session, &exchange, kind),
                |row| row.get(0),
            )?)
        };
        assert_eq!(count("exchange_opened")?, 1);
        assert_eq!(count("turn_requested")?, 0);
        assert_eq!(submission.record()?.delivery, SubmissionState::Prepared);
        let linked_receipt: String = connection.query_row(
            "SELECT json_extract(submission, '$.delivery.receipt') FROM prompt
             WHERE session_id = ?1 AND id = ?2 AND exchange_id = ?3",
            (&session, input.as_str(), &exchange),
            |row| row.get(0),
        )?;
        assert_eq!(linked_receipt, submission.id());
        drop(dispatch);
        drop(queue);
        drop(broker);

        let recovered = HarnessBroker::initialize(initialize("replacement", Some(&session))?)?;
        let exchanges = recovered.store.list_exchange(&session)?;
        let [opening] = exchanges.as_slice() else {
            anyhow::bail!("recovery must keep exactly one exchange for the opening");
        };
        assert_eq!(opening.id, exchange);
        assert_eq!(opening.prompt, text);
        let outcome: String = connection.query_row(
            "SELECT json_extract(details, '$.outcome') FROM session_event
             WHERE session_id = ?1 AND exchange_id = ?2 AND kind = 'exchange_finalizing'",
            (&session, &exchange),
            |row| row.get(0),
        )?;
        assert_eq!(outcome, "interrupted");
        assert_eq!(count("turn_requested")?, 0);
        let queue = recovered.observer().input.snapshot()?;
        assert!(
            queue.messages.is_empty(),
            "the interrupted opening reentered the queue: {:?}",
            queue.messages
        );
        assert_eq!(submission.record()?.delivery, SubmissionState::Cancelled);
        Ok(())
    }

    /// Keep a queued follow-up behind the still-pending check result.
    #[test]
    fn pending_check_owns_the_next_user_prompt() -> Result<()> {
        use forge_provider_api::{ProviderEvent, TurnEvent, turn::TurnStarted};

        let workspace = super::super::test::repository();
        let data = tempfile::tempdir()?;
        let mut broker =
            super::super::test::planning_question_broker(workspace.path(), data.path(), false);
        broker.checkpoint = None;
        let mut original =
            super::super::test::completed_interaction("original", &broker.session.id, Vec::new());
        let address = crate::turn::test_support::address(&original, "check-requesting-turn");
        let receipt = crate::codec::to_vec(&json!({
            "scope":address.scope, "call_id":"call", "request":crate::checks::RunRequest::default(),
            "run_id":"run", "state":"admitted"
        }))?;
        if broker.store.uses_event_history() {
            original.phase = crate::exchange::ExchangePhase::Running;
            original.resume(10)?;
            broker.store.save_event_exchange_opening(&original)?;
            crate::storage::test::seed_event_turn_request(&broker.store, &address.scope, 20)?;
            let started = ProviderEvent::Turn {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                event: TurnEvent::Started(TurnStarted::new(20)),
            };
            let start = original
                .observe_provider_evidence(&address.scope.clone().into(), &started, 20, Vec::new())?
                .turn_start
                .context("check owner has no native start")?;
            assert!(broker.store.save_native_turn_start(&original, &start)?);

            // Closing waits for check execution to settle. Its result has yet to reach the model.
            let run: crate::checks::CheckRun = serde_json::from_value(json!({
                "id":"run", "owner":{"kind":"exchange","session_id":original.session_id,
                    "exchange_id":original.id,"node_count":0},
                "revision":0, "shell":"system", "workspace":workspace.path(),
                "environment_digest":"fixture", "started_at_ms":25, "completed_at_ms":35,
                "state":"passed", "progress":crate::plan::execution::SemanticProgress::default(),
                "workspace_digest":{}, "commands":[]
            }))?;
            assert!(broker.store.event_check_write(&run, Some(&receipt))?);
            let terminal = forge_provider_api::TurnResult::new(
                crate::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                },
                40,
                None,
                Vec::new(),
                Vec::new(),
                None,
            )?;
            let completed =
                crate::provider::test_support::completed_turn(address.scope.clone(), terminal)?;
            let terminal = original
                .prepare_terminal_turn(&address, &completed, 40)?
                .context("check owner has no native completion")?;
            broker.store.save_terminal_turn(&original, &terminal)?;
            original.apply_terminal_turn(&terminal);
            original.pause(41);
            broker.store.save_paused_exchange_clock(&original, 41)?;
        } else {
            broker.store.save_exchange(&original)?;
            let receipts = broker.check_runner.root.join("owner-receipts");
            std::fs::create_dir_all(&receipts)?;
            std::fs::write(receipts.join("run.json"), receipt)?;
        }
        let retained = broker
            .store
            .load_exchange(&original.id)?
            .context("original exchange")?;
        let indexed = broker.store.uses_event_history();
        assert_eq!(retained.is_parked(), indexed);
        assert_eq!(
            retained.state(),
            if indexed {
                ExchangeState::Running
            } else {
                ExchangeState::Complete
            }
        );
        assert_eq!(
            broker
                .check_runner
                .pending_exchange_checks(&broker.store, &retained)?,
            ["run"]
        );

        let (sink, _stream) = publication::channel();
        let TurnTransaction::Admitting(mut admission) = broker.begin_foreground_dispatch(
            Request {
                id: 1,
                method: "session.prompt.submit".into(),
                params: json!({"text":"follow up"}),
            },
            sink,
        )?
        else {
            unreachable!()
        };
        let staged = broker.normalize_foreground_interaction(&mut admission);
        if indexed {
            let Err(error) = staged else {
                anyhow::bail!("a new exchange cannot bypass an undelivered check result");
            };
            assert!(
                format!("{error:#}").contains("the current exchange is waiting for check results")
            );
            let latest = broker
                .store
                .latest_exchange(&original.session_id)?
                .context("current exchange")?;
            assert_eq!(latest.id, original.id);
            assert!(latest.is_parked());
            return Ok(());
        }
        let staged = staged?;
        assert_eq!(staged.exchange.id, original.id);
        assert_eq!(staged.exchange.prompt, original.prompt);
        assert!(!staged.new_runtime);
        assert!(staged.exchange.node_list.iter().any(|node| matches!(
            node, ExchangeNode::ExchangeInput { prompt } if prompt.text == "follow up"
        )));
        assert!(staged.exchange.conversation_sections().is_none());
        Ok(())
    }

    /// Resume the requesting exchange with its exact typed result.
    #[test]
    fn check_result_keeps_its_original_exchange_and_typed_input() -> Result<()> {
        let workspace = super::super::test::repository();
        let data = tempfile::tempdir()?;
        let mut broker =
            super::super::test::planning_question_broker(workspace.path(), data.path(), false);
        broker.checkpoint = None;
        let mut original =
            super::super::test::completed_interaction("original", &broker.session.id, Vec::new());
        if broker.store.uses_event_history() {
            original.phase = crate::exchange::ExchangePhase::Running;
            original.pause(1);
            broker.store.save_event_exchange_opening(&original)?;
        } else {
            let mut newer =
                super::super::test::completed_interaction("newer", &broker.session.id, Vec::new());
            newer.ordinal = 2;
            broker.store.save_exchange(&original)?;
            broker.store.save_exchange(&newer)?;
        }
        let turn = forge_provider_api::forge::TurnInput::new(
            forge_provider_api::forge::TurnKind::CheckResult {
                result: forge_provider_api::forge::CheckResult {
                    run_id: "run".into(),
                    exchange_id: original.id.clone(),
                    state: forge_provider_api::forge::CheckResultState::Passed,
                    complete: true,
                    checks: Vec::new(),
                },
            },
        );
        broker.input_purpose = crate::input::InputPurpose::CheckResult {
            exchange_id: original.id.clone(),
            run_id: "run".into(),
        };
        let (sink, _stream) = publication::channel();
        let TurnTransaction::Admitting(mut admission) = broker.begin_foreground_dispatch(
            Request {
                id: 1,
                method: "session.prompt.submit".into(),
                params: json!({"text":turn.label()}),
            },
            sink,
        )?
        else {
            unreachable!()
        };
        admission.turn = Some(turn.clone());
        let staged = broker.normalize_foreground_interaction(&mut admission)?;
        assert_eq!(staged.exchange.id, original.id);
        assert_eq!(staged.exchange.prompt, original.prompt);
        assert_eq!(staged.input.turn(), &turn);
        assert!(!staged.new_runtime);
        if !broker.store.uses_event_history() {
            assert_eq!(
                broker.store.load_exchange("newer")?.unwrap().state(),
                ExchangeState::Complete
            );
        }
        let mut cancelled =
            super::super::test::completed_interaction("cancelled", &broker.session.id, Vec::new());
        cancelled.phase =
            crate::exchange::ExchangePhase::fixture(ExchangeState::Interrupted, Some(2), None);
        assert!(cancelled.continue_check_result(3).is_err());
        Ok(())
    }

    /// A user message during an Execute task carries the execution task section and plan tools,
    /// whether the execution runs, waits, or stopped, so the model never reads "no task" while
    /// the editor shows the execution.
    #[test]
    fn user_message_during_execution_is_an_execution_discussion() -> Result<()> {
        for state in ["active", "blocked", "paused"] {
            let workspace = super::super::test::repository();
            let data = tempfile::tempdir()?;
            let mut broker =
                super::super::test::planning_question_broker(workspace.path(), data.path(), false);
            broker.checkpoint = None;
            let mut document = crate::plan::test_fixture("accepted-plan", "Execute");
            let mut design = crate::plan::DeclarationDesign::open(workspace.path())?;
            design.document.objective = "Execute the reviewed plan".into();
            design.document.background = "The user approved the implementation".into();
            design.document.design = "Keep the implementation in its owner.".into();
            design.proposed_source.insert(
                "src/owner.rs".into(),
                "/// Own application state.\npub struct Owner;\n".into(),
            );
            design.parsed =
                crate::plan::DeclarationDesign::scratch(design.proposed_source.clone())?.parsed;
            document.design = Some(design);
            let mut plan = broker
                .plan_file
                .prepare_entry(
                    &broker.session.id,
                    "Execute accepted plan".into(),
                    Some(document),
                    1,
                )?
                .record;
            let (submitted, _, digest) = broker.plan_file.submit_document_revision(
                &broker.session.id,
                &plan.id,
                1,
                plan.document_version,
            )?;
            plan.document_version = submitted.version;
            plan.submitted_version = Some(submitted.version);
            plan.model_revision = 1;
            plan.accepted_revision = Some(1);
            plan.review_digest = Some(digest);
            plan.state = PlanState::Accepted;
            let acceptance = crate::plan::PlanLifecycleRecord {
                id: "accepted-fixture-revision".into(),
                plan_id: plan.id.clone(),
                session_id: broker.session.id.clone(),
                title: plan.title.clone(),
                anchor: None,
                kind: crate::plan::PlanLifecycleKind::Accepted,
                model_revision: plan.model_revision,
                user_revision: plan.user_revision,
                overall_comment: None,
                annotation: Vec::new(),
                question: None,
                answer: None,
                created_at_ms: 2,
            };
            let record: crate::plan::PlanExecutionRecord = serde_json::from_value(json!({
                "id":"execution", "session_id":broker.session.id, "plan_id":plan.id,
                "state":state, "phase":"resolve", "original_revision":1,"revision":1,
                "baseline_checkpoint":null,
                "generation":0, "lifecycle":[],"findings":[],
                "progress":crate::plan::execution::SemanticProgress::default(),
                "verification":[],"revision_history":[],"resume_after_review":false,
                "observed_source":{},"observed_document_version":0,"observed_check":[],
                "created_at_ms":1
            }))?;
            let previous = broker.task_controller.current()?;
            broker.task_controller.change_with_effects(
                &mut broker.store,
                previous.as_ref().map(|task| &task.revision),
                crate::task::TaskChange::Install(Box::new(crate::task::Task::execute(
                    "Execute accepted plan".into(),
                    record,
                    Default::default(),
                    1,
                )?)),
                crate::storage::TaskEffects {
                    plan: vec![plan],
                    lifecycle: vec![acceptance],
                    ..Default::default()
                },
                2,
            )?;
            let (sink, _stream) = publication::channel();
            let TurnTransaction::Admitting(mut admission) = broker.begin_foreground_dispatch(
                Request {
                    id: 1,
                    method: "session.prompt.submit".into(),
                    params: json!({"text":"Revert the draft edit"}),
                },
                sink,
            )?
            else {
                unreachable!()
            };
            let staged = broker.normalize_foreground_interaction(&mut admission)?;
            assert_eq!(
                staged.mode,
                PromptMode::ExecutePlan,
                "execution state {state}"
            );
        }
        Ok(())
    }

    /// A work request while a goal is paused receives the goal's status as context.
    #[test]
    fn user_message_during_a_paused_goal_names_the_paused_goal() -> Result<()> {
        let workspace = super::super::test::repository();
        let data = tempfile::tempdir()?;
        let mut broker =
            super::super::test::planning_question_broker(workspace.path(), data.path(), false);
        broker.checkpoint = None;
        let previous = broker.task_controller.current()?;
        let installed = broker
            .task_controller
            .change(
                &mut broker.store,
                previous.as_ref().map(|task| &task.revision),
                crate::task::TaskChange::Install(Box::new(crate::task::Task::goal(
                    "Ship the paused feature".into(),
                    Default::default(),
                    1,
                ))),
                2,
            )?
            .context("installed goal is missing")?;
        broker.task_controller.change(
            &mut broker.store,
            Some(&installed.revision),
            crate::task::TaskChange::Pause,
            3,
        )?;
        let (sink, _stream) = publication::channel();
        let TurnTransaction::Admitting(mut admission) = broker.begin_foreground_dispatch(
            Request {
                id: 1,
                method: "session.prompt.submit".into(),
                params: json!({"text":"Remove the obsolete migration inventory."}),
            },
            sink,
        )?
        else {
            unreachable!()
        };
        let staged = broker.normalize_foreground_interaction(&mut admission)?;
        assert_eq!(staged.mode, PromptMode::Chat);
        let request = broker.provider_request(staged.input, staged.mode)?;
        let sections = request.standing_sections();
        let rendered = forge_provider_api::forge::render(
            &forge_provider_api::forge::TurnContext {
                record: String::new(),
                permissions: None,
                aside: None,
                agent: None,
                task: sections.task.and_then(|task| task.pending(None)),
            },
            request.input.turn(),
            forge_provider_api::forge::ContextChannel::UserMessage,
        )
        .lead;
        assert!(
            rendered.contains(concat!(
                "<task kind=\"goal\" state=\"paused\">\n",
                "<objective>\nShip the paused feature\n</objective>\n",
                "</task>"
            )),
            "{rendered}"
        );
        Ok(())
    }

    /// The executor model affects one invocation and cannot replace ordinary or reloaded defaults.
    #[test]
    fn task_invocation_configuration_preserves_session_defaults_after_reload() -> Result<()> {
        let workspace = super::super::test::repository();
        let data = tempfile::tempdir()?;
        let mut broker =
            super::super::test::planning_question_broker(workspace.path(), data.path(), false);
        let before = broker.session.clone();
        let catalog = vec![crate::provider::ProviderModel {
            id: "task-executor".into(),
            label: None,
            reasoning: vec!["high".into()],
            service_tiers: vec![crate::provider::ServiceTier::Standard],
            default_reasoning: None,
            selected_reasoning: None,
            context_window: Vec::new(),
            default_context_window: None,
            selected_context_window: None,
            vision: false,
            description: None,
            is_default: true,
        }];
        let capability = crate::provider::ProviderCapability {
            model_selection: true,
            effort_selection: true,
            ..Default::default()
        };
        let model = crate::settings::ValidatedModelSelection::executor(
            &crate::session::PlanExecutor {
                enabled: true,
                model: Some("task-executor".into()),
                effort: Some("high".into()),
            },
            crate::provider::ServiceTier::Standard,
            &capability,
            &catalog,
        )?;
        let configuration = TaskInvocationConfiguration { model: Some(model) };
        let mut task = broker.provider_request(
            ProviderInput::from_user_text("task input"),
            PromptMode::Chat,
        )?;
        configuration.apply(&broker.session, &mut task);
        assert_eq!(task.model, "task-executor");
        assert_eq!(task.effort, "high");
        assert_eq!(task.approval_mode, before.approval_mode);
        let ordinary = broker.provider_request(
            ProviderInput::from_user_text("ordinary input"),
            PromptMode::Chat,
        )?;
        assert_eq!(ordinary.model, before.model);
        assert_eq!(ordinary.effort, before.effort);
        assert_eq!(ordinary.approval_mode, before.approval_mode);
        broker.save_session()?;
        let reloaded = broker
            .store
            .load_session(&before.id)?
            .context("saved session missing")?;
        assert_eq!(reloaded.model, before.model);
        assert_eq!(reloaded.resolved_model, before.resolved_model);
        assert_eq!(reloaded.effort, before.effort);
        assert_eq!(reloaded.approval_mode, before.approval_mode);
        assert_eq!(reloaded.service_tier, before.service_tier);
        assert_eq!(reloaded.context_window, before.context_window);
        Ok(())
    }
}
