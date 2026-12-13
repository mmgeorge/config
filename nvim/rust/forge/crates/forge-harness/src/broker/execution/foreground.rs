//! Own the foreground request phase and poll its resident transaction.

use super::admission::AdmissionPhase;
use crate::broker::*;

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
    Done(ForegroundResult),
    /// An internal, synchronous ownership transfer between dispatch phases.
    Transitioning,
}

impl TurnTransaction {
    /// Release a callback observer on failure while retaining its mutation evidence for recovery.
    pub(crate) fn fail_live_host_observer(
        &mut self,
        trace: &forge_trace::TraceStore,
        session: &str,
    ) {
        let transaction = match self {
            Self::Running { transaction, .. } | Self::Finalizing { transaction, .. } => transaction,
            Self::Admitting(_) | Self::Done(_) | Self::Transitioning => return,
        };
        transaction.fail_live_host_observer(trace, session);
    }

    /// Get the committed exchange still owned by this foreground.
    pub(crate) fn resident_exchange(&self) -> Option<&Exchange> {
        match self {
            Self::Running { transaction, .. } | Self::Finalizing { transaction, .. } => {
                Some(transaction.state.interaction.record())
            }
            Self::Admitting(_) | Self::Done(_) | Self::Transitioning => None,
        }
    }

    /// Get the exact submission prepared for a replacement foreground.
    pub(crate) fn prepared_submission(
        &self,
    ) -> Option<&Arc<crate::provider::submission::Submission>> {
        let Self::Admitting(admission) = self else {
            return None;
        };
        admission
            .staged_interaction
            .as_ref()
            .map(|staged| &staged.submission)
    }

    /// Capture the current wait using only state owned by the exchange driver.
    pub(crate) fn wait_details(&self) -> TurnWaitDetails {
        match self {
            Self::Admitting(admission) => {
                let staged = admission.staged_interaction.as_ref();
                TurnWaitDetails {
                    exchange_id: staged.map(|staged| staged.exchange.id.clone()),
                    admission_phase: Some(admission.phase()),
                    collection_requested: admission.owner_collection_requested(),
                    ..TurnWaitDetails::default()
                }
            }
            Self::Running { transaction, .. } | Self::Finalizing { transaction, .. } => {
                // Describe the turn this foreground is running. An earlier completed turn of the
                // same exchange says nothing about whether the pending one has finished.
                let pending = &transaction.state.scope.turn_id;
                TurnWaitDetails {
                    exchange_id: Some(transaction.state.interaction.record().id.clone()),
                    turn_id: Some(pending.clone()),
                    finalization_phase: transaction.finalization.as_ref().map(|work| work.phase()),
                    native_open: transaction.native_open,
                    native_completion_observed: transaction
                        .state
                        .interaction
                        .record()
                        .turn
                        .iter()
                        .any(|turn| {
                            turn.provider().scope.turn_id == *pending && turn.completed().is_some()
                        }),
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
            Self::Admitting(admission) => admission.owner_collection_requested(),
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
            Self::Admitting(_) => return Ok(None),
            Self::Done(_) | Self::Transitioning => return Ok(None),
        };
        let scope = transaction
            .engine
            .active_invocation_scope()?
            .unwrap_or_else(|| transaction.state.scope.clone());
        if scope.owner() != transaction.state.scope.owner()
            || scope.exchange_id != transaction.state.scope.exchange_id
        {
            return Err(ProviderError::from(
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
        if !record.belongs_to_queue() || record.task_receipt.is_some() {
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
            .filter(|_| record.belongs_to_queue() && record.task_receipt.is_none()))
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
                                crate::provider::submission::SendAttemptState::Prepared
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
                    // start, so output counts, but only this invocation's own output: a replayed
                    // or continued turn inherits the exchange's earlier output.
                    Ok(Some(_))
                        if matches!(self, Self::Running { .. })
                            && self.invocation_scope().ok().flatten().is_none_or(|scope| {
                                transaction
                                    .state
                                    .runtime
                                    .as_ref()
                                    .is_some_and(|runtime| runtime.invocation_output_free(&scope))
                                    && !transaction
                                        .state
                                        .interaction
                                        .record()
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
        !transaction
            .state
            .interaction
            .record()
            .turn
            .iter()
            .any(|turn| {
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
        admission.set_attachments(attachments)
    }

    /// Poll the owned phase without retaining the broker lock.
    pub(crate) async fn next(&mut self) -> Result<ForegroundSignal> {
        match self {
            Self::Admitting(admission) => admission.next().await,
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
                    && transaction.finalization.as_ref().is_some_and(|finalization| {
                        finalization.phase() == execution::settlement::FinalizationPhase::WaitingBackgroundTerminal
                    })
                    && !transaction.session_events.has_pending()?
                    && transaction.finalization.as_mut().is_some_and(|finalization| {
                        finalization.take_background_close(transaction.state.interaction.record())
                    })
                {
                    Ok(ForegroundSignal::PublicationDrained)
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

/// Owner-local metadata for diagnosing admission, native, and settlement waits.
#[derive(Default, Eq, PartialEq, serde::Serialize)]
pub(crate) struct TurnWaitDetails {
    exchange_id: Option<String>,
    turn_id: Option<forge_provider_api::TurnId>,
    admission_phase: Option<AdmissionPhase>,
    finalization_phase: Option<execution::settlement::FinalizationPhase>,
    native_open: bool,
    native_completion_observed: bool,
    native_result_parked: bool,
    collection_requested: bool,
    pending_observations: usize,
    observation_publication_in_flight: bool,
}

/// Own the mutable exchange and its runtime while the service waits for provider work.
pub(crate) struct OwnedForegroundTransaction {
    pub(in crate::broker) scope: crate::provider::InvocationScope,
    pub(in crate::broker) pending_message_ids: Arc<[String]>,
    pub(in crate::broker) interaction: crate::broker::ActiveExchange,
    pub(in crate::broker) runtime: Option<ExchangeRuntime>,
}

/// Own all resources polled during one foreground request outside the broker lock.
pub(crate) struct ForegroundTransaction {
    /// Keep the live todo read and its rows with this foreground alone.
    pub(in crate::broker) todos: Option<todos::TodoRefresh>,
    pub(crate) live_host_receiver: tokio::sync::mpsc::Receiver<crate::provider::LiveHostEffect>,
    pub(crate) live_host: Option<live_host_effect::LiveHostState>,
    pub(crate) state: OwnedForegroundTransaction,
    pub(crate) request: ProviderRequest,
    pub(crate) mode: PromptMode,
    pub(crate) settlement: Arc<crate::provider::session_execution::SettlementCell>,
    pub(crate) dispatched_task_permit: Option<crate::task::TaskPermit>,
    pub(crate) dispatched_execution_id: Option<String>,
    pub(crate) dispatched_entry_id: Option<crate::task::TaskInputId>,
    pub(crate) _repository_lease: crate::tools::repository::RepositoryToolLease,
    pub(crate) _inspection_lease: crate::tools::session::InspectionLease,
    pub(crate) _lsp_lease: crate::tools::lsp::LspLease,
    pub(crate) native: ForegroundWait<ProviderAttempt>,
    pub(crate) native_open: bool,
    pub(crate) collection: Option<ForegroundCollection>,
    pub(crate) provider_event_sink: HarnessEventSink,
    pub(crate) engine: Arc<crate::provider::session_execution::SessionExecution>,
    pub(crate) steering: ProviderSteering,
    pub(crate) agent_revision: tokio::sync::watch::Receiver<u64>,
    pub(crate) agent_foreground_claim: Option<crate::agent::AgentForegroundClaim>,
    pub(crate) question_changes: tokio::sync::watch::Receiver<u64>,
    pub(crate) execution_receiver:
        tokio::sync::mpsc::Receiver<crate::plan::execution::ExecutionControl>,
    pub(in crate::broker) pending_execution_phase:
        Option<Box<plan_execution::PendingExecutionPhase>>,
    pub(crate) task_authority: Option<crate::tools::TaskAuthority>,
    pub(crate) agent_command_active: bool,
    pub(crate) pending_agent_launch: std::collections::VecDeque<PendingAgentLaunch>,
    pub(crate) pending_agent_reply:
        Option<(tokio::sync::oneshot::Sender<Result<AgentReply>>, AgentReply)>,
    pub(in crate::broker) user_publication: Option<Arc<tokio::sync::Notify>>,
    pub(crate) session_events: Arc<crate::provider::session_execution::SessionObservationInbox>,
    pub(crate) delivery_sink: Option<publication::SessionUpdateSink>,
    pub(crate) scan_interval: tokio::time::Interval,
    pub(crate) execution_id: Option<String>,
    pub(crate) question_enabled: bool,
    pub(crate) question_stop_pending: bool,
    pub(crate) question_override: Option<ProviderCompletion>,
    pub(crate) pending_native_ready: Option<Result<ProviderCompletion, ProviderError>>,
    /// Holds a deferred root result while unsettled children own the exchange. Only child
    /// activity, user input, or collection re-exposes it; immediate re-exposure spun the owner.
    pub(crate) native_ready_parked: bool,
    /// Holds a deferred root result while a cancellation collects this exchange's children.
    /// Only child activity re-exposes it, because the collection itself is already under way.
    pub(crate) native_ready_awaits_children: bool,
    /// Records that a collection began while this turn's result was parked for its children.
    /// The parked flag and the wait projection both clear as the collection settles those
    /// children, so neither still says what the collection met when the result wakes.
    pub(crate) collection_met_parked_result: bool,
    pub(crate) withdrawn_input: Option<forge_provider_api::CoveredInput>,
    pub(crate) retraction_boundary: Option<(
        crate::provider::InvocationScope,
        forge_provider_api::CheckpointId,
    )>,
    pub(crate) scan_enabled: bool,
    pub(crate) execution_open: bool,
    pub(crate) _agent_lease: crate::agent::AgentToolLease,
    pub(crate) _check_lease: crate::checks::CheckToolLease,
    pub(crate) pending_session_observations: std::collections::VecDeque<OwnerObservation>,
    /// Keeps the session-wide intake off `session_events` while this foreground consumes it,
    /// so the inbox has one consumer and a native child's events apply in native order.
    pub(crate) inbox_claim: Option<crate::provider::session_execution::SessionInboxClaim>,
    pub(crate) observation_publication_in_flight: bool,
    pub(crate) finalization: Option<Box<execution::settlement::ForegroundFinalization>>,
    pub(crate) failure_cleanup_active: bool,
    pub(crate) failure_inbox_open: bool,
    /// Whether failure settlement is collecting this exchange's children, so child commands
    /// must keep waking the owner after its ordinary signal sources closed.
    pub(crate) failure_child_collection: bool,
    pub(crate) failure: Option<execution::failure::ForegroundFailure>,
    pub(crate) failure_secondary: Vec<String>,
}

impl ForegroundTransaction {
    /// Resolve callback waiters before collecting their native invocation, retaining durable effects.
    pub(crate) fn fail_live_host_observer(
        &mut self,
        trace: &forge_trace::TraceStore,
        session: &str,
    ) {
        if let Some(live) = self.live_host.as_mut() {
            live.fail_observer(trace, session);
        }
        self.live_host_receiver.close();
        while let Ok(request) = self.live_host_receiver.try_recv() {
            trace.record(
                session,
                "host_effect.lifecycle",
                HostEffectTrace {
                    scope: &request.scope,
                    call_id: &request.call_id,
                    batch_revision: request.batch.revision,
                    stage: "rejected",
                    outcome: "retired",
                },
            );
            request.reject(ProviderError::Cancelled);
        }
    }

    /// Keep periodic observations out of collection, review, and phase settlement.
    pub(in crate::broker) fn plan_scan_hold(&self) -> Option<plan_execution::ScanDiscard> {
        if self.pending_execution_phase.is_some() {
            Some(plan_execution::ScanDiscard::PhasePending)
        } else if self.collection.is_some() {
            Some(plan_execution::ScanDiscard::Collecting)
        } else if !self.native_open
            || self.finalization.is_some()
            || self.pending_native_ready.is_some()
        {
            Some(plan_execution::ScanDiscard::TurnFinishing)
        } else {
            None
        }
    }

    /// Reject later steering once native completion has been observed or retained.
    pub(crate) fn accepts_steering(&self) -> bool {
        self.native_open && self.pending_native_ready.is_none()
    }

    /// Close native polling when the broker consumes a result that collection may have queued first.
    pub(crate) fn acknowledge_native_result(&mut self) {
        self.native.acknowledge_result();
        self.native_open = self.native.has_dispatched_task();
    }

    /// Wait for one source without retaining the broker or presentation lock.
    pub(crate) async fn next(&mut self) -> Result<ForegroundSignal> {
        loop {
            if self.failure_cleanup_active {
                // Retained events wait for their preceding publication's acknowledgment.
                // Re-selecting a ready failed inbox would starve that publication's job.
                if !self.observation_publication_in_flight
                    && !self.pending_session_observations.is_empty()
                {
                    return Ok(ForegroundSignal::SessionObservationsReady);
                }
                tokio::select! {
                    checkpoint = async {
                        match self.state.runtime.as_mut().and_then(|runtime| runtime.checkpoint.as_mut()) {
                            Some(task) => (&mut task.0).await.context("checkpoint worker failed").and_then(|result| result.map_err(anyhow::Error::new)),
                            None => std::future::pending().await,
                        }
                    } => return Ok(ForegroundSignal::Checkpoint(checkpoint)),
                    event = self.native.events.recv(), if self.native.stream_open && !self.observation_publication_in_flight && self.pending_session_observations.len() < forge_protocol::MAX_PENDING_FRAMES => match event {
                        Ok(Some(event)) => return Ok(ForegroundSignal::Native(NativeForegroundSignal::ProviderEvent(event))),
                        Ok(None) => { self.native.stream_open = false; continue; }
                        Err(error) => { self.native.stream_open = false; return Ok(ForegroundSignal::EffectFailed(error.into())); }
                    },
                    ready = self.session_events.notified(), if self.failure_inbox_open && !self.observation_publication_in_flight && self.pending_session_observations.len() < forge_protocol::MAX_PENDING_FRAMES => match ready {
                        Ok(()) => return Ok(ForegroundSignal::SessionObservationsReady),
                        Err(_) => { self.failure_inbox_open = false; self.inbox_claim = None; continue; }
                    },
                    changed = self.agent_revision.changed(), if self.failure_child_collection && !self.agent_command_active => {
                        changed.context("agent coordinator closed during failure settlement")?;
                        return Ok(ForegroundSignal::AgentChanged);
                    }
                    else => std::future::pending::<()>().await,
                }
                continue;
            }
            if !self.observation_publication_in_flight
                && !self.pending_session_observations.is_empty()
            {
                return Ok(ForegroundSignal::SessionObservationsReady);
            }
            if !self.observation_publication_in_flight
                && !self.question_stop_pending
                && self.steering.pending_deliveries.is_empty()
                && self.pending_native_ready.is_some()
                && !(self.native_ready_parked && self.collection.is_none())
                && !self.native_ready_awaits_children
            {
                // A bounded staging window is not the entire accepted observation prefix.
                // Recheck both upstream owners before exposing a deferred native result.
                if let Some(event) = self.native.events.try_next()? {
                    self.pending_session_observations.push_back(event);
                    return Ok(ForegroundSignal::SessionObservationsReady);
                }
                if self.session_events.has_pending()? {
                    return Ok(ForegroundSignal::SessionObservationsReady);
                }
                let ready = self.pending_native_ready.take().expect(
                    "deferred native result was checked before draining its observation prefix",
                );
                return Ok(ForegroundSignal::Native(
                    NativeForegroundSignal::NativeReady(ProviderAttempt::Ready(Box::new(ready))),
                ));
            }
            let cancellation = self.native.cancellation.clone();
            let watchdog = self.native.watchdog.clone();
            tokio::select! {
                biased;
                request = self.live_host_receiver.recv(), if self.live_host.is_none() && !self.live_host_receiver.is_closed() => {
                    if let Some(request) = request { return Ok(ForegroundSignal::LiveHost(Box::new(request))); }
                }
                () = self.steering.pending_deliveries.changed.notified(), if self.pending_native_ready.is_some() => continue,
                () = cancellation.cancelled(), if self.collection.is_none() => return Ok(ForegroundSignal::Native(NativeForegroundSignal::Cancelled)),
                expired = watchdog.expired(), if self.collection.is_none() => {
                    return Ok(ForegroundSignal::Native(NativeForegroundSignal::ToolExpired(expired?.context("tool watchdog ended during foreground execution")?)));
                }
                changed = self.question_changes.changed(), if self.question_enabled => {
                    changed.context("question controller closed during execution")?;
                    return Ok(ForegroundSignal::QuestionChanged);
                }
                checkpoint = async {
                    match self.state.runtime.as_mut().and_then(|runtime| runtime.checkpoint.as_mut()) {
                        Some(task) => (&mut task.0).await.context("checkpoint worker failed").and_then(|result| result.map_err(anyhow::Error::new)),
                        None => std::future::pending().await,
                    }
                } => return Ok(ForegroundSignal::Checkpoint(checkpoint)),
                () = async {
                    if let Some(publication) = &self.user_publication {
                        publication.notified().await;
                    }
                }, if self.user_publication.is_some() => {
                    self.user_publication = None;
                    continue;
                }
                input = self.steering.active.receive(), if self.user_publication.is_none() && self.steering.deferred.is_empty() && (self.pending_native_ready.is_none() || self.native_ready_parked) => {
                    let input = input.context("parent input receiver closed")?;
                    if self.native_ready_parked {
                        // New user input resumes a parent that waits for its children.
                        self.steering.deferred.push_back(input);
                        self.native_ready_parked = false;
                        continue;
                    }
                    return Ok(ForegroundSignal::UserInput(input));
                }
                changed = self.agent_revision.changed(), if !self.agent_command_active => {
                    changed.context("agent coordinator closed during root execution")?;
                    self.native_ready_parked = false;
                    self.native_ready_awaits_children = false;
                    return Ok(ForegroundSignal::AgentChanged);
                }
                control = self.execution_receiver.recv(), if self.execution_open => match control {
                    Some(control) => return Ok(ForegroundSignal::ExecutionControl(control)),
                    None => self.execution_open = false,
                },
                _ = self.scan_interval.tick(), if self.scan_enabled && self.plan_scan_hold().is_none() => return Ok(ForegroundSignal::PlanScan),
                () = todos::read(&mut self.todos), if !self.observation_publication_in_flight => return Ok(ForegroundSignal::TodosRead),
                native = async {
                    if self.collection.is_some() { self.native.next_collected().await } else { self.native.next().await }
                }, if self.native_open && !self.observation_publication_in_flight && self.pending_session_observations.len() < forge_protocol::MAX_PENDING_FRAMES => {
                    let native = native?;
                    if matches!(&native, NativeForegroundSignal::NativeReady(_)) { self.native_open = false; }
                    return Ok(ForegroundSignal::Native(native));
                },
                ready = self.session_events.notified(), if !self.observation_publication_in_flight && self.pending_session_observations.len() < forge_protocol::MAX_PENDING_FRAMES => { ready?; return Ok(ForegroundSignal::SessionObservationsReady); }
                error = publication::failed(self.delivery_sink.as_ref()) => return Ok(ForegroundSignal::PublicationFailed(error)),
            }
        }
    }
}

impl HarnessBroker {
    /// Extract only a fully settled foreground response.
    pub(crate) fn finish_foreground(
        &mut self,
        dispatch: TurnTransaction,
    ) -> Result<ForegroundResult> {
        match dispatch {
            TurnTransaction::Done(result) => Ok(result),
            _ => anyhow::bail!("foreground dispatch has not settled"),
        }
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
            RequestStarted {
                request_id: request.id,
                method: &request.method,
            },
        );
        self.record_plan_trace(
            "request_received",
            RequestStarted {
                request_id: request.id,
                method: &request.method,
            },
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
                RequestFailed {
                    request_id: id,
                    code: &failure.code,
                },
            );
            self.trace.record(
                &self.session.id,
                "lua.rpc.failed",
                RequestFailed {
                    request_id: id,
                    code: &failure.code,
                },
            );
        } else {
            self.trace.record(
                &self.session.id,
                "lua.rpc.completed",
                RequestCompleted { request_id: id },
            );
            self.record_plan_trace(
                "request_succeeded",
                RequestPublication {
                    request_id: id,
                    event_count: result.event.len(),
                },
            );
        }
    }

    pub(crate) fn trace_foreground_error(&self, id: u64, error: &anyhow::Error) {
        if error.is::<TurnRetracted>() {
            return;
        }
        let code = crate::broker::request_failure_code(error);
        self.record_plan_trace(
            "request_failed",
            RequestFailed {
                request_id: id,
                code,
            },
        );
        self.trace.record(
            &self.session.id,
            "lua.rpc.failed",
            RequestFailed {
                request_id: id,
                code,
            },
        );
    }
}
