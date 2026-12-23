//! Collect and settle exchange transitions from identified evidence inside the session owner.
use crate::session::provider::ScopeOwner;

use tokio::sync::OwnedSemaphorePermit;

use super::command::{CancelledInputPolicy, CommandFailure, CommandId, InputRevision};
use super::services::{ExecutionServices, GenerationGuard, StopResources};
use crate::session::provider::{ExchangeId, ProviderError};
use crate::session::state::{PriorFinalization, PriorFinalizationAction, SessionState};

/// Bound retained stop collection after its command already answered at the stop deadline.
///
/// Twenty seconds is the longest interrupt settlement grace any adapter allows (Claude's).
pub(super) const STOP_COLLECTION_BACKSTOP: std::time::Duration = std::time::Duration::from_secs(20);

/// Report the owner's actual foreground availability, without inspecting semaphore counts.
#[derive(Clone)]
pub(super) enum TurnStatus {
    /// An admitted foreground transaction still owns work or settlement.
    Running(crate::session::provider::InvocationScope),
    /// Owned host work has not admitted a provider invocation.
    Local,
    /// No foreground transaction owns work.
    Idle,
    /// Prior cleanup did not establish usable execution availability.
    Blocked,
}

/// Choose whether a configuration change must stop active checks.
#[derive(Clone, Copy)]
pub(super) enum CheckCollectionPolicy {
    /// Retain checks across an in-place change.
    Preserve,
    /// Collect checks before restarting the provider.
    Collect,
}

/// Describe the internal collection purpose; callers never enqueue a restart command.
#[derive(Clone, Copy)]
pub(super) enum StopIntent {
    /// Settle explicit user cancellation, including local work and optional draft restoration.
    Cancel(CancelledInputPolicy),
    /// Park affected root work for owner-controlled reconfiguration and replacement dispatch.
    Reconfigure { checks: CheckCollectionPolicy },
    /// Interrupt the active root turn for steering while its checks keep running.
    SteeringInterrupt,
    /// Restart the root after its tool work settled, preserving independently owned resources.
    WriteScope,
}

impl StopIntent {
    /// Get the label an exchange keeps once its turn is collected, or `None` to clear it.
    ///
    /// While the stopping command still runs, both intents keep the exchange labelled as
    /// stopping until that command settles it: a reconfiguration's command resumes, closes, or
    /// releases the parked exchange. A collection that arrives after its command already failed
    /// leaves no command to do so, so a reconfiguration clears the label then, while a
    /// cancellation stays visible until its host settlement ends.
    fn collected_status(self, command_running: bool) -> Option<super::ExchangeCollection> {
        match self {
            Self::Cancel(_) => Some(super::ExchangeCollection::Settling),
            Self::Reconfigure { .. } | Self::SteeringInterrupt | Self::WriteScope => {
                command_running.then_some(super::ExchangeCollection::Settling)
            }
        }
    }
    /// Get whether collection stops running checks.
    ///
    /// Checks run independently until Stop or a provider restart.
    fn collects_checks(self) -> bool {
        matches!(
            self,
            Self::Cancel(_)
                | Self::Reconfigure {
                    checks: CheckCollectionPolicy::Collect
                }
        )
    }

    /// Get retraction intent; internal reconfiguration never restores the user's draft.
    fn input(self) -> CancelledInputPolicy {
        match self {
            Self::Cancel(input) => input,
            Self::Reconfigure { .. } | Self::SteeringInterrupt | Self::WriteScope => {
                CancelledInputPolicy::Retain
            }
        }
    }
}

/// Preserve the exact postcondition of collection before the command's next domain stage.
pub(super) enum TransitionOutcome {
    /// Explicit cancellation settled its selected work.
    Cancelled,
    /// Root collection settled; only a continuation authorized before collection may be replaced.
    Reconfigured { exchange: Option<ExchangeId> },
}

/// Retain the exact invocation owner selected before asynchronous cancellation.
#[derive(Clone)]
struct InvocationCollection {
    engine: std::sync::Arc<crate::session::provider::session_execution::ThreadExecution>,
    scope: crate::session::provider::InvocationScope,
    input: forge_provider_api::operations::InterruptInput,
    collection: std::sync::Arc<
        std::sync::Mutex<Option<crate::session::provider::session_execution::ExchangeCollection>>,
    >,
    interrupt_attempt: std::sync::Arc<std::sync::OnceLock<InterruptAttempt>>,
}

/// Tie an overdue interrupt to the provider and time that authorized its native request.
struct InterruptAttempt {
    provider: std::sync::Arc<crate::session::provider::Provider>,
    progress: tokio::sync::watch::Sender<crate::session::provider::NativeInterrupt>,
}

/// Hold control admission until cancellation settles.
pub(super) struct ControlOwnership {
    control: Option<OwnedSemaphorePermit>,
}

/// Retain one command's internal collection purpose, scope, and asynchronous stage.
pub(super) struct ExchangeStop {
    id: TransitionIdentity,
    intent: StopIntent,
    stage: TransitionStage,
    generation: Option<GenerationGuard>,
    invocation: Option<InvocationCollection>,
    uncommitted: Option<TransitionEvent>,
    foreground_signals: std::collections::VecDeque<crate::session::state::ForegroundSignal>,
    reporting: TransitionReporting,
}

/// Report a stop whose native collection the backstop abandoned.
fn abandoned_collection(disposition: forge_provider_api::FailureDisposition) -> ProviderError {
    forge_provider_api::ProviderFailure::new(
        forge_provider_api::ProviderOperation::TurnInterrupt,
        forge_provider_api::ProviderFailureKind::Timeout,
    )
    .at_phase(forge_provider_api::ProviderPhase::Collection, disposition)
    .into()
}

impl ExchangeStop {
    /// Authorize a configured successor only after this exact reconfiguration has drained.
    pub(super) fn authorize_replacement(
        &self,
        selected: &ExchangeId,
    ) -> Result<Option<tokio::task::JoinHandle<Result<(), ProviderError>>>, TransitionFailure> {
        if matches!(self.intent, StopIntent::Cancel(_))
            || !matches!(self.stage, TransitionStage::Ready { .. })
        {
            return Err(TransitionFailure::Uncertain);
        }
        let Some(invocation) = self.invocation.clone() else {
            return Ok(None);
        };
        if &invocation.scope.exchange_id != selected {
            return Err(TransitionFailure::Rejected(CommandFailure::ExchangeChanged));
        }
        let collection = invocation
            .collection
            .lock()
            .map_err(|_| TransitionFailure::Uncertain)?
            .take()
            .ok_or(TransitionFailure::Uncertain)?;
        Ok(Some(tokio::spawn(async move {
            invocation.engine.resume_exchange(collection).await
        })))
    }

    /// Transfer ordered collection decisions to the owner-held foreground before reading native events.
    pub(super) fn take_collection_signal(
        &mut self,
    ) -> Option<crate::session::state::ForegroundSignal> {
        self.foreground_signals.pop_front()
    }

    /// Preserve cleanup uncertainty when either the command or its collection deadline expires.
    pub(super) fn report_collection_timeout(
        &mut self,
        session_state: &mut SessionState,
    ) -> Result<(), TransitionFailure> {
        if let Some(invocation) = &self.invocation {
            session_state
                .record_collection_timeout(&invocation.scope.exchange_id)
                .map_err(transition_failure)?;
            self.foreground_signals
                .push_back(crate::session::state::ForegroundSignal::CollectionTimedOut);
        }
        Ok(())
    }

    /// Transfer settled compatibility control into the next phase of the same internal operation.
    pub(super) fn take_control(&mut self) -> Option<OwnedSemaphorePermit> {
        match &mut self.stage {
            TransitionStage::Ready { _ownership } => _ownership.control.take(),
            TransitionStage::Acquiring(_)
            | TransitionStage::Preparing { .. }
            | TransitionStage::Collecting { .. }
            | TransitionStage::Draining { .. }
            | TransitionStage::Settling { .. }
            | TransitionStage::Uncertain { .. }
            | TransitionStage::Consumed => None,
        }
    }
    /// Start bounded ownership acquisition after the active command revision commits.
    pub(super) fn start(
        id: CommandId,
        intent: StopIntent,
        services: &ExecutionServices,
        generation: Option<GenerationGuard>,
        admitted_control: Option<OwnedSemaphorePermit>,
    ) -> Self {
        Self::start_at(
            id,
            intent,
            services,
            generation,
            admitted_control,
            tokio::time::Instant::now(),
        )
    }

    /// Preserve the active command admission boundary through every asynchronous phase.
    pub(super) fn start_at(
        id: CommandId,
        intent: StopIntent,
        services: &ExecutionServices,
        generation: Option<GenerationGuard>,
        admitted_control: Option<OwnedSemaphorePermit>,
        admitted_at: tokio::time::Instant,
    ) -> Self {
        Self::begin(
            TransitionIdentity::Command(id),
            intent,
            services,
            generation,
            admitted_control,
            admitted_at,
        )
    }

    /// Collect session work during owner shutdown without admitting a synthetic public command.
    pub(super) fn for_shutdown(services: &ExecutionServices) -> Self {
        Self::begin(
            TransitionIdentity::Shutdown(uuid::Uuid::new_v4()),
            StopIntent::Cancel(CancelledInputPolicy::Retain),
            services,
            None,
            None,
            tokio::time::Instant::now(),
        )
    }

    /// Prompt preparation collects the previous provider invocation. Commands and shutdown
    /// also collect the session's independently owned check processes.
    fn collect_checks(
        checks: &crate::session::checks::CheckSupervisor,
        collect: bool,
    ) -> crate::error::Result<Vec<String>> {
        if !collect {
            return Ok(Vec::new());
        }
        checks.cancel_active_for_collection()
    }

    /// Collect for an identified internal input without manufacturing a public command.
    pub(super) fn for_input(
        input: InputRevision,
        checks: CheckCollectionPolicy,
        services: &ExecutionServices,
        generation: Option<GenerationGuard>,
        admitted_control: Option<OwnedSemaphorePermit>,
    ) -> Self {
        Self::begin(
            TransitionIdentity::Input(input),
            StopIntent::Reconfigure { checks },
            services,
            generation,
            admitted_control,
            tokio::time::Instant::now(),
        )
    }

    /// Retain collection resources under the caller command or internal input that authorized them.
    fn begin(
        id: TransitionIdentity,
        intent: StopIntent,
        services: &ExecutionServices,
        generation: Option<GenerationGuard>,
        admitted_control: Option<OwnedSemaphorePermit>,
        admitted_at: tokio::time::Instant,
    ) -> Self {
        let reporting = TransitionReporting::new(&id, intent, admitted_at);
        let control = services.control.clone();
        let task = tokio::spawn(async move {
            let control = match admitted_control {
                Some(control) => Some(control),
                None if matches!(intent, StopIntent::SteeringInterrupt) => None,
                None => match control.acquire_owned().await {
                    Ok(control) => Some(control),
                    Err(_) => return Acquisition::Unavailable,
                },
            };
            let ownership = ControlOwnership { control };
            Acquisition::Ready(ownership)
        });
        Self {
            id,
            intent,
            stage: TransitionStage::Acquiring(task),
            generation,
            invocation: None,
            uncommitted: None,
            foreground_signals: std::collections::VecDeque::new(),
            reporting,
        }
    }

    /// Retain a yielded fact when storage failure prevents its normal owner transition.
    pub(super) fn retain_uncommitted(&mut self, event: TransitionEvent) {
        self.uncommitted = Some(event);
    }

    /// Await identified facts while the driver keeps processing native events and queued intent.
    pub(super) async fn next(&mut self, foreground: TurnStatus) -> TransitionEvent {
        let report_at = self.reporting.next_at();
        tokio::select! {
            biased;
            event = self.next_stage(foreground) => event,
            () = tokio::time::sleep_until(report_at) => self.reporting.event(),
        }
    }

    /// Prefer already available authoritative facts over an elapsed reporting boundary.
    async fn next_stage(&mut self, foreground: TurnStatus) -> TransitionEvent {
        match &mut self.stage {
            TransitionStage::Acquiring(task) => {
                TransitionEvent::Acquired(task.await.unwrap_or_else(Acquisition::ObservationLost))
            }
            TransitionStage::Collecting { task, .. } => TransitionEvent::Collected(
                task.await
                    .unwrap_or_else(|error| Err(collection_worker_failure(error))),
            ),
            TransitionStage::Draining { .. } => match foreground {
                TurnStatus::Running(_) | TurnStatus::Local => std::future::pending().await,
                TurnStatus::Idle => TransitionEvent::ForegroundSettled,
                TurnStatus::Blocked => TransitionEvent::ForegroundUnavailable,
            },
            TransitionStage::Settling { job, .. } => match job {
                SettlementJob::Advance => TransitionEvent::AdvanceSettlement,
                SettlementJob::Observation(task) => {
                    TransitionEvent::Observed(task.await.unwrap_or_else(|error| Err(error.into())))
                }
                SettlementJob::Initial(task) => TransitionEvent::Initial(
                    task.await
                        .unwrap_or_else(|error| Err(error.into()))
                        .map(Box::new),
                ),
                SettlementJob::Final(task) => TransitionEvent::Final(
                    task.await
                        .unwrap_or_else(|error| Err(error.into()))
                        .map(Box::new),
                ),
            },
            TransitionStage::Preparing { .. }
            | TransitionStage::Ready { .. }
            | TransitionStage::Uncertain { .. }
            | TransitionStage::Consumed => std::future::pending().await,
        }
    }

    /// Apply collection facts and select the next effect only under owner state ownership.
    pub(super) fn update(
        &mut self,
        event: TransitionEvent,
        foreground: TurnStatus,
        session_state: &mut SessionState,
        services: &ExecutionServices,
    ) -> Result<TransitionProgress, TransitionFailure> {
        match event {
            TransitionEvent::Acquired(Acquisition::Unavailable) => {
                self.stage = TransitionStage::Consumed;
                Err(TransitionFailure::Rejected(
                    CommandFailure::OwnershipUnavailable,
                ))
            }
            TransitionEvent::Acquired(Acquisition::ObservationLost(error)) => {
                self.stage = TransitionStage::Uncertain {
                    _ownership: ControlOwnership { control: None },
                };
                Err(TransitionFailure::UncertainProvider(
                    ProviderError::from_failure(
                        forge_provider_api::ProviderFailure::new(
                            forge_provider_api::ProviderOperation::TurnInterrupt,
                            forge_provider_api::ProviderFailureKind::Runtime,
                        ),
                        None,
                    )
                    .with_source(error),
                ))
            }
            TransitionEvent::Acquired(Acquisition::Ready(ownership)) => {
                self.stage = TransitionStage::Preparing { ownership };
                let view: crate::session::state::ExchangeControlView = session_state
                    .owner_control_view()
                    .map_err(transition_failure)?;
                let target = view.selection.filter(|_| {
                    !(view.waiting_for_deliverables
                        && matches!(self.id, TransitionIdentity::Shutdown(_)))
                });
                let input = match self.intent {
                    StopIntent::Cancel(_) => {
                        let command = match &self.id {
                            TransitionIdentity::Command(id) => Some(id.as_str()),
                            TransitionIdentity::Shutdown(_) => None,
                            TransitionIdentity::Input(_) => unreachable!(
                                "internal input collection never creates explicit cancellation"
                            ),
                        };
                        let notice_owners = session_state
                            .cancel_question_delivery()
                            .map_err(transition_failure)?;
                        services.publish_settled_task_notices(notice_owners);
                        Some(Box::new(
                            services
                                .input
                                .suspend(true, command)
                                .map_err(transition_failure)?,
                        ))
                    }
                    StopIntent::Reconfigure { .. }
                    | StopIntent::SteeringInterrupt
                    | StopIntent::WriteScope => None,
                };
                let checks = Self::collect_checks(
                    &services.checks,
                    !matches!(self.id, TransitionIdentity::Input(_))
                        && self.intent.collects_checks(),
                )
                .map_err(transition_failure)?;
                let TransitionStage::Preparing { ownership } =
                    std::mem::replace(&mut self.stage, TransitionStage::Consumed)
                else {
                    unreachable!("acquired control ownership was installed before preparation")
                };
                let scope = match &foreground {
                    TurnStatus::Running(scope) => Some(scope.clone()),
                    TurnStatus::Local | TurnStatus::Idle | TurnStatus::Blocked => {
                        view.steering_scope.clone()
                    }
                };
                self.invocation = scope
                    .map(|scope| {
                        let engine = session_state
                            .execution_registry()
                            .existing_owner(&scope.owner())
                            .map_err(|error| TransitionFailure::Domain(error.into()))?
                            .ok_or(TransitionFailure::Uncertain)?;
                        Ok::<_, TransitionFailure>(InvocationCollection {
                            engine,
                            scope,
                            input: forge_provider_api::operations::InterruptInput::Retain,
                            collection: Default::default(),
                            interrupt_attempt: Default::default(),
                        })
                    })
                    .transpose()?;
                let has_collection_work =
                    matches!(foreground, TurnStatus::Running(_) | TurnStatus::Local)
                        || self.invocation.is_some()
                        || !checks.is_empty();
                if has_collection_work {
                    self.foreground_signals.push_back(
                        crate::session::state::ForegroundSignal::CollectionStarted(
                            match self.intent {
                                StopIntent::Cancel(_) => {
                                    crate::session::state::ForegroundCollection::Cancel(
                                        self.intent.input(),
                                    )
                                }
                                StopIntent::Reconfigure { .. }
                                | StopIntent::SteeringInterrupt
                                | StopIntent::WriteScope => {
                                    crate::session::state::ForegroundCollection::Restart
                                }
                            },
                        ),
                    );
                    services.cancellation.block_submissions();
                    let resources = services.stop_resources();
                    let cancel_approvals = !matches!(self.intent, StopIntent::WriteScope);
                    let generation = self.generation.clone();
                    let invocation = self.invocation.clone();
                    let task = tokio::spawn(async move {
                        collect_resources(
                            &resources,
                            checks,
                            cancel_approvals,
                            generation,
                            invocation,
                        )
                        .await
                    });
                    self.stage = TransitionStage::Collecting {
                        target,
                        ownership,
                        task,
                    };
                } else {
                    self.stage = TransitionStage::Draining { target, ownership };
                }
                Ok(TransitionProgress::Waiting {
                    events: view.events,
                    input,
                })
            }
            TransitionEvent::Collected(Ok(())) => {
                if !matches!(self.stage, TransitionStage::Collecting { .. }) {
                    return Err(TransitionFailure::Uncertain);
                }
                let TransitionStage::Collecting {
                    target, ownership, ..
                } = std::mem::replace(&mut self.stage, TransitionStage::Consumed)
                else {
                    unreachable!(
                        "collection stage was validated before consuming its retained worker"
                    );
                };
                self.stage = TransitionStage::Draining {
                    target: target.clone(),
                    ownership,
                };
                let events = session_state
                    .owner_collection_completed(
                        target
                            .as_ref()
                            .map(crate::session::state::ExchangeControlSelection::id),
                        self.intent.collected_status(true),
                    )
                    .map_err(transition_failure)?;
                self.foreground_signals
                    .push_back(collection_completed_signal(
                        self.intent,
                        self.invocation.as_ref(),
                    ));
                Ok(TransitionProgress::Waiting {
                    events,
                    input: None,
                })
            }
            TransitionEvent::Collected(Err(error)) => {
                if !matches!(self.stage, TransitionStage::Collecting { .. }) {
                    return Err(TransitionFailure::Uncertain);
                }
                let TransitionStage::Collecting { ownership, .. } =
                    std::mem::replace(&mut self.stage, TransitionStage::Consumed)
                else {
                    unreachable!(
                        "collection stage was validated before consuming its retained worker"
                    );
                };
                self.stage = TransitionStage::Uncertain {
                    _ownership: ownership,
                };
                Err(TransitionFailure::UncertainProvider(error))
            }
            TransitionEvent::CollectionPending => {
                self.reporting.pending_published = true;
                let policy = self
                    .reporting
                    .policy
                    .expect("pending reports require a cleanup policy");
                let update = crate::session::state::publication::SessionUpdate::CleanupProgress {
                    operation_id: self.id.operation_id(),
                    policy,
                    progress: forge_provider_api::CleanupProgress::Pending,
                };
                let event = crate::session::state::publication::encode_session_event(
                    services.observer.session_id(),
                    &update,
                )
                .map_err(|error| TransitionFailure::Domain(error.into()))?;
                Ok(TransitionProgress::Waiting {
                    events: vec![event],
                    input: None,
                })
            }
            TransitionEvent::CollectionDeadline => {
                self.report_collection_timeout(session_state)?;
                Err(TransitionFailure::Overdue)
            }
            TransitionEvent::ForegroundUnavailable => Err(TransitionFailure::Uncertain),
            TransitionEvent::ForegroundSettled => {
                let target = match &self.stage {
                    TransitionStage::Draining { target, .. } => target.clone(),
                    _ => {
                        return Err(TransitionFailure::Uncertain);
                    }
                };
                services.cancellation.arm();
                if !matches!(self.intent, StopIntent::Cancel(_)) {
                    let view = session_state
                        .owner_control_view()
                        .map_err(transition_failure)?;
                    if target.is_some()
                        && view.selection.is_some()
                        && target
                            .as_ref()
                            .map(crate::session::state::ExchangeControlSelection::id)
                            != view
                                .selection
                                .as_ref()
                                .map(crate::session::state::ExchangeControlSelection::id)
                    {
                        return Err(TransitionFailure::Rejected(CommandFailure::ExchangeChanged));
                    }
                    let TransitionStage::Draining { ownership, .. } =
                        std::mem::replace(&mut self.stage, TransitionStage::Consumed)
                    else {
                        unreachable!("a collected transition retains its admission ownership")
                    };
                    self.stage = TransitionStage::Ready {
                        _ownership: ownership,
                    };
                    return Ok(TransitionProgress::Finished {
                        outcome: TransitionOutcome::Reconfigured {
                            exchange: target
                                .filter(|target| {
                                    view.selection
                                        .as_ref()
                                        .is_some_and(|selected| selected.id() == target.id())
                                })
                                .and_then(
                                    crate::session::state::ExchangeControlSelection::into_continuation,
                                ),
                        },
                        events: view.events,
                    });
                }
                let (prior, events) = session_state
                    .owner_cancel_local(
                        target
                            .as_ref()
                            .map(crate::session::state::ExchangeControlSelection::id),
                    )
                    .map_err(transition_failure)?;
                if prior.is_none() {
                    session_state
                        .owner_cancellation_outcome(
                            target
                                .as_ref()
                                .map(crate::session::state::ExchangeControlSelection::id),
                        )
                        .map_err(transition_failure)?;
                }
                let TransitionStage::Draining { ownership, .. } =
                    std::mem::replace(&mut self.stage, TransitionStage::Consumed)
                else {
                    unreachable!("local cancellation retained its ownership through commit")
                };
                match prior {
                    Some(prior) => {
                        self.stage = TransitionStage::Settling {
                            target,
                            ownership,
                            prior: Box::new(prior),
                            job: SettlementJob::Advance,
                        }
                    }
                    None => {
                        self.stage = TransitionStage::Ready {
                            _ownership: ownership,
                        };
                        return Ok(TransitionProgress::Finished {
                            outcome: TransitionOutcome::Cancelled,
                            events,
                        });
                    }
                }
                Ok(TransitionProgress::Waiting {
                    events,
                    input: None,
                })
            }
            event @ (TransitionEvent::AdvanceSettlement
            | TransitionEvent::Observed(_)
            | TransitionEvent::Initial(_)
            | TransitionEvent::Final(_)) => {
                let TransitionStage::Settling {
                    target, prior, job, ..
                } = &mut self.stage
                else {
                    return Err(TransitionFailure::Uncertain);
                };
                *job = SettlementJob::Advance;
                let mut events = Vec::new();
                let action = match event {
                    TransitionEvent::Initial(result) => session_state
                        .apply_prior_initial(prior, result.map(|checkpoint| *checkpoint))
                        .and_then(|()| {
                            session_state.advance_prior_finalization(prior, &mut events)
                        }),
                    TransitionEvent::Final(result) => session_state.apply_prior_final(
                        prior,
                        result.map(|result| *result),
                        &mut events,
                    ),
                    TransitionEvent::Observed(result) => result.and_then(|()| {
                        session_state.advance_prior_finalization(prior, &mut events)
                    }),
                    TransitionEvent::AdvanceSettlement => {
                        session_state.advance_prior_finalization(prior, &mut events)
                    }
                    TransitionEvent::Acquired(_)
                    | TransitionEvent::Collected(_)
                    | TransitionEvent::CollectionPending
                    | TransitionEvent::CollectionDeadline
                    | TransitionEvent::ForegroundSettled
                    | TransitionEvent::ForegroundUnavailable => {
                        unreachable!("settlement event was selected exhaustively")
                    }
                };
                let action = match action {
                    Ok(action) => action,
                    Err(error) => return Err(self.abandon_settlement(session_state, error)),
                };
                match action {
                    PriorFinalizationAction::Ready => {
                        session_state
                            .owner_cancellation_outcome(
                                target
                                    .as_ref()
                                    .map(crate::session::state::ExchangeControlSelection::id),
                            )
                            .map_err(transition_failure)?;
                        let TransitionStage::Settling { ownership, .. } =
                            std::mem::replace(&mut self.stage, TransitionStage::Consumed)
                        else {
                            unreachable!(
                                "settled cancellation retained its ownership through commit"
                            )
                        };
                        self.stage = TransitionStage::Ready {
                            _ownership: ownership,
                        };
                        Ok(TransitionProgress::Finished {
                            outcome: TransitionOutcome::Cancelled,
                            events,
                        })
                    }
                    PriorFinalizationAction::Wait(next) => {
                        *job = SettlementJob::Observation(tokio::spawn(next.run()));
                        Ok(TransitionProgress::Waiting {
                            events,
                            input: None,
                        })
                    }
                    PriorFinalizationAction::Initial(next) => {
                        *job = SettlementJob::Initial(tokio::spawn(next.run()));
                        Ok(TransitionProgress::Waiting {
                            events,
                            input: None,
                        })
                    }
                    PriorFinalizationAction::Final(next) => {
                        *job = SettlementJob::Final(tokio::spawn(next.run()));
                        Ok(TransitionProgress::Waiting {
                            events,
                            input: None,
                        })
                    }
                }
            }
        }
    }

    /// End a failed cancellation settlement and classify its failure for the command.
    ///
    /// The settlement holds the host-settlement fence of the exchange it finalizes. Leaving the
    /// fence after the failure made every later admission and cancel wait for a settlement that
    /// no owner would advance again.
    fn abandon_settlement(
        &mut self,
        session_state: &mut SessionState,
        error: crate::error::HarnessError,
    ) -> TransitionFailure {
        match self.stage.abandon_settlement(session_state, &error) {
            Ok(()) => transition_failure(error),
            Err(release) => TransitionFailure::Domain(error.context(release)),
        }
    }

    /// Transfer overdue collection without aborting native work or retaining a live resolver.
    pub(super) fn into_retained(self) -> RetainedTransition {
        RetainedTransition {
            stage: self.stage,
            intent: self.intent,
            collect_checks: !matches!(self.id, TransitionIdentity::Input(_))
                && self.intent.collects_checks(),
            jobs: Vec::new(),
            compaction_jobs: Vec::new(),
            compactions: Vec::new(),
            lost_compactions: Vec::new(),
            generation: self.generation,
            invocation: self.invocation,
            uncommitted: self.uncommitted,
            collection_backstop_expired: false,
        }
    }
}

/// Correlate shared collection with its actual owner rather than a fabricated command receipt.
#[derive(Clone)]
enum TransitionIdentity {
    Shutdown(uuid::Uuid),
    Command(CommandId),
    Input(InputRevision),
}

impl TransitionIdentity {
    fn operation_id(&self) -> String {
        match self {
            Self::Command(id) => id.as_str().into(),
            Self::Shutdown(id) => format!("owner-shutdown:{id}"),
            Self::Input(input) => {
                format!("input-preparation:{}:{}", input.id.as_str(), input.revision)
            }
        }
    }
}

/// Preserve cleanup resources after a failed or timed-out command observation.
pub(super) struct RetainedTransition {
    stage: TransitionStage,
    intent: StopIntent,
    collect_checks: bool,
    jobs: Vec<tokio::task::JoinHandle<Result<(), ProviderError>>>,
    generation: Option<GenerationGuard>,
    invocation: Option<InvocationCollection>,
    compaction_jobs: Vec<(
        super::command::ContextCompactionId,
        tokio::task::JoinHandle<crate::session::state::CompactionResult>,
    )>,
    compactions: Vec<crate::session::state::CompactionResult>,
    lost_compactions: Vec<super::command::ContextCompactionId>,
    uncommitted: Option<TransitionEvent>,
    collection_backstop_expired: bool,
}

impl RetainedTransition {
    /// Create recovery ownership for settings work that failed before exchange collection.
    pub(super) fn configuration(control: Option<OwnedSemaphorePermit>) -> Self {
        Self {
            stage: TransitionStage::Uncertain {
                _ownership: ControlOwnership { control },
            },
            intent: StopIntent::Reconfigure {
                checks: CheckCollectionPolicy::Preserve,
            },
            collect_checks: true,
            jobs: Vec::new(),
            compaction_jobs: Vec::new(),
            compactions: Vec::new(),
            lost_compactions: Vec::new(),
            generation: None,
            invocation: None,
            uncommitted: None,
            collection_backstop_expired: false,
        }
    }

    /// Retain settings I/O until its native lane has settled, even after a command timeout.
    pub(super) fn retain_job(&mut self, job: tokio::task::JoinHandle<Result<(), ProviderError>>) {
        self.jobs.push(job);
    }

    /// Wait for a worker whose result the retired owner can discard.
    pub(super) fn retain_worker<T: Send + 'static>(&mut self, worker: tokio::task::JoinHandle<T>) {
        self.retain_job(tokio::spawn(async move {
            worker
                .await
                .map(drop)
                .map_err(|_| ProviderError::MutationUnconfirmed)
        }));
    }

    /// Retain the actual compaction worker and the attempt whose history it must settle.
    pub(super) fn retain_compaction(
        &mut self,
        id: super::command::ContextCompactionId,
        task: tokio::task::JoinHandle<crate::session::state::CompactionResult>,
    ) {
        self.compaction_jobs.push((id, task));
    }

    /// Retain a completed native fact after its host commit could not be certified.
    pub(super) fn retain_compaction_result(
        &mut self,
        result: crate::session::state::CompactionResult,
    ) {
        self.compactions.push(result);
    }

    /// Retain the durable attempt whose worker result was lost.
    pub(super) fn retain_lost_compaction(&mut self, id: super::command::ContextCompactionId) {
        self.lost_compactions.push(id);
    }

    /// Commit late historical facts in the owner while preserving the command's already-recorded failure.
    pub(super) fn apply_compaction_facts(
        &mut self,
        session_state: &mut SessionState,
    ) -> Result<Vec<crate::session::state::publication::SessionUpdate>, TransitionFailure> {
        let mut updates = Vec::new();
        while let Some(result) = self.compactions.last() {
            let (delivery, _historical_failure, _provenance) = session_state
                .commit_owned_compaction(result.clone())
                .map_err(transition_failure)?;
            self.compactions.pop();
            updates.extend(delivery.into_updates());
        }
        while let Some(id) = self.lost_compactions.last() {
            let delivery = session_state
                .owner_compaction_observation_lost(id)
                .map_err(transition_failure)?;
            self.lost_compactions.pop();
            updates.extend(delivery.into_updates());
        }
        Ok(updates)
    }

    /// Exclude provider replacement until retained configuration work and cleanup settle.
    pub(super) fn retain_generation(&mut self, generation: Option<GenerationGuard>) {
        self.generation = generation;
    }

    /// Retire an overdue binding only while its native interrupt remains unconfirmed.
    pub(super) async fn collect(&mut self, services: &StopResources) -> Result<(), ProviderError> {
        let invocation = self.invocation.clone();
        let collected = {
            let collect = self.collect_native(services);
            tokio::pin!(collect);
            match tokio::time::timeout(STOP_COLLECTION_BACKSTOP, &mut collect).await {
                Ok(result) => Some(result),
                Err(_) => match native_interrupt_progress(invocation.as_ref()) {
                    Some(crate::session::provider::NativeInterrupt::Pending {
                        started_at, ..
                    }) => tokio::time::timeout_at(started_at + STOP_COLLECTION_BACKSTOP, collect)
                        .await
                        .ok(),
                    _ => None,
                },
            }
        };
        if let Some(result) = collected {
            return result;
        }
        self.collection_backstop_expired = true;
        let mut secondary = Vec::new();
        let disposition = match self.retire_overdue_interrupt(services).await {
            Ok(false) => return Err(ProviderError::MutationUnconfirmed),
            Ok(true) => forge_provider_api::FailureDisposition::Invalidated,
            Err(error) => {
                secondary.push(error);
                forge_provider_api::FailureDisposition::Uncertain
            }
        };
        match tokio::time::timeout(STOP_COLLECTION_BACKSTOP, self.collect_native(services)).await {
            Ok(Ok(())) => {}
            Ok(Err(error)) => secondary.push(error),
            Err(_) => secondary.push(abandoned_collection(disposition)),
        }
        let primary = abandoned_collection(disposition);
        if secondary.is_empty() {
            return Err(primary);
        }
        Err(ProviderError::Combined {
            primary: Box::new(primary),
            secondary,
        })
    }

    /// Get whether collection lacks host evidence after a confirmed native response.
    pub(super) fn host_collection_unconfirmed(&self) -> bool {
        match native_interrupt_progress(self.invocation.as_ref()) {
            Some(crate::session::provider::NativeInterrupt::Answered {
                result: Ok(()), ..
            }) => true,
            Some(crate::session::provider::NativeInterrupt::NotStarted) => {
                self.collection_backstop_expired
            }
            _ => false,
        }
    }

    async fn retire_overdue_interrupt(
        &self,
        services: &StopResources,
    ) -> Result<bool, ProviderError> {
        let Some(invocation) = &self.invocation else {
            return Ok(false);
        };
        let Some(attempt) = invocation.interrupt_attempt.get() else {
            return Ok(false);
        };
        let progress = attempt.progress.borrow().clone();
        let (scope, cause, message) = match progress {
            crate::session::provider::NativeInterrupt::Pending { scope, started_at }
                if started_at.elapsed() >= STOP_COLLECTION_BACKSTOP =>
            {
                (
                    scope,
                    "stop_interrupt_timeout",
                    format!(
                        "The provider did not answer the native interrupt within {} seconds.",
                        STOP_COLLECTION_BACKSTOP.as_secs()
                    ),
                )
            }
            crate::session::provider::NativeInterrupt::Answered {
                scope,
                result: Err(error),
            } if !crate::session::provider::interrupt_ownership_failure(&error) => (
                scope,
                "stop_interrupt_failed",
                format!("The provider failed the native interrupt. {error:#}"),
            ),
            crate::session::provider::NativeInterrupt::Answered {
                result: Err(error), ..
            } => {
                publish_retained_interrupt_failure(services, &error);
                return Ok(false);
            }
            _ => return Ok(false),
        };
        services.publications.stop_interrupt(
            &services.session_id,
            cause,
            &message,
            Some(crate::session::notification::Severity::Error),
        );
        // A shutdown transition might not hold the command's generation permit.
        let _generation = if self.generation.is_some() {
            None
        } else if let Ok(lease) = services.provider.lane.try_read() {
            Some(lease)
        } else {
            return Ok(false);
        };
        let same_provider = {
            let current = services.provider.snapshot();
            std::sync::Arc::ptr_eq(&attempt.provider, &current)
        };
        if !same_provider
            || scope.owner() != invocation.scope.owner()
            || scope.exchange_id != invocation.scope.exchange_id
            || !invocation
                .engine
                .active_invocation_scope()?
                .is_some_and(|active| active == scope)
        {
            return Ok(false);
        }
        attempt
            .provider
            .retire_interrupted_owner(&invocation.scope.owner(), &invocation.engine)
            .await?;
        Ok(true)
    }

    /// Collect an overdue native job while leaving lifecycle decisions with the driver.
    async fn collect_native(&mut self, services: &StopResources) -> Result<(), ProviderError> {
        let mut retained_errors = Vec::new();
        // A yielded join result has already consumed its handle; retain its evidence without awaiting it again.
        if let Some(event) = self.uncommitted.take() {
            match event {
                TransitionEvent::Acquired(acquired) => {
                    self.stage = match acquired {
                        Acquisition::Ready(ownership) => TransitionStage::Uncertain {
                            _ownership: ownership,
                        },
                        Acquisition::Unavailable => TransitionStage::Consumed,
                        Acquisition::ObservationLost(error) => {
                            retained_errors.push(collection_worker_failure(error));
                            TransitionStage::Uncertain {
                                _ownership: ControlOwnership { control: None },
                            }
                        }
                    };
                }
                TransitionEvent::Collected(result) => {
                    if let Err(error) = result {
                        retained_errors.push(error);
                    }
                    if let TransitionStage::Collecting {
                        target, ownership, ..
                    } = std::mem::replace(&mut self.stage, TransitionStage::Consumed)
                    {
                        self.stage = TransitionStage::Draining { target, ownership };
                    }
                }
                event @ (TransitionEvent::Observed(_)
                | TransitionEvent::Initial(_)
                | TransitionEvent::Final(_)) => {
                    if let TransitionStage::Settling { job, .. } = &mut self.stage {
                        *job = SettlementJob::Advance;
                    }
                    self.uncommitted = Some(event);
                }
                TransitionEvent::CollectionPending
                | TransitionEvent::CollectionDeadline
                | TransitionEvent::ForegroundSettled
                | TransitionEvent::ForegroundUnavailable
                | TransitionEvent::AdvanceSettlement => {}
            }
        }
        while let Some(job) = self.jobs.last_mut() {
            let observed = job.await;
            self.jobs.pop();
            match observed {
                Ok(Ok(())) => {}
                Ok(Err(error)) => retained_errors.push(error),
                Err(error) => retained_errors.push(collection_worker_failure(error)),
            }
        }
        while let Some((id, task)) = self.compaction_jobs.last_mut() {
            let result = task.await;
            let id = id.clone();
            self.compaction_jobs.pop();
            match result {
                Ok(result) => self.compactions.push(result),
                Err(error) => {
                    retained_errors.push(collection_worker_failure(error));
                    self.lost_compactions.push(id);
                }
            }
        }
        if let TransitionStage::Acquiring(task) = &mut self.stage {
            let acquired = match task.await {
                Ok(acquired) => acquired,
                Err(error) => Acquisition::ObservationLost(error),
            };
            self.stage = match acquired {
                Acquisition::Ready(ownership) => TransitionStage::Uncertain {
                    _ownership: ownership,
                },
                Acquisition::Unavailable => TransitionStage::Consumed,
                Acquisition::ObservationLost(error) => {
                    retained_errors.push(collection_worker_failure(error));
                    TransitionStage::Uncertain {
                        _ownership: ControlOwnership { control: None },
                    }
                }
            };
        }
        let collected = match &mut self.stage {
            TransitionStage::Collecting { task, .. } => {
                let result = match task.await {
                    Ok(result) => result,
                    Err(error) => Err(collection_worker_failure(error)),
                };
                let TransitionStage::Collecting {
                    target, ownership, ..
                } = std::mem::replace(&mut self.stage, TransitionStage::Consumed)
                else {
                    unreachable!(
                        "joined collection still retains its original target and ownership"
                    )
                };
                self.stage = TransitionStage::Draining { target, ownership };
                result
            }
            TransitionStage::Uncertain { .. }
            | TransitionStage::Draining { .. }
            | TransitionStage::Ready { .. }
            | TransitionStage::Preparing { .. }
            | TransitionStage::Settling { .. }
            | TransitionStage::Consumed => {
                match ExchangeStop::collect_checks(&services.checks, self.collect_checks) {
                    Ok(checks) => {
                        collect_resources(
                            services,
                            checks,
                            !matches!(self.intent, StopIntent::WriteScope),
                            self.generation.clone(),
                            self.invocation.clone(),
                        )
                        .await
                    }
                    Err(error) => Err(collection_failure(error)),
                }
            }
            TransitionStage::Acquiring(_) => unreachable!("acquisition has already been joined"),
        };
        if let Err(error) = collected {
            retained_errors.push(error);
        }
        let mut errors = retained_errors.into_iter();
        match errors.next() {
            None => Ok(()),
            Some(primary) => {
                let secondary = errors.collect::<Vec<_>>();
                if secondary.is_empty() {
                    Err(primary)
                } else {
                    Err(ProviderError::Combined {
                        primary: Box::new(primary),
                        secondary,
                    })
                }
            }
        }
    }

    /// Report actual retained collection to the same foreground reducer as normal completion.
    pub(super) fn collection_completed_signal(&self) -> crate::session::state::ForegroundSignal {
        collection_completed_signal(self.intent, self.invocation.as_ref())
    }

    /// Join already-started checkpoint/observation work after host interruption is requested.
    pub(super) async fn drain_host(&mut self) -> crate::error::Result<()> {
        // A yielded settlement result has already consumed its join handle.
        match self.uncommitted.take() {
            Some(TransitionEvent::Observed(result)) => return result,
            Some(TransitionEvent::Initial(result)) => return result.map(drop),
            Some(TransitionEvent::Final(result)) => return result.map(drop),
            other => self.uncommitted = other,
        }
        let TransitionStage::Settling { job, .. } = &mut self.stage else {
            return Ok(());
        };
        let result = match job {
            SettlementJob::Advance => return Ok(()),
            SettlementJob::Observation(task) => task.await,
            SettlementJob::Initial(task) => task.await.map(|result| result.map(drop)),
            SettlementJob::Final(task) => task.await.map(|result| result.map(drop)),
        };
        *job = SettlementJob::Advance;
        result?
    }

    /// Release the prior finalization of a settlement that its failed or overdue command left.
    ///
    /// Call this after `drain_host` joined the settlement's job. No owner advances a retained
    /// settlement again, so its host-settlement fence is released here and the exchange stays
    /// finalizing with the recorded error, for the next admission to retry.
    pub(super) fn abandon_settlement(
        &mut self,
        session_state: &mut SessionState,
    ) -> crate::error::Result<()> {
        self.stage.abandon_settlement(
            session_state,
            &crate::error::HarnessError::Rejected(
                "cancellation settlement ended before it finalized the exchange".to_owned(),
            ),
        )
    }

    /// Release control admission after all owned host jobs have joined.
    pub(super) fn release_legacy_control(&mut self) {
        self.generation.take();
        let ownership = match &mut self.stage {
            TransitionStage::Preparing { ownership }
            | TransitionStage::Collecting { ownership, .. }
            | TransitionStage::Draining { ownership, .. }
            | TransitionStage::Settling { ownership, .. }
            | TransitionStage::Uncertain {
                _ownership: ownership,
            }
            | TransitionStage::Ready {
                _ownership: ownership,
            } => ownership,
            TransitionStage::Acquiring(_) | TransitionStage::Consumed => return,
        };
        ownership.control.take();
    }

    /// Apply late collection evidence without rewriting the historical failed command result.
    pub(super) fn apply_collected(
        &self,
        session_state: &mut SessionState,
    ) -> Result<Vec<forge_protocol::message::SessionEvent>, TransitionFailure> {
        let target = match &self.stage {
            TransitionStage::Collecting { target, .. }
            | TransitionStage::Draining { target, .. }
            | TransitionStage::Settling { target, .. } => target.as_ref(),
            TransitionStage::Acquiring(_)
            | TransitionStage::Preparing { .. }
            | TransitionStage::Uncertain { .. }
            | TransitionStage::Ready { .. }
            | TransitionStage::Consumed => None,
        };
        let events = session_state
            .owner_collection_completed(
                target.map(crate::session::state::ExchangeControlSelection::id),
                self.intent.collected_status(false),
            )
            .map_err(transition_failure)?;
        Ok(events)
    }
}

/// Distinguish permission/collection waiting from committed cancellation completion.
pub(super) enum TransitionProgress {
    Waiting {
        events: Vec<forge_protocol::message::SessionEvent>,
        input: Option<Box<crate::session::input::InputUpdate>>,
    },
    Finished {
        outcome: TransitionOutcome,
        events: Vec<forge_protocol::message::SessionEvent>,
    },
}

/// Preserve collection uncertainty separately from a failure that is safe to record normally.
#[derive(Debug, thiserror::Error)]
pub(super) enum TransitionFailure {
    #[error(transparent)]
    Rejected(CommandFailure),
    #[error("native collection exceeded its deadline and remains owned")]
    Overdue,
    #[error("execution collection remains uncertain")]
    Uncertain,
    #[error("execution collection remains uncertain: {0}")]
    UncertainProvider(#[source] ProviderError),
    #[error("cancellation state could not be committed: {0}")]
    Domain(#[source] crate::error::HarnessError),
}

/// Carry one fact from a retained cancellation effect to the owner update step.
pub(super) enum TransitionEvent {
    /// Outcome of the identified compatibility ownership acquisition.
    Acquired(Acquisition),
    /// Completed native, approval, check collection attempt.
    Collected(Result<(), ProviderError>),
    /// Publish one nonterminal notice without releasing cleanup ownership.
    CollectionPending,
    /// The owned job remains retained after its observation deadline elapsed.
    CollectionDeadline,
    /// The driver has no remaining foreground transaction or prepared work.
    ForegroundSettled,
    /// Another failed collection already fenced foreground execution.
    ForegroundUnavailable,
    /// A local finalization stage is ready for the next owner update.
    AdvanceSettlement,
    /// An identified observation wait ended while checkpoint ownership stayed retained.
    Observed(crate::error::Result<()>),
    /// Initial checkpoint work ended without mutating session state in its worker.
    Initial(crate::error::Result<Box<crate::session::checkpoints::CheckpointRecord>>),
    /// Final checkpoint work ended without mutating session state in its worker.
    Final(crate::error::Result<Box<crate::session::state::FinalCheckpointResult>>),
}

/// Distinguish acquired resource guards from failed prerequisite collection.
pub(super) enum Acquisition {
    /// Compatibility control was acquired successfully.
    Ready(ControlOwnership),
    /// Control admission ended before collection began.
    Unavailable,
    /// The acquisition worker's result was lost.
    ObservationLost(tokio::task::JoinError),
}

/// Keep one command's response clock separate from the lifetime of its cleanup workers.
struct TransitionReporting {
    admitted_at: tokio::time::Instant,
    policy: Option<forge_provider_api::CleanupPolicy>,
    pending_published: bool,
}

impl TransitionReporting {
    /// Capture the operation policy once before any acquisition or collection work starts.
    fn new(id: &TransitionIdentity, intent: StopIntent, admitted_at: tokio::time::Instant) -> Self {
        let policy = match (id, intent) {
            (TransitionIdentity::Shutdown(_), _) => Some(forge_provider_api::CleanupPolicy::Close),
            (_, StopIntent::Cancel(_)) => Some(forge_provider_api::CleanupPolicy::Cancellation),
            (
                _,
                StopIntent::Reconfigure { .. }
                | StopIntent::SteeringInterrupt
                | StopIntent::WriteScope,
            ) => None,
        };
        Self {
            admitted_at,
            policy,
            pending_published: false,
        }
    }

    /// Get the original response boundary without resetting it at a phase transition.
    fn response_at(&self) -> tokio::time::Instant {
        self.admitted_at
            + self
                .policy
                .map_or(std::time::Duration::from_secs(30), |policy| {
                    policy.response_after()
                })
    }

    /// Get the next unpublished report while preserving the command's original deadline.
    fn next_at(&self) -> tokio::time::Instant {
        match self.policy {
            Some(policy) if !self.pending_published => self.admitted_at + policy.pending_after(),
            Some(_) | None => self.response_at(),
        }
    }

    /// Observe the elapsed reporting boundary without deciding native settlement.
    fn event(&self) -> TransitionEvent {
        if tokio::time::Instant::now() >= self.response_at() {
            return TransitionEvent::CollectionDeadline;
        }
        TransitionEvent::CollectionPending
    }
}

enum TransitionStage {
    Acquiring(tokio::task::JoinHandle<Acquisition>),
    Preparing {
        ownership: ControlOwnership,
    },
    Collecting {
        target: Option<crate::session::state::ExchangeControlSelection>,
        ownership: ControlOwnership,
        task: tokio::task::JoinHandle<Result<(), ProviderError>>,
    },
    Draining {
        target: Option<crate::session::state::ExchangeControlSelection>,
        ownership: ControlOwnership,
    },
    Settling {
        target: Option<crate::session::state::ExchangeControlSelection>,
        ownership: ControlOwnership,
        prior: Box<PriorFinalization>,
        job: SettlementJob,
    },
    Ready {
        _ownership: ControlOwnership,
    },
    Uncertain {
        _ownership: ControlOwnership,
    },
    Consumed,
}

impl TransitionStage {
    /// Release a settlement's prior finalization, keeping its ownership as uncertain evidence.
    ///
    /// Any other stage holds no finalization fence and is left unchanged.
    fn abandon_settlement(
        &mut self,
        session_state: &mut SessionState,
        error: &crate::error::HarnessError,
    ) -> crate::error::Result<()> {
        if !matches!(self, Self::Settling { .. }) {
            return Ok(());
        }
        let Self::Settling {
            ownership,
            mut prior,
            ..
        } = std::mem::replace(self, Self::Consumed)
        else {
            unreachable!("the settlement stage was matched above")
        };
        *self = Self::Uncertain {
            _ownership: ownership,
        };
        session_state.abort_prior_finalization(&mut prior, error)
    }
}

enum SettlementJob {
    Advance,
    Observation(tokio::task::JoinHandle<crate::error::Result<()>>),
    Initial(
        tokio::task::JoinHandle<
            crate::error::Result<crate::session::checkpoints::CheckpointRecord>,
        >,
    ),
    Final(
        tokio::task::JoinHandle<crate::error::Result<crate::session::state::FinalCheckpointResult>>,
    ),
}

impl TransitionEvent {
    /// Get the finite log label without exposing provider or caller payloads.
    pub(super) fn name(&self) -> &'static str {
        match self {
            Self::Acquired(_) => "ownership_acquired",
            Self::Collected(_) => "native_collected",
            Self::CollectionPending => "collection_pending",
            Self::CollectionDeadline => "collection_deadline",
            Self::ForegroundSettled => "foreground_settled",
            Self::ForegroundUnavailable => "foreground_unavailable",
            Self::AdvanceSettlement => "advance_settlement",
            Self::Observed(_) => "settlement_observed",
            Self::Initial(_) => "initial_checkpoint_collected",
            Self::Final(_) => "final_checkpoint_collected",
        }
    }
}

/// Carry exact native withdrawal evidence with the foreground collection outcome.
fn collection_completed_signal(
    intent: StopIntent,
    invocation: Option<&InvocationCollection>,
) -> crate::session::state::ForegroundSignal {
    let withdrawn = invocation.and_then(|invocation| {
        let proof = invocation.collection.lock().ok()?;
        proof.as_ref()?.withdrawn.clone()
    });
    let disposition = match intent {
        StopIntent::Cancel(_) => {
            crate::session::state::ForegroundCollection::Cancel(intent.input())
        }
        StopIntent::Reconfigure { .. } | StopIntent::SteeringInterrupt | StopIntent::WriteScope => {
            crate::session::state::ForegroundCollection::Restart
        }
    };
    crate::session::state::ForegroundSignal::CollectionCompleted(disposition, withdrawn)
}

fn native_interrupt_progress(
    invocation: Option<&InvocationCollection>,
) -> Option<crate::session::provider::NativeInterrupt> {
    let attempt = invocation?.interrupt_attempt.get()?;
    Some(attempt.progress.borrow().clone())
}

fn publish_retained_interrupt_failure(services: &StopResources, error: &ProviderError) {
    let (code, message) = if crate::session::provider::interrupt_ownership_failure(error) {
        (
            "stop_scope_unavailable",
            format!("Forge could not verify the native interrupt's invocation. {error:#}"),
        )
    } else {
        (
            "stop_interrupt_failed",
            format!("The provider failed the native interrupt. {error:#}"),
        )
    };
    services.publications.stop_interrupt(
        &services.session_id,
        code,
        &message,
        Some(crate::session::notification::Severity::Error),
    );
}

/// Collect native callbacks and the selected check without mutable session state access.
async fn collect_resources(
    services: &StopResources,
    check_ids: Vec<String>,
    cancel_approvals: bool,
    generation: Option<GenerationGuard>,
    invocation: Option<InvocationCollection>,
) -> Result<(), ProviderError> {
    let generation = match generation {
        Some(generation) => generation,
        None => GenerationGuard::observe(&services.provider).await,
    };
    let session = &services.session_id;
    let owner = crate::session::provider::ThreadOwner::root(session);
    let approvals = async {
        if cancel_approvals {
            services
                .permissions
                .cancel_owner(&owner, None)
                .await
                .map_err(collection_failure)
        } else {
            Ok(())
        }
    };
    let native = async {
        let Some(invocation) = &invocation else {
            return Ok(());
        };
        invocation
            .interrupt_attempt
            .get_or_init(|| InterruptAttempt {
                provider: generation.provider().clone(),
                progress: tokio::sync::watch::Sender::new(
                    crate::session::provider::NativeInterrupt::default(),
                ),
            });
        let attempt = invocation
            .interrupt_attempt
            .get()
            .expect("native progress installed");
        let collected = invocation
            .engine
            .collect_exchange(
                invocation.scope.clone(),
                invocation.input,
                Some(attempt.progress.clone()),
            )
            .await;
        if collected.is_err()
            && let crate::session::provider::NativeInterrupt::Answered {
                result: Err(error), ..
            } = &*attempt.progress.borrow()
        {
            publish_retained_interrupt_failure(services, error);
        }
        let collection = collected?;
        *invocation
            .collection
            .lock()
            .map_err(|_| ProviderError::MutationUnconfirmed)? = Some(collection);
        Ok(())
    };
    let checks = async {
        for check in check_ids {
            loop {
                let run = services.checks.status(&check, 60_000, true).await?;
                if run.state != crate::session::checks::CheckState::Running {
                    break;
                }
            }
        }
        Ok::<(), crate::error::HarnessError>(())
    };
    let (approvals, native, checks) = tokio::join!(approvals, native, checks);
    let mut errors = Vec::new();
    for outcome in [approvals, native, checks.map_err(collection_failure)] {
        if let Err(error) = outcome {
            errors.push(error);
        }
    }
    let Some(primary) = errors.pop() else {
        return Ok(());
    };
    if errors.is_empty() {
        return Err(primary);
    }
    Err(ProviderError::Combined {
        primary: Box::new(primary),
        secondary: errors,
    })
}

/// Normalize an existing host-effect error at the generic collection boundary.
fn collection_failure(error: crate::error::HarnessError) -> ProviderError {
    let error = crate::session::provider::lifecycle_error::classify(
        forge_provider_api::ProviderOperation::TurnInterrupt,
        error,
    );
    if let ProviderError::Failure {
        failure, message, ..
    } = error
    {
        return ProviderError::from_failure(
            failure.at_phase(
                forge_provider_api::ProviderPhase::Collection,
                forge_provider_api::FailureDisposition::Uncertain,
            ),
            message,
        );
    }
    error
}

/// Keep native observation loss distinct from an uncommitted host-state write.
fn transition_failure(error: crate::error::HarnessError) -> TransitionFailure {
    match error.into_kind() {
        crate::error::HarnessError::ProviderError(error) => {
            TransitionFailure::UncertainProvider(*error)
        }
        error => TransitionFailure::Domain(error),
    }
}

fn collection_worker_failure(error: tokio::task::JoinError) -> ProviderError {
    ProviderError::from_failure(
        forge_provider_api::ProviderFailure::new(
            forge_provider_api::ProviderOperation::TurnInterrupt,
            forge_provider_api::ProviderFailureKind::Runtime,
        ),
        None,
    )
    .with_source(error)
}
