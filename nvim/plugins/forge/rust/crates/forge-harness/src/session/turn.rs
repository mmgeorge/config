//! Run a foreground turn from input selection through the final provider reply.

pub(super) mod start;
pub(super) mod cancellation;
mod provider_call;
mod provider_reply;
pub(super) mod failure;
mod running;
pub(super) mod task_progress;
mod local;
pub(super) mod plan_submission;
mod settlement;
mod step;
pub(super) mod undo;
mod opening_checkpoint;

use super::*;

pub(crate) use start::TurnStart;
pub(crate) use failure::TurnExecutionError;
pub(crate) use running::{
    SendStage, RunningTurn, TurnContext, ForegroundTurn, TurnPhase,
};
use running::TurnTask;
use provider_call::{ProviderCall, ProviderSubmission};
use crate::session::provider::retry::{PendingContinuation, ProviderAttempt};

pub(crate) struct ProviderSteering {
    pub(crate) active: crate::session::provider::ActiveSteering,
    pub(crate) deferred: std::collections::VecDeque<crate::session::provider::SteerCommand>,
    pub(crate) pending: Arc<PendingSteering>,
    pub(crate) refresh_readiness: bool,
}

impl ProviderSteering {
    /// Drop unsent inputs before restarting the provider. Their senders can then requeue them
    /// without waiting for the stopped turn to be dropped.
    pub(crate) fn discard_unsent(&mut self) {
        self.active.retire();
        self.deferred.clear();
        while self.active.try_receive().is_some() {}
    }
}

/// Count steering requests until the session applies their results or drops them.
#[derive(Default)]
pub(crate) struct PendingSteering {
    count: std::sync::atomic::AtomicUsize,
    changed: tokio::sync::Notify,
}

impl PendingSteering {
    /// Hold the turn open until the request finishes.
    fn retain(self: &Arc<Self>) -> SteeringGuard {
        self.count.fetch_add(1, Ordering::AcqRel);
        SteeringGuard {
            pending: self.clone(),
            publication: None,
        }
    }

    /// Check whether all steering requests have finished.
    fn is_empty(&self) -> bool {
        self.count.load(Ordering::Acquire) == 0
    }
}

/// Release a request even if its task never ran.
pub(crate) struct SteeringGuard {
    pending: Arc<PendingSteering>,
    publication: Option<Arc<tokio::sync::Notify>>,
}

impl Drop for SteeringGuard {
    fn drop(&mut self) {
        if let Some(publication) = &self.publication {
            publication.notify_one();
        }
        self.pending.count.fetch_sub(1, Ordering::AcqRel);
        self.pending.changed.notify_one();
    }
}

/// Distinguish cancellation from a restart even after the provider stops.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum ForegroundCollection {
    Cancel(crate::session::command::CancelledInputPolicy),
    Restart,
}

/// Describe a single owned foreground wait result for a short session state step.
pub(crate) enum ForegroundSignal {
    /// Apply a live todo read under the foreground's serialized state lock.
    TodosRead,
    ToolCallback(Box<crate::session::provider::CallbackRequest>),
    CollectionStarted(ForegroundCollection),
    /// The command response timed out; native cleanup retains ownership.
    CollectionTimedOut,
    CollectionCompleted(
        ForegroundCollection,
        Option<forge_provider_api::CoveredInput>,
    ),
    /// Restart the provider when it cannot confirm that the turn stopped.
    CollectionFailed,
    OpeningCheckpoint(Box<opening_checkpoint::OpeningCheckpoint>),
    StartRequested,
    InputStaged,
    ApplyTurnReport,
    PublicationDrained,
    QuestionCatalog(Result<provider_settings::ModelCatalogResult>),
    ThreadOpened(Result<Arc<crate::session::provider::threads::ThreadHandle>>),
    Cancelled,
    ProviderEvent(QueueItem),
    ProviderReady,
    QuestionChanged,
    QuestionStopped(Box<Result<TurnReport>>),
    Checkpoint(Result<crate::session::checkpoints::CheckpointRecord>),
    UserInput(crate::session::provider::SteerCommand),
    ExecutionControl(crate::session::plan_execution::ExecutionControl),
    ExecutionControlEvidence {
        response: tokio::sync::oneshot::Sender<Result<ExecutionControlReply>>,
        result: Box<Result<plan_execution::ExecutionControlEvidence>>,
    },
    PlanScan,
    PlanScanned(Box<plan_execution::ExecutionScanResult>),
    FinalCheckpoint(Result<checkpoint_settlement::FinalCheckpointResult>),
    SettlementReady {
        checkout: crate::session::provider::threads::SettlementCheckout,
        ready: Box<Result<crate::session::provider::threads::NativeReady, ProviderError>>,
    },
    TurnAcknowledged(Result<(), crate::session::provider::threads::SettlementError>),
    SessionObservationsReady,
    PublicationFailed(std::io::Error),
    JobFailed(crate::error::HarnessError),
    CleanupCompleted {
        recovery: crate::session::recovery::Recovery,
        original: crate::error::HarnessError,
        cleanup: Result<(), ProviderError>,
    },
    Publish(TurnPublication, Vec<SessionEvent>),
    Published(TurnPublication, Result<()>),
    StartCleanupCompleted(failure::StartCleanupResult),
    StartFailureCheckpointCompleted(Result<checkpoint_settlement::FinalCheckpointResult>),
    FailureCheckpointCompleted(Result<checkpoint_settlement::FinalCheckpointResult>),
    FailureBaselineCompleted(failure::FailureBaselineResult),
    PlanSubmissionCompleted(Result<plan_submission::PlanSubmissionResult>),
    GoalProgressCompleted(Box<Result<task_progress::GoalProgressResult>>),
    ExecutionProgressCompleted(Box<Result<task_progress::ExecutionProgressResult>>),
    FinalizeResponseRequested,
    ResumeStaleRequested,
    Streamed(Vec<SessionEvent>),
    PreviousExchangeReady(Result<()>),
    PriorInitialCompleted(Result<crate::session::checkpoints::CheckpointRecord>),
    PriorFinalCompleted(Result<checkpoint_settlement::FinalCheckpointResult>),
    SteeringFinished(
        Option<crate::session::provider::SteerCommand>,
        SteeringGuard,
    ),
}

impl ForegroundSignal {
    /// Static diagnostic label; never includes command or provider payloads.
    pub(crate) fn diagnostic_name(&self) -> &'static str {
        match self {
            Self::ToolCallback(..) => "ToolCallback",
            Self::CollectionStarted(..) => "CollectionStarted",
            Self::CollectionTimedOut => "CollectionTimedOut",
            Self::CollectionCompleted(..) => "CollectionCompleted",
            Self::CollectionFailed => "CollectionFailed",
            Self::OpeningCheckpoint(..) => "OpeningCheckpoint",
            Self::StartRequested => "StartRequested",
            Self::InputStaged => "InputStaged",
            Self::ApplyTurnReport => "ApplyTurnReport",
            Self::PublicationDrained => "PublicationDrained",
            Self::QuestionCatalog(..) => "QuestionCatalog",
            Self::ThreadOpened(..) => "ThreadOpened",
            Self::Cancelled => "NativeCancelled",
            Self::ProviderEvent(_) => "NativeProviderEvent",
            Self::ProviderReady => "NativeReady",
            Self::QuestionChanged => "QuestionChanged",
            Self::QuestionStopped(..) => "QuestionStopped",
            Self::Checkpoint(..) => "Checkpoint",
            Self::UserInput(..) => "UserInput",
            Self::ExecutionControl(..) => "ExecutionControl",
            Self::ExecutionControlEvidence { .. } => "ExecutionControlEvidence",
            Self::PlanScan => "PlanScan",
            Self::TodosRead => "TodosRead",
            Self::PlanScanned(..) => "PlanScanned",
            Self::FinalCheckpoint(..) => "FinalCheckpoint",
            Self::SettlementReady { .. } => "SettlementReady",
            Self::TurnAcknowledged(..) => "SettlementCommitted",
            Self::SessionObservationsReady => "SessionObservationsReady",
            Self::PublicationFailed(..) => "PublicationFailed",
            Self::JobFailed(..) => "JobFailed",
            Self::CleanupCompleted { .. } => "CleanupCompleted",
            Self::Publish(..) => "Publish",
            Self::Published(..) => "Published",
            Self::StartCleanupCompleted(..) => "StartCleanupCompleted",
            Self::StartFailureCheckpointCompleted(..) => "StartFailureCheckpointCompleted",
            Self::FailureCheckpointCompleted(..) => "FailureCheckpointCompleted",
            Self::FailureBaselineCompleted(..) => "FailureBaselineCompleted",
            Self::PlanSubmissionCompleted(..) => "PlanSubmissionCompleted",
            Self::GoalProgressCompleted(..) => "GoalProgressCompleted",
            Self::ExecutionProgressCompleted(..) => "ExecutionProgressCompleted",
            Self::FinalizeResponseRequested => "FinalizeResponseRequested",
            Self::ResumeStaleRequested => "ResumeStaleRequested",
            Self::Streamed(..) => "Streamed",
            Self::PreviousExchangeReady(..) => "PreviousExchangeReady",
            Self::PriorInitialCompleted(..) => "PriorInitialCompleted",
            Self::PriorFinalCompleted(..) => "PriorFinalCompleted",
            Self::SteeringFinished(..) => "SteeringFinished",
        }
    }
}

/// Specify whether native settlement exists for the collected invocation.
pub(crate) enum SettlementRequirement {
    /// A dispatched invocation must provide its native settlement ticket.
    Native,
    /// Positive receipt retirement proved collection completed before dispatch.
    CancelledBeforeSend,
    /// Instance disposal can prove collection when an interrupted turn has no native ticket.
    LostBinding(Arc<Provider>),
}

/// Describe the next service action after a short session state transition.
pub(crate) enum ForegroundAction {
    Wait,
    RunCleanup(ForegroundJob),
    WaitForPublicationDrain,
    Run(ForegroundJob),
    Finish,
    FinishFailure(
        crate::error::HarnessError,
        crate::session::recovery::Recovery,
    ),
}

/// Identify which part of the turn can resume after its events reach the editor.
pub(crate) enum TurnPublication {
    Start,
    StartFailure,
    Failure,
    Command,
    Permission,
    Observation,
    Clarification,
    FinalResponse(Option<forge_exchange::change::PinnedDiffRevisions>),
    Mutation {
        cell: Arc<crate::session::provider::threads::SettlementCell>,
        id: crate::session::provider::threads::TurnMutationId,
    },
}

impl TurnPublication {
    fn ready(self, result: Result<Vec<SessionEvent>>) -> ForegroundSignal {
        match result {
            Ok(events) if !events.is_empty() => ForegroundSignal::Publish(self, events),
            Ok(_) => self.published(Ok(())),
            Err(error) => self.published(Err(error)),
        }
    }

    /// Acknowledge a task mutation only after its entire batch succeeds.
    pub(crate) fn published(self, result: Result<()>) -> ForegroundSignal {
        let result = match &self {
            Self::Mutation { cell, id } => result.and_then(|()| {
                cell.acknowledge_mutation(*id).map_err(Into::into)
            }),
            _ => result,
        };
        ForegroundSignal::Published(self, result)
    }
}

/// Own provider work that can run without retaining a session state guard.
pub(crate) enum ForegroundJob {
    CaptureCheckpoint(opening_checkpoint::OpeningCheckpointJob),
    OpenThread {
        registry: Arc<ProviderRuntime>,
        session_id: crate::session::provider::SessionId,
        cancellation: Arc<TurnCancellationSignal>,
    },
    QuestionCatalog(Box<InheritedModelCatalog>),
    Stream(PendingUpdates),
    Publish(TurnPublication, PendingUpdates),
    PublishEvents(TurnPublication, Vec<SessionEvent>),
    StartCleanup(failure::StartCleanupJob),
    StartFailureCheckpoint(Box<checkpoint_settlement::FinalCheckpointJob>),
    FinalResponsePublication(
        PendingUpdates,
        Option<Box<crate::session::timeline::linked_diff::Capture>>,
    ),
    FailureCheckpoint(Box<checkpoint_settlement::FinalCheckpointJob>),
    FailureBaseline(failure::FailureBaselineJob),
    PlanSubmission(Box<plan_submission::PlanSubmissionJob>),
    LivePlanSubmission(Box<plan_submission::PlanSubmissionJob>),
    GoalProgress(Box<task_progress::GoalProgressJob>),
    ExecutionProgress(Box<task_progress::ExecutionProgressJob>),
    CleanupForeground {
        recovery: crate::session::recovery::Recovery,
        engine: Arc<crate::session::provider::threads::ThreadHandle>,
        native: tokio::task::JoinSet<Result<ProviderAttempt>>,
        original: crate::error::HarnessError,
        scope: crate::session::provider::InvocationScope,
    },
    QuestionStop {
        provider: Arc<Provider>,
        engine: Arc<crate::session::provider::threads::ThreadHandle>,
        scope: crate::session::provider::InvocationScope,
        fallback: Option<forge_provider_api::ProviderSessionId>,
        checkpoint: Option<String>,
        capability: ProviderCapability,
    },
    WaitForPreviousExchange(prior_finalization::PreviousExchangeWait),
    PriorInitial(prior_finalization::PriorInitialJob),
    PriorFinal(Box<prior_finalization::PriorFinalJob>),
    PlanScan(Box<plan_execution::ExecutionScanJob>),
    ExecutionControl {
        job: Box<plan_execution::ExecutionControlJob>,
        response: tokio::sync::oneshot::Sender<Result<ExecutionControlReply>>,
    },
    FinalCheckpoint(Box<checkpoint_settlement::FinalCheckpointJob>),
    SettlementRefresh {
        engine: Arc<crate::session::provider::threads::ThreadHandle>,
        scope: crate::session::provider::InvocationScope,
        checkout: crate::session::provider::threads::SettlementCheckout,
    },
    AcknowledgeTurn {
        cell: Arc<crate::session::provider::threads::SettlementCell>,
        requirement: SettlementRequirement,
        unsent: Vec<crate::session::provider::SteerCommand>,
    },
    UserSteering {
        flight: SteeringGuard,
        engine: Arc<crate::session::provider::threads::ThreadHandle>,
        scope: crate::session::provider::InvocationScope,
        input: crate::session::provider::SteerCommand,
    },
}

impl ForegroundJob {
    /// Allow cleanup and settlement to finish after the session stops accepting new work.
    pub(crate) fn runs_during_stop(&self) -> bool {
        match self {
            Self::StartCleanup(_)
            | Self::StartFailureCheckpoint(_)
            | Self::FailureCheckpoint(_)
            | Self::FinalCheckpoint(_)
            | Self::FailureBaseline(_)
            | Self::CleanupForeground { .. }
            | Self::QuestionStop { .. }
            | Self::WaitForPreviousExchange(_)
            | Self::PriorInitial(_)
            | Self::PriorFinal(_)
            | Self::SettlementRefresh { .. }
            | Self::AcknowledgeTurn { .. }
            | Self::GoalProgress(_)
            | Self::ExecutionProgress(_)
            | Self::PlanSubmission(_) => true,
            Self::CaptureCheckpoint(_)
            | Self::OpenThread { .. }
            | Self::QuestionCatalog(_)
            | Self::Stream(_)
            | Self::Publish(..)
            | Self::PublishEvents(..)
            | Self::FinalResponsePublication(..)
            | Self::LivePlanSubmission(_)
            | Self::PlanScan(_)
            | Self::ExecutionControl { .. }
            | Self::UserSteering { .. } => false,
        }
    }
    /// Acknowledge discarded work so the reducer cannot wait on a job that never starts.
    pub(crate) fn retire(self) -> ForegroundSignal {
        ForegroundSignal::JobFailed(TurnCancelledError.into())
    }

    /// Identify presentation batches that must be delivered in session order.
    pub(crate) fn is_publication(&self) -> bool {
        matches!(
            self,
            Self::Stream(_)
                | Self::Publish(..)
                | Self::PublishEvents(..)
                | Self::FinalResponsePublication(..)
        )
    }

    /// Report a job panic through the same failure path as a returned error.
    pub(crate) async fn run(self) -> Result<ForegroundSignal> {
        use futures_util::FutureExt;
        std::panic::AssertUnwindSafe(self.execute())
            .catch_unwind()
            .await
            .unwrap_or_else(|_| {
                Err(crate::error::HarnessError::Rejected(
                    "foreground job panicked".to_owned(),
                ))
            })
    }

    async fn execute(self) -> Result<ForegroundSignal> {
        match self {
            Self::WaitForPreviousExchange(job) => {
                Ok(ForegroundSignal::PreviousExchangeReady(job.run().await))
            }
            Self::PriorInitial(job) => Ok(ForegroundSignal::PriorInitialCompleted(job.run().await)),
            Self::PriorFinal(job) => Ok(ForegroundSignal::PriorFinalCompleted(job.run().await)),
            Self::Publish(kind, updates) => Ok(kind.ready(updates.publish_and_flush().await)),
            Self::PublishEvents(kind, events) => Ok(ForegroundSignal::Publish(kind, events)),
            Self::CaptureCheckpoint(job) => Ok(ForegroundSignal::OpeningCheckpoint(
                Box::new(job.run().await),
            )),
            Self::CleanupForeground {
                recovery,
                engine,
                mut native,
                original,
                scope,
            } => {
                use crate::session::recovery::Recovery;
                let mut cleanup = match recovery {
                    Recovery::Keep => Ok(()),
                    Recovery::Interrupt | Recovery::Block(_) => engine.cancel_exchange(scope).await,
                    Recovery::ReplaceSession => engine.close().await,
                };
                while let Some(result) = native.join_next().await {
                    if let Err(error) = result
                        && cleanup.is_ok()
                    {
                        cleanup = Err(crate::session::provider::lifecycle_error::classify_source(
                            forge_provider_api::ProviderOperation::ThreadClose,
                            &error,
                        ));
                    }
                }
                Ok(ForegroundSignal::CleanupCompleted {
                    original,
                    recovery,
                    cleanup,
                })
            }
            Self::FailureBaseline(job) => {
                Ok(ForegroundSignal::FailureBaselineCompleted(job.run().await))
            }
            Self::StartCleanup(job) => {
                Ok(ForegroundSignal::StartCleanupCompleted(job.run().await))
            }
            Self::StartFailureCheckpoint(job) => Ok(
                ForegroundSignal::StartFailureCheckpointCompleted(job.run().await),
            ),
            Self::FinalResponsePublication(pending_updates, diff) => {
                let pinned_diff = match diff {
                    Some(diff) => match diff.resolve().await {
                        Ok(pinned) => Some(pinned),
                        Err(error) => {
                            tracing::warn!(%error, "could not pin linked diff revisions");
                            None
                        }
                    },
                    None => None,
                };
                Ok(TurnPublication::FinalResponse(pinned_diff)
                    .ready(pending_updates.publish_and_flush().await))
            }
            Self::FailureCheckpoint(job) => Ok(ForegroundSignal::FailureCheckpointCompleted(
                job.run().await,
            )),
            Self::PlanSubmission(job) | Self::LivePlanSubmission(job) => {
                Ok(ForegroundSignal::PlanSubmissionCompleted(job.run().await))
            }
            Self::GoalProgress(job) => Ok(ForegroundSignal::GoalProgressCompleted(Box::new(
                job.run().await,
            ))),
            Self::ExecutionProgress(job) => Ok(ForegroundSignal::ExecutionProgressCompleted(
                Box::new(job.run().await),
            )),
            Self::OpenThread { registry, session_id, cancellation } => {
                let result = tokio::select! {
                    biased;
                    () = cancellation.cancelled() => Err(TurnCancelledError.into()),
                    thread = registry.open_thread(&session_id) => thread.map_err(Into::into),
                };
                Ok(ForegroundSignal::ThreadOpened(result))
            }
            Self::QuestionStop {
                provider,
                engine,
                scope,
                fallback,
                checkpoint,
                capability,
            } => {
                let result = async {
                    let provider_session_id = provider
                        .retained_session_id(&scope.thread())
                        .await
                        .or(fallback);
                    engine
                        .cancel_exchange(scope)
                        .await
                        .context("stop execution for required questions")?;
                    Ok(TurnReport {
                        native: crate::session::provider::TurnMetadata {
                            provider_session_id,
                            provider_checkpoint_id: checkpoint,
                            capability,
                            ..Default::default()
                        },
                        ..Default::default()
                    })
                }
                .await;
                Ok(ForegroundSignal::QuestionStopped(Box::new(result)))
            }
            Self::QuestionCatalog(job) => Ok(ForegroundSignal::QuestionCatalog(job.run().await)),
            Self::Stream(pending_updates) => Ok(match pending_updates.publish().await {
                Ok(events) => ForegroundSignal::Streamed(events),
                Err(error) => ForegroundSignal::JobFailed(error),
            }),
            Self::PlanScan(job) => Ok(ForegroundSignal::PlanScanned(Box::new(job.run().await))),
            Self::ExecutionControl {
                job,
                response,
            } => Ok(ForegroundSignal::ExecutionControlEvidence {
                response,
                result: Box::new(job.run().await),
            }),
            Self::FinalCheckpoint(job) => Ok(ForegroundSignal::FinalCheckpoint(job.run().await)),
            Self::SettlementRefresh {
                engine,
                scope,
                checkout,
            } => Ok(ForegroundSignal::SettlementReady {
                checkout,
                ready: Box::new(engine.wait_ready(scope).await),
            }),
            Self::AcknowledgeTurn {
                cell,
                requirement,
                unsent,
            } => {
                use crate::session::provider::threads::SettlementError;
                for input in unsent {
                    if let Err(error) = input.cancel_before_send().await {
                        return Ok(ForegroundSignal::TurnAcknowledged(Err(
                            SettlementError::Provider(
                                crate::session::provider::lifecycle_error::classify(
                                    forge_provider_api::ProviderOperation::TurnStart,
                                    error,
                                ),
                            ),
                        )));
                    }
                }
                if let Err(error) = cell.validate_mutations() {
                    return Ok(ForegroundSignal::TurnAcknowledged(Err(
                        SettlementError::Provider(error),
                    )));
                }
                let mut checkout = match cell.checkout() {
                    Ok(checkout) => checkout,
                    Err(error) => {
                        return Ok(ForegroundSignal::TurnAcknowledged(Err(
                            SettlementError::Provider(error),
                        )));
                    }
                };
                let result = match checkout.ticket() {
                    Some(ticket) => ticket.acknowledge().await,
                    None => match requirement {
                        SettlementRequirement::Native => Err(SettlementError::Unavailable),
                        SettlementRequirement::CancelledBeforeSend => Ok(()),
                        SettlementRequirement::LostBinding(provider) => provider
                            .await_disposal()
                            .await
                            .map_err(SettlementError::Provider),
                    },
                };
                if result.is_ok() {
                    checkout.take();
                }
                Ok(ForegroundSignal::TurnAcknowledged(result))
            }
            Self::UserSteering {
                flight,
                engine,
                scope,
                mut input,
            } => {
                let result = match input.bind_invocation(&scope) {
                    Ok(()) => engine
                        .steer(scope, input.input.clone(), flight.publication.clone())
                        .await
                        .map_err(crate::error::HarnessError::from),
                    Err(error) => Err(error),
                };
                Ok(match input.settle_send(result).await {
                    Ok(input) => ForegroundSignal::SteeringFinished(input, flight),
                    Err(error) => ForegroundSignal::JobFailed(error),
                })
            }
        }
    }
}

/// Retain the command reply with events that must reach the editor first.
pub(crate) struct ForegroundResult {
    pub(crate) response: Result<CommandReply, ProtocolError>,
    pub(crate) event: Vec<SessionEvent>,
}

impl Session {
    /// Give the admitted turn its exchange after checking ownership and task access.
    fn begin_turn(
        &mut self,
        staged_turn: &mut Option<start::StagedTurn>,
        scope: crate::session::provider::InvocationScope,
        pending_message_ids: Arc<[String]>,
        task: Option<TurnTask>,
    ) -> Result<TurnContext> {
        let exchange = &staged_turn
            .as_ref()
            .context("admitted exchange is missing")?
            .exchange;
        crate::error::ensure!(
            scope.thread() == crate::session::provider::ThreadIdentity::root(&self.info.id)
                && scope.exchange_id.as_str() == exchange.id,
            "turn belongs to a different exchange or session"
        );
        let runtime = self
            .exchange_runtime
            .as_ref()
            .context("active exchange timeline is missing")?;
        crate::error::ensure!(
            runtime.exchange_id.as_str() == exchange.id,
            "foreground runtime belongs to another exchange"
        );
        if let Some(permit) = &runtime.task_permit {
            permit.validate(self.tasks.current()?.as_ref())?;
        }
        let exchange = staged_turn
            .take()
            .expect("staged exchange validated above")
            .exchange;
        let mut runtime = self
            .exchange_runtime
            .take()
            .expect("runtime validated above");
        runtime.begin_turn();
        Ok(TurnContext {
            scope,
            pending_message_ids,
            task,
            exchange: ActiveExchange::new(exchange),
            runtime: Some(runtime),
        })
    }

    /// Attribute late events to their invocation without consuming the current prompt.
    fn apply_invocation_event(
        &mut self,
        transaction: &mut TurnContext,
        provider_event: HarnessEvent,
        receipt: Option<&forge_provider_api::SubmissionId>,
    ) -> Result<Vec<SessionUpdate>> {
        crate::error::ensure!(
            provider_event.scope().thread_id() == transaction.scope.thread_id(),
            "provider event belongs to a different thread"
        );
        let previous_invocation = provider_event
            .scope()
            .invocation()
            .filter(|scope| *scope != &transaction.scope);
        crate::error::ensure!(
            previous_invocation
                .is_none_or(|scope| transaction.exchange.record().has_invocation(scope)),
            "provider event belongs to a different invocation"
        );
        let (receipt, pending_message_ids) = if previous_invocation.is_some() {
            (None, &[][..])
        } else {
            (receipt, transaction.pending_message_ids.as_ref())
        };
        let runtime = transaction
            .runtime
            .as_mut()
            .context("turn has no exchange runtime")?;
        self.apply_provider_event(
            runtime,
            &mut transaction.exchange,
            provider_event,
            receipt,
            pending_message_ids,
        )
    }

    /// Apply one foreground observation and capture its unlocked publication job.
    fn apply_foreground_observation(
        &mut self,
        transaction: &mut RunningTurn,
        observation: QueueItem,
    ) -> Result<PendingUpdates> {
        let observation = match observation {
            QueueItem::HostFileChange {
                binding_id,
                scope,
                change,
            } => {
                let applied = self.apply_child_file_change(&binding_id, &scope, &change)?;
                return self.pending_updates(applied);
            }
            QueueItem::Event(event) => event,
            QueueItem::InputAccepted(input) => {
                let updates = self.accept_input(transaction, &input)?;
                return self.pending_updates(updates);
            }
        };

        if let HarnessEvent::Native {
            source,
            scope,
            event,
        } = &observation
            && let ProviderEvent::Thread {
                thread_id,
                event: forge_provider_api::ThreadEvent::ContextUsage(report),
            } = event.as_ref()
        {
            let foreground = (transaction.finalization.is_none()
                && transaction.collection.is_none()
                && !transaction.failure_cleanup_active)
                .then_some(&mut transaction.context);
            let (notification, patch) = provider_events::context_usage::apply_context_report(
                self,
                &source.binding_id,
                scope,
                foreground,
                thread_id,
                report,
            )?;
            let applied = match patch {
                Some(patch) => self.content_updates(
                    &mut transaction.context.exchange, Some(patch), notification, None,
                )?,
                None => notification.into_iter().collect(),
            };
            return self.pending_updates(applied);
        }
        if let Some(scope) = observation.scope().invocation()
            && scope != &transaction.context.scope
            && !transaction.context.exchange.record().has_invocation(scope)
        {
            crate::error::ensure!(
                scope.thread_id() == transaction.context.scope.thread_id()
                    && scope.exchange_id == transaction.context.scope.exchange_id
                    && transaction.engine.admitted_invocation(scope)?,
                "the session did not reserve the follow-up turn"
            );
            transaction.context.pending_message_ids =
                transaction.engine.pending_message_ids(scope)?;
            if let Some(runtime) = transaction.context.runtime.as_mut() {
                runtime.last_turn_input = Some((scope.clone(), transaction.request.input.clone()));
            }
            transaction.context.scope = scope.clone();
        }
        let retraction_boundary = match &observation {
            HarnessEvent::Native { scope, event, .. } => match event.as_ref() {
                ProviderEvent::Turn {
                    event: forge_provider_api::TurnEvent::Completed(completed),
                    ..
                } if scope.invocation() == Some(&transaction.context.scope) => {
                    completed.result().checkpoint_id().cloned()
                }
                ProviderEvent::Provider { .. }
                | ProviderEvent::Thread { .. }
                | ProviderEvent::Turn { .. }
                | ProviderEvent::Item { .. }
                | ProviderEvent::Agent { .. } => None,
            },
            HarnessEvent::Host { .. } => None,
        };
        if let Some(runtime) = transaction.context.runtime.as_mut() {
            runtime.access_label = Some(transaction.request.access.abbreviation());
        }
        let receipt = transaction
            .request
            .submission
            .as_ref()
            .map(|submission| submission.receipt_id());
        let updates = self.apply_invocation_event(&mut transaction.context, observation, receipt)?;
        if let Some(boundary) = retraction_boundary {
            transaction.retraction_boundary = Some((transaction.context.scope.clone(), boundary));
        }
        self.pending_updates(updates)
    }

    /// Route an admitted user input to an owned native steer or the retained queue.
    fn prepare_foreground_input(
        &self,
        transaction: &mut RunningTurn,
        input: crate::session::provider::SteerCommand,
    ) -> ForegroundAction {
        if self.capability.native_steer {
            let publication = Arc::new(tokio::sync::Notify::new());
            transaction.user_publication = Some(publication.clone());
            let mut flight = transaction.steering.pending.retain();
            flight.publication = Some(publication);
            ForegroundAction::Run(ForegroundJob::UserSteering {
                flight,
                engine: transaction.engine.clone(),
                scope: transaction.context.scope.clone(),
                input,
            })
        } else {
            transaction.steering.deferred.push_back(input);
            ForegroundAction::Wait
        }
    }

    /// Commit the initial checkpoint without opening a provider-scheduled successor.
    fn apply_foreground_checkpoint(
        &mut self,
        transaction: &mut RunningTurn,
        result: Result<crate::session::checkpoints::CheckpointRecord>,
    ) -> Result<ForegroundAction> {
        let runtime = transaction
            .context
            .runtime
            .as_mut()
            .context("foreground runtime is missing")?;
        self.finish_initial_checkpoint(
            runtime,
            transaction.context.exchange.record_mut(),
            result,
        )?;
        Ok(ForegroundAction::Wait)
    }

    /// Capture a plan scan as owned work that can run without the session state lock.
    fn prepare_foreground_control(
        &self,
        transaction: &RunningTurn,
        control: crate::session::plan_execution::ExecutionControl,
    ) -> ForegroundAction {
        let crate::session::plan_execution::ExecutionControl {
            task_permit,
            scope,
            execution_id,
            generation,
            operation,
            response,
        } = control;
        let job = (|| {
            crate::error::ensure!(
                scope.thread_id == transaction.context.scope.thread_id
                    && scope.exchange_id == transaction.context.scope.exchange_id,
                "execution control belongs to another foreground"
            );
            self.prepare_execution_control(
                &execution_id,
                generation,
                &task_permit,
                operation,
                transaction.context.exchange.record(),
                &scope,
            )
        })();
        match job {
            Ok(job) => ForegroundAction::Run(ForegroundJob::ExecutionControl {
                job: Box::new(job),
                response,
            }),
            Err(error) => {
                let _ = response.send(Err(error));
                ForegroundAction::Wait
            }
        }
    }

    /// Hold a finish request for exchange close or show the reviewed amendment.
    fn apply_foreground_control_evidence(
        &mut self,
        transaction: &mut RunningTurn,
        response: tokio::sync::oneshot::Sender<Result<ExecutionControlReply>>,
        result: Result<plan_execution::ExecutionControlEvidence>,
    ) -> Result<ForegroundAction> {
        let previous = Arc::clone(transaction.context.exchange.shared_mut());
        let stage = result.and_then(|evidence| {
            self.apply_execution_control(evidence, transaction.context.exchange.record_mut())
        });
        match stage {
            Ok(plan_execution::ExecutionControlStage::FinishRequested(pending)) => {
                let result = (|| -> Result<ExecutionControlReply> {
                    crate::error::ensure!(
                        transaction.pending_execution_phase.is_none(),
                        "a phase request is already pending"
                    );
                    let acknowledgement = pending.acknowledgement();
                    let callback_permit = transaction
                        .callback_permit
                        .clone()
                        .context("phase invocation authority is missing")?;
                    callback_permit.seal_mutations(|| {
                        self.store.record_task_terminal_request(
                            &self.info.id,
                            pending.request_id(),
                            Some(pending.task_id()),
                            &pending,
                            None,
                        )?;
                        transaction.pending_execution_phase = Some(pending);
                        Ok(())
                    })?;
                    Ok(acknowledgement)
                })();
                let _ = response.send(result);
                Ok(ForegroundAction::Wait)
            }
            Ok(plan_execution::ExecutionControlStage::Amendment(reply)) => {
                if let Some(task) = self.tasks.current()?
                    && let Some(callback_permit) = &transaction.callback_permit
                {
                    callback_permit.advance(task.permit())?;
                }
                let _ = response.send(Ok(*reply));
                let patch = self.update_plan_rows(&previous, &mut transaction.context.exchange)?;
                let updates = self.pending_updates(vec![SessionUpdate::DocumentChanged(patch)])?;
                Ok(ForegroundAction::Run(ForegroundJob::Stream(updates)))
            }
            Err(error) => {
                let _ = response.send(Err(error));
                Ok(ForegroundAction::Wait)
            }
        }
    }

    /// Capture a plan scan as owned work that can run without the session state lock.
    fn prepare_foreground_scan(
        &self,
        transaction: &RunningTurn,
    ) -> Result<ForegroundJob> {
        let execution_id = transaction
            .execution_id
            .as_deref()
            .context("foreground execution is missing")?;
        Ok(ForegroundJob::PlanScan(Box::new(
            self.prepare_execution_scan(execution_id)?,
        )))
    }

    /// Revalidate a completed scan and stage its ordered live updates.
    fn apply_foreground_scan(
        &mut self,
        transaction: &RunningTurn,
        result: plan_execution::ExecutionScanResult,
    ) -> Result<ForegroundAction> {
        let Some(progress) = self.commit_execution_scan(
            &transaction.context.scope,
            result,
            transaction.plan_scan_hold(),
        )?
        else {
            return Ok(ForegroundAction::Wait);
        };
        let patch = self.update_exchange_status(transaction.context.exchange.record())?;
        let updates = vec![
            SessionUpdate::DocumentChanged(patch),
            SessionUpdate::PlanProgress { progress },
        ];
        Ok(ForegroundAction::Run(ForegroundJob::Stream(
            self.pending_updates(updates)?,
        )))
    }
}
