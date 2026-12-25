//! Update the session's exchange from the first prompt through its final checkpoint.

mod active_exchange;
mod open_exchange;
mod timeline_updates;
mod checkpoint;
pub(super) mod pending_close;
mod events;
mod finish;
mod turn_input;
mod turn_report;

pub(super) mod start;
pub(in crate::session) mod jobs;
mod provider_reply;
pub(super) mod failure;
mod stream;
pub(super) mod task_progress;
mod local;
pub(super) mod plan_submission;
pub(super) mod undo;

use super::*;

pub(crate) use active_exchange::ActiveExchange;
use jobs::ExchangeJob;
use start::InputStart;
pub(crate) use stream::{
    SendStage, ProviderStream, InputRequest,
};
use stream::{PromptState, PromptTask};
use crate::session::provider::ProviderPrompt;
use crate::session::provider::retry::{ProviderAttempt, RetryState};

impl Session {
    /// Apply the event and turn any error into the same ordered cleanup used by Stop.
    pub(in crate::session) fn update_input(
        &mut self,
        request: &mut InputRequest,
        event: ExchangeEvent,
    ) -> Result<ExchangeAction> {
        let sink = request.update_sink()?;
        self.with_update_sink(&sink, |session| {
            session.update_exchange(request, event).or_else(|error| session.fail_turn(request, error))
        })
    }

    /// Apply a single event. Only the session mutates the exchange between waits.
    fn update_exchange(
        &mut self,
        request: &mut InputRequest,
        event: ExchangeEvent,
    ) -> Result<ExchangeAction> {
        if request.stream.is_none() {
            return self.start_input(request, event);
        }
        let mut active = self.exchange.take().context("no exchange for provider input")?;
        let result = self.apply_exchange_event(&mut active, request, event);
        let stream = request.stream.as_deref_mut().expect("provider stream is still open");
        if matches!(result, Ok(ExchangeAction::Finish(_) | ExchangeAction::FinishFailure(..))) {
            if active.waiting() {
                active.checkpoint = stream.checkpoint.take();
                self.exchange = Some(active);
            }
        } else {
            if result.is_ok() && !stream.finishing() {
                todos::retain_current(&self.provider_runtime.provider, active.record(), stream);
            } else {
                stream.todos = None;
            }
            self.exchange = Some(active);
        }
        result
    }
}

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
            sent: None,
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
    sent: Option<Arc<tokio::sync::Notify>>,
}

impl Drop for SteeringGuard {
    fn drop(&mut self) {
        if let Some(sent) = &self.sent {
            sent.notify_one();
        }
        self.pending.count.fetch_sub(1, Ordering::AcqRel);
        self.pending.changed.notify_one();
    }
}

/// Distinguish cancelling the exchange from pausing for a pending command.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum StopReason {
    Cancel(crate::session::command::CancelledInputPolicy),
    Pause,
}

/// Describe a single owned request wait result for a short session state step.
pub(crate) enum ExchangeEvent {
    /// Apply a live todo read under the request's serialized state lock.
    TodosRead,
    ToolCallback(Box<crate::session::provider::CallbackRequest>),
    CollectionStarted(StopReason),
    /// The command response timed out; native cleanup retains ownership.
    CollectionTimedOut,
    CollectionCompleted(
        StopReason,
        Option<forge_provider_api::CoveredInput>,
    ),
    /// Restart the provider when it cannot confirm that the turn stopped.
    CollectionFailed,
    OpeningCheckpoint(Box<checkpoint::OpeningCheckpoint>),
    StartRequested,
    InputStaged,
    ApplyTurnReport,
    UpdatesDrained,
    QuestionCatalog(Result<provider_settings::ModelCatalogResult>),
    ThreadOpened(Result<Arc<crate::session::provider::threads::ThreadHandle>>),
    Cancelled,
    ProviderEvent(QueueItem),
    ProviderReady,
    QuestionChanged,
    QuestionStopped(Box<Result<TurnReport>>),
    Checkpoint(Result<crate::session::checkpoints::CheckpointRecord>),
    UserInput(crate::session::provider::SteerCommand),
    PlanToolRequest(crate::session::plan_execution::PlanToolRequest),
    PlanToolEvidence {
        response: tokio::sync::oneshot::Sender<Result<PlanToolReply>>,
        result: Box<Result<plan_execution::PlanToolEvidence>>,
    },
    PlanScan,
    PlanScanned(Box<plan_execution::ExecutionScanResult>),
    FinalCheckpoint(Result<checkpoint_settlement::FinalCheckpointResult>),
    SettlementReady {
        checkout: crate::session::provider::threads::SettlementCheckout,
        ready: Box<Result<crate::session::provider::threads::NativeReady, ProviderError>>,
    },
    TurnAcknowledged(Result<(), crate::session::provider::threads::SettlementError>),
    EventsReady,
    UpdateFailed(std::io::Error),
    JobFailed(crate::error::HarnessError),
    CleanupCompleted(Result<(), ProviderError>),
    StartupSent(Result<Vec<SessionEvent>>),
    OpeningErrorSent(Result<Vec<SessionEvent>>),
    FailureSent(Result<Vec<SessionEvent>>),
    EventsSent(Result<Vec<SessionEvent>>),
    AnswersSent {
        result: Result<Vec<SessionEvent>>,
        prompt: Box<ProviderPrompt>,
    },
    ResponseSent {
        result: Result<Vec<SessionEvent>>,
        pinned_diff: Option<forge_exchange::change::PinnedDiffRevisions>,
    },
    MutationSent {
        result: Result<Vec<SessionEvent>>,
        cell: Arc<crate::session::provider::threads::SettlementCell>,
        id: crate::session::provider::threads::TurnMutationId,
    },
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
    PreviousBaselineReady(Result<crate::session::checkpoints::CheckpointRecord>),
    PreviousCheckpointReady(Result<checkpoint_settlement::FinalCheckpointResult>),
    SteeringFinished(
        Option<crate::session::provider::SteerCommand>,
        SteeringGuard,
    ),
}

impl ExchangeEvent {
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
            Self::UpdatesDrained => "UpdatesDrained",
            Self::QuestionCatalog(..) => "QuestionCatalog",
            Self::ThreadOpened(..) => "ThreadOpened",
            Self::Cancelled => "NativeCancelled",
            Self::ProviderEvent(_) => "NativeProviderEvent",
            Self::ProviderReady => "NativeReady",
            Self::QuestionChanged => "QuestionChanged",
            Self::QuestionStopped(..) => "QuestionStopped",
            Self::Checkpoint(..) => "Checkpoint",
            Self::UserInput(..) => "UserInput",
            Self::PlanToolRequest(..) => "PlanToolRequest",
            Self::PlanToolEvidence { .. } => "PlanToolEvidence",
            Self::PlanScan => "PlanScan",
            Self::TodosRead => "TodosRead",
            Self::PlanScanned(..) => "PlanScanned",
            Self::FinalCheckpoint(..) => "FinalCheckpoint",
            Self::SettlementReady { .. } => "SettlementReady",
            Self::TurnAcknowledged(..) => "SettlementCommitted",
            Self::EventsReady => "EventsReady",
            Self::UpdateFailed(..) => "UpdateFailed",
            Self::JobFailed(..) => "JobFailed",
            Self::CleanupCompleted(_) => "CleanupCompleted",
            Self::StartupSent(_) => "StartupSent",
            Self::OpeningErrorSent(_) => "OpeningErrorSent",
            Self::FailureSent(_) => "FailureSent",
            Self::EventsSent(_) => "EventsSent",
            Self::AnswersSent { .. } => "AnswersSent",
            Self::ResponseSent { .. } => "ResponseSent",
            Self::MutationSent { .. } => "MutationSent",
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
            Self::PreviousBaselineReady(..) => "PreviousBaselineReady",
            Self::PreviousCheckpointReady(..) => "PreviousCheckpointReady",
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
pub(super) enum ExchangeAction {
    Wait,
    RunCleanup(ExchangeJob),
    WaitForUpdates,
    Run(ExchangeJob),
    Finish(Box<ExchangeResult>),
    FinishFailure(
        crate::error::HarnessError,
        crate::session::recovery::Recovery,
    ),
}

impl ExchangeEvent {
    /// Finish the whole update batch before acknowledging a tool change.
    pub(crate) fn send_events(&mut self, send: impl FnOnce(Vec<SessionEvent>) -> Result<()>) {
        let result = match self {
            Self::StartupSent(result)
            | Self::OpeningErrorSent(result)
            | Self::FailureSent(result)
            | Self::EventsSent(result)
            | Self::AnswersSent { result, .. }
            | Self::ResponseSent { result, .. }
            | Self::MutationSent { result, .. } => result,
            _ => return,
        };
        if let Ok(events) = result
            && !events.is_empty()
            && let Err(error) = send(std::mem::take(events))
        {
            *result = Err(error);
        }
        if let Self::MutationSent { cell, id, result } = self
            && result.is_ok()
            && let Err(error) = cell.acknowledge_mutation(*id)
        {
            *result = Err(error.into());
        }
    }
}

/// Retain the command reply with events that must reach the editor first.
pub(crate) struct ExchangeResult {
    pub(crate) response: Result<CommandReply, ProtocolError>,
    pub(crate) event: Vec<SessionEvent>,
}

impl Session {
    /// Attribute late events to their invocation without consuming the current prompt.
    fn apply_invocation_event(
        &mut self,
        active: &mut ActiveExchange,
        stream: &ProviderStream,
        provider_event: HarnessEvent,
        receipt: Option<&forge_provider_api::SubmissionId>,
    ) -> Result<Vec<SessionUpdate>> {
        crate::error::ensure!(
            provider_event.scope().thread_id() == stream.scope.thread_id(),
            "provider event belongs to a different thread"
        );
        let previous_invocation = provider_event
            .scope()
            .invocation()
            .filter(|scope| *scope != &stream.scope);
        crate::error::ensure!(
            previous_invocation
                .is_none_or(|scope| active.record().has_invocation(scope)),
            "provider event belongs to a different invocation"
        );
        let (receipt, pending_message_ids) = if previous_invocation.is_some() {
            (None, &[][..])
        } else {
            (receipt, stream.prompt.request.pending_message_ids.as_ref())
        };
        self.apply_provider_event(
            active,
            provider_event,
            receipt,
            pending_message_ids,
        )
    }

    /// Apply a root event and collect any editor updates for the session loop.
    fn apply_root_event(
        &mut self,
        active: &mut ActiveExchange,
        stream: &mut ProviderStream,
        event_item: QueueItem,
    ) -> Result<PendingUpdates> {
        let event_item = match event_item {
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
                let updates = self.accept_input(active, stream, &input)?;
                return self.pending_updates(updates);
            }
        };

        if let HarnessEvent::Native {
            source,
            scope,
            event,
        } = &event_item
            && let ProviderEvent::Thread {
                thread_id,
                event: forge_provider_api::ThreadEvent::ContextUsage(report),
            } = event.as_ref()
        {
            let active_exchange = (stream.finalization.is_none()
                && stream.collection.is_none()
                && stream.failure.is_none())
                .then_some((&mut *active, &stream.scope));
            let (usage_event, patch) = provider_events::context_usage::apply_context_report(
                self,
                &source.binding_id,
                scope,
                active_exchange,
                thread_id,
                report,
            )?;
            let applied = match patch {
                Some(patch) => self.content_updates(
                    active, Some(patch), usage_event, None,
                )?,
                None => usage_event.into_iter().collect(),
            };
            return self.pending_updates(applied);
        }
        if let Some(scope) = event_item.scope().invocation()
            && scope != &stream.scope
            && !active.record().has_invocation(scope)
        {
            stream.prompt.request.pending_message_ids = stream.engine
                .admitted_inputs(&stream.scope, scope)?
                .context("the session did not reserve the follow-up turn")?;
            active.last_turn_input = Some((scope.clone(), stream.prompt.request.input.clone()));
            stream.scope = scope.clone();
        }
        let retraction_boundary = match &event_item {
            HarnessEvent::Native { scope, event, .. } => match event.as_ref() {
                ProviderEvent::Turn {
                    event: forge_provider_api::TurnEvent::Completed(completed),
                    ..
                } if scope.invocation() == Some(&stream.scope) => {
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
        active.access_label = Some(stream.prompt.request.access.abbreviation());
        let receipt = stream
            .prompt
            .request
            .submission
            .as_ref()
            .map(|submission| submission.receipt_id());
        let updates = self.apply_invocation_event(active, stream, event_item, receipt)?;
        if let Some(boundary) = retraction_boundary {
            stream.retraction_boundary = Some((stream.scope.clone(), boundary));
        }
        self.pending_updates(updates)
    }

    /// Route an admitted user input to an owned native steer or the retained queue.
    fn steer(
        &self,
        stream: &mut ProviderStream,
        input: crate::session::provider::SteerCommand,
    ) -> ExchangeAction {
        if self.capability.native_steer {
            let sent = Arc::new(tokio::sync::Notify::new());
            stream.steering_sent = Some(sent.clone());
            let mut flight = stream.steering.pending.retain();
            flight.sent = Some(sent);
            ExchangeAction::Run(ExchangeJob::UserSteering {
                flight,
                engine: stream.engine.clone(),
                scope: stream.scope.clone(),
                input,
            })
        } else {
            stream.steering.deferred.push_back(input);
            ExchangeAction::Wait
        }
    }

    /// Release tools as soon as the opening checkpoint has been saved.
    fn save_checkpoint(
        &mut self,
        active: &mut ActiveExchange,
        stream: &mut ProviderStream,
        result: Result<crate::session::checkpoints::CheckpointRecord>,
    ) -> Result<ExchangeAction> {
        stream.checkpoint.take();
        self.save_active_checkpoint(active, result)?;
        Ok(ExchangeAction::Wait)
    }
}
