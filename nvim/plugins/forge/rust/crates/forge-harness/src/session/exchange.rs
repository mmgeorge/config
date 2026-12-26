//! Update the session's exchange from the first prompt through its final checkpoint.

mod active_exchange;
mod checkpoint;
mod events;
mod finish;
mod open_exchange;
pub(super) mod pending_close;
mod timeline_updates;
mod turn_input;
mod turn_report;

pub(super) mod failure;
mod input_request;
pub(in crate::session) mod jobs;
#[cfg(test)]
mod local;
pub(super) mod plan_submission;
mod provider_reply;
mod running_turn;
pub(in crate::session) mod session_changes;
pub(super) mod start;
pub(super) mod task_progress;
mod turn;
pub(super) mod undo;

use super::*;

use crate::session::provider::ProviderPrompt;
use crate::session::provider::retry::{ProviderAttempt, RetryState};
pub(crate) use active_exchange::ActiveExchange;
pub(crate) use input_request::Input;
use input_request::InputEnding;
pub(crate) use input_request::InputRequest;
pub(crate) use input_request::InputStage;
pub(crate) use input_request::SendStage;
use jobs::{ExchangeJob, TurnAcknowledgment};
pub(crate) use running_turn::RunningTurn;
use running_turn::TurnQuestions;
pub(in crate::session) use session_changes::WaitingChange;
use session_changes::{SessionChange, SessionChanges};
pub(super) use turn::Turn;
use turn::{RequestedStop, SteeringGuard, StopStatus, TurnEvents};

impl Session {
    /// Apply the event and turn any error into the same ordered cleanup used by Stop.
    pub(in crate::session) fn update_input(
        &mut self,
        request: &mut InputRequest,
        waiting: &mut Option<WaitingChange>,
        event: ExchangeEvent,
    ) -> Result<ExchangeAction> {
        let sink = request.update_sink();
        self.with_update_sink(&sink, |session| {
            let action = session
                .update_exchange(request, waiting, event)
                .or_else(|error| session.fail_input(request, error));
            request.refuse_ended_change(waiting);
            action
        })
    }

    /// Apply a single event, then the change a job is waiting to make after it.
    fn update_exchange(
        &mut self,
        request: &mut InputRequest,
        waiting: &mut Option<WaitingChange>,
        event: ExchangeEvent,
    ) -> Result<ExchangeAction> {
        let action = match event {
            event if matches!(request.ending, Some(InputEnding::Reply(_))) => {
                if let ExchangeEvent::ToolCallback(callback) = event {
                    callback.reject(ProviderError::Cancelled);
                }
                ExchangeAction::Wait
            }
            ExchangeEvent::Change(SessionChange::Send { updates, sent }) => {
                ExchangeAction::Run(ExchangeJob::SendForJob { updates, sent })
            }
            ExchangeEvent::Change(SessionChange::WaitForOtherJobs(waiter)) => {
                ExchangeAction::NotifyWhenIdle(waiter)
            }
            ExchangeEvent::Change(SessionChange::Apply(change)) => {
                if !request.refuses(&change) {
                    *waiting = Some(change);
                }
                ExchangeAction::Wait
            }
            ExchangeEvent::SentForJob { result, sent } => {
                let _ = sent.send(result.map(drop));
                ExchangeAction::Wait
            }
            // Report the failure only after the editor has the updates sent before it.
            ExchangeEvent::JobDone if request.ending.is_some() => {
                return Ok(ExchangeAction::WaitForUpdates);
            }
            ExchangeEvent::UpdatesDrained if request.ending.is_some() => {
                let Some(InputEnding::Error(error, input_action)) = request.ending.take() else {
                    unreachable!("a reply ends the input before its updates drain");
                };
                self.release_exchange_after(request);
                return Ok(ExchangeAction::FinishFailure(error, input_action));
            }
            event if request.running().is_none() => self.start_input(request, event)?,
            event => self.update_turn(request, event)?,
        };
        self.apply_waiting_change(request, waiting)?;
        if matches!(action, ExchangeAction::Wait)
            && let Some(result) = request.take_reply()
        {
            self.release_exchange_after(request);
            return Ok(ExchangeAction::Finish(result));
        }
        Ok(action)
    }

    fn update_turn(
        &mut self,
        request: &mut InputRequest,
        event: ExchangeEvent,
    ) -> Result<ExchangeAction> {
        let mut active = self
            .exchange
            .take()
            .context("no exchange for provider input")?;
        let result = self.apply_exchange_event(&mut active, request, event);
        let running = request
            .running_mut()
            .context("the turn ended during its event")?;
        if result.is_ok() && !running.turn.answered() {
            todos::retain_current(
                &self.provider_runtime.provider,
                active.record(),
                &running.turn,
                &mut running.todos,
            );
        } else {
            running.todos = None;
        }
        self.exchange = Some(active);
        result
    }

    /// Keep an exchange that waits for its next turn. Release one that ended with its input.
    fn release_exchange_after(&mut self, request: &InputRequest) {
        if request.running().is_some()
            && self
                .exchange
                .as_ref()
                .is_some_and(|active| !active.waiting())
        {
            self.exchange = None;
        }
    }

    /// Collect session updates for one operation, then restore the previous sink.
    pub(crate) fn with_update_sink<T>(
        &mut self,
        sink: &updates::SessionUpdateSink,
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

/// Distinguish cancelling the exchange from pausing for a pending command.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum StopReason {
    Cancel,
    Pause,
}

/// Tell the turn how far a stop has got.
#[derive(Clone, Copy)]
pub(crate) enum StopUpdate {
    Started(StopReason),
    /// The command stopped waiting, but the provider work is still ending.
    Overdue,
    Confirmed(StopReason),
    Failed,
}

/// Describe a single owned request wait result for a short session state step.
pub(crate) enum ExchangeEvent {
    /// Apply a live todo read under the request's serialized state lock.
    TodosRead,
    ToolCallback(Box<crate::session::provider::CallbackRequest>),
    Stop(StopUpdate),
    /// A job needs the session between two of its waits.
    Change(SessionChange),
    SentForJob {
        result: Result<Vec<EditorUpdate>>,
        sent: tokio::sync::oneshot::Sender<Result<()>>,
    },
    /// A job made its last change.
    JobDone,
    UpdatesDrained,
    ProviderEvent(QueueItem),
    ProviderReady,
    QuestionChanged,
    /// The opening checkpoint finished and can be saved.
    CheckpointReady,
    UserInput(crate::session::provider::SteerCommand),
    PlanToolRequest(crate::session::plan_execution::PlanToolRequest),
    PlanToolEvidence {
        response: tokio::sync::oneshot::Sender<Result<PlanToolReply>>,
        result: Box<Result<plan_execution::PlanToolEvidence>>,
    },
    EventsReady,
    UpdateFailed(std::io::Error),
    JobFailed(crate::error::HarnessError),
    EventsSent(Result<Vec<EditorUpdate>>),
    MutationSent {
        result: Result<Vec<EditorUpdate>>,
        cell: Arc<crate::session::provider::threads::SettlementCell>,
        id: crate::session::provider::threads::TurnMutationId,
    },
    PlanSubmissionCompleted(Result<Box<plan_submission::PlanSubmissionWrite>>),
    Streamed(Vec<EditorUpdate>),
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
            Self::Stop(_) => "Stop",
            Self::Change(..) => "Change",
            Self::SentForJob { .. } => "SentForJob",
            Self::JobDone => "JobDone",
            Self::UpdatesDrained => "UpdatesDrained",
            Self::ProviderEvent(_) => "NativeProviderEvent",
            Self::ProviderReady => "NativeReady",
            Self::QuestionChanged => "QuestionChanged",
            Self::CheckpointReady => "CheckpointReady",
            Self::UserInput(..) => "UserInput",
            Self::PlanToolRequest(..) => "PlanToolRequest",
            Self::PlanToolEvidence { .. } => "PlanToolEvidence",
            Self::TodosRead => "TodosRead",
            Self::EventsReady => "EventsReady",
            Self::UpdateFailed(..) => "UpdateFailed",
            Self::JobFailed(..) => "JobFailed",
            Self::EventsSent(_) => "EventsSent",
            Self::MutationSent { .. } => "MutationSent",
            Self::PlanSubmissionCompleted(..) => "PlanSubmissionCompleted",
            Self::Streamed(..) => "Streamed",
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
    WaitForUpdates,
    Run(ExchangeJob),
    /// Record the provider's result in order, then continue, wait or close.
    FinishTurn(finish::TurnFinish),
    /// Stop the failed input's work, close its exchange and report the error.
    FailInput(tokio::task::JoinSet<Result<ProviderAttempt>>),
    NotifyWhenIdle(tokio::sync::oneshot::Sender<()>),
    Finish(Box<ExchangeResult>),
    FinishFailure(
        crate::error::HarnessError,
        crate::session::failure_action::FailureAction,
    ),
}

impl ExchangeEvent {
    /// Check whether a job waits for this event. Dropping the event releases the job.
    pub(in crate::session) fn answers_job(&self) -> bool {
        matches!(self, Self::Change(_) | Self::SentForJob { .. })
    }

    /// Finish the whole update batch before acknowledging a tool change.
    pub(crate) fn send_events(&mut self, send: impl FnOnce(Vec<EditorUpdate>) -> Result<()>) {
        let result = match self {
            Self::SentForJob { result, .. }
            | Self::EventsSent(result)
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
    pub(crate) event: Vec<EditorUpdate>,
}

impl Session {
    /// Attribute late events to their invocation without consuming the current prompt.
    fn apply_invocation_event(
        &mut self,
        active: &mut ActiveExchange,
        running: &RunningTurn,
        provider_event: HarnessEvent,
        receipt: Option<&forge_provider_api::SubmissionId>,
    ) -> Result<Vec<SessionUpdate>> {
        crate::error::ensure!(
            provider_event.scope().thread_id() == running.turn.scope().thread_id(),
            "provider event belongs to a different thread"
        );
        let previous_invocation = provider_event
            .scope()
            .invocation()
            .filter(|scope| *scope != running.turn.scope());
        crate::error::ensure!(
            previous_invocation.is_none_or(|scope| active.record().has_invocation(scope)),
            "provider event belongs to a different invocation"
        );
        let (receipt, pending_message_ids) = if previous_invocation.is_some() {
            (None, &[][..])
        } else {
            (receipt, running.turn.prompt().pending_message_ids.as_ref())
        };
        self.apply_provider_event(active, provider_event, receipt, pending_message_ids)
    }

    /// Apply a root event and collect any editor updates for the session loop.
    fn apply_root_event(
        &mut self,
        active: &mut ActiveExchange,
        running: &mut RunningTurn,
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
                let updates = self.accept_input(active, running, &input)?;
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
            let active_exchange =
                (!running.turn.answered() && !running.turn.stopping() && !running.turn.failing())
                    .then_some((&mut *active, running.turn.scope()));
            let (usage_event, patch) = provider_events::context_usage::apply_context_report(
                self,
                &source.binding_id,
                scope,
                active_exchange,
                thread_id,
                report,
            )?;
            let applied = match patch {
                Some(patch) => self.content_updates(active, Some(patch), usage_event)?,
                None => usage_event.into_iter().collect(),
            };
            return self.pending_updates(applied);
        }
        if let Some(scope) = event_item.scope().invocation()
            && scope != running.turn.scope()
            && !active.record().has_invocation(scope)
        {
            running.turn.follow(scope)?;
            active.last_turn_input = Some((scope.clone(), running.turn.prompt().input.clone()));
        }
        active.access_label = Some(running.turn.prompt().access.abbreviation());
        let receipt = running
            .turn
            .prompt()
            .submission
            .as_ref()
            .map(|submission| submission.receipt_id());
        let updates = self.apply_invocation_event(active, running, event_item, receipt)?;
        self.pending_updates(updates)
    }

    /// Release tools as soon as the opening checkpoint has been saved.
    fn save_ready_checkpoint(&mut self, active: &mut ActiveExchange) -> Result<ExchangeAction> {
        if let Some(checkpoint) = active.checkpoint.take() {
            self.save_active_checkpoint(active, checkpoint.result())?;
        }
        Ok(ExchangeAction::Wait)
    }
}
