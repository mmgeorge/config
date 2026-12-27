//! Update the session's exchange from the first prompt through its final checkpoint.

mod active_exchange;
pub(super) mod opening_checkpoint;
pub(super) mod events;
mod finish_turn;
pub(crate) mod open_exchange;
pub(super) mod pending_close;
pub(crate) mod timeline_updates;
pub(super) mod turn_input;
pub(super) mod turn_report;

pub(super) mod end_input;
mod input_request;
pub(in crate::session) mod jobs;
#[cfg(test)]
pub(super) mod local;
pub(super) mod plan_submission;
mod provider_reply;
mod running_turn;
pub(super) mod start;
pub(super) mod task_progress;
mod turn;
pub(super) mod undo;

use super::*;

use crate::session::provider::ProviderPrompt;
use crate::session::provider::retry::{ProviderAttempt, RetryState};
pub(crate) use active_exchange::ActiveExchange;
pub(crate) use input_request::Input;
pub(crate) use input_request::InputRequest;
pub(crate) use input_request::InputStage;
pub(crate) use input_request::SendStage;
use jobs::ExchangeJob;
use turn::TurnAcknowledgment;
pub(crate) use running_turn::RunningTurn;
use running_turn::TurnQuestions;
pub(super) use turn::Turn;
use turn::{RequestedStop, SteeringGuard, StopStatus, TurnEvents};

pub(super) fn update_exchange(session: &mut Session, request: &mut InputRequest, event: ExchangeEvent) -> Result<ExchangeAction> {
    let action = match event {
        ExchangeEvent::Progress(step) => return advance_exchange(session, request, step),
        ExchangeEvent::Published { result, next } => {
            if let Err(error) = result {
                match next.as_ref() {
                    ExchangeStep::End(step) => request.record_publication_error(step, error)?,
                    _ => return Err(error),
                }
            }
            return advance_exchange(session, request, next);
        }
        event if request.running().is_none() => events::start_input(request, event)?,
        event => update_turn(session, request, event)?,
    };
    if matches!(action, ExchangeAction::Wait)
        && let Some(step) = request.deferred.take()
    {
        return advance_exchange(session, request, step);
    }
    Ok(action)
}

/// Process earlier provider events before committing a checkpoint or a terminal result.
fn advance_exchange(
    session: &mut Session,
    request: &mut InputRequest,
    step: Box<ExchangeStep>,
) -> Result<ExchangeAction> {
    if let ExchangeStep::Open(opened) = *step {
        return start::advance_opening(session, request, opened);
    }
    if request.reason.is_some() && matches!(*step, ExchangeStep::Finish(_)) {
        return Ok(ExchangeAction::Wait);
    }
    if let Some(running) = request.running_mut()
        && let Err(error) = running.turn.drain_events()
    {
        if !running.turn.draining() {
            return Err(error);
        }
        end_input::end_input(request, error)?;
    }
    if request.running().is_some_and(|running| !running.turn.events.is_settled()) {
        request.deferred = Some(step);
        return Ok(ExchangeAction::Wait);
    }
    match *step {
        ExchangeStep::Finish(result) => finish_turn::finish_turn(session, request, result),
        ExchangeStep::End(result) => end_input::continue_input_end(session, request, result),
        ExchangeStep::Open(_) => unreachable!("openings have no running provider events"),
    }
}

fn update_turn(
    session: &mut Session,
    request: &mut InputRequest,
    event: ExchangeEvent,
) -> Result<ExchangeAction> {
    let mut active = session
        .exchange
        .take()
        .context("no exchange for provider input")?;
    let result = events::apply_exchange_event(session, &mut active, request, event);
    let running = request
        .running_mut()
        .context("the turn ended during its event")?;
    if result.is_ok() && !running.turn.answered() {
        todos::retain_current(
            &session.provider_runtime.provider,
            active.record(),
            &running.turn,
            &mut running.todos,
        );
    } else {
        running.todos = None;
    }
    session.exchange = Some(active);
    result
}

/// Keep an exchange that waits for its next turn. Release one that ended with its input.
pub(super) fn release_exchange_after(session: &mut Session, request: &InputRequest) {
    if request.running().is_some()
        && session
            .exchange
            .as_ref()
            .is_some_and(|active| !active.waiting())
    {
        session.exchange = None;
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
pub(super) enum ExchangeEvent {
    /// Apply a live todo read under the request's serialized state lock.
    TodosRead,
    ToolCallback(Box<crate::session::provider::CallbackRequest>),
    Stop(StopUpdate),
    /// Resume a session decision after the requested work has finished.
    Progress(Box<ExchangeStep>),
    Published {
        result: Result<Vec<EditorUpdate>>,
        next: Box<ExchangeStep>,
    },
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
            Self::Progress(_) => "Progress",
            Self::Published { .. } => "Published",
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

    /// Finish the whole update batch before acknowledging a tool change.
    pub(crate) fn send_events(&mut self, send: impl FnOnce(Vec<EditorUpdate>) -> Result<()>) {
        let result = match self {
            Self::Published { result, .. }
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

/// Specify whether native settlement exists for the collected invocation.
pub(crate) enum SettlementRequirement {
    /// A dispatched invocation must provide its native settlement ticket.
    Native,
    /// Positive receipt retirement proved collection completed before dispatch.
    CancelledBeforeSend,
    /// Instance disposal can prove collection when an interrupted turn has no native ticket.
    LostBinding(Arc<Provider>),
}

/// Identify the work whose result the session can now apply.
pub(in crate::session) enum ExchangeStep {
    Open(start::OpeningStep),
    Finish(finish_turn::FinishStep),
    End(end_input::EndStep),
}

/// Tell the session loop what must happen before this exchange can make progress.
pub(super) enum ExchangeAction {
    Wait,
    Run(ExchangeJob),
    /// Wait for independent work already admitted to the exchange.
    AfterJobs(Box<ExchangeStep>),
    /// Collect remaining provider sends and save a failed exchange.
    CollectInput {
        sends: tokio::task::JoinSet<Result<ProviderAttempt>>,
        opening: bool,
    },
    Finish(Box<ExchangeResult>),
    Stopped(
        crate::error::HarnessError,
        crate::session::recovery::RecoveryAction,
    ),
}

impl ExchangeAction {
    /// Deliver the ordered batch and resume only after the editor has received it.
    fn publish(updates: PendingUpdates, next: ExchangeStep) -> Self {
        Self::Run(ExchangeJob::Publish { updates, next: Box::new(next) })
    }
}

/// A prepared turn and the exclusive provider slot needed to start it.
pub(super) struct QueuedTurn {
    pub(super) id: uuid::Uuid,
    pub(super) request: InputRequest,
    pub(super) updates: updates::SessionUpdateStream,
    pub(super) provider_permit: provider_slot::ProviderPermit,
}

/// Keep final editor updates with the disposition of the submitted input.
pub(crate) struct ExchangeResult {
    pub(super) response: Result<(), PromptFailure>,
    pub(super) events: Vec<EditorUpdate>,
}

/// Explain how the input queue should handle a turn that did not finish normally.
#[derive(Debug, thiserror::Error)]
pub(super) enum PromptFailure {
    #[error("{0}")]
    ReturnToQueue(String),
    #[error("{0}")]
    Cancelled(String),
    #[error("{0}")]
    Refused(String),
    #[error("Provider turn interrupted")]
    Interrupted,
}

/// Attribute late events to their invocation without consuming the current prompt.
fn apply_invocation_event(
    session: &mut Session,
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
    super::provider_events::apply_provider_event(session, active, provider_event, receipt, pending_message_ids)
}

/// Apply a root event and collect any editor updates for the session loop.
fn apply_root_event(
    session: &mut Session,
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
            let applied = super::agent_events::apply_child_file_change(session, &binding_id, &scope, &change)?;
            return super::pending_updates::pending_updates(session, applied);
        }
        QueueItem::Event(event) => event,
        QueueItem::InputAccepted(input) => {
            let updates = super::provider_events::accepted_input::accept_input(session, active, running, &input)?;
            return super::pending_updates::pending_updates(session, updates);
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
            (!running.turn.answered() && !running.turn.stopping() && !running.turn.draining())
                .then_some((&mut *active, running.turn.scope()));
        let (usage_event, patch) = provider_events::context_usage::apply_context_report(
            session,
            &source.binding_id,
            scope,
            active_exchange,
            thread_id,
            report,
        )?;
        let applied = match patch {
            Some(patch) => super::provider_events::content_updates(session, active, Some(patch), usage_event)?,
            None => usage_event.into_iter().collect(),
        };
        return super::pending_updates::pending_updates(session, applied);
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
    let updates = apply_invocation_event(session, active, running, event_item, receipt)?;
    super::pending_updates::pending_updates(session, updates)
}

/// Release tools as soon as the opening checkpoint has been saved.
fn save_ready_checkpoint(session: &mut Session, active: &mut ActiveExchange) -> Result<ExchangeAction> {
    if let Some(checkpoint) = active.checkpoint.take() {
        opening_checkpoint::save_active_checkpoint(session, active, checkpoint.result())?;
    }
    Ok(ExchangeAction::Wait)
}
