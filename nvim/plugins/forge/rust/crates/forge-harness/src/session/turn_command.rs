//! Apply commands that can interrupt a provider turn. The session owns the command
//! from admission until its settings, replacement turn, or rollback has a result.

use std::collections::HashSet;
use std::pin::Pin;
use std::sync::Arc;
use std::time::Duration;

use futures_util::future::{BoxFuture, MaybeDone, maybe_done};
use tokio::sync::{OwnedRwLockWriteGuard, OwnedSemaphorePermit, watch};
use tokio::task::JoinHandle;

use super::command::{
    CancellationOutcome, Command, CommandError, CommandId, CommandOutcome, ConfigurationChange,
    ConfigurationOutcome, ContextCompactionOutcome, InputId, InvocationDisposition, PermissionChange,
};
use super::command_queue::{QueuedCommand, StopTargetId};
use super::exchange::QueuedTurn;
use super::error::{OperationError, StopError, storage_failure};
use super::input::InputMessage;
use super::input_command::InputCommandRun;
use super::provider::submission::{Submission, SubmissionStatus};
use super::provider::{ExchangeId, InvocationScope, ProviderError, ProviderReadGuard};
use super::provider_slot::ProviderPermit;
use super::rollback::{RollbackCommand, RollbackError};
use super::rollback_job::RollbackRun;
use super::services::SessionServices;
use super::settings::settings_error;
use super::turn_change::{Change, Changed, SETTINGS_LIMIT, TurnChange};
use super::turn_stop::{
    PAUSE, StopEvent, StopProgress, StopPurpose, StoppedWork, TurnStatus, TurnStop, Unrecorded, acquire_command,
};
use super::updates::SessionUpdate;
use super::{EditorUpdate, ExchangeEvent, Session};
use crate::error::HarnessError;

const ROLLBACK_LOCK_LIMIT: Duration = Duration::from_secs(60);
const ROLLBACK_WORK_LIMIT: Duration = Duration::from_secs(60);
const CONTINUE_PROMPT: &str = "Continue the interrupted response from the recorded work. Apply any steering included with this request. Do not repeat completed actions.";
const NO_STEERING: CommandOutcome = CommandOutcome::Cancelled(CancellationOutcome::NoWork);

type Outcome = Result<CommandOutcome, CommandError>;
type Progress = Result<Option<Outcome>, OperationError>;
type Wait<T> = MaybeDone<BoxFuture<'static, Result<T, OperationError>>>;

pub(super) enum TurnCommandEvent {
    Progress(StopEvent),
    /// An earlier message or Stop can still join the command before this turn opens.
    Replace,
}

impl TurnCommandEvent {
    pub(super) fn name(&self) -> &'static str {
        match self {
            Self::Progress(event) => event.name(),
            Self::Replace => "stop_replace_turn",
        }
    }
}

pub(super) struct TurnCommandRun {
    pub(super) command: QueuedCommand,
    pub(super) handoff_input: Option<InputCommandRun>,
    change: TurnChange,
    stage: Stage,
    new_turn: Option<QueuedTurn>,
}

enum Stage {
    Acquiring(Wait<Leases>),
    Changing,
    Cancelling,
    TakingProvider(Wait<OwnedRwLockWriteGuard<()>>),
    RollingBack(RollbackRun),
    RecoveryRequired,
    Resuming {
        work: MaybeDone<JoinHandle<Result<(), ProviderError>>>,
        next: Resume,
    },
    Replacing,
    Accepting(StartedTurn),
    Done,
}

struct Leases {
    permit: Option<OwnedSemaphorePermit>,
    provider: Option<ProviderReadGuard>,
}

enum Resume {
    Steering,
    Configured(String),
    Compacted(String, Box<Outcome>),
}

struct StartedTurn {
    id: Option<uuid::Uuid>,
    submission: Arc<Submission>,
    acceptance: watch::Receiver<bool>,
    drafts: Option<Vec<InputMessage>>,
}

impl TurnCommandRun {
    pub(super) fn start(command: QueuedCommand, services: &SessionServices) -> Self {
        let id = command.request.id.clone();
        let request = &command.request.command;
        let (stop, stage) = if matches!(request, Command::Rollback(job) if job.requires_collection()) {
            (TurnStop::for_command(id, StopPurpose::Cancel, services, None), Stage::Cancelling)
        } else {
            let deadline = matches!(request, Command::ConfigureSession(_))
                .then(|| command.admitted_at + SETTINGS_LIMIT);
            (TurnStop::for_change(id, deadline), Stage::Acquiring(acquire(request, services)))
        };
        Self { command, handoff_input: None, change: TurnChange::new(stop), stage, new_turn: None }
    }

    /// Wait without holding the session. A replacement must let the old delivery settle first.
    pub(super) async fn next(
        &mut self,
        turn: &TurnStatus,
        with_checks: &TurnStatus,
        steering_active: bool,
    ) -> TurnCommandEvent {
        let status = if self.change.stop.stops_checks() { with_checks } else { turn };
        let ready = match &mut self.stage {
            Stage::Acquiring(leases) => self.change.stop.wait_for(leases).await,
            Stage::Changing => self.change.next(status.clone()).await,
            Stage::Cancelling => self.change.stop.next(status.clone()).await,
            Stage::TakingProvider(provider) => self.change.stop.wait_for(provider).await,
            Stage::RollingBack(job) => self.change.stop.wait_for(job.ready()).await,
            Stage::Resuming { work, .. } => self.change.stop.wait_for(work).await,
            Stage::Replacing if !steering_active => return TurnCommandEvent::Replace,
            Stage::Accepting(turn) => {
                if turn.id.is_some() {
                    let _ = turn.acceptance.wait_for(|accepted| *accepted).await;
                }
                StopEvent::Ready
            }
            Stage::Replacing | Stage::RecoveryRequired | Stage::Done => std::future::pending().await,
        };
        TurnCommandEvent::Progress(ready)
    }

    /// Apply one ready operation under the session lock.
    pub(super) fn update(
        &mut self,
        event: TurnCommandEvent,
        status: TurnStatus,
        running: Option<uuid::Uuid>,
        live: &mut Session,
        services: &SessionServices,
        events: &mut Vec<EditorUpdate>,
    ) -> Progress {
        if self.starts_steering_collection(&event)
            && !self.select_steered_turn(&status, running, live, services, events)?
        {
            return Ok(Some(Ok(NO_STEERING)));
        }
        let TurnCommandEvent::Progress(event) = event else {
            return self.replace_turn(live, services, events);
        };
        if matches!(self.stage, Stage::Cancelling) {
            return self.cancel_for_rollback(event, status, live, services, events);
        }
        if matches!(self.stage, Stage::Changing) {
            let change = self.change.update(event, status, live, services, events, false)?;
            return match change {
                Some(change) => self.apply_change(change, live),
                None => Ok(None),
            };
        }
        if matches!(event, StopEvent::Overdue) {
            return Err(self.change.stop.timeout(live));
        }
        match std::mem::replace(&mut self.stage, Stage::Done) {
            Stage::Acquiring(mut leases) => {
                let held = Pin::new(&mut leases).take_output().expect("leases ready")?;
                self.change.permit = held.permit;
                self.change.provider = held.provider;
                self.start_change(live)
            }
            Stage::TakingProvider(mut provider) => {
                let provider = Pin::new(&mut provider).take_output().expect("provider ready")?;
                self.start_rollback(live, Some(provider))
            }
            Stage::RollingBack(job) => self.save_rollback(job, live, services),
            Stage::Resuming { mut work, next } => {
                let resumed = Pin::new(&mut work).take_output().expect("resume ready")
                    .map_err(OperationError::WorkerFailed)?
                    .map_err(|error| OperationError::Domain(error.into()));
                self.resume(live, next, resumed)
            }
            Stage::Accepting(turn) => self.finish_send(turn, services),
            _ => unreachable!("only a ready command can advance"),
        }
    }

    fn start_change(&mut self, live: &mut Session) -> Progress {
        let change = match &self.command.request.command {
            Command::ConfigureSession(ConfigurationChange::Settings(patch)) => Change::Settings(patch.clone()),
            Command::ConfigureSession(ConfigurationChange::Permission(
                PermissionChange::ExecutionPolicy { change },
            )) => {
                let patch = super::provider_settings::permission_settings_patch(live, *change).map_err(OperationError::Validation)?;
                self.change.policy = Some(super::provider_settings::permission_baseline(live));
                Change::Settings(Box::new(patch))
            }
            Command::ConfigureSession(ConfigurationChange::Permission(
                PermissionChange::SetCheckEditing { .. },
            )) => Change::Pause(PAUSE),
            Command::CompactContext(_) => Change::Compact,
            Command::CancelExchange(_) => Change::Pause(StopPurpose::Steer),
            Command::Rollback(_) => return self.start_rollback(live, None),
            _ => unreachable!("the command never interrupts a turn"),
        };
        self.change.then(change);
        self.stage = Stage::Changing;
        Ok(None)
    }

    /// Release admission only after committing the new configuration. A failure to restart
    /// cannot undo that commit. A declined compaction also lets the interrupted turn continue.
    fn apply_change(&mut self, changed: Changed, live: &mut Session) -> Progress {
        if self.steering().is_some() {
            if self.change.exchange.is_none() {
                return Ok(Some(Ok(NO_STEERING)));
            }
            return self.resume_provider(live, Resume::Steering);
        }
        if let Command::ConfigureSession(ConfigurationChange::Permission(
            PermissionChange::SetCheckEditing { enabled },
        )) = &self.command.request.command {
            super::provider_settings::set_check_editing(live, *enabled).map_err(OperationError::Domain)?;
        }
        let compacted = match changed {
            Changed::Compacted(Ok(compaction)) => Some(Ok(CommandOutcome::Compacted(ContextCompactionOutcome {
                compaction,
                disposition: InvocationDisposition::COMMITTED,
            }))),
            Changed::Compacted(Err(OperationError::Compaction { failure, .. })) => Some(Err(CommandError::Compaction(failure))),
            Changed::Compacted(Err(error)) => return Err(error),
            Changed::Settings | Changed::Paused => None,
            Changed::Closing => unreachable!("only queued input can be abandoned on shutdown"),
        };
        let mut updates = Vec::new();
        let prompt = super::provider_settings::finish_configuration(live,
            Some(&self.command.request.id),
            self.change.exchange.as_ref(),
            self.change.policy.as_ref(),
            &mut updates,
        ).map_err(|error| settings_error(OperationError::Domain(error)))?;
        self.change.stop.send_updates(updates);
        self.change.writes = None;
        let Some(prompt) = prompt.filter(|_| self.change.exchange.is_some()) else {
            return Ok(Some(compacted.unwrap_or_else(|| self.configured(InvocationDisposition::COMMITTED))));
        };
        let next = match compacted {
            Some(result) => Resume::Compacted(prompt, Box::new(result)),
            None => Resume::Configured(prompt),
        };
        self.resume_provider(live, next)
    }

    fn resume_provider(&mut self, live: &mut Session, next: Resume) -> Progress {
        let exchange = self.change.exchange.as_ref().expect("only paused exchanges resume");
        match self.change.stop.take_paused_turn(exchange) {
            Ok(Some(turn)) => {
                self.stage = Stage::Resuming { work: maybe_done(tokio::spawn(turn.resume())), next };
                Ok(None)
            }
            Ok(None) if matches!(next, Resume::Steering) => Err(StopError::Uncertain.into()),
            Ok(None) => self.resume(live, next, Ok(())),
            Err(error) => self.resume(live, next, Err(error.into())),
        }
    }

    fn resume(&mut self, live: &mut Session, next: Resume, resumed: Result<(), OperationError>) -> Progress {
        let exchange = self.change.exchange.as_ref().expect("exchange selected");
        let mut open = |prompt| {
            let slot = self.change.slot.take().expect("provider slot claimed");
            open_turn(live, exchange, prompt, None, slot).map_err(OperationError::Domain)
        };
        match next {
            Resume::Steering => {
                resumed?;
                self.stage = Stage::Replacing;
                Ok(None)
            }
            Resume::Compacted(prompt, result) => {
                resumed?;
                self.new_turn = open(prompt)?;
                Ok(Some(*result))
            }
            Resume::Configured(prompt) => match resumed.and_then(|()| open(prompt)) {
                Ok(Some(turn)) => self.await_acceptance(turn, None),
                Ok(None) => Ok(Some(self.configured(InvocationDisposition::COMMITTED))),
                Err(error) => {
                    tracing::warn!(%error, "could not resume the turn after changing settings");
                    Ok(Some(self.configured(InvocationDisposition::RESUME_FAILED)))
                }
            },
        }
    }

    fn replace_turn(&mut self, live: &mut Session, services: &SessionServices, events: &mut Vec<EditorUpdate>) -> Progress {
        let inputs = self.steering().expect("steering replacement").to_vec();
        let exchange = self.change.exchange.as_ref().expect("exchange selected");
        let interrupted = self.change.stop.interrupted_scope().ok_or(StopError::Uncertain)?;
        let slot = self.change.slot.take().expect("provider slot claimed");
        let started = start_steering_turn(live, services, events, exchange, &interrupted, &self.command.request.id, inputs, slot)?;
        match started {
            Some((turn, drafts)) => self.await_acceptance(turn, Some(drafts)),
            None => Ok(Some(Ok(NO_STEERING))),
        }
    }

    fn await_acceptance(&mut self, turn: QueuedTurn, drafts: Option<Vec<InputMessage>>) -> Progress {
        let submission = turn.request.prepared_submission().expect("replacement has a submission").clone();
        self.change.stop.remove_limit();
        self.stage = Stage::Accepting(StartedTurn {
            id: Some(turn.id),
            acceptance: submission.acceptance(),
            submission,
            drafts,
        });
        self.new_turn = Some(turn);
        Ok(None)
    }

    fn finish_send(&self, turn: StartedTurn, services: &SessionServices) -> Progress {
        // Acceptance can arrive in the same batch as the turn's end.
        let accepted = *turn.acceptance.borrow();
        if let Some(drafts) = &turn.drafts {
            if !accepted {
                return Err(unaccepted_steering(services, &turn, drafts));
            }
            return Ok(Some(Ok(CommandOutcome::Cancelled(CancellationOutcome::Stopped))));
        }
        let disposition = if accepted {
            InvocationDisposition::COMMITTED
        } else {
            InvocationDisposition::RESUME_FAILED
        };
        Ok(Some(self.configured(disposition)))
    }

    fn configured(&self, disposition: InvocationDisposition) -> Outcome {
        let Command::ConfigureSession(change) = &self.command.request.command else {
            unreachable!("the command changed configuration")
        };
        let result = match change {
            ConfigurationChange::Settings(patch) => ConfigurationOutcome::Settings {
                disposition, ask_model: patch.question_model(),
            },
            ConfigurationChange::Permission(PermissionChange::ExecutionPolicy { .. }) => {
                ConfigurationOutcome::ExecutionPolicy { disposition }
            }
            ConfigurationChange::Permission(PermissionChange::SetCheckEditing { enabled }) => {
                ConfigurationOutcome::CheckEditing {
                    enabled: *enabled, resume_failed: disposition == InvocationDisposition::RESUME_FAILED,
                }
            }
            _ => unreachable!("this setting cannot stop a turn"),
        };
        Ok(CommandOutcome::Configured(result))
    }

    fn cancel_for_rollback(
        &mut self,
        event: StopEvent,
        status: TurnStatus,
        live: &mut Session,
        services: &SessionServices,
        events: &mut Vec<EditorUpdate>,
    ) -> Progress {
        match self.change.stop.update(event, status, live, services)? {
            StopProgress::Waiting { events: changed } => events.extend(changed),
            StopProgress::Finished(_) => {
                self.change.stop.remove_limit();
                let lane = services.provider.lane.clone();
                self.stage = Stage::TakingProvider(maybe_done(Box::pin(async move {
                    tokio::time::timeout(ROLLBACK_LOCK_LIMIT, lane.write_owned()).await.map_err(|_| busy())
                })));
            }
        }
        Ok(None)
    }

    fn start_rollback(&mut self, live: &mut Session, provider: Option<OwnedRwLockWriteGuard<()>>) -> Progress {
        let rollback = self.rollback().expect("rollback command");
        let job = match super::rollback_job::rollback_job(live, rollback) {
            Ok(job) => job,
            Err(error) => return Ok(Some(Err(CommandError::Rollback(error)))),
        };
        self.change.stop.limit_work(ROLLBACK_WORK_LIMIT, || StopError::Overdue.into());
        self.stage = Stage::RollingBack(RollbackRun::start(job, provider));
        Ok(None)
    }

    fn save_rollback(&mut self, job: RollbackRun, live: &mut Session, services: &SessionServices) -> Progress {
        let (result, updates) = job.save(live, services).map_err(OperationError::WorkerFailed)?;
        if matches!(result, Err(RollbackError::RecoveryRequired)) {
            self.stage = Stage::RecoveryRequired;
        }
        self.change.stop.send_updates(updates);
        Ok(Some(result.map(CommandOutcome::Rollback).map_err(CommandError::Rollback)))
    }

    fn steering(&self) -> Option<&[InputId]> {
        match &self.command.request.command {
            Command::CancelExchange(request) => Some(&request.steering),
            _ => None,
        }
    }

    fn rollback(&self) -> Option<&RollbackCommand> {
        match &self.command.request.command {
            Command::Rollback(rollback) => Some(rollback),
            _ => None,
        }
    }

    /// Get the interrupted attempt that Stop can still name while no turn runs.
    pub(super) fn steering_request(&self) -> Option<uuid::Uuid> {
        self.steering()?;
        let target = self.command.stop_target.as_ref()?;
        Some(target.operation_id)
    }

    pub(super) fn can_stop(&self) -> bool {
        if self.rollback().is_some() {
            return false;
        }
        self.change.stop.can_stop() || self.steering().is_some() && self.handoff_input.is_none()
    }

    /// Check whether this event interrupts the turn for steering that is still pending.
    pub(super) fn starts_steering_collection(&self, event: &TurnCommandEvent) -> bool {
        self.steering().is_some() && matches!(event, TurnCommandEvent::Progress(StopEvent::Begin))
    }

    /// Check whether `turn` is the one this command opened.
    pub(super) fn allows_prompt(&self, turn: uuid::Uuid) -> bool {
        matches!(&self.stage, Stage::Accepting(started) if started.id == Some(turn))
    }

    pub(super) fn turn_not_started(&mut self, turn: uuid::Uuid) {
        if let Stage::Accepting(started) = &mut self.stage {
            started.id.take_if(|id| *id == turn);
        }
    }

    /// Pass Stop updates to the active turn in order.
    pub(super) fn take_turn_event(&mut self) -> Option<ExchangeEvent> {
        self.change.stop.take_turn_event()
    }

    pub(super) fn take_updates(&mut self) -> Vec<SessionUpdate> {
        self.change.stop.take_updates()
    }

    pub(super) fn take_new_turn(&mut self) -> Option<QueuedTurn> {
        self.new_turn.take()
    }

    /// Check whether the interrupted turn must not start more tools.
    pub(super) fn closes_tool_admission(&self) -> bool {
        self.change.stop.began()
            || self
                .rollback()
                .is_some_and(RollbackCommand::requires_collection)
    }

    /// Check whether this is a compaction that has not started.
    pub(super) fn compaction_waiting(&self) -> bool {
        matches!(self.command.request.command, Command::CompactContext(_))
            && (matches!(self.stage, Stage::Acquiring(_)) || self.change.waiting_for_pause())
    }

    /// Remember the turn to interrupt. Return false if it already took the steering.
    fn select_steered_turn(
        &mut self,
        status: &TurnStatus,
        running: Option<uuid::Uuid>,
        live: &mut Session,
        services: &SessionServices,
        events: &mut Vec<EditorUpdate>,
    ) -> Result<bool, OperationError> {
        let exchange = live.exchange.as_ref().and_then(|open| open.shared());
        let (Some(operation_id), Some(exchange), TurnStatus::Running(scope)) =
            (running, exchange.cloned(), status)
        else {
            return Ok(false);
        };
        let inputs = self.steering().unwrap_or_default();
        let (pending, changed) = super::exchange::turn_input::pending_restart_steering(live, scope, &exchange, &services.view.input, inputs)
            .map_err(OperationError::Domain)?;
        events.extend(changed);
        if pending {
            self.command.stop_target = Some(StopTargetId {
                operation_id,
                invocation: Some(scope.clone()),
            });
        }
        Ok(pending)
    }

    /// Answer now and retain only work that has already reached the provider or workspace.
    pub(super) fn into_stopped_work(self) -> (QueuedCommand, StoppedWork) {
        let mut work = self.change.into_stopped_work();
        match self.stage {
            Stage::RollingBack(job) => work.retain_change(Unrecorded::Rollback(job)),
            Stage::RecoveryRequired => work.retain_change(Unrecorded::RollbackFailed),
            Stage::Resuming { work: mut resume, .. } => work.retain_job(tokio::spawn(async move {
                (&mut resume).await;
                Pin::new(&mut resume).take_output().expect("resume is ready")
                    .map_err(|_| ProviderError::MutationUnconfirmed)?
            })),
            _ => {}
        }
        (self.command, work)
    }
}

/// Acquire the command permit before the provider read lane, matching provider recovery.
/// Steering already waited for command admission. A restore preview only needs the permit.
fn acquire(command: &Command, services: &SessionServices) -> Wait<Leases> {
    let command_lock = services.command_lock.clone();
    let provider = services.provider.clone();
    let steering = matches!(command, Command::CancelExchange(_));
    let preview = matches!(command, Command::Rollback(_));
    let local = matches!(command, Command::ConfigureSession(ConfigurationChange::Settings(patch)) if !patch.requires_command_lock());
    maybe_done(Box::pin(async move {
        let permit = if local || steering {
            None
        } else if preview {
            Some(tokio::time::timeout(ROLLBACK_LOCK_LIMIT, acquire_command(command_lock)).await.map_err(|_| busy())??)
        } else {
            Some(acquire_command(command_lock).await?)
        };
        let provider = if local || preview { None } else { Some(provider.read().await) };
        Ok(Leases { permit, provider })
    }))
}

fn busy() -> OperationError {
    StopError::Rejected(CommandError::ProviderBusy).into()
}

fn open_turn(
    live: &mut Session,
    exchange: &ExchangeId,
    prompt: String,
    steering: Option<&[InputId]>,
    slot: ProviderPermit,
) -> crate::error::Result<Option<QueuedTurn>> {
    if !super::exchange::open_exchange::can_resume_exchange(live, exchange)? {
        return Ok(None);
    }
    let (sink, updates) = super::updates::channel();
    let request = super::exchange::start::resume::resume_prompt(live, exchange, prompt, steering, sink)?;
    Ok(request.map(|request| QueuedTurn { id: uuid::Uuid::new_v4(), request, updates, provider_permit: slot }))
}

/// Open the turn that carries every steering draft still waiting, or give the drafts back.
fn start_steering_turn(
    live: &mut Session,
    services: &SessionServices,
    events: &mut Vec<EditorUpdate>,
    exchange: &ExchangeId,
    interrupted: &InvocationScope,
    command: &CommandId,
    mut inputs: Vec<InputId>,
    slot: ProviderPermit,
) -> Result<Option<(QueuedTurn, Vec<InputMessage>)>, OperationError> {
    let queue = services.view.input.clone();
    let mut drafts = queue.snapshot().map_err(OperationError::Domain)?.messages;
    drafts.retain(InputMessage::is_pending_steering);
    let named: HashSet<_> = inputs.iter().cloned().collect();
    let later = drafts.iter().map(|draft| draft.id.clone());
    inputs.extend(later.filter(|id| !named.contains(id)));
    let open = || {
        if !super::exchange::open_exchange::can_resume_exchange(live, exchange)? {
            return Ok(None);
        }
        let changed = super::exchange::turn_input::adopt_restart_steering(live, interrupted, &queue, command, &inputs)?;
        events.extend(changed);
        let turn = open_turn(live, exchange, CONTINUE_PROMPT.into(), Some(&inputs), slot)?;
        turn.map(Some).ok_or_else(|| {
            HarnessError::Rejected(
                "the selected exchange could not start its replacement".to_owned(),
            )
        })
    };
    match open() {
        Ok(turn) => Ok(turn.map(|turn| (turn, drafts))),
        Err(error) => Err(restore_steering(services, &drafts, error)),
    }
}

/// Give the drafts back if the provider can't have received them.
fn unaccepted_steering(
    services: &SessionServices,
    turn: &StartedTurn,
    drafts: &[InputMessage],
) -> OperationError {
    let Ok(record) = turn.submission.record() else {
        return OperationError::SteeringAcceptanceUnconfirmed;
    };
    if !matches!(
        record.send_state,
        SubmissionStatus::Prepared | SubmissionStatus::Cancelled
    ) {
        return OperationError::SteeringAcceptanceUnconfirmed;
    }
    let cause = record
        .error
        .as_deref()
        .unwrap_or("the replacement ended before provider dispatch");
    let error = HarnessError::Rejected(cause.to_owned());
    restore_steering(services, drafts, error)
}

fn restore_steering(
    services: &SessionServices,
    drafts: &[InputMessage],
    error: HarnessError,
) -> OperationError {
    if storage_failure(&error) {
        return OperationError::Domain(error);
    }
    let queue = &services.view.input;
    match queue.restore_unsent_steering(drafts, &format!("{error:#}")) {
        Ok(_) => OperationError::SteeringUnsent(error),
        Err(error) => OperationError::Domain(error),
    }
}
