//! Run the commands that may have to stop the running turn: settings, check editing, compaction,
//! rollback and steering that interrupts.
//!
//! Each command is one async function. Its job changes the session through [`StopSteps`].

use std::collections::HashSet;
use std::time::Duration;

use tokio::sync::OwnedSemaphorePermit;

use super::command::{
    CancellationOutcome, Command, CommandError, CommandId, CommandOutcome, ConfigurationChange,
    ConfigurationOutcome, ContextCompactionOutcome, ExecutionPolicyChange, InputId,
    InvocationDisposition, PermissionChange, SessionConfigurationPatch,
};
use super::command_queue::{QueuedCommand, StopTargetId};
use super::compaction::{check_compaction, compact_context};
use super::failure::{OperationError, StopError, storage_failure};
use super::input::InputMessage;
use super::input_command::InputCommandRun;
use super::provider::submission::SubmissionStatus;
use super::provider::tool_admission::WriteScopeDrain;
use super::provider::{ExchangeId, InvocationScope, ProviderReadGuard};
use super::provider_slot::ProviderPermit;
use super::rollback::RollbackCommand;
use super::rollback_job::roll_back;
use super::services::SessionServices;
use super::settings::{
    check_settings, required_stop, save_settings, send_settings, settings_error,
};
use super::turn_stop::{
    CommandPermit, NewTurn, PAUSE, SessionLocks, StartedTurn, StopChange, StopEvent, StopOutcome,
    StopProgress, StopPurpose, StopScope, StopSteps, StoppedWork, TurnStatus, TurnStop, stop_turn,
};
use super::updates::SessionUpdate;
use super::{EditorUpdate, ExchangeEvent, PolicyBaseline, Session};
use crate::error::HarnessError;

const SETTINGS_LIMIT: Duration = Duration::from_secs(30);

const CONTINUE_PROMPT: &str = "Continue the interrupted response from the recorded work. Apply any steering included with this request. Do not repeat completed actions.";

/// Change settings, pausing the turn only if they can't apply while it runs.
async fn change_settings(
    steps: &StopSteps,
    locks: SessionLocks,
    command: CommandId,
    change: SettingsChange,
) -> Result<InvocationDisposition, OperationError> {
    let (permit, provider) = if change.requires_command_lock() {
        let (permit, provider) = locks.lock().await?;
        (permit, Some(provider))
    } else {
        (None, None)
    };
    let (patch, mut policy) = change.resolve(steps).await?;
    let settings = check_settings(steps, &patch).await?;
    let Some(purpose) = required_stop(&settings) else {
        let sent = send_settings(steps, settings).await?;
        steps
            .apply(move |scope| {
                save_settings(scope, sent)?;
                finish_change(scope, &command, None, policy.as_ref())
            })
            .await?;
        return Ok(InvocationDisposition::COMMITTED);
    };
    let mut writes = None;
    let mut paused = None;
    let mut running = true;
    if purpose == StopPurpose::WriteScope {
        (writes, running) = drain_writes(steps, &mut policy).await?;
    }
    if running {
        paused = Some(pause_turn(steps, &locks, purpose, permit, provider).await?);
    }
    // The turn can have changed the session before it stopped.
    let settings = check_settings(steps, &patch).await?;
    let sent = send_settings(steps, settings).await?;
    let (exchange, slot) = paused.unzip();
    let exchange = exchange.flatten();
    let target = exchange.clone();
    let prompt = steps.apply(move |scope| {
        save_settings(scope, sent)?;
        finish_change(scope, &command, target.as_ref(), policy.as_ref())
    });
    let prompt = prompt.await?;
    drop(writes);
    Ok(continue_exchange(steps, exchange, prompt, slot).await)
}

/// Turn check editing on or off for the running exchange.
async fn set_check_editing(
    steps: &StopSteps,
    locks: SessionLocks,
    command: CommandId,
    enabled: bool,
) -> Result<InvocationDisposition, OperationError> {
    let (permit, provider) = locks.lock().await?;
    let (exchange, slot) = pause_turn(steps, &locks, PAUSE, permit, Some(provider)).await?;
    let target = exchange.clone();
    let prompt = steps.apply(move |scope| {
        scope
            .live
            .set_check_editing(enabled)
            .map_err(OperationError::Domain)?;
        finish_change(scope, &command, target.as_ref(), None)
    });
    let prompt = prompt.await?;
    Ok(continue_exchange(steps, exchange, prompt, Some(slot)).await)
}

/// Compact the context between two provider turns. A failed compaction still resumes the turn.
async fn compact(steps: &StopSteps, locks: SessionLocks, command: CommandId) -> CommandResult {
    let (permit, provider) = locks.lock().await?;
    steps.apply(check_compaction).await?;
    let (exchange, slot) = pause_turn(steps, &locks, PAUSE, permit, Some(provider)).await?;
    let compacted = compact_context(steps, exchange.clone()).await?;
    let target = exchange.clone();
    let prompt = steps.apply(move |scope| {
        scope.remove_limit();
        finish_change(scope, &command, target.as_ref(), None)
    });
    if let (Some(prompt), Some(exchange)) = (prompt.await?, exchange) {
        resume_exchange(steps, exchange, prompt, slot).await?;
    }
    Ok(match compacted {
        Ok(compaction) => Ok(CommandOutcome::Compacted(ContextCompactionOutcome {
            compaction,
            disposition: InvocationDisposition::COMMITTED,
        })),
        Err(error) => Err(CommandError::Compaction(error.failure)),
    })
}

/// Interrupt the turn, then continue its exchange with the steering the user sent.
async fn restart_with_steering(
    steps: &StopSteps,
    locks: SessionLocks,
    command: CommandId,
    inputs: Vec<InputId>,
) -> CommandResult {
    let provider = locks.read_provider().await;
    // The command that queued this steering already waited for the session lock.
    let permit = CommandPermit::Held(None);
    let stopped = stop_turn(steps, StopPurpose::Steer, permit, Some(provider)).await?;
    let StopOutcome::Paused {
        exchange: Some(exchange),
    } = stopped
    else {
        return Ok(Ok(NO_STEERING));
    };
    let slot = locks.take_slot().await?;
    let target = exchange.clone();
    let paused = steps.apply(move |scope| {
        let turn = scope.take_paused_turn(&target)?;
        turn.zip(scope.interrupted_scope())
            .ok_or(StopError::Uncertain.into())
    });
    let (turn, interrupted) = paused.await?;
    turn.resume()
        .await
        .map_err(|error| OperationError::Domain(error.into()))?;
    let started = steps.replace_turn(move |scope| {
        start_steering_turn(scope, &exchange, &interrupted, &command, inputs, slot)
    });
    let Some((mut turn, drafts)) = started.await? else {
        return Ok(Ok(NO_STEERING));
    };
    if turn.accepted().await {
        return Ok(Ok(CommandOutcome::Cancelled(CancellationOutcome::Stopped)));
    }
    let restored = steps.apply(move |scope| Err(unaccepted_steering(scope, &turn, &drafts)));
    restored.await
}

const NO_STEERING: CommandOutcome = CommandOutcome::Cancelled(CancellationOutcome::NoWork);

pub(super) type CommandResult = Result<Result<CommandOutcome, CommandError>, OperationError>;

enum SettingsChange {
    Patch(Box<SessionConfigurationPatch>),
    ExecutionPolicy(ExecutionPolicyChange),
}

impl SettingsChange {
    fn requires_command_lock(&self) -> bool {
        match self {
            Self::Patch(patch) => patch.requires_command_lock(),
            Self::ExecutionPolicy(_) => true,
        }
    }

    /// Get the patch, and the policy it replaces if the user changed permissions.
    async fn resolve(
        self,
        steps: &StopSteps,
    ) -> Result<(SessionConfigurationPatch, Option<PolicyBaseline>), OperationError> {
        let change = match self {
            Self::Patch(patch) => return Ok((*patch, None)),
            Self::ExecutionPolicy(change) => change,
        };
        steps
            .apply(move |scope| {
                let patch = scope
                    .live
                    .permission_settings_patch(change)
                    .map_err(OperationError::Validation)?;
                Ok((patch, Some(scope.live.permission_baseline())))
            })
            .await
    }
}

/// Let started file writes finish under the old write scope. Return whether a turn still runs.
async fn drain_writes(
    steps: &StopSteps,
    policy: &mut Option<PolicyBaseline>,
) -> Result<(Option<WriteScopeDrain>, bool), OperationError> {
    let drain = steps.apply(|scope| {
        let policy = scope.live.permission_baseline();
        let TurnStatus::Running(turn) = &scope.status else {
            return Ok((policy, None));
        };
        let events = scope.services.provider_events.current();
        let drain = events
            .tool_admission(turn)
            .map_err(|error| OperationError::Domain(error.into()))?
            .ok_or(OperationError::ProviderUnavailable)?
            .drain_write_scope()
            .map_err(OperationError::Domain)?;
        scope.allow_stop();
        scope.remove_limit();
        Ok((policy, Some(drain)))
    });
    let (current, drain) = drain.await?;
    policy.get_or_insert(current);
    if let Some(drain) = &drain {
        tokio::select! {
            biased;
            settled = drain.settled() => settled.map_err(OperationError::Domain)?,
            ended = steps.wait_for_turn_end() => ended?,
        }
    }
    let running = steps.apply(|scope| {
        scope.limit_work(SETTINGS_LIMIT, || OperationError::JobDeadline);
        Ok(!matches!(scope.status, TurnStatus::Idle))
    });
    Ok((drain, running.await?))
}

/// Stop the turn and take the provider. Return the exchange that can continue afterwards.
pub(super) async fn pause_turn(
    steps: &StopSteps,
    locks: &SessionLocks,
    purpose: StopPurpose,
    permit: Option<OwnedSemaphorePermit>,
    provider: Option<ProviderReadGuard>,
) -> Result<(Option<ExchangeId>, ProviderPermit), OperationError> {
    steps
        .apply(|scope| match scope.status {
            TurnStatus::Blocked => Err(StopError::Rejected(CommandError::StopFailed).into()),
            _ => Ok(()),
        })
        .await?;
    match stop_turn(steps, purpose, CommandPermit::Held(permit), provider).await? {
        StopOutcome::Paused { exchange } => Ok((exchange, locks.take_slot().await?)),
        StopOutcome::Cancelled => unreachable!("a settings change only pauses the exchange"),
    }
}

/// Publish a saved change. Return the prompt that tells the model about it, if a turn continues.
fn finish_change(
    scope: &mut StopScope<'_>,
    command: &CommandId,
    exchange: Option<&ExchangeId>,
    policy: Option<&PolicyBaseline>,
) -> Result<Option<String>, OperationError> {
    let mut updates = Vec::new();
    let prompt = scope
        .live
        .finish_configuration(Some(command), exchange, policy, &mut updates)
        .map_err(OperationError::Domain)?;
    scope.send_updates(updates);
    Ok(prompt)
}

/// Continue the paused exchange and wait for the provider. The change stays saved either way.
async fn continue_exchange(
    steps: &StopSteps,
    exchange: Option<ExchangeId>,
    prompt: Option<String>,
    slot: Option<ProviderPermit>,
) -> InvocationDisposition {
    let (Some(exchange), Some(prompt), Some(slot)) = (exchange, prompt, slot) else {
        return InvocationDisposition::COMMITTED;
    };
    let resumed = match resume_exchange(steps, exchange, prompt, slot).await {
        Ok(Some(mut turn)) => turn.accepted().await,
        Ok(None) => true,
        Err(error) => {
            tracing::warn!(%error, "could not resume the turn after changing settings");
            false
        }
    };
    if resumed {
        InvocationDisposition::COMMITTED
    } else {
        InvocationDisposition::RESUME_FAILED
    }
}

/// Open the exchange's next turn. Return `None` if the exchange can no longer continue.
async fn resume_exchange(
    steps: &StopSteps,
    exchange: ExchangeId,
    prompt: String,
    slot: ProviderPermit,
) -> Result<Option<StartedTurn>, OperationError> {
    let target = exchange.clone();
    let paused = steps.apply(move |scope| Ok(scope.take_paused_turn(&target)?));
    if let Some(turn) = paused.await? {
        turn.resume()
            .await
            .map_err(|error| OperationError::Domain(error.into()))?;
    }
    steps
        .apply(move |scope| {
            open_turn(scope, &exchange, prompt, None, slot).map_err(OperationError::Domain)
        })
        .await
}

fn open_turn(
    scope: &mut StopScope<'_>,
    exchange: &ExchangeId,
    prompt: String,
    steering: Option<&[InputId]>,
    slot: ProviderPermit,
) -> crate::error::Result<Option<StartedTurn>> {
    if !scope.live.can_resume_exchange(exchange)? {
        return Ok(None);
    }
    let (sink, updates) = super::updates::channel();
    let request = scope.live.resume_prompt(exchange, prompt, steering, sink)?;
    scope.remove_limit();
    Ok(request.map(|request| scope.start_turn(request, updates, slot)))
}

/// Open the turn that carries every steering draft still waiting, or give the drafts back.
fn start_steering_turn(
    scope: &mut StopScope<'_>,
    exchange: &ExchangeId,
    interrupted: &InvocationScope,
    command: &CommandId,
    mut inputs: Vec<InputId>,
    slot: ProviderPermit,
) -> Result<Option<(StartedTurn, Vec<InputMessage>)>, OperationError> {
    let queue = scope.services.view.input.clone();
    let mut drafts = queue.snapshot().map_err(OperationError::Domain)?.messages;
    drafts.retain(InputMessage::is_pending_steering);
    let named: HashSet<_> = inputs.iter().cloned().collect();
    let later = drafts.iter().map(|draft| draft.id.clone());
    inputs.extend(later.filter(|id| !named.contains(id)));
    let open = || {
        if !scope.live.can_resume_exchange(exchange)? {
            return Ok(None);
        }
        let events = scope
            .live
            .adopt_restart_steering(interrupted, &queue, command, &inputs)?;
        scope.events.extend(events);
        let turn = open_turn(scope, exchange, CONTINUE_PROMPT.into(), Some(&inputs), slot)?;
        turn.map(Some).ok_or_else(|| {
            HarnessError::Rejected(
                "the selected exchange could not start its replacement".to_owned(),
            )
        })
    };
    match open() {
        Ok(turn) => Ok(turn.map(|turn| (turn, drafts))),
        Err(error) => Err(restore_steering(scope.services, &drafts, error)),
    }
}

/// Give the drafts back if the provider can't have received them.
fn unaccepted_steering(
    scope: &StopScope<'_>,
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
    restore_steering(scope.services, drafts, error)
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

pub(super) type TurnCommandEvent = StopEvent<Result<CommandOutcome, CommandError>>;

/// One of these commands and the job that runs it.
pub(super) struct TurnCommandRun {
    pub(super) command: QueuedCommand,
    /// A prompt that was submitted before the steering turn opened, so that it can join it.
    pub(super) handoff_input: Option<InputCommandRun>,
    job: TurnStop<Result<CommandOutcome, CommandError>>,
    /// The job is ready to open its turn, but earlier steering is still settling.
    replacement: Option<StopChange>,
    compaction_started: bool,
}

impl TurnCommandRun {
    pub(super) fn start(command: QueuedCommand, services: &SessionServices) -> Self {
        let id = command.request.id.clone();
        let locks = SessionLocks::new(services);
        let deadline = Some(command.admitted_at + SETTINGS_LIMIT);
        let job = match &command.request.command {
            Command::ConfigureSession(ConfigurationChange::Settings(patch)) => {
                let ask_model = patch.question_model();
                let change = SettingsChange::Patch(patch.clone());
                TurnStop::change_for(id.clone(), deadline, |steps| async move {
                    let changed = change_settings(&steps, locks, id, change).await;
                    let disposition = changed.map_err(settings_error)?;
                    Ok(Ok(CommandOutcome::Configured(
                        ConfigurationOutcome::Settings {
                            disposition,
                            ask_model,
                        },
                    )))
                })
            }
            Command::ConfigureSession(ConfigurationChange::Permission(
                PermissionChange::ExecutionPolicy { change },
            )) => {
                let change = SettingsChange::ExecutionPolicy(*change);
                TurnStop::change_for(id.clone(), deadline, |steps| async move {
                    let changed = change_settings(&steps, locks, id, change).await;
                    let disposition = changed.map_err(settings_error)?;
                    Ok(Ok(CommandOutcome::Configured(
                        ConfigurationOutcome::ExecutionPolicy { disposition },
                    )))
                })
            }
            Command::ConfigureSession(ConfigurationChange::Permission(
                PermissionChange::SetCheckEditing { enabled },
            )) => {
                let enabled = *enabled;
                TurnStop::change_for(id.clone(), deadline, move |steps| async move {
                    let disposition = set_check_editing(&steps, locks, id, enabled).await?;
                    Ok(Ok(CommandOutcome::Configured(
                        ConfigurationOutcome::CheckEditing {
                            enabled,
                            resume_failed: disposition == InvocationDisposition::RESUME_FAILED,
                        },
                    )))
                })
            }
            Command::Rollback(rollback) => {
                let rollback = rollback.clone();
                let permit = CommandPermit::Acquire(services.command_lock.clone());
                let stops_turn = rollback.requires_collection();
                let run =
                    |steps: StopSteps| async move { roll_back(&steps, rollback, permit).await };
                if stops_turn {
                    TurnStop::cancel_for(id, run)
                } else {
                    TurnStop::change_for(id, None, run)
                }
            }
            Command::CompactContext(_) => {
                TurnStop::change_for(id.clone(), None, |steps| async move {
                    compact(&steps, locks, id).await
                })
            }
            Command::CancelExchange(request) if !request.steering.is_empty() => {
                let inputs = request.steering.clone();
                TurnStop::change_for(id.clone(), None, |steps| async move {
                    restart_with_steering(&steps, locks, id, inputs).await
                })
            }
            _ => unreachable!("this command never stops a turn"),
        };
        Self {
            command,
            handoff_input: None,
            job,
            replacement: None,
            compaction_started: false,
        }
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
        self.job.can_stop() || self.steering().is_some() && self.handoff_input.is_none()
    }

    /// Check whether this event interrupts the turn for steering that is still pending.
    pub(super) fn starts_steering_collection(&self, event: &TurnCommandEvent) -> bool {
        self.steering().is_some() && matches!(event, StopEvent::Begin(_))
    }

    /// Check whether `turn` is the one this command opened.
    pub(super) fn allows_prompt(&self, turn: uuid::Uuid) -> bool {
        self.job.started(turn)
    }

    pub(super) fn turn_not_started(&mut self, turn: uuid::Uuid) {
        self.job.turn_not_started(turn);
    }

    /// Pass Stop updates to the active turn in order.
    pub(super) fn take_turn_event(&mut self) -> Option<ExchangeEvent> {
        self.job.take_turn_event()
    }

    pub(super) fn take_updates(&mut self) -> Vec<SessionUpdate> {
        self.job.take_updates()
    }

    pub(super) fn take_new_turn(&mut self) -> Option<NewTurn> {
        self.job.take_new_turn()
    }

    /// Check whether the interrupted turn must not start more tools.
    pub(super) fn closes_tool_admission(&self) -> bool {
        self.job.began()
            || self
                .rollback()
                .is_some_and(RollbackCommand::requires_collection)
    }

    /// Check whether this is a compaction that has not started.
    pub(super) fn compaction_waiting(&self) -> bool {
        matches!(self.command.request.command, Command::CompactContext(_))
            && !self.compaction_started
    }

    /// Wait for the job's next request. `with_checks` also counts running checks as work.
    pub(super) async fn next(
        &mut self,
        turn: &TurnStatus,
        with_checks: &TurnStatus,
        steering_active: bool,
    ) -> TurnCommandEvent {
        if self.replacement.is_none() {
            let status = if self.job.stops_checks() {
                with_checks
            } else {
                turn
            };
            match self.job.next(status.clone()).await {
                StopEvent::Replace(change) => self.replacement = Some(change),
                event => return event,
            }
        }
        // The new turn can only adopt a steer once its old delivery has settled.
        if steering_active {
            return std::future::pending().await;
        }
        StopEvent::Replace(self.replacement.take().expect("set above"))
    }

    /// Wait again before opening the new turn, because more input can join it.
    pub(super) fn hold(&mut self, event: TurnCommandEvent) {
        if let StopEvent::Replace(change) = event {
            self.replacement = Some(change);
        }
    }

    /// Apply the job's next request. Return the command's result once it has one.
    pub(super) fn update(
        &mut self,
        event: TurnCommandEvent,
        status: TurnStatus,
        running: Option<uuid::Uuid>,
        live: &mut Session,
        services: &SessionServices,
        events: &mut Vec<EditorUpdate>,
    ) -> Result<Option<Result<CommandOutcome, CommandError>>, OperationError> {
        if self.starts_steering_collection(&event)
            && !self.select_steered_turn(&status, running, live, services, events)?
        {
            return Ok(Some(Ok(NO_STEERING)));
        }
        let progress = self.job.update(event, status, live, services)?;
        self.compaction_started |= self.job.working();
        match progress {
            StopProgress::Waiting { events: changed } => {
                events.extend(changed);
                Ok(None)
            }
            StopProgress::Finished(result) => Ok(Some(result)),
        }
    }

    /// Keep a result that arrived while session storage was unavailable.
    pub(super) fn keep(&mut self, event: TurnCommandEvent) {
        self.job.keep(event);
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
        let (pending, changed) = live
            .pending_restart_steering(scope, &exchange, &services.view.input, inputs)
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

    /// Answer the caller now, and let the job finish its provider work.
    pub(super) fn into_stopped_work(self) -> (QueuedCommand, StoppedWork) {
        (self.command, self.job.into_stopped_work())
    }
}
