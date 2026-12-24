//! Apply native configuration through owner-controlled validation, collection, and replacement scheduling.

use super::command::{
    Command, CommandError, CommandOutcome, ConfigurationChange, ConfigurationOutcome,
    ContextCompactionOutcome, InputId, InvocationDisposition, PermissionChange,
};
use super::compaction::{CompactionEvent, CompactionProgress, ContextCompactionRun};
use super::failure::OperationError;
use super::command_queue::QueuedCommand;
use super::provider::ProviderReadGuard;
use super::services::SessionServices;
use super::settings::{SettingsEvent, SettingsProgress, SettingsRun};
use super::exchange_stop::{
    ExchangeStop, StoppedWork, StopIntent, StopEvent, StopError,
    StopOutcome, StopProgress, TurnStatus,
};
use crate::session::provider::ExchangeId;
use crate::session::provider_slot::ProviderPermit;
use crate::session::{
    Session, ForegroundTurn,
    updates::{SessionUpdate, SessionUpdateStream},
};
use forge_protocol::message::SessionEvent;
use std::collections::HashSet;

/// Retain one configuration command through validation, collection, commit, and replacement scheduling.
pub(super) struct NativeCommandRun {
    /// Durable command identity and every attached completion observer.
    pub(super) command: QueuedCommand,
    /// A submit admitted before replacement dispatch and still preparing its draft.
    pub(super) handoff_input: Option<super::input_command::InputCommandRun>,
    stop: Option<ExchangeStop>,
    write_scope_change: bool,
    /// The change applies on the existing native process, so checks keep running.
    settled_change: bool,
    write_drain: Option<crate::session::provider::tool_admission::WriteScopeDrain>,
    work: NativeWork,
    stage: NativeCommandStage,
    steering_replacement: Option<SteeringReplacement>,
    selected: Option<ExchangeId>,
    /// Execution policy observed when a permission change resolved, before its commit.
    policy_baseline: Option<crate::session::PolicyBaseline>,
    provider_permit: Option<ProviderPermit>,
    provider_guard: Option<ProviderReadGuard>,
    control: Option<tokio::sync::OwnedSemaphorePermit>,
    deadline: Option<tokio::time::Instant>,
}

struct SteeringReplacement {
    submission: std::sync::Arc<crate::session::provider::submission::Submission>,
    drafts: Vec<crate::session::input::InputMessage>,
}

impl NativeCommandRun {
    /// Identify the stopped attempt while the replacement has not yet been dispatched.
    pub(super) fn steering_foreground(&self) -> Option<uuid::Uuid> {
        if matches!(self.work, NativeWork::SteeringInterrupt { .. }) {
            self.command
                .stop_target
                .as_ref()
                .map(|target| target.foreground)
        } else {
            None
        }
    }
    /// Allow Stop before the session applies the new setting.
    pub(super) fn can_stop(&self) -> bool {
        (matches!(self.work, NativeWork::SteeringInterrupt { .. }) && self.handoff_input.is_none())
            || matches!(
                self.stage,
                NativeCommandStage::DrainingWriteScope | NativeCommandStage::Collecting
            )
            || self.write_scope_change && self.stop.is_some()
    }

    /// Identify the last point at which an ordered submit can join the replacement turn.
    pub(super) fn preparing_steering_replacement(&self) -> bool {
        matches!(self.work, NativeWork::SteeringInterrupt { .. })
            && matches!(self.stage, NativeCommandStage::PreparingReplacement { .. })
    }

    /// Report whether this event can send the interrupt for pending steering.
    pub(super) fn starts_steering_collection(&self, event: &NativeCommandEvent) -> bool {
        matches!(self.work, NativeWork::SteeringInterrupt { .. })
            && matches!(
                event,
                NativeCommandEvent::Stop(StopEvent::Acquired(
                    super::exchange_stop::Acquisition::Ready(_)
                ))
            )
    }

    /// Authorize only the replacement foreground prepared by this active command's current stage.
    pub(super) fn authorizes_foreground(&self, work: uuid::Uuid) -> bool {
        matches!(self.stage, NativeCommandStage::Scheduled { work: expected }
            | NativeCommandStage::AwaitingReplay { work: expected, .. } if expected == work)
    }

    /// Fail the committed change's replay if its foreground ended without accepting input.
    pub(super) fn command_not_started(&mut self, work: uuid::Uuid) {
        if matches!(&self.stage, NativeCommandStage::AwaitingReplay { work: expected, acceptance }
            if *expected == work && !*acceptance.borrow())
        {
            self.stage = NativeCommandStage::ReplayFailed;
        }
    }
    /// Transfer collection decisions to the owner-held foreground in source order.
    pub(super) fn take_collection_signal(
        &mut self,
    ) -> Option<crate::session::ForegroundSignal> {
        self.stop
            .as_mut()
            .and_then(ExchangeStop::take_collection_signal)
    }
    /// Keep new tool effects closed while this command owns native collection or replacement.
    pub(super) fn closes_tool_admission(&self) -> bool {
        self.stop.is_some()
    }

    /// Keep independently owned check processes running through a provider turn restart.
    ///
    /// Only a change that restarts the provider process stops checks.
    pub(super) fn preserves_checks(&self) -> bool {
        self.write_scope_change
            || self.settled_change
            || matches!(self.work, NativeWork::SteeringInterrupt { .. })
    }
    /// Preserve an already-yielded collection result when its owner cannot certify storage.
    pub(super) fn retain_stop_event(&mut self, event: StopEvent) {
        self.stop
            .as_mut()
            .expect("the provider command is waiting for Stop")
            .retain_uncommitted(event);
    }
    /// Retire yielded acquisition handles before fallible owner checks can transfer the command to cleanup.
    pub(super) fn consume_completed_worker(&mut self, event: &NativeCommandEvent) {
        if matches!(
            event,
            NativeCommandEvent::Control(_)
                | NativeCommandEvent::ProviderRead(_)
                | NativeCommandEvent::ProviderSlot(_)
                | NativeCommandEvent::ReplacementAuthorized { .. }
        ) {
            self.stage = NativeCommandStage::Consumed;
        }
    }

    /// Report whether this command is a compaction whose attempt has yet to start.
    pub(super) fn compaction_waiting(&self) -> bool {
        matches!(&self.work, NativeWork::Compaction(run) if run.awaiting_start())
    }

    /// Acquire exclusive control before locking the provider for settings changes.
    pub(super) fn start(command: QueuedCommand, services: &SessionServices) -> Self {
        let (work, requires_control) = match &command.request.command {
            Command::CancelExchange(request) if !request.steering.is_empty() => (
                NativeWork::SteeringInterrupt {
                    inputs: request.steering.clone(),
                },
                true,
            ),
            Command::ConfigureSession(ConfigurationChange::Settings(patch)) => (
                NativeWork::Settings(Box::new(SettingsRun::new(
                    command.request.id.clone(),
                    patch.as_ref().clone(),
                    command.admitted_at,
                ))),
                patch.requires_provider_control(),
            ),
            Command::ConfigureSession(ConfigurationChange::Permission(
                PermissionChange::ExecutionPolicy { .. },
            )) => (NativeWork::Permission, true),
            Command::ConfigureSession(ConfigurationChange::Permission(
                PermissionChange::SetCheckEditing { enabled },
            )) => (NativeWork::CheckEditing(*enabled), true),
            Command::CompactContext(_) => {
                (NativeWork::Compaction(ContextCompactionRun::new()), true)
            }
            Command::ConfigureSession(
                ConfigurationChange::Permission(PermissionChange::ToggleTuiTest)
                | ConfigurationChange::CheckPreferences(_),
            )
            | Command::ContinueWorkflow(_)
            | Command::Rollback(_)
            | Command::Task(_)
            | Command::CancelExchange(_)
            | Command::Input { .. } => unreachable!(
                "native lifecycle owns only settings, execution policy, and compaction"
            ),
        };
        let stage = if matches!(work, NativeWork::SteeringInterrupt { .. }) {
            NativeCommandStage::ReadingProvider(services.provider.start_read())
        } else if requires_control {
            let control = services.control.clone();
            NativeCommandStage::AcquiringControl(tokio::spawn(async move {
                control
                    .acquire_owned()
                    .await
                    .map_err(|_| CommandError::ProviderBusy)
            }))
        } else {
            NativeCommandStage::Work
        };
        let deadline = matches!(command.request.command, Command::ConfigureSession(_))
            .then_some(command.admitted_at + std::time::Duration::from_secs(30));
        Self {
            command,
            handoff_input: None,
            stop: None,
            write_scope_change: false,
            settled_change: false,
            write_drain: None,
            work,
            stage,
            steering_replacement: None,
            selected: None,
            policy_baseline: None,
            provider_permit: None,
            provider_guard: None,
            control: None,
            deadline,
        }
    }

    /// Await one fact while the session driver continues consuming provider events and commands.
    pub(super) async fn next(&mut self, foreground: TurnStatus) -> NativeCommandEvent {
        let deadline = self.deadline.filter(|_| {
            !matches!(
                self.stage,
                NativeCommandStage::DrainingWriteScope | NativeCommandStage::AwaitingReplay { .. }
            )
        });
        tokio::select! {
            biased;
            event = self.next_stage(foreground) => event,
            () = async { match deadline {
                Some(deadline) => tokio::time::sleep_until(deadline).await,
                None => std::future::pending().await,
            } } => NativeCommandEvent::Deadline,
        }
    }

    /// Consume available stage evidence before observing configuration expiry.
    async fn next_stage(&mut self, foreground: TurnStatus) -> NativeCommandEvent {
        match &mut self.stage {
            NativeCommandStage::AcquiringControl(task) => NativeCommandEvent::Control(
                task.await
                    .unwrap_or(Err(CommandError::ProviderBusy)),
            ),
            NativeCommandStage::ReadingProvider(task) => NativeCommandEvent::ProviderRead(
                task.await.map_err(|_| CommandError::ProviderBusy),
            ),
            NativeCommandStage::Work => match &mut self.work {
                NativeWork::Settings(run) => NativeCommandEvent::Settings(run.next().await),
                NativeWork::Compaction(run) => NativeCommandEvent::Compaction(run.next().await),
                NativeWork::Permission
                | NativeWork::CheckEditing(_)
                | NativeWork::SteeringInterrupt { .. } => {
                    unreachable!("permission intent resolves before its native work stage")
                }
            },
            NativeCommandStage::Collecting => NativeCommandEvent::Stop(
                self.stop
                    .as_mut()
                    .expect("the provider command is waiting for Stop")
                    .next(foreground.clone())
                    .await,
            ),
            NativeCommandStage::DrainingWriteScope => {
                let result = match (foreground, &self.write_drain) {
                    (TurnStatus::Idle | TurnStatus::Blocked, _) => Ok(()),
                    (_, Some(drain)) => drain.settled().await,
                    (_, None) => unreachable!("write drain must own its admission state"),
                };
                NativeCommandEvent::WriteScopeDrained(result)
            }
            NativeCommandStage::AcquiringProviderSlot(task) => NativeCommandEvent::ProviderSlot(
                task.await
                    .unwrap_or(Err(CommandError::ProviderBusy)),
            ),
            NativeCommandStage::AuthorizingReplacement { task, prompt } => {
                NativeCommandEvent::ReplacementAuthorized {
                    result: task.await.unwrap_or(Err(
                        crate::session::provider::ProviderError::MutationUnconfirmed,
                    )),
                    prompt: prompt.clone(),
                }
            }
            NativeCommandStage::AwaitingReplay { acceptance, .. } => {
                match acceptance.wait_for(|accepted| *accepted).await {
                    Ok(_) => NativeCommandEvent::ReplayAccepted,
                    Err(_) => NativeCommandEvent::ReplayFailed,
                }
            }
            NativeCommandStage::PreparingReplacement { .. }
            | NativeCommandStage::Ready(_)
            | NativeCommandStage::Scheduled { .. } => NativeCommandEvent::Ready,
            NativeCommandStage::ReplayFailed => NativeCommandEvent::ReplayFailed,
            NativeCommandStage::Consumed => std::future::pending().await,
        }
    }

    /// Commit policy and stage effects only in the unique session update owner.
    pub(super) fn update(
        &mut self,
        event: NativeCommandEvent,
        foreground: TurnStatus,
        running: Option<(uuid::Uuid, &super::Exchange)>,
        live: &mut Session,
        services: &SessionServices,
        storage_available: bool,
    ) -> Result<NativeCommandProgress, OperationError> {
        let event = match event {
            NativeCommandEvent::Stop(event) if !storage_available => {
                self.retain_stop_event(event);
                return Err(OperationError::StorageUncommitted);
            }
            event => event,
        };
        self.consume_completed_worker(&event);
        match event {
            NativeCommandEvent::Deadline => {
                if let Some(stop) = self.stop.as_mut() {
                    stop.report_collection_timeout(live)?;
                }
                Err(OperationError::JobDeadline)
            }
            NativeCommandEvent::Control(result) => {
                self.control = Some(result.map_err(|error| {
                    OperationError::Stop(StopError::Rejected(error))
                })?);
                // Writers take these locks in the same order.
                self.stage = NativeCommandStage::ReadingProvider(services.provider.start_read());
                Ok(NativeCommandProgress::Waiting {
                    events: Vec::new(),
                    updates: Vec::new(),
                })
            }
            NativeCommandEvent::ProviderRead(result) => {
                self.provider_guard = Some(result.map_err(|error| {
                    OperationError::Stop(StopError::Rejected(error))
                })?);
                if matches!(self.work, NativeWork::SteeringInterrupt { .. }) {
                    if matches!(foreground, TurnStatus::Blocked) {
                        return Ok(no_steering_work());
                    }
                    return self.begin_collection(
                        StopIntent::SteeringInterrupt,
                        foreground,
                        services,
                    );
                }
                if matches!(self.work, NativeWork::CheckEditing(_)) {
                    self.settled_change = true;
                    return self.begin_collection(
                        StopIntent::Reconfigure {
                            checks: super::exchange_stop::CheckCollectionPolicy::Preserve,
                        },
                        foreground,
                        services,
                    );
                }
                if matches!(self.work, NativeWork::Permission) {
                    let Command::ConfigureSession(ConfigurationChange::Permission(
                        PermissionChange::ExecutionPolicy { change },
                    )) = &self.command.request.command
                    else {
                        unreachable!(
                            "only permission intent requires execution-time settings resolution"
                        )
                    };
                    let patch = live
                        .permission_settings_patch(*change)
                        .map_err(OperationError::Validation)?;
                    self.policy_baseline = Some(live.permission_baseline());
                    self.work = NativeWork::Settings(Box::new(SettingsRun::new(
                        self.command.request.id.clone(),
                        patch,
                        self.command.admitted_at,
                    )));
                }
                self.stage = NativeCommandStage::Work;
                Ok(NativeCommandProgress::Waiting {
                    events: Vec::new(),
                    updates: Vec::new(),
                })
            }
            NativeCommandEvent::Settings(event) => {
                let NativeWork::Settings(settings) = &mut self.work else {
                    unreachable!("settings facts belong to the active settings work")
                };
                match settings.update(event, live, storage_available)? {
                    SettingsProgress::Waiting => Ok(NativeCommandProgress::Waiting {
                        events: Vec::new(),
                        updates: Vec::new(),
                    }),
                    SettingsProgress::Collect(checks) => {
                        self.settled_change =
                            matches!(checks, super::exchange_stop::CheckCollectionPolicy::Preserve);
                        self.begin_collection(
                            StopIntent::Reconfigure { checks },
                            foreground,
                            services,
                        )
                    }
                    SettingsProgress::WriteScope => {
                        self.write_scope_change = true;
                        self.policy_baseline
                            .get_or_insert_with(|| live.permission_baseline());
                        self.begin_write_scope(foreground, services)
                    }
                    SettingsProgress::Committed { updates } => {
                        self.finish_settings_change(live, updates)
                    }
                }
            }
            NativeCommandEvent::WriteScopeDrained(result) => {
                result.map_err(OperationError::Domain)?;
                self.begin_write_scope(foreground, services)
            }
            NativeCommandEvent::Compaction(event) => {
                let NativeWork::Compaction(compaction) = &mut self.work else {
                    unreachable!("compaction facts belong to the active compaction work")
                };
                match compaction.update(event, live, storage_available, self.selected.as_ref())? {
                    CompactionProgress::Collect(checks) => self.begin_collection(
                        StopIntent::Reconfigure { checks },
                        foreground,
                        services,
                    ),
                    CompactionProgress::Waiting { updates } => Ok(NativeCommandProgress::Waiting {
                        events: Vec::new(),
                        updates,
                    }),
                    CompactionProgress::Settled => self.finish_settings_change(live, Vec::new()),
                }
            }
            NativeCommandEvent::Stop(event) => {
                let mut pending_events = Vec::new();
                if let NativeWork::SteeringInterrupt { inputs } = &self.work
                    && matches!(
                        &event,
                        StopEvent::Acquired(super::exchange_stop::Acquisition::Ready(_))
                    )
                {
                    let (Some((foreground_id, exchange)), TurnStatus::Running(scope)) =
                        (running, &foreground)
                    else {
                        return Ok(no_steering_work());
                    };
                    // This acquisition task has already yielded. Retain its result on any
                    // fallible preparation so cleanup never tries to await that task twice.
                    let (pending, events) = match live.pending_restart_steering(
                        scope,
                        exchange,
                        &services.observer.input,
                        inputs,
                    ) {
                        Ok(prepared) => prepared,
                        Err(error) => {
                            self.retain_stop_event(event);
                            return Err(OperationError::Domain(error));
                        }
                    };
                    pending_events = events;
                    if !pending {
                        self.stage = NativeCommandStage::Ready(InvocationDisposition::COMMITTED);
                        return Ok(NativeCommandProgress::Waiting {
                            events: pending_events,
                            updates: Vec::new(),
                        });
                    }
                    self.command.stop_target = Some(super::command_queue::CapturedTurn {
                        foreground: foreground_id,
                        invocation: Some(scope.clone()),
                    });
                }
                match self
                    .stop
                    .as_mut()
                    .expect("the command is stopping an exchange")
                    .update(event, foreground, live, services)?
                {
                    StopProgress::Waiting { events, input } => {
                        pending_events.extend(events);
                        debug_assert!(
                            input.is_none(),
                            "internal reconfiguration does not suspend caller input"
                        );
                        Ok(NativeCommandProgress::Waiting {
                            events: pending_events,
                            updates: Vec::new(),
                        })
                    }
                    StopProgress::Finished {
                        outcome: StopOutcome::Reconfigured { exchange },
                        events,
                    } => {
                        if matches!(self.work, NativeWork::SteeringInterrupt { .. }) {
                            if exchange.is_none() {
                                self.stage =
                                    NativeCommandStage::Ready(InvocationDisposition::COMMITTED);
                                return Ok(NativeCommandProgress::Waiting {
                                    events,
                                    updates: Vec::new(),
                                });
                            }
                        } else {
                            self.selected = exchange;
                        }
                        let slot = services.provider_slot.clone();
                        self.stage =
                            NativeCommandStage::AcquiringProviderSlot(tokio::spawn(async move {
                                slot
                                    .acquire()
                                    .await
                                    .map_err(|_| CommandError::ProviderBusy)
                            }));
                        Ok(NativeCommandProgress::Waiting {
                            events,
                            updates: Vec::new(),
                        })
                    }
                    StopProgress::Finished {
                        outcome: StopOutcome::Cancelled,
                        ..
                    } => {
                        unreachable!(
                            "permission changes never run explicit cancellation settlement"
                        )
                    }
                }
            }
            NativeCommandEvent::ProviderSlot(result) => {
                self.provider_permit = Some(result.map_err(|_| OperationError::ProviderUnavailable)?);
                match &mut self.work {
                    NativeWork::SteeringInterrupt { .. } => {
                        let scope = self
                            .command
                            .stop_target
                            .as_ref()
                            .and_then(|target| target.invocation.as_ref())
                            .expect("collected steering has a scope");
                        let prompt = "Continue the interrupted response from the recorded work. Apply any steering included with this request. Do not repeat completed actions.".to_owned();
                        let stop = self
                            .stop
                            .as_ref()
                            .expect("steering collected before continuation");
                        self.stage = match stop.authorize_replacement(&scope.exchange_id)? {
                            Some(task) => {
                                NativeCommandStage::AuthorizingReplacement { task, prompt }
                            }
                            None => return Err(StopError::Uncertain.into()),
                        };
                        return Ok(NativeCommandProgress::Waiting {
                            events: Vec::new(),
                            updates: Vec::new(),
                        });
                    }
                    NativeWork::Settings(run) => run.collected(),
                    NativeWork::CheckEditing(enabled) => {
                        if !storage_available {
                            return Err(OperationError::StorageUncommitted);
                        }
                        live
                            .set_check_editing(*enabled)
                            .map_err(OperationError::Domain)?;
                        return self.finish_settings_change(live, Vec::new());
                    }
                    NativeWork::Compaction(run) => run.collected(),
                    NativeWork::Permission => {
                        unreachable!("permission intent resolves before collection")
                    }
                }
                self.stage = NativeCommandStage::Work;
                Ok(NativeCommandProgress::Waiting {
                    events: Vec::new(),
                    updates: Vec::new(),
                })
            }
            NativeCommandEvent::ReplacementAuthorized { result, prompt } => {
                if let Err(error) = result {
                    return self.replacement_failed(error.into());
                }
                self.stage = NativeCommandStage::PreparingReplacement {
                    prompt: Some(prompt),
                };
                Ok(NativeCommandProgress::Waiting {
                    events: Vec::new(),
                    updates: Vec::new(),
                })
            }
            NativeCommandEvent::ReplayAccepted => {
                if matches!(self.work, NativeWork::SteeringInterrupt { .. }) {
                    return Ok(NativeCommandProgress::Finished(CommandOutcome::Cancelled(
                        super::command::CancellationOutcome::Stopped,
                    )));
                }
                Ok(self.finish_replay(InvocationDisposition::COMMITTED))
            }
            NativeCommandEvent::ReplayFailed => {
                if matches!(self.work, NativeWork::SteeringInterrupt { .. }) {
                    if let Some(replacement) = self.steering_replacement.take()
                        && let Ok(record) = replacement.submission.record()
                        && matches!(
                            record.send_state,
                            crate::session::provider::submission::SubmissionStatus::Prepared
                                | crate::session::provider::submission::SubmissionStatus::Cancelled
                        )
                    {
                        let cause = record.error.as_deref()
                            .unwrap_or("the replacement ended before provider dispatch");
                        return self.restore_steering_after_error(
                            services,
                            &replacement.drafts,
                            crate::error::HarnessError::Rejected(cause.to_owned()),
                        );
                    }
                    return Err(OperationError::SteeringAcceptanceUnconfirmed);
                }
                Ok(self.finish_replay(InvocationDisposition::RESUME_FAILED))
            }
            NativeCommandEvent::Ready => {
                if !storage_available {
                    return Err(OperationError::StorageUncommitted);
                }
                if matches!(self.stage, NativeCommandStage::Scheduled { .. }) {
                    if matches!(self.work, NativeWork::SteeringInterrupt { .. }) {
                        return Ok(NativeCommandProgress::Finished(CommandOutcome::Cancelled(
                            super::command::CancellationOutcome::Stopped,
                        )));
                    }
                    self.stage = NativeCommandStage::Ready(InvocationDisposition::COMMITTED);
                }
                let stage = std::mem::replace(&mut self.stage, NativeCommandStage::Consumed);
                match stage {
                    NativeCommandStage::PreparingReplacement { prompt } => {
                        let drafts = if matches!(self.work, NativeWork::SteeringInterrupt { .. }) {
                            services
                                .observer.input
                                .snapshot()
                                .map_err(OperationError::Domain)?
                                .messages
                                .into_iter()
                                .filter(crate::session::input::InputMessage::is_pending_steering)
                                .collect::<Vec<_>>()
                        } else {
                            Vec::new()
                        };
                        let selected = if matches!(self.work, NativeWork::SteeringInterrupt { .. })
                        {
                            self.command
                                .stop_target
                                .as_ref()
                                .and_then(|target| target.invocation.as_ref())
                                .map(|scope| &scope.exchange_id)
                        } else {
                            self.selected.as_ref()
                        };
                        let eligible = match selected
                            .map(|selected| live.can_resume_exchange(selected))
                        {
                            Some(Ok(eligible)) => eligible,
                            Some(Err(error))
                                if matches!(self.work, NativeWork::SteeringInterrupt { .. }) =>
                            {
                                return self.restore_steering_after_error(services, &drafts, error);
                            }
                            Some(Err(error)) => {
                                return self.replacement_failed(error);
                            }
                            None => false,
                        };
                        let Some(prompt) = prompt.filter(|_| eligible) else {
                            self.stage =
                                NativeCommandStage::Ready(InvocationDisposition::COMMITTED);
                            return Ok(NativeCommandProgress::Waiting {
                                events: Vec::new(),
                                updates: Vec::new(),
                            });
                        };
                        let mut events = Vec::new();
                        let steering =
                            if let NativeWork::SteeringInterrupt { inputs } = &mut self.work {
                                let scope = self
                                    .command
                                    .stop_target
                                    .as_ref()
                                    .and_then(|target| target.invocation.as_ref())
                                    .expect("collected steering has a scope");
                                let mut seen: HashSet<_> = inputs.iter().collect();
                                let new_inputs: Vec<_> = drafts
                                    .iter()
                                    .map(|message| &message.id)
                                    .filter(|id| seen.insert(*id))
                                    .cloned()
                                    .collect();
                                inputs.extend(new_inputs);
                                events = match live.adopt_restart_steering(
                                    scope,
                                    &services.observer.input,
                                    &self.command.request.id,
                                    inputs,
                                ) {
                                    Ok(events) => events,
                                    Err(error) => {
                                        return self
                                            .restore_steering_after_error(services, &drafts, error);
                                    }
                                };
                                Some(inputs.as_slice())
                            } else {
                                None
                            };
                        let (publication, updates) = crate::session::updates::channel();
                        let transaction = live.begin_continuation(
                            selected.expect("eligible continuation retains its selected exchange"),
                            prompt,
                            steering,
                            publication,
                        );
                        let transaction = match transaction {
                            Ok(Some(transaction)) => transaction,
                            Ok(None) if steering.is_some() => {
                                return self.restore_steering_after_error(
                                    services,
                                    &drafts,
                                    crate::error::HarnessError::Rejected(
                                        "the selected exchange could not start its replacement"
                                            .to_string(),
                                    ),
                                );
                            }
                            Ok(None) => {
                                return Ok(self.finish_replay(InvocationDisposition::COMMITTED));
                            }
                            Err(error) if steering.is_some() => {
                                return self.restore_steering_after_error(services, &drafts, error);
                            }
                            Err(error) => return self.replacement_failed(error),
                        };
                        let work = uuid::Uuid::new_v4();
                        self.stage = if self.settings_committed_before_replacement()
                            || matches!(self.work, NativeWork::SteeringInterrupt { .. })
                        {
                            let submission = transaction
                                .prepared_submission()
                                .expect("prepared replacement retains input");
                            let acceptance = submission.acceptance();
                            if matches!(self.work, NativeWork::SteeringInterrupt { .. }) {
                                self.steering_replacement = Some(SteeringReplacement {
                                    submission: submission.clone(),
                                    drafts,
                                });
                            }
                            NativeCommandStage::AwaitingReplay { work, acceptance }
                        } else {
                            NativeCommandStage::Scheduled { work }
                        };
                        Ok(NativeCommandProgress::Replacement(NativeCommandReplacement {
                            id: work, transaction, updates,
                            events,
            provider_permit: self.provider_permit.take().expect("policy changes hold the provider slot"),
                        }))
                    }

                    NativeCommandStage::Ready(outcome) => {
                        self.stage = NativeCommandStage::Ready(outcome.clone());
                        let outcome = match &self.command.request.command {
                            Command::CancelExchange(_) => return Ok(no_steering_work()),
                            Command::ConfigureSession(ConfigurationChange::Settings(patch)) => {
                                CommandOutcome::Configured(ConfigurationOutcome::Settings {
                                    disposition: outcome,
                                    ask_model: patch.question_model(),
                                })
                            }
                            Command::ConfigureSession(ConfigurationChange::Permission(
                                PermissionChange::ExecutionPolicy { .. },
                            )) => {
                                CommandOutcome::Configured(ConfigurationOutcome::ExecutionPolicy {
                                    disposition: outcome,
                                })
                            }
                            Command::ConfigureSession(ConfigurationChange::Permission(
                                PermissionChange::SetCheckEditing { enabled },
                            )) => CommandOutcome::Configured(ConfigurationOutcome::CheckEditing {
                                enabled: *enabled,
                                resume_failed: outcome == InvocationDisposition::RESUME_FAILED,
                            }),
                            Command::CompactContext(_) => {
                                let NativeWork::Compaction(run) = &self.work else {
                                    unreachable!(
                                        "compaction completion retains its confirmed operation"
                                    )
                                };
                                match run.outcome() {
                                    Ok(id) => CommandOutcome::Compacted(ContextCompactionOutcome {
                                        compaction: id.clone(),
                                        disposition: outcome,
                                    }),
                                    Err(unsuccessful) => {
                                        return Ok(NativeCommandProgress::CompactionUnsuccessful(
                                            unsuccessful,
                                        ));
                                    }
                                }
                            }
                            Command::ConfigureSession(
                                ConfigurationChange::Permission(PermissionChange::ToggleTuiTest)
                                | ConfigurationChange::CheckPreferences(_),
                            )
                            | Command::ContinueWorkflow(_)
                            | Command::Rollback(_)
                            | Command::Task(_)
                            | Command::Input { .. } => unreachable!(
                                "native configuration completion matches its immutable command"
                            ),
                        };
                        Ok(NativeCommandProgress::Finished(outcome))
                    }
                    NativeCommandStage::AcquiringControl(_)
                    | NativeCommandStage::ReadingProvider(_)
                    | NativeCommandStage::Work
                    | NativeCommandStage::Collecting
                    | NativeCommandStage::DrainingWriteScope
                    | NativeCommandStage::AwaitingReplay { .. }
                    | NativeCommandStage::ReplayFailed
                    | NativeCommandStage::AcquiringProviderSlot(_)
                    | NativeCommandStage::AuthorizingReplacement { .. }
                    | NativeCommandStage::Scheduled { .. }
                    | NativeCommandStage::Consumed => {
                        unreachable!("only owner-ready permission phases produce a ready event")
                    }
                }
            }
        }
    }

    /// Identify commands whose settings have committed before the replacement is scheduled.
    fn settings_committed_before_replacement(&self) -> bool {
        matches!(
            self.work,
            NativeWork::Settings(_) | NativeWork::CheckEditing(_)
        ) || self.write_scope_change
    }

    /// Return drafts that could not have reached either invocation to the explicit input queue.
    fn restore_steering_after_error(
        &self,
        services: &SessionServices,
        unsent: &[crate::session::input::InputMessage],
        error: crate::error::HarnessError,
    ) -> Result<NativeCommandProgress, OperationError> {
        if !super::failure::storage_failure(&error) {
            services
                .observer.input
                .restore_unsent_steering(unsent, &format!("{error:#}"))
                .map_err(OperationError::Domain)?;
            return Err(OperationError::SteeringUnsent(error));
        }
        Err(OperationError::Domain(error))
    }

    /// Keep a restart failure separate from the settings already committed.
    fn replacement_failed(
        &mut self,
        error: crate::error::HarnessError,
    ) -> Result<NativeCommandProgress, OperationError> {
        if !self.settings_committed_before_replacement() {
            return Err(OperationError::Domain(error));
        }
        Ok(self.finish_replay(InvocationDisposition::RESUME_FAILED))
    }

    fn finish_replay(&mut self, disposition: InvocationDisposition) -> NativeCommandProgress {
        self.stage = NativeCommandStage::Ready(disposition);
        NativeCommandProgress::Waiting {
            events: Vec::new(),
            updates: Vec::new(),
        }
    }

    /// Drain write callbacks before changing the permission scope.
    fn begin_write_scope(
        &mut self,
        foreground: TurnStatus,
        services: &SessionServices,
    ) -> Result<NativeCommandProgress, OperationError> {
        let wait = match &foreground {
            TurnStatus::Running(scope) => {
                if !matches!(self.stage, NativeCommandStage::DrainingWriteScope) {
                    let tool_admission = services
                        .observer
                        .session_events()
                        .tool_admission(scope)
                        .map_err(|error| OperationError::Domain(error.into()))?
                        .ok_or(OperationError::ProviderUnavailable)?;
                    self.write_drain = Some(
                        tool_admission
                            .drain_write_scope()
                            .map_err(OperationError::Domain)?,
                    );
                    true
                } else {
                    false
                }
            }
            TurnStatus::Idle | TurnStatus::Local | TurnStatus::Blocked => false,
        };
        if wait {
            self.stage = NativeCommandStage::DrainingWriteScope;
        } else {
            let NativeWork::Settings(settings) = &mut self.work else {
                unreachable!("write scope is validated by settings work");
            };
            let now = tokio::time::Instant::now();
            let deadline = now + std::time::Duration::from_secs(30);
            self.deadline = Some(deadline);
            settings.reset_deadline(deadline);
            if !matches!(foreground, TurnStatus::Idle) {
                return self.begin_collection(StopIntent::WriteScope, foreground, services);
            }
            settings.collected();
            self.stage = NativeCommandStage::Work;
        }
        Ok(NativeCommandProgress::Waiting {
            events: Vec::new(),
            updates: Vec::new(),
        })
    }

    /// Hold the provider and control locks while the session stops the current turn.
    fn begin_collection(
        &mut self,
        intent: StopIntent,
        foreground: TurnStatus,
        services: &SessionServices,
    ) -> Result<NativeCommandProgress, OperationError> {
        if self.provider_guard.is_none()
            || self.control.is_none() && !matches!(intent, StopIntent::SteeringInterrupt)
        {
            return Err(OperationError::ProviderUnavailable);
        }
        if matches!(foreground, TurnStatus::Blocked) {
            return Err(OperationError::Stop(StopError::Rejected(
                CommandError::StopFailed,
            )));
        }
        self.stop = Some(ExchangeStop::start_at(
            self.command.request.id.clone(),
            intent,
            services,
            self.provider_guard.clone(),
            self.control.take(),
            if matches!(intent, StopIntent::WriteScope) {
                tokio::time::Instant::now()
            } else {
                self.command.admitted_at
            },
        ));
        self.stage = NativeCommandStage::Collecting;
        Ok(NativeCommandProgress::Waiting {
            events: Vec::new(),
            updates: Vec::new(),
        })
    }

    /// Publish committed operation state and let the owner select any surviving exchange continuation.
    fn finish_settings_change(
        &mut self,
        live: &mut Session,
        mut updates: Vec<SessionUpdate>,
    ) -> Result<NativeCommandProgress, OperationError> {
        let completed = live
            .finish_configuration(
                Some(&self.command.request.id),
                self.selected.as_ref(),
                self.policy_baseline.as_ref(),
            )
            .map_err(OperationError::Domain)?;
        self.write_drain.take();
        updates.extend(completed.updates.into_updates());
        self.stage = match (
            completed.resume,
            self.selected.as_ref(),
            self.stop.as_ref(),
        ) {
            (Some(prompt), Some(selected), Some(stop)) => {
                match stop.authorize_replacement(selected) {
                    Ok(Some(task)) => NativeCommandStage::AuthorizingReplacement { task, prompt },
                    Ok(None) => NativeCommandStage::PreparingReplacement {
                        prompt: Some(prompt),
                    },
                    Err(_) if self.write_scope_change => NativeCommandStage::ReplayFailed,
                    Err(error) => return Err(error.into()),
                }
            }
            (prompt, _, _) => NativeCommandStage::PreparingReplacement { prompt },
        };
        Ok(NativeCommandProgress::Waiting {
            events: Vec::new(),
            updates,
        })
    }

    /// Transfer uncertain collection while the caller's durable failure is committed separately.
    pub(super) fn into_retained(self) -> (QueuedCommand, StoppedWork) {
        let mut work = self
            .stop
            .map(ExchangeStop::into_retained)
            .unwrap_or_else(|| StoppedWork::configuration(self.control));
        work.retain_provider(self.provider_guard);
        match self.stage {
            NativeCommandStage::AcquiringControl(task) => work.retain_worker(task),
            NativeCommandStage::ReadingProvider(task) => work.retain_worker(task),
            NativeCommandStage::AcquiringProviderSlot(task) => work.retain_worker(task),
            NativeCommandStage::AuthorizingReplacement { task, .. } => {
                work.retain_job(task);
            }
            NativeCommandStage::Work
            | NativeCommandStage::Collecting
            | NativeCommandStage::DrainingWriteScope
            | NativeCommandStage::AwaitingReplay { .. }
            | NativeCommandStage::ReplayFailed
            | NativeCommandStage::PreparingReplacement { .. }
            | NativeCommandStage::Scheduled { .. }
            | NativeCommandStage::Ready(_)
            | NativeCommandStage::Consumed => {}
        }
        match self.work {
            NativeWork::Settings(run) => {
                if let Some(job) = (*run).into_collection_job() {
                    work.retain_job(job);
                }
            }
            NativeWork::Compaction(run) => run.retain(&mut work),
            NativeWork::Permission
            | NativeWork::CheckEditing(_)
            | NativeWork::SteeringInterrupt { .. } => {}
        }
        (self.command, work)
    }
}

/// Carry one identified native policy stage result back to the session owner.
pub(super) enum NativeCommandEvent {
    /// End command observation while every stage retains its native or host worker.
    Deadline,
    Control(Result<tokio::sync::OwnedSemaphorePermit, CommandError>),
    ProviderRead(Result<ProviderReadGuard, CommandError>),
    Settings(SettingsEvent),
    WriteScopeDrained(crate::error::Result<()>),
    ReplayAccepted,
    ReplayFailed,
    Compaction(CompactionEvent),
    Stop(StopEvent),
    ProviderSlot(Result<ProviderPermit, CommandError>),
    ReplacementAuthorized {
        result: Result<(), crate::session::provider::ProviderError>,
        prompt: String,
    },
    Ready,
}

impl NativeCommandEvent {
    /// Get the finite log label without permission/prompt payloads.
    pub(super) fn name(&self) -> &'static str {
        match self {
            Self::Deadline => "configuration_deadline",
            Self::Control(_) => "configuration_control_acquired",
            Self::ProviderRead(_) => "configuration_observation_acquired",
            Self::Settings(event) => event.name(),
            Self::WriteScopeDrained(_) => "write_scope_drained",
            Self::ReplayAccepted => "write_scope_replay_accepted",
            Self::ReplayFailed => "write_scope_replay_failed",
            Self::Compaction(event) => event.name(),
            Self::Stop(event) => event.name(),
            Self::ProviderSlot(_) => "execution_acquired",
            Self::ReplacementAuthorized { .. } => "configuration_replacement_authorized",
            Self::Ready => "configuration_ready",
        }
    }
}

/// Distinguish published commit facts, replacement work, and command completion.
pub(super) enum NativeCommandProgress {
    Waiting {
        events: Vec<SessionEvent>,
        updates: Vec<SessionUpdate>,
    },
    Replacement(NativeCommandReplacement),
    Finished(CommandOutcome),
    /// The provider answered a compaction without compacting; any stopped turn was handed
    /// back first, and the command now fails with the provider's reason.
    CompactionUnsuccessful(super::compaction::CompactionAttemptError),
}

/// Transfer replacement resources into foreground ownership before confirming command completion.
pub(super) struct NativeCommandReplacement {
    pub(super) id: uuid::Uuid,
    pub(super) events: Vec<SessionEvent>,
    pub(super) transaction: ForegroundTurn,
    pub(super) updates: SessionUpdateStream,
    pub(super) provider_permit: ProviderPermit,
}

enum NativeCommandStage {
    AcquiringControl(
        tokio::task::JoinHandle<Result<tokio::sync::OwnedSemaphorePermit, CommandError>>,
    ),
    ReadingProvider(tokio::task::JoinHandle<ProviderReadGuard>),
    Work,
    DrainingWriteScope,
    Collecting,
    AcquiringProviderSlot(tokio::task::JoinHandle<Result<ProviderPermit, CommandError>>),
    AuthorizingReplacement {
        task: tokio::task::JoinHandle<Result<(), crate::session::provider::ProviderError>>,
        prompt: String,
    },
    PreparingReplacement {
        prompt: Option<String>,
    },
    Scheduled {
        work: uuid::Uuid,
    },
    AwaitingReplay {
        work: uuid::Uuid,
        acceptance: tokio::sync::watch::Receiver<bool>,
    },
    ReplayFailed,
    Ready(InvocationDisposition),
    Consumed,
}

/// Keep mutually exclusive operation work together instead of parallel optional stage fields.
enum NativeWork {
    /// Continue the interrupted invocation's exchange without applying a setting.
    SteeringInterrupt {
        inputs: Vec<InputId>,
    },
    Settings(Box<SettingsRun>),
    CheckEditing(bool),
    Permission,
    Compaction(ContextCompactionRun),
}

/// Finish a stale steering command without stopping or reviving any foreground work.
fn no_steering_work() -> NativeCommandProgress {
    NativeCommandProgress::Finished(CommandOutcome::Cancelled(
        super::command::CancellationOutcome::NoWork,
    ))
}
