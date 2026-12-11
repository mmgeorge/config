//! Apply native configuration through owner-controlled validation, collection, and replacement scheduling.

use super::command::{
    Command, CommandFailure, CommandOutcome, ConfigurationChange, ConfigurationOutcome,
    ContextCompactionOutcome, InputId, InvocationDisposition, PermissionChange,
};
use super::compaction::{CompactionEvent, CompactionProgress, ContextCompactionRun};
use super::failure::OperationFailure;
use super::queue::QueuedCommand;
use super::services::{OwnerServices, ProviderGenerationPermit};
use super::settings::{SettingsEvent, SettingsProgress, SettingsRun};
use super::transition::{
    ExchangeStop, RetainedTransition, StopIntent, TransitionEvent, TransitionFailure,
    TransitionOutcome, TransitionProgress, TurnStatus,
};
use crate::broker::{
    HarnessBroker, TurnTransaction,
    publication::{SessionUpdate, SessionUpdateStream},
};
use crate::command::ExecutionPermit;
use crate::provider::ExchangeId;
use forge_protocol::message::SessionEvent;

/// Retain one configuration command through validation, collection, commit, and replacement scheduling.
pub(super) struct NativeCommandRun {
    /// Durable command identity and every attached completion observer.
    pub(super) command: QueuedCommand,
    /// A submit admitted before replacement dispatch and still preparing its draft.
    pub(super) handoff_input: Option<super::input_command::InputCommandRun>,
    transition: Option<ExchangeStop>,
    write_scope_change: bool,
    /// The change applies on the existing native process, so children and checks keep running.
    settled_change: bool,
    /// The continuation prompt of the replay this command dispatched, kept for one resend.
    replay_prompt: Option<String>,
    /// The replay already failed once and is being resent; a second failure is final.
    replay_resent: bool,
    write_drain: Option<crate::provider::tool_timeout::WriteScopeDrain>,
    work: NativeWork,
    stage: NativeCommandStage,
    steering_replacement: Option<SteeringReplacement>,
    selected: Option<ExchangeId>,
    /// Execution policy observed when a permission change resolved, before its commit.
    policy_baseline: Option<crate::broker::PolicyBaseline>,
    execution: Option<ExecutionPermit>,
    generation: Option<ProviderGenerationPermit>,
    control: Option<tokio::sync::OwnedSemaphorePermit>,
    deadline: Option<tokio::time::Instant>,
}

struct SteeringReplacement {
    submission: std::sync::Arc<crate::provider::submission::Submission>,
    drafts: Vec<crate::input::InputMessage>,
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
    /// Allow explicit Stop to supersede a transition before it applies the new setting.
    pub(super) fn can_stop(&self) -> bool {
        (matches!(self.work, NativeWork::SteeringInterrupt { .. }) && self.handoff_input.is_none())
            || matches!(
                self.stage,
                NativeCommandStage::DrainingWriteScope
                    | NativeCommandStage::AwaitingRootIdle
                    | NativeCommandStage::Collecting
            )
            || self.write_scope_change && self.transition.is_some()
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
                NativeCommandEvent::Transition(TransitionEvent::Acquired(
                    super::transition::Acquisition::Ready(_)
                ))
            )
    }

    /// Authorize only the replacement foreground prepared by this active command's current stage.
    pub(super) fn authorizes_foreground(&self, work: uuid::Uuid) -> bool {
        matches!(self.stage, NativeCommandStage::Scheduled { work: expected }
            | NativeCommandStage::AwaitingReplay { work: expected, .. } if expected == work)
    }

    /// Fail the committed change's replay if its foreground ended without accepting input.
    pub(super) fn dispatch_lost(&mut self, work: uuid::Uuid) {
        if matches!(&self.stage, NativeCommandStage::AwaitingReplay { work: expected, acceptance }
            if *expected == work && !*acceptance.borrow())
        {
            self.stage = NativeCommandStage::ReplayFailed;
        }
    }
    /// Transfer collection decisions to the owner-held foreground in source order.
    pub(super) fn take_collection_signal(&mut self) -> Option<crate::broker::ForegroundSignal> {
        self.transition
            .as_mut()
            .and_then(ExchangeStop::take_collection_signal)
    }
    /// Keep new tool effects closed while this command owns native collection or replacement.
    pub(super) fn closes_tool_admission(&self) -> bool {
        self.transition.is_some()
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
    pub(super) fn retain_transition_event(&mut self, event: TransitionEvent) {
        self.transition
            .as_mut()
            .expect("native collection retains its transition")
            .retain_uncommitted(event);
    }
    /// Retire yielded acquisition handles before fallible owner checks can transfer the command to cleanup.
    pub(super) fn consume_completed_worker(&mut self, event: &NativeCommandEvent) {
        if matches!(
            event,
            NativeCommandEvent::Control(_)
                | NativeCommandEvent::Observation(_)
                | NativeCommandEvent::Execution(_)
                | NativeCommandEvent::ReplacementAuthorized { .. }
        ) {
            self.stage = NativeCommandStage::Consumed;
        }
    }

    /// Report whether this command is a compaction whose attempt has yet to start.
    pub(super) fn compaction_waiting(&self) -> bool {
        matches!(&self.work, NativeWork::Compaction(run) if run.awaiting_start())
    }

    /// Get a compaction attempt identity without exposing context contents or native tokens.
    pub(super) fn compaction_id(&self) -> Option<&super::command::ContextCompactionId> {
        match &self.work {
            NativeWork::Compaction(run) => run.attempt_id(),
            NativeWork::Settings(_)
            | NativeWork::Permission
            | NativeWork::SteeringInterrupt { .. } => None,
        }
    }

    /// Acquire compatibility control before generation observation and any configuration effect.
    pub(super) fn start(command: QueuedCommand, services: &OwnerServices) -> Self {
        let (work, native_authority) = match &command.record.request.command {
            Command::CancelExchange(request) if !request.steering.is_empty() => (
                NativeWork::SteeringInterrupt {
                    inputs: request.steering.clone(),
                },
                true,
            ),
            Command::ConfigureSession(ConfigurationChange::Settings(patch)) => (
                NativeWork::Settings(Box::new(SettingsRun::new(
                    command.record.request.id.clone(),
                    patch.as_ref().clone(),
                    command.admitted_at,
                ))),
                patch.requires_native_authority(),
            ),
            Command::ConfigureSession(ConfigurationChange::Permission(
                PermissionChange::ExecutionPolicy { .. },
            )) => (NativeWork::Permission, true),
            Command::CompactContext(_) => {
                (NativeWork::Compaction(ContextCompactionRun::new()), true)
            }
            Command::ConfigureSession(
                ConfigurationChange::Permission(
                    PermissionChange::SetCheckEditing { .. } | PermissionChange::ToggleTuiTest,
                )
                | ConfigurationChange::CheckPreferences(_)
                | ConfigurationChange::InputTimeouts(_),
            )
            | Command::Agent(_)
            | Command::ContinueWorkflow(_)
            | Command::Rollback(_)
            | Command::Task(_)
            | Command::CancelExchange(_)
            | Command::Input(_) => unreachable!(
                "native lifecycle owns only settings, execution policy, and compaction"
            ),
        };
        let stage = if matches!(work, NativeWork::SteeringInterrupt { .. }) {
            let observation = services.clone();
            NativeCommandStage::AcquiringObservation(tokio::spawn(async move {
                Ok(observation.observe_provider_generation().await)
            }))
        } else if native_authority {
            let control = services.control.clone();
            NativeCommandStage::AcquiringControl(tokio::spawn(async move {
                control
                    .acquire_owned()
                    .await
                    .map_err(|_| CommandFailure::OwnershipUnavailable)
            }))
        } else {
            NativeCommandStage::Work
        };
        let deadline = matches!(command.record.request.command, Command::ConfigureSession(_))
            .then_some(command.admitted_at + std::time::Duration::from_secs(30));
        Self {
            command,
            handoff_input: None,
            transition: None,
            write_scope_change: false,
            settled_change: false,
            replay_prompt: None,
            replay_resent: false,
            write_drain: None,
            work,
            stage,
            steering_replacement: None,
            selected: None,
            policy_baseline: None,
            execution: None,
            generation: None,
            control: None,
            deadline,
        }
    }

    /// Await one fact while the session driver continues consuming provider events and commands.
    pub(super) async fn next(&mut self, foreground: TurnStatus) -> NativeCommandEvent {
        let deadline = self.deadline.filter(|_| {
            !matches!(
                self.stage,
                NativeCommandStage::DrainingWriteScope
                    | NativeCommandStage::AwaitingRootIdle
                    | NativeCommandStage::AwaitingReplay { .. }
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
                    .unwrap_or(Err(CommandFailure::OwnershipUnavailable)),
            ),
            NativeCommandStage::AcquiringObservation(task) => NativeCommandEvent::Observation(
                task.await
                    .unwrap_or(Err(CommandFailure::OwnershipUnavailable)),
            ),
            NativeCommandStage::Work => match &mut self.work {
                NativeWork::Settings(run) => NativeCommandEvent::Settings(run.next().await),
                NativeWork::Compaction(run) => NativeCommandEvent::Compaction(run.next().await),
                NativeWork::Permission | NativeWork::SteeringInterrupt { .. } => {
                    unreachable!("permission intent resolves before its native work stage")
                }
            },
            NativeCommandStage::Collecting => NativeCommandEvent::Transition(
                self.transition
                    .as_mut()
                    .expect("collection retains its transition")
                    .next(foreground.clone())
                    .await,
            ),
            NativeCommandStage::DrainingWriteScope => {
                let result = match (foreground, &self.write_drain) {
                    (TurnStatus::Idle | TurnStatus::Blocked, _) => Ok(()),
                    (_, Some(drain)) => drain.settled().await,
                    (_, None) => std::future::pending().await,
                };
                NativeCommandEvent::WriteScopeDrained(result)
            }
            NativeCommandStage::AwaitingRootIdle => match foreground {
                TurnStatus::Idle | TurnStatus::Blocked => NativeCommandEvent::RootIdle,
                TurnStatus::Running(_) | TurnStatus::Local => std::future::pending().await,
            },
            NativeCommandStage::AcquiringExecution(task) => NativeCommandEvent::Execution(
                task.await
                    .unwrap_or(Err(CommandFailure::OwnershipUnavailable)),
            ),
            NativeCommandStage::AuthorizingReplacement { task, prompt } => {
                NativeCommandEvent::ReplacementAuthorized {
                    result: task
                        .await
                        .unwrap_or(Err(crate::provider::ProviderError::MutationUnconfirmed)),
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
        foreground_id: Option<uuid::Uuid>,
        broker: &mut HarnessBroker,
        services: &OwnerServices,
        can_commit: bool,
    ) -> Result<NativeCommandProgress, OperationFailure> {
        let event = match event {
            NativeCommandEvent::Transition(event) if !can_commit => {
                self.retain_transition_event(event);
                return Err(OperationFailure::StorageUncommitted);
            }
            event => event,
        };
        self.consume_completed_worker(&event);
        match event {
            NativeCommandEvent::Deadline => {
                if let Some(transition) = self.transition.as_mut() {
                    transition.report_collection_timeout(broker)?;
                }
                Err(OperationFailure::JobDeadline)
            }
            NativeCommandEvent::Control(result) => {
                self.control = Some(result.map_err(|error| {
                    OperationFailure::Transition(TransitionFailure::Rejected(error))
                })?);
                // Legacy retirement acquires control before its provider write permit.
                // Preserve that order until those writers have moved into this owner.
                let observation = services.clone();
                self.stage = NativeCommandStage::AcquiringObservation(tokio::spawn(async move {
                    Ok(observation.observe_provider_generation().await)
                }));
                Ok(NativeCommandProgress::Waiting {
                    events: Vec::new(),
                    updates: Vec::new(),
                })
            }
            NativeCommandEvent::Observation(result) => {
                self.generation = Some(result.map_err(|error| {
                    OperationFailure::Transition(TransitionFailure::Rejected(error))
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
                if matches!(self.work, NativeWork::Permission) {
                    let Command::ConfigureSession(ConfigurationChange::Permission(
                        PermissionChange::ExecutionPolicy { change },
                    )) = &self.command.record.request.command
                    else {
                        unreachable!(
                            "only permission intent requires execution-time settings resolution"
                        )
                    };
                    let patch = broker
                        .owner_permission_patch(*change)
                        .map_err(OperationFailure::Validation)?;
                    self.policy_baseline = Some(broker.owner_policy_baseline());
                    self.work = NativeWork::Settings(Box::new(SettingsRun::new(
                        self.command.record.request.id.clone(),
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
                match settings.update(event, broker, can_commit)? {
                    SettingsProgress::Waiting => Ok(NativeCommandProgress::Waiting {
                        events: Vec::new(),
                        updates: Vec::new(),
                    }),
                    SettingsProgress::Collect(children) => {
                        self.settled_change =
                            matches!(children, super::transition::ChildCollectionPolicy::Preserve);
                        if self.settled_change
                            && let TurnStatus::Running(scope) = &foreground
                            && services
                                .children
                                .has_active_task(scope.exchange_id.as_str())
                        {
                            // Stopping a root that waits for its children would finalize it
                            // over an unsettled delegation tree, so the change applies once the
                            // root turn ends and leaves the children running.
                            self.stage = NativeCommandStage::AwaitingRootIdle;
                            return Ok(NativeCommandProgress::Waiting {
                                events: Vec::new(),
                                updates: Vec::new(),
                            });
                        }
                        self.begin_collection(
                            StopIntent::Reconfigure { children },
                            foreground,
                            services,
                        )
                    }
                    SettingsProgress::WriteScope => {
                        self.write_scope_change = true;
                        self.policy_baseline
                            .get_or_insert_with(|| broker.owner_policy_baseline());
                        self.begin_write_scope(foreground, services)
                    }
                    SettingsProgress::Committed { updates } => {
                        self.prepare_completion(broker, updates)
                    }
                }
            }
            NativeCommandEvent::WriteScopeDrained(result) => {
                result.map_err(OperationFailure::Domain)?;
                self.begin_write_scope(foreground, services)
            }
            NativeCommandEvent::RootIdle => {
                let NativeWork::Settings(settings) = &mut self.work else {
                    unreachable!("only a settled settings change waits for the root to end");
                };
                // The wait has no deadline; the configuration gets its own from the moment the
                // root ended.
                let deadline = tokio::time::Instant::now() + std::time::Duration::from_secs(30);
                self.deadline = Some(deadline);
                settings.reset_deadline(deadline);
                if matches!(foreground, TurnStatus::Idle) {
                    settings.collected();
                    self.stage = NativeCommandStage::Work;
                    return Ok(NativeCommandProgress::Waiting {
                        events: Vec::new(),
                        updates: Vec::new(),
                    });
                }
                self.begin_collection(
                    StopIntent::Reconfigure {
                        children: super::transition::ChildCollectionPolicy::Preserve,
                    },
                    foreground,
                    services,
                )
            }
            NativeCommandEvent::Compaction(event) => {
                let NativeWork::Compaction(compaction) = &mut self.work else {
                    unreachable!("compaction facts belong to the active compaction work")
                };
                match compaction.update(event, broker, can_commit, self.selected.as_ref())? {
                    CompactionProgress::Collect(children) => self.begin_collection(
                        StopIntent::Reconfigure { children },
                        foreground,
                        services,
                    ),
                    CompactionProgress::Waiting { updates } => Ok(NativeCommandProgress::Waiting {
                        events: Vec::new(),
                        updates,
                    }),
                    CompactionProgress::Committed { updates }
                    | CompactionProgress::Unsuccessful { updates } => {
                        self.prepare_completion(broker, updates)
                    }
                }
            }
            NativeCommandEvent::Transition(event) => {
                let mut observed = Vec::new();
                if let NativeWork::SteeringInterrupt { inputs } = &self.work
                    && matches!(
                        &event,
                        TransitionEvent::Acquired(super::transition::Acquisition::Ready(_))
                    )
                {
                    let (Some(foreground_id), TurnStatus::Running(scope)) =
                        (foreground_id, &foreground)
                    else {
                        return Ok(no_steering_work());
                    };
                    // This acquisition task has already yielded. Retain its result on any
                    // fallible preparation so cleanup never tries to await that task twice.
                    let preparation = (|| -> anyhow::Result<_> {
                        let pending = broker.pending_restart_steering(scope, inputs)?;
                        let queue = services.input.snapshot()?;
                        Ok((queue, pending))
                    })();
                    let (queue, (acknowledged, events)) = match preparation {
                        Ok(prepared) => prepared,
                        Err(error) => {
                            self.retain_transition_event(event);
                            return Err(OperationFailure::Domain(error));
                        }
                    };
                    observed = events;
                    if queue.suspended
                        || (!acknowledged
                            && !queue.messages.iter().any(|message| {
                                message.is_pending_steering()
                                    && inputs.iter().any(|id| id.as_str() == message.id)
                            }))
                    {
                        self.stage = NativeCommandStage::Ready(InvocationDisposition::COMMITTED);
                        return Ok(NativeCommandProgress::Waiting {
                            events: observed,
                            updates: Vec::new(),
                        });
                    }
                    self.command.stop_target = Some(super::queue::StopTarget {
                        foreground: foreground_id,
                        invocation: Some(scope.clone()),
                    });
                }
                match self
                    .transition
                    .as_mut()
                    .expect("collection facts belong to the active transition")
                    .update(event, foreground, broker, services)?
                {
                    TransitionProgress::Waiting { events, input } => {
                        observed.extend(events);
                        debug_assert!(
                            input.is_none(),
                            "internal reconfiguration does not suspend caller input"
                        );
                        Ok(NativeCommandProgress::Waiting {
                            events: observed,
                            updates: Vec::new(),
                        })
                    }
                    TransitionProgress::Finished {
                        outcome: TransitionOutcome::Reconfigured { exchange },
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
                        let execution = services.execution.clone();
                        self.stage =
                            NativeCommandStage::AcquiringExecution(tokio::spawn(async move {
                                execution
                                    .acquire_owned()
                                    .await
                                    .map_err(|_| CommandFailure::OwnershipUnavailable)
                            }));
                        Ok(NativeCommandProgress::Waiting {
                            events,
                            updates: Vec::new(),
                        })
                    }
                    TransitionProgress::Finished {
                        outcome: TransitionOutcome::Cancelled,
                        ..
                    } => {
                        unreachable!(
                            "permission changes never run explicit cancellation settlement"
                        )
                    }
                }
            }
            NativeCommandEvent::Execution(result) => {
                self.execution = Some(result.map_err(|_| OperationFailure::ExecutionUnavailable)?);
                if self.replay_resent
                    && let Some(prompt) = self.replay_prompt.clone()
                {
                    self.stage = NativeCommandStage::PreparingReplacement {
                        prompt: Some(prompt),
                    };
                    return Ok(NativeCommandProgress::Waiting {
                        events: Vec::new(),
                        updates: Vec::new(),
                    });
                }
                match &mut self.work {
                    NativeWork::SteeringInterrupt { .. } => {
                        let scope = self
                            .command
                            .stop_target
                            .as_ref()
                            .and_then(|target| target.invocation.as_ref())
                            .expect("collected steering has a scope");
                        let prompt = "Continue the interrupted response from the recorded work. Apply any steering included with this request. Do not repeat completed actions.".to_owned();
                        let transition = self
                            .transition
                            .as_ref()
                            .expect("steering collected before continuation");
                        self.stage = match transition.authorize_replacement(&scope.exchange_id)? {
                            Some(task) => {
                                NativeCommandStage::AuthorizingReplacement { task, prompt }
                            }
                            None => return Err(TransitionFailure::Uncertain.into()),
                        };
                        return Ok(NativeCommandProgress::Waiting {
                            events: Vec::new(),
                            updates: Vec::new(),
                        });
                    }
                    NativeWork::Settings(run) => run.collected(),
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
                    return self.replacement_failed(broker, services, error.into());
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
                            record.delivery,
                            crate::provider::submission::SendAttemptState::Prepared
                                | crate::provider::submission::SendAttemptState::Cancelled
                        )
                    {
                        let cause = record.error.unwrap_or_else(|| {
                            "the replacement ended before provider dispatch".into()
                        });
                        return self.steering_preparation_failed(
                            services,
                            &replacement.drafts,
                            anyhow::anyhow!(cause),
                        );
                    }
                    return Err(OperationFailure::SteeringAcceptanceUnconfirmed);
                }
                // Harness stopped this turn itself, so it resends the continuation once even when
                // the failed attempt's delivery is unknown: the continuation tells the model not
                // to repeat completed work, and a stranded exchange costs more than a duplicate.
                if !self.replay_resent && self.replay_prompt.is_some() {
                    self.replay_resent = true;
                    // An unconfirmed send leaves the provider's state unknown, so the owner may
                    // restart the provider before execution is free again; the resend's deadline
                    // starts now rather than when the configuration was admitted.
                    self.deadline =
                        Some(tokio::time::Instant::now() + std::time::Duration::from_secs(120));
                    let execution = services.execution.clone();
                    self.stage = NativeCommandStage::AcquiringExecution(tokio::spawn(async move {
                        execution
                            .acquire_owned()
                            .await
                            .map_err(|_| CommandFailure::OwnershipUnavailable)
                    }));
                    return Ok(NativeCommandProgress::Waiting {
                        events: Vec::new(),
                        updates: Vec::new(),
                    });
                }
                Ok(self.finish_replay(InvocationDisposition::RESUME_FAILED))
            }
            NativeCommandEvent::Ready => {
                if !can_commit {
                    return Err(OperationFailure::StorageUncommitted);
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
                            services.input.snapshot().map_err(OperationFailure::Domain)?
                                .messages.into_iter()
                                .filter(crate::input::InputMessage::is_pending_steering)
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
                        let eligible =
                            match selected.map(|selected| broker.owner_resume_selected(selected)) {
                                Some(Ok(eligible)) => eligible,
                                Some(Err(error)) if matches!(self.work, NativeWork::SteeringInterrupt { .. }) => {
                                    return self.steering_preparation_failed(services, &drafts, error);
                                }
                                Some(Err(error)) => {
                                    return self.replacement_failed(broker, services, error);
                                }
                                None => false,
                            };
                        let Some(prompt) = prompt.filter(|_| eligible) else {
                            // A resend that finds the exchange no longer resumable did not resume it.
                            self.stage = NativeCommandStage::Ready(if self.replay_resent {
                                InvocationDisposition::RESUME_FAILED
                            } else {
                                InvocationDisposition::COMMITTED
                            });
                            return Ok(NativeCommandProgress::Waiting {
                                events: Vec::new(),
                                updates: Vec::new(),
                            });
                        };
                        if !matches!(self.work, NativeWork::SteeringInterrupt { .. }) {
                            self.replay_prompt = Some(prompt.clone());
                        }
                        let mut events = Vec::new();
                        let steering =
                            if let NativeWork::SteeringInterrupt { inputs } = &mut self.work {
                                let scope = self
                                    .command
                                    .stop_target
                                    .as_ref()
                                    .and_then(|target| target.invocation.as_ref())
                                    .expect("collected steering has a scope");
                                let mut seen: std::collections::HashSet<_> =
                                    inputs.iter().map(|id| id.as_str().to_owned()).collect();
                                for message in &drafts {
                                    if seen.insert(message.id.clone()) {
                                        inputs.push(InputId::new(message.id.clone()).map_err(|error| {
                                            OperationFailure::Domain(error.into())
                                        })?);
                                    }
                                }
                                events = match broker.adopt_restart_steering(
                                    scope,
                                    &services.input,
                                    &self.command.record.request.id,
                                    inputs,
                                ) {
                                    Ok(events) => events,
                                    Err(error) => return self.steering_preparation_failed(services, &drafts, error),
                                };
                                Some(inputs.as_slice())
                            } else {
                                None
                            };
                        let (publication, updates) = crate::broker::publication::channel();
                        let transaction = broker.begin_selected_continuation_dispatch(
                            selected.expect("eligible continuation retains its selected exchange"),
                            prompt,
                            steering,
                            publication,
                        );
                        let transaction = match transaction {
                            Ok(Some(transaction)) => transaction,
                            Ok(None) if steering.is_some() => {
                                return self.steering_preparation_failed(
                                    services,
                                    &drafts,
                                    anyhow::anyhow!("the selected exchange could not start its replacement"),
                                );
                            }
                            Ok(None) => {
                                return Ok(self.finish_replay(InvocationDisposition::COMMITTED));
                            }
                            Err(error) if steering.is_some() => {
                                return self.steering_preparation_failed(services, &drafts, error);
                            }
                            Err(error) => return self.replacement_failed(broker, services, error),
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
                            execution: self.execution.take().expect("collected policy changes acquired exclusive execution before commit"),
                        }))
                    }

                    NativeCommandStage::Ready(outcome) => {
                        self.stage = NativeCommandStage::Ready(outcome.clone());
                        let outcome = match &self.command.record.request.command {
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
                                ConfigurationChange::Permission(
                                    PermissionChange::SetCheckEditing { .. }
                                    | PermissionChange::ToggleTuiTest,
                                )
                                | ConfigurationChange::CheckPreferences(_)
                                | ConfigurationChange::InputTimeouts(_),
                            )
                            | Command::Agent(_)
                            | Command::ContinueWorkflow(_)
                            | Command::Rollback(_)
                            | Command::Task(_)
                            | Command::Input(_) => unreachable!(
                                "native configuration completion matches its immutable command"
                            ),
                        };
                        Ok(NativeCommandProgress::Finished(outcome))
                    }
                    NativeCommandStage::AcquiringControl(_)
                    | NativeCommandStage::AcquiringObservation(_)
                    | NativeCommandStage::Work
                    | NativeCommandStage::Collecting
                    | NativeCommandStage::DrainingWriteScope
                    | NativeCommandStage::AwaitingRootIdle
                    | NativeCommandStage::AwaitingReplay { .. }
                    | NativeCommandStage::ReplayFailed
                    | NativeCommandStage::AcquiringExecution(_)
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
        matches!(self.work, NativeWork::Settings(_)) || self.write_scope_change
    }

    /// Return drafts that could not have reached either invocation to the explicit input queue.
    fn steering_preparation_failed(
        &self,
        services: &OwnerServices,
        unsent: &[crate::input::InputMessage],
        error: anyhow::Error,
    ) -> Result<NativeCommandProgress, OperationFailure> {
        if !super::failure::storage_failure(&error) {
            services
                .input
                .restore_unsent_steering(unsent, &format!("{error:#}"))
                .map_err(OperationFailure::Domain)?;
            return Err(OperationFailure::SteeringUnsent(error));
        }
        Err(OperationFailure::Domain(error))
    }

    /// Keep a restart failure separate from the settings already committed.
    fn replacement_failed(
        &mut self,
        broker: &HarnessBroker,
        services: &OwnerServices,
        error: anyhow::Error,
    ) -> Result<NativeCommandProgress, OperationFailure> {
        if !self.settings_committed_before_replacement() {
            return Err(OperationFailure::Domain(error));
        }
        tracing::dispatcher::with_default(&broker.trace.dispatch(), || {
            tracing::warn!(
                target: "forge::exchange",
                session_id = services.observer.session_id(),
                event_name = "exchange.configuration.resume_failed",
                command_id = self.command.record.request.id.as_str(),
                error = %format!("{error:#}"),
                "Settings committed but turn restart failed"
            );
        });
        Ok(self.finish_replay(InvocationDisposition::RESUME_FAILED))
    }

    fn finish_replay(&mut self, disposition: InvocationDisposition) -> NativeCommandProgress {
        self.stage = NativeCommandStage::Ready(disposition);
        NativeCommandProgress::Waiting {
            events: Vec::new(),
            updates: Vec::new(),
        }
    }

    /// Drain callbacks that can survive a normal permission change and preserve child owners.
    fn begin_write_scope(
        &mut self,
        foreground: TurnStatus,
        services: &OwnerServices,
    ) -> Result<NativeCommandProgress, OperationFailure> {
        let wait = match &foreground {
            TurnStatus::Running(scope) => {
                let children = services
                    .children
                    .has_active_task(scope.exchange_id.as_str());
                if children {
                    // Restarting the parent before its children settle would close their exchange.
                    self.write_drain = None;
                    true
                } else if !matches!(self.stage, NativeCommandStage::DrainingWriteScope) {
                    let watchdog = services
                        .observer
                        .session_events()
                        .tool_watchdog(scope)
                        .map_err(|error| OperationFailure::Domain(error.into()))?
                        .ok_or(OperationFailure::ExecutionUnavailable)?;
                    self.write_drain = Some(
                        watchdog
                            .drain_write_scope()
                            .map_err(OperationFailure::Domain)?,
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

    /// Authorize one collection scope while retaining existing generation and control capabilities.
    fn begin_collection(
        &mut self,
        intent: StopIntent,
        foreground: TurnStatus,
        services: &OwnerServices,
    ) -> Result<NativeCommandProgress, OperationFailure> {
        if self.generation.is_none()
            || self.control.is_none() && !matches!(intent, StopIntent::SteeringInterrupt)
        {
            return Err(OperationFailure::ExecutionUnavailable);
        }
        if matches!(foreground, TurnStatus::Blocked) {
            return Err(OperationFailure::Transition(TransitionFailure::Rejected(
                CommandFailure::StopFailed,
            )));
        }
        self.transition = Some(ExchangeStop::start_at(
            self.command.record.request.id.clone(),
            intent,
            services,
            self.generation.clone(),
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
    fn prepare_completion(
        &mut self,
        broker: &mut HarnessBroker,
        mut updates: Vec<SessionUpdate>,
    ) -> Result<NativeCommandProgress, OperationFailure> {
        let completed = broker
            .owner_finish_configuration(
                Some(&self.command.record.request.id),
                self.selected.as_ref(),
                self.policy_baseline.as_ref(),
            )
            .map_err(OperationFailure::Domain)?;
        // The old foreground is collected and surviving helpers now use the committed scope.
        self.write_drain.take();
        updates.extend(completed.delivery.into_updates());
        self.stage = match (
            completed.resume,
            self.selected.as_ref(),
            self.transition.as_ref(),
        ) {
            (Some(prompt), Some(selected), Some(transition)) => {
                match transition.authorize_replacement(selected) {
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
    pub(super) fn into_retained(self) -> (QueuedCommand, RetainedTransition) {
        let mut transition = self
            .transition
            .map(ExchangeStop::into_retained)
            .unwrap_or_else(|| RetainedTransition::configuration(self.control));
        transition.retain_generation(self.generation);
        match self.stage {
            NativeCommandStage::AcquiringControl(task) => {
                transition.retain_job(tokio::spawn(async move {
                    task.await
                        .map(drop)
                        .map_err(|_| crate::provider::ProviderError::MutationUnconfirmed)
                }))
            }
            NativeCommandStage::AcquiringObservation(task) => {
                transition.retain_job(tokio::spawn(async move {
                    task.await
                        .map(drop)
                        .map_err(|_| crate::provider::ProviderError::MutationUnconfirmed)
                }))
            }
            NativeCommandStage::AcquiringExecution(task) => {
                transition.retain_job(tokio::spawn(async move {
                    task.await
                        .map(drop)
                        .map_err(|_| crate::provider::ProviderError::MutationUnconfirmed)
                }))
            }
            NativeCommandStage::AuthorizingReplacement { task, .. } => {
                transition.retain_job(task);
            }
            NativeCommandStage::Work
            | NativeCommandStage::Collecting
            | NativeCommandStage::DrainingWriteScope
            | NativeCommandStage::AwaitingRootIdle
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
                    transition.retain_job(job);
                }
            }
            NativeWork::Compaction(run) => run.retain(&mut transition),
            NativeWork::Permission | NativeWork::SteeringInterrupt { .. } => {}
        }
        (self.command, transition)
    }
}

/// Carry one identified native policy stage result back to the session owner.
pub(super) enum NativeCommandEvent {
    /// End command observation while every stage retains its native or host worker.
    Deadline,
    Control(Result<tokio::sync::OwnedSemaphorePermit, CommandFailure>),
    Observation(Result<ProviderGenerationPermit, CommandFailure>),
    Settings(SettingsEvent),
    WriteScopeDrained(anyhow::Result<()>),
    /// The root turn ended while a settled change waited for its children's parent.
    RootIdle,
    ReplayAccepted,
    ReplayFailed,
    Compaction(CompactionEvent),
    Transition(TransitionEvent),
    Execution(Result<ExecutionPermit, CommandFailure>),
    ReplacementAuthorized {
        result: Result<(), crate::provider::ProviderError>,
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
            Self::Observation(_) => "configuration_observation_acquired",
            Self::Settings(event) => event.name(),
            Self::WriteScopeDrained(_) => "write_scope_drained",
            Self::RootIdle => "configuration_root_idle",
            Self::ReplayAccepted => "write_scope_replay_accepted",
            Self::ReplayFailed => "write_scope_replay_failed",
            Self::Compaction(event) => event.name(),
            Self::Transition(event) => event.name(),
            Self::Execution(_) => "execution_acquired",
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
    CompactionUnsuccessful(super::compaction::UnsuccessfulCompaction),
}

/// Transfer replacement resources into foreground ownership before confirming command completion.
pub(super) struct NativeCommandReplacement {
    pub(super) id: uuid::Uuid,
    pub(super) events: Vec<SessionEvent>,
    pub(super) transaction: TurnTransaction,
    pub(super) updates: SessionUpdateStream,
    pub(super) execution: ExecutionPermit,
}

enum NativeCommandStage {
    AcquiringControl(
        tokio::task::JoinHandle<Result<tokio::sync::OwnedSemaphorePermit, CommandFailure>>,
    ),
    AcquiringObservation(tokio::task::JoinHandle<Result<ProviderGenerationPermit, CommandFailure>>),
    Work,
    DrainingWriteScope,
    /// A settled change found the root running for child agents; it applies once the root turn
    /// ends, because stopping that turn would finalize it over an unsettled delegation tree.
    AwaitingRootIdle,
    Collecting,
    AcquiringExecution(tokio::task::JoinHandle<Result<ExecutionPermit, CommandFailure>>),
    AuthorizingReplacement {
        task: tokio::task::JoinHandle<Result<(), crate::provider::ProviderError>>,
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
    Permission,
    Compaction(ContextCompactionRun),
}

/// Finish a stale steering command without stopping or reviving any foreground work.
fn no_steering_work() -> NativeCommandProgress {
    NativeCommandProgress::Finished(CommandOutcome::Cancelled(
        super::command::CancellationOutcome::NoWork,
    ))
}
