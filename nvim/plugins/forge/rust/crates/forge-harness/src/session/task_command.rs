//! Advance task control through owner collection, atomic task commits, and journaled input scheduling.

use crate::session::command::ExchangeContinuationAuthority as _;
use forge_protocol::message::SessionEvent;
use tokio::sync::OwnedSemaphorePermit;
use tokio::task::JoinHandle;

use super::{
    command::{
        Command, CommandFailure, InputId, InputRevision, NewGoal, NewPlan, PlanRevisionSelection,
        PlanSelection, PlanSourceGuard, TaskCommand, TaskCommandCheckpoint, TaskCommandFailure,
        TaskCommandOutcome, TaskSynchronizationFailure,
    },
    failure::OperationFailure,
    queue::QueuedCommand,
    services::ExecutionServices,
    transition::{
        CheckCollectionPolicy, ExchangeStop, RetainedTransition, StopIntent, TransitionEvent,
        TransitionFailure, TransitionOutcome, TransitionProgress, TurnStatus,
    },
};

/// Read the single owner's complete boundary for installing task input.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(super) enum TaskDeliveryGate {
    /// No foreground, steering, or queued preparation occupies the delivery slot.
    Open,
    /// Retain acquired resources while the owner finishes earlier work.
    Waiting,
    /// Surface a finite failure when earlier cleanup cannot restore the delivery slot.
    Unavailable,
}

/// Retain one task command and its resources independently of response observers.
pub(super) struct TaskCommandRun {
    pub(super) command: QueuedCommand,
    stage: TaskStage,
    checkpoint: Option<TaskCommandCheckpoint>,
    control: Option<OwnedSemaphorePermit>,
    transition: Option<ExchangeStop>,
    outcome_owner: Option<crate::session::updates::TimelineOwner>,
    /// Questions collection retired, reported once the commit shows whether their task survives.
    lost_questions: Vec<crate::session::questions::QuestionRecord>,
    /// The failure of this command's own turn when it ended before its handoff began.
    refusal: Option<String>,
    /// A new task commits beside the running turn instead of collecting it; the kind of task it
    /// replaced decides whether that turn hears of the change.
    concurrent: Option<Option<crate::session::tasks::TaskKind>>,
}

impl TaskCommandRun {
    /// Acquire compatibility control once for lifecycle commands; collection inherits that capability.
    /// Local policy changes rely on the task mutation fence and do not acquire native lanes.
    pub(super) fn start(command: QueuedCommand, services: &ExecutionServices) -> Self {
        let stage = Self::first_stage(&command, services);
        Self {
            command,
            checkpoint: None,
            control: None,
            transition: None,
            outcome_owner: None,
            lost_questions: Vec::new(),
            refusal: None,
            concurrent: None,
            stage,
        }
    }

    fn first_stage(command: &QueuedCommand, services: &ExecutionServices) -> TaskStage {
        let local = matches!(
            &command.record.request.command,
            Command::Task(TaskCommand::SetAutoAccept(_))
        );
        if local {
            return TaskStage::Preflight;
        }
        let control = services.control.clone();
        TaskStage::Acquiring(tokio::spawn(async move {
            tokio::time::timeout(std::time::Duration::from_secs(60), control.acquire_owned())
                .await
                .ok()
                .and_then(Result::ok)
                .ok_or(CommandFailure::OwnershipUnavailable)
        }))
    }

    fn record_acceptance(
        &self,
        selection: &super::command::PlanExecutionSelection,
        validated: &crate::session::state::ValidatedPlanExecution,
        owner: Option<crate::session::updates::TimelineOwner>,
        services: &ExecutionServices,
    ) -> crate::error::Result<Option<crate::session::updates::TimelineOwner>> {
        let mut store = crate::history::writer::HistoryWriter::lease_for(&services.root)?;
        let session = services.observer.session_id();
        let id = format!(
            "plan_acceptance:{}",
            self.command.record.request.id.as_str()
        );
        let waiting_for_exchange = owner.is_some();
        let owner = {
            match owner {
                Some(owner) => Some(owner),
                None => store.plan_submission_notice_owner(session, selection.source())?,
            }
        };
        let new_notice = store.terminal_disposition(session, &id)?.is_none();
        let exchange = owner
            .as_ref()
            .and_then(|owner| owner.exchange_id())
            .map(str::to_owned);
        let event = if let Some(owner) = owner.as_ref() {
            let message = if waiting_for_exchange {
                "Plan review decision recorded. Waiting for the planning exchange to close"
            } else {
                "Plan approved. Execution is waiting to start"
            };
            Some(crate::session::updates::SessionEventRecord {
                id: format!("{session}:terminal:{id}"),
                session_id: session.into(),
                owner: owner.clone(),
                created_at_ms: owner_now_ms().map_err(|error| {
                    crate::error::HarnessError::Rejected((error.diagnostic()).to_string())
                })?,
                detail: crate::session::updates::SessionEventKind::TaskAdvancement {
                    message: message.into(),
                },
            })
        } else {
            None
        };
        store.record_plan_acceptance_request(
            session,
            &id,
            selection,
            validated.request(),
            event,
        )?;
        drop(store);
        if new_notice {
            services.publish_settled_task_notices(exchange.into_iter().collect());
        }
        Ok(owner.filter(|owner| owner.exchange_id().is_some()))
    }

    /// Preserve a definite failed acceptance instead of leaving its timeline waiting forever.
    pub(super) fn reject_recorded_acceptance(
        &self,
        services: &ExecutionServices,
        reason: &str,
    ) -> crate::error::Result<()> {
        use crate::history::TerminalDisposition;
        let mut store = crate::history::writer::HistoryWriter::lease_for(&services.root)?;
        let session_id = services.observer.session_id();
        let request_id = format!(
            "plan_acceptance:{}",
            self.command.record.request.id.as_str()
        );
        let owner = if matches!(
            store.terminal_disposition(session_id, &request_id)?,
            Some(TerminalDisposition::Pending)
        ) {
            store.task_terminal_notice_owner(session_id, &request_id)?
        } else {
            None
        };
        store.reject_terminal_request(session_id, &request_id, reason)?;
        drop(store);
        let exchange = owner
            .as_ref()
            .and_then(|owner| owner.exchange_id())
            .map(str::to_owned);
        services.publish_settled_task_notices(exchange.into_iter().collect());
        Ok(())
    }

    /// Drain the collection fact for the foreground that this task operation owns.
    pub(super) fn take_collection_signal(
        &mut self,
    ) -> Option<crate::session::state::ForegroundSignal> {
        self.transition
            .as_mut()
            .and_then(ExchangeStop::take_collection_signal)
    }

    /// Close tool admission only while old invocation work is being collected or replaced.
    pub(super) fn closes_tool_admission(&self) -> bool {
        match &self.stage {
            TaskStage::Acquiring(_) | TaskStage::Preflight => !matches!(
                &self.command.record.request.command,
                Command::Task(TaskCommand::SetAutoAccept(_) | TaskCommand::EditPlan(_))
            ),
            // A task created beside a running turn leaves that turn's tools working.
            TaskStage::PreparingCreation { .. } => self.concurrent.is_none(),
            TaskStage::Collecting(_)
            | TaskStage::SettlingFinalization { .. }
            | TaskStage::PreparingExecution { .. } => true,
            TaskStage::PreparingOperation { .. } | TaskStage::Commit(_) => {
                self.transition.is_some()
            }
            TaskStage::AcquiringDelivery(_)
            | TaskStage::AwaitingInput(_)
            | TaskStage::AwaitingDispatch { .. }
            | TaskStage::Ready(_)
            | TaskStage::Consumed => false,
        }
    }

    /// Get committed task evidence for failures whose native resources require collection.
    pub(super) fn checkpoint(&self) -> Option<&TaskCommandCheckpoint> {
        self.checkpoint.as_ref()
    }

    /// Pause the task this command activated when its input was never dispatched.
    ///
    /// The task change commits before the input it schedules, because input delivery reads the
    /// committed task to authorize that input. When scheduling then ends without a dispatch, the
    /// committed task would read as working with no turn, no exchange, and no provider process,
    /// and a second resume would be refused because the task is not paused. Pausing restores the
    /// state the command found, so the failure leaves a task the user can resume or clear.
    /// Returns whether the task was paused; a task that a Stop already paused, or that another
    /// change replaced or revised, is left as it is.
    pub(super) fn pause_undispatched_task(
        &self,
        services: &ExecutionServices,
    ) -> crate::error::Result<bool> {
        let committed = match &self.checkpoint {
            Some(TaskCommandCheckpoint::InputPending { task, .. }) => task,
            Some(TaskCommandCheckpoint::WorkflowInputPending {
                task: Some(task), ..
            }) => task,
            Some(TaskCommandCheckpoint::WorkflowInputPending { task: None, input }) => {
                services
                    .questions
                    .retire_explicit_continuation(input.as_str())?;
                return Ok(false);
            }
            Some(TaskCommandCheckpoint::Control { .. }) | None => return Ok(false),
        };
        let Some(current) = services.tasks.current()? else {
            return Ok(false);
        };
        if committed.validate(Some(&current)).is_err()
            || !matches!(
                current.status(),
                crate::session::tasks::TaskStatus::Ready
                    | crate::session::tasks::TaskStatus::Running
            )
        {
            return Ok(false);
        }
        let mut store = crate::history::writer::HistoryWriter::lease_for(&services.root)?;
        let now_ms = owner_now_ms().map_err(|error| {
            crate::error::HarnessError::Rejected((error.diagnostic()).to_string())
        })?;
        match services.tasks.change(
            &mut store,
            Some(committed.revision()),
            crate::session::tasks::TaskChange::Pause,
            now_ms,
        ) {
            Ok(_) => Ok(true),
            Err(error) if matches!(error.kind(), crate::error::HarnessError::StaleTask(_)) => {
                Ok(false)
            }
            Err(error) => Err(error),
        }
    }

    /// Trace captured task authority without changing the durable outer command kind.
    pub(super) fn captured_task(&self) -> Option<&super::command::TaskSelection> {
        match &self.command.record.request.command {
            Command::Task(intent) => intent.target(),
            Command::ContinueWorkflow(request) => request
                .execution()
                .and_then(|selection| selection.prior())
                .or_else(|| {
                    self.checkpoint
                        .as_ref()
                        .and_then(TaskCommandCheckpoint::task)
                }),
            _ => None,
        }
    }

    /// Trace the plan source shared by direct execution and explicit workflow continuation.
    pub(super) fn captured_plan(&self) -> Option<PlanSourceGuard> {
        match &self.command.record.request.command {
            Command::Task(intent) => intent.plan_source(),
            Command::ContinueWorkflow(request) => request
                .execution()
                .map(|selection| PlanSourceGuard::Working(selection.source().clone())),
            _ => None,
        }
    }

    /// Identify local task preparation whose timeout must not be reported as native collection failure.
    pub(super) fn preparing(&self) -> bool {
        matches!(
            self.stage,
            TaskStage::PreparingCreation { .. }
                | TaskStage::PreparingExecution { .. }
                | TaskStage::PreparingOperation { .. }
        )
    }

    /// Retire yielded worker handles even when a prior owner-storage check prevents applying their result.
    pub(super) fn consume_completed_worker(&mut self, event: &TaskCommandEvent) {
        if matches!(
            event,
            TaskCommandEvent::Control(_)
                | TaskCommandEvent::Delivery(_)
                | TaskCommandEvent::Prepared(_)
                | TaskCommandEvent::ExecutionPrepared(_)
                | TaskCommandEvent::OperationPrepared(_)
        ) {
            self.stage = TaskStage::Consumed;
        }
    }

    /// Correlate shared input preparation with this command before its foreground can dispatch.
    pub(super) fn input_foreground(
        &mut self,
        input: &InputRevision,
        work: uuid::Uuid,
        receipt: forge_provider_api::SubmissionId,
    ) -> bool {
        if matches!(&self.stage, TaskStage::AwaitingInput(expected) if expected == input) {
            self.stage = TaskStage::AwaitingDispatch {
                input: input.clone(),
                work,
                receipt,
                deadline: tokio::time::Instant::now() + std::time::Duration::from_secs(30),
            };
            return true;
        }
        false
    }

    /// Complete startup only on the handoff of the exact foreground installed for its input.
    pub(super) fn observe_dispatch(
        &mut self,
        work: uuid::Uuid,
        confirmation: &forge_provider_api::submission::DispatchConfirmation,
    ) {
        if !matches!(&self.stage, TaskStage::AwaitingDispatch { work: expected, .. } if *expected == work)
        {
            return;
        }
        let TaskStage::AwaitingDispatch { receipt, .. } = &self.stage else {
            unreachable!("matching task handoff retains its expected input receipt")
        };
        if !matches!(confirmation.target(), forge_provider_api::submission::DispatchTarget::Input(id) if id == receipt)
        {
            self.dispatch_lost(work);
            return;
        }
        let checkpoint = self
            .checkpoint
            .as_ref()
            .expect("confirmed task handoff retains its checkpoint");
        let outcome = match checkpoint {
            TaskCommandCheckpoint::InputPending { task, input }
                if matches!(&self.command.record.request.command, Command::Task(_)) =>
            {
                TaskCommandOutcome::Started {
                    task: task.clone(),
                    input: input.clone(),
                    scope: confirmation.scope().clone(),
                    binding: confirmation.binding().clone(),
                }
            }
            TaskCommandCheckpoint::InputPending { task, input } => TaskCommandOutcome::Continued {
                task: Some(task.clone()),
                input: InputId::new(input.as_str()).expect("task input identity is validated"),
                scope: confirmation.scope().clone(),
                binding: confirmation.binding().clone(),
            },
            TaskCommandCheckpoint::WorkflowInputPending { task, input } => {
                TaskCommandOutcome::Continued {
                    task: task.clone(),
                    input: input.clone(),
                    scope: confirmation.scope().clone(),
                    binding: confirmation.binding().clone(),
                }
            }
            TaskCommandCheckpoint::Control { .. } => {
                unreachable!("finite controls do not dispatch input")
            }
        };
        self.stage = TaskStage::Ready(Box::new(Ok(outcome)));
    }

    /// Wake the command when its exact foreground loses handoff observation.
    pub(super) fn dispatch_lost(&mut self, work: uuid::Uuid) {
        if let TaskStage::AwaitingDispatch {
            work: expected,
            deadline,
            ..
        } = &mut self.stage
            && *expected == work
        {
            *deadline = tokio::time::Instant::now();
        }
    }

    /// Wake the command with its turn's own cause when that turn failed before its handoff began.
    ///
    /// The provider never received the input, so reporting that it "did not confirm" the input
    /// would misdescribe the failure and hide its cause.
    pub(super) fn dispatch_refused(&mut self, work: uuid::Uuid, cause: String) {
        if matches!(&self.stage, TaskStage::AwaitingDispatch { work: expected, .. } if *expected == work)
        {
            self.refusal = Some(cause);
            self.dispatch_lost(work);
        }
    }

    /// Identify a committed task command whose only outstanding work is input handoff.
    pub(super) fn waiting_for_handoff(&self) -> bool {
        matches!(
            self.stage,
            TaskStage::AwaitingInput(_) | TaskStage::AwaitingDispatch { .. }
        )
    }

    /// Allow Stop to bypass task preparation without cutting a plan-document edit in half.
    pub(super) fn can_stop(&self) -> bool {
        self.waiting_for_handoff()
            || matches!(self.stage, TaskStage::Acquiring(_) | TaskStage::Preflight)
            || (self.preparing()
                && !matches!(
                    &self.command.record.request.command,
                    Command::Task(TaskCommand::EditPlan(_))
                ))
    }

    /// Cancel preparation or finish a committed handoff with its original commit evidence.
    pub(super) fn stop(&mut self) {
        if !self.can_stop() {
            return;
        }
        let failure = if self.waiting_for_handoff() {
            self.failure(TaskSynchronizationFailure::Stopped)
        } else {
            match &self.stage {
                TaskStage::Acquiring(task) => task.abort(),
                TaskStage::PreparingCreation { task, .. } => task.abort(),
                TaskStage::PreparingExecution { task, .. } => task.abort(),
                TaskStage::PreparingOperation { task, .. } => task.abort(),
                _ => {}
            }
            CommandFailure::Task(TaskCommandFailure::PreparationStopped)
        };
        self.stage = TaskStage::Ready(Box::new(Err(failure)));
    }

    /// Preserve task commit evidence when shared input work fails before confirmed dispatch.
    pub(super) fn input_ended(&mut self, input: &InputRevision) {
        if matches!(&self.stage, TaskStage::AwaitingInput(expected) if expected == input) {
            let failure = self.failure(TaskSynchronizationFailure::InputPreparationUnavailable);
            self.stage = TaskStage::Ready(Box::new(Err(failure)));
        } else if let TaskStage::AwaitingDispatch {
            input: expected,
            deadline,
            ..
        } = &mut self.stage
            && expected == input
        {
            // Once foreground owns the send, missing handoff requires the uncertainty/collection path.
            *deadline = tokio::time::Instant::now();
        }
    }

    /// Await one retained fact while provider observations and caller intake continue to advance.
    pub(super) async fn next(
        &mut self,
        foreground: TurnStatus,
        delivery: TaskDeliveryGate,
    ) -> TaskCommandEvent {
        match &mut self.stage {
            TaskStage::Preflight => TaskCommandEvent::Preflight,
            TaskStage::Acquiring(task) => TaskCommandEvent::Control(
                task.await
                    .unwrap_or(Err(CommandFailure::OwnershipUnavailable)),
            ),
            TaskStage::PreparingCreation { task, deadline } => tokio::select! {
                biased;
                prepared = task => TaskCommandEvent::Prepared(prepared.unwrap_or(Err(TaskCommandFailure::PreparationUnavailable))),
                _ = tokio::time::sleep_until(*deadline) => TaskCommandEvent::PreparationDeadline,
            },
            TaskStage::PreparingExecution { task, deadline } => tokio::select! {
                biased;
                prepared = task => TaskCommandEvent::ExecutionPrepared(prepared.unwrap_or(Err(TaskCommandFailure::PreparationUnavailable))),
                _ = tokio::time::sleep_until(*deadline) => TaskCommandEvent::PreparationDeadline,
            },
            TaskStage::PreparingOperation { task, deadline } => tokio::select! {
                biased;
                prepared = task => TaskCommandEvent::OperationPrepared(prepared.unwrap_or_else(|_| Err(rejected(TaskCommandFailure::PreparationUnavailable)))),
                _ = tokio::time::sleep_until(*deadline) => TaskCommandEvent::PreparationDeadline,
            },
            TaskStage::Collecting(_) | TaskStage::SettlingFinalization { .. } => {
                TaskCommandEvent::Transition(
                    self.transition
                        .as_mut()
                        .expect("task collection retains its transition")
                        .next(foreground.clone())
                        .await,
                )
            }
            TaskStage::Commit(_) => TaskCommandEvent::Commit,
            // A ready semaphore acquisition does not imply that the owner released all prior work.
            TaskStage::AcquiringDelivery(_) if delivery == TaskDeliveryGate::Waiting => {
                std::future::pending().await
            }
            TaskStage::AcquiringDelivery(task) => TaskCommandEvent::Delivery(
                task.await
                    .unwrap_or(Err(CommandFailure::OwnershipUnavailable)),
            ),
            TaskStage::AwaitingInput(_) => std::future::pending().await,
            TaskStage::AwaitingDispatch { deadline, .. } => {
                tokio::time::sleep_until(*deadline).await;
                TaskCommandEvent::DispatchDeadline
            }
            TaskStage::Ready(_) => TaskCommandEvent::Ready,
            TaskStage::Consumed => std::future::pending().await,
        }
    }

    /// Apply facts and mutate task authority only while the session owner holds its update boundary.
    pub(super) fn update(
        &mut self,
        event: TaskCommandEvent,
        foreground: TurnStatus,
        broker: &mut crate::session::state::HarnessBroker,
        services: &ExecutionServices,
        can_commit: bool,
        can_deliver: bool,
    ) -> Result<TaskCommandProgress, OperationFailure> {
        // Acquisitions have already yielded their result; failure retention must not await their handles twice.
        self.consume_completed_worker(&event);
        let preparation_failed = matches!(
            &event,
            TaskCommandEvent::Prepared(Err(_))
                | TaskCommandEvent::ExecutionPrepared(Err(_))
                | TaskCommandEvent::OperationPrepared(Err(_))
        );
        if preparation_failed
            || !can_commit
                && matches!(
                    &event,
                    TaskCommandEvent::Prepared(_)
                        | TaskCommandEvent::ExecutionPrepared(_)
                        | TaskCommandEvent::OperationPrepared(_)
                )
        {
            self.reconcile_source_artifacts(services)?;
        }
        if !can_commit {
            if let TaskCommandEvent::Transition(event) = event
                && let Some(transition) = self.transition.as_mut()
            {
                transition.retain_uncommitted(event);
            }
            return Err(OperationFailure::StorageUncommitted);
        }
        match event {
            TaskCommandEvent::Control(result) => {
                self.control = Some(result.map_err(|error| {
                    OperationFailure::Transition(TransitionFailure::Rejected(error))
                })?);
                self.prepare(broker, services, foreground)
            }
            TaskCommandEvent::Preflight => {
                self.stage = TaskStage::Consumed;
                self.prepare(broker, services, foreground)
            }
            TaskCommandEvent::Prepared(result) => {
                let prepared = result.map_err(rejected)?;
                let current = services.tasks.current().map_err(OperationFailure::Domain)?;
                match &prepared.prior {
                    Some(prior) => prior
                        .validate_observation(current.as_ref())
                        .map_err(|_| rejected(TaskCommandFailure::Changed))?,
                    None if current.is_none() => {}
                    None => return Err(rejected(TaskCommandFailure::Changed)),
                }
                self.stage = TaskStage::Commit(TaskCommit::Creation(prepared));
                Ok(TaskCommandProgress::waiting())
            }
            TaskCommandEvent::OperationPrepared(result) => {
                self.stage = TaskStage::Commit(result?);
                Ok(TaskCommandProgress::waiting())
            }
            TaskCommandEvent::ExecutionPrepared(result) => {
                let prepared = match result {
                    Ok(prepared) => prepared,
                    Err(failure) => {
                        self.withdraw_refused_acceptance(&failure, services)?;
                        return Err(rejected(failure));
                    }
                };
                self.stage = TaskStage::Commit(TaskCommit::Execution(prepared));
                Ok(TaskCommandProgress::waiting())
            }
            TaskCommandEvent::PreparationDeadline => Err(OperationFailure::JobDeadline),
            TaskCommandEvent::Transition(event) => {
                match self
                    .transition
                    .as_mut()
                    .expect("task transition events retain their collection")
                    .update(event, foreground, broker, services)
                    .map_err(OperationFailure::Transition)?
                {
                    TransitionProgress::Waiting { events, input } => {
                        Ok(TaskCommandProgress::Waiting {
                            events,
                            input: input.map(|input| *input),
                        })
                    }
                    TransitionProgress::Finished {
                        outcome: TransitionOutcome::Cancelled,
                        events,
                    } if matches!(self.stage, TaskStage::SettlingFinalization { .. }) => {
                        let TaskStage::SettlingFinalization { outcome } =
                            std::mem::replace(&mut self.stage, TaskStage::Consumed)
                        else {
                            unreachable!("finalization settlement retains its committed outcome")
                        };
                        self.transition.take();
                        Ok(TaskCommandProgress::Finished {
                            outcome: Ok(*outcome),
                            events,
                        })
                    }
                    TransitionProgress::Finished {
                        outcome: TransitionOutcome::Reconfigured { .. },
                        events,
                    } => {
                        let TaskStage::Collecting(mutation) =
                            std::mem::replace(&mut self.stage, TaskStage::Consumed)
                        else {
                            unreachable!("task collection retains its pending mutation")
                        };
                        match mutation {
                            TaskCollection::Creation { request, prior } => {
                                self.prepare_creation(*request, prior, services)?
                            }
                            TaskCollection::Mutation { intent, prior } => {
                                self.prepare_mutation(*intent, prior, services)?
                            }
                            TaskCollection::Control(permit) => {
                                self.stage = TaskStage::Commit(TaskCommit::Control(permit));
                            }
                        }
                        Ok(TaskCommandProgress::Waiting {
                            events,
                            input: None,
                        })
                    }
                    TransitionProgress::Finished {
                        outcome: TransitionOutcome::Cancelled,
                        ..
                    } => unreachable!(
                        "task controls use parked collection, not exchange-cancel outcomes"
                    ),
                }
            }
            TaskCommandEvent::Commit => {
                let TaskStage::Commit(mutation) =
                    std::mem::replace(&mut self.stage, TaskStage::Consumed)
                else {
                    unreachable!("task commit consumes its prepared mutation once")
                };
                // Commit task state with its finite result or journaled input checkpoint.
                let mut store = crate::history::writer::HistoryWriter::lease_for(&services.root)
                    .map_err(|error| OperationFailure::Domain(error.into()))?;
                let now = std::time::SystemTime::now()
                    .duration_since(std::time::UNIX_EPOCH)
                    .map_err(|error| OperationFailure::Domain(error.into()))?;
                let now_ms = i64::try_from(now.as_millis())
                    .map_err(|error| OperationFailure::Domain(error.into()))?;
                let mut acceptance_owner = None;
                let committed = match mutation {
                    TaskCommit::Mutation {
                        intent,
                        prior,
                        change,
                    } => {
                        let finite = matches!(intent.as_ref(), TaskCommand::EditPlan(_))
                            || matches!(intent.as_ref(), TaskCommand::CancelPlan(_))
                                && matches!(
                                    &change.change,
                                    crate::session::tasks::TaskChange::Preserve
                                );
                        services
                            .tasks
                            .apply_owner_mutation(
                                &mut store,
                                crate::session::tasks::OwnerTaskCommit {
                                    id: &self.command.record.request.id,
                                    permit: prior.as_ref(),
                                    now_ms,
                                    notice_owner: self.outcome_owner.as_ref(),
                                },
                                &intent,
                                *change,
                            )
                            .map(|checkpoint| match checkpoint {
                                TaskCommandCheckpoint::Control { outcome } if finite => {
                                    TaskCommitResult::Complete(*outcome)
                                }
                                checkpoint => TaskCommitResult::ScheduleInput(checkpoint),
                            })
                    }
                    TaskCommit::QuestionWait {
                        request,
                        prior,
                        questions,
                    } => services
                        .tasks
                        .apply_owner_question_wait(
                            &mut store,
                            &self.command.record.request.id,
                            &request,
                            prior.as_ref(),
                            questions,
                            now_ms,
                        )
                        .map(TaskCommitResult::Complete),
                    TaskCommit::Continuation(prepared) => {
                        let PreparedContinuation {
                            request,
                            prior,
                            change,
                            instruction,
                        } = *prepared;
                        services
                            .tasks
                            .apply_owner_continuation(
                                &mut store,
                                crate::session::tasks::OwnerTaskCommit {
                                    id: &self.command.record.request.id,
                                    permit: prior.as_ref(),
                                    now_ms,
                                    notice_owner: None,
                                },
                                &request,
                                change,
                                instruction,
                            )
                            .map(|checkpoint| match checkpoint {
                                TaskCommandCheckpoint::Control { outcome } => {
                                    TaskCommitResult::Complete(*outcome)
                                }
                                checkpoint => TaskCommitResult::ScheduleInput(checkpoint),
                            })
                    }
                    TaskCommit::Execution(prepared) => {
                        let PreparedExecution {
                            selection,
                            prior,
                            mut change,
                            question_set,
                        } = *prepared;
                        if let Command::ContinueWorkflow(request) =
                            &self.command.record.request.command
                        {
                            change.effects.continuation_guard.push(request.clone());
                        }
                        if let Some(receipt) = &change.effects.terminal_commit
                            && matches!(
                                store
                                    .terminal_disposition(
                                        services.observer.session_id(),
                                        &receipt.id
                                    )
                                    .map_err(OperationFailure::Domain)?,
                                Some(crate::history::TerminalDisposition::Pending)
                            )
                        {
                            acceptance_owner = store
                                .task_terminal_notice_owner(
                                    services.observer.session_id(),
                                    &receipt.id,
                                )
                                .map_err(OperationFailure::Domain)?;
                        }
                        services
                            .tasks
                            .apply_owner_execution(
                                &mut store,
                                crate::session::tasks::OwnerTaskCommit {
                                    id: &self.command.record.request.id,
                                    permit: prior.as_ref(),
                                    now_ms,
                                    notice_owner: self.outcome_owner.as_ref(),
                                },
                                &selection,
                                change,
                                question_set,
                            )
                            .map(|checkpoint| match checkpoint {
                                TaskCommandCheckpoint::Control { outcome } => {
                                    TaskCommitResult::Complete(*outcome)
                                }
                                checkpoint @ (TaskCommandCheckpoint::InputPending { .. }
                                | TaskCommandCheckpoint::WorkflowInputPending {
                                    ..
                                }) => TaskCommitResult::ScheduleInput(checkpoint),
                            })
                    }

                    TaskCommit::Control(permit) => services
                        .tasks
                        .apply_owner_command(
                            &mut store,
                            &self.command.record.request.id,
                            self.intent(),
                            &permit,
                            now_ms,
                            self.outcome_owner.as_ref(),
                        )
                        .map(|outcome| match outcome {
                            outcome @ TaskCommandOutcome::AutoAcceptChanged { .. } => {
                                TaskCommitResult::Complete(outcome)
                            }
                            outcome @ (TaskCommandOutcome::Paused { .. }
                            | TaskCommandOutcome::Cleared { .. }
                            | TaskCommandOutcome::Unchanged { .. }) => {
                                TaskCommitResult::Complete(outcome)
                            }
                            TaskCommandOutcome::PlanEdited { .. }
                            | TaskCommandOutcome::PlanChangesRequested { .. }
                            | TaskCommandOutcome::Resumed { .. }
                            | TaskCommandOutcome::PlanCancelled { .. }
                            | TaskCommandOutcome::WorkflowAwaitingInput { .. }
                            | TaskCommandOutcome::ContinuationReserved { .. }
                            | TaskCommandOutcome::Continued { .. }
                            | TaskCommandOutcome::ExecutionUpdated { .. }
                            | TaskCommandOutcome::AwaitingInput { .. }
                            | TaskCommandOutcome::Started { .. }
                            | TaskCommandOutcome::Scheduled { .. }
                            | TaskCommandOutcome::Attached { .. } => unreachable!(
                                "local task controls cannot create an installation outcome"
                            ),
                        }),
                    TaskCommit::AttachmentCurrent { permit, source } => services
                        .tasks
                        .confirm_owner_attachment(
                            &mut store,
                            &self.command.record.request.id,
                            &permit,
                            &source,
                            now_ms,
                        )
                        .map(TaskCommitResult::Complete),
                    TaskCommit::Creation(prepared) => {
                        let PreparedCreation { prior, prepared } = *prepared;
                        services
                            .tasks
                            .apply_owner_creation(
                                &mut store,
                                crate::session::tasks::OwnerTaskCommit {
                                    id: &self.command.record.request.id,
                                    permit: prior.as_ref(),
                                    now_ms,
                                    notice_owner: self.outcome_owner.as_ref(),
                                },
                                prepared,
                            )
                            .map(TaskCommitResult::ScheduleInput)
                    }
                }
                .map_err(|error| {
                    if matches!(error, TaskCommandFailure::StateUnavailable) {
                        OperationFailure::Domain(error.into())
                    } else {
                        rejected(error)
                    }
                });
                // The close below records its question and exchange changes through their own
                // writer leases, which this thread cannot take while it holds the task commit's.
                drop(store);
                // A question collection retired is lost to the task only if the task survived the
                // commit, refused or not; a control that cleared or replaced it ended it instead.
                let mut notice_owners = broker
                    .report_lost_questions(&std::mem::take(&mut self.lost_questions))
                    .map_err(OperationFailure::Domain)?;
                if committed.is_ok() {
                    notice_owners.extend(
                        [acceptance_owner.as_ref(), self.outcome_owner.as_ref()]
                            .into_iter()
                            .flatten()
                            .filter_map(|owner| owner.exchange_id())
                            .map(str::to_owned),
                    );
                }
                services.publish_settled_task_notices(notice_owners);
                let committed = committed?;
                // Collection parked any running exchange for a later admission to close. A finite
                // control that removed the task schedules none, so close it while control is held.
                let mut closed = match &committed {
                    TaskCommitResult::Complete(_)
                    | TaskCommitResult::ScheduleInput(TaskCommandCheckpoint::Control { .. }) => {
                        broker
                            .owner_close_orphaned_parked_exchange()
                            .map_err(OperationFailure::Domain)?
                    }
                    TaskCommitResult::ScheduleInput(
                        TaskCommandCheckpoint::InputPending { .. }
                        | TaskCommandCheckpoint::WorkflowInputPending { .. },
                    ) => Vec::new(),
                };
                // Acceptance that stops for review questions raises them by event, so an editor
                // that has not read a snapshot since learns of the wait.
                let awaiting = match &committed {
                    TaskCommitResult::Complete(outcome) => Some(outcome),
                    TaskCommitResult::ScheduleInput(TaskCommandCheckpoint::Control { outcome }) => {
                        Some(outcome.as_ref())
                    }
                    TaskCommitResult::ScheduleInput(_) => None,
                };
                if let Some(TaskCommandOutcome::AwaitingInput { source, .. }) = awaiting {
                    closed.extend(
                        broker
                            .owner_plan_review_question_event(source.id().as_str())
                            .map_err(OperationFailure::Domain)?,
                    );
                }
                self.transition.take();
                let control = self.control.take();
                services.input.changed.notify_one();
                // Parked collection defers the final checkpoint to the next admission. A finite
                // control that removed the task schedules none, so the collected exchange would
                // stay finalizing (and its transcript "Saving exchange") until unrelated work.
                // Settle it through ordinary cancellation settlement before reporting completion.
                let settle = |task: &mut Self, outcome: TaskCommandOutcome, events| {
                    if !broker
                        .owner_has_orphaned_finalization()
                        .map_err(OperationFailure::Domain)?
                    {
                        return Ok(TaskCommandProgress::Finished {
                            outcome: Ok(outcome),
                            events,
                        });
                    }
                    task.transition = Some(ExchangeStop::start(
                        task.command.record.request.id.clone(),
                        StopIntent::Cancel(super::command::CancelledInputPolicy::Retain),
                        services,
                        None,
                        None,
                    ));
                    task.stage = TaskStage::SettlingFinalization {
                        outcome: Box::new(outcome),
                    };
                    Ok(TaskCommandProgress::Waiting {
                        events,
                        input: None,
                    })
                };
                match committed {
                    TaskCommitResult::Complete(outcome) => settle(self, outcome, closed),
                    TaskCommitResult::ScheduleInput(committed) => {
                        self.checkpoint = Some(committed.clone());
                        match committed {
                            TaskCommandCheckpoint::Control { outcome } => {
                                settle(self, *outcome, closed)
                            }
                            // The turn this task was created beside is still running. The entry
                            // stays pending, and the owner admits it as the next turn once that
                            // turn's exchange closes, under the task's own turn envelope. A
                            // notice tells the running turn of the change when it can act on it.
                            TaskCommandCheckpoint::InputPending { task, input }
                                if self.concurrent.is_some()
                                    && matches!(foreground, TurnStatus::Running(_)) =>
                            {
                                let replaced = self.concurrent.flatten();
                                let notice = services
                                    .tasks
                                    .current()
                                    .map_err(OperationFailure::Domain)?
                                    .filter(|current| task.validate(Some(current)).is_ok())
                                    .and_then(|current| task_change_notice(&current, replaced));
                                self.stage =
                                    TaskStage::Ready(Box::new(Ok(TaskCommandOutcome::Scheduled {
                                        task,
                                        input,
                                    })));
                                Ok(match (notice, control) {
                                    (Some(message), Some(control)) => {
                                        TaskCommandProgress::SteerInput(Box::new(TaskSteerStart {
                                            message,
                                            control,
                                        }))
                                    }
                                    _ => TaskCommandProgress::Waiting {
                                        events: closed,
                                        input: None,
                                    },
                                })
                            }
                            TaskCommandCheckpoint::InputPending { .. }
                            | TaskCommandCheckpoint::WorkflowInputPending { .. } => {
                                drop(control);
                                let services = services.clone();
                                self.stage =
                                    TaskStage::AcquiringDelivery(tokio::spawn(async move {
                                        tokio::time::timeout(
                                            std::time::Duration::from_secs(60),
                                            async {
                                                let control = services
                                                    .control
                                                    .clone()
                                                    .acquire_owned()
                                                    .await
                                                    .map_err(|_| {
                                                        CommandFailure::OwnershipUnavailable
                                                    })?;
                                                let execution =
                                                    services.execution.acquire().await.map_err(
                                                        |_| CommandFailure::OwnershipUnavailable,
                                                    )?;
                                                Ok(TaskDeliveryCapabilities { execution, control })
                                            },
                                        )
                                        .await
                                        .unwrap_or(Err(CommandFailure::OwnershipUnavailable))
                                    }));
                                Ok(TaskCommandProgress::waiting())
                            }
                        }
                    }
                }
            }
            TaskCommandEvent::Delivery(result) => {
                if !can_deliver {
                    drop(result);
                    return Ok(self.failed(TaskSynchronizationFailure::InputPreparationUnavailable));
                }
                let capabilities = match result {
                    Ok(capabilities) => capabilities,
                    Err(_) => {
                        return Ok(
                            self.failed(TaskSynchronizationFailure::InputPreparationUnavailable)
                        );
                    }
                };
                self.prepare_input(services, capabilities)
            }
            TaskCommandEvent::DispatchDeadline => {
                if matches!(self.stage, TaskStage::Ready(_)) {
                    return Ok(TaskCommandProgress::waiting());
                }
                Err(match self.refusal.take() {
                    Some(cause) => OperationFailure::DispatchRefused(cause),
                    None => OperationFailure::DispatchLost,
                })
            }
            TaskCommandEvent::Ready => {
                let TaskStage::Ready(outcome) =
                    std::mem::replace(&mut self.stage, TaskStage::Consumed)
                else {
                    unreachable!("task completion retains its finite outcome")
                };
                Ok(TaskCommandProgress::Finished {
                    outcome: *outcome,
                    events: Vec::new(),
                })
            }
        }
    }

    /// Retain collection and local acquisition resources after observation or storage failure.
    pub(super) fn into_retained(self) -> (QueuedCommand, RetainedTransition) {
        let mut retained = self
            .transition
            .map(ExchangeStop::into_retained)
            .unwrap_or_else(|| RetainedTransition::configuration(self.control));
        match self.stage {
            TaskStage::PreparingCreation { task, .. } => {
                retained.retain_job(tokio::spawn(async move {
                    task.await
                        .map(drop)
                        .map_err(|_| crate::session::provider::ProviderError::MutationUnconfirmed)
                }));
            }
            TaskStage::PreparingExecution { task, .. } => {
                retained.retain_job(tokio::spawn(async move {
                    task.await
                        .map(drop)
                        .map_err(|_| crate::session::provider::ProviderError::MutationUnconfirmed)
                }));
            }
            TaskStage::PreparingOperation { task, .. } => {
                retained.retain_job(tokio::spawn(async move {
                    task.await
                        .map(drop)
                        .map_err(|_| crate::session::provider::ProviderError::MutationUnconfirmed)
                }));
            }
            TaskStage::Acquiring(task) => {
                retained.retain_job(tokio::spawn(async move {
                    task.await
                        .map(drop)
                        .map_err(|_| crate::session::provider::ProviderError::MutationUnconfirmed)
                }));
            }
            TaskStage::AcquiringDelivery(task) => {
                retained.retain_job(tokio::spawn(async move {
                    task.await
                        .map(drop)
                        .map_err(|_| crate::session::provider::ProviderError::MutationUnconfirmed)
                }));
            }
            TaskStage::Preflight
            | TaskStage::Collecting(_)
            | TaskStage::SettlingFinalization { .. }
            | TaskStage::Commit(_)
            | TaskStage::AwaitingInput(_)
            | TaskStage::AwaitingDispatch { .. }
            | TaskStage::Ready(_)
            | TaskStage::Consumed => {}
        }
        (self.command, retained)
    }

    /// Validate captured task authority before installing local commit or collection stages.
    fn prepare(
        &mut self,
        broker: &mut crate::session::state::HarnessBroker,
        services: &ExecutionServices,
        foreground: TurnStatus,
    ) -> Result<TaskCommandProgress, OperationFailure> {
        let current = services.tasks.current().map_err(OperationFailure::Domain)?;
        if let Command::ContinueWorkflow(request) = &self.command.record.request.command {
            let request = request.clone();
            validate_question_continuation(&request, current.as_ref(), services)?;
            if request.execution().is_none() {
                let services = services.clone();
                self.stage = TaskStage::PreparingOperation {
                    task: tokio::task::spawn_blocking(move || {
                        prepare_workflow_continuation(request, current.as_ref(), &services)
                    }),
                    deadline: tokio::time::Instant::now() + std::time::Duration::from_secs(60),
                };
                return Ok(TaskCommandProgress::waiting());
            }
        }
        if let Command::Task(TaskCommand::ExecutePlan(selection)) =
            &self.command.record.request.command
        {
            let store = crate::history::HistoryReader::current(&services.root)
                .map_err(|error| OperationFailure::Domain(error.into()))?;
            if let Some(original) = store
                .committed_plan_acceptance(services.observer.session_id(), selection)
                .map_err(OperationFailure::Domain)?
            {
                let journal = super::journal::CommandJournal::open_metadata(
                    &services.root,
                    services.observer.session_id(),
                )
                .map_err(|error| OperationFailure::Domain(error.into()))?;
                let record = journal
                    .lookup(&original)
                    .map_err(|error| OperationFailure::Domain(error.into()))?;
                let outcome = match record.as_ref().and_then(|record| record.completion()) {
                    Some(Ok(result)) => match result.outcome {
                        super::command::CommandOutcome::Task(outcome) => Ok(outcome),
                        _ => return Err(rejected(TaskCommandFailure::Changed)),
                    },
                    Some(Err(error)) => Err(error),
                    None if record.is_some() && original != self.command.record.request.id => {
                        return Err(OperationFailure::StorageUncommitted);
                    }
                    None => {
                        let receipt = store
                            .terminal_disposition(
                                services.observer.session_id(),
                                &format!("plan_acceptance:{}", original.as_str()),
                            )
                            .map_err(OperationFailure::Domain)?;
                        let Some(crate::history::TerminalDisposition::Committed {
                            result:
                                crate::history::TerminalResult::ApprovedExecution {
                                    execution_task_id,
                                    revision,
                                    ..
                                },
                        }) = receipt
                        else {
                            return Err(rejected(TaskCommandFailure::Changed));
                        };
                        let task = current.as_ref().filter(|task| matches!(
                            &task.workflow,
                            crate::session::tasks::WorkflowSnapshot::Implement { execution }
                                if execution.record.plan_id == selection.source().id().as_str()
                                    && execution_task_id == task.id
                                    && revision == Some(execution.record.revision)
                        )).ok_or_else(|| rejected(TaskCommandFailure::Changed))?;
                        Ok(TaskCommandOutcome::ExecutionUpdated {
                            task: super::command::TaskSelection::capture(task),
                            source: selection.source().clone(),
                        })
                    }
                };
                self.stage = TaskStage::Consumed;
                return Ok(TaskCommandProgress::Finished {
                    outcome,
                    events: Vec::new(),
                });
            }
        }
        if let Command::Task(intent) = &self.command.record.request.command {
            intent.validate_target(current.as_ref()).map_err(rejected)?;
        }
        let source = match &self.command.record.request.command {
            Command::Task(intent) => intent.plan_source(),
            Command::ContinueWorkflow(request) => request
                .execution()
                .map(|selection| PlanSourceGuard::Working(selection.source().clone())),
            _ => None,
        };
        if let Some(source) = source {
            let store = crate::history::HistoryReader::current(&services.root)
                .map_err(|_| rejected(TaskCommandFailure::StateUnavailable))?;
            if let Some(plan) = store
                .load_plan(source.id().as_str())
                .map_err(OperationFailure::Domain)?
            {
                services
                    .observer
                    .reconcile_plan_artifacts(&plan)
                    .map_err(OperationFailure::Domain)?;
            }
            source
                .validate_storage(&store, services.observer.session_id())
                .map_err(rejected)?;
        }
        let execution = match &self.command.record.request.command {
            Command::Task(TaskCommand::ExecutePlan(selection)) => Some(selection.clone()),
            Command::ContinueWorkflow(request) => request.execution().cloned(),
            _ => None,
        };
        if let Some(selection) = execution {
            selection
                .validate_target(current.as_ref())
                .map_err(rejected)?;
            let now_ms = owner_now_ms()?;
            let preparation = match services.observer.prepare_plan_execution(&selection, now_ms) {
                Ok(preparation) => preparation,
                Err(failure) => {
                    self.withdraw_refused_acceptance(&failure, services)?;
                    return Err(rejected(failure));
                }
            };
            match preparation {
                crate::session::state::PlanExecutionPreparation::AwaitingInput {
                    change,
                    question_set,
                } => {
                    self.outcome_owner = broker
                        .owner_task_outcome_notice()
                        .map_err(OperationFailure::Domain)?;
                    self.stage =
                        TaskStage::Commit(TaskCommit::Execution(Box::new(PreparedExecution {
                            selection,
                            prior: current.as_ref().map(|task| task.permit()),
                            change: *change,
                            question_set: Some(question_set),
                        })));
                    return Ok(TaskCommandProgress::waiting());
                }
                crate::session::state::PlanExecutionPreparation::Ready(validated) => {
                    let prior = current.as_ref().map(|task| task.permit());
                    if matches!(foreground, TurnStatus::Idle) {
                        self.record_acceptance(&selection, &validated, None, services)
                            .map_err(OperationFailure::Domain)?;
                        self.prepare_execution(selection, *validated, prior, services)?;
                        return Ok(TaskCommandProgress::waiting());
                    }
                    let owner = broker
                        .owner_task_outcome_notice()
                        .map_err(OperationFailure::Domain)?
                        .ok_or_else(|| rejected(TaskCommandFailure::Changed))?;
                    let exchange_id = owner
                        .exchange_id()
                        .ok_or_else(|| rejected(TaskCommandFailure::Changed))?
                        .to_owned();
                    broker
                        .review_approval_record(
                            exchange_id,
                            &self.command.record.request.id,
                            &selection,
                            &validated,
                            || {
                                self.record_acceptance(
                                    &selection,
                                    &validated,
                                    Some(owner),
                                    services,
                                )
                                .map(|_| ())
                            },
                        )
                        .map_err(OperationFailure::Domain)?;
                    self.stage = TaskStage::Consumed;
                    return Ok(TaskCommandProgress::Finished {
                        outcome: Ok(TaskCommandOutcome::ExecutionUpdated {
                            task: super::command::TaskSelection::capture(
                                current
                                    .as_ref()
                                    .ok_or_else(|| rejected(TaskCommandFailure::MissingTask))?,
                            ),
                            source: selection.source().clone(),
                        }),
                        events: Vec::new(),
                    });
                }
            }
        }
        if matches!(
            self.intent(),
            TaskCommand::Resume(_)
                | TaskCommand::RequestPlanChanges(_)
                | TaskCommand::CancelPlan(_)
                | TaskCommand::EditPlan(_)
        ) {
            let intent = self.intent().clone();
            let prior = current.as_ref().map(|task| task.permit());
            if let TaskCommand::RequestPlanChanges(request) = &intent {
                request
                    .selection()
                    .validate_target(current.as_ref())
                    .map_err(rejected)?;
            }
            if let TaskCommand::CancelPlan(request) = &intent {
                request
                    .selection()
                    .validate_target(current.as_ref())
                    .map_err(rejected)?;
            }
            let should_collect = match &intent {
                TaskCommand::Resume(_) => true,
                TaskCommand::RequestPlanChanges(request) => {
                    task_owns_plan(current.as_ref(), request.selection().source())
                }
                TaskCommand::CancelPlan(request) => {
                    task_owns_plan(current.as_ref(), request.selection().source())
                }
                TaskCommand::EditPlan(_) => false,
                _ => unreachable!("mutation routing selected a supported operation"),
            };
            if should_collect {
                return self.begin_collection(
                    TaskCollection::Mutation {
                        intent: Box::new(intent),
                        prior,
                    },
                    broker,
                    services,
                );
            }
            self.prepare_mutation(intent, prior, services)?;
            return Ok(TaskCommandProgress::waiting());
        }
        if let TaskCommand::AttachPlan(source) = self.intent() {
            source.validate_attachment().map_err(rejected)?;
            if let Some(task) = current.as_ref()
                && matches!(&task.workflow, crate::session::tasks::WorkflowSnapshot::Plan { plan }
                    if plan.artifact.id == source.id().as_str())
            {
                self.stage = TaskStage::Commit(TaskCommit::AttachmentCurrent {
                    permit: task.permit(),
                    source: source.clone(),
                });
                return Ok(TaskCommandProgress::waiting());
            }
        }
        let creation = match self.intent() {
            TaskCommand::StartGoal(goal) => Some(TaskCreation::Goal(goal.clone())),
            TaskCommand::StartPlan(plan) => Some(TaskCreation::Plan(plan.clone())),
            TaskCommand::AttachPlan(source) => Some(TaskCreation::Attach(source.clone())),
            TaskCommand::ForkPlan(source) => Some(TaskCreation::Fork(source.clone())),
            TaskCommand::Replan(selection) => Some(TaskCreation::Replan(selection.clone())),
            TaskCommand::Resume(_)
            | TaskCommand::RequestPlanChanges(_)
            | TaskCommand::CancelPlan(_)
            | TaskCommand::EditPlan(_)
            | TaskCommand::ExecutePlan(_)
            | TaskCommand::Pause(_)
            | TaskCommand::Clear(_)
            | TaskCommand::SetAutoAccept(_) => None,
        };
        if let Some(request) = creation {
            // A running turn keeps running: the task commits now and its entry runs as the next
            // turn, so the change neither cancels the turn nor parks its exchange.
            if matches!(foreground, TurnStatus::Running(_)) {
                self.concurrent = Some(current.as_ref().map(|task| task.kind()));
                self.outcome_owner = broker
                    .owner_task_outcome_notice()
                    .map_err(OperationFailure::Domain)?;
                self.prepare_creation(
                    request,
                    current.as_ref().map(|task| task.permit()),
                    services,
                )?;
                return Ok(TaskCommandProgress::waiting());
            }
            return self.begin_collection(
                TaskCollection::Creation {
                    request: Box::new(request),
                    prior: current.as_ref().map(|task| task.permit()),
                },
                broker,
                services,
            );
        }
        let current = current
            .as_ref()
            .ok_or_else(|| rejected(TaskCommandFailure::MissingTask))?;
        let permit = current.permit();
        match self.intent() {
            TaskCommand::SetAutoAccept(_) => {
                if !matches!(
                    current.kind(),
                    crate::session::tasks::TaskKind::Plan
                        | crate::session::tasks::TaskKind::Implement
                ) {
                    return Err(rejected(TaskCommandFailure::InvalidPolicyTask));
                }
                self.stage = TaskStage::Commit(TaskCommit::Control(permit));
                Ok(TaskCommandProgress::waiting())
            }
            TaskCommand::Pause(_) => unreachable!("Pause commits through Stop"),
            TaskCommand::Clear(_) => {
                self.begin_collection(TaskCollection::Control(permit), broker, services)
            }
            TaskCommand::Resume(_)
            | TaskCommand::RequestPlanChanges(_)
            | TaskCommand::CancelPlan(_)
            | TaskCommand::EditPlan(_)
            | TaskCommand::ExecutePlan(_)
            | TaskCommand::StartGoal(_)
            | TaskCommand::StartPlan(_)
            | TaskCommand::AttachPlan(_)
            | TaskCommand::ForkPlan(_)
            | TaskCommand::Replan(_) => {
                unreachable!("creation has already installed its preparation job")
            }
        }
    }

    /// Prepare a captured task mutation after its collection boundary without giving the worker commit authority.
    fn prepare_mutation(
        &mut self,
        intent: TaskCommand,
        prior: Option<crate::session::tasks::TaskPermit>,
        services: &ExecutionServices,
    ) -> Result<(), OperationFailure> {
        let current = services.tasks.current().map_err(OperationFailure::Domain)?;
        match &prior {
            Some(prior) => prior
                .validate_observation(current.as_ref())
                .map_err(|_| rejected(TaskCommandFailure::Changed))?,
            None if current.is_none() => {}
            None => return Err(rejected(TaskCommandFailure::Changed)),
        }
        let services = services.clone();
        let now_ms = owner_now_ms()?;
        if let TaskCommand::EditPlan(request) = &intent {
            let request = request.clone();
            let operation_id = self.command.record.request.id.as_str().to_owned();
            self.stage = TaskStage::PreparingOperation {
                task: tokio::spawn(async move {
                    let change = services
                        .observer
                        .prepare_owner_plan_edit(&request, &operation_id, current.as_ref(), now_ms)
                        .await
                        .map_err(rejected)?;
                    Ok(TaskCommit::Mutation {
                        intent: Box::new(intent),
                        prior,
                        change: Box::new(change),
                    })
                }),
                deadline: tokio::time::Instant::now() + std::time::Duration::from_secs(60),
            };
            return Ok(());
        }
        self.stage = TaskStage::PreparingOperation {
            task: tokio::task::spawn_blocking(move || {
                if let Some(source) = intent.plan_source() {
                    let store = crate::history::HistoryReader::current(&services.root)
                        .map_err(|error| OperationFailure::Domain(error.into()))?;
                    source
                        .validate_storage(&store, services.observer.session_id())
                        .map_err(rejected)?;
                }
                let action = match &intent {
                    TaskCommand::Resume(request) => {
                        crate::session::tasks::command::SessionAction::Resume {
                            request: request.request(),
                        }
                    }
                    TaskCommand::RequestPlanChanges(request) => {
                        crate::session::tasks::command::SessionAction::RequestChanges {
                            review: request.selection().normalized_request(),
                        }
                    }
                    TaskCommand::CancelPlan(request) => {
                        crate::session::tasks::command::SessionAction::CancelPlan {
                            review: request.selection().normalized_request(),
                        }
                    }
                    TaskCommand::EditPlan(_) => unreachable!(
                        "asynchronous edit preparation was selected before the blocking worker"
                    ),
                    _ => unreachable!("only prepared task mutations enter this worker"),
                };
                let change = services
                    .observer
                    .prepare_task_change(&action, current.as_ref(), services.goal_max_turns, now_ms)
                    .map_err(|error| rejected(TaskCommandFailure::preparation(&error)))?;
                Ok(TaskCommit::Mutation {
                    intent: Box::new(intent),
                    prior,
                    change: Box::new(change),
                })
            }),
            deadline: tokio::time::Instant::now() + std::time::Duration::from_secs(60),
        };
        Ok(())
    }

    /// Prepare only the validated execution after its displaced resources have been collected.
    fn prepare_execution(
        &mut self,
        selection: super::command::PlanExecutionSelection,
        validated: crate::session::state::ValidatedPlanExecution,
        prior: Option<crate::session::tasks::TaskPermit>,
        services: &ExecutionServices,
    ) -> Result<(), OperationFailure> {
        let current = services.tasks.current().map_err(OperationFailure::Domain)?;
        match &prior {
            Some(prior) => prior
                .validate_observation(current.as_ref())
                .map_err(|_| rejected(TaskCommandFailure::Changed))?,
            None if current.is_none() => {}
            None => return Err(rejected(TaskCommandFailure::Changed)),
        }
        let observer = services.observer.clone();
        let root = services.root.clone();
        let budget = services.goal_max_turns;
        let now_ms = owner_now_ms()?;
        let acceptance_id = format!(
            "plan_acceptance:{}",
            self.command.record.request.id.as_str()
        );
        self.stage = TaskStage::PreparingExecution {
            task: tokio::task::spawn_blocking(move || {
                let store = crate::history::HistoryReader::current(&root)
                    .map_err(|_| TaskCommandFailure::StateUnavailable)?;
                PlanSourceGuard::Working(selection.source().clone())
                    .validate_storage(&store, observer.session_id())?;
                let (task, mut effects) = observer
                    .prepare_execution(validated.request(), budget, now_ms)
                    .map_err(|error| TaskCommandFailure::preparation(&error))?;
                effects.terminal_commit = Some(crate::history::TerminalCommit {
                    id: acceptance_id,
                    result: crate::history::TerminalResult::PlanAcceptance(
                        crate::history::PlanAcceptance { approved: true },
                    ),
                });
                let change = crate::session::tasks::PreparedTaskChange {
                    change: crate::session::tasks::TaskChange::prepared(current.as_ref(), task),
                    effects,
                };
                Ok(Box::new(PreparedExecution {
                    selection,
                    prior,
                    change,
                    question_set: None,
                }))
            }),
            deadline: tokio::time::Instant::now() + std::time::Duration::from_secs(60),
        };
        Ok(())
    }

    /// Capture plan source only after replaced tools and native work have settled.
    fn prepare_creation(
        &mut self,
        request: TaskCreation,
        prior: Option<crate::session::tasks::TaskPermit>,
        services: &ExecutionServices,
    ) -> Result<(), OperationFailure> {
        let current = services.tasks.current().map_err(OperationFailure::Domain)?;
        match &prior {
            Some(prior) => prior
                .validate_observation(current.as_ref())
                .map_err(|_| rejected(TaskCommandFailure::Changed))?,
            None if current.is_none() => {}
            None => return Err(rejected(TaskCommandFailure::Changed)),
        }
        let elapsed = std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .map_err(|error| OperationFailure::Domain(error.into()))?;
        let now_ms = i64::try_from(elapsed.as_millis())
            .map_err(|error| OperationFailure::Domain(error.into()))?;
        let observer = services.observer.clone();
        let root = services.root.clone();
        let budget = services.goal_max_turns;
        self.stage = TaskStage::PreparingCreation {
            task: tokio::task::spawn_blocking(move || {
                let (action, source) = match request {
                    TaskCreation::Goal(goal) => (
                        crate::session::tasks::command::SessionAction::NewGoal {
                            text: goal.objective().into(),
                        },
                        None,
                    ),
                    TaskCreation::Plan(plan) => (
                        crate::session::tasks::command::SessionAction::NewPlan {
                            text: plan.objective().into(),
                        },
                        None,
                    ),
                    TaskCreation::Fork(source) => (
                        crate::session::tasks::command::SessionAction::Fork {
                            plan_id: source.id().as_str().into(),
                        },
                        Some(PlanSourceGuard::Working(source)),
                    ),
                    TaskCreation::Attach(source) => (
                        crate::session::tasks::command::SessionAction::Attach {
                            plan_id: source.id().as_str().into(),
                        },
                        Some(PlanSourceGuard::Working(source)),
                    ),
                    TaskCreation::Replan(selection) => (
                        crate::session::tasks::command::SessionAction::Replan {
                            plan_id: selection.source().id().as_str().into(),
                            revision: selection.revision(),
                        },
                        Some(PlanSourceGuard::Historical(selection)),
                    ),
                };
                if let Some(source) = &source {
                    let store = crate::history::HistoryReader::current(&root)
                        .map_err(|_| TaskCommandFailure::StateUnavailable)?;
                    source.validate_storage(&store, observer.session_id())?;
                }
                observer
                    .prepare_task_change(&action, current.as_ref(), budget, now_ms)
                    .map_err(|error| TaskCommandFailure::preparation(&error))
                    .and_then(|prepared| {
                        let crate::session::tasks::PreparedTaskChange {
                            change,
                            mut effects,
                        } = prepared;
                        if let Some(source) = source {
                            effects.source_plan.push(source);
                        }
                        let task = match change {
                            crate::session::tasks::TaskChange::Install(task) => *task,
                            crate::session::tasks::TaskChange::Update(_)
                            | crate::session::tasks::TaskChange::SetPlanAcceptance(_)
                            | crate::session::tasks::TaskChange::Preserve
                            | crate::session::tasks::TaskChange::Pause
                            | crate::session::tasks::TaskChange::Resume
                            | crate::session::tasks::TaskChange::ResumeWithEntry(_)
                            | crate::session::tasks::TaskChange::Clear => {
                                return Err(TaskCommandFailure::PreparationUnavailable);
                            }
                        };
                        let prepared = crate::session::tasks::TaskInstallation::new(task, effects)?;
                        Ok(Box::new(PreparedCreation { prior, prepared }))
                    })
            }),
            deadline: tokio::time::Instant::now() + std::time::Duration::from_secs(60),
        };
        Ok(())
    }

    /// Park affected work under inherited control before committing a prepared task mutation.
    fn begin_collection(
        &mut self,
        mutation: TaskCollection,
        broker: &mut crate::session::state::HarnessBroker,
        services: &ExecutionServices,
    ) -> Result<TaskCommandProgress, OperationFailure> {
        self.outcome_owner = broker
            .owner_task_outcome_notice()
            .map_err(OperationFailure::Domain)?;
        // Revoke delivery before collection releases waiting model tools.
        let lost = broker
            .revoke_question_delivery()
            .map_err(OperationFailure::Domain)?;
        self.lost_questions.extend(lost);
        self.transition = Some(ExchangeStop::start(
            self.command.record.request.id.clone(),
            StopIntent::Reconfigure {
                checks: CheckCollectionPolicy::Collect,
            },
            services,
            None,
            self.control.take(),
        ));
        self.stage = TaskStage::Collecting(mutation);
        Ok(TaskCommandProgress::waiting())
    }

    /// Claim the committed task's original input and transfer capabilities into shared delivery.
    fn prepare_input(
        &mut self,
        services: &ExecutionServices,
        capabilities: TaskDeliveryCapabilities,
    ) -> Result<TaskCommandProgress, OperationFailure> {
        // Revalidate task authority before enabling delivery or producing any task input.
        let checkpoint = self
            .checkpoint
            .as_ref()
            .expect("input preparation follows its committed reservation");
        let (expected_task, expected_input, workflow) = match checkpoint {
            TaskCommandCheckpoint::InputPending { task, input } => (
                Some(task.clone()),
                InputId::new(input.as_str()).expect("task input identity is validated"),
                false,
            ),
            TaskCommandCheckpoint::WorkflowInputPending { task, input } => {
                (task.clone(), input.clone(), true)
            }
            TaskCommandCheckpoint::Control { .. } => {
                unreachable!("finite control never prepares input")
            }
        };
        let prepared = (|| -> Result<_, TaskSynchronizationFailure> {
            let current = services
                .tasks
                .current()
                .map_err(|_| TaskSynchronizationFailure::StateUnavailable)?;
            if let Some(expected_task) = &expected_task {
                expected_task
                    .validate(current.as_ref())
                    .map_err(|_| TaskSynchronizationFailure::TargetChanged)?;
            } else if current.is_some() {
                return Err(TaskSynchronizationFailure::TargetChanged);
            }
            if !workflow
                && !current.as_ref().is_some_and(|task| {
                    task.entry.as_ref().is_some_and(|entry| {
                        entry.id.as_str() == expected_input.as_str()
                            && entry.delivery == crate::session::tasks::TaskInputDelivery::Pending
                    }) || task
                        .turn
                        .as_ref()
                        .and_then(|turn| turn.continuation.as_ref())
                        .is_some_and(|input| {
                            input.id.as_str() == expected_input.as_str()
                                && input.delivery
                                    == crate::session::tasks::TaskInputDelivery::Pending
                        })
                })
            {
                return Err(TaskSynchronizationFailure::TargetChanged);
            }
            if workflow && expected_task.is_none() {
                return super::question_input::pending_explicit_continuation(services)
                    .map_err(|_| TaskSynchronizationFailure::StateUnavailable)?
                    .filter(|message| message.id == expected_input.as_str())
                    .ok_or(TaskSynchronizationFailure::InputPreparationUnavailable);
            }
            let snapshot = services
                .input
                .snapshot()
                .map_err(|_| TaskSynchronizationFailure::StateUnavailable)?;
            super::task_input::pending(services, current.as_ref(), &snapshot)
                .map_err(|_| TaskSynchronizationFailure::StateUnavailable)?
                .filter(|message| message.id == expected_input.as_str())
                .ok_or(TaskSynchronizationFailure::InputPreparationUnavailable)
        })();
        let message = match prepared {
            Ok(prepared) => prepared,
            Err(failure) => return Ok(self.failed(failure)),
        };
        self.stage = TaskStage::AwaitingInput(InputRevision {
            id: InputId::new(message.id.clone())
                .expect("committed task input has a validated identity"),
            revision: message.revision,
        });
        Ok(TaskCommandProgress::DeliverInput(Box::new(
            TaskInputStart {
                message,
                capabilities,
            },
        )))
    }

    /// Reconcile a settled preparation against persisted authority before releasing its command.
    /// Withdraw a recorded acceptance that execution refused for a domain reason, so the review
    /// does not replay it. Storage and identity failures leave task state as it was.
    fn withdraw_refused_acceptance(
        &self,
        failure: &TaskCommandFailure,
        services: &ExecutionServices,
    ) -> Result<(), OperationFailure> {
        if !matches!(
            failure,
            TaskCommandFailure::PreparationRefused { .. }
                | TaskCommandFailure::PreparationUnavailable
        ) {
            return Ok(());
        }
        let plan_id = match &self.command.record.request.command {
            Command::Task(TaskCommand::ExecutePlan(selection)) => selection.source().id(),
            Command::ContinueWorkflow(request) => match request.execution() {
                Some(selection) => selection.source().id(),
                None => return Ok(()),
            },
            _ => return Ok(()),
        };
        let mut store = crate::history::writer::HistoryWriter::lease_for(&services.root)
            .map_err(|error| OperationFailure::Domain(error.into()))?;
        services
            .tasks
            .withdraw_refused_acceptance(&mut store, plan_id.as_str(), owner_now_ms()?)
            .map_err(OperationFailure::Domain)?;
        Ok(())
    }

    fn reconcile_source_artifacts(
        &self,
        services: &ExecutionServices,
    ) -> Result<(), OperationFailure> {
        let source = match &self.command.record.request.command {
            Command::Task(intent) => intent
                .plan_source()
                .map(|source| source.id().as_str().to_owned()),
            Command::ContinueWorkflow(request) => request
                .execution()
                .map(|selection| selection.source().id().as_str().to_owned()),
            _ => None,
        };
        if let Some(id) = source {
            let store = crate::history::HistoryReader::current(&services.root)
                .map_err(|error| OperationFailure::Domain(error.into()))?;
            if let Some(plan) = store.load_plan(&id).map_err(OperationFailure::Domain)? {
                services
                    .observer
                    .reconcile_plan_artifacts(&plan)
                    .map_err(OperationFailure::Domain)?;
            }
        }
        Ok(())
    }

    /// Preserve committed task facts independently of a failed native preparation or observation.
    fn failure(&self, failure: TaskSynchronizationFailure) -> CommandFailure {
        CommandFailure::TaskSynchronization {
            committed: self
                .checkpoint
                .clone()
                .expect("post-commit failures retain their task checkpoint"),
            failure,
        }
    }

    /// Finish a post-commit stage without claiming that initial input dispatched.
    fn failed(&self, failure: TaskSynchronizationFailure) -> TaskCommandProgress {
        TaskCommandProgress::Finished {
            outcome: Err(self.failure(failure)),
            events: Vec::new(),
        }
    }

    /// Get the task intent captured in this command's immutable journal request.
    fn intent(&self) -> &TaskCommand {
        let Command::Task(intent) = &self.command.record.request.command else {
            unreachable!("task command stages only receive Task intents")
        };
        intent
    }
}

/// Carry one task fact without granting its worker task mutation authority.
pub(super) enum TaskCommandEvent {
    /// A local policy request can validate task authority without acquiring a native lane.
    Preflight,
    /// The retained acquisition settled before any lifecycle effect began.
    Control(Result<OwnedSemaphorePermit, CommandFailure>),
    /// An owner-issued filesystem/preparation worker settled without mutating task authority.
    Prepared(Result<Box<PreparedCreation>, TaskCommandFailure>),
    /// Execution artifacts settled without granting the worker task mutation authority.
    ExecutionPrepared(Result<Box<PreparedExecution>, TaskCommandFailure>),
    /// An owned local preparation completed while the owner kept admitting facts.
    OperationPrepared(Result<TaskCommit, OperationFailure>),
    /// Preparation observation expired; its actual worker remains retained for collection.
    PreparationDeadline,
    /// Shared collection produced a fact for this active task command.
    Transition(TransitionEvent),
    /// Required collection/preflight completed; the owner may attempt its task transaction.
    Commit,
    /// Local acquisition settled; only the owner may claim and install the task input.
    Delivery(Result<TaskDeliveryCapabilities, CommandFailure>),
    /// Initial foreground handoff did not settle within its bounded observation period.
    DispatchDeadline,
    /// A correlated handoff or input failure produced a finite command outcome.
    Ready,
}

/// Distinguish task progress, an internal effect request, and finite command completion.
pub(super) enum TaskCommandProgress {
    /// Retain the command slot while publishing already-committed observations.
    Waiting {
        events: Vec<SessionEvent>,
        input: Option<crate::session::input::InputUpdate>,
    },
    /// Install this exact claimed input in the existing owner delivery pipeline before publication.
    DeliverInput(Box<TaskInputStart>),
    /// Steer this notice into the running turn, then let the command finish.
    SteerInput(Box<TaskSteerStart>),
    /// Persist the finite control result; this never represents the eventual task answer.
    Finished {
        outcome: Result<TaskCommandOutcome, CommandFailure>,
        events: Vec<SessionEvent>,
    },
}

impl TaskCommandProgress {
    /// Advance a local stage without manufacturing output or another command.
    fn waiting() -> Self {
        Self::Waiting {
            events: Vec::new(),
            input: None,
        }
    }
}

enum TaskStage {
    Preflight,
    Acquiring(JoinHandle<Result<OwnedSemaphorePermit, CommandFailure>>),
    PreparingCreation {
        task: JoinHandle<Result<Box<PreparedCreation>, TaskCommandFailure>>,
        deadline: tokio::time::Instant,
    },
    PreparingExecution {
        task: JoinHandle<Result<Box<PreparedExecution>, TaskCommandFailure>>,
        deadline: tokio::time::Instant,
    },
    PreparingOperation {
        task: JoinHandle<Result<TaskCommit, OperationFailure>>,
        deadline: tokio::time::Instant,
    },
    Collecting(TaskCollection),
    Commit(TaskCommit),
    /// Settle the exchange a finite control left finalizing, then report the committed outcome.
    SettlingFinalization {
        outcome: Box<TaskCommandOutcome>,
    },
    AcquiringDelivery(JoinHandle<Result<TaskDeliveryCapabilities, CommandFailure>>),
    AwaitingInput(InputRevision),
    AwaitingDispatch {
        input: InputRevision,
        work: uuid::Uuid,
        receipt: forge_provider_api::SubmissionId,
        deadline: tokio::time::Instant,
    },
    Ready(Box<Result<TaskCommandOutcome, CommandFailure>>),
    Consumed,
}

enum TaskCollection {
    Mutation {
        intent: Box<TaskCommand>,
        prior: Option<crate::session::tasks::TaskPermit>,
    },
    Control(crate::session::tasks::TaskPermit),
    Creation {
        request: Box<TaskCreation>,
        prior: Option<crate::session::tasks::TaskPermit>,
    },
}

pub(super) enum TaskCommit {
    Mutation {
        intent: Box<TaskCommand>,
        prior: Option<crate::session::tasks::TaskPermit>,
        change: Box<crate::session::tasks::PreparedTaskChange>,
    },
    QuestionWait {
        request: Box<super::command::WorkflowContinuationRequest>,
        prior: Option<crate::session::tasks::TaskPermit>,
        questions: super::command::PlanQuestionSetSelection,
    },
    Continuation(Box<PreparedContinuation>),
    Execution(Box<PreparedExecution>),
    Control(crate::session::tasks::TaskPermit),
    AttachmentCurrent {
        permit: crate::session::tasks::TaskPermit,
        source: PlanSelection,
    },
    Creation(Box<PreparedCreation>),
}

enum TaskCreation {
    Goal(NewGoal),
    Plan(NewPlan),
    Attach(PlanSelection),
    Fork(PlanSelection),
    Replan(PlanRevisionSelection),
}

enum TaskCommitResult {
    Complete(TaskCommandOutcome),
    ScheduleInput(TaskCommandCheckpoint),
}

/// Retain the captured workflow alongside its prepared reservation until one atomic commit.
pub(super) struct PreparedContinuation {
    request: super::command::WorkflowContinuationRequest,
    prior: Option<crate::session::tasks::TaskPermit>,
    change: crate::session::tasks::PreparedTaskChange,
    instruction: forge_provider_api::forge::TurnInput,
}

/// Retain execution authority and prepared effects until their atomic owner commit.
pub(super) struct PreparedExecution {
    selection: super::command::PlanExecutionSelection,
    prior: Option<crate::session::tasks::TaskPermit>,
    change: crate::session::tasks::PreparedTaskChange,
    question_set: Option<super::command::PlanQuestionSetSelection>,
}

/// Retain the prior task fence alongside a complete preparation result until the owner can install it.
pub(super) struct PreparedCreation {
    prior: Option<crate::session::tasks::TaskPermit>,
    prepared: crate::session::tasks::TaskInstallation,
}

/// Retain exclusive root delivery capabilities acquired in compatibility lock order.
pub(super) struct TaskDeliveryCapabilities {
    pub(super) execution: crate::session::receipts::ExecutionPermit,
    pub(super) control: OwnedSemaphorePermit,
}

/// Transfer a claimed task input into the shared root preparation and receipt pipeline.
pub(super) struct TaskInputStart {
    pub(super) message: crate::session::input::InputMessage,
    pub(super) capabilities: TaskDeliveryCapabilities,
}

/// Carry the notice that tells a running turn the user changed its task.
///
/// The notice has its own input identity, so the provider's acceptance of it never acknowledges
/// the task's entry: the entry stays pending and runs as the next turn whatever the steer's fate.
pub(super) struct TaskSteerStart {
    pub(super) message: crate::session::input::InputMessage,
    pub(super) control: OwnedSemaphorePermit,
}

/// Build the notice steered into the turn that a new task will follow.
///
/// Only a goal that replaces chat or another goal is announced this way: it runs under the same
/// prompt mode, approval mode, and tools as the turn it interrupts. A plan or an implementation
/// needs a different turn envelope, so its entry waits for the next turn without a notice the
/// running turn could not act on.
fn task_change_notice(
    task: &crate::session::tasks::Task,
    replaced: Option<crate::session::tasks::TaskKind>,
) -> Option<crate::session::input::InputMessage> {
    let crate::session::tasks::WorkflowSnapshot::Goal { goal } = &task.workflow else {
        return None;
    };
    if !matches!(replaced, None | Some(crate::session::tasks::TaskKind::Goal))
        || task
            .entry
            .as_ref()
            .is_none_or(|entry| entry.delivery != crate::session::tasks::TaskInputDelivery::Pending)
    {
        return None;
    }
    let id = crate::session::tasks::TaskInputId::fresh();
    Some(crate::session::input::InputMessage::queued(
        crate::session::input::InputDraft {
            id: id.as_str().into(),
            text: format!(
                "Harness: the user set a new goal while you were working.\n\nNew goal: {}\n\n\
             Bring your current step to a safe stopping point and end this turn. The goal \
             starts in the next turn, and work for the replaced task's completion tools no \
             longer applies.",
                goal.objective
            ),
            purpose: crate::session::input::InputPurpose::TaskNotice {
                revision: task.revision.clone(),
            },
            attachments: Vec::new(),
            config: None,
            intent: crate::session::input::InputIntent::Auto,
        },
    ))
}

/// Identify whether a saved-plan mutation also owns the current task lifecycle.
fn task_owns_plan(current: Option<&crate::session::tasks::Task>, source: &PlanSelection) -> bool {
    current.is_some_and(|task| match &task.workflow {
        crate::session::tasks::WorkflowSnapshot::Plan { plan } => {
            plan.artifact.id == source.id().as_str()
        }
        crate::session::tasks::WorkflowSnapshot::Implement { execution } => {
            execution.record.plan_id == source.id().as_str()
        }
        crate::session::tasks::WorkflowSnapshot::Goal { .. } => false,
    })
}

/// Validate the exact question revision before choosing a continuation transition.
fn validate_question_continuation(
    request: &super::command::WorkflowContinuationRequest,
    current: Option<&crate::session::tasks::Task>,
    services: &ExecutionServices,
) -> Result<(), OperationFailure> {
    use super::command::{QuestionWorkflow, WorkflowContinuationTarget};
    let WorkflowContinuationTarget::Questions(selection) = &request.target else {
        return Ok(());
    };
    let store = crate::history::HistoryReader::current(&services.root)
        .map_err(|error| OperationFailure::Domain(error.into()))?;
    match &selection.workflow {
        QuestionWorkflow::PlanReview(source) => {
            source.validate_target(current).map_err(rejected)?;
            let plan = store
                .load_plan(source.source().id().as_str())
                .map_err(OperationFailure::Domain)?
                .ok_or_else(|| rejected(TaskCommandFailure::PlanMissing))?;
            source.source().validate(&plan).map_err(rejected)?;
            selection
                .questions
                .validate(
                    &plan
                        .review
                        .as_ref()
                        .ok_or_else(|| rejected(TaskCommandFailure::Changed))?
                        .elicitation,
                )
                .map_err(rejected)
        }
        QuestionWorkflow::Plan { source, task } => {
            task.validate(current).map_err(rejected)?;
            let plan = store
                .load_plan(source.id().as_str())
                .map_err(OperationFailure::Domain)?
                .ok_or_else(|| rejected(TaskCommandFailure::PlanMissing))?;
            source.validate(&plan).map_err(rejected)?;
            selection
                .questions
                .validate(
                    plan.elicitation
                        .as_ref()
                        .ok_or_else(|| rejected(TaskCommandFailure::Changed))?,
                )
                .map_err(rejected)
        }
        QuestionWorkflow::Exchange(source) => {
            let exchange = store
                .load_exchange(source.id().as_str())
                .map_err(OperationFailure::Domain)?
                .ok_or_else(|| rejected(TaskCommandFailure::Changed))?;
            source.validate(&exchange, current).map_err(rejected)?;
            selection
                .questions
                .validate(
                    exchange
                        .elicitation()
                        .ok_or_else(|| rejected(TaskCommandFailure::Changed))?,
                )
                .map_err(rejected)
        }
    }
}

/// Prepare continuation input and question consumption without starting native work.
fn prepare_workflow_continuation(
    request: super::command::WorkflowContinuationRequest,
    current: Option<&crate::session::tasks::Task>,
    services: &ExecutionServices,
) -> Result<TaskCommit, OperationFailure> {
    use super::command::{QuestionWorkflow, WorkflowContinuationTarget};
    let store = crate::history::HistoryReader::current(&services.root)
        .map_err(|error| OperationFailure::Domain(error.into()))?;
    let now_ms = owner_now_ms()?;
    let prior = current.map(|task| task.permit());
    let mut effects = crate::history::TaskEffects::default();
    let instruction;
    let change;
    match &request.target {
        WorkflowContinuationTarget::Questions(selection) => match &selection.workflow {
            QuestionWorkflow::Plan { source, .. } => {
                let mut plan = store
                    .load_plan(source.id().as_str())
                    .map_err(OperationFailure::Domain)?
                    .ok_or_else(|| rejected(TaskCommandFailure::PlanMissing))?;
                let elicitation = plan
                    .elicitation
                    .as_ref()
                    .ok_or_else(|| rejected(TaskCommandFailure::Changed))?;
                if elicitation.has_pending_decisions() {
                    return Ok(TaskCommit::QuestionWait {
                        request: Box::new(request.clone()),
                        prior,
                        questions: selection.questions.clone(),
                    });
                }
                let elicitation = plan
                    .elicitation
                    .take()
                    .expect("validated plan retains elicitation");
                let feedback = elicitation.feedback();
                for question in &elicitation.question_set.questions {
                    let response = elicitation
                        .answer
                        .iter()
                        .find(|answer| answer.question_id == question.id)
                        .map(|answer| answer.response.clone());
                    plan.question_ledger.resolve(question, response, now_ms);
                }
                crate::session::planning::state_machine::PlanStateMachine::apply(
                    &mut plan,
                    crate::session::planning::state_machine::PlanEvent::FeedbackConsumed,
                    now_ms,
                )
                .map_err(OperationFailure::Domain)?;
                plan.generation.reset_no_progress();
                instruction = match crate::session::planning::resolved_questions(&elicitation) {
                    Some(answers) => crate::session::planning::PlanPrompt::feedback(answers),
                    None => crate::session::planning::PlanPrompt::withdrawn(
                        "no questions were recorded",
                    ),
                };
                effects.plan.push(plan.clone());
                effects
                    .lifecycle
                    .push(crate::session::planning::PlanLifecycleRecord {
                        id: uuid::Uuid::new_v4().to_string(),
                        session_id: services.observer.session_id().into(),
                        plan_id: plan.id.clone(),
                        title: plan.title.clone(),
                        anchor: store
                            .latest_exchange(services.observer.session_id())
                            .map_err(OperationFailure::Domain)?
                            .as_ref()
                            .map(crate::session::planning::ExchangeAnchor::capture),
                        kind: crate::session::planning::PlanLifecycleKind::QuestionAnswered,
                        model_revision: plan.model_revision,
                        user_revision: plan.user_revision,
                        overall_comment: None,
                        annotation: Vec::new(),
                        question: Some(elicitation.question_set.clone()),
                        answer: Some(feedback.clone()),
                        created_at_ms: now_ms,
                    });
                effects
                    .source_plan
                    .push(PlanSourceGuard::Working(source.clone()));
                let mut task = current
                    .ok_or_else(|| rejected(TaskCommandFailure::MissingTask))?
                    .draft();
                let crate::session::tasks::WorkflowSnapshot::Plan { plan: active } =
                    &mut task.workflow
                else {
                    return Err(rejected(TaskCommandFailure::Changed));
                };
                active.artifact = plan;
                let completed = store
                    .latest_exchange(services.observer.session_id())
                    .map_err(OperationFailure::Domain)?
                    .ok_or_else(|| rejected(TaskCommandFailure::Changed))?;
                task.turn = Some(crate::session::tasks::TaskTurn {
                    id: crate::session::tasks::TaskTurnId {
                        exchange_ordinal: completed.ordinal,
                        turn_ordinal: completed.turn.len(),
                    },
                    continuation: Some(crate::session::tasks::TaskContinuation {
                        display: None,
                        id: crate::session::tasks::TaskInputId::fresh(),
                        reason: "The planning questions were answered".into(),
                        delivery: crate::session::tasks::TaskInputDelivery::Pending,
                        work: crate::session::tasks::TaskWork::Provider {
                            instruction: instruction.clone(),
                        },
                    }),
                });
                change = crate::session::tasks::TaskChange::Update(Box::new(
                    crate::session::tasks::Task::try_from(task)
                        .map_err(OperationFailure::Domain)?,
                ));
            }
            QuestionWorkflow::Exchange(source) => {
                let mut exchange = store
                    .load_exchange(source.id().as_str())
                    .map_err(OperationFailure::Domain)?
                    .ok_or_else(|| rejected(TaskCommandFailure::Changed))?;
                source.validate(&exchange, current).map_err(rejected)?;
                if exchange
                    .turn
                    .iter()
                    .any(|turn| turn.state() == forge_exchange::turn::TurnState::Running)
                {
                    return Err(rejected(TaskCommandFailure::Changed));
                }
                let elicitation = exchange
                    .elicitation()
                    .ok_or_else(|| rejected(TaskCommandFailure::Changed))?;
                if elicitation.has_pending_decisions() {
                    return Ok(TaskCommit::QuestionWait {
                        request: Box::new(request.clone()),
                        prior,
                        questions: selection.questions.clone(),
                    });
                }
                let elicitation = exchange
                    .take_elicitation()
                    .expect("validated exchange retains elicitation");
                let feedback = elicitation.feedback();
                let resolved = crate::session::planning::resolved_questions(&elicitation);
                if exchange.check_setup.is_some()
                    && elicitation.answer.iter().any(|answer| {
                        answer.source == crate::session::ResolutionSource::User
                            && !matches!(
                                answer.response,
                                crate::session::planning::PlanQuestionResponse::Skipped
                            )
                    })
                {
                    exchange.check_setup = Some(crate::session::checks::CheckSetupState::Reviewed);
                }
                exchange.set_awaiting_input(false);
                exchange.node_list.visit_mut(|node| {
                    if let crate::session::ExchangeNode::QuestionPresented {
                        question, answer, ..
                    } = node
                        && question.id == elicitation.question_set.id
                    {
                        *answer = Some(feedback.as_str().into());
                    }
                });
                exchange
                    .append_question_input(
                        crate::session::InputIntent::Answer,
                        feedback.clone(),
                        crate::session::QuestionInput {
                            set_id: elicitation.question_set.id,
                            question_id: None,
                            answer: elicitation.answer,
                        },
                        now_ms,
                    )
                    .map_err(|error| OperationFailure::Domain(error.into()))?;
                effects.exchange.push(exchange);
                instruction = match resolved {
                    Some(answers) => forge_provider_api::forge::TurnInput::new(
                        forge_provider_api::forge::TurnKind::WorkflowAnswers { answers },
                    ),
                    None => crate::session::planning::task_step(
                        forge_provider_api::forge::TaskStep::AnswersResolved,
                    ),
                };
                change = continuation_task_change(
                    current,
                    source.completed_turn(),
                    &instruction,
                    now_ms,
                )?;
            }
            QuestionWorkflow::PlanReview(_) => {
                unreachable!("review continuation uses execution preparation")
            }
        },
        WorkflowContinuationTarget::Exchange(source) => {
            let exchange = store
                .load_exchange(source.id().as_str())
                .map_err(OperationFailure::Domain)?
                .ok_or_else(|| rejected(TaskCommandFailure::Changed))?;
            source.validate(&exchange, current).map_err(rejected)?;
            if !exchange.is_finished() {
                return Err(rejected(TaskCommandFailure::Changed));
            }
            if current.is_some() && request.message.is_none() {
                let prepared = services
                    .observer
                    .prepare_task_change(
                        &crate::session::tasks::command::SessionAction::ReserveContinuation {
                            completed_turn: Some(source.completed_turn().clone()),
                        },
                        current,
                        services.goal_max_turns,
                        now_ms,
                    )
                    // Preparation refuses a task that is paused, unaccepted, or planning; that is
                    // a rejection of this continuation, not a storage failure of the session.
                    .map_err(|error| {
                        if super::failure::storage_failure(&error) {
                            OperationFailure::Domain(error)
                        } else {
                            rejected(TaskCommandFailure::Changed)
                        }
                    })?;
                instruction = match &prepared.change {
                    crate::session::tasks::TaskChange::Update(task) => task
                        .turn
                        .as_ref()
                        .and_then(|turn| turn.continuation.as_ref())
                        .and_then(|input| input.work.instruction())
                        .cloned()
                        .ok_or_else(|| rejected(TaskCommandFailure::Changed))?,
                    _ => return Err(rejected(TaskCommandFailure::Changed)),
                };
                change = prepared.change;
                effects = prepared.effects;
            } else {
                // A user message continues as the user's own input; otherwise Harness asks for
                // the previous request to continue.
                instruction = match &request.message {
                    Some(message) => forge_provider_api::forge::TurnInput::user(
                        crate::session::provider::parse_user_input(message),
                    ),
                    None => crate::session::planning::task_step(
                        forge_provider_api::forge::TaskStep::ContinueRequest,
                    ),
                };
                change = continuation_task_change(
                    current,
                    source.completed_turn(),
                    &instruction,
                    now_ms,
                )?;
            }
        }
        WorkflowContinuationTarget::Plan(_) => {
            unreachable!("plan continuation uses execution preparation")
        }
    }
    Ok(TaskCommit::Continuation(Box::new(PreparedContinuation {
        request,
        prior,
        change: crate::session::tasks::PreparedTaskChange { change, effects },
        instruction,
    })))
}

/// Reserve explicit continuation work while preserving the completed-turn boundary and task identity.
fn continuation_task_change(
    current: Option<&crate::session::tasks::Task>,
    completed: &crate::session::tasks::TaskTurnId,
    instruction: &forge_provider_api::forge::TurnInput,
    now_ms: i64,
) -> Result<crate::session::tasks::TaskChange, OperationFailure> {
    let Some(current) = current else {
        return Ok(crate::session::tasks::TaskChange::Preserve);
    };
    if !current.entry_accepted()
        || !matches!(
            current.status(),
            crate::session::tasks::TaskStatus::Running | crate::session::tasks::TaskStatus::Waiting
        )
    {
        return Err(rejected(TaskCommandFailure::Changed));
    }
    if current.turn.as_ref().is_some_and(|turn| {
        turn.id > *completed || turn.id == *completed && turn.continuation.is_some()
    }) {
        return Err(rejected(TaskCommandFailure::Changed));
    }
    let mut task = current.draft();
    task.updated_at_ms = now_ms;
    task.turn = Some(crate::session::tasks::TaskTurn {
        id: completed.clone(),
        continuation: Some(crate::session::tasks::TaskContinuation {
            display: None,
            id: crate::session::tasks::TaskInputId::fresh(),
            reason: "The selected workflow was continued".into(),
            delivery: crate::session::tasks::TaskInputDelivery::Pending,
            work: crate::session::tasks::TaskWork::Provider {
                instruction: instruction.clone(),
            },
        }),
    });
    Ok(crate::session::tasks::TaskChange::Update(Box::new(
        crate::session::tasks::Task::try_from(task).map_err(OperationFailure::Domain)?,
    )))
}

/// Read a checked timestamp for task preparation and atomic owner transitions.
fn owner_now_ms() -> Result<i64, OperationFailure> {
    let elapsed = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map_err(|error| OperationFailure::Domain(error.into()))?;
    i64::try_from(elapsed.as_millis()).map_err(|error| OperationFailure::Domain(error.into()))
}

/// Preserve a rejected task target as a safe, typed command failure before committing a mutation.
fn rejected(failure: TaskCommandFailure) -> OperationFailure {
    OperationFailure::Transition(TransitionFailure::Rejected(CommandFailure::Task(failure)))
}
