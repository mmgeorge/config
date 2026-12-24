//! Apply task commands and send any input they reserve.

use std::sync::Arc;
use std::time::Duration;

use crate::session::{ForegroundSignal, PlanExecutionDecision, Session, ValidatedPlanExecution};
use forge_protocol::message::SessionEvent;
use tokio::sync::OwnedSemaphorePermit;
use tokio::task::JoinHandle;

use super::{
    command::{
        Command, CommandError, InputId, InputRevision, PlanSourceGuard,
        TaskCommand, TaskCommandCheckpoint, TaskCommandError, TaskCommandOutcome,
        TaskSynchronizationError,
    },
    failure::OperationError,
    tasks::{Task, TaskPermit},
    command_queue::QueuedCommand,
    services::SessionServices,
    exchange_stop::{
        CheckCollectionPolicy, ExchangeStop, StoppedWork, StopIntent, StopEvent,
        StopError, StopOutcome, StopProgress, TurnStatus,
    },
};

mod plan_approval;
mod task_write;
mod continuation;
mod input;

use task_write::{ExecutionUpdate, TaskWrite};

const COMMAND_TIMEOUT: Duration = Duration::from_secs(60);

/// Check whether the session can send task input.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(super) enum TaskSendGate {
    /// The provider slot can accept a task turn.
    Open,
    /// Wait for earlier work to release the provider slot.
    Waiting,
    /// Earlier work could not release the provider slot.
    Unavailable,
}

/// Retain one task command and its resources independently of response observers.
pub(super) struct TaskCommandRun {
    pub(super) command: QueuedCommand,
    stage: TaskStage,
    checkpoint: Option<TaskCommandCheckpoint>,
    control: Option<OwnedSemaphorePermit>,
    stop: Option<ExchangeStop>,
    notice_placement: Option<crate::session::timeline::TimelinePlacement>,
    /// Questions interrupted by Stop, reported if the task remains active.
    lost_questions: Vec<crate::session::questions::QuestionRecord>,
    /// The failure of this command's own turn when it ended before its handoff began.
    send_refusal: Option<String>,
    /// Set for work started alongside a live turn. The prior task kind controls steering.
    replacement_in_running_turn: Option<Option<crate::session::tasks::TaskKind>>,
}

impl TaskCommandRun {
    /// Take the provider control permit for lifecycle commands. Policy changes use the task lock.
    pub(super) fn start(command: QueuedCommand, services: &SessionServices) -> Self {
        let stage = Self::first_stage(&command, services);
        Self {
            command,
            checkpoint: None,
            control: None,
            stop: None,
            notice_placement: None,
            lost_questions: Vec::new(),
            send_refusal: None,
            replacement_in_running_turn: None,
            stage,
        }
    }

    /// Wait for the next task result while the session polls provider events.
    pub(super) async fn next(
        &mut self,
        foreground: TurnStatus,
        send: TaskSendGate,
    ) -> TaskCommandEvent {
        match &mut self.stage {
            TaskStage::StartLocal => TaskCommandEvent::StartLocal,
            TaskStage::Acquiring(task) => TaskCommandEvent::ControlAcquired(
                task.await
                    .unwrap_or(Err(CommandError::ProviderBusy)),
            ),
            TaskStage::BuildingChange(job) => match job.next().await {
                Some(result) => TaskCommandEvent::ChangeBuilt(result.unwrap_or_else(|_| {
                    Err(rejected(TaskCommandError::CommandUnavailable))
                })),
                None => TaskCommandEvent::JobDeadline,
            },
            TaskStage::BuildingExecution(job) => match job.next().await {
                Some(result) => TaskCommandEvent::ExecutionBuilt(
                    result.unwrap_or(Err(TaskCommandError::CommandUnavailable)),
                ),
                None => TaskCommandEvent::JobDeadline,
            },
            TaskStage::Collecting(_) | TaskStage::ClosingExchange(_) => {
                TaskCommandEvent::Stop(
                    self.stop
                        .as_mut()
                        .expect("task is waiting for Stop")
                        .next(foreground.clone())
                        .await,
                )
            }
            TaskStage::Saving(_) => TaskCommandEvent::Save,
            // A permit can arrive before the previous turn has finished closing.
            TaskStage::AcquiringSendPermits(_) if send == TaskSendGate::Waiting => {
                std::future::pending().await
            }
            TaskStage::AcquiringSendPermits(task) => TaskCommandEvent::SendReady(
                task.await
                    .unwrap_or(Err(CommandError::ProviderBusy)),
            ),
            TaskStage::AwaitingInput(_) => std::future::pending().await,
            TaskStage::AwaitingInputSend { deadline, .. } => {
                tokio::time::sleep_until(*deadline).await;
                TaskCommandEvent::InputSendDeadline
            }
            TaskStage::Ready(_) => TaskCommandEvent::Ready,
            TaskStage::Consumed => std::future::pending().await,
        }
    }

    /// Apply one task command event inside the session loop.
    pub(super) fn update(
        &mut self,
        event: TaskCommandEvent,
        foreground: TurnStatus,
        session: &mut Session,
        services: &Arc<SessionServices>,
        can_commit: bool,
        can_send: bool,
    ) -> Result<TaskCommandProgress, OperationError> {
        // Acquisitions have already yielded their result; failure retention must not await their handles twice.
        self.consume_completed_worker(&event);
        let reconcile_artifacts = match &event {
            TaskCommandEvent::ChangeBuilt(result) => result.is_err() || !can_commit,
            TaskCommandEvent::ExecutionBuilt(result) => result.is_err() || !can_commit,
            _ => false,
        };
        if reconcile_artifacts {
            self.reconcile_source_artifacts(services)?;
        }
        if !can_commit {
            if let TaskCommandEvent::Stop(event) = event
                && let Some(stop) = self.stop.as_mut()
            {
                stop.retain_uncommitted(event);
            }
            return Err(OperationError::StorageUncommitted);
        }
        match event {
            TaskCommandEvent::ControlAcquired(result) => {
                self.control = Some(result.map_err(|error| {
                    OperationError::Stop(StopError::Rejected(error))
                })?);
                self.start_command(session, services, foreground)
            }
            TaskCommandEvent::StartLocal => {
                self.stage = TaskStage::Consumed;
                self.start_command(session, services, foreground)
            }
            TaskCommandEvent::ChangeBuilt(result) => {
                let change = result?;
                if let TaskWrite::Start { prior, .. } = &change {
                    current_task(services, prior.as_ref())?;
                }
                self.stage = TaskStage::Saving(change);
                Ok(TaskCommandProgress::waiting())
            }
            TaskCommandEvent::ExecutionBuilt(result) => {
                let prepared = match result {
                    Ok(prepared) => prepared,
                    Err(failure) => {
                        plan_approval::withdraw_refused(&self.command.request.command, &failure, services)?;
                        return Err(rejected(failure));
                    }
                };
                self.stage = TaskStage::Saving(TaskWrite::Execution(prepared));
                Ok(TaskCommandProgress::waiting())
            }
            TaskCommandEvent::JobDeadline => Err(OperationError::JobDeadline),
            TaskCommandEvent::Stop(event) => {
                self.update_collection(event, foreground, session, services)
            }
            TaskCommandEvent::Save => self.save(session, services, foreground),
            TaskCommandEvent::SendReady(result) => {
                if !can_send {
                    drop(result);
                    return Ok(self.failed(TaskSynchronizationError::InputUnavailable));
                }
                let capabilities = match result {
                    Ok(capabilities) => capabilities,
                    Err(_) => {
                        return Ok(self.failed(TaskSynchronizationError::InputUnavailable));
                    }
                };
                self.claim_input(services, capabilities)
            }
            TaskCommandEvent::InputSendDeadline => {
                if matches!(self.stage, TaskStage::Ready(_)) {
                    return Ok(TaskCommandProgress::waiting());
                }
                Err(match self.send_refusal.take() {
                    Some(cause) => OperationError::InputSendRefused(cause),
                    None => OperationError::SendUnconfirmed,
                })
            }
            TaskCommandEvent::Ready => {
                let TaskStage::Ready(outcome) =
                    std::mem::replace(&mut self.stage, TaskStage::Consumed)
                else {
                    unreachable!("the stopped task retains its result")
                };
                Ok(TaskCommandProgress::Finished {
                    outcome: *outcome,
                    events: Vec::new(),
                })
            }
        }
    }

    fn first_stage(command: &QueuedCommand, services: &SessionServices) -> TaskStage {
        let local = matches!(
            &command.request.command,
            Command::Task(TaskCommand::SetAutoAccept(_))
        );
        if local {
            return TaskStage::StartLocal;
        }
        let control = services.control.clone();
        TaskStage::Acquiring(tokio::spawn(async move {
            tokio::time::timeout(COMMAND_TIMEOUT, control.acquire_owned())
                .await
                .ok()
                .and_then(Result::ok)
                .ok_or(CommandError::ProviderBusy)
        }))
    }

    /// Preserve a definite failed acceptance instead of leaving its notice waiting.
    pub(super) fn reject_recorded_acceptance(
        &self,
        services: &SessionServices,
        reason: &str,
    ) -> crate::error::Result<()> {
        plan_approval::reject(&self.command.request.id, services, reason)
    }

    /// Report when this task command starts collecting the running turn.
    pub(super) fn take_collection_signal(
        &mut self,
    ) -> Option<ForegroundSignal> {
        self.stop
            .as_mut()
            .and_then(ExchangeStop::take_collection_signal)
    }

    /// Close tool admission only while old invocation work is being collected or replaced.
    pub(super) fn closes_tool_admission(&self) -> bool {
        match &self.stage {
            TaskStage::Acquiring(_) | TaskStage::StartLocal => !matches!(
                &self.command.request.command,
                Command::Task(TaskCommand::SetAutoAccept(_) | TaskCommand::EditPlan(_))
            ),
            TaskStage::Collecting(_) | TaskStage::ClosingExchange(_) | TaskStage::BuildingExecution(_) => true,
            TaskStage::BuildingChange(_) | TaskStage::Saving(_) => self.stop.is_some(),
            TaskStage::AcquiringSendPermits(_)
            | TaskStage::AwaitingInput(_)
            | TaskStage::AwaitingInputSend { .. }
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
    /// The task changes commit before sending input, because the send reads the
    /// committed task to authorize that input. When scheduling then ends without sending the input, the
    /// committed task would read as working with no turn, no exchange, and no provider process,
    /// and a second resume would be refused because the task is not paused. Pausing restores the
    /// state the command found, so the failure leaves a task the user can resume or clear.
    /// Returns whether the task was paused; a task that a Stop already paused, or that another
    /// change replaced or revised, is left as it is.
    pub(super) fn pause_after_send_failure(
        &self,
        services: &SessionServices,
    ) -> crate::error::Result<bool> {
        let committed = match &self.checkpoint {
            Some(TaskCommandCheckpoint::InputPending { task, .. }) => task,
            Some(TaskCommandCheckpoint::WorkflowInputPending {
                task: Some(task), ..
            }) => task,
            Some(TaskCommandCheckpoint::WorkflowInputPending { task: None, input }) => {
                services
                    .observer.questions
                    .commands
                    .retire_question_continuation(Some(input.as_str()));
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
        let mut store = crate::history::writer::HistoryWriter::lease_for(&services.observer.data_root)?;
        let now_ms = now_ms().map_err(|error| {
            crate::error::HarnessError::Rejected((error.diagnostic()).to_string())
        })?;
        match services.tasks.pause(&mut store, committed.revision(), now_ms) {
            Ok(_) => Ok(true),
            Err(error) if matches!(error.kind(), crate::error::HarnessError::StaleTaskError(_)) => {
                Ok(false)
            }
            Err(error) => Err(error),
        }
    }

    /// Get the task revision selected by the command.
    pub(super) fn captured_task(&self) -> Option<&super::command::TaskSelection> {
        match &self.command.request.command {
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
        match &self.command.request.command {
            Command::Task(intent) => intent.plan_source(),
            Command::ContinueWorkflow(request) => request
                .execution()
                .map(|selection| PlanSourceGuard::Working(selection.source().clone())),
            _ => None,
        }
    }

    /// Check whether the command is waiting for a task-building job.
    pub(super) fn building_task_change(&self) -> bool {
        matches!(
            self.stage,
            TaskStage::BuildingChange(_) | TaskStage::BuildingExecution(_)
        )
    }

    /// Drop the joined handles once their results have been read.
    pub(super) fn consume_completed_worker(&mut self, event: &TaskCommandEvent) {
        if matches!(
            event,
            TaskCommandEvent::ControlAcquired(_)
                | TaskCommandEvent::SendReady(_)
                | TaskCommandEvent::ChangeBuilt(_)
                | TaskCommandEvent::ExecutionBuilt(_)
        ) {
            self.stage = TaskStage::Consumed;
        }
    }

    /// Match the reserved input to the turn that will send it.
    pub(super) fn input_foreground(
        &mut self,
        input: &InputRevision,
        work: uuid::Uuid,
        receipt: forge_provider_api::SubmissionId,
    ) -> bool {
        if matches!(&self.stage, TaskStage::AwaitingInput(expected) if expected == input) {
            self.stage = TaskStage::AwaitingInputSend {
                input: input.clone(),
                work,
                receipt,
                deadline: tokio::time::Instant::now() + std::time::Duration::from_secs(30),
            };
            return true;
        }
        false
    }

    /// Complete startup only on the handoff from the turn that sends this input.
    pub(super) fn confirm_input_send(
        &mut self,
        work: uuid::Uuid,
        confirmation: &forge_provider_api::submission::SendConfirmation,
    ) {
        if !matches!(&self.stage, TaskStage::AwaitingInputSend { work: expected, .. } if *expected == work)
        {
            return;
        }
        let TaskStage::AwaitingInputSend { receipt, .. } = &self.stage else {
            unreachable!("matching task handoff retains its expected input receipt")
        };
        if confirmation.submission_id() != receipt
        {
            self.input_send_unconfirmed(work);
            return;
        }
        let checkpoint = self
            .checkpoint
            .as_ref()
            .expect("confirmed task handoff retains its checkpoint");
        let outcome = match checkpoint {
            TaskCommandCheckpoint::InputPending { task, input }
                if matches!(&self.command.request.command, Command::Task(_)) =>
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
                input: InputId::from(input),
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
                unreachable!("a control result has no input to send")
            }
        };
        self.stage = TaskStage::Ready(Box::new(Ok(outcome)));
    }

    /// Wake the command when its exact foreground loses handoff observation.
    pub(super) fn input_send_unconfirmed(&mut self, work: uuid::Uuid) {
        if let TaskStage::AwaitingInputSend {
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
    pub(super) fn input_send_refused(&mut self, work: uuid::Uuid, cause: String) {
        if matches!(&self.stage, TaskStage::AwaitingInputSend { work: expected, .. } if *expected == work)
        {
            self.send_refusal = Some(cause);
            self.input_send_unconfirmed(work);
        }
    }

    /// Identify a committed task command whose only outstanding work is input handoff.
    pub(super) fn waiting_for_handoff(&self) -> bool {
        matches!(
            self.stage,
            TaskStage::AwaitingInput(_) | TaskStage::AwaitingInputSend { .. }
        )
    }

    /// Allow Stop while acquiring resources, building a task change, or waiting for input.
    pub(super) fn can_stop(&self) -> bool {
        self.waiting_for_handoff()
            || matches!(self.stage, TaskStage::Acquiring(_) | TaskStage::StartLocal)
            || (self.building_task_change()
                && !matches!(
                    &self.command.request.command,
                    Command::Task(TaskCommand::EditPlan(_))
                ))
    }

    /// Cancel the task command or finish it with its saved task result.
    pub(super) fn stop(&mut self) {
        if !self.can_stop() {
            return;
        }
        let failure = if self.waiting_for_handoff() {
            self.failure(TaskSynchronizationError::Stopped)
        } else {
            match &self.stage {
                TaskStage::Acquiring(task) => task.abort(),
                TaskStage::BuildingChange(job) => job.task.abort(),
                TaskStage::BuildingExecution(job) => job.task.abort(),
                _ => {}
            }
            CommandError::Task(TaskCommandError::CommandStopped)
        };
        self.stage = TaskStage::Ready(Box::new(Err(failure)));
    }

    /// Preserve task commit evidence when shared input work fails before the provider send is confirmed.
    pub(super) fn input_ended(&mut self, input: &InputRevision) {
        if matches!(&self.stage, TaskStage::AwaitingInput(expected) if expected == input) {
            let failure = self.failure(TaskSynchronizationError::InputUnavailable);
            self.stage = TaskStage::Ready(Box::new(Err(failure)));
        } else if let TaskStage::AwaitingInputSend {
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

    fn update_collection(
        &mut self,
        event: StopEvent,
        foreground: TurnStatus,
        session: &mut Session,
        services: &Arc<SessionServices>,
    ) -> Result<TaskCommandProgress, OperationError> {
        let progress = self.stop.as_mut()
            .expect("task is waiting for Stop")
            .update(event, foreground, session, services)
            .map_err(OperationError::Stop)?;
        let (outcome, events) = match progress {
            StopProgress::Waiting { events, input } => {
                return Ok(TaskCommandProgress::Waiting { events, input: input.map(|input| *input) });
            }
            StopProgress::Finished { outcome, events } => (outcome, events),
        };
        let stage = std::mem::replace(&mut self.stage, TaskStage::Consumed);
        match (stage, outcome) {
            (TaskStage::ClosingExchange(outcome), StopOutcome::Cancelled) => {
                self.stop.take();
                Ok(TaskCommandProgress::Finished { outcome: Ok(*outcome), events })
            }
            (TaskStage::Collecting(change), StopOutcome::Reconfigured { .. }) => {
                self.save_after_collection(change, services)?;
                Ok(TaskCommandProgress::Waiting { events, input: None })
            }
            _ => unreachable!("task collection completed out of order"),
        }
    }

    fn save_after_collection(
        &mut self,
        change: TaskCollection,
        services: &Arc<SessionServices>,
    ) -> Result<(), OperationError> {
        match change {
            TaskCollection::Start(prior) => self.build_task(prior, services)?,
            TaskCollection::Review(prior) => self.build_review_change(prior, services)?,
            TaskCollection::Clear(permit) => self.stage = TaskStage::Saving(TaskWrite::Control(permit)),
            TaskCollection::Resume(permit) => {
                current_task(services, Some(&permit))?;
                self.stage = TaskStage::Saving(TaskWrite::Resume(permit));
            }
        }
        Ok(())
    }

    fn save(
        &mut self,
        session: &mut Session,
        services: &Arc<SessionServices>,
        foreground: TurnStatus,
    ) -> Result<TaskCommandProgress, OperationError> {
        let TaskStage::Saving(change) = std::mem::replace(&mut self.stage, TaskStage::Consumed) else {
            unreachable!("save requires a task change")
        };
        let mut store = crate::history::writer::HistoryWriter::lease_for(&services.observer.data_root)
            .map_err(|error| OperationError::Domain(error.into()))?;
        let now_ms = now_ms()?;
        let acceptance_placement = change
            .approval_notice(&store, services.observer.session_id())
            .map_err(OperationError::Domain)?;
        let committed = change.save(
            &mut store,
            &services.tasks,
            &self.command.request,
            self.notice_placement.as_ref(),
            now_ms,
        ).map_err(|error| match error {
            TaskCommandError::StateUnavailable => OperationError::Domain(error.into()),
            error => rejected(error),
        });
        // The close below records its question and exchange changes through their own
        // writer leases, which this thread cannot take while it holds the task commit's.
        drop(store);
        // A question collection retired is lost to the task only if the task survived the
        // commit, refused or not; a control that cleared or replaced it ended it instead.
        let mut notice_exchanges = session
            .report_lost_questions(&std::mem::take(&mut self.lost_questions))
            .map_err(OperationError::Domain)?;
        if committed.is_ok() {
            notice_exchanges.extend(
                [acceptance_placement.as_ref(), self.notice_placement.as_ref()]
                    .into_iter()
                    .flatten()
                    .filter_map(|placement| placement.exchange_id())
                    .map(str::to_owned),
            );
        }
        services.publish_settled_task_notices(notice_exchanges);
        let committed = committed?;
        if let TaskCommandCheckpoint::Control { outcome } = committed {
            return self.finish_control(*outcome, session, services);
        }
        self.stop.take();
        let control = self.control.take();
        services.observer.input.changed.notify_one();
        self.checkpoint = Some(committed);

        // Notify a running turn of a new task and leave its input queued until the turn closes.
        if let Some(TaskCommandCheckpoint::InputPending { task, input }) = &self.checkpoint
            && let Some(replaced) = self.replacement_in_running_turn
            && matches!(foreground, TurnStatus::Running(_))
        {
            let notice = services.tasks.current()
                .map_err(OperationError::Domain)?
                .filter(|current| task.validate(Some(current)).is_ok())
                .and_then(|current| input::goal_notice(&current, replaced));
            self.stage = TaskStage::Ready(Box::new(Ok(TaskCommandOutcome::Scheduled {
                task: task.clone(),
                input: input.clone(),
            })));
            return Ok(match (notice, control) {
                (Some(message), Some(control)) => {
                    TaskCommandProgress::SteerInput(Box::new(TaskSteerStart { message, control }))
                }
                _ => TaskCommandProgress::waiting(),
            });
        }
        drop(control);
        self.stage = TaskStage::AcquiringSendPermits(tokio::spawn(Self::acquire_send_permits(services.clone())));
        Ok(TaskCommandProgress::waiting())
    }

    async fn acquire_send_permits(services: Arc<SessionServices>) -> Result<TaskSendPermits, CommandError> {
        tokio::time::timeout(COMMAND_TIMEOUT, async {
            let control = services.control.clone().acquire_owned().await
                .map_err(|_| CommandError::ProviderBusy)?;
            let provider = services.provider_slot.acquire().await
                .map_err(|_| CommandError::ProviderBusy)?;
            Ok(TaskSendPermits { provider, control })
        })
        .await
        .unwrap_or(Err(CommandError::ProviderBusy))
    }

    fn finish_control(
        &mut self,
        outcome: TaskCommandOutcome,
        session: &mut Session,
        services: &SessionServices,
    ) -> Result<TaskCommandProgress, OperationError> {
        let waiting = matches!(outcome, TaskCommandOutcome::WorkflowAwaitingInput { .. });
        let mut events = Vec::new();
        if !waiting {
            events = session.close_exchange_after_task_change().map_err(OperationError::Domain)?;
            if let TaskCommandOutcome::AwaitingInput { source, .. } = &outcome {
                events.extend(session.plan_review_question_event(source.id().as_str())
                    .map_err(OperationError::Domain)?);
            }
        }
        self.stop.take();
        let _control = self.control.take();
        services.observer.input.changed.notify_one();
        if waiting || !session.closing_exchange_without_task().map_err(OperationError::Domain)? {
            return Ok(TaskCommandProgress::Finished { outcome: Ok(outcome), events });
        }
        self.stop = Some(ExchangeStop::start(
            self.command.request.id.clone(),
            StopIntent::Cancel(super::command::CancelledInputPolicy::Retain),
            services,
            None,
            None,
        ));
        self.stage = TaskStage::ClosingExchange(Box::new(outcome));
        Ok(TaskCommandProgress::Waiting { events, input: None })
    }

    /// Retain collection and local acquisition resources after observation or storage failure.
    pub(super) fn into_retained(self) -> (QueuedCommand, StoppedWork) {
        let mut retained = self
            .stop
            .map(ExchangeStop::into_retained)
            .unwrap_or_else(|| StoppedWork::configuration(self.control));
        match self.stage {
            TaskStage::BuildingChange(job) => retained.retain_worker(job.task),
            TaskStage::BuildingExecution(job) => retained.retain_worker(job.task),
            TaskStage::Acquiring(task) => {
                retained.retain_worker(task);
            }
            TaskStage::AcquiringSendPermits(task) => {
                retained.retain_worker(task);
            }
            TaskStage::StartLocal
            | TaskStage::Collecting(_)
            | TaskStage::ClosingExchange(_)
            | TaskStage::Saving(_)
            | TaskStage::AwaitingInput(_)
            | TaskStage::AwaitingInputSend { .. }
            | TaskStage::Ready(_)
            | TaskStage::Consumed => {}
        }
        (self.command, retained)
    }

    /// Validate the selected task and choose what the command needs to do.
    fn start_command(
        &mut self,
        session: &mut Session,
        services: &Arc<SessionServices>,
        foreground: TurnStatus,
    ) -> Result<TaskCommandProgress, OperationError> {
        let current = services.tasks.current().map_err(OperationError::Domain)?;
        if let Command::ContinueWorkflow(request) = &self.command.request.command {
            let request = request.clone();
            if let Some(selection) = request.execution().cloned() {
                continuation::validate_review(&request, current.as_ref(), services)?;
                self.validate_plan_source(services)?;
                return self.approve_plan(selection, current.as_ref(), session, services, foreground);
            }
            let services = Arc::clone(services);
            self.stage = TaskStage::BuildingChange(TaskJob::new(tokio::task::spawn_blocking(move || {
                continuation::continue_workflow(request, current.as_ref(), &services)
            })));
            return Ok(TaskCommandProgress::waiting());
        }
        if let Command::Task(TaskCommand::ExecutePlan(selection)) = &self.command.request.command
            && let Some(outcome) = plan_approval::committed(
                &self.command.request.id,
                selection,
                current.as_ref(),
                services,
            )?
        {
            self.stage = TaskStage::Consumed;
            return Ok(TaskCommandProgress::Finished {
                outcome,
                events: Vec::new(),
            });
        }
        if let Command::Task(intent) = &self.command.request.command {
            intent.validate_target(current.as_ref()).map_err(rejected)?;
        }
        self.validate_plan_source(services)?;
        let review = match self.intent() {
            TaskCommand::ExecutePlan(selection) => {
                return self.approve_plan(selection.clone(), current.as_ref(), session, services, foreground);
            }
            TaskCommand::Resume(_) => {
                return self.begin_collection(
                    TaskCollection::Resume(
                        current.as_ref().ok_or_else(|| rejected(TaskCommandError::MissingTask))?.permit(),
                    ),
                    session,
                    services,
                );
            }
            TaskCommand::RequestPlanChanges(request) => request.selection(),
            TaskCommand::CancelPlan(request) => request.selection(),
            TaskCommand::EditPlan(_) => {
                self.build_review_change(current.as_ref().map(|task| task.permit()), services)?;
                return Ok(TaskCommandProgress::waiting());
            }
            TaskCommand::AttachPlan(source) => {
                source.validate_attachment().map_err(rejected)?;
                if let Some(task) = current.as_ref()
                    && matches!(&task.workflow, crate::session::tasks::WorkflowSnapshot::Plan { plan }
                        if plan.artifact.id == source.id().as_str())
                {
                    self.stage = TaskStage::Saving(TaskWrite::OpenCurrentPlan {
                        permit: task.permit(),
                        source: source.clone(),
                    });
                    return Ok(TaskCommandProgress::waiting());
                }
                return self.start_or_collect(current.as_ref(), session, services, foreground);
            }
            TaskCommand::StartGoal(_) | TaskCommand::StartPlan(_)
            | TaskCommand::ForkPlan(_) | TaskCommand::Replan(_) => {
                return self.start_or_collect(current.as_ref(), session, services, foreground);
            }
            TaskCommand::SetAutoAccept(_) => {
                let current = current.as_ref().ok_or_else(|| rejected(TaskCommandError::MissingTask))?;
                if !matches!(current.kind(), crate::session::tasks::TaskKind::Plan | crate::session::tasks::TaskKind::Implement) {
                    return Err(rejected(TaskCommandError::InvalidPolicyTask));
                }
                self.stage = TaskStage::Saving(TaskWrite::Control(current.permit()));
                return Ok(TaskCommandProgress::waiting());
            }
            TaskCommand::Clear(_) => {
                let current = current.as_ref().ok_or_else(|| rejected(TaskCommandError::MissingTask))?;
                return self.begin_collection(TaskCollection::Clear(current.permit()), session, services);
            }
            TaskCommand::Pause(_) => unreachable!("Pause commits through Stop"),
        };
        review.validate_target(current.as_ref()).map_err(rejected)?;
        let prior = current.as_ref().map(|task| task.permit());
        if current.as_ref().and_then(Task::plan_id) == Some(review.source().id().as_str()) {
            return self.begin_collection(TaskCollection::Review(prior), session, services);
        }
        self.build_review_change(prior, services)?;
        Ok(TaskCommandProgress::waiting())
    }

    fn start_or_collect(
        &mut self,
        current: Option<&Task>,
        session: &mut Session,
        services: &SessionServices,
        foreground: TurnStatus,
    ) -> Result<TaskCommandProgress, OperationError> {
        let prior = current.map(|task| task.permit());
        if matches!(foreground, TurnStatus::Running(_)) {
            self.replacement_in_running_turn = Some(current.map(|task| task.kind()));
            self.notice_placement = session.task_notice_placement().map_err(OperationError::Domain)?;
            self.build_task(prior, services)?;
            return Ok(TaskCommandProgress::waiting());
        }
        self.begin_collection(TaskCollection::Start(prior), session, services)
    }

    fn validate_plan_source(&self, services: &SessionServices) -> Result<(), OperationError> {
        let Some(source) = self.captured_plan() else {
            return Ok(());
        };
        let store = crate::history::ReadStore::current(&services.observer.data_root)
            .map_err(|_| rejected(TaskCommandError::StateUnavailable))?;
        reconcile_plan(&store, source.id().as_str(), services)?;
        source.validate_storage(&store, services.observer.session_id()).map_err(rejected)
    }

    fn approve_plan(
        &mut self,
        selection: super::command::PlanExecutionSelection,
        current: Option<&Task>,
        session: &mut Session,
        services: &SessionServices,
        foreground: TurnStatus,
    ) -> Result<TaskCommandProgress, OperationError> {
        selection
            .validate_target(current)
            .map_err(rejected)?;
        let decision = match services.observer.resolve_plan_execution(&selection, now_ms()?) {
            Ok(decision) => decision,
            Err(failure) => {
                plan_approval::withdraw_refused(&self.command.request.command, &failure, services)?;
                return Err(rejected(failure));
            }
        };
        match decision {
            PlanExecutionDecision::AwaitingInput {
                change,
                question_set,
            } => {
                self.notice_placement = session
                    .task_notice_placement()
                    .map_err(OperationError::Domain)?;
                self.stage =
                    TaskStage::Saving(TaskWrite::Execution(Box::new(ExecutionUpdate {
                        selection,
                        prior: current.map(|task| task.permit()),
                        change: *change,
                        question_set: Some(question_set),
                    })));
                Ok(TaskCommandProgress::waiting())
            }
            PlanExecutionDecision::Ready(validated) => {
                let prior = current.map(|task| task.permit());
                if matches!(foreground, TurnStatus::Idle) {
                    plan_approval::record(&self.command.request.id, &selection, &validated, None, services)
                        .map_err(OperationError::Domain)?;
                    self.build_execution(selection, *validated, prior, services)?;
                    return Ok(TaskCommandProgress::waiting());
                }
                let placement = session
                    .task_notice_placement()
                    .map_err(OperationError::Domain)?
                    .ok_or_else(|| rejected(TaskCommandError::Changed))?;
                let exchange_id = placement
                    .exchange_id()
                    .ok_or_else(|| rejected(TaskCommandError::Changed))?
                    .to_owned();
                session
                    .review_approval_record(
                        exchange_id,
                        &self.command.request.id,
                        &selection,
                        &validated,
                        || {
                            plan_approval::record(
                                &self.command.request.id,
                                &selection,
                                &validated,
                                Some(placement),
                                services,
                            )
                        },
                    )
                    .map_err(OperationError::Domain)?;
                self.stage = TaskStage::Consumed;
                Ok(TaskCommandProgress::Finished {
                    outcome: Ok(TaskCommandOutcome::ExecutionUpdated {
                        task: super::command::TaskSelection::capture(
                            current
                                .ok_or_else(|| rejected(TaskCommandError::MissingTask))?,
                        ),
                        source: selection.source().clone(),
                    }),
                    events: Vec::new(),
                })
            }
        }
    }

    /// Build plan edits and reviews from the selected task and plan.
    fn build_review_change(
        &mut self,
        prior: Option<TaskPermit>,
        services: &Arc<SessionServices>,
    ) -> Result<(), OperationError> {
        let current = current_task(services, prior.as_ref())?;
        let intent = self.intent().clone();
        let services = Arc::clone(services);
        let now_ms = now_ms()?;
        let job = match intent {
            TaskCommand::EditPlan(request) => tokio::spawn(async move {
                let change = services.observer
                    .prepare_plan_edit(&request, current.as_ref(), now_ms)
                    .await
                    .map_err(rejected)?;
                Ok(TaskWrite::Review { prior, change: Box::new(change) })
            }),
            intent => tokio::task::spawn_blocking(move || {
                if let Some(source) = intent.plan_source() {
                    let store = crate::history::ReadStore::current(&services.observer.data_root)
                        .map_err(|error| OperationError::Domain(error.into()))?;
                    source
                        .validate_storage(&store, services.observer.session_id())
                        .map_err(rejected)?;
                }
                let change = services.observer
                    .prepare_plan_review(&intent, current.as_ref(), now_ms)
                    .map_err(|error| rejected(TaskCommandError::rejected_with_cause(&error)))?;
                Ok(TaskWrite::Review { prior, change: Box::new(change) })
            }),
        };
        self.stage = TaskStage::BuildingChange(TaskJob::new(job));
        Ok(())
    }

    /// Build the execution update for an approved plan.
    fn build_execution(
        &mut self,
        selection: super::command::PlanExecutionSelection,
        validated: ValidatedPlanExecution,
        prior: Option<TaskPermit>,
        services: &SessionServices,
    ) -> Result<(), OperationError> {
        let current = current_task(services, prior.as_ref())?;
        let observer = services.observer.clone();
        let root = services.observer.data_root.clone();
        let budget = services.goal_max_turns;
        let now_ms = now_ms()?;
        let acceptance_id = plan_approval::receipt_id(&self.command.request.id);
        self.stage = TaskStage::BuildingExecution(TaskJob::new(tokio::task::spawn_blocking(move || {
            let store = crate::history::ReadStore::current(&root)
                .map_err(|_| TaskCommandError::StateUnavailable)?;
            PlanSourceGuard::Working(selection.source().clone())
                .validate_storage(&store, observer.session_id())?;
            let (task, mut records) = observer
                .prepare_execution(validated.request(), budget, now_ms)
                .map_err(|error| TaskCommandError::rejected_with_cause(&error))?;
            records.terminal_commit = Some(crate::history::TerminalCommit {
                id: acceptance_id,
                result: crate::history::TerminalResult::PlanAcceptance(
                    crate::history::PlanAcceptance { approved: true },
                ),
            });
            let change = crate::session::tasks::ReviewedPlan {
                task: crate::session::tasks::ReviewTask::from_plan(current.as_ref(), task),
                records,
            };
            Ok(Box::new(ExecutionUpdate {
                selection,
                prior,
                change,
                question_set: None,
            }))
        })));
        Ok(())
    }

    /// Build a task after collecting work that it replaces.
    fn build_task(
        &mut self,
        prior: Option<TaskPermit>,
        services: &SessionServices,
    ) -> Result<(), OperationError> {
        current_task(services, prior.as_ref())?;
        let now_ms = now_ms()?;
        let budget = services.goal_max_turns;
        let observer = services.observer.clone();
        let request = self.intent().clone();
        self.stage = TaskStage::BuildingChange(TaskJob::new(tokio::task::spawn_blocking(move || {
            let (task, source) = observer.new_task(&request, budget, now_ms).map_err(rejected)?;
            Ok(TaskWrite::Start { prior, task, source })
        })));
        Ok(())
    }

    /// Collect displaced work before committing the task command.
    fn begin_collection(
        &mut self,
        mutation: TaskCollection,
        session: &mut Session,
        services: &SessionServices,
    ) -> Result<TaskCommandProgress, OperationError> {
        self.notice_placement = session
            .task_notice_placement()
            .map_err(OperationError::Domain)?;
        // Revoke pending replies before collecting their waiting tools.
        let lost = session
            .cancel_open_questions()
            .map_err(OperationError::Domain)?;
        self.lost_questions.extend(lost);
        self.stop = Some(ExchangeStop::start(
            self.command.request.id.clone(),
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

    /// Claim the committed task's original input and pass the send permits to the session.
    fn claim_input(
        &mut self,
        services: &SessionServices,
        capabilities: TaskSendPermits,
    ) -> Result<TaskCommandProgress, OperationError> {
        let prepared = input::claim(
            self.checkpoint
                .as_ref()
                .expect("a task input has a saved reservation"),
            services,
        );
        let message = match prepared {
            Ok(prepared) => prepared,
            Err(failure) => return Ok(self.failed(failure)),
        };
        self.stage = TaskStage::AwaitingInput(InputRevision::from(&message));
        Ok(TaskCommandProgress::SendInput(Box::new(
            TaskInputStart {
                message,
                capabilities,
            },
        )))
    }

    fn reconcile_source_artifacts(
        &self,
        services: &SessionServices,
    ) -> Result<(), OperationError> {
        let Some(source) = self.captured_plan() else {
            return Ok(());
        };
        let store = crate::history::ReadStore::current(&services.observer.data_root)
            .map_err(|error| OperationError::Domain(error.into()))?;
        reconcile_plan(&store, source.id().as_str(), services)
    }

    /// Keep the written task state when the provider send fails.
    fn failure(&self, failure: TaskSynchronizationError) -> CommandError {
        CommandError::TaskSynchronization {
            committed: self
                .checkpoint
                .clone()
                .expect("post-commit failures retain their task checkpoint"),
            failure,
        }
    }

    /// Finish a post-commit stage with the cause of the missing provider send.
    fn failed(&self, failure: TaskSynchronizationError) -> TaskCommandProgress {
        TaskCommandProgress::Finished {
            outcome: Err(self.failure(failure)),
            events: Vec::new(),
        }
    }

    /// Get the task intent captured in this command's immutable request.
    fn intent(&self) -> &TaskCommand {
        task_intent(&self.command.request.command)
    }
}

/// Report work ready for the session's task command.
pub(super) enum TaskCommandEvent {
    StartLocal,
    ControlAcquired(Result<OwnedSemaphorePermit, CommandError>),
    ChangeBuilt(Result<TaskWrite, OperationError>),
    ExecutionBuilt(Result<Box<ExecutionUpdate>, TaskCommandError>),
    JobDeadline,
    /// Shared collection produced a fact for this active task command.
    Stop(StopEvent),
    /// Write the task change after collecting any displaced work.
    Save,
    /// The control and provider permits are ready or unavailable.
    SendReady(Result<TaskSendPermits, CommandError>),
    /// Initial foreground handoff did not settle within its bounded observation period.
    InputSendDeadline,
    /// A correlated handoff or input failure produced a finite command outcome.
    Ready,
}

/// Distinguish task progress, a provider send request, and a command result.
pub(super) enum TaskCommandProgress {
    /// Retain the command slot while publishing already-committed observations.
    Waiting {
        events: Vec<SessionEvent>,
        input: Option<crate::session::input::InputUpdate>,
    },
    /// Start sending the claimed input before publishing the change.
    SendInput(Box<TaskInputStart>),
    /// Steer this notice into the running turn, then let the command finish.
    SteerInput(Box<TaskSteerStart>),
    /// Persist the finite control result; this never represents the eventual task answer.
    Finished {
        outcome: Result<TaskCommandOutcome, CommandError>,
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
    StartLocal,
    Acquiring(JoinHandle<Result<OwnedSemaphorePermit, CommandError>>),
    BuildingChange(TaskJob<Result<TaskWrite, OperationError>>),
    BuildingExecution(TaskJob<Result<Box<ExecutionUpdate>, TaskCommandError>>),
    Collecting(TaskCollection),
    Saving(TaskWrite),
    /// Close a finalizing exchange before returning the task command's outcome.
    ClosingExchange(Box<TaskCommandOutcome>),
    AcquiringSendPermits(JoinHandle<Result<TaskSendPermits, CommandError>>),
    AwaitingInput(InputRevision),
    AwaitingInputSend {
        input: InputRevision,
        work: uuid::Uuid,
        receipt: forge_provider_api::SubmissionId,
        deadline: tokio::time::Instant,
    },
    Ready(Box<Result<TaskCommandOutcome, CommandError>>),
    Consumed,
}

enum TaskCollection {
    Review(Option<TaskPermit>),
    Clear(TaskPermit),
    Resume(TaskPermit),
    Start(Option<TaskPermit>),
}

struct TaskJob<T> {
    task: JoinHandle<T>,
    deadline: tokio::time::Instant,
}

impl<T> TaskJob<T> {
    fn new(task: JoinHandle<T>) -> Self {
        Self {
            task,
            deadline: tokio::time::Instant::now() + COMMAND_TIMEOUT,
        }
    }

    async fn next(&mut self) -> Option<Result<T, tokio::task::JoinError>> {
        tokio::select! {
            biased;
            result = &mut self.task => Some(result),
            _ = tokio::time::sleep_until(self.deadline) => None,
        }
    }
}

/// Hold the control and provider permits for sending task input.
pub(super) struct TaskSendPermits {
    pub(super) provider: crate::session::provider_slot::ProviderPermit,
    pub(super) control: OwnedSemaphorePermit,
}

/// Send the input reserved by the task command.
pub(super) struct TaskInputStart {
    pub(super) message: crate::session::input::InputMessage,
    pub(super) capabilities: TaskSendPermits,
}

/// Carry the notice that tells a running turn the user changed its task.
///
/// The notice has its own input identity, so the provider's acceptance of it never acknowledges
/// the task's entry: the entry stays pending and runs as the next turn whatever the steer's fate.
pub(super) struct TaskSteerStart {
    pub(super) message: crate::session::input::InputMessage,
    pub(super) control: OwnedSemaphorePermit,
}

fn reconcile_plan(
    store: &crate::history::ReadStore,
    plan_id: &str,
    services: &SessionServices,
) -> Result<(), OperationError> {
    if let Some(plan) = store.load_plan(plan_id).map_err(OperationError::Domain)? {
        services.observer.reconcile_plan_artifacts(&plan).map_err(OperationError::Domain)?;
    }
    Ok(())
}

fn current_task(
    services: &SessionServices,
    prior: Option<&TaskPermit>,
) -> Result<Option<Task>, OperationError> {
    let current = services.tasks.current().map_err(OperationError::Domain)?;
    match prior {
        Some(prior) => prior.validate_turn(current.as_ref())
            .map_err(|_| rejected(TaskCommandError::Changed))?,
        None if current.is_none() => {}
        None => return Err(rejected(TaskCommandError::Changed)),
    }
    Ok(current)
}

fn task_intent(command: &Command) -> &TaskCommand {
    let Command::Task(intent) = command else {
        unreachable!("task command stages only receive Task intents")
    };
    intent
}

/// Read the time used by task changes and notices.
fn now_ms() -> Result<i64, OperationError> {
    let elapsed = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map_err(|error| OperationError::Domain(error.into()))?;
    i64::try_from(elapsed.as_millis()).map_err(|error| OperationError::Domain(error.into()))
}

/// Preserve a rejected task target as a safe, typed command failure before committing a mutation.
fn rejected(failure: TaskCommandError) -> OperationError {
    OperationError::Stop(StopError::Rejected(CommandError::Task(failure)))
}
