//! Apply task commands and send any input they reserve.

use std::sync::Arc;
use std::time::Duration;

use crate::session::{ExchangeEvent, PlanExecutionDecision, Session, ValidatedPlanExecution};
use forge_protocol::message::SessionEvent;
use tokio::sync::OwnedSemaphorePermit;
use tokio::task::JoinHandle;

use super::{
    command::{
        Command,
        CommandError,
        InputId,
        InputRevision,
        PlanSourceGuard,
        TaskCommand,
        TaskCommandCheckpoint,
        TaskCommandError,
        TaskCommandOutcome,
        TaskSynchronizationError,
    },
    failure::{OperationError, StopError},
    command_queue::QueuedCommand,
    services::SessionServices,
    exchange_stop::{
        CheckCollectionPolicy,
        ExchangeStop,
        StoppedWork,
        StopIntent,
        StopEvent,
        StopOutcome,
        StopProgress,
        TurnStatus,
    },
};
use crate::task::{Task, TaskPermit};

mod plan_approval;
mod task_write;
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

/// Retain one task command and its resources while its callers wait for replies.
pub(super) struct TaskCommandRun {
    pub(super) command: QueuedCommand,
    stage: TaskStage,
    checkpoint: Option<TaskCommandCheckpoint>,
    command_permit: Option<OwnedSemaphorePermit>,
    stop: Option<ExchangeStop>,
    notice_placement: Option<crate::session::timeline::TimelinePlacement>,
    /// Questions interrupted by Stop, reported if the task remains active.
    lost_questions: Vec<crate::session::questions::QuestionRecord>,
    /// The failure of this command's own turn when it ended before its handoff began.
    send_refusal: Option<String>,
}

impl TaskCommandRun {
    /// Acquire the command permit for lifecycle changes. Policy changes use the task lock.
    pub(super) fn start(command: QueuedCommand, services: &SessionServices) -> Self {
        let stage = Self::first_stage(&command, services);
        Self {
            command,
            checkpoint: None,
            command_permit: None,
            stop: None,
            notice_placement: None,
            lost_questions: Vec::new(),
            send_refusal: None,
            stage,
        }
    }

    /// Wait for the next task result while the session polls provider events.
    pub(super) async fn next(
        &mut self,
        status: TurnStatus,
        send: TaskSendGate,
    ) -> TaskCommandEvent {
        match &mut self.stage {
            TaskStage::StartLocal => TaskCommandEvent::StartLocal,
            TaskStage::LockingSession(task) => TaskCommandEvent::SessionLocked(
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
            TaskStage::StoppingForCommand(_) | TaskStage::ClosingExchange(_) => {
                TaskCommandEvent::Stop(
                    self.stop
                        .as_mut()
                        .expect("task is waiting for Stop")
                        .next(status.clone())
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
        status: TurnStatus,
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
            TaskCommandEvent::SessionLocked(result) => {
                self.command_permit = Some(result.map_err(|error| {
                    OperationError::Stop(StopError::Rejected(error))
                })?);
                self.start_command(session, services, status)
            }
            TaskCommandEvent::StartLocal => {
                self.stage = TaskStage::Consumed;
                self.start_command(session, services, status)
            }
            TaskCommandEvent::ChangeBuilt(result) => {
                self.stage = TaskStage::Saving(result?);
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
                self.update_stop(event, status, session, services)
            }
            TaskCommandEvent::Save => self.save(session, services, status),
            TaskCommandEvent::SendReady(result) => {
                if !can_send {
                    drop(result);
                    return Ok(self.failed(TaskSynchronizationError::InputUnavailable));
                }
                let permits = match result {
                    Ok(permits) => permits,
                    Err(_) => {
                        return Ok(self.failed(TaskSynchronizationError::InputUnavailable));
                    }
                };
                self.claim_input(services, permits)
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
        TaskStage::LockingSession(services.lock_command())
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
    ) -> Option<ExchangeEvent> {
        self.stop
            .as_mut()
            .and_then(ExchangeStop::take_collection_signal)
    }

    /// Close tool admission only while old invocation work is being collected or replaced.
    pub(super) fn closes_tool_admission(&self) -> bool {
        match &self.stage {
            TaskStage::LockingSession(_) | TaskStage::StartLocal => !matches!(
                &self.command.request.command,
                Command::Task(TaskCommand::SetAutoAccept(_) | TaskCommand::EditPlan(_))
            ),
            TaskStage::StoppingForCommand(_) | TaskStage::ClosingExchange(_) | TaskStage::BuildingExecution(_) => true,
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
                    .view.questions
                    .commands
                    .release_question_input(Some(input.as_str()));
                return Ok(false);
            }
            Some(TaskCommandCheckpoint::Finished { .. }) | None => return Ok(false),
        };
        let Some(current) = services.tasks.current()? else {
            return Ok(false);
        };
        if crate::task_selection::validate(committed, Some(&current)).is_err()
            || !current.status().can_request_turn()
        {
            return Ok(false);
        }
        let mut store = crate::history::writer::HistoryWriter::lease_for(&services.view.data_root)?;
        let now_ms = now_ms().map_err(|error| {
            crate::error::HarnessError::Rejected((error.diagnostic()).to_string())
        })?;
        match services.tasks.pause(&mut store, &committed.revision, now_ms) {
            Ok(_) => Ok(true),
            Err(error) if matches!(error.kind(), crate::error::HarnessError::StaleTaskError(_)) => {
                Ok(false)
            }
            Err(error) => Err(error),
        }
    }

    /// Get the selected plan for direct execution or a resume request.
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
            TaskCommandEvent::SessionLocked(_)
                | TaskCommandEvent::SendReady(_)
                | TaskCommandEvent::ChangeBuilt(_)
                | TaskCommandEvent::ExecutionBuilt(_)
        ) {
            self.stage = TaskStage::Consumed;
        }
    }

    /// Match the reserved input to the turn that will send it.
    pub(super) fn prompt_request(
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
            TaskCommandCheckpoint::Finished { .. } => {
                unreachable!("the task command finished without an input")
            }
        };
        self.stage = TaskStage::Ready(Box::new(Ok(outcome)));
    }

    /// Wake the command when its exact request loses handoff observation.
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
            || matches!(self.stage, TaskStage::LockingSession(_) | TaskStage::StartLocal)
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
                TaskStage::LockingSession(task) => task.abort(),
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
            // Once request owns the send, missing handoff requires the uncertainty/collection path.
            *deadline = tokio::time::Instant::now();
        }
    }

    fn update_stop(
        &mut self,
        event: StopEvent,
        status: TurnStatus,
        session: &mut Session,
        services: &Arc<SessionServices>,
    ) -> Result<TaskCommandProgress, OperationError> {
        let progress = self.stop.as_mut()
            .expect("task is waiting for Stop")
            .update(event, status, session, services)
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
            (TaskStage::StoppingForCommand(change), StopOutcome::Reconfigured { .. }) => {
                self.save_after_stop(change, services)?;
                Ok(TaskCommandProgress::Waiting { events, input: None })
            }
            _ => unreachable!("task Stop finished out of order"),
        }
    }

    fn save_after_stop(
        &mut self,
        change: PendingTaskCommand,
        services: &Arc<SessionServices>,
    ) -> Result<(), OperationError> {
        match change {
            PendingTaskCommand::Start(prior) => self.build_task(prior, services)?,
            PendingTaskCommand::Review(prior) => self.build_review_change(prior, services)?,
            PendingTaskCommand::Clear(permit) => self.stage = TaskStage::Saving(TaskWrite::LocalChange(permit)),
            PendingTaskCommand::Resume(permit) => {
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
        status: TurnStatus,
    ) -> Result<TaskCommandProgress, OperationError> {
        let TaskStage::Saving(change) = std::mem::replace(&mut self.stage, TaskStage::Consumed) else {
            unreachable!("save requires a task change")
        };
        let previous = match &change {
            TaskWrite::Start { prior, .. } => current_task(services, prior.as_ref())?.map(|task| task.kind()),
            _ => None,
        };
        let queue_for_next_turn = matches!(change, TaskWrite::Start { .. })
            && self.stop.is_none()
            && matches!(status, TurnStatus::Running(_));
        let committed = self.save_task_change(change, session, services)?;
        if let TaskCommandCheckpoint::Finished { outcome } = committed {
            return self.finish_without_input(*outcome, session, services);
        }
        self.stop.take();
        let command_permit = self.command_permit.take();
        services.view.input.changed.notify_one();
        self.checkpoint = Some(committed);

        if let Some(TaskCommandCheckpoint::InputPending { task, input }) = &self.checkpoint
            && queue_for_next_turn
        {
            let goal_change = services.tasks.current()
                .map_err(OperationError::Domain)?
                .filter(|current| crate::task_selection::validate(task, Some(current)).is_ok())
                .and_then(|current| input::goal_change(&current, previous));
            self.stage = TaskStage::Ready(Box::new(Ok(TaskCommandOutcome::Scheduled {
                task: task.clone(),
                input: input.clone(),
            })));
            return Ok(match (goal_change, command_permit) {
                (Some(message), Some(permit)) => TaskCommandProgress::GoalChanged {
                    message: Box::new(message),
                    permit,
                },
                _ => TaskCommandProgress::waiting(),
            });
        }
        drop(command_permit);
        self.stage = TaskStage::AcquiringSendPermits(tokio::spawn(Self::acquire_send_permits(services.clone())));
        Ok(TaskCommandProgress::waiting())
    }

    fn save_task_change(
        &mut self,
        change: TaskWrite,
        session: &mut Session,
        services: &SessionServices,
    ) -> Result<TaskCommandCheckpoint, OperationError> {
        let mut store = crate::history::writer::HistoryWriter::lease_for(&services.view.data_root)
            .map_err(|error| OperationError::Domain(error.into()))?;
        let now_ms = now_ms()?;
        let acceptance_placement = change
            .approval_notice(&store, services.view.session_id())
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
        // commit, refused or not; a command that cleared or replaced it ended it instead.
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
        services.refresh_task_notices(notice_exchanges);
        committed
    }

    async fn acquire_send_permits(services: Arc<SessionServices>) -> Result<TaskSendPermits, CommandError> {
        tokio::time::timeout(COMMAND_TIMEOUT, async {
            let command_permit = services.command_lock.clone().acquire_owned().await
                .map_err(|_| CommandError::ProviderBusy)?;
            let provider = services.provider_slot.acquire().await
                .map_err(|_| CommandError::ProviderBusy)?;
            Ok(TaskSendPermits { provider, command_permit })
        })
        .await
        .unwrap_or(Err(CommandError::ProviderBusy))
    }

    fn finish_without_input(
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
        let _control = self.command_permit.take();
        services.view.input.changed.notify_one();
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
            .unwrap_or_else(|| StoppedWork::configuration(self.command_permit));
        match self.stage {
            TaskStage::BuildingChange(job) => retained.retain_worker(job.task),
            TaskStage::BuildingExecution(job) => retained.retain_worker(job.task),
            TaskStage::LockingSession(task) => {
                retained.retain_worker(task);
            }
            TaskStage::AcquiringSendPermits(task) => {
                retained.retain_worker(task);
            }
            TaskStage::StartLocal
            | TaskStage::StoppingForCommand(_)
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
        status: TurnStatus,
    ) -> Result<TaskCommandProgress, OperationError> {
        let current = services.tasks.current().map_err(OperationError::Domain)?;
        if let Command::ContinueWorkflow(request) = &self.command.request.command {
            let request = request.clone();
            if let Some(selection) = request.execution().cloned() {
                plan_approval::validate_review_answers(&request, current.as_ref(), services)?;
                self.validate_plan_source(services)?;
                return self.approve_plan(selection, current.as_ref(), session, services, status);
            }
            let services = Arc::clone(services);
            self.stage = TaskStage::BuildingChange(TaskJob::new(tokio::task::spawn_blocking(move || {
                TaskWrite::from_answers(request, current.as_ref(), &services)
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
                return self.approve_plan(selection.clone(), current.as_ref(), session, services, status);
            }
            TaskCommand::Resume(_) => {
                return self.stop_before_command(
                    PendingTaskCommand::Resume(
                        current.as_ref().ok_or_else(|| rejected(TaskCommandError::MissingTask))?.permit(),
                    ),
                    session,
                    services,
                );
            }
            TaskCommand::RequestPlanChanges(review) | TaskCommand::CancelPlan(review) => review,
            TaskCommand::EditPlan(_) => {
                self.build_review_change(current.as_ref().map(|task| task.permit()), services)?;
                return Ok(TaskCommandProgress::waiting());
            }
            TaskCommand::AttachPlan(source) => {
                source.validate_attachment().map_err(rejected)?;
                if let Some(task) = current.as_ref()
                    && matches!(&task.workflow, crate::task::WorkflowSnapshot::Plan { plan }
                        if plan.artifact.id == source.id().as_str())
                {
                    self.stage = TaskStage::Saving(TaskWrite::OpenCurrentPlan {
                        permit: task.permit(),
                        source: source.clone(),
                    });
                    return Ok(TaskCommandProgress::waiting());
                }
                return self.start_or_collect(current.as_ref(), session, services, status);
            }
            TaskCommand::StartGoal(_) | TaskCommand::StartPlan(_)
            | TaskCommand::ForkPlan(_) | TaskCommand::Replan(_) => {
                return self.start_or_collect(current.as_ref(), session, services, status);
            }
            TaskCommand::SetAutoAccept(_) => {
                let current = current.as_ref().ok_or_else(|| rejected(TaskCommandError::MissingTask))?;
                if !matches!(current.kind(), crate::task::TaskKind::Plan | crate::task::TaskKind::Implement) {
                    return Err(rejected(TaskCommandError::InvalidPolicyTask));
                }
                self.stage = TaskStage::Saving(TaskWrite::LocalChange(current.permit()));
                return Ok(TaskCommandProgress::waiting());
            }
            TaskCommand::Clear(_) => {
                let current = current.as_ref().ok_or_else(|| rejected(TaskCommandError::MissingTask))?;
                return self.stop_before_command(PendingTaskCommand::Clear(current.permit()), session, services);
            }
            TaskCommand::Pause(_) => unreachable!("Pause commits through Stop"),
        };
        review.validate_target(current.as_ref()).map_err(rejected)?;
        let prior = current.as_ref().map(|task| task.permit());
        if current.as_ref().and_then(Task::plan_id) == Some(review.source().id().as_str()) {
            return self.stop_before_command(PendingTaskCommand::Review(prior), session, services);
        }
        self.build_review_change(prior, services)?;
        Ok(TaskCommandProgress::waiting())
    }

    fn start_or_collect(
        &mut self,
        current: Option<&Task>,
        session: &mut Session,
        services: &SessionServices,
        status: TurnStatus,
    ) -> Result<TaskCommandProgress, OperationError> {
        let prior = current.map(|task| task.permit());
        if matches!(status, TurnStatus::Running(_)) {
            self.notice_placement = session.task_notice_placement().map_err(OperationError::Domain)?;
            self.build_task(prior, services)?;
            return Ok(TaskCommandProgress::waiting());
        }
        self.stop_before_command(PendingTaskCommand::Start(prior), session, services)
    }

    fn validate_plan_source(&self, services: &SessionServices) -> Result<(), OperationError> {
        let Some(source) = self.captured_plan() else {
            return Ok(());
        };
        let store = crate::history::ReadStore::current(&services.view.data_root)
            .map_err(|_| rejected(TaskCommandError::StateUnavailable))?;
        reconcile_plan(&store, source.id().as_str(), services)?;
        store.validate_plan_source(services.view.session_id(), &source).map_err(rejected)
    }

    fn approve_plan(
        &mut self,
        selection: super::command::PlanExecutionSelection,
        current: Option<&Task>,
        session: &mut Session,
        services: &SessionServices,
        status: TurnStatus,
    ) -> Result<TaskCommandProgress, OperationError> {
        selection
            .validate_target(current)
            .map_err(rejected)?;
        let view = &services.view;
        let approval_modes = view.execution_approval_modes().map_err(OperationError::Domain)?;
        let decision = match view.plans().resolve_plan_execution(
            &selection, now_ms()?, &view.session_cache, approval_modes,
        ) {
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
                if matches!(status, TurnStatus::Idle) {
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
                        task: current.ok_or_else(|| rejected(TaskCommandError::MissingTask))?.selection(),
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
                let change = services.view
                    .plans()
                    .prepare_plan_edit(&request, current.as_ref(), now_ms)
                    .await
                    .map_err(rejected)?;
                Ok(TaskWrite::Review { prior, change: Box::new(change) })
            }),
            intent => tokio::task::spawn_blocking(move || {
                if let Some(source) = intent.plan_source() {
                    let store = crate::history::ReadStore::current(&services.view.data_root)
                        .map_err(|error| OperationError::Domain(error.into()))?;
                    store
                        .validate_plan_source(services.view.session_id(), &source)
                        .map_err(rejected)?;
                }
                let change = services.view
                    .plans()
                    .prepare_plan_review(&intent, current.as_ref(), now_ms, services.providers)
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
        let view = services.view.clone();
        let root = services.view.data_root.clone();
        let budget = services.goal_max_turns;
        let providers = services.providers;
        let now_ms = now_ms()?;
        let acceptance_id = plan_approval::receipt_id(&self.command.request.id);
        self.stage = TaskStage::BuildingExecution(TaskJob::new(tokio::task::spawn_blocking(move || {
            let store = crate::history::ReadStore::current(&root)
                .map_err(|_| TaskCommandError::StateUnavailable)?;
            let source = PlanSourceGuard::Working(selection.source().clone());
            store.validate_plan_source(view.session_id(), &source)?;
            let (task, mut records) = view
                .plans()
                .prepare_execution(
                    validated.request(),
                    budget,
                    now_ms,
                    providers,
                    &view.session_cache,
                    view.execution_approval_modes()
                        .map_err(|error| TaskCommandError::rejected_with_cause(&error))?,
                )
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
        let view = services.view.clone();
        let request = self.intent().clone();
        self.stage = TaskStage::BuildingChange(TaskJob::new(tokio::task::spawn_blocking(move || {
            let (task, source) = view.plans().new_task(&request, budget, now_ms).map_err(rejected)?;
            Ok(TaskWrite::Start { prior, task, source })
        })));
        Ok(())
    }

    /// Stop the work this command replaces before writing the task change.
    fn stop_before_command(
        &mut self,
        mutation: PendingTaskCommand,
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
            self.command_permit.take(),
        ));
        self.stage = TaskStage::StoppingForCommand(mutation);
        Ok(TaskCommandProgress::waiting())
    }

    /// Claim the committed task's original input and pass the send permits to the session.
    fn claim_input(
        &mut self,
        services: &SessionServices,
        permits: TaskSendPermits,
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
        Ok(TaskCommandProgress::SendInput {
            message: Box::new(message),
            permits,
        })
    }

    fn reconcile_source_artifacts(
        &self,
        services: &SessionServices,
    ) -> Result<(), OperationError> {
        let Some(source) = self.captured_plan() else {
            return Ok(());
        };
        let store = crate::history::ReadStore::current(&services.view.data_root)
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
    SessionLocked(Result<OwnedSemaphorePermit, CommandError>),
    ChangeBuilt(Result<TaskWrite, OperationError>),
    ExecutionBuilt(Result<Box<ExecutionUpdate>, TaskCommandError>),
    JobDeadline,
    /// Shared collection produced a fact for this active task command.
    Stop(StopEvent),
    /// Write the task change after collecting any displaced work.
    Save,
    /// The command and provider permits are ready or unavailable.
    SendReady(Result<TaskSendPermits, CommandError>),
    /// Initial request handoff did not settle within its bounded observation period.
    InputSendDeadline,
    /// A correlated handoff or input failure produced a finite command outcome.
    Ready,
}

/// Distinguish task progress, a provider send request, and a command result.
pub(super) enum TaskCommandProgress {
    /// Keep the command queued while sending changes to the editor.
    Waiting {
        events: Vec<SessionEvent>,
        input: Option<crate::session::input::InputUpdate>,
    },
    /// Start sending the claimed input before publishing the change.
    SendInput {
        message: Box<crate::session::input::InputMessage>,
        permits: TaskSendPermits,
    },
    /// Ask the provider to wrap up without acknowledging the new goal's queued input.
    GoalChanged {
        message: Box<crate::session::input::InputMessage>,
        permit: OwnedSemaphorePermit,
    },
    /// Persist the result of the command that changed the task.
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
    LockingSession(JoinHandle<Result<OwnedSemaphorePermit, CommandError>>),
    BuildingChange(TaskJob<Result<TaskWrite, OperationError>>),
    BuildingExecution(TaskJob<Result<Box<ExecutionUpdate>, TaskCommandError>>),
    StoppingForCommand(PendingTaskCommand),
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

enum PendingTaskCommand {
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

/// Hold the command and provider permits for sending task input.
pub(super) struct TaskSendPermits {
    pub(super) provider: crate::session::provider_slot::ProviderPermit,
    pub(super) command_permit: OwnedSemaphorePermit,
}

impl Session {
    /// Capture the unfinished exchange before collecting work for a task mutation.
    fn task_notice_placement(
        &self,
    ) -> crate::error::Result<Option<crate::session::timeline::TimelinePlacement>> {
        Ok(self
            .current_exchange()?
            .as_deref()
            .map(crate::session::timeline::TimelinePlacement::exchange))
    }
}

fn reconcile_plan(
    store: &crate::history::ReadStore,
    plan_id: &str,
    services: &SessionServices,
) -> Result<(), OperationError> {
    if let Some(plan) = store.load_plan(plan_id).map_err(OperationError::Domain)? {
        services.view.plan_file.reconcile_plan_artifacts(&plan).map_err(OperationError::Domain)?;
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
    crate::clock::checked_now_ms().map_err(OperationError::Domain)
}

/// Preserve a rejected task target as a safe, typed command failure before committing a mutation.
fn rejected(failure: TaskCommandError) -> OperationError {
    OperationError::Stop(StopError::Rejected(CommandError::Task(failure)))
}
