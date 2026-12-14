//! Retain FIFO admission and completion waiters inside the exchange owner.

use std::collections::{HashMap, VecDeque};

use tokio::sync::oneshot;

use super::command::{
    Command, CommandId, CommandRequest, CommandResult, ExecuteCommandError, InputCommand,
    SessionConfigurationPatch,
};
use super::journal::{CommandJournal, CommandJournalError, CommandRecord};

/// Resolve one observer independently of the command's lifetime and retained result.
pub(super) type CommandReply = oneshot::Sender<Result<CommandResult, ExecuteCommandError>>;

/// Bind a stop to the driver foreground and the native invocation known at admission.
#[derive(Clone, PartialEq, Eq)]
pub(super) struct StopTarget {
    pub(super) foreground: uuid::Uuid,
    pub(super) invocation: Option<forge_provider_api::InvocationScope>,
}

/// Transfer one identified command and its admitted completion/capacity ownership together.
pub(super) struct CommandAdmission {
    pub(super) request: CommandRequest,
    pub(super) stop_target: Option<StopTarget>,
    pub(super) reply: CommandReply,
    pub(super) task_admission: Option<tokio::sync::OwnedSemaphorePermit>,
}

/// Own durable FIFO admission without launching I/O or changing exchange state.
pub(super) struct CommandQueue {
    journal: CommandJournal,
    order: VecDeque<CommandId>,
    waiting: Option<ChildWait>,
    pending: HashMap<CommandId, QueuedCommand>,
    availability: tokio::sync::watch::Sender<QueueAvailability>,
    publications: Option<std::sync::Arc<super::publication::SessionPublications>>,
}

/// Keep all resolvers in the pending map while the owner runs eligible commands in FIFO order.
struct ChildWait {
    configuration: CommandId,
    exchange: crate::provider::ExchangeId,
    activity: tokio::sync::watch::Receiver<u64>,
    held: VecDeque<CommandId>,
}

impl CommandQueue {
    pub(super) fn waiting_for_children(&self) -> bool {
        self.waiting.is_some()
    }

    pub(super) fn child_activity(&self) -> Option<tokio::sync::watch::Receiver<u64>> {
        self.waiting.as_ref().map(|wait| wait.activity.clone())
    }

    fn enqueue(&mut self, id: CommandId, command: &Command) {
        if let Some(wait) = self.waiting.as_mut()
            && !super::driver::can_pass_child_wait(command)
        {
            wait.held.push_back(id);
            return;
        }
        self.order.push_back(id);
    }

    /// Partition once when inspection yields, never while polling a streaming turn.
    pub(super) fn wait_for_children(
        &mut self,
        command: QueuedCommand,
        exchange: crate::provider::ExchangeId,
        mut activity: tokio::sync::watch::Receiver<u64>,
    ) {
        assert!(self.waiting.is_none());
        activity.mark_changed();
        let configuration = command.record.request.id.clone();
        self.pending.insert(configuration.clone(), command);
        let mut held = VecDeque::new();
        self.order.retain(|id| {
            if super::driver::can_pass_child_wait(&self.pending[id].record.request.command) {
                true
            } else {
                held.push_back(id.clone());
                false
            }
        });
        self.waiting = Some(ChildWait {
            configuration,
            exchange,
            activity,
            held,
        });
    }

    /// Subscribe before checking child state so a completion during inspection cannot be lost.
    pub(super) fn refresh_child_wait(
        &mut self,
        status: &super::transition::TurnStatus,
        children: &crate::agent::AgentCoordinator,
    ) {
        let Some(wait) = self.waiting.as_mut() else {
            return;
        };
        if let super::transition::TurnStatus::Running(scope) = status
            && scope.exchange_id == wait.exchange
        {
            if !wait.activity.has_changed().unwrap_or(true) {
                return;
            }
            wait.activity.borrow_and_update();
            if children.has_active_task(wait.exchange.as_str()) {
                return;
            }
        }
        if matches!(status, super::transition::TurnStatus::Local) {
            wait.activity.mark_changed();
            return;
        }
        // Stop still owns the uncommitted change if it arrived before this wake.
        if self.pending_stop().is_some() {
            self.waiting
                .as_mut()
                .expect("child wait")
                .activity
                .mark_changed();
            return;
        }
        self.release_child_wait();
    }

    fn release_child_wait(&mut self) {
        if let Some(wait) = self.waiting.take() {
            self.order.extend(wait.held);
            self.order
                .make_contiguous()
                .sort_unstable_by_key(|id| self.pending[id].record.sequence);
            self.order.push_front(wait.configuration);
        }
    }

    pub(super) fn interrupt_child_wait(&mut self, session: &str, step: u64) {
        if self.waiting.is_some() {
            self.release_child_wait();
            let id = self.order.pop_front().expect("resumed configuration");
            let command = self.pending.remove(&id).expect("waiting configuration");
            self.finish(
                command,
                Err(super::command::CommandFailure::Interrupted),
                session,
                step,
            );
        }
    }

    /// CommandIntake serializes sequence assignment with mailbox delivery. Once Stop
    /// reaches the owner, every earlier unapplied submit is already in this FIFO.
    pub(super) fn discard_before_stop(
        &mut self,
        stop: &CommandRecord,
        input: &crate::input::SessionInputQueue,
        session: &str,
        step: u64,
    ) {
        use super::command::{CommandOutcome, InputChange, InputControl, InputSubmissionTarget};
        let mut discarded = Vec::new();
        self.order.retain(|id| {
            let record = &self.pending[id].record;
            if record.sequence >= stop.sequence
                || matches!(&record.request.input_control, InputControl::Observed { after: Some(after), .. } if after == &stop.request.id)
            {
                return true;
            }
            let input_id = match &record.request.command {
                Command::Input(InputCommand::Submit(submission))
                    if submission.turn.is_none() && matches!(submission.target,
                        InputSubmissionTarget::Conversation | InputSubmissionTarget::StatusDiff { .. }) => &submission.id,
                Command::Input(InputCommand::Compact(input)) => input,
                _ => return true,
            };
            discarded.push((id.clone(), input_id.clone()));
            false
        });
        for (id, input_id) in discarded {
            let Some(command) = self.pending.remove(&id) else {
                break;
            };
            match input.discard_before_apply(&command.record.request, input_id.as_str()) {
                Ok(queue_revision) => self.finish(
                    command,
                    Ok(CommandOutcome::Input {
                        queue_revision,
                        change: InputChange::Removed { input: input_id },
                    }),
                    session,
                    step,
                ),
                Err(error) => self.uncommitted(
                    command,
                    CommandJournalError::InputFailure(Box::new(error)),
                    session,
                    step,
                ),
            }
        }
    }

    pub(super) fn admission_state(&self) -> tokio::sync::watch::Receiver<QueueAvailability> {
        self.availability.subscribe()
    }

    /// Release live observers after the owner can no longer report an authoritative outcome.
    pub(super) fn lose_observation(
        &mut self,
        command: &mut QueuedCommand,
        session: &str,
        step: u64,
    ) {
        tracing::warn!(session, step, "command lost observation");
        command.lose_observation();
    }

    /// Persist response-attempt evidence before publishing a result to one observer.
    fn respond(&mut self, reply: CommandReply, result: Result<CommandResult, ExecuteCommandError>) {
        let _ = reply.send(result);
    }

    /// Couple command certification to the session's required publication storage.
    pub(super) fn bind_publications(
        &mut self,
        publications: std::sync::Arc<super::publication::SessionPublications>,
    ) {
        self.publications = Some(publications);
    }
    /// Fence admission and terminate pending observers when committed output cannot be retained.
    pub(super) fn retention_failed(
        &mut self,
        session: &str,
        step: u64,
    ) {
        tracing::error!(session, step, "command retention failed");
        if matches!(
            *self.availability.borrow(),
            QueueAvailability::StorageUnavailable
        ) {
            return;
        }
        self.availability
            .send_replace(QueueAvailability::StorageUnavailable);
        self.fail_pending(ExecuteCommandError::OutcomeUncommitted);
    }
    /// Start admission with an empty command epoch.
    pub(super) fn open(root: &std::path::Path, session: &str) -> Result<Self, CommandJournalError> {
        let journal = CommandJournal::begin_owner(root, session)?;
        Ok(Self {
            journal,
            order: VecDeque::new(),
            waiting: None,
            pending: HashMap::new(),
            availability: tokio::sync::watch::channel(QueueAvailability::Open).0,
            publications: None,
        })
    }

    /// Prevent interrupted task startup from becoming an automatic readiness resend after recovery.
    pub(super) fn restore_task_delivery(
        &self,
        services: &super::services::OwnerServices,
    ) -> Result<Option<crate::input::InputUpdate>, CommandJournalError> {
        let task = services
            .tasks
            .current()
            .map_err(|error| CommandJournalError::DomainFailure(Box::new(error)))?;
        let Some(entry) = task
            .as_ref()
            .and_then(|task| task.entry.as_ref())
            .filter(|entry| entry.delivery == crate::task::TaskInputDelivery::Pending)
        else {
            return Ok(None);
        };
        if services
            .submissions
            .latest_input(services.observer.session_id(), entry.id.as_str())
            .map_err(|error| CommandJournalError::DomainFailure(Box::new(error)))?
            .is_some()
        {
            return Ok(None);
        }
        let input = services
            .input
            .snapshot()
            .map_err(|error| CommandJournalError::DomainFailure(Box::new(error)))?;
        if input.suspended
            || services
                .input
                .resumed_recovery_hold(entry.id.as_str())
                .map_err(|error| CommandJournalError::DomainFailure(Box::new(error)))?
        {
            return Ok(None);
        }
        services
            .input
            .suspend(true, Some(entry.id.as_str()))
            .map(Some)
            .map_err(|error| CommandJournalError::DomainFailure(Box::new(error)))
    }

    /// Attach to an existing command or append the live FIFO admission.
    pub(super) fn admit(
        &mut self,
        admission: CommandAdmission,
        active: Option<&mut QueuedCommand>,
        session: &str,
        step: u64,
    ) {
        let CommandAdmission {
            request,
            reply,
            task_admission,
            stop_target,
        } = admission;
        if self.storage_unavailable() {
            self.retention_failed(session, step);
            self.respond(reply, Err(ExecuteCommandError::OutcomeUncommitted));
            return;
        }
        let availability = *self.availability.borrow();
        match availability {
            QueueAvailability::Open => {}
            QueueAvailability::Closing => {
                self.respond(reply, Err(ExecuteCommandError::OwnerClosed));
                return;
            }
            QueueAvailability::StorageUnavailable => {
                self.respond(reply, Err(ExecuteCommandError::OutcomeUncommitted));
                return;
            }
        }
        match self.journal.lookup_progress(&request.id) {
            Ok((sequence, state)) => {
                let record = CommandRecord {
                    request,
                    sequence,
                    state,
                    question_continuation: None,
                };
                let id = &record.request.id;
                if let Some(outcome) = record.completion() {
                    self.respond(reply, outcome.map_err(ExecuteCommandError::Failed));
                    return;
                }
                let destination = match active {
                    Some(active) if &active.record.request.id == id => Some(active),
                    _ => self.pending.get_mut(id),
                };
                if let Some(command) = destination {
                    command.waiters.push(reply);
                    return;
                }
                if !matches!(record.state, super::journal::CommandState::Queued { .. }) {
                    self.storage_failed(CommandJournalError::NotActive, reply);
                    return;
                }
                self.enqueue(id.clone(), &record.request.command);
                let id = id.clone();
                let command = QueuedCommand {
                    child_admission: None,
                    resolved_patch: None,
                    record,
                    stop_target,
                    waiters: vec![reply],
                    admitted_at: tokio::time::Instant::now(),
                    task_admission,
                };
                self.pending.insert(id, command);
            }
            Err(error) => self.storage_failed(error, reply),
        }
    }

    /// Get the command that `start` would take next, without starting it.
    pub(super) fn next_command(&self) -> Option<&super::command::Command> {
        let id = self.order.front()?;
        self.pending
            .get(id)
            .map(|command| &command.record.request.command)
    }

    /// Find the earliest queued stop targeting a dispatch that is blocking the head.
    pub(super) fn stop_for(&self, foreground_id: uuid::Uuid) -> Option<&CommandId> {
        self.order.iter().find(|id| {
            self.pending.get(*id).is_some_and(|queued| {
                queued
                    .stop_target
                    .as_ref()
                    .is_some_and(|target| target.foreground == foreground_id)
            })
        })
    }

    /// Find a pending Stop independently of commands blocked on the current handoff.
    pub(super) fn pending_stop(&self) -> Option<&CommandId> {
        self.order.iter().find(|id| {
            self.pending.get(*id).is_some_and(|queued| {
                matches!(&queued.record.request.command, super::command::Command::CancelExchange(request) if request.steering.is_empty())
                    || matches!(&queued.record.request.command, super::command::Command::Task(super::command::TaskCommand::Pause(_)))
            })
        })
    }

    /// Start at most one queued command when the driver's update-step contract permits it.
    pub(super) fn start(
        &mut self,
        selected_stop: Option<&CommandId>,
        session: &str,
        step: u64,
    ) -> Option<QueuedCommand> {
        if self.storage_unavailable()
            || !matches!(*self.availability.borrow(), QueueAvailability::Open)
        {
            return None;
        }
        let id = match selected_stop {
            Some(selected) => {
                let position = self.order.iter().position(|id| id == selected)?;
                self.order.remove(position)?
            }
            None => self.order.pop_front()?,
        };
        let mut command = self
            .pending
            .remove(&id)
            .expect("FIFO entries retain their command and resolvers");
        if command.resolved_patch.is_some() {
            // This operation already entered Active before its first inspection.
            command.admitted_at = tokio::time::Instant::now();
            return Some(command);
        }
        match self.journal.start(&mut command.record) {
            Ok(()) => {
                command.admitted_at = tokio::time::Instant::now();
                Some(command)
            }
            Err(error) => {
                self.uncommitted(command, error, session, step);
                None
            }
        }
    }

    /// Read completion committed atomically by the input domain transaction.
    pub(super) fn committed(
        &self,
        id: &CommandId,
    ) -> Result<Option<CommandRecord>, CommandJournalError> {
        self.journal.lookup(id)
    }

    /// Commit a prerequisite failure or a previously durable idempotent domain result.
    pub(super) fn finish(
        &mut self,
        command: QueuedCommand,
        outcome: Result<super::command::CommandOutcome, super::command::CommandFailure>,
        session: &str,
        step: u64,
    ) {
        if command.record.completion().is_some() {
            return;
        }
        if self.storage_unavailable() {
            let mut command = command;
            self.lose_observation(&mut command, session, step);
            return;
        }
        match self.journal.finish(&command.record.request.id, outcome) {
            Ok(record) => {
                if record.request.command.selects_approval_only()
                    && matches!(
                        record.state,
                        super::journal::CommandState::Finished { outcome: Ok(_), .. }
                    )
                    && let Some(wait) = &self.waiting
                    && let Some(patch) = self
                        .pending
                        .get_mut(&wait.configuration)
                        .and_then(|waiting| waiting.resolved_patch.as_mut())
                {
                    patch.preserve_current_approval();
                }
                self.publish_completion(&record, session, step);
                if command.notify(record).is_err() {
                    self.retention_failed(session, step);
                }
            }
            Err(error) => self.uncommitted(command, error, session, step),
        }
    }

    /// Notify a result already committed by a domain transaction without another write.
    pub(super) fn complete(
        &mut self,
        mut command: QueuedCommand,
        record: CommandRecord,
        session: &str,
        step: u64,
    ) {
        if self.storage_unavailable() {
            self.lose_observation(&mut command, session, step);
            return;
        }
        self.publish_completion(&record, session, step);
        if command.notify(record).is_err() {
            self.retention_failed(session, step);
        };
    }

    /// Notify disconnected response observers that this exact durable result can be read once.
    fn publish_completion(
        &self,
        record: &CommandRecord,
        session: &str,
        step: u64,
    ) {
        let Some(publications) = &self.publications else {
            return;
        };
            if let Err(error) = publications.publish_batch(vec![
            forge_protocol::message::SessionEvent::new(
                session.into(),
                forge_protocol::contract::SessionEventName::CommandCompleted,
                crate::exchange::notification::Notification::Command {
                    id: record.request.id.as_str(),
                    revision: record.state.revision(),
                },
            )
            .expect("session notification is serializable"),
            ]) {
                tracing::error!(step, error = %error, command_id = record.request.id.as_str(), "command completion publication failed");
            }
    }

    /// Terminate live observation after a failed write; never require a second failing write.
    pub(super) fn uncommitted(
        &mut self,
        command: QueuedCommand,
        error: CommandJournalError,
        session: &str,
        step: u64,
    ) {
        self.availability
            .send_replace(QueueAvailability::StorageUnavailable);
        tracing::error!(session, step, %error, "command outcome could not be committed");
        let failure = ExecuteCommandError::OutcomeUncommittedWithCause(std::sync::Arc::new(error));
        command.fail_observers(failure.clone());
        self.fail_pending(failure);
    }

    /// Preserve durable queued intent and release waiters while the host shuts down.
    pub(super) fn close(&mut self, session: &str, step: u64) {
        if matches!(
            *self.availability.borrow(),
            QueueAvailability::StorageUnavailable
        ) {
            return;
        }
        self.availability.send_replace(QueueAvailability::Closing);
        self.release_child_wait();
        while let Some(id) = self.order.pop_front() {
            let command = self
                .pending
                .remove(&id)
                .expect("queued identities retain their command");
            self.finish(
                command,
                Err(super::command::CommandFailure::OwnerStopping),
                session,
                step,
            );
        }
    }

    /// Report whether a context compaction waits in the FIFO behind the active command.
    pub(super) fn has_pending_compaction(&self) -> bool {
        self.pending.values().any(|command| {
            matches!(
                command.record.request.command,
                super::command::Command::CompactContext(_)
            )
        })
    }

    /// Report runnable work without exposing mutable queue contents.
    pub(super) fn has_pending(&self) -> bool {
        matches!(*self.availability.borrow(), QueueAvailability::Open) && !self.order.is_empty()
    }

    /// Keep active resource collection running while live waiters learn storage failed.
    pub(super) fn storage_unavailable(&self) -> bool {
        matches!(
            *self.availability.borrow(),
            QueueAvailability::StorageUnavailable
        ) || self
            .publications
            .as_ref()
            .is_some_and(|publications| publications.storage_failed())
    }

    /// Close admission after a storage failure without pretending the rejected wait committed.
    fn storage_failed(
        &mut self,
        error: CommandJournalError,
        reply: CommandReply,
    ) {
        self.availability
            .send_replace(QueueAvailability::StorageUnavailable);
        let failure = ExecuteCommandError::OutcomeUncommittedWithCause(std::sync::Arc::new(error));
        self.respond(reply, Err(failure.clone()));
        self.fail_pending(failure);
    }

    /// Consume every queued resolver while retaining authoritative journal rows for recovery.
    fn fail_pending(&mut self, error: ExecuteCommandError) {
        self.order.clear();
        self.waiting = None;
        for (_, command) in self.pending.drain() {
            command.fail_observers(error.clone());
        }
    }
}

/// Retain resolvers with the exact record they observe until terminal notification.
pub(super) struct QueuedCommand {
    pub(super) child_admission: Option<crate::agent::AgentAdmissionHold>,
    /// Absolute selection retained across a child wait. Never resolve a toggle twice.
    pub(super) resolved_patch: Option<Box<SessionConfigurationPatch>>,
    /// Immutable request and its committed active revision.
    pub(super) record: CommandRecord,
    /// Monotonic active-command admission; FIFO waiting does not consume its response budget.
    pub(super) admitted_at: tokio::time::Instant,
    /// Foreground invocation selected for Stop or steering collection.
    pub(super) stop_target: Option<StopTarget>,
    /// Reserved child-task capacity acquired before this command entered its parent's FIFO.
    pub(super) task_admission: Option<tokio::sync::OwnedSemaphorePermit>,
    waiters: Vec<CommandReply>,
}

impl QueuedCommand {
    /// End live observation while retaining the command and its in-flight resource ownership.
    fn lose_observation(
        &mut self,
    ) {
        for waiter in self.waiters.drain(..) {
            let _ = waiter.send(Err(ExecuteCommandError::OutcomeUncommitted));
        }
    }
    /// Notify each attached observer after the journal proves the terminal outcome.
    fn notify(
        self,
        record: CommandRecord,
    ) -> Result<(), CommandJournalError> {
        let Some(completion) = record.completion() else {
            self.fail_observers(ExecuteCommandError::ObservationLost);
            return Err(CommandJournalError::NotActive);
        };
        for reply in self.waiters {
            let _ = reply.send(completion.clone().map_err(ExecuteCommandError::Failed));
        }
        Ok(())
    }

    /// Release observers after storage failure without retrying the unavailable journal per waiter.
    fn fail_observers(
        self,
        error: ExecuteCommandError,
    ) {
        for reply in self.waiters {
            let _ = reply.send(Err(error.clone()));
        }
    }
}

#[derive(Clone, Copy)]
pub(super) enum QueueAvailability {
    Open,
    Closing,
    StorageUnavailable,
}
