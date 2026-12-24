//! Schedule admitted commands and notify their waiters.

use std::{collections::BTreeMap, sync::Arc};

use tokio::sync::oneshot;

use super::command::{
    Command, CommandId, CommandRequest, CommandResult, ExecuteCommandError, InputControl,
};
use super::command_records::{CommandRecord, CommandRecordError, CommandRecords, CommandState};

/// Resolve one observer independently of the command's lifetime and retained result.
pub(super) type CommandReply = oneshot::Sender<Result<CommandResult, ExecuteCommandError>>;

/// Bind a stop to the driver foreground and the native invocation known at admission.
#[derive(Clone, PartialEq, Eq)]
pub(super) struct CapturedTurn {
    pub(super) foreground: uuid::Uuid,
    pub(super) invocation: Option<forge_provider_api::InvocationScope>,
}

/// Keep an admitted request with its reply channel.
pub(super) struct CommandAdmission {
    pub(super) request: Arc<CommandRequest>,
    pub(super) stop_target: Option<CapturedTurn>,
    pub(super) reply: CommandReply,
}

/// Schedule live-session commands in admission order and notify their waiters.
pub(super) struct CommandQueue {
    records: CommandRecords,
    pending: BTreeMap<u64, QueuedCommand>,
    availability: tokio::sync::watch::Sender<QueueAvailability>,
    publications: std::sync::Arc<super::publication::SessionPublications>,
}

impl CommandQueue {
    /// CommandIntake serializes sequence assignment with queue insertion. Once the session
    /// handles Stop, every earlier unapplied submit is already in this FIFO.
    pub(super) fn discard_before_stop(
        &mut self,
        stop: &QueuedCommand,
        input: &crate::session::input::SessionInputQueue,
        session: &str,
        step: u64,
    ) {
        use super::command::{CommandOutcome, InputChange};
        use super::input::{InputAction, InputKind};
        use forge_provider_api::forge::TurnKind;
        let discard = |(&sequence, command): (&u64, &QueuedCommand)| {
            let Command::Input { action, control } = &command.request.command else {
                return None;
            };
            if matches!(control, InputControl::Revision { after: Some(after), .. } if after == &stop.request.id) {
                return None;
            }
            let input_id = match action {
                InputAction::Submit { message }
                    if matches!(message.kind, InputKind::User)
                        && message.turn().is_none_or(|turn| matches!(turn.kind(), TurnKind::StatusDiff { .. })) =>
                {
                    message.id.clone()
                }
                InputAction::Compact { id } => id.clone(),
                _ => return None,
            };
            Some((sequence, input_id))
        };
        let discarded: Vec<_> = self.pending.range(..stop.sequence).filter_map(discard).collect();
        for (sequence, input_id) in discarded {
            let Some(command) = self.pending.remove(&sequence) else {
                break;
            };
            match input.discard_before_apply(&command.request, &input_id) {
                Ok(queue_revision) => self.finish(
                    command,
                    Ok(CommandOutcome::Input {
                        queue_revision,
                        change: InputChange::Removed { input: input_id },
                    }),
                    session,
                    step,
                ),
                Err(error) => self.fail_unrecorded(
                    command,
                    CommandRecordError::InputFailure(Box::new(error)),
                    session,
                    step,
                ),
            }
        }
    }

    pub(super) fn admission_state(&self) -> tokio::sync::watch::Receiver<QueueAvailability> {
        self.availability.subscribe()
    }

    /// Release live observers when the session can no longer report a result.
    pub(super) fn lose_observation(
        &mut self,
        command: &mut QueuedCommand,
        session: &str,
        step: u64,
    ) {
        tracing::warn!(session, step, "command lost observation");
        command.lose_observation();
    }

    /// Fence admission and terminate pending observers when committed output cannot be retained.
    pub(super) fn retention_failed(&mut self, session: &str, step: u64) {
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
    /// Start the FIFO with the command records shared with intake.
    pub(super) fn new(
        records: CommandRecords,
        publications: std::sync::Arc<super::publication::SessionPublications>,
    ) -> Self {
        Self {
            records,
            pending: BTreeMap::new(),
            availability: tokio::sync::watch::channel(QueueAvailability::Open).0,
            publications,
        }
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
            stop_target,
        } = admission;
        if self.storage_unavailable() {
            self.retention_failed(session, step);
            let _ = reply.send(Err(ExecuteCommandError::OutcomeUncommitted));
            return;
        }
        if matches!(*self.availability.borrow(), QueueAvailability::Closing) {
            let _ = reply.send(Err(ExecuteCommandError::SessionClosed));
            return;
        }
        let id = &request.id;
        let Some(record) = self.records.lookup(id) else {
            self.reject_missing_record(reply);
            return;
        };
        if let Some(outcome) = record.result() {
            let _ = reply.send(outcome.map_err(ExecuteCommandError::Failed));
            return;
        }
        let destination = match active {
            Some(active) if &active.request.id == id => Some(active),
            _ => self.pending.get_mut(&record.sequence),
        };
        if let Some(command) = destination {
            command.waiters.push(reply);
            return;
        }
        if !matches!(record.state, CommandState::Queued { .. }) {
            self.reject_missing_record(reply);
            return;
        }
        self.pending.insert(
            record.sequence,
            QueuedCommand {
                request: record.request,
                sequence: record.sequence,
                stop_target,
                waiters: vec![reply],
                admitted_at: tokio::time::Instant::now(),
            },
        );
    }

    /// Get the command that `start` would take next, without starting it.
    pub(super) fn next_command(&self) -> Option<&Command> {
        self.pending.first_key_value().map(|(_, command)| &command.request.command)
    }

    /// Find the earliest queued stop targeting a dispatch that is blocking the head.
    pub(super) fn stop_for(&self, foreground_id: uuid::Uuid) -> Option<u64> {
        self.pending.values().find_map(|queued| {
            queued.stop_target.as_ref()
                .filter(|target| target.foreground == foreground_id)
                .map(|_| queued.sequence)
        })
    }

    /// Find a pending Stop independently of commands blocked on the current handoff.
    pub(super) fn pending_stop(&self) -> Option<u64> {
        self.pending.values().find(|queued| {
            matches!(&queued.request.command, Command::CancelExchange(request) if request.steering.is_empty())
                || matches!(&queued.request.command, Command::Task(super::command::TaskCommand::Pause(_)))
        }).map(|queued| queued.sequence)
    }

    /// Start at most one queued command when the driver's update-step contract permits it.
    pub(super) fn start(
        &mut self,
        selected_stop: Option<u64>,
        session: &str,
        step: u64,
    ) -> Option<QueuedCommand> {
        if self.storage_unavailable()
            || !matches!(*self.availability.borrow(), QueueAvailability::Open)
        {
            return None;
        }
        let mut command = match selected_stop {
            Some(sequence) => self.pending.remove(&sequence)?,
            None => self.pending.pop_first()?.1,
        };
        match self.records.start(&command.request.id) {
            Ok(()) => {
                command.admitted_at = tokio::time::Instant::now();
                Some(command)
            }
            Err(error) => {
                self.fail_unrecorded(command, error, session, step);
                None
            }
        }
    }

    /// Read the admitted request and current progress, including any recorded result.
    pub(super) fn record(&self, id: &CommandId) -> Option<CommandRecord> {
        self.records.lookup(id)
    }

    /// Preserve a domain result already recorded or record the fallback before notifying callers.
    pub(super) fn finish(
        &mut self,
        command: QueuedCommand,
        outcome: Result<super::command::CommandOutcome, super::command::CommandError>,
        session: &str,
        step: u64,
    ) {
        if self.storage_unavailable() {
            let mut command = command;
            self.lose_observation(&mut command, session, step);
            return;
        }
        match self.records.finish(&command.request.id, outcome) {
            Ok(record) => self.notify_result(command, record, session, step),
            Err(error) => self.fail_unrecorded(command, error, session, step),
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
        self.notify_result(command, record, session, step);
    }

    /// Announce the recorded result before notifying live waiters.
    fn notify_result(
        &mut self,
        command: QueuedCommand,
        record: CommandRecord,
        session: &str,
        step: u64,
    ) {
        if let Err(error) = self.publications.publish_batch(vec![
            forge_protocol::message::SessionEvent::new(
                session.into(),
                forge_protocol::contract::SessionEventName::CommandCompleted,
                crate::session::notification::Notification::Command {
                    id: record.request.id.as_str(),
                    revision: record.state.revision(),
                },
            )
            .expect("session notification is serializable"),
        ]) {
            tracing::error!(step, error = %error, command_id = record.request.id.as_str(), "failed to publish command result");
        }
        if command.notify(record).is_err() {
            self.retention_failed(session, step);
        }
    }

    /// Terminate live observation after a failed write; never require a second failing write.
    pub(super) fn fail_unrecorded(
        &mut self,
        command: QueuedCommand,
        error: CommandRecordError,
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

    /// Release waiters while the host retires the session queue.
    pub(super) fn close(&mut self, session: &str, step: u64) {
        if matches!(
            *self.availability.borrow(),
            QueueAvailability::StorageUnavailable
        ) {
            return;
        }
        self.availability.send_replace(QueueAvailability::Closing);
        while let Some((_, command)) = self.pending.pop_first() {
            self.finish(
                command,
                Err(super::command::CommandError::SessionClosing),
                session,
                step,
            );
        }
    }

    /// Report whether a context compaction waits in the FIFO behind the active command.
    pub(super) fn has_pending_compaction(&self) -> bool {
        self.pending.values().any(|command| {
            matches!(
                command.request.command,
                super::command::Command::CompactContext(_)
            )
        })
    }

    /// Report runnable work without exposing mutable queue contents.
    pub(super) fn has_pending(&self) -> bool {
        matches!(*self.availability.borrow(), QueueAvailability::Open) && !self.pending.is_empty()
    }

    /// Keep active resource collection running while live waiters learn storage failed.
    pub(super) fn storage_unavailable(&self) -> bool {
        matches!(
            *self.availability.borrow(),
            QueueAvailability::StorageUnavailable
        ) || self.publications.retention_failed()
    }

    /// Close admission if an accepted command lost its record or active queue entry.
    fn reject_missing_record(&mut self, reply: CommandReply) {
        self.availability
            .send_replace(QueueAvailability::StorageUnavailable);
        let failure = ExecuteCommandError::OutcomeUncommittedWithCause(std::sync::Arc::new(
            CommandRecordError::NotActive,
        ));
        let _ = reply.send(Err(failure.clone()));
        self.fail_pending(failure);
    }

    /// Consume every queued resolver while retaining evidence for work that has already committed.
    fn fail_pending(&mut self, error: ExecuteCommandError) {
        for command in std::mem::take(&mut self.pending).into_values() {
            command.fail_observers(error.clone());
        }
    }
}

/// Keep the immutable request, its FIFO position, and the callers awaiting its result.
pub(super) struct QueuedCommand {
    /// Immutable request shared with the command records.
    pub(super) request: Arc<CommandRequest>,
    sequence: u64,
    /// Monotonic active-command admission; FIFO waiting does not consume its response budget.
    pub(super) admitted_at: tokio::time::Instant,
    /// Foreground invocation selected for Stop or steering collection.
    pub(super) stop_target: Option<CapturedTurn>,
    waiters: Vec<CommandReply>,
}

impl QueuedCommand {
    /// End live observation while retaining the command and its in-flight resource ownership.
    fn lose_observation(&mut self) {
        for waiter in self.waiters.drain(..) {
            let _ = waiter.send(Err(ExecuteCommandError::OutcomeUncommitted));
        }
    }
    /// Notify each attached observer after recording the result.
    fn notify(self, record: CommandRecord) -> Result<(), CommandRecordError> {
        let Some(result) = record.result() else {
            self.fail_observers(ExecuteCommandError::ReplyLost);
            return Err(CommandRecordError::NotActive);
        };
        for reply in self.waiters {
            let _ = reply.send(result.clone().map_err(ExecuteCommandError::Failed));
        }
        Ok(())
    }

    /// Release observers after storage failure without repeating the failed lookup for each waiter.
    fn fail_observers(self, error: ExecuteCommandError) {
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
