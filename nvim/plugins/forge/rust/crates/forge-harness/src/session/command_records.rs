//! Retain admitted commands and their results for one live session.

pub(crate) use crate::error::CommandRecordError;
use {
  super::{
    command::{
      AdmittedPrompt, Command, CommandError, CommandId, CommandOutcome, CommandRequest,
      CommandResult, InputChange, InputId, InputRevision, TaskCommandCheckpoint,
    },
    input::{InputAction, InputUpdate},
  },
  std::{
    collections::{BTreeMap, HashMap},
    sync::{Arc, Mutex, MutexGuard},
  },
};

/// Retain one live command's progress without resolver handles.
#[derive(Clone, Debug)]
pub(crate) enum CommandState {
  /// The request is waiting to start.
  Queued { revision: u64 },
  /// The session started the command and has yet to commit its change.
  Active { revision: u64 },
  /// The task change committed and its input is waiting to reach the provider.
  InputPending { revision: u64 },
  /// The result or typed failure committed before notifying observers.
  Finished {
    revision: u64,
    outcome: Result<CommandOutcome, CommandError>,
  },
}

impl CommandState {
  /// Get the live record revision used to correlate repeated observations.
  pub(crate) fn revision(&self) -> u64 {
    match self {
      Self::Queued { revision }
      | Self::Active { revision }
      | Self::InputPending { revision }
      | Self::Finished { revision, .. } => *revision,
    }
  }

  fn next_revision(&self) -> Result<u64, CommandRecordError> {
    self
      .revision()
      .checked_add(1)
      .ok_or(CommandRecordError::RevisionExhausted)
  }
}

/// Preserve immutable intent and FIFO identity separately from command
/// progress.
#[derive(Clone, Debug)]
pub(crate) struct CommandRecord {
  /// Request whose normalized payload defines idempotency.
  pub(crate) request: Arc<CommandRequest>,
  /// Admission order within the live session.
  pub(crate) sequence: u64,
  /// Progress and result retained by the live session.
  pub(crate) state: CommandState,
}

impl CommandRecord {
  /// Check whether the session has retained a result for this command.
  pub(crate) fn is_finished(&self) -> bool {
    matches!(self.state, CommandState::Finished { .. })
  }

  /// Take the result from an owned command record.
  pub(crate) fn into_result(self) -> Option<Result<CommandResult, CommandError>> {
    let CommandState::Finished { revision, outcome } = self.state
    else {
      return None;
    };
    Some(outcome.map(|outcome| CommandResult {
      id: self.request.id.clone(),
      sequence: self.sequence,
      revision,
      outcome,
    }))
  }
}

/// Identify an admitted command without copying its intent or outcome.
pub(super) struct CommandPosition {
  /// FIFO sequence shared by duplicate admissions.
  pub(super) sequence: u64,
  /// Whether a terminal result was already committed when admission ran.
  pub(super) finished: bool,
}

#[derive(Clone, Copy, Default, PartialEq, Eq)]
pub(super) enum Admission {
  #[default]
  Open,
  Closing,
  StorageUnavailable,
}

/// Coordinate admission and retain results for one live session.
#[derive(Default)]
pub(crate) struct CommandRecords {
  records: Mutex<CommandEntries>,
}

impl CommandRecords {
  /// Get the retained request and its current state.
  pub(crate) fn lookup(&self, id: &CommandId) -> Option<CommandRecord> {
    self.lock().by_id.get(id).cloned()
  }

  /// List admitted composer prompts still waiting for their input result.
  pub(crate) fn admitted_prompts(&self) -> Result<Vec<AdmittedPrompt>, CommandRecordError> {
    let records = self.lock_admission()?;
    if records.admission != Admission::Open {
      return Ok(Vec::new());
    }
    Ok(records
      .pending_prompts
      .values()
      .map(|id| {
        let input = records.by_id[id]
          .request
          .command
          .submission()
          .expect("pending prompts are submissions");
        AdmittedPrompt {
          id: input.id.clone(),
          text: input
            .authored_draft()
            .map_or(&input.text, |draft| &draft.text)
            .clone(),
          can_steer: input.can_steer,
          joins_steer: input.steering_priority().is_some(),
        }
      })
      .collect())
  }

  /// Keep admission, sequence assignment, and inbox insertion ordered.
  pub(super) fn lock_admission(&self) -> Result<MutexGuard<'_, CommandEntries>, CommandRecordError> {
    self.records.lock().map_err(|_| CommandRecordError::IntakeUnavailable)
  }

  pub(super) fn admission(&self) -> Admission {
    self.lock().admission
  }

  /// Refuse new admissions and report whether this call closed the gate.
  pub(super) fn close_admission(&self) -> bool {
    let mut records = self.lock();
    if records.admission != Admission::Open {
      return false;
    }
    records.admission = Admission::Closing;
    true
  }

  /// Fence new admissions after an uncommitted result.
  pub(super) fn fail_admission(&self) -> bool {
    let mut records = self.lock();
    std::mem::replace(&mut records.admission, Admission::StorageUnavailable)
      != Admission::StorageUnavailable
  }

  #[cfg(test)]
  fn admit(&self, request: &Arc<CommandRequest>) -> Result<CommandPosition, CommandRecordError> {
    self.lock_admission()?.admit(request)
  }

  /// Mark the command active before starting its work.
  pub(super) fn start(&self, id: &CommandId) -> Result<(), CommandRecordError> {
    let mut records = self.lock();
    let current = records.by_id.get(id).ok_or(CommandRecordError::NotActive)?;
    if !matches!(current.state, CommandState::Queued { .. }) {
      return Err(CommandRecordError::NotActive);
    }
    let state = CommandState::Active {
      revision: current.state.next_revision()?,
    };
    records.set_state(id, state);
    Ok(())
  }

  /// Preserve the first recorded result or record the outcome if still pending.
  pub(super) fn finish(
    &self,
    id: &CommandId,
    outcome: Result<CommandOutcome, CommandError>,
  ) -> Result<CommandRecord, CommandRecordError> {
    let mut records = self.lock();
    let record = records.by_id.get(id).ok_or(CommandRecordError::NotActive)?;
    if matches!(record.state, CommandState::Finished { .. }) {
      return Ok(record.clone());
    }
    let state = CommandState::Finished {
      revision: record.state.next_revision()?,
      outcome,
    };
    Ok(records.set_state(id, state).clone())
  }

  /// Stage the input result until its transaction commits. Host-generated input
  /// may have its own domain receipt and no command record.
  pub(crate) fn stage_input(
    self: &Arc<Self>,
    id: &str,
    update: &InputUpdate,
  ) -> Result<Option<PendingCommandState>, CommandRecordError> {
    let id = CommandId::new(id).map_err(|_| CommandRecordError::IdentityConflict)?;
    let records = self.lock();
    let Some(record) = records.by_id.get(&id)
    else {
      return Ok(None);
    };
    if !matches!(record.state, CommandState::Active { .. }) {
      return Err(CommandRecordError::NotActive);
    }
    let Command::Input { action, .. } = &record.request.command
    else {
      return Err(CommandRecordError::IdentityConflict);
    };
    Ok(Some(PendingCommandState {
      records: self.clone(),
      state: CommandState::Finished {
        revision: record.state.next_revision()?,
        outcome: input_outcome(action, update),
      },
      id,
    }))
  }

  /// Stage a task command's result, or its checkpoint while the input waits to
  /// be sent.
  pub(crate) fn stage_checkpoint(
    self: &Arc<Self>,
    id: &CommandId,
    checkpoint: &TaskCommandCheckpoint,
  ) -> Result<PendingCommandState, CommandRecordError> {
    let revision = self.lock().uncommitted_command(id)?.state.next_revision()?;
    let state = match checkpoint {
      TaskCommandCheckpoint::Finished { outcome } => CommandState::Finished {
        revision,
        outcome: Ok(CommandOutcome::Task(outcome.as_ref().clone())),
      },
      TaskCommandCheckpoint::InputPending { .. } => CommandState::InputPending { revision },
    };
    Ok(PendingCommandState {
      records: self.clone(),
      id: id.clone(),
      state,
    })
  }

  fn lock(&self) -> MutexGuard<'_, CommandEntries> {
    self
      .records
      .lock()
      .unwrap_or_else(std::sync::PoisonError::into_inner)
  }
}

/// Hold a command update until its transaction commits.
pub(crate) struct PendingCommandState {
  records: Arc<CommandRecords>,
  id: CommandId,
  state: CommandState,
}

impl PendingCommandState {
  /// Publish progress to the session that staged it after the transaction
  /// commits.
  pub(crate) fn publish(self) {
    self.records.lock().set_state(&self.id, self.state);
  }
}

#[derive(Default)]
pub(super) struct CommandEntries {
  pub(super) admission: Admission,
  sequence: u64,
  by_id: HashMap<CommandId, CommandRecord>,
  pending_prompts: BTreeMap<u64, CommandId>,
}

impl CommandEntries {
  /// Assign a sequence or certify a retry of the same immutable request.
  pub(super) fn admit(
    &mut self,
    request: &Arc<CommandRequest>,
  ) -> Result<CommandPosition, CommandRecordError> {
    if let Some(previous) = self.by_id.get(&request.id) {
      // Live retries include authored text and model selection omitted from
      // the stored representation.
      if &previous.request != request {
        return Err(CommandRecordError::IdentityConflict);
      }
      return Ok(CommandPosition {
        sequence: previous.sequence,
        finished: previous.is_finished(),
      });
    }
    let sequence = self
      .sequence
      .checked_add(1)
      .ok_or(CommandRecordError::RevisionExhausted)?;
    if request.command.is_prompt() {
      self.pending_prompts.insert(sequence, request.id.clone());
    }
    self.sequence = sequence;
    self.by_id.insert(request.id.clone(), CommandRecord {
      request: request.clone(),
      sequence,
      state: CommandState::Queued { revision: 1 },
    });
    Ok(CommandPosition {
      sequence,
      finished: false,
    })
  }

  fn set_state(&mut self, id: &CommandId, state: CommandState) -> &CommandRecord {
    let record = self
      .by_id
      .get_mut(id)
      .expect("admitted commands keep their request");
    if matches!(state, CommandState::Finished { .. }) {
      self.pending_prompts.remove(&record.sequence);
    }
    record.state = state;
    record
  }

  fn uncommitted_command(&self, id: &CommandId) -> Result<&CommandRecord, CommandRecordError> {
    self
      .by_id
      .get(id)
      .filter(|record| matches!(record.state, CommandState::Active { .. }))
      .ok_or(CommandRecordError::NotActive)
  }
}

/// Read the accepted input change or typed rejection from its queue update.
pub(crate) fn input_outcome(
  action: &InputAction,
  update: &InputUpdate,
) -> Result<CommandOutcome, CommandError> {
  if let Some(error) = update.error_code {
    return Err(CommandError::Input(error));
  }
  let changed = |id: &InputId| {
    let message = update
      .upsert
      .iter()
      .find(|message| &message.id == id)
      .expect("a committed input mutation retains the selected input's result revision");
    InputRevision::from(message)
  };
  let submitted = |id: &InputId| {
    let input = if update.upsert.is_empty()
      && let Some(snapshot) = &update.snapshot
    {
      // A retry reads the admitted message at the current queue revision.
      let revision = snapshot
        .messages
        .iter()
        .find(|message| &message.id == id)
        .map_or(snapshot.revision, |message| message.revision);
      InputRevision {
        id: id.clone(),
        revision,
      }
    }
    else {
      changed(id)
    };
    InputChange::Submitted { input }
  };
  let change = match action {
    InputAction::Submit { message } => submitted(&message.id),
    InputAction::Compact { id } => submitted(id),
    InputAction::Retry { id, .. } if update.removed.iter().any(|key| key == id.as_str()) => {
      InputChange::AlreadyAccepted { input: id.clone() }
    },
    InputAction::Retry { id, .. } => InputChange::RetryEligible { input: changed(id) },
    InputAction::Resume => InputChange::Resumed,
    InputAction::Reserve {
      id, reservation, ..
    } => InputChange::EditBegun {
      input: changed(id),
      edit: reservation.clone(),
    },
    InputAction::Commit { edits, .. } => InputChange::Edited {
      inputs: edits
        .iter()
        .map(|edit| {
          if update.removed.iter().any(|id| id == edit.id.as_str()) {
            super::command::InputEditResult::Removed(edit.id.clone())
          }
          else {
            super::command::InputEditResult::Updated(changed(&edit.id))
          }
        })
        .collect(),
    },
    InputAction::Release { reservation, .. } => InputChange::EditCancelled {
      edit: reservation.clone(),
    },
    InputAction::Remove { id, .. } => InputChange::Removed { input: id.clone() },
  };
  Ok(CommandOutcome::Input {
    queue_revision: update.revision,
    change,
  })
}

#[cfg(test)]
mod tests {
  use {
    super::*,
    crate::session::input::{
      InputAction, InputKind, InputMessage, InputOperation, SessionInputQueue,
    },
  };

  /// Open the input queue with the session's shared command records.
  fn input_queue(
    root: &std::path::Path,
    commands: Arc<CommandRecords>,
  ) -> crate::error::Result<SessionInputQueue> {
    super::persist_test_session(root, "session")?;
    let submissions = crate::session::provider::submission::SubmissionStore::open(root)?;
    SessionInputQueue::open(
      crate::history::writer::HistoryWriter::for_root(root)?,
      "session",
      false,
      &submissions,
      root,
      commands,
      Arc::default(),
    )
  }

  /// Create a queued prompt awaiting its first send.
  fn operation() -> crate::error::Result<InputOperation> {
    Ok(InputOperation {
      id: "submit-command".into(),
      pause_revision: 0,
      after_pause: None,
      action: InputAction::Submit {
        message: Box::new(InputMessage::queued(crate::session::input::InputDraft {
          id: InputId::new("input")?,
          text: "retained input".into(),
          kind: InputKind::User,
          attachments: Vec::new(),
          config: None,
          can_steer: false,
        })),
      },
    })
  }

  /// Keep a rolled-back input write from publishing a command result. The
  /// public queue closes intake after the failure and cannot report the active
  /// revision.
  #[test]
  fn input_and_command_result_commit_together() -> crate::error::Result<()> {
    let root = tempfile::tempdir()?;
    let commands = Arc::<CommandRecords>::default();
    let input = input_queue(root.path(), commands.clone())?;
    let operation = operation()?;
    let request = Arc::new(CommandRequest::from_input(operation.clone(), None)?);
    let admitted = commands.admit(&request)?;
    assert_eq!(admitted.sequence, 1);
    assert!(!admitted.finished);
    let mut conflicting = Arc::clone(&request);
    let Command::Input {
      action: InputAction::Submit { message },
      ..
    } = &mut Arc::make_mut(&mut conflicting).command
    else {
      panic!("submission fixture changed")
    };
    message.text.push_str(" changed");
    assert!(matches!(
      commands.admit(&conflicting),
      Err(CommandRecordError::IdentityConflict)
    ));
    commands.start(&request.id)?;

    let database = crate::history::test::raw_connection(root.path())?;
    database.execute_batch({
      "CREATE TRIGGER refuse_input_commit BEFORE INSERT ON prompt
             BEGIN SELECT RAISE(ABORT, 'fixture input commit refused'); END;"
    })?;
    let error = input
      .apply(operation.clone())
      .expect_err("input commit should be refused");
    assert!(format!("{error:#}").contains("fixture input commit refused"));
    assert!(matches!(commands.lookup(&request.id).unwrap().state, CommandState::Active {
      revision: 2,
      ..
    }));
    assert!(input.snapshot()?.messages.is_empty());
    database.execute_batch("DROP TRIGGER refuse_input_commit")?;

    let update = input.apply(operation.clone())?;
    let submitted = update.upsert.first().unwrap();
    let record = commands.lookup(&request.id).unwrap();
    let result = record.into_result().unwrap().unwrap();
    assert!(matches!(
        result.outcome,
        CommandOutcome::Input {
            change: InputChange::Submitted {
                input: InputRevision { revision, .. }
            },
            ..
        } if revision == submitted.revision
    ));
    assert_eq!(result.revision, 3);
    let replay = commands.admit(&request)?;
    assert_eq!(replay.sequence, admitted.sequence);
    assert!(replay.finished);

    // Reopening forgets the live command result and keeps the accepted input.
    let next = Arc::<CommandRecords>::default();
    assert!(!next.admit(&request)?.finished);
    next.start(&request.id)?;
    let input = input_queue(root.path(), next)?;
    assert!(input.apply(operation)?.error.is_none());
    assert_eq!(input.snapshot()?.messages.len(), 1);
    Ok(())
  }

  /// An old write must update its original session even if a replacement has
  /// started a request with the same ID. The session lease excludes this
  /// interleaving at the public API.
  #[test]
  fn late_result_does_not_resolve_the_replacement_session() -> crate::error::Result<()> {
    let previous = Arc::<CommandRecords>::default();
    let request = Arc::new(CommandRequest::from_input(operation()?, None)?);
    previous.admit(&request)?;
    previous.start(&request.id)?;
    let update = InputUpdate {
      error_code: Some(crate::session::input::InputRejectedError::AlreadyQueued),
      ..Default::default()
    };
    let result = previous.stage_input(request.id.as_str(), &update)?.unwrap();

    let replacement = Arc::<CommandRecords>::default();
    replacement.admit(&request)?;
    replacement.start(&request.id)?;
    result.publish();

    assert!(
      previous
        .lookup(&request.id)
        .unwrap()
        .into_result()
        .unwrap()
        .is_err()
    );
    assert!(
      replacement
        .lookup(&request.id)
        .unwrap()
        .into_result()
        .is_none()
    );
    Ok(())
  }

  /// Keep task checkpoint staging distinct from final input completion. The
  /// queue serializes these steps, so callers cannot attempt a second stage.
  #[test]
  fn task_checkpoint_can_stage_only_once() -> crate::error::Result<()> {
    use crate::{
      session::command::{NewTask, TaskCommand, TaskCommandOutcome},
      task::{Task, TaskInputId},
    };

    let commands = Arc::<CommandRecords>::default();
    let request = Arc::new(CommandRequest {
      id: CommandId::new("catalog-goal")?,
      command: Command::Task(TaskCommand::StartGoal(NewTask::new("Catalog the seeds.".into())?)),
    });
    let task = Task::goal("Catalog the seeds.".into(), Default::default(), 1).selection();
    let input = TaskInputId::fresh();
    let checkpoint = TaskCommandCheckpoint::InputPending {
      task: task.clone(),
      input: input.clone(),
    };
    commands.admit(&request)?;
    assert!(matches!(
      commands.stage_checkpoint(&request.id, &checkpoint),
      Err(CommandRecordError::NotActive)
    ));
    commands.start(&request.id)?;
    commands.stage_checkpoint(&request.id, &checkpoint)?.publish();
    assert!(matches!(
      commands.stage_checkpoint(&request.id, &checkpoint),
      Err(CommandRecordError::NotActive)
    ));
    let receipt = commands
      .finish(
        &request.id,
        Ok(CommandOutcome::Task(TaskCommandOutcome::Scheduled { task, input })),
      )?
      .into_result()
      .unwrap()?;
    assert_eq!(receipt.revision, 4);
    assert!(commands.admit(&request)?.finished);
    Ok(())
  }
}

/// Save the shared input fixture session when it does not already exist.
#[cfg(test)]
pub(crate) fn persist_test_session(root: &std::path::Path, id: &str) -> crate::error::Result<()> {
  let mut store = crate::history::writer::HistoryWriter::lease_for(root)?;
  if store.load_session(id)?.is_some() {
    return Ok(());
  }
  let session = crate::session::SessionDetails {
    id: id.into(),
    primary_agent_id: forge_provider_api::identity::primary_agent_id(id),
    name: "Core evidence fixture".into(),
    workspace: "workspace".into(),
    provider: "mock".into(),
    created_at_ms: 0,
    updated_at_ms: 0,
    aside: None,
    purpose: Default::default(),
    provider_session_id: None,
    provider_checkpoint_id: None,
    settings: crate::session::EffectiveSettings {
      model: "mock".into(),
      approval_mode: crate::session::ApprovalMode::Ask,
      git_checkpoints_disabled: false,
      model_label: None,
      provider_label: String::new(),
      resolved_model: None,
      effort: String::new(),
      plan_executor: Default::default(),
      approval_timeout: Default::default(),
      tool_timeout: Default::default(),
      context_window: None,
      service_tier: Default::default(),
      access: Default::default(),
      shell: Default::default(),
      native_fork: false,
      native_compact: false,
    },
    lease_owner: None,
    context_usage: None,
  };
  store.save_session_details(&session)
}
