//! Retain live commands and commit their core evidence beside domain changes.

use std::{
    collections::{BTreeMap, HashMap, HashSet},
    path::{Path, PathBuf},
    sync::{Arc, Mutex, OnceLock, Weak},
};

use rusqlite::{Connection, TransactionBehavior, params};

use super::command::{
    AdmittedPrompt, Command, CommandFailure, CommandId, CommandOutcome, CommandRequest,
    CommandResult, InputChange, InputCommand, InputId, InputRevision, InputSubmissionTarget,
};
use super::core_log::{CoreCommandKind, CoreOutcome, CoreRecord, CoreTransitionKind};
use crate::storage::database::EVENT_HISTORY_ACTIVE;

/// Retain one live command's progress without resolver handles.
#[derive(Clone, Debug, serde::Serialize)]
#[serde(tag = "state", rename_all = "snake_case")]
pub(crate) enum CommandState {
    /// The owner accepted the request and has not started an effect.
    Queued { revision: u64 },
    /// The owner started the command and retains its asynchronous stage.
    Active {
        revision: u64,
        /// Task state already committed while journaled input preparation remains outstanding.
        #[serde(skip_serializing_if = "Option::is_none")]
        task_commit: Option<super::command::TaskCommandCheckpoint>,
    },
    /// The result or typed failure committed before notifying observers.
    Finished {
        revision: u64,
        outcome: Result<CommandOutcome, CommandFailure>,
    },
}

impl CommandState {
    /// Get the live record revision used to correlate repeated observations.
    pub(crate) fn revision(&self) -> u64 {
        match self {
            Self::Queued { revision }
            | Self::Active { revision, .. }
            | Self::Finished { revision, .. } => *revision,
        }
    }
}

/// Preserve immutable intent and FIFO identity separately from command progress.
#[derive(Clone, Debug)]
pub(crate) struct CommandRecord {
    /// Request whose normalized payload defines idempotency.
    pub(crate) request: CommandRequest,
    /// Admission order within the live owner.
    pub(crate) sequence: u64,
    /// Progress and result retained by the live owner.
    pub(crate) state: CommandState,
}

/// Identify an admitted command without copying its intent or outcome.
pub(super) struct CommandAdmissionReceipt {
    /// FIFO sequence shared by duplicate admissions.
    pub(super) sequence: u64,
    /// Whether a terminal result was already committed when admission ran.
    pub(super) completed: bool,
}

impl CommandRecord {
    /// Read terminal progress without manufacturing a completion from admission.
    pub(crate) fn completion(&self) -> Option<Result<CommandResult, CommandFailure>> {
        let CommandState::Finished { revision, outcome } = &self.state else {
            return None;
        };
        Some(outcome.clone().map(|outcome| CommandResult {
            id: self.request.id.clone(),
            sequence: self.sequence,
            revision: *revision,
            outcome,
        }))
    }
}

/// Distinguish durable identity conflicts from storage and schema failures.
#[derive(Debug, thiserror::Error)]
pub(crate) enum CommandJournalError {
    #[error("owner command database could not be opened")]
    Database(#[from] crate::storage::database::DatabaseError),
    /// Exchange state could not commit the active command's postcondition.
    #[error("owner domain state could not be committed")]
    DomainCommit,
    /// SQLite could not establish the requested transaction.
    #[error("owner command storage failed: {0}")]
    Storage(#[from] rusqlite::Error),
    /// A stored or outgoing record violates the typed command representation.
    #[error("owner command record could not be decoded: {0}")]
    Codec(#[from] serde_json::Error),
    /// The same identity was reused for a different immutable request.
    #[error("command identity was reused for a different intent")]
    IdentityConflict,
    /// A command or record revision exceeded its storage representation.
    #[error("owner command sequence or revision is exhausted")]
    RevisionExhausted,
    /// Input effects attempted to complete a command that was not active.
    #[error("input result has no active owner command")]
    NotActive,
    /// Session routing requires a nonempty identity.
    #[error("owner command session identity is empty")]
    InvalidSession,
    /// The input transaction failed before a durable owner result was established.
    #[error("input state and command completion could not be committed")]
    InputCommit,
    /// The metadata-only connection owner lost its synchronization invariant.
    #[error("owner core evidence storage is unavailable")]
    CoreUnavailable,
    /// A submitted draft failed caller validation before admission.
    #[error(transparent)]
    InvalidPrompt(CommandFailure),
    /// The draft could not be made recoverable before acknowledging admission.
    #[error("admitted prompt could not be saved")]
    PromptIntake(#[source] anyhow::Error),
}

type OwnerRecords = Arc<Mutex<CommandRecords>>;
type OwnerKey = (PathBuf, String);

type OwnerRegistry = Mutex<HashMap<OwnerKey, Weak<Mutex<CommandRecords>>>>;

static OWNER_RECORDS: OnceLock<OwnerRegistry> = OnceLock::new();

#[derive(Default)]
struct CommandRecords {
    sequence: u64,
    records: HashMap<CommandId, CommandRecord>,
    pending_prompts: BTreeMap<u64, CommandId>,
    staged_prompt_commands: HashSet<CommandId>,
}

impl CommandRecords {
    fn retain(&mut self, record: CommandRecord) {
        let id = record.request.id.clone();
        if matches!(&record.request.command,
            Command::Input(InputCommand::Submit(input))
                if matches!(input.target, InputSubmissionTarget::Conversation | InputSubmissionTarget::StatusDiff { .. }))
        {
            match record.state {
                CommandState::Queued { .. } => {
                    self.pending_prompts.insert(record.sequence, id.clone());
                }
                CommandState::Finished { .. } => {
                    self.pending_prompts.remove(&record.sequence);
                    self.staged_prompt_commands.remove(&id);
                }
                CommandState::Active { .. } => {}
            }
        }
        self.records.insert(id, record);
    }
}

/// Own live command state and write required core observations through the history writer.
pub(crate) struct CommandJournal {
    writer: crate::storage::writer::HistoryWriter,
    key: OwnerKey,
    records: Option<OwnerRecords>,
}

impl CommandJournal {
    /// Open the current owner epoch or establish the first one for command admission.
    pub(crate) fn open(root: &Path, session: &str) -> Result<Self, CommandJournalError> {
        Self::open_epoch(root, session, false)
    }

    /// Establish a new owner epoch with no inherited requests or outcomes.
    pub(super) fn begin_owner(root: &Path, session: &str) -> Result<Self, CommandJournalError> {
        Self::open_epoch(root, session, true)
    }

    fn open_epoch(root: &Path, session: &str, replace: bool) -> Result<Self, CommandJournalError> {
        let mut journal = Self::open_metadata(root, session)?;
        let key = journal.key.clone();
        let mut owners = owners()
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        owners.retain(|_, records| records.strong_count() != 0);
        let records = if replace {
            None
        } else {
            owners.get(&key).and_then(Weak::upgrade)
        };
        let records = records.unwrap_or_else(|| {
            let records = OwnerRecords::default();
            owners.insert(key, Arc::downgrade(&records));
            records
        });
        journal.records = Some(records);
        Ok(journal)
    }

    fn records(&self) -> Result<&Mutex<CommandRecords>, CommandJournalError> {
        self.records
            .as_deref()
            .ok_or(CommandJournalError::NotActive)
    }

    /// Borrow the history writer's connection for one journal operation.
    fn history(&self) -> Result<crate::storage::writer::ConnectionLease, CommandJournalError> {
        Ok(self
            .writer
            .connection()
            .map_err(crate::storage::database::DatabaseError::Initialization)?)
    }

    fn core_history(
        &self,
    ) -> Result<Option<crate::storage::writer::ConnectionLease>, CommandJournalError> {
        if EVENT_HISTORY_ACTIVE {
            return Ok(None);
        }
        self.history().map(Some)
    }

    /// Open core evidence access without keeping a command epoch alive.
    pub(crate) fn open_metadata(root: &Path, session: &str) -> Result<Self, CommandJournalError> {
        if session.trim().is_empty() {
            return Err(CommandJournalError::InvalidSession);
        }
        let writer = crate::storage::writer::HistoryWriter::for_root(root)
            .map_err(crate::storage::database::DatabaseError::Initialization)?;
        Ok(Self {
            writer,
            key: owner_key(root, session)?,
            records: None,
        })
    }

    /// Record owner diagnostics using the active history format's evidence sink.
    pub(crate) fn append_core(
        &mut self,
        record: CoreRecord,
    ) -> Result<Option<u64>, CommandJournalError> {
        let session = self.key.1.clone();
        if EVENT_HISTORY_ACTIVE {
            record.trace(&session);
            return Ok(None);
        }
        // The record joins whatever batch the writer commits next, so a burst of lifecycle
        // events shares one sync. The caller still waits for that commit.
        self.writer
            .commit(move |transaction| {
                Ok(append_core_record(Some(transaction), &session, &record)?)
            })
            .map_err(|error| {
                error
                    .downcast::<CommandJournalError>()
                    .unwrap_or(CommandJournalError::CoreUnavailable)
            })
    }

    /// Check whether this owner has durable host history without allocating a hidden session.
    pub(crate) fn has_durable_session(&self) -> Result<bool, CommandJournalError> {
        let connection = self.history()?;
        Ok(connection.query_row(
            "SELECT EXISTS(SELECT 1 FROM session_record WHERE id=?1)",
            [&self.key.1],
            |row| row.get(0),
        )?)
    }

    /// Read progress retained by this owner.
    pub(crate) fn lookup(
        &self,
        id: &CommandId,
    ) -> Result<Option<CommandRecord>, CommandJournalError> {
        let records = self.records.clone().or_else(|| owner_records(&self.key));
        let Some(records) = records else {
            return Ok(None);
        };
        Ok(records
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .records
            .get(id)
            .cloned())
    }

    pub(super) fn admitted_prompts(&self) -> Result<Vec<AdmittedPrompt>, CommandJournalError> {
        let records = self
            .records()?
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        Ok(records
            .pending_prompts
            .values()
            .map(|id| {
                let Command::Input(InputCommand::Submit(input)) =
                    &records.records[id].request.command
                else {
                    unreachable!("pending prompt index contains a submit")
                };
                AdmittedPrompt {
                    id: input.id.as_str().to_owned(),
                    text: input
                        .authored
                        .as_ref()
                        .map_or(&input.text, |draft| &draft.text)
                        .clone(),
                    intent: input.intent.clone(),
                    can_steer: input.intent == crate::input::InputIntent::Auto
                        && input.config.is_none()
                        && crate::input::is_user_steering_text(&input.text),
                }
            })
            .collect())
    }

    /// Commit a FIFO admission or certify an identical already-admitted request.
    pub(super) fn admit(
        &mut self,
        request: &CommandRequest,
    ) -> Result<CommandAdmissionReceipt, CommandJournalError> {
        let stage = EVENT_HISTORY_ACTIVE
            && matches!(&request.command,
            Command::Input(InputCommand::Submit(input))
                if matches!(input.target, InputSubmissionTarget::Conversation | InputSubmissionTarget::StatusDiff { .. }));
        // Take the write transaction before the command lock, as queue completion does.
        let mut connection = if stage {
            Some(self.history()?)
        } else {
            self.core_history()?
        };
        let transaction = connection
            .as_mut()
            .map(|connection| connection.transaction_with_behavior(TransactionBehavior::Immediate))
            .transpose()?;
        append_core_record(
            transaction.as_deref().and_then(core_transaction),
            &self.key.1,
            &CoreRecord::CommandReceived {
                command: request.id.clone(),
                kind: CoreCommandKind::from(&request.command),
            },
        )?;
        let mut records = self
            .records()?
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if let Some(previous) = records.records.get(&request.id) {
            if serde_json::to_vec(&previous.request)? != serde_json::to_vec(request)? {
                append_core_record(
                    transaction.as_deref().and_then(core_transaction),
                    &self.key.1,
                    &CoreRecord::CommandResponded {
                        command: request.id.clone(),
                        outcome: CoreOutcome::response(&Err(
                            super::command::ExecuteCommandError::IdentityConflict,
                        )),
                    },
                )?;
                transaction.map(rusqlite::Transaction::commit).transpose()?;
                return Err(CommandJournalError::IdentityConflict);
            }
            transaction.map(rusqlite::Transaction::commit).transpose()?;
            return Ok(CommandAdmissionReceipt {
                sequence: previous.sequence,
                completed: matches!(previous.state, CommandState::Finished { .. }),
            });
        }
        let sequence = records
            .sequence
            .checked_add(1)
            .ok_or(CommandJournalError::RevisionExhausted)?;
        let receipt = CommandAdmissionReceipt {
            sequence,
            completed: false,
        };
        let state = CommandState::Queued { revision: 1 };
        let mut staged = false;
        if stage {
            let operation = request.input_operation(&Default::default())?;
            let crate::input::InputAction::Submit { message } = operation.action else {
                unreachable!("only submitted prompts are staged");
            };
            if message.text.trim().is_empty() && message.config.is_none() {
                return Err(CommandJournalError::InvalidPrompt(
                    crate::input::InputRejection::MissingContent.into(),
                ));
            }
            staged = crate::storage::SqliteStore::stage_event_prompt(
                transaction
                    .as_deref()
                    .expect("prompt intake owns its write transaction"),
                &self.key.0,
                &self.key.1,
                &message,
            )
            .map_err(|error| {
                match error.downcast::<crate::input::InputRejection>() {
                    Ok(rejection) => CommandJournalError::InvalidPrompt(rejection.into()),
                    Err(error) => match error.downcast::<CommandFailure>() {
                        Ok(rejection) => CommandJournalError::InvalidPrompt(rejection),
                        Err(error) => CommandJournalError::PromptIntake(error),
                    },
                }
            })?;
        }
        append_core_record(
            transaction.as_deref().and_then(core_transaction),
            &self.key.1,
            &CoreRecord::CommandAdmitted {
                command: request.id.clone(),
                kind: CoreCommandKind::from(&request.command),
            },
        )?;
        transaction.map(rusqlite::Transaction::commit).transpose()?;
        if staged {
            records.staged_prompt_commands.insert(request.id.clone());
        }
        records.sequence = sequence;
        records.retain(CommandRecord {
            request: request.clone(),
            sequence,
            state,
        });
        Ok(receipt)
    }

    /// Read fresh progress for an immutable request already certified by admission.
    pub(super) fn lookup_progress(
        &self,
        id: &CommandId,
    ) -> Result<(u64, CommandState), CommandJournalError> {
        let record = self.lookup(id)?.ok_or(CommandJournalError::NotActive)?;
        Ok((record.sequence, record.state))
    }

    /// Commit active status before launching the command's first effect.
    /// Keep the queued record intact if persistence fails.
    pub(super) fn start(&mut self, record: &mut CommandRecord) -> Result<(), CommandJournalError> {
        let mut connection = self.core_history()?;
        if !matches!(record.state, CommandState::Queued { .. }) {
            return Err(CommandJournalError::NotActive);
        }
        let revision = record
            .state
            .revision()
            .checked_add(1)
            .ok_or(CommandJournalError::RevisionExhausted)?;
        let state = CommandState::Active {
            revision,
            task_commit: None,
        };
        let transaction = connection
            .as_mut()
            .map(|connection| connection.transaction_with_behavior(TransactionBehavior::Immediate))
            .transpose()?;
        append_core_record(
            transaction.as_deref(),
            &self.key.1,
            &CoreRecord::CommandStarted {
                command: record.request.id.clone(),
                revision,
            },
        )?;
        transaction.map(rusqlite::Transaction::commit).transpose()?;
        record.state = state;
        self.records()?
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .retain(record.clone());
        Ok(())
    }

    /// Commit a result for work whose domain effect was already durable or never started.
    pub(crate) fn finish(
        &mut self,
        id: &CommandId,
        outcome: Result<CommandOutcome, CommandFailure>,
    ) -> Result<CommandRecord, CommandJournalError> {
        let mut connection = self.core_history()?;
        let transaction = connection
            .as_mut()
            .map(|connection| connection.transaction_with_behavior(TransactionBehavior::Immediate))
            .transpose()?;
        let mut record = self.lookup(id)?.ok_or(CommandJournalError::NotActive)?;
        if record.completion().is_some() {
            return Ok(record);
        }
        finish_record(transaction.as_deref(), &self.key.1, &mut record, outcome)?;
        transaction.map(rusqlite::Transaction::commit).transpose()?;
        self.records()?
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .retain(record.clone());
        Ok(record)
    }
}

/// Preserve committed task evidence before resolving its command or scheduling ordinary input.
pub(crate) enum TaskCommandCommit {
    /// Commit a workflow checkpoint with its task or question-owned delivery.
    WorkflowInput {
        command: CommandId,
        task: Option<super::command::TaskSelection>,
        input: InputId,
        question: Option<Box<crate::question::QuestionContinuationInput>>,
    },
    /// Bind attachment to its captured source; a current task can complete without a lifecycle transition.
    Attachment {
        command: CommandId,
        task: super::command::TaskSelection,
        source: super::command::PlanSelection,
    },
    /// Local policy mutation and command completion are one atomic commit.
    Complete {
        command: CommandId,
        outcome: super::command::TaskCommandOutcome,
    },
    /// Task installation committed before its original input could be dispatched.
    AwaitInput {
        command: CommandId,
        task: super::command::TaskSelection,
        input: crate::task::TaskInputId,
        kind: crate::task::TaskKind,
        source: Option<super::command::PlanSourceGuard>,
    },
}

/// Install a command revision only after the enclosing SQL transaction commits.
pub(crate) struct PendingCommandState {
    owner: OwnerRecords,
    record: CommandRecord,
}

impl PendingCommandState {
    /// Make the committed revision visible to lookups and waiting observers.
    pub(crate) fn publish(self) {
        self.owner
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .retain(self.record);
    }
}

fn owners() -> &'static OwnerRegistry {
    OWNER_RECORDS.get_or_init(Mutex::default)
}

fn owner_key(root: &Path, session: &str) -> Result<OwnerKey, CommandJournalError> {
    let root = std::fs::canonicalize(root)
        .map_err(|error| crate::storage::database::DatabaseError::Initialization(error.into()))?;
    Ok((root, session.into()))
}

fn live_records(root: &Path, session: &str) -> Result<Option<OwnerRecords>, CommandJournalError> {
    let key = owner_key(root, session)?;
    Ok(owner_records(&key))
}

/// Identify a persisted intake row that this exact live command still needs to apply.
pub(crate) fn prompt_intake_is_pending(
    root: &Path,
    session: &str,
    operation: &str,
    input: &str,
) -> Result<bool, CommandJournalError> {
    let Some(owner) = live_records(root, session)? else {
        return Ok(false);
    };
    let operation = CommandId::new(operation).map_err(|_| CommandJournalError::IdentityConflict)?;
    let records = owner
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    Ok(records.staged_prompt_commands.contains(&operation)
        && matches!(&records.records[&operation].request.command,
            Command::Input(InputCommand::Submit(prompt)) if prompt.id.as_str() == input))
}

fn owner_records(key: &OwnerKey) -> Option<OwnerRecords> {
    owners()
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner)
        .get(key)
        .and_then(Weak::upgrade)
}

fn active_record(
    owner: &OwnerRecords,
    id: &CommandId,
) -> Result<CommandRecord, CommandJournalError> {
    let records = owner
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    let record = records
        .records
        .get(id)
        .ok_or(CommandJournalError::NotActive)?;
    if !matches!(
        record.state,
        CommandState::Active {
            task_commit: None,
            ..
        }
    ) {
        return Err(CommandJournalError::NotActive);
    }
    Ok(record.clone())
}

/// Validate the active command and stage its progress beside the domain commit.
pub(crate) fn commit_task_command(
    transaction: &rusqlite::Transaction<'_>,
    root: &Path,
    session: &str,
    commit: TaskCommandCommit,
) -> Result<PendingCommandState, CommandJournalError> {
    use super::command::{PlanSourceGuard, TaskCommand, TaskCommandCheckpoint, TaskCommandOutcome};
    let owner = live_records(root, session)?.ok_or(CommandJournalError::NotActive)?;
    let id = match &commit {
        TaskCommandCommit::WorkflowInput { command, .. }
        | TaskCommandCommit::Attachment { command, .. }
        | TaskCommandCommit::AwaitInput { command, .. }
        | TaskCommandCommit::Complete { command, .. } => command,
    };
    let mut record = active_record(&owner, id)?;
    match commit {
        TaskCommandCommit::WorkflowInput {
            task,
            input,
            question,
            ..
        } => {
            if !matches!(record.request.command, Command::ContinueWorkflow(_)) {
                return Err(CommandJournalError::IdentityConflict);
            }
            if let Some(question) = question {
                if task.is_some() || question.id != input {
                    return Err(CommandJournalError::IdentityConflict);
                }
                crate::question::QuestionController::reserve_explicit_continuation(
                    transaction,
                    session,
                    *question,
                )
                .map_err(|_| CommandJournalError::InputCommit)?;
            } else if task.is_none() {
                return Err(CommandJournalError::IdentityConflict);
            }
            checkpoint_task_command(
                transaction,
                session,
                &mut record,
                TaskCommandCheckpoint::WorkflowInputPending { task, input },
            )?;
        }
        TaskCommandCommit::Attachment { task, source, .. } => {
            if !matches!(&record.request.command, Command::Task(TaskCommand::AttachPlan(expected)) if expected == &source)
            {
                return Err(CommandJournalError::IdentityConflict);
            }
            let outcome = TaskCommandOutcome::Attached {
                task,
                plan: source.id().clone(),
            };
            finish_record(
                core_transaction(transaction),
                session,
                &mut record,
                Ok(CommandOutcome::Task(outcome)),
            )?;
        }
        TaskCommandCommit::AwaitInput {
            task,
            input,
            kind,
            source,
            ..
        } => {
            let accepted = match &record.request.command {
                Command::Task(intent) => intent.accepts_installation(kind, source.as_ref()),
                Command::ContinueWorkflow(request) => {
                    request.execution().is_some_and(|selection| {
                        matches!(
                            kind,
                            crate::task::TaskKind::Plan | crate::task::TaskKind::Implement
                        ) && source.as_ref()
                            == Some(&PlanSourceGuard::Working(selection.source().clone()))
                    })
                }
                _ => false,
            };
            if !accepted {
                return Err(CommandJournalError::IdentityConflict);
            }
            checkpoint_task_command(
                transaction,
                session,
                &mut record,
                TaskCommandCheckpoint::InputPending { task, input },
            )?;
        }
        TaskCommandCommit::Complete { outcome, .. } => {
            let accepted = match &record.request.command {
                Command::Task(intent) => intent.accepts_outcome(&outcome),
                Command::ContinueWorkflow(request) => match &outcome {
                    TaskCommandOutcome::AwaitingInput { source, .. }
                    | TaskCommandOutcome::ExecutionUpdated { source, .. } => request
                        .execution()
                        .is_some_and(|selection| selection.source().id() == source.id()),
                    TaskCommandOutcome::Continued { .. }
                    | TaskCommandOutcome::ContinuationReserved { .. }
                    | TaskCommandOutcome::WorkflowAwaitingInput { .. } => true,
                    _ => false,
                },
                _ => false,
            };
            if !accepted {
                return Err(CommandJournalError::IdentityConflict);
            }
            finish_record(
                core_transaction(transaction),
                session,
                &mut record,
                Ok(CommandOutcome::Task(outcome)),
            )?;
        }
    }
    Ok(PendingCommandState { owner, record })
}

fn checkpoint_task_command(
    transaction: &rusqlite::Transaction<'_>,
    session: &str,
    record: &mut CommandRecord,
    checkpoint: super::command::TaskCommandCheckpoint,
) -> Result<(), CommandJournalError> {
    let revision = record
        .state
        .revision()
        .checked_add(1)
        .ok_or(CommandJournalError::RevisionExhausted)?;
    append_core_record(
        core_transaction(transaction),
        session,
        &CoreRecord::TransitionCommitted {
            command: Some(record.request.id.clone()),
            invocation: None,
            kind: CoreTransitionKind::TaskCommitted,
            outcome: CoreOutcome::Pending,
        },
    )?;
    record.state = CommandState::Active {
        revision,
        task_commit: Some(checkpoint),
    };
    Ok(())
}

/// Stage progress beside input state. Host-generated input needs only its domain receipt.
pub(crate) fn commit_input_command(
    transaction: &rusqlite::Transaction<'_>,
    root: &Path,
    session: &str,
    id: &str,
    update: &crate::input::InputUpdate,
) -> Result<Option<PendingCommandState>, CommandJournalError> {
    let Some(owner) = live_records(root, session)? else {
        return Ok(None);
    };
    let id = CommandId::new(id.to_owned()).map_err(|_| CommandJournalError::IdentityConflict)?;
    let mut record = {
        let records = owner
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let Some(record) = records.records.get(&id) else {
            return Ok(None);
        };
        record.clone()
    };
    if !matches!(record.state, CommandState::Active { .. }) {
        return Err(CommandJournalError::NotActive);
    }
    if !matches!(record.request.command, Command::Input(_)) {
        return Err(CommandJournalError::IdentityConflict);
    }
    let outcome = input_outcome(&record.request, update);
    finish_record(core_transaction(transaction), session, &mut record, outcome)?;
    Ok(Some(PendingCommandState { owner, record }))
}

/// Normalize legacy input receipts without parsing diagnostic strings.
pub(crate) fn input_outcome(
    request: &CommandRequest,
    update: &crate::input::InputUpdate,
) -> Result<CommandOutcome, CommandFailure> {
    if let Some(error) = update.error_code {
        return Err(CommandFailure::Input(error));
    }
    if update.error.is_some() {
        return Err(CommandFailure::LegacyInputRejected);
    }
    let command = match &request.command {
        Command::Input(command) => command,
        Command::Agent(_)
        | Command::ContinueWorkflow(_)
        | Command::Rollback(_)
        | Command::Task(_)
        | Command::CancelExchange(_)
        | Command::CompactContext(_)
        | Command::ConfigureSession(_) => {
            return Err(CommandFailure::PrerequisiteFailed);
        }
    };
    let changed = |id: &InputId| {
        let message = update
            .upsert
            .iter()
            .find(|message| message.id == id.as_str())
            .expect("a committed input mutation retains the selected input's result revision");
        InputRevision {
            id: id.clone(),
            revision: message.revision,
        }
    };
    let change = match command {
        InputCommand::Submit(input) => {
            let input = if update.upsert.is_empty()
                && let Some(snapshot) = &update.snapshot
            {
                // A replay observes the committed admission at the current queue revision.
                let revision = snapshot
                    .messages
                    .iter()
                    .find(|message| message.id == input.id.as_str())
                    .map_or(snapshot.revision, |message| message.revision);
                InputRevision {
                    id: input.id.clone(),
                    revision,
                }
            } else {
                changed(&input.id)
            };
            InputChange::Submitted { input }
        }
        InputCommand::Retry(input) if update.removed.iter().any(|id| id == input.id.as_str()) => {
            InputChange::DeliveryReconciled {
                input: input.id.clone(),
            }
        }
        InputCommand::Retry(input) => InputChange::RetryEligible {
            input: changed(&input.id),
        },
        InputCommand::ResumeDelivery => InputChange::DeliveryResumed,
        InputCommand::BeginEdit(request) => InputChange::EditBegun {
            input: changed(&request.input.id),
            edit: request.edit.clone(),
        },
        InputCommand::CommitEdit(request) => InputChange::Edited {
            inputs: request
                .edits
                .iter()
                .map(|edit| {
                    if update.removed.iter().any(|id| id == edit.input.id.as_str()) {
                        super::command::InputEditResult::Removed(edit.input.id.clone())
                    } else {
                        super::command::InputEditResult::Updated(changed(&edit.input.id))
                    }
                })
                .collect(),
        },
        InputCommand::CancelEdit(edit) => InputChange::EditCancelled { edit: edit.clone() },
        InputCommand::ReleaseInput(release) => InputChange::EditCancelled {
            edit: release.edit.clone(),
        },
        InputCommand::Remove(input) => InputChange::Removed {
            input: input.id.clone(),
        },
    };
    Ok(CommandOutcome::Input {
        queue_revision: update.revision,
        change,
    })
}

/// Persist terminal progress before publishing any result or consuming its resolver.
fn finish_record(
    transaction: Option<&Connection>,
    session: &str,
    record: &mut CommandRecord,
    outcome: Result<CommandOutcome, CommandFailure>,
) -> Result<(), CommandJournalError> {
    let revision = record
        .state
        .revision()
        .checked_add(1)
        .ok_or(CommandJournalError::RevisionExhausted)?;
    let state = CommandState::Finished { revision, outcome };
    let CommandState::Finished { revision, outcome } = &state else {
        unreachable!("command completion always constructs a finished state")
    };
    let outcome = CoreOutcome::command(outcome.as_ref());
    append_core_record(
        transaction,
        session,
        &CoreRecord::CommandFinished {
            command: record.request.id.clone(),
            revision: *revision,
            outcome,
        },
    )?;
    if matches!(record.state, CommandState::Active { .. }) {
        append_core_record(
            transaction,
            session,
            &CoreRecord::OperationCompleted {
                operation: super::core_log::CoreOperation::Command {
                    command: record.request.id.clone(),
                    kind: CoreCommandKind::from(&record.request.command),
                },
                outcome,
            },
        )?;
    }
    record.state = state;
    Ok(())
}

fn core_transaction(transaction: &Connection) -> Option<&Connection> {
    (!EVENT_HISTORY_ACTIVE).then_some(transaction)
}

/// Append legacy core evidence while the caller owns its write transaction.
fn append_core_record(
    transaction: Option<&Connection>,
    session: &str,
    record: &CoreRecord,
) -> Result<Option<u64>, CommandJournalError> {
    let Some(transaction) = transaction else {
        return Ok(None);
    };
    let encoded = serde_json::to_string(record)?;
    let previous: i64 = transaction.query_row(
        "SELECT COALESCE(MAX(sequence),0) FROM owner_core_log WHERE session_id=?1",
        [session],
        |row| row.get(0),
    )?;
    let sequence = previous
        .checked_add(1)
        .ok_or(CommandJournalError::RevisionExhausted)?;
    transaction.execute(
        "INSERT INTO owner_core_log(session_id,sequence,record) VALUES(?1,?2,?3)",
        params![session, sequence, encoded],
    )?;
    u64::try_from(sequence)
        .map(Some)
        .map_err(|_| CommandJournalError::RevisionExhausted)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::input::{
        InputAction, InputIntent, InputMessage, InputOperation, InputPurpose, SessionInputQueue,
    };

    /// Read only the metadata journal so assertions cannot accidentally inspect the command payload table.
    fn core_records(journal: &CommandJournal) -> anyhow::Result<Vec<(i64, String)>> {
        let connection = journal.history()?;
        let mut statement = connection.prepare(
            "SELECT sequence,record FROM owner_core_log WHERE session_id=?1 ORDER BY sequence",
        )?;
        Ok(statement
            .query_map([&journal.key.1], |row| Ok((row.get(0)?, row.get(1)?)))?
            .collect::<Result<Vec<_>, _>>()?)
    }

    /// Legacy core persistence gates each command transition on its retained evidence.
    #[test]
    fn core_write_failure_rolls_back_command_admission_start_and_completion() -> anyhow::Result<()>
    {
        if EVENT_HISTORY_ACTIVE {
            return Ok(());
        }
        let root = tempfile::tempdir()?;
        let _input = input_queue(root.path())?;
        let mut journal = CommandJournal::open(root.path(), "session")?;
        let request = CommandRequest::from_input(operation())?;
        let reject = "CREATE TRIGGER reject_core BEFORE INSERT ON owner_core_log BEGIN SELECT RAISE(ABORT,'fixture core storage failure'); END;";
        journal.history()?.execute_batch(reject)?;
        assert!(journal.admit(&request).is_err());
        assert!(journal.lookup(&request.id)?.is_none());
        assert!(core_records(&journal)?.is_empty());
        journal
            .history()?
            .execute_batch("DROP TRIGGER reject_core")?;
        let admission = journal.admit(&request)?;
        assert!(!admission.completed);
        let mut queued = journal.lookup(&request.id)?.unwrap();
        assert_eq!(queued.sequence, admission.sequence);
        journal.history()?.execute_batch(reject)?;
        assert!(journal.start(&mut queued).is_err());
        assert!(matches!(queued.state, CommandState::Queued { revision: 1 }));
        assert!(matches!(
            journal.lookup(&request.id)?.unwrap().state,
            CommandState::Queued { revision: 1 }
        ));
        assert_eq!(core_records(&journal)?.len(), 2);
        journal
            .history()?
            .execute_batch("DROP TRIGGER reject_core")?;
        journal.start(&mut queued)?;
        assert!(matches!(
            queued.state,
            CommandState::Active { revision: 2, .. }
        ));
        journal.history()?.execute_batch(reject)?;
        assert!(
            journal
                .finish(&request.id, Err(CommandFailure::Interrupted))
                .is_err()
        );
        assert!(matches!(
            journal.lookup(&request.id)?.unwrap().state,
            CommandState::Active { revision: 2, .. }
        ));
        assert_eq!(core_records(&journal)?.len(), 3);
        journal
            .history()?
            .execute_batch("DROP TRIGGER reject_core")?;
        journal.finish(&request.id, Err(CommandFailure::Interrupted))?;
        assert_eq!(core_records(&journal)?.len(), 5);
        Ok(())
    }

    /// Create a real accepted-input journal sharing the command database.
    fn input_queue(root: &Path) -> anyhow::Result<SessionInputQueue> {
        super::super::core_log::persist_test_session(root, "session")?;
        let submissions = crate::provider::submission::SubmissionStore::open(
            root,
            std::sync::Arc::new(crate::trace::TraceStore::open(root)?),
        )?;
        SessionInputQueue::open(root, "session", &submissions, &Default::default())
    }

    /// Create caller input without native delivery evidence.
    fn operation() -> InputOperation {
        InputOperation {
            id: "submit-command".into(),
            control_revision: 0,
            after_control: None,
            action: InputAction::Submit {
                message: Box::new(InputMessage::queued(crate::input::InputDraft {
                    id: "input".into(),
                    text: "retained input".into(),
                    purpose: InputPurpose::User,
                    attachments: Vec::new(),
                    config: None,
                    intent: InputIntent::Queue,
                })),
            },
        }
    }

    #[tokio::test]
    async fn queued_input_and_steering_receive_durable_receipts_before_execution()
    -> anyhow::Result<()> {
        use super::super::command::ExecuteCommandError;
        use super::super::owner::ExchangeOwner;
        use forge_protocol::message::SessionEvent;

        let root = tempfile::tempdir()?;
        let input_queue_before = input_queue(root.path())?;
        let (owner, unpolled_driver) = ExchangeOwner::channel(root.path(), "session")?;
        let journal = CommandJournal::open(root.path(), "session")?;
        let (output, mut frames) = forge_protocol::outbound::channel();
        let mut queued = operation();
        let file = root.path().join("note.txt");
        std::fs::write(&file, "retained attachment")?;
        let attachment = crate::attachment::Attachment::import(root.path(), &file)?.selection(0)?;
        let InputAction::Submit { message } = &mut queued.action else {
            unreachable!("fixture submits a queued input");
        };
        message.attachments.push(serde_json::to_value(&attachment)?);
        let queued = CommandRequest::from_input(queued)?;
        let steer = CommandRequest::from_steering(serde_json::json!({
            "operation_id": "steer-command", "input_id": "steer", "text": "new detail"
        }))?;

        for (request, input, sequence) in [
            (&queued, "input", 1_u64),
            (&steer, "steer", 2),
            (&queued, "input", 1),
        ] {
            let mut completion =
                std::pin::pin!(owner.execute_identified(request.clone(), output.clone()));
            assert!(futures_util::poll!(completion.as_mut()).is_pending());
            let receipt: SessionEvent = serde_json::from_slice(frames.try_recv()?.bytes())?;
            assert_eq!(receipt.session_id, "session");
            assert_eq!(receipt.event, "input_received");
            assert_eq!(
                receipt.payload,
                serde_json::json!({
                    "operation_id": request.id.as_str(), "id": input, "sequence": sequence
                })
            );
            let retained = journal.lookup(&request.id)?.unwrap();
            assert_eq!(retained.sequence, sequence);
            assert!(matches!(retained.state, CommandState::Queued { .. }));
        }
        let conflict = CommandRequest::from_steering(serde_json::json!({
            "operation_id": "steer-command", "input_id": "steer", "text": "different text"
        }))?;
        assert!(matches!(
            owner.execute_identified(conflict, output).await,
            Err(ExecuteCommandError::IdentityConflict)
        ));
        assert!(frames.try_recv().is_err());
        assert!(input_queue_before.snapshot()?.messages.is_empty());
        if EVENT_HISTORY_ACTIVE {
            drop(unpolled_driver);
            drop(owner);
            drop(journal);
            drop(input_queue_before);
            let reopened = input_queue(root.path())?.snapshot()?;
            assert!(reopened.suspended);
            assert_eq!(reopened.messages.len(), 2);
            let queued = reopened
                .messages
                .iter()
                .find(|message| message.id == "input")
                .unwrap();
            assert_eq!(queued.text, "retained input");
            assert_eq!(queued.intent, InputIntent::Queue);
            assert_eq!(queued.attachments, [serde_json::to_value(&attachment)?]);
            let steer = reopened
                .messages
                .iter()
                .find(|message| message.id == "steer")
                .unwrap();
            assert_eq!(steer.text, "new detail");
            assert_eq!(steer.intent, InputIntent::Auto);
        }
        Ok(())
    }

    /// Commit acceptance and completion together; duplicate identity cannot change the request.
    #[test]
    fn input_acceptance_and_command_completion_share_one_commit() -> anyhow::Result<()> {
        let root = tempfile::tempdir()?;
        let input = input_queue(root.path())?;
        let mut journal = CommandJournal::open(root.path(), "session")?;
        let operation = operation();
        let request = CommandRequest::from_input(operation.clone())?;
        let admitted = journal.admit(&request)?;
        assert_eq!(admitted.sequence, 1);
        assert!(!admitted.completed);
        let mut conflicting = request.clone();
        let Command::Input(super::super::command::InputCommand::Submit(submit)) =
            &mut conflicting.command
        else {
            panic!("submission fixture changed")
        };
        submit.text.push_str(" changed");
        assert!(matches!(
            journal.admit(&conflicting),
            Err(CommandJournalError::IdentityConflict)
        ));
        let mut queued = journal.lookup(&request.id)?.unwrap();
        journal.start(&mut queued)?;

        let database = crate::storage::test::raw_connection(root.path())?;
        database.execute_batch(if EVENT_HISTORY_ACTIVE {
            "CREATE TRIGGER refuse_input_commit BEFORE UPDATE ON prompt WHEN NEW.id = 'input'
             BEGIN SELECT RAISE(ABORT, 'fixture input commit refused'); END;"
        } else {
            "CREATE TRIGGER refuse_input_commit BEFORE INSERT ON input_operation WHEN NEW.id = 'submit-command'
             BEGIN SELECT RAISE(ABORT, 'fixture input commit refused'); END;"
        })?;
        let error = input
            .apply(operation.clone())
            .expect_err("input commit should be refused");
        assert!(format!("{error:#}").contains("fixture input commit refused"));
        assert!(matches!(
            journal.lookup(&request.id)?.unwrap().state,
            CommandState::Active { revision: 2, .. }
        ));
        assert!(input.snapshot()?.messages.is_empty());
        let recovered = input_queue(root.path())?.snapshot()?;
        if EVENT_HISTORY_ACTIVE {
            assert!(recovered.suspended);
            assert_eq!(recovered.messages[0].id, "input");
        } else {
            assert!(recovered.messages.is_empty());
        }
        database.execute_batch("DROP TRIGGER refuse_input_commit")?;
        input.apply(operation)?;
        let record = journal.lookup(&request.id)?.unwrap();
        let completed = record.completion().unwrap().unwrap();
        assert!(matches!(
            completed.outcome,
            CommandOutcome::Input {
                change: InputChange::Submitted {
                    input: InputRevision { revision: 1, .. }
                },
                ..
            }
        ));
        assert_eq!(completed.revision, 3);
        let replay = journal.admit(&request)?;
        assert_eq!(replay.sequence, admitted.sequence);
        assert!(replay.completed);
        Ok(())
    }

    /// A replacement owner never inherits a previous command's identity or result.
    #[test]
    fn restart_recovery_never_replays_an_active_command() -> anyhow::Result<()> {
        let root = tempfile::tempdir()?;
        let _input = input_queue(root.path())?;
        let request = CommandRequest::from_input(operation())?;
        let mut previous = CommandJournal::begin_owner(root.path(), "session")?;
        previous.admit(&request)?;
        let mut queued = previous.lookup(&request.id)?.unwrap();
        previous.start(&mut queued)?;
        let mut journal = CommandJournal::begin_owner(root.path(), "session")?;
        assert!(journal.lookup(&request.id)?.is_none());
        previous.finish(&request.id, Err(CommandFailure::Interrupted))?;
        assert!(journal.lookup(&request.id)?.is_none());
        assert!(!journal.admit(&request)?.completed);
        Ok(())
    }

    #[test]
    fn replacement_keeps_committed_input_but_expires_its_command_result() -> anyhow::Result<()> {
        let root = tempfile::tempdir()?;
        let input = input_queue(root.path())?;
        let operation = operation();
        let request = CommandRequest::from_input(operation.clone())?;
        let mut previous = CommandJournal::begin_owner(root.path(), "session")?;
        previous.admit(&request)?;
        let mut admitted = previous.lookup(&request.id)?.unwrap();
        previous.start(&mut admitted)?;
        input.apply(operation.clone())?;
        assert!(
            previous
                .lookup(&request.id)?
                .unwrap()
                .completion()
                .is_some()
        );
        drop(input);
        drop(previous);

        let mut replacement = CommandJournal::begin_owner(root.path(), "session")?;
        assert!(replacement.lookup(&request.id)?.is_none());
        let input = input_queue(root.path())?;
        assert!(!replacement.admit(&request)?.completed);
        let mut admitted = replacement.lookup(&request.id)?.unwrap();
        replacement.start(&mut admitted)?;
        let replay = input.apply(operation)?;
        assert!(replay.error.is_none());
        assert_eq!(input.snapshot()?.messages.len(), 1);
        Ok(())
    }
}
