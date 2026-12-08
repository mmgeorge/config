//! Prepare input I/O independently and apply its results only in the exchange owner.

use super::services::OwnerServices;

use super::command::{Command, CommandFailure, InputCommand};
use super::queue::QueuedCommand;
use crate::input::InputUpdate;

/// Hold a command's active stage and resolver ownership in the persistent driver.
pub(super) struct InputCommandRun {
    /// Durable identity and all attached completion observers.
    pub(super) command: QueuedCommand,
    stage: InputStage,
}

impl InputCommandRun {
    /// Prepare a command only after its active revision has committed.
    pub(super) fn start(command: QueuedCommand, services: &OwnerServices) -> Self {
        let input = match &command.record.request.command {
            Command::Input(input) => input,
            Command::Agent(_)
            | Command::ContinueWorkflow(_)
            | Command::Rollback(_)
            | Command::Task(_)
            | Command::CancelExchange(_)
            | Command::CompactContext(_)
            | Command::ConfigureSession(_) => {
                unreachable!("input stages only own input commands")
            }
        };
        let stage = match input {
            InputCommand::Submit(input)
                if !input.attachments.is_empty()
                    || input
                        .authored
                        .as_ref()
                        .is_some_and(|draft| !draft.attachments.is_empty()) =>
            {
                let mut drafts = vec![input.attachments.clone()];
                if let Some(authored) = &input.authored
                    && authored.attachments != input.attachments
                {
                    drafts.push(authored.attachments.clone());
                }
                prepare_attachments(
                    services.history.clone(),
                    services.observer.session_id().to_owned(),
                    drafts,
                )
            }
            InputCommand::CommitEdit(edits)
                if edits.edits.iter().any(|edit| !edit.attachments.is_empty()) =>
            {
                prepare_attachments(
                    services.history.clone(),
                    services.observer.session_id().to_owned(),
                    edits
                        .edits
                        .iter()
                        .map(|edit| edit.attachments.clone())
                        .collect(),
                )
            }
            InputCommand::Retry(_)
            | InputCommand::Submit(_)
            | InputCommand::ResumeDelivery
            | InputCommand::BeginEdit(_)
            | InputCommand::CommitEdit(_)
            | InputCommand::CancelEdit(_)
            | InputCommand::ReleaseInput(_)
            | InputCommand::Remove(_) => InputStage::Ready(Ok(PreparedInput)),
        };
        Self { command, stage }
    }

    /// Await preparation while the owner continues reading commands and provider facts.
    pub(super) async fn next(&mut self) -> Result<PreparedInput, CommandFailure> {
        let result = match &mut self.stage {
            InputStage::Ready(_) => {
                let InputStage::Ready(result) =
                    std::mem::replace(&mut self.stage, InputStage::Consumed)
                else {
                    unreachable!("ready input stage was selected synchronously")
                };
                return result;
            }
            InputStage::Waiting(task) => task
                .await
                .unwrap_or(Err(CommandFailure::PrerequisiteFailed)),
            InputStage::Consumed => std::future::pending().await,
        };
        self.stage = InputStage::Consumed;
        result
    }
}

enum InputStage {
    Ready(Result<PreparedInput, CommandFailure>),
    Waiting(tokio::task::JoinHandle<Result<PreparedInput, CommandFailure>>),
    Consumed,
}

/// Carry preparation evidence without giving a worker input/exchange mutation authority.
pub(super) struct PreparedInput;

/// Validate the retained attachment sources without applying input or lifecycle changes.
fn prepare_attachments(
    history: crate::storage::writer::HistoryWriter,
    session_id: String,
    drafts: Vec<Vec<crate::attachment::AttachmentSelection>>,
) -> InputStage {
    InputStage::Waiting(tokio::spawn(async move {
        for attachments in drafts {
            crate::attachment::resolve_history_selections(&history, &session_id, attachments)
                .await
                .map_err(|_| CommandFailure::AttachmentUnavailable)?;
        }
        Ok(PreparedInput)
    }))
}

/// Revalidate preparation and commit input mutation in the owning update step.
pub(super) fn apply_input(
    run: &InputCommandRun,
    _prepared: PreparedInput,
    services: &OwnerServices,
) -> Result<InputUpdate, InputCommandFailure> {
    let policy = services
        .input
        .snapshot()
        .map_err(InputCommandFailure::Domain)?;
    let mut operation = run
        .command
        .record
        .request
        .input_operation(&policy)
        .map_err(InputCommandFailure::Codec)?;
    let target = match &run.command.record.request.command {
        Command::Input(InputCommand::Submit(input)) => Some(&input.target),
        _ => None,
    };
    let committed_question = target
        .map(|target| super::input_target::prepare(services, &mut operation, target))
        .transpose()?
        .unwrap_or(false);
    if committed_question {
        return Ok(InputUpdate::question_committed(operation.id, policy));
    }
    services.input.apply(operation).map_err(|error| {
        match error.downcast::<crate::input::InputRejection>() {
            Ok(rejection) => InputCommandFailure::Rejected(rejection.into()),
            Err(error) => InputCommandFailure::Domain(error),
        }
    })
}

/// Preserve typed rejections separately from storage/legacy-domain commit failures.
#[derive(Debug, thiserror::Error)]
pub(super) enum InputCommandFailure {
    /// A durable caller failure can be recorded without pretending a domain write succeeded.
    #[error(transparent)]
    Rejected(CommandFailure),
    /// Transport encoding failed before a domain write.
    #[error("input operation could not be encoded: {0}")]
    Codec(serde_json::Error),
    /// The existing domain API failed; the owner must treat its outcome as uncommitted.
    #[error("input domain commit failed: {0}")]
    Domain(#[source] anyhow::Error),
}
