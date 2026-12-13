//! Prepare input I/O independently and apply its results only in the exchange owner.

use super::services::OwnerServices;

use super::command::{Command, CommandFailure, InputCommand};
use super::queue::QueuedCommand;
use crate::input::InputUpdate;
use std::collections::HashSet;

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
                prepare_attachments(services.input.workspace().to_owned(), drafts)
            }
            InputCommand::CommitEdit(edits)
                if edits.edits.iter().any(|edit| !edit.attachments.is_empty()) =>
            {
                prepare_attachments(
                    services.input.workspace().to_owned(),
                    edits
                        .edits
                        .iter()
                        .map(|edit| edit.attachments.clone())
                        .collect(),
                )
            }
            InputCommand::Retry(_)
            | InputCommand::Submit(_)
            | InputCommand::Compact(_)
            | InputCommand::ResumeDelivery
            | InputCommand::BeginEdit(_)
            | InputCommand::CommitEdit(_)
            | InputCommand::CancelEdit(_)
            | InputCommand::ReleaseInput(_)
            | InputCommand::Remove(_) => InputStage::Ready(Ok(PreparedInput::default())),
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
            InputStage::Waiting(task) => task.await.unwrap_or_else(|error| {
                Ok(PreparedInput {
                    omit_attachments: true,
                    warnings: vec![format!(
                        "Attachments not attached because preparation did not finish: {error}"
                    )],
                    ..PreparedInput::default()
                })
            }),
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
#[derive(Default)]
pub(super) struct PreparedInput {
    unavailable: HashSet<crate::attachment::AttachmentSelection>,
    omit_attachments: bool,
    pub(super) warnings: Vec<String>,
}

impl PreparedInput {
    fn retain_available(&self, attachments: &mut Vec<crate::attachment::AttachmentSelection>) {
        if self.omit_attachments {
            attachments.clear();
        } else {
            attachments.retain(|path| !self.unavailable.contains(path));
        }
    }
}

/// Validate the retained attachment sources without applying input or lifecycle changes.
fn prepare_attachments(
    workspace: std::path::PathBuf,
    drafts: Vec<Vec<crate::attachment::AttachmentSelection>>,
) -> InputStage {
    InputStage::Waiting(tokio::task::spawn_blocking(move || {
        let mut prepared = PreparedInput::default();
        let mut checked = HashSet::new();
        for path in drafts.into_iter().flatten() {
            if !checked.insert(path.clone()) {
                continue;
            }
            let result = crate::attachment::InputAttachment::select(&workspace, &path).and_then(
                |attachment| {
                    crate::attachment::prepare(
                        &attachment,
                        forge_provider_api::input::ImageAttachmentDelivery::SourcePath,
                    )
                },
            );
            if let Err(error) = result {
                prepared
                    .warnings
                    .push(format!("{} not attached: {error:#}", path.display()));
                prepared.unavailable.insert(path);
            }
        }
        Ok(prepared)
    }))
}

/// Revalidate preparation and commit input mutation in the owning update step.
pub(super) fn apply_input(
    run: &InputCommandRun,
    prepared: &PreparedInput,
    services: &OwnerServices,
) -> Result<InputUpdate, InputCommandFailure> {
    let policy = services
        .input
        .snapshot()
        .map_err(InputCommandFailure::Domain)?;
    let mut request = run.command.record.request.clone();
    match &mut request.command {
        Command::Input(InputCommand::Submit(input)) => {
            prepared.retain_available(&mut input.attachments);
            if let Some(authored) = &mut input.authored {
                prepared.retain_available(&mut authored.attachments);
            }
        }
        Command::Input(InputCommand::CommitEdit(edit)) => {
            for draft in &mut edit.edits {
                prepared.retain_available(&mut draft.attachments);
            }
        }
        _ => {}
    }
    let mut operation = request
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
