//! Check attachments off the session loop before applying an input action.

use super::SessionObserver;

use super::command::{Command, CommandError, InputSubmissionTarget};
use super::command_queue::QueuedCommand;
use crate::session::input::{InputAction, InputOperation, InputKind, InputMessage, InputUpdate};
use std::collections::HashSet;

/// Retain the queued command while its attachments are checked.
pub(super) struct InputCommandRun {
    /// Original command and every caller awaiting its result.
    pub(super) command: QueuedCommand,
    stage: AttachmentScan,
}

impl InputCommandRun {
    /// Scan attachments after the command starts.
    pub(super) fn start(command: QueuedCommand, workspace: &std::path::Path) -> Self {
        let Command::Input { action, .. } = &command.request.command else {
            unreachable!("only input commands check attachments");
        };
        let stage = scan_attachments(action, workspace);
        Self { command, stage }
    }

    /// Wait while the session handles other commands and provider events.
    pub(super) async fn next(&mut self) -> AttachmentAvailability {
        self.stage.next().await
    }
}

fn scan_attachments(action: &InputAction, workspace: &std::path::Path) -> AttachmentScan {
    let drafts = match action {
        InputAction::Submit { message } => {
            let mut drafts = vec![&message.attachments];
            if let Some(authored) = message.authored_draft()
                && authored.attachments != message.attachments
            {
                drafts.push(&authored.attachments);
            }
            drafts
        }
        InputAction::Commit { edits, .. } => edits.iter().map(|edit| &edit.attachments).collect(),
        _ => return AttachmentScan::Ready,
    };
    let paths: Vec<_> = drafts.into_iter().flatten().cloned().collect();
    if paths.is_empty() {
        return AttachmentScan::Ready;
    }
    spawn_attachment_scan(workspace.to_owned(), paths)
}

enum AttachmentScan {
    Ready,
    Waiting(tokio::task::JoinHandle<AttachmentAvailability>),
    Consumed,
}

impl AttachmentScan {
    async fn next(&mut self) -> AttachmentAvailability {
        let result = match self {
            AttachmentScan::Ready => AttachmentAvailability::default(),
            AttachmentScan::Waiting(task) => {
                task.await.unwrap_or_else(|error| AttachmentAvailability {
                    omit_attachments: true,
                    warnings: vec![format!(
                        "Attachments not attached because the attachment scan did not finish: {error}"
                    )],
                    ..AttachmentAvailability::default()
                })
            }
            AttachmentScan::Consumed => std::future::pending().await,
        };
        *self = AttachmentScan::Consumed;
        result
    }
}

/// Record unavailable paths and any warning to show alongside the input.
#[derive(Default)]
pub(super) struct AttachmentAvailability {
    unavailable: HashSet<crate::attachment::AttachmentSelection>,
    omit_attachments: bool,
    pub(super) warnings: Vec<String>,
}

impl AttachmentAvailability {
    fn apply_to(&self, action: &mut InputAction) {
        if !self.omit_attachments && self.unavailable.is_empty() {
            return;
        }
        let keep = |path: &crate::attachment::AttachmentSelection| {
            !self.omit_attachments && !self.unavailable.contains(path)
        };
        match action {
            InputAction::Submit { message } => message.retain_attachments(keep),
            InputAction::Commit { edits, .. } => {
                for edit in edits {
                    edit.attachments.retain(keep);
                }
            }
            _ => {}
        }
    }
}

/// Check draft attachments before the first prompt creates the session row.
pub(crate) async fn prepare_provisional_input(
    operation: &mut InputOperation,
    workspace: &std::path::Path,
    session: &str,
) -> crate::error::Result<Vec<forge_protocol::message::SessionEvent>> {
    let prepared = scan_attachments(&operation.action, workspace).next().await;
    prepared.apply_to(&mut operation.action);
    prepared
        .warnings
        .iter()
        .map(|warning| {
            Ok(forge_protocol::message::SessionEvent::new(
                session.to_owned(),
                forge_protocol::contract::SessionEventName::ProviderEvent,
                super::notification::ProviderDiagnostic {
                    code: None,
                    text: warning,
                    data: Some(super::notification::Severity::Warning),
                },
            )?)
        })
        .collect()
}

/// Scan retained attachment sources on a blocking worker.
fn spawn_attachment_scan(
    workspace: std::path::PathBuf,
    paths: Vec<crate::attachment::AttachmentSelection>,
) -> AttachmentScan {
    AttachmentScan::Waiting(tokio::task::spawn_blocking(move || {
        let mut prepared = AttachmentAvailability::default();
        let mut checked = HashSet::new();
        for path in paths {
            if !checked.insert(path.clone()) {
                continue;
            }
            let result = crate::attachment::InputAttachment::select(&workspace, &path)
                .map_err(crate::HarnessError::from)
                .and_then(|attachment| {
                    crate::attachment::prepare(
                        &attachment,
                        forge_provider_api::input::ImageInput::SourcePath,
                    )
                });
            if let Err(error) = result {
                prepared
                    .warnings
                    .push(format!("{} not attached: {error:#}", path.display()));
                prepared.unavailable.insert(path);
            }
        }
        prepared
    }))
}

/// Apply scanned input to the queue or the selected question.
pub(super) fn apply_input(
    run: &InputCommandRun,
    prepared: &AttachmentAvailability,
    observer: &SessionObserver,
) -> Result<InputUpdate, InputCommandError> {
    let mut operation = observer.input.command_input(&run.command.request)
        .map_err(InputCommandError::Domain)?;
    prepared.apply_to(&mut operation.action);
    if let InputAction::Submit { message } = &mut operation.action
        && matches!(message.kind, InputKind::Clarification { .. })
    {
        let snapshot = observer.input.snapshot().map_err(InputCommandError::Domain)?;
        submit_clarification(observer, &operation.id, message)?;
        return Ok(InputUpdate::question_committed(operation.id, snapshot));
    }
    observer
        .input
        .apply(operation)
        .map_err(|error| match error.into_kind() {
            crate::error::HarnessError::InputRejectedError(rejection) => {
                InputCommandError::Rejected((*rejection).into())
            }
            error => InputCommandError::Domain(error),
        })
}

fn submit_clarification(
    observer: &SessionObserver,
    operation_id: &str,
    message: &mut InputMessage,
) -> Result<(), InputCommandError> {
    let InputKind::Clarification { target } = &message.kind else {
        unreachable!("only clarification submissions target a question or plan")
    };
    let reject = || InputCommandError::Rejected(CommandError::ExchangeChanged);
    match target {
        InputSubmissionTarget::Chat | InputSubmissionTarget::StatusDiff { .. } => {
            unreachable!("ordinary submissions use the input queue")
        }
        InputSubmissionTarget::Question {
            question_id,
            revision,
        } => {
            observer
                .questions
                .apply(crate::session::questions::QuestionCommand {
                    operation_id: operation_id.to_owned(),
                    attachments: std::mem::take(&mut message.attachments),
                    question_id: question_id.clone(),
                    revision: revision.get(),
                    action: crate::session::questions::QuestionAction::Clarify {
                        text: std::mem::take(&mut message.text),
                    },
                })
                .map_err(|error| {
                    if matches!(error.kind(), crate::error::HarnessError::Rejected(_)) {
                        reject()
                    } else {
                        InputCommandError::Domain(error)
                    }
                })?;
            Ok(())
        }
        InputSubmissionTarget::Plan { .. }
        | InputSubmissionTarget::Interaction { .. }
        | InputSubmissionTarget::PlanReview { .. } => {
            let replay = observer
                .questions
                .has_clarification_operation(operation_id)
                .map_err(InputCommandError::Domain)?;
            if !replay
                && !super::input_target::is_current(
                    &observer.data_root,
                    observer.session_id(),
                    target,
                    false,
                )
                .map_err(InputCommandError::Domain)?
            {
                return Err(reject());
            }
            observer
                .questions
                .submit_targeted_clarification(operation_id, message)
                .map_err(InputCommandError::Domain)
        }
    }
}

/// Preserve typed rejections separately from storage/legacy-domain commit failures.
#[derive(Debug, thiserror::Error)]
pub(super) enum InputCommandError {
    /// A durable caller failure can be recorded without pretending a domain write succeeded.
    #[error(transparent)]
    Rejected(CommandError),
    /// The existing domain API failed; the owner must treat its outcome as uncommitted.
    #[error("input domain commit failed: {0}")]
    Domain(#[source] crate::error::HarnessError),
}
