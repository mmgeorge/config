use std::path::PathBuf;
use std::sync::Arc;
use std::time::Duration;

use crate::error::{Context, Result};
use base64::{Engine, engine::general_purpose::STANDARD};
use forge_git::command::{CommandProgress, CommandStream};
use forge_git::mutation::OperationId;
use forge_git::writer::{GitWriteAction, WriteOutcome, WriteTargetState};
use forge_protocol::message::Response;
use forge_protocol::message::{Message, RequestEvent};
use forge_protocol::outbound::MessageSender;
use serde::{Deserialize, Serialize};

#[derive(Deserialize, Serialize)]
#[serde(tag = "operation", rename_all = "snake_case", deny_unknown_fields)]
pub enum WriteRequest {
    /// Run one Git write and stream its output until it settles.
    Run {
        workspace: PathBuf,
        action: WriteAction,
    },
    /// Cancel the write named by its progress events.
    Cancel { operation_id: u64 },
}

#[derive(Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case", deny_unknown_fields)]
pub enum WriteAction {
    CreateBranch {
        name: String,
    },
    CommitEditor {
        command: String,
        #[serde(default)]
        amend: bool,
    },
    Push,
    PublishBranch {
        name: String,
        head: Option<String>,
    },
    Pull,
}

impl forge_protocol::HostRequest for WriteRequest {
    fn method(&self) -> &'static str {
        "repository.write"
    }
}

#[derive(Serialize)]
struct Progress {
    operation_id: u64,
    stream: &'static str,
    sequence: u64,
    bytes: String,
}

#[derive(Serialize)]
struct Cancellation {
    cancellation_requested: bool,
}

pub async fn request(
    repositories: &forge_git::store::RepositoryStore,
    writer: &forge_git::writer::GitWriteService,
    request: WriteRequest,
    request_id: u64,
    sink: &MessageSender,
) -> Result<Response> {
    match request {
        WriteRequest::Run { workspace, action } => {
            let repository = repositories
                .open(workspace)
                .await?
                .context("workspace is not a Git repository")?;
            let mut intent = writer
                .reserve_with_preconditions(repository, action.into_action())
                .await?;
            let operation_id = intent.operation().value();
            let sink = sink.clone();
            let runtime = tokio::runtime::Handle::current();
            intent.set_progress(Arc::new(move |progress: CommandProgress| {
                let stream = match progress.stream {
                    CommandStream::Stdout => "stdout",
                    CommandStream::Stderr => "stderr",
                };
                let message = Message::RequestEvent(RequestEvent::new(
                    request_id,
                    forge_protocol::contract::RequestEventName::RepositoryWriteProgress,
                    Progress {
                        operation_id,
                        stream,
                        sequence: progress.sequence,
                        bytes: STANDARD.encode(progress.bytes),
                    },
                )?);
                runtime.block_on(async {
                    tokio::time::timeout(Duration::from_secs(2), sink.send_wait(message))
                        .await
                        .map_err(|error| {
                            forge_git::GitError::external(
                                "Sending Git progress exceeded its bounded wait",
                                error,
                            )
                        })??;
                    Ok(())
                })
            }));
            let outcome = writer.submit(intent)?.finish().await?;
            Ok(Response::success(request_id, receipt(&outcome))?)
        }
        WriteRequest::Cancel { operation_id } => {
            repositories
                .writes
                .cancel(OperationId::from_value(operation_id)?);
            Ok(Response::success(
                request_id,
                Cancellation {
                    cancellation_requested: true,
                },
            )?)
        }
    }
}

impl WriteAction {
    fn into_action(self) -> GitWriteAction {
        match self {
            Self::CreateBranch { name } => GitWriteAction::CreateBranch { name },
            Self::CommitEditor { command, amend } => {
                GitWriteAction::CommitWithEditor { command, amend }
            }
            Self::Push => GitWriteAction::Push,
            Self::PublishBranch { name, head } => GitWriteAction::PublishBranch {
                name,
                expected_head: head,
            },
            Self::Pull => GitWriteAction::Pull,
        }
    }
}

#[derive(Serialize)]
pub(crate) struct WriteReceipt<'a> {
    operation_id: u64,
    success: bool,
    target: Vec<TargetReceipt<'a>>,
    pub(crate) settlement_diagnostic: Option<String>,
}

#[derive(Serialize)]
struct TargetReceipt<'a> {
    #[serde(rename = "completion")]
    state: &'static str,
    diagnostic: Option<&'a str>,
    exit_code: Option<i32>,
}

/// Describe each target's write result for the editor.
pub(crate) fn receipt(outcome: &WriteOutcome) -> WriteReceipt<'_> {
    let target = outcome
        .target
        .iter()
        .map(|target| TargetReceipt {
            state: match target.state {
                WriteTargetState::Completed => "completed",
                WriteTargetState::Rejected => "rejected",
                WriteTargetState::OutcomeUnknown => "outcome_unknown",
                WriteTargetState::NotStarted => "not_started",
            },
            diagnostic: target.diagnostic.as_deref(),
            exit_code: target.exit_code,
        })
        .collect();
    WriteReceipt {
        operation_id: outcome.operation.value(),
        success: outcome
            .target
            .iter()
            .all(|target| target.state == WriteTargetState::Completed),
        target,
        settlement_diagnostic: outcome.settlement_diagnostic.clone(),
    }
}
