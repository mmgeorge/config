use std::collections::BTreeMap;
use std::path::PathBuf;
use std::sync::Arc;
use std::time::Duration;

use crate::error::{Context, Result, ensure};
use base64::{Engine, engine::general_purpose::STANDARD};
use forge_git::command::{CommandProgress, CommandStream};
use forge_git::mutation::OperationId;
use forge_git::writer::{GitWriteAction, WriteTargetState, WriteOutcome};
use forge_protocol::message::Response;
use forge_protocol::message::{Message, RequestEvent};
use forge_protocol::outbound::MessageSender;
use serde::{Deserialize, Serialize};

#[derive(Deserialize, Serialize)]
#[serde(tag = "operation", rename_all = "snake_case", deny_unknown_fields)]
pub enum WriteRequest {
    Trace {
        after: Option<u64>,
    },
    Prepare {
        workspace: PathBuf,
        action: WriteAction,
    },
    Submit {
        intent: String,
    },
    Acknowledge {
        operation_id: u64,
    },
    Cancel {
        intent: Option<String>,
        operation_id: Option<u64>,
    },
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

impl forge_protocol::RpcRequest for WriteRequest {
    const METHOD: &'static str = "repository.write";
    type Response = WriteResponse;
}

/// Distinguish the response shapes for the stages of a Git write.
#[derive(Debug, Deserialize)]
#[serde(untagged)]
pub enum WriteResponse {
    Prepared { intent: String, operation_id: u64 },
    Submitted { operation_id: u64, success: bool },
    Acknowledged { acknowledged: bool },
    Cancelled { cancellation_requested: bool },
    Trace { host_id: String, trace: TracePage },
}

#[derive(Debug, Deserialize)]
pub struct TracePage {
    pub sequence: u64,
    pub dropped: u64,
    pub events: Vec<TraceEvent>,
}

#[derive(Debug, Deserialize)]
pub struct TraceEvent {
    pub sequence: u64,
    pub operation_id: u64,
    pub operation: String,
    pub phase: String,
    pub elapsed_us: u64,
    pub phase_us: u64,
    #[serde(default)]
    pub timing_us: BTreeMap<String, u128>,
    pub file_count: usize,
    pub command_count: usize,
    pub blocker_id: Option<u64>,
    pub blocker_operation: Option<String>,
    pub blocker_phase: Option<String>,
}

#[derive(Serialize)]
struct Trace<'a> {
    host_id: &'a str,
    trace: forge_git::write_queue::MutationTracePage,
}

#[derive(Serialize)]
struct Progress {
    stream: &'static str,
    sequence: u64,
    bytes: String,
}

#[derive(Serialize)]
struct Acknowledged {
    acknowledged: bool,
}

#[derive(Serialize)]
struct Cancellation {
    cancellation_requested: bool,
}

pub(crate) async fn request(
    repositories: &forge_git::store::RepositoryStore,
    writer: &forge_git::writer::GitWriteService,
    reservations: &forge_git::reservations::WriteReservations,
    request: WriteRequest,
    request_id: u64,
    sink: &MessageSender,
) -> Result<Response> {
    match request {
        WriteRequest::Trace { after } => Ok(Response::success(
            request_id,
            Trace {
                host_id: &reservations.epoch,
                trace: repositories.writes.trace(after),
            },
        )?),
        WriteRequest::Prepare { workspace, action } => {
            let intent = reservations
                .reserve(writer, workspace, action.into_action())
                .await?;
            Ok(Response::success(request_id, intent)?)
        }
        WriteRequest::Submit { intent } => {
            let mut intent = reservations
                .take(&intent)
                .context("prepared Git intent is absent or belongs to another host")?;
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
        WriteRequest::Acknowledge { operation_id } => {
            writer
                .acknowledge(OperationId::from_value(operation_id)?)
                .context("Git operation has no adoptable receipt")?;
            Ok(Response::success(
                request_id,
                Acknowledged { acknowledged: true },
            )?)
        }
        WriteRequest::Cancel {
            intent,
            operation_id,
        } => {
            ensure!(
                intent.is_some() != operation_id.is_some(),
                "cancel requires exactly one intent or operation identity"
            );
            if let Some(intent) = intent {
                reservations
                    .take(&intent)
                    .context("prepared Git intent is absent")?;
            } else if let Some(operation_id) = operation_id {
                repositories
                    .writes
                    .cancel(OperationId::from_value(operation_id)?)?;
            }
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
    affected: Vec<String>,
    pub(crate) settlement_diagnostic: Option<String>,
    pub(crate) requires_refresh: bool,
}

#[derive(Serialize)]
struct TargetReceipt<'a> {
    path: Option<String>,
    #[serde(rename = "completion")]
    state: &'static str,
    diagnostic: Option<&'a str>,
    exit_code: Option<i32>,
}

/// Convert raw Git paths to their lossless editor wire representation.
pub(crate) fn receipt(outcome: &WriteOutcome) -> WriteReceipt<'_> {
    let target = outcome
        .target
        .iter()
        .map(|target| TargetReceipt {
            path: target.path.as_ref().map(|path| STANDARD.encode(path.raw())),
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
        affected: outcome
            .affected
            .iter()
            .map(|path| STANDARD.encode(path.raw()))
            .collect(),
        settlement_diagnostic: outcome.settlement_diagnostic.clone(),
        requires_refresh: outcome.settled.is_none(),
    }
}
