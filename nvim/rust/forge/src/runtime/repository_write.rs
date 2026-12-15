use std::collections::BTreeMap;
use std::path::PathBuf;
use std::sync::{Arc, Mutex};
use std::time::{Duration, Instant, SystemTime, UNIX_EPOCH};

use crate::error::{Context, Result, ensure};
use base64::{Engine, engine::general_purpose::STANDARD};
use forge_git::command::{CommandProgress, CommandStream};
use forge_git::mutation::OperationId;
use forge_git::store::RepositoryStore;
use forge_git::writer::{
    GitWriteAction, GitWriteIntent, GitWriteService, TargetCompletion, WriteOutcome,
};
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
        nvim_server: String,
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
    trace: forge_git::coordinator::MutationTracePage,
}

#[derive(Serialize)]
struct Prepared {
    intent: String,
    operation_id: u64,
    timing_us: BTreeMap<&'static str, u128>,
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

#[derive(Default)]
struct PreparedState {
    sequence: u64,
    closed: bool,
    intent: BTreeMap<String, GitWriteIntent>,
}

pub(crate) struct RepositoryWriteGateway {
    repository: Arc<RepositoryStore>,
    pub(crate) writer: Arc<GitWriteService>,
    epoch: String,
    prepared: Mutex<PreparedState>,
}

impl RepositoryWriteGateway {
    pub(crate) fn new(repository: Arc<RepositoryStore>) -> Result<Self> {
        let epoch = SystemTime::now().duration_since(UNIX_EPOCH)?.as_nanos();
        Ok(Self {
            writer: Arc::new(GitWriteService::new(Arc::clone(&repository))),
            repository,
            epoch: format!("{}:{epoch}", std::process::id()),
            prepared: Mutex::new(PreparedState::default()),
        })
    }

    pub(crate) fn close(&self) {
        let mut state = self.prepared.lock().expect("prepared Git intent lock");
        state.closed = true;
        state.intent.clear();
    }

    pub(crate) async fn request(
        &self,
        request: WriteRequest,
        request_id: u64,
        sink: &MessageSender,
    ) -> Result<Response> {
        match request {
            WriteRequest::Trace { after } => Ok(Response::success(
                request_id,
                Trace {
                    host_id: &self.epoch,
                    trace: self.repository.writes.trace(after),
                },
            )?),
            WriteRequest::Prepare { workspace, action } => {
                {
                    let state = self.prepared.lock().expect("prepared Git intent lock");
                    ensure!(
                        !state.closed && state.intent.len() < 64,
                        "prepared Git intent admission is closed or full"
                    );
                }
                let opening = Instant::now();
                let repository = self
                    .repository
                    .open(workspace)
                    .await?
                    .context("workspace is not a Git repository")?;
                let repository_open_us = opening.elapsed().as_micros();
                let intent = self
                    .writer
                    .prepare(repository, action.into_action()?)
                    .await?;
                let mut state = self.prepared.lock().expect("prepared Git intent lock");
                ensure!(
                    !state.closed && state.intent.len() < 64,
                    "prepared Git intent admission is closed or full"
                );
                state.sequence = state
                    .sequence
                    .checked_add(1)
                    .context("prepared intent sequence exhausted")?;
                let token = format!("{}:{}", self.epoch, state.sequence);
                let mut timing = intent.preparation_timing().clone();
                timing.insert("repository_open", repository_open_us);
                let operation_id = intent.operation().value();
                state.intent.insert(token.clone(), intent);
                Ok(Response::success(
                    request_id,
                    Prepared {
                        intent: token,
                        operation_id,
                        timing_us: timing,
                    },
                )?)
            }
            WriteRequest::Submit { intent } => {
                let mut intent = self
                    .prepared
                    .lock()
                    .expect("prepared Git intent lock")
                    .intent
                    .remove(&intent)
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
                                    "Git progress delivery exceeded its bounded wait",
                                    error,
                                )
                            })??;
                        Ok(())
                    })
                }));
                let outcome = self.writer.submit(intent)?.finish().await?;
                Ok(Response::success(request_id, receipt(&outcome))?)
            }
            WriteRequest::Acknowledge { operation_id } => {
                self.writer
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
                    self.prepared
                        .lock()
                        .expect("prepared Git intent lock")
                        .intent
                        .remove(&intent)
                        .context("prepared Git intent is absent")?;
                } else if let Some(operation_id) = operation_id {
                    self.repository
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
}

impl WriteAction {
    fn into_action(self) -> Result<GitWriteAction> {
        Ok(match self {
            Self::CreateBranch { name } => GitWriteAction::CreateBranch { name },
            Self::CommitEditor {
                command,
                nvim_server,
                amend,
            } => GitWriteAction::CommitWithEditor {
                command,
                nvim_server,
                amend,
            },
            Self::Push => GitWriteAction::Push,
            Self::PublishBranch { name, head } => GitWriteAction::PublishBranch {
                name,
                expected_head: head,
            },
            Self::Pull => GitWriteAction::Pull,
        })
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
    completion: &'static str,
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
            completion: match target.completion {
                TargetCompletion::Completed => "completed",
                TargetCompletion::Rejected => "rejected",
                TargetCompletion::OutcomeUnknown => "outcome_unknown",
                TargetCompletion::NotStarted => "not_started",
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
            .all(|target| target.completion == TargetCompletion::Completed),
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
