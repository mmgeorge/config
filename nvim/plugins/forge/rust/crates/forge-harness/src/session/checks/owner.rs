//! Deliver scoped check requests to the exchange owner without using the caller-command FIFO.

use super::{CheckPurpose, CheckSupervisor, PreparedCheckRun, RunRequest};
use crate::{session::provider::InvocationScope, session::state::publication::SessionUpdateSink};
use forge_provider_api::control::ToolCallId;
use futures_util::{StreamExt, future::BoxFuture, stream::FuturesUnordered};
use serde::{Deserialize, Serialize};
use std::{
    collections::{HashMap, VecDeque},
    sync::Arc,
};
use tokio::sync::{mpsc, oneshot};

const CAPACITY: usize = forge_protocol::MAX_PENDING_FRAMES;

pub(crate) type CheckOwnerFailure = forge_exchange::checks::CheckOwnerFailure<crate::HarnessError>;

/// Identify the accepted run and any earlier run it replaced in this session.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(crate) struct ToolCheckAdmission {
    pub(crate) run_id: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) superseded_run_id: Option<String>,
}

/// Carry only host-assigned invocation authority and normalized prepared check work.
pub(crate) struct ToolCheckRequest {
    pub(crate) scope: InvocationScope,
    pub(crate) authority: Option<crate::session::tasks::TaskAuthority>,
    pub(crate) call_id: ToolCallId,
    pub(crate) request: RunRequest,
    pub(crate) run: PreparedCheckRun,
    pub(crate) sink: Option<SessionUpdateSink>,
    pub(crate) cancelled: tokio::sync::watch::Receiver<bool>,
    pub(crate) reply: oneshot::Sender<Result<ToolCheckAdmission, CheckOwnerFailure>>,
}

/// Queue check execution and discovery through the same invocation admission boundary.
pub(crate) enum PendingCheckTool {
    Run(Box<ToolCheckRequest>),
    Cancel {
        scope: InvocationScope,
        run_id: String,
        reply: oneshot::Sender<Result<(), CheckOwnerFailure>>,
    },
}

impl PendingCheckTool {
    /// Get the host-assigned invocation that must still own this request.
    pub(crate) fn scope(&self) -> &InvocationScope {
        match self {
            Self::Run(request) => &request.scope,
            Self::Cancel { scope, .. } => scope,
        }
    }

    /// Reject pending work without leaving its requesting tool waiting for a response.
    pub(crate) fn reject(self, error: CheckOwnerFailure) {
        match self {
            Self::Run(request) => {
                let _ = request.reply.send(Err(error));
            }
            Self::Cancel { reply, .. } => {
                let _ = reply.send(Err(error));
            }
        }
    }
}

/// Retain an automatic completion response independently of the transport request's lifetime.
pub(crate) struct AutomaticCheckRequest {
    pub(crate) reply: oneshot::Sender<Result<CheckCompletionOutcome, CheckOwnerFailure>>,
}

impl AutomaticCheckRequest {
    pub(crate) fn reject(self) {
        let _ = self.reply.send(Err(CheckOwnerFailure::Unavailable));
    }
}

/// Preserve the existing completion projection while the owner retains its workflow transaction.
pub(crate) struct CheckCompletionOutcome {
    pub(crate) value: crate::session::state::CommandReply,
    pub(crate) events: Vec<forge_protocol::message::SessionEvent>,
}

/// Distinguish scoped tool work from owner-controlled automatic workflow requests.
pub(crate) enum CheckOwnerEvent {
    StartTool(Box<ToolCheckRequest>),
    CancelTool {
        scope: InvocationScope,
        run_id: String,
        reply: oneshot::Sender<Result<(), CheckOwnerFailure>>,
    },
    CompleteAutomatic(AutomaticCheckRequest),
}

/// Submit internal work with bounded backpressure without retaining the receiving owner.
#[derive(Clone)]
pub(crate) struct CheckOwnerSender {
    sender: mpsc::Sender<CheckOwnerEvent>,
}

impl CheckOwnerSender {
    /// Create one session's bounded internal check event route.
    pub(crate) fn channel() -> (Self, mpsc::Receiver<CheckOwnerEvent>) {
        let (sender, receiver) = mpsc::channel(CAPACITY);
        (Self { sender }, receiver)
    }

    /// Await the owner's acceptance into the queue, then return the retained run ID.
    #[expect(
        clippy::too_many_arguments,
        reason = "The owner message keeps invocation authority and prepared work explicit."
    )]
    pub(crate) async fn start(
        &self,
        scope: InvocationScope,
        authority: Option<crate::session::tasks::TaskAuthority>,
        call_id: ToolCallId,
        request: RunRequest,
        run: PreparedCheckRun,
        sink: Option<SessionUpdateSink>,
        cancelled: tokio::sync::watch::Receiver<bool>,
    ) -> Result<ToolCheckAdmission, CheckOwnerFailure> {
        let (reply, receiver) = oneshot::channel();
        self.send(CheckOwnerEvent::StartTool(Box::new(ToolCheckRequest {
            scope,
            authority,
            call_id,
            request,
            run,
            sink,
            cancelled,
            reply,
        })))
        .await?;
        receiver
            .await
            .map_err(|error| CheckOwnerFailure::Worker(error.into()))?
    }

    /// Request cancellation of a session run on behalf of the authenticated invocation.
    pub(crate) async fn cancel(
        &self,
        scope: InvocationScope,
        run_id: String,
    ) -> Result<(), CheckOwnerFailure> {
        let (reply, receiver) = oneshot::channel();
        self.send(CheckOwnerEvent::CancelTool {
            scope,
            run_id,
            reply,
        })
        .await?;
        receiver
            .await
            .map_err(|error| CheckOwnerFailure::Worker(error.into()))?
    }

    /// Ask the owner to drive automatic completion checks and any resulting repair work.
    pub(crate) async fn complete(&self) -> Result<CheckCompletionOutcome, CheckOwnerFailure> {
        let (reply, receiver) = oneshot::channel();
        self.send(CheckOwnerEvent::CompleteAutomatic(AutomaticCheckRequest {
            reply,
        }))
        .await?;
        receiver
            .await
            .map_err(|error| CheckOwnerFailure::Worker(error.into()))?
    }

    async fn send(&self, event: CheckOwnerEvent) -> Result<(), CheckOwnerFailure> {
        self.sender
            .send(event)
            .await
            .map_err(|error| CheckOwnerFailure::Worker(error.into()))
    }
}

/// Preserve native admission evidence across a host restart without replaying a reserved operation.
#[derive(Deserialize, Serialize)]
struct CheckToolReceipt {
    scope: InvocationScope,
    call_id: ToolCallId,
    request: RunRequest,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    workspace: Option<String>,
    #[serde(flatten)]
    admission: ToolCheckAdmission,
    state: CheckToolReceiptState,
}

impl CheckToolReceipt {
    /// Replay admitted identity only when original authenticated scope and normalized intent match.
    fn replay(
        &self,
        scope: &InvocationScope,
        call_id: &ToolCallId,
        request: &RunRequest,
        workspace: Option<&str>,
    ) -> Result<ToolCheckAdmission, CheckOwnerFailure> {
        if &self.scope != scope
            || &self.call_id != call_id
            || &self.request != request
            || self.workspace.as_deref() != workspace
        {
            return Err(CheckOwnerFailure::ConflictingRequest);
        }
        match self.state {
            CheckToolReceiptState::Admitted => Ok(self.admission.clone()),
            CheckToolReceiptState::Reserved | CheckToolReceiptState::Rejected => {
                Err(CheckOwnerFailure::Unavailable)
            }
        }
    }

    /// Match intent across distinct calls, even if the source changed between them.
    fn same_check(&self, other: &Self) -> bool {
        self.workspace == other.workspace && self.request == other.request
    }
}

/// A reserved start can be uncertain; only admitted starts expose a retained run identity.
#[derive(Clone, Copy, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
enum CheckToolReceiptState {
    Reserved,
    Admitted,
    Rejected,
}

/// Retain process collection independently of a dropped tool response receiver.
pub(crate) struct CheckOwnerRuns {
    pub(crate) group_ready: Arc<tokio::sync::Notify>,
    published_queue: Vec<String>,
    runner: Arc<CheckSupervisor>,
    queued: VecDeque<QueuedToolCheck>,
    running: HashMap<String, OwnedToolCheck>,
    admitted: HashMap<(InvocationScope, ToolCallId), Arc<CheckToolReceipt>>,
    workers: FuturesUnordered<BoxFuture<'static, CheckOwnerCompletion>>,
}

struct OwnedToolCheck {
    receipt: Arc<CheckToolReceipt>,
    cancellation: Arc<super::supervisor::CheckCancellation>,
}

struct QueuedToolCheck {
    ticket: Option<super::serial_group::Ticket>,
    owned: OwnedToolCheck,
    run: PreparedCheckRun,
    sink: Option<SessionUpdateSink>,
    cancelled: tokio::sync::watch::Receiver<bool>,
}

/// Report actual process collection with its original invocation identity.
pub(crate) struct CheckOwnerCompletion {
    pub(crate) scope: InvocationScope,
    pub(crate) run_id: String,
    pub(crate) outcome: Result<(), CheckOwnerFailure>,
}

/// Share the current generation of tool admissions between delivery and response presentation.
impl CheckSupervisor {
    /// Get admitted checks whose complete results have not reached their exchange.
    pub(crate) fn pending_exchange_checks(
        &self,
        exchange: &crate::session::Exchange,
    ) -> crate::error::Result<Vec<String>> {
        crate::error::ensure!(
            exchange.session_id == self.session_id,
            "check dependency crosses sessions"
        );
        self.pending_exchange_check_ids(&exchange.id)
    }

    /// Read only committed admissions when the session uses indexed history.
    fn indexed_tool_receipts(
        &self,
        exchange_id: Option<&str>,
    ) -> crate::error::Result<Option<Vec<CheckToolReceipt>>> {
        if !crate::history::state::database(&self.data_root).exists() {
            return Ok(None);
        }
        let store = crate::history::HistoryReader::current(&self.data_root)?;
        store
            .event_check_tool_receipts(&self.session_id, exchange_id)?
            .map(|receipts| {
                receipts
                    .into_iter()
                    .map(|bytes| Ok(crate::codec::from_slice(&bytes)?))
                    .collect()
            })
            .transpose()
    }
}

impl CheckOwnerRuns {
    /// Count accepted checks still waiting for execution.
    pub(crate) fn queued_count(&self) -> usize {
        self.queued.len()
    }

    /// Keep every replacement behind its collecting predecessors, including cancelled ones.
    fn can_start(&self, receipt: &CheckToolReceipt) -> bool {
        !self.running.values().any(|active| {
            active.receipt.request.purpose == CheckPurpose::Prepare
                || receipt.request.purpose == CheckPurpose::Prepare
                || active.receipt.same_check(receipt)
        })
    }

    /// Create process ownership for one session's check supervisor.
    pub(crate) fn new(runner: Arc<CheckSupervisor>) -> Self {
        Self {
            group_ready: Arc::default(),
            published_queue: Vec::new(),
            runner,
            queued: VecDeque::new(),
            running: HashMap::new(),
            admitted: HashMap::new(),
            workers: FuturesUnordered::new(),
        }
    }

    /// Publish only changes to the owner's waiting check selections.
    pub(crate) fn publish_queue(&mut self, sink: &SessionUpdateSink) -> crate::error::Result<()> {
        let queued = self.queued.iter().map(|check| &check.run);
        if queued.clone().map(|run| &run.id).eq(&self.published_queue) {
            return Ok(());
        }
        self.runner.update_queue(
            queued.clone().map(super::CheckActivity::queued).collect(),
            sink,
        )?;
        self.published_queue = queued.map(|run| run.id.clone()).collect();
        Ok(())
    }

    /// Accept authenticated work before waiting for workspace access.
    pub(crate) fn accept(&mut self, request: PendingCheckTool) -> Result<(), CheckOwnerFailure> {
        match request {
            PendingCheckTool::Cancel { run_id, reply, .. } => {
                let _ = reply.send(
                    self.runner
                        .cancel(&run_id)
                        .map_err(CheckOwnerFailure::Worker),
                );
                Ok(())
            }
            PendingCheckTool::Run(request) => self.accept_run(*request),
        }
    }

    /// Retain an authenticated run and its replay evidence before acknowledging its ID.
    fn accept_run(&mut self, request: ToolCheckRequest) -> Result<(), CheckOwnerFailure> {
        let ToolCheckRequest {
            scope,
            authority,
            call_id,
            request,
            run,
            sink,
            cancelled,
            reply,
        } = request;
        let key = (scope.clone(), call_id.clone());
        let target = std::path::Path::new(&run.workspace);
        let workspace = (target != self.runner.workspace).then_some(run.workspace.as_str());
        if let Some(receipt) = self.admitted.get(&key) {
            let _ = reply.send(receipt.replay(&scope, &call_id, &request, workspace));
            return Ok(());
        }
        let receipt_path = self.receipt_path(&scope, &call_id)?;
        let resident = self
            .runner
            .validate_owner(&run.owner)
            .map_err(CheckOwnerFailure::Worker)?;
        let indexed = if resident {
            None
        } else {
            self.runner
                .indexed_tool_receipts(Some(scope.exchange_id.as_str()))
                .map_err(CheckOwnerFailure::Worker)?
        };
        let indexed_history = resident || indexed.is_some();
        if let Some(receipt) = indexed.as_ref().and_then(|receipts| {
            receipts
                .iter()
                .find(|receipt| receipt.scope == scope && receipt.call_id == call_id)
        }) {
            let _ = reply.send(receipt.replay(&scope, &call_id, &request, workspace));
            return Ok(());
        }
        if receipt_path.exists() {
            let receipt: CheckToolReceipt = crate::codec::from_slice(
                &std::fs::read(&receipt_path)
                    .map_err(|error| CheckOwnerFailure::Worker(error.into()))?,
            )
            .map_err(|error| CheckOwnerFailure::Worker(error.into()))?;
            let result = if indexed_history {
                Err(CheckOwnerFailure::Unavailable)
            } else {
                receipt.replay(&scope, &call_id, &request, workspace)
            };
            let _ = reply.send(result);
            return Ok(());
        }
        if let Some(authority) = authority
            && let Err(error) = authority
                .validate_scope()
                .and_then(|()| authority.admit_mutation())
        {
            let _ = reply.send(Err(CheckOwnerFailure::Worker(error)));
            return Ok(());
        }
        if *cancelled.borrow() {
            let _ = reply.send(Err(CheckOwnerFailure::StaleScope));
            return Ok(());
        }
        let mut receipt = CheckToolReceipt {
            scope,
            call_id,
            request,
            workspace: workspace.map(str::to_owned),
            admission: ToolCheckAdmission {
                run_id: run.id.clone(),
                superseded_run_id: None,
            },
            state: CheckToolReceiptState::Reserved,
        };
        write_receipt(&receipt_path, &receipt).map_err(CheckOwnerFailure::Worker)?;
        receipt.state = CheckToolReceiptState::Admitted;
        let encoded = crate::codec::to_vec(&receipt)
            .map_err(|error| CheckOwnerFailure::Worker(error.into()))?;
        let cancellation = match self.runner.queue_tool(&run, &encoded) {
            Ok(cancellation) => cancellation,
            Err(error) => {
                receipt.state = CheckToolReceiptState::Rejected;
                write_receipt(&receipt_path, &receipt).map_err(CheckOwnerFailure::Worker)?;
                let _ = reply.send(Err(CheckOwnerFailure::Worker(error)));
                return Ok(());
            }
        };
        let receipt_commit = if indexed_history {
            let _ = write_receipt(&receipt_path, &receipt);
            Ok(())
        } else {
            write_receipt(&receipt_path, &receipt)
        };
        if let Err(error) = receipt_commit {
            let settled = self.runner.finish_queued(run, sink.as_ref(), Some(error));
            let result = match settled {
                Err(error) => Err(CheckOwnerFailure::Worker(error)),
                Ok(()) => Err(CheckOwnerFailure::Unavailable),
            };
            let _ = reply.send(result);
            return Ok(());
        }
        // A failed admission must leave its predecessor running.
        let predecessor = self
            .queued
            .iter()
            .rev()
            .map(|check| &check.owned)
            .chain(self.running.values())
            .find(|active| {
                active.receipt.same_check(&receipt) && active.cancellation.supersede(&run.id)
            });
        receipt.admission.superseded_run_id =
            predecessor.map(|active| active.receipt.admission.run_id.clone());
        let admission = receipt.admission.clone();
        let receipt = Arc::new(receipt);
        self.admitted.insert(key, Arc::clone(&receipt));
        self.queued.push_back(QueuedToolCheck {
            ticket: super::serial_group::Ticket::register(target, &run, self.group_ready.clone()),
            owned: OwnedToolCheck {
                receipt,
                cancellation,
            },
            run,
            sink,
            cancelled,
        });
        let _ = reply.send(Ok(admission));
        Ok(())
    }

    /// Bypass blocked verification groups, but never cross a source preparation barrier.
    pub(crate) fn advance_queue(&mut self, open: bool) {
        let mut index = 0;
        let mut barrier = false;
        while index < self.queued.len() {
            let check = &self.queued[index];
            let cancelled =
                *check.cancelled.borrow() || self.runner.queued_cancelled(&check.run.id);
            let preparing = check.owned.receipt.request.purpose == CheckPurpose::Prepare;
            if !cancelled
                && (!open
                    || barrier
                    || (preparing && index != 0)
                    || !self.can_start(&check.owned.receipt)
                    || check.ticket.as_ref().is_some_and(|ticket| !ticket.ready()))
            {
                barrier |= preparing;
                index += 1;
                continue;
            }
            let QueuedToolCheck {
                ticket,
                owned,
                run,
                sink,
                cancelled: invocation_cancelled,
            } = self
                .queued
                .remove(index)
                .expect("selected queued check exists");
            let run_id = run.id.clone();
            let started = if cancelled {
                Err(None)
            } else {
                self.runner
                    .launch_tool(run.clone(), sink.clone(), invocation_cancelled, ticket)
                    .map(|(_, receiver)| receiver)
                    .map_err(Some)
            };
            let completion = started.map_err(|error| {
                self.runner
                    .finish_queued(run, sink.as_ref(), error)
                    .map_err(CheckOwnerFailure::Worker)
            });
            let scope = owned.receipt.scope.clone();
            self.running.insert(run_id.clone(), owned);
            self.workers
                .push(Box::pin(collect_check(scope, run_id, completion)));
        }
    }

    /// Resolve a receipt path from authenticated scope and tool identity, never caller-selected paths.
    fn receipt_path(
        &self,
        scope: &InvocationScope,
        call_id: &ToolCallId,
    ) -> Result<std::path::PathBuf, CheckOwnerFailure> {
        let identity = forge_plan::digest_serialized(&(scope, call_id))
            .map_err(|error| CheckOwnerFailure::Worker(error.into()))?;
        Ok(self
            .runner
            .root
            .join("owner-receipts")
            .join(format!("{identity}.json")))
    }

    /// Interrupt every retained run and preserve all collection futures.
    pub(crate) fn cancel_all(&self) -> Result<(), CheckOwnerFailure> {
        let mut failure: Option<crate::error::HarnessError> = None;
        for run_id in self
            .running
            .keys()
            .chain(self.queued.iter().map(|check| &check.run.id))
        {
            if let Err(error) = self.runner.cancel_for_collection(run_id) {
                let error = error.context(format!("cancel check run {run_id}"));
                failure = Some(match failure {
                    Some(primary) => primary.with_secondary(error),
                    None => error,
                });
            }
        }
        if let Some(error) = failure {
            return Err(CheckOwnerFailure::Worker(error));
        }
        Ok(())
    }

    /// Release replay receipts only after the owner retires the invocation and its workers are collected.
    pub(crate) fn retire_scope(
        &mut self,
        scope: &InvocationScope,
    ) -> Result<(), CheckOwnerFailure> {
        if self
            .running
            .values()
            .any(|active| &active.receipt.scope == scope)
            || self
                .queued
                .iter()
                .any(|check| &check.owned.receipt.scope == scope)
        {
            return Err(CheckOwnerFailure::Unavailable);
        }
        self.admitted.retain(|(owner, _), _| owner != scope);
        Ok(())
    }

    /// Report whether actual worker collection is still required before replacement work.
    pub(crate) fn is_empty(&self) -> bool {
        self.running.is_empty()
    }

    /// Get whether a worker can still wake the owner with a completion.
    pub(crate) fn has_workers(&self) -> bool {
        !self.workers.is_empty()
    }

    /// Await one worker completion without retaining a session state lock or a caller-command slot.
    pub(crate) async fn next(&mut self) -> Option<CheckOwnerCompletion> {
        self.workers.next().await
    }

    /// Release invocation ownership only after the owner processes actual collection.
    pub(crate) fn settle(&mut self, completion: &CheckOwnerCompletion) -> bool {
        if !self
            .running
            .get(&completion.run_id)
            .is_some_and(|active| active.receipt.scope == completion.scope)
            || !self.runner.run_collected(&completion.run_id)
        {
            return false;
        }
        self.running.remove(&completion.run_id);
        true
    }
}

async fn collect_check(
    scope: InvocationScope,
    run_id: String,
    completion: Result<
        oneshot::Receiver<crate::error::Result<super::CheckRun>>,
        Result<(), CheckOwnerFailure>,
    >,
) -> CheckOwnerCompletion {
    let outcome = match completion {
        Ok(receiver) => receiver
            .await
            .map_err(|error| CheckOwnerFailure::Worker(error.into()))
            .and_then(|result| result.map(|_| ()).map_err(CheckOwnerFailure::Worker)),
        Err(settled) => settled,
    };
    CheckOwnerCompletion {
        scope,
        run_id,
        outcome,
    }
}

fn write_receipt(path: &std::path::Path, receipt: &impl Serialize) -> crate::error::Result<()> {
    use std::io::Write;
    let directory = path.parent().ok_or_else(|| {
        crate::error::HarnessError::Rejected("check receipt has no parent".to_owned())
    })?;
    std::fs::create_dir_all(directory)?;
    let temporary = directory.join(format!(".receipt-{}.tmp", uuid::Uuid::new_v4()));
    let mut file = std::fs::OpenOptions::new()
        .write(true)
        .create_new(true)
        .open(&temporary)?;
    file.write_all(&crate::codec::to_vec(receipt)?)?;
    file.sync_all()?;
    drop(file);
    let result = std::fs::rename(&temporary, path);
    if result.is_err() {
        let _ = std::fs::remove_file(&temporary);
    }
    result?;
    Ok(())
}

/// Encode an admitted tool receipt for a held check.
#[cfg(test)]
pub(super) fn admitted_receipt(
    scope: &InvocationScope,
    run_id: &str,
) -> crate::error::Result<Vec<u8>> {
    Ok(crate::codec::to_vec(&CheckToolReceipt {
        scope: scope.clone(),
        call_id: ToolCallId::new(run_id)?,
        request: RunRequest::default(),
        workspace: None,
        admission: ToolCheckAdmission {
            run_id: run_id.to_owned(),
            superseded_run_id: None,
        },
        state: CheckToolReceiptState::Admitted,
    })?)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::error::Context;

    #[tokio::test]
    async fn queued_fix_preserves_start_order() -> crate::error::Result<()> {
        let root = tempfile::tempdir()?;
        crate::session::checks::configure_fixture(root.path());
        let session_state = crate::session::state::SessionState::initialize(
            forge_provider_fixtures::catalog(),
            crate::session::state::test::initialize_request(
                root.path(),
                &root.path().join("data"),
                "ordered",
            ),
        )?;
        let mut owner = CheckOwnerRuns::new(session_state.checks());
        let scope = InvocationScope::new(
            crate::session::provider::ThreadOwner::root(&owner.runner.session_id),
            "exchange",
        );
        let command = |purpose, id: &'static str| -> crate::error::Result<_> {
            let request = RunRequest::Selected(super::super::SelectedChecks {
                purpose,
                ids: vec![id.into()],
                ..Default::default()
            });
            let runner = session_state.checks();
            let run = runner.prepare_request(
                runner.session_owner(),
                RunRequest::default(),
                None,
                Default::default(),
                "FIFO test".into(),
            )?;
            let (reply, response) = oneshot::channel();
            Ok((
                PendingCheckTool::Run(Box::new(ToolCheckRequest {
                    scope: scope.clone(),
                    authority: None,
                    call_id: ToolCallId::new(id)?,
                    request,
                    run,
                    sink: None,
                    cancelled: tokio::sync::watch::channel(false).1,
                    reply,
                })),
                response,
            ))
        };
        let (active, mut active_reply) = command(CheckPurpose::Verify, "active")?;
        owner.accept(active)?;
        let active = active_reply.try_recv()??;
        let queued = owner.queued.pop_front().context("missing first verifier")?;
        owner.running.insert(active.run_id, queued.owned);
        let (fix, mut fix_reply) = command(CheckPurpose::Prepare, "fix")?;
        let (verify, mut verify_reply) = command(CheckPurpose::Verify, "last")?;
        owner.accept(fix)?;
        owner.accept(verify)?;
        let fix = fix_reply.try_recv()??;
        let verify = verify_reply.try_recv()??;
        owner.advance_queue(true);
        assert_eq!(owner.queued_count(), 2);
        assert_eq!(
            owner.runner.status(&fix.run_id, 0, false).await?.state,
            super::super::CheckState::Pending
        );
        assert_eq!(
            owner.runner.status(&verify.run_id, 0, false).await?.state,
            super::super::CheckState::Pending
        );
        let (duplicate, mut duplicate_reply) = command(CheckPurpose::Prepare, "fix")?;
        owner.accept(duplicate)?;
        assert_eq!(duplicate_reply.try_recv()??, fix);
        assert_eq!(owner.queued_count(), 2);

        owner.runner.cancel(&fix.run_id)?;
        owner.advance_queue(false);
        let completion = owner
            .next()
            .await
            .context("queued cancellation must settle")?;
        completion
            .outcome
            .as_ref()
            .expect("queue cancellation should succeed");
        assert!(owner.settle(&completion));
        assert_eq!(completion.run_id, fix.run_id);
        let record = owner.runner.status(&fix.run_id, 0, false).await?;
        assert_eq!(record.state, super::super::CheckState::Interrupted);
        assert!(
            record
                .commands
                .iter()
                .all(|command| command.started_at_ms.is_none())
        );
        assert_eq!(owner.queued_count(), 1);
        Ok(())
    }

    // A provider cannot close the supervisor's private completion channel on demand.
    #[tokio::test]
    async fn lost_check_result_keeps_its_slot_until_supervisor_settlement()
    -> crate::error::Result<()> {
        let root = tempfile::tempdir()?;
        crate::session::checks::configure_fixture(root.path());
        let session_state = crate::session::state::SessionState::initialize(
            forge_provider_fixtures::catalog(),
            crate::session::state::test::initialize_request(
                root.path(),
                &root.path().join("data"),
                "lost",
            ),
        )?;
        let runner = session_state.checks();
        let mut owner = CheckOwnerRuns::new(Arc::clone(&runner));
        let scope = InvocationScope::new(
            crate::session::provider::ThreadOwner::root(&runner.session_id),
            "exchange",
        );
        let run = runner.prepare_request(
            runner.session_owner(),
            RunRequest::default(),
            None,
            Default::default(),
            "Lost check".into(),
        )?;
        let (reply, mut admission) = oneshot::channel();
        owner.accept(PendingCheckTool::Run(Box::new(ToolCheckRequest {
            scope: scope.clone(),
            authority: None,
            call_id: ToolCallId::new("verify-chart")?,
            request: RunRequest::default(),
            run,
            sink: None,
            cancelled: tokio::sync::watch::channel(false).1,
            reply,
        })))?;
        let run_id = admission.try_recv()??.run_id;
        let queued = owner.queued.pop_front().context("missing admitted check")?;
        owner.running.insert(run_id.clone(), queued.owned);
        let (sender, receiver) = oneshot::channel();
        drop(sender);
        let lost = collect_check(scope, run_id.clone(), Ok(receiver)).await;
        assert_eq!(lost.run_id, run_id);
        assert!(lost.outcome.is_err());
        assert!(!owner.settle(&lost));

        let error = crate::error::HarnessError::Rejected("verification worker failed".into());
        assert!(runner.finish_queued(queued.run, None, Some(error)).is_err());
        assert!(owner.settle(&lost));
        assert!(owner.is_empty());
        Ok(())
    }
}
