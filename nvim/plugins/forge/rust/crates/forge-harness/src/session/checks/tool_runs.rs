//! Route check tool requests and retain admitted runs through process collection.

use super::{CheckPurpose, CheckSupervisor, LiveCheckRun, RunRequest};
use super::cancellation::CheckCancellation;
use crate::{session::provider::InvocationScope, session::updates::SessionUpdateSink};
use forge_provider_api::host_tools::ToolCallId;
use futures_util::{StreamExt, future::BoxFuture, stream::FuturesUnordered};
use serde::{Deserialize, Serialize};
use std::{
    collections::{HashMap, VecDeque},
    sync::Arc,
};
use tokio::sync::{mpsc, oneshot};

const CAPACITY: usize = forge_protocol::MAX_PENDING_FRAMES;

pub(crate) type CheckRequestError = forge_exchange::checks::CheckRequestError<crate::HarnessError>;

/// Identify the accepted run and any earlier run it replaced in this session.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(crate) struct CheckRunIds {
    pub(crate) run_id: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) superseded_run_id: Option<String>,
}

/// Carry the authenticated invocation and its prepared check.
pub(crate) struct ToolCheckRequest {
    scope: InvocationScope,
    callback_permit: Option<crate::session::tasks::TaskCallbackPermit>,
    call_id: ToolCallId,
    request: RunRequest,
    run: LiveCheckRun,
    cancelled: tokio::sync::watch::Receiver<bool>,
}

/// Keep the authenticated request intact until the session accepts or rejects it.
pub(crate) enum CheckRequest {
    Run {
        check: Box<ToolCheckRequest>,
        reply: oneshot::Sender<Result<CheckRunIds, CheckRequestError>>,
    },
    Cancel {
        scope: InvocationScope,
        run_id: String,
        reply: oneshot::Sender<Result<(), CheckRequestError>>,
    },
}

impl CheckRequest {
    /// Get the host-assigned invocation that must still own this request.
    pub(crate) fn scope(&self) -> &InvocationScope {
        match self {
            Self::Run { check, .. } => &check.scope,
            Self::Cancel { scope, .. } => scope,
        }
    }

    /// Reject pending work without leaving its requesting tool waiting for a response.
    pub(crate) fn reject(self, error: CheckRequestError) {
        match self {
            Self::Run { reply, .. } => {
                let _ = reply.send(Err(error));
            }
            Self::Cancel { reply, .. } => {
                let _ = reply.send(Err(error));
            }
        }
    }
}

/// Submit check requests with bounded backpressure through the session loop.
#[derive(Clone)]
pub(crate) struct CheckRequests {
    sender: mpsc::Sender<CheckRequest>,
}

impl CheckRequests {
    /// Create the bounded route for one session's check requests.
    pub(crate) fn channel() -> (Self, mpsc::Receiver<CheckRequest>) {
        let (sender, receiver) = mpsc::channel(CAPACITY);
        (Self { sender }, receiver)
    }

    /// Queue a check and get the run IDs assigned by the session.
    pub(crate) async fn start(
        &self,
        scope: InvocationScope,
        callback_permit: Option<crate::session::tasks::TaskCallbackPermit>,
        call_id: ToolCallId,
        request: RunRequest,
        run: LiveCheckRun,
        cancelled: tokio::sync::watch::Receiver<bool>,
    ) -> Result<CheckRunIds, CheckRequestError> {
        let (reply, receiver) = oneshot::channel();
        self.send(CheckRequest::Run {
            check: Box::new(ToolCheckRequest {
                scope,
                callback_permit,
                call_id,
                request,
                run,
                cancelled,
            }),
            reply,
        })
        .await?;
        receiver
            .await
            .map_err(|error| CheckRequestError::Worker(error.into()))?
    }

    /// Request cancellation of a session run on behalf of the authenticated invocation.
    pub(crate) async fn cancel(
        &self,
        scope: InvocationScope,
        run_id: String,
    ) -> Result<(), CheckRequestError> {
        let (reply, receiver) = oneshot::channel();
        self.send(CheckRequest::Cancel {
            scope,
            run_id,
            reply,
        })
        .await?;
        receiver
            .await
            .map_err(|error| CheckRequestError::Worker(error.into()))?
    }

    async fn send(&self, request: CheckRequest) -> Result<(), CheckRequestError> {
        self.sender
            .send(request)
            .await
            .map_err(|error| CheckRequestError::Worker(error.into()))
    }
}

/// Persist the outcome so retries of the same tool call cannot launch another check.
#[derive(Deserialize, Serialize)]
struct CheckToolReceipt {
    scope: InvocationScope,
    call_id: ToolCallId,
    request: RunRequest,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    workspace: Option<String>,
    #[serde(flatten)]
    ids: CheckRunIds,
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
    ) -> Result<CheckRunIds, CheckRequestError> {
        if &self.scope != scope
            || &self.call_id != call_id
            || &self.request != request
            || self.workspace.as_deref() != workspace
        {
            return Err(CheckRequestError::ConflictingRequest);
        }
        match self.state {
            CheckToolReceiptState::Admitted => Ok(self.ids.clone()),
            CheckToolReceiptState::Reserved | CheckToolReceiptState::Rejected => {
                Err(CheckRequestError::Unavailable)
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
pub(crate) struct ToolCheckRuns {
    pub(crate) group_ready: Arc<tokio::sync::Notify>,
    runner: Arc<CheckSupervisor>,
    updates: SessionUpdateSink,
    queued: VecDeque<QueuedToolCheck>,
    running: HashMap<String, RunningToolCheck>,
    scope: Option<InvocationScope>,
    admitted: HashMap<(InvocationScope, ToolCallId), Arc<CheckToolReceipt>>,
    workers: FuturesUnordered<BoxFuture<'static, CheckRunResult>>,
}

struct RunningToolCheck {
    receipt: Arc<CheckToolReceipt>,
    cancellation: Arc<CheckCancellation>,
}

struct QueuedToolCheck {
    ticket: Option<super::serial_group::Ticket>,
    check: RunningToolCheck,
    run: LiveCheckRun,
    cancelled: tokio::sync::watch::Receiver<bool>,
}

/// Report actual process collection with its original invocation identity.
pub(crate) struct CheckRunResult {
    pub(crate) scope: InvocationScope,
    pub(crate) run_id: String,
    pub(crate) outcome: Result<(), CheckRequestError>,
}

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
        let store = crate::history::ReadStore::current(&self.data_root)?;
        store
            .load_check_tool_receipts(&self.session_id, exchange_id)?
            .map(|receipts| {
                receipts
                    .into_iter()
                    .map(|bytes| Ok(crate::codec::from_slice(&bytes)?))
                    .collect()
            })
            .transpose()
    }
}

impl ToolCheckRuns {
    /// Count accepted checks still waiting for execution.
    pub(crate) fn queued_count(&self) -> usize {
        self.queued.len()
    }

    /// Keep every replacement behind its collecting predecessors, including cancelled ones.
    fn can_start(&self, receipt: &CheckToolReceipt) -> bool {
        !self.running.values().any(|active| {
            active.receipt.request.purpose == CheckPurpose::Edit
                || receipt.request.purpose == CheckPurpose::Edit
                || active.receipt.same_check(receipt)
        })
    }

    /// Track tool checks for one session's check supervisor.
    pub(crate) fn new(runner: Arc<CheckSupervisor>, updates: SessionUpdateSink) -> Self {
        Self {
            group_ready: Arc::default(),
            runner,
            updates,
            queued: VecDeque::new(),
            running: HashMap::new(),
            scope: None,
            admitted: HashMap::new(),
            workers: FuturesUnordered::new(),
        }
    }

    /// Refresh the list of queued checks.
    pub(crate) fn refresh_queue(&self) -> crate::error::Result<()> {
        self.runner.update_queue(
            self.queued.iter().map(|check| &check.run),
            &self.updates,
        )
    }

    /// Reply with the result of scheduling a run or stopping one.
    pub(crate) fn accept(&mut self, request: CheckRequest) {
        match request {
            CheckRequest::Run { check, reply } => {
                if self.scope.as_ref() != Some(&check.scope) {
                    self.end_scope();
                    self.scope = Some(check.scope.clone());
                }
                let _ = reply.send(self.accept_run(*check));
            }
            CheckRequest::Cancel { run_id, reply, .. } => {
                let _ = reply.send(self.runner.cancel(&run_id).map_err(CheckRequestError::Worker));
            }
        }
    }

    /// Retain an authenticated run and its replay evidence before acknowledging its ID.
    fn accept_run(&mut self, check: ToolCheckRequest) -> Result<CheckRunIds, CheckRequestError> {
        let ToolCheckRequest {
            scope,
            callback_permit,
            call_id,
            request,
            run,
            cancelled,
        } = check;
        let key = (scope.clone(), call_id.clone());
        let target = std::path::Path::new(&run.workspace);
        let workspace = (target != self.runner.workspace).then_some(run.workspace.as_str());
        if let Some(receipt) = self.admitted.get(&key) {
            return receipt.replay(&scope, &call_id, &request, workspace);
        }
        let receipt_path = self.receipt_path(&scope, &call_id)?;
        let live_exchange = self
            .runner
            .validate_placement(&run.placement)
            .map_err(CheckRequestError::Worker)?;
        let indexed = if live_exchange {
            None
        } else {
            self.runner
                .indexed_tool_receipts(Some(scope.exchange_id.as_str()))
                .map_err(CheckRequestError::Worker)?
        };
        let indexed_history = live_exchange || indexed.is_some();
        if let Some(receipt) = indexed.as_ref().and_then(|receipts| {
            receipts
                .iter()
                .find(|receipt| receipt.scope == scope && receipt.call_id == call_id)
        }) {
            return receipt.replay(&scope, &call_id, &request, workspace);
        }
        if receipt_path.exists() {
            let receipt: CheckToolReceipt = crate::codec::from_slice(
                &std::fs::read(&receipt_path)
                    .map_err(|error| CheckRequestError::Worker(error.into()))?,
            )
            .map_err(|error| CheckRequestError::Worker(error.into()))?;
            if indexed_history {
                return Err(CheckRequestError::Unavailable);
            }
            return receipt.replay(&scope, &call_id, &request, workspace);
        }
        if let Some(task) = callback_permit {
            task.validate_scope().map_err(CheckRequestError::Worker)?;
            task.admit_mutation().map_err(CheckRequestError::Worker)?;
        }
        if *cancelled.borrow() {
            return Err(CheckRequestError::StaleScope);
        }
        let mut receipt = CheckToolReceipt {
            scope,
            call_id,
            request,
            workspace: workspace.map(str::to_owned),
            ids: CheckRunIds {
                run_id: run.id.clone(),
                superseded_run_id: None,
            },
            state: CheckToolReceiptState::Reserved,
        };
        write_receipt(&receipt_path, &receipt).map_err(CheckRequestError::Worker)?;
        receipt.state = CheckToolReceiptState::Admitted;
        let encoded = crate::codec::to_vec(&receipt)
            .map_err(|error| CheckRequestError::Worker(error.into()))?;
        let cancellation = match self.runner.queue_tool(&run, &encoded) {
            Ok(cancellation) => cancellation,
            Err(error) => {
                receipt.state = CheckToolReceiptState::Rejected;
                write_receipt(&receipt_path, &receipt).map_err(CheckRequestError::Worker)?;
                return Err(CheckRequestError::Worker(error));
            }
        };
        if let Err(error) = write_receipt(&receipt_path, &receipt) {
            if !indexed_history {
                self.runner
                    .finish_queued(run, Some(&self.updates), Some(error))
                    .map_err(CheckRequestError::Worker)?;
                return Err(CheckRequestError::Unavailable);
            }
            tracing::warn!(%error, "could not copy the indexed check result to disk");
        }
        // Keep the previous run alive until this one is recorded.
        let predecessor = self
            .queued
            .iter()
            .rev()
            .map(|queued| &queued.check)
            .chain(self.running.values())
            .find(|active| {
                active.receipt.same_check(&receipt) && active.cancellation.supersede(&run.id)
            });
        receipt.ids.superseded_run_id =
            predecessor.map(|active| active.receipt.ids.run_id.clone());
        let ids = receipt.ids.clone();
        let receipt = Arc::new(receipt);
        self.admitted.insert(key, Arc::clone(&receipt));
        self.queued.push_back(QueuedToolCheck {
            ticket: super::serial_group::Ticket::register(target, &run, self.group_ready.clone()),
            check: RunningToolCheck {
                receipt,
                cancellation,
            },
            run,
            cancelled,
        });
        Ok(ids)
    }

    /// Bypass blocked verification groups without overtaking a source edit.
    pub(crate) fn advance_queue(&mut self, open: bool) {
        let mut index = 0;
        let mut barrier = false;
        while index < self.queued.len() {
            let queued = &self.queued[index];
            let cancelled =
                *queued.cancelled.borrow() || self.runner.queued_cancelled(&queued.run.id);
            let preparing = queued.check.receipt.request.purpose == CheckPurpose::Edit;
            if !cancelled
                && (!open
                    || barrier
                    || (preparing && index != 0)
                    || !self.can_start(&queued.check.receipt)
                    || queued.ticket.as_ref().is_some_and(|ticket| !ticket.ready()))
            {
                barrier |= preparing;
                index += 1;
                continue;
            }
            let queued = self
                .queued
                .remove(index)
                .expect("selected queued check exists");
            self.start_or_settle(queued, cancelled);
        }
    }

    fn start_or_settle(&mut self, queued: QueuedToolCheck, cancelled: bool) {
        let QueuedToolCheck {
            ticket,
            check,
            run,
            cancelled: invocation_cancelled,
        } = queued;
        let run_id = run.id.clone();
        let started = if cancelled {
            Err(None)
        } else {
            self.runner
                .launch_tool(run.clone(), Some(self.updates.clone()), invocation_cancelled, ticket)
                .map_err(Some)
        };
        let worker_result = started.map_err(|error| {
            self.runner
                .finish_queued(run, Some(&self.updates), error)
                .map_err(CheckRequestError::Worker)
        });
        let scope = check.receipt.scope.clone();
        self.running.insert(run_id.clone(), check);
        self.workers
            .push(Box::pin(collect_check(scope, run_id, worker_result)));
    }

    /// Resolve a receipt path from authenticated scope and tool identity, never caller-selected paths.
    fn receipt_path(
        &self,
        scope: &InvocationScope,
        call_id: &ToolCallId,
    ) -> Result<std::path::PathBuf, CheckRequestError> {
        let identity = forge_plan::digest_serialized(&(scope, call_id))
            .map_err(|error| CheckRequestError::Worker(error.into()))?;
        Ok(self
            .runner
            .root
            .join("owner-receipts")
            .join(format!("{identity}.json")))
    }

    /// Interrupt every retained run and preserve all collection futures.
    pub(crate) fn cancel_all(&self) -> Result<(), CheckRequestError> {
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
            return Err(CheckRequestError::Worker(error));
        }
        Ok(())
    }

    /// Keep outstanding requests replayable until their workers finish.
    pub(crate) fn end_scope(&mut self) {
        if let Some(scope) = self.scope.take() {
            self.retire_scope(&scope);
        }
    }

    fn retire_scope(&mut self, scope: &InvocationScope) {
        if self
            .running
            .values()
            .any(|active| &active.receipt.scope == scope)
            || self
                .queued
                .iter()
                .any(|queued| &queued.check.receipt.scope == scope)
        {
            return;
        }
        self.admitted.retain(|(invocation, _), _| invocation != scope);
    }

    /// Report whether actual worker collection is still required before replacement work.
    pub(crate) fn is_empty(&self) -> bool {
        self.running.is_empty()
    }

    /// Report whether a worker can still return a result.
    pub(crate) fn has_workers(&self) -> bool {
        !self.workers.is_empty()
    }

    /// Await one run result without holding a session state lock or a caller-command slot.
    pub(crate) async fn next(&mut self) -> Option<CheckRunResult> {
        self.workers.next().await
    }

    /// Release the run's slot after the supervisor confirms collection.
    pub(crate) fn settle(&mut self, result: &CheckRunResult) -> bool {
        if !self
            .running
            .get(&result.run_id)
            .is_some_and(|active| active.receipt.scope == result.scope)
            || !self.runner.run_collected(&result.run_id)
        {
            return false;
        }
        self.running.remove(&result.run_id);
        if self.scope.as_ref() != Some(&result.scope) {
            self.retire_scope(&result.scope);
        }
        true
    }
}

async fn collect_check(
    scope: InvocationScope,
    run_id: String,
    worker_result: Result<
        oneshot::Receiver<crate::error::Result<()>>,
        Result<(), CheckRequestError>,
    >,
) -> CheckRunResult {
    let outcome = match worker_result {
        Ok(receiver) => receiver
            .await
            .map_err(|error| CheckRequestError::Worker(error.into()))
            .and_then(|result| result.map_err(CheckRequestError::Worker)),
        Err(settled) => settled,
    };
    CheckRunResult {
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
        ids: CheckRunIds {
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
    async fn unreadable_check_record_reports_the_error_to_the_waiting_tool() -> crate::error::Result<()> {
        let root = tempfile::tempdir()?;
        let (live, scope) = session(root.path())?;
        let (updates, _receiver) = crate::session::updates::channel();
        let mut runs = ToolCheckRuns::new(live.view.check_runner.clone(), updates);
        let (request, mut reply) = check_request(&live, scope, CheckPurpose::Verify, "validate-map")?;
        let path = runs.receipt_path(request.scope(), &ToolCallId::new("validate-map")?)?;
        std::fs::create_dir_all(path.parent().context("check record needs a directory")?)?;
        std::fs::write(path, b"{")?;

        runs.accept(request);
        assert!(matches!(reply.try_recv()?, Err(CheckRequestError::Worker(_))));
        assert!(runs.is_empty());
        Ok(())
    }

    #[tokio::test]
    async fn queued_fix_preserves_start_order() -> crate::error::Result<()> {
        let root = tempfile::tempdir()?;
        let (live, scope) = session(root.path())?;
        let (updates, _receiver) = crate::session::updates::channel();
        let mut runs = ToolCheckRuns::new(live.view.check_runner.clone(), updates);
        let command = |purpose, id| check_request(&live, scope.clone(), purpose, id);
        let (active, mut active_reply) = command(CheckPurpose::Verify, "active")?;
        runs.accept(active);
        let active = active_reply.try_recv()??;
        let queued = runs.queued.pop_front().context("missing first verifier")?;
        runs.running.insert(active.run_id, queued.check);
        let (fix, mut fix_reply) = command(CheckPurpose::Edit, "fix")?;
        let (verify, mut verify_reply) = command(CheckPurpose::Verify, "last")?;
        runs.accept(fix);
        runs.accept(verify);
        let fix = fix_reply.try_recv()??;
        let verify = verify_reply.try_recv()??;
        runs.advance_queue(true);
        assert_eq!(runs.queued_count(), 2);
        assert_eq!(
            runs.runner.status(&fix.run_id, 0, false).await?.state,
            super::super::CheckState::Pending
        );
        assert_eq!(
            runs.runner.status(&verify.run_id, 0, false).await?.state,
            super::super::CheckState::Pending
        );
        let (duplicate, mut duplicate_reply) = command(CheckPurpose::Edit, "fix")?;
        runs.accept(duplicate);
        assert_eq!(duplicate_reply.try_recv()??, fix);
        assert_eq!(runs.queued_count(), 2);

        runs.runner.cancel(&fix.run_id)?;
        runs.advance_queue(false);
        let result = runs
            .next()
            .await
            .context("queued cancellation must settle")?;
        result
            .outcome
            .as_ref()
            .expect("queue cancellation should succeed");
        assert!(runs.settle(&result));
        assert_eq!(result.run_id, fix.run_id);
        let record = runs.runner.status(&fix.run_id, 0, false).await?;
        assert_eq!(record.state, super::super::CheckState::Interrupted);
        assert!(
            record
                .commands
                .iter()
                .all(|command| command.started_at_ms.is_none())
        );
        assert_eq!(runs.queued_count(), 1);
        Ok(())
    }

    // Only the supervisor can drop the process result channel.
    #[tokio::test]
    async fn lost_check_result_keeps_its_slot_until_supervisor_settlement()
    -> crate::error::Result<()> {
        let root = tempfile::tempdir()?;
        let (live, scope) = session(root.path())?;
        let runner = live.view.check_runner.clone();
        let (updates, _receiver) = crate::session::updates::channel();
        let mut runs = ToolCheckRuns::new(Arc::clone(&runner), updates);
        let (request, mut response) = check_request(&live, scope.clone(), CheckPurpose::Verify, "verify-chart")?;
        runs.accept(request);
        let run_id = response.try_recv()??.run_id;
        let queued = runs.queued.pop_front().context("missing admitted check")?;
        runs.running.insert(run_id.clone(), queued.check);
        let (sender, receiver) = oneshot::channel();
        drop(sender);
        let lost = collect_check(scope, run_id.clone(), Ok(receiver)).await;
        assert_eq!(lost.run_id, run_id);
        assert!(lost.outcome.is_err());
        runs.end_scope();
        assert!(!runs.settle(&lost));
        assert_eq!(runs.admitted.len(), 1);

        let error = crate::error::HarnessError::Rejected("verification worker failed".into());
        assert!(runner.finish_queued(queued.run, None, Some(error)).is_err());
        assert!(runs.settle(&lost));
        assert!(runs.admitted.is_empty());
        assert!(runs.is_empty());
        Ok(())
    }

    fn session(root: &std::path::Path) -> crate::error::Result<(crate::session::Session, InvocationScope)> {
        crate::session::checks::configure_fixture(root);
        let session = crate::session::Session::initialize(
            forge_provider_fixtures::catalog(),
            crate::session::test::initialize_request(root, &root.join("data"), "charts"),
        )?;
        let scope = InvocationScope::new(
            crate::session::provider::ThreadIdentity::root(&session.view.check_runner.session_id),
            "exchange",
        );
        Ok((session, scope))
    }

    fn check_request(
        session: &crate::session::Session,
        scope: InvocationScope,
        purpose: CheckPurpose,
        id: &str,
    ) -> crate::error::Result<(CheckRequest, oneshot::Receiver<Result<CheckRunIds, CheckRequestError>>)> {
        let runner = &session.view.check_runner;
        let run = runner.new_run(
            &runner.workspace,
            runner.session_placement(),
            super::super::ConfigSnapshot::in_memory(&[])?,
            None,
            Default::default(),
            "Verify chart".into(),
        )?;
        let (reply, response) = oneshot::channel();
        let check = ToolCheckRequest {
            scope,
            callback_permit: None,
            call_id: ToolCallId::new(id)?,
            request: RunRequest::Selected(super::super::SelectedChecks {
                purpose,
                ids: vec![id.into()],
                ..Default::default()
            }),
            run,
            cancelled: tokio::sync::watch::channel(false).1,
        };
        Ok((CheckRequest::Run { check: Box::new(check), reply }, response))
    }
}
