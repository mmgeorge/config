//! Deliver scoped check requests to the exchange owner without using the caller-command FIFO.

use super::{CheckPurpose, CheckSupervisor, PreparedCheckRun, RunRequest};
use crate::{broker::publication::SessionUpdateSink, provider::InvocationScope};
use forge_provider_api::control::ToolCallId;
use serde::{Deserialize, Serialize};
use std::{
    collections::{BTreeMap, BTreeSet, HashMap, VecDeque},
    sync::Arc,
};
use tokio::sync::{mpsc, oneshot};

const CAPACITY: usize = forge_protocol::MAX_PENDING_FRAMES;

/// Report normalized admission, ownership, or worker failures to the requesting tool.
#[derive(Debug)]
pub(crate) enum CheckOwnerFailure {
    Unavailable,
    StaleScope,
    ConflictingRequest,
    Worker(anyhow::Error),
}

impl std::fmt::Display for CheckOwnerFailure {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Unavailable => formatter.write_str("check owner is unavailable"),
            Self::StaleScope => formatter.write_str("check request no longer owns its invocation"),
            Self::ConflictingRequest => {
                formatter.write_str("tool-call identity was reused with different check input")
            }
            Self::Worker(error) => write!(formatter, "check operation failed: {error:#}"),
        }
    }
}
impl std::error::Error for CheckOwnerFailure {}

/// Carry only host-assigned invocation authority and normalized prepared check work.
pub(crate) struct ToolCheckRequest {
    pub(crate) scope: InvocationScope,
    pub(crate) authority: Option<crate::tools::TaskAuthority>,
    pub(crate) call_id: ToolCallId,
    pub(crate) request: RunRequest,
    pub(crate) run: PreparedCheckRun,
    pub(crate) sink: Option<SessionUpdateSink>,
    pub(crate) cancelled: tokio::sync::watch::Receiver<bool>,
    pub(crate) launch_hold: crate::agent::AgentLaunchHold,
    pub(crate) reply: oneshot::Sender<Result<String, CheckOwnerFailure>>,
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
pub(crate) enum AutomaticCheckRequest {
    Requested(oneshot::Sender<Result<CheckCompletionOutcome, CheckOwnerFailure>>),
    Prepared(
        Box<(
            crate::broker::AutomaticCheckTransaction,
            crate::broker::AutomaticCheckAction,
        )>,
    ),
}

impl AutomaticCheckRequest {
    pub(crate) fn reject(self) {
        match self {
            Self::Requested(reply) => {
                let _ = reply.send(Err(CheckOwnerFailure::Unavailable));
            }
            Self::Prepared(_) => tracing::error!("Automatic check owner closed before admission"),
        }
    }
}

/// Preserve the existing completion projection while the owner retains its workflow transaction.
pub(crate) struct CheckCompletionOutcome {
    pub(crate) value: serde_json::Value,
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
        authority: Option<crate::tools::TaskAuthority>,
        call_id: ToolCallId,
        request: RunRequest,
        run: PreparedCheckRun,
        sink: Option<SessionUpdateSink>,
        cancelled: tokio::sync::watch::Receiver<bool>,
        launch_hold: crate::agent::AgentLaunchHold,
    ) -> Result<String, CheckOwnerFailure> {
        let (reply, receiver) = oneshot::channel();
        self.send(CheckOwnerEvent::StartTool(Box::new(ToolCheckRequest {
            scope,
            authority,
            call_id,
            request,
            run,
            sink,
            cancelled,
            launch_hold,
            reply,
        })))
        .await?;
        receiver.await.map_err(|_| CheckOwnerFailure::Unavailable)?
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
        receiver.await.map_err(|_| CheckOwnerFailure::Unavailable)?
    }

    /// Ask the owner to drive automatic completion checks and any resulting repair work.
    pub(crate) async fn complete(&self) -> Result<CheckCompletionOutcome, CheckOwnerFailure> {
        let (reply, receiver) = oneshot::channel();
        self.send(CheckOwnerEvent::CompleteAutomatic(
            AutomaticCheckRequest::Requested(reply),
        ))
        .await?;
        receiver.await.map_err(|_| CheckOwnerFailure::Unavailable)?
    }

    async fn send(&self, event: CheckOwnerEvent) -> Result<(), CheckOwnerFailure> {
        self.sender
            .send(event)
            .await
            .map_err(|_| CheckOwnerFailure::Unavailable)
    }
}

/// Read every tool-run receipt under one check runner root.
fn receipts(root: &std::path::Path) -> anyhow::Result<Vec<CheckToolReceipt>> {
    let directory = root.join("owner-receipts");
    if !directory.try_exists()? {
        return Ok(Vec::new());
    }
    let mut receipts = Vec::new();
    for entry in std::fs::read_dir(directory)? {
        let path = entry?.path();
        if path.extension().is_none_or(|extension| extension != "json") {
            continue;
        }
        receipts.push(crate::codec::from_slice(&std::fs::read(path)?)?);
    }
    Ok(receipts)
}

/// Preserve native admission evidence across a host restart without replaying a reserved operation.
#[derive(Deserialize, Serialize)]
struct CheckToolReceipt {
    scope: InvocationScope,
    call_id: ToolCallId,
    request: RunRequest,
    run_id: String,
    state: CheckToolReceiptState,
    #[serde(default)]
    result_generation: u64,
}

impl CheckToolReceipt {
    /// Replay admitted identity only when original authenticated scope and normalized intent match.
    fn replay(
        &self,
        scope: &InvocationScope,
        call_id: &ToolCallId,
        request: &RunRequest,
    ) -> Result<String, CheckOwnerFailure> {
        if &self.scope != scope
            || &self.call_id != call_id
            || crate::codec::to_vec(&self.request)
                .map_err(|error| CheckOwnerFailure::Worker(error.into()))?
                != crate::codec::to_vec(request)
                    .map_err(|error| CheckOwnerFailure::Worker(error.into()))?
        {
            return Err(CheckOwnerFailure::ConflictingRequest);
        }
        match self.state {
            CheckToolReceiptState::Admitted => Ok(self.run_id.clone()),
            CheckToolReceiptState::Reserved | CheckToolReceiptState::Rejected => {
                Err(CheckOwnerFailure::Unavailable)
            }
        }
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
    published_queue: Vec<String>,
    runner: Arc<CheckSupervisor>,
    queued: VecDeque<QueuedToolCheck>,
    scopes: HashMap<String, (InvocationScope, CheckPurpose)>,
    admitted: HashMap<(InvocationScope, ToolCallId), (Vec<u8>, String)>,
    workers: tokio::task::JoinSet<CheckOwnerCompletion>,
}

struct QueuedToolCheck {
    scope: InvocationScope,
    purpose: CheckPurpose,
    run: PreparedCheckRun,
    sink: Option<SessionUpdateSink>,
    cancelled: tokio::sync::watch::Receiver<bool>,
    launch_hold: crate::agent::AgentLaunchHold,
}

/// Report actual process collection with its original invocation identity.
pub(crate) struct CheckOwnerCompletion {
    pub(crate) scope: InvocationScope,
    pub(crate) run_id: String,
    pub(crate) outcome: Result<(), CheckOwnerFailure>,
}

/// Share the current generation of tool admissions between delivery and response presentation.
#[derive(Default)]
pub(super) struct CheckResultSources(std::sync::Mutex<Option<CheckResultSourceIndex>>);

struct CheckResultSourceIndex {
    generation: u64,
    runs_by_exchange: BTreeMap<String, BTreeSet<String>>,
}

impl CheckSupervisor {
    /// Capture result dependencies before admitting an assistant message or its final role.
    pub(crate) fn pending_response_checks(
        &self,
        store: &crate::storage::SqliteStore,
        exchange: &crate::exchange::Exchange,
        event: &forge_provider_api::ProviderEvent,
    ) -> anyhow::Result<Vec<String>> {
        use forge_provider_api::{
            AgentMessageRole, ItemEvent, ItemStart, MessageClassification, MessageItemEvent,
            ProviderEvent,
        };
        if !matches!(
            event,
            ProviderEvent::Item {
                event: ItemEvent::Started(ItemStart::AgentMessage(_))
                    | ItemEvent::Message {
                        event: MessageItemEvent::Classified(MessageClassification::Known(
                            AgentMessageRole::Response
                        ))
                    },
                ..
            }
        ) {
            return Ok(Vec::new());
        }
        self.pending_exchange_checks(store, exchange)
    }

    /// Get admitted checks whose complete results have not reached their exchange.
    pub(crate) fn pending_exchange_checks(
        &self,
        store: &crate::storage::SqliteStore,
        exchange: &crate::exchange::Exchange,
    ) -> anyhow::Result<Vec<String>> {
        if store.uses_event_history() {
            return store.pending_event_check_results(&exchange.session_id, &exchange.id);
        }
        self.read_result_sources(|source| {
            source
                .runs_by_exchange
                .get(&exchange.id)
                .into_iter()
                .flatten()
                .filter(|run| !exchange.has_complete_check_result(run))
                .cloned()
                .collect()
        })
    }

    fn read_result_sources<T>(
        &self,
        read: impl FnOnce(&CheckResultSourceIndex) -> T,
    ) -> anyhow::Result<T> {
        let mut sources = self
            .result_sources
            .0
            .lock()
            .map_err(|_| anyhow::anyhow!("check result sources lock poisoned"))?;
        if sources.is_none() {
            let generation = result_generation(&self.root)?;
            let mut runs_by_exchange = BTreeMap::<String, BTreeSet<String>>::new();
            for receipt in self.result_receipts()? {
                if matches!(receipt.state, CheckToolReceiptState::Admitted)
                    && receipt.result_generation == generation
                {
                    runs_by_exchange
                        .entry(receipt.scope.exchange_id.as_str().to_owned())
                        .or_default()
                        .insert(receipt.run_id);
                }
            }
            *sources = Some(CheckResultSourceIndex {
                generation,
                runs_by_exchange,
            });
        }
        Ok(read(sources.as_ref().expect("loaded check result sources")))
    }

    /// List admitted runs whose result authority Stop retired, ordered by run ID.
    pub(super) fn retired_runs(&self) -> anyhow::Result<Vec<String>> {
        if crate::storage::database::EVENT_HISTORY_ACTIVE
            && crate::storage::state::database(&self.data_root).exists()
        {
            return crate::storage::HistoryReader::current(&self.data_root)?
                .retired_event_check_results(&self.session_id);
        }
        let generation = result_generation(&self.root)?;
        if generation == 0 {
            return Ok(Vec::new());
        }
        let mut retired: Vec<_> = self
            .result_receipts()?
            .into_iter()
            .filter(|receipt| {
                matches!(receipt.state, CheckToolReceiptState::Admitted)
                    && receipt.result_generation < generation
            })
            .map(|receipt| receipt.run_id)
            .collect();
        retired.sort();
        Ok(retired)
    }

    fn result_receipts(&self) -> anyhow::Result<Vec<CheckToolReceipt>> {
        match self.indexed_tool_receipts(None)? {
            Some(receipts) => Ok(receipts),
            None => receipts(&self.root),
        }
    }

    /// Read only committed admissions when the session uses indexed history.
    fn indexed_tool_receipts(
        &self,
        exchange_id: Option<&str>,
    ) -> anyhow::Result<Option<Vec<CheckToolReceipt>>> {
        if !crate::storage::state::database(&self.data_root).exists() {
            return Ok(None);
        }
        let store = crate::storage::HistoryReader::current(&self.data_root)?;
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

    /// Index a newly admitted receipt without rereading previous admissions.
    fn retain_result_source(&self, receipt: &CheckToolReceipt) {
        let mut sources = self
            .result_sources
            .0
            .lock()
            .expect("check result sources lock poisoned");
        let Some(index) = sources.as_mut() else {
            return;
        };
        if index.generation != receipt.result_generation {
            *sources = None;
            return;
        }
        index
            .runs_by_exchange
            .entry(receipt.scope.exchange_id.as_str().to_owned())
            .or_default()
            .insert(receipt.run_id.clone());
    }

    fn invalidate_result_sources(&self) {
        *self
            .result_sources
            .0
            .lock()
            .expect("check result sources lock poisoned") = None;
    }
}

#[cfg(test)]
pub(crate) mod test_support {
    use super::*;

    /// Register fixture evidence through the same result-source index as a live admission.
    pub(crate) fn retain_admission(runner: &CheckSupervisor, payload: &[u8]) -> anyhow::Result<()> {
        let receipt = crate::codec::from_slice::<CheckToolReceipt>(payload)?;
        anyhow::ensure!(matches!(receipt.state, CheckToolReceiptState::Admitted));
        runner.retain_result_source(&receipt);
        Ok(())
    }

    /// Construct check ownership with an independent worker whose collection the fixture controls.
    pub(crate) fn held_worker(
        runner: Arc<CheckSupervisor>,
    ) -> (CheckOwnerRuns, tokio::sync::oneshot::Sender<()>) {
        let scope = InvocationScope::new(
            crate::provider::ThreadOwner::root(&runner.session_id),
            "check-exchange",
        );
        let mut owner = CheckOwnerRuns::new(runner);
        let (complete, held) = tokio::sync::oneshot::channel();
        owner.workers.spawn(async move {
            let _ = held.await;
            CheckOwnerCompletion {
                scope,
                run_id: "independent-check".into(),
                outcome: Ok(()),
            }
        });
        (owner, complete)
    }
}

impl CheckOwnerRuns {
    pub(crate) fn result_sources(&self) -> anyhow::Result<Vec<(String, String)>> {
        self.runner.read_result_sources(|source| {
            source
                .runs_by_exchange
                .iter()
                .flat_map(|(exchange, runs)| {
                    runs.iter().map(move |run| (run.clone(), exchange.clone()))
                })
                .collect()
        })
    }

    /// Clear an inbox restored after Stop advanced its result generation.
    pub(crate) fn recover_retired_inputs(
        &self,
        inbox: &crate::input::SessionInputQueue,
    ) -> anyhow::Result<()> {
        if inbox.snapshot()?.messages.is_empty() {
            return Ok(());
        }
        let retired = self.runner.retired_runs()?.into_iter().collect();
        inbox.retire_stopped_check_inputs(Some(&retired))
    }

    /// Retire the result authority of every tool check admitted before an explicit Stop.
    pub(crate) fn retire_results(&self) -> anyhow::Result<()> {
        let no_results = if crate::storage::database::EVENT_HISTORY_ACTIVE {
            self.runner
                .read_result_sources(|sources| sources.runs_by_exchange.is_empty())?
        } else {
            !self.runner.root.join("owner-receipts").try_exists()?
        };
        if no_results {
            return Ok(());
        }
        let generation = result_generation(&self.runner.root)?
            .checked_add(1)
            .ok_or_else(|| anyhow::anyhow!("check result generation exhausted"))?;
        write_receipt(
            &self.runner.root.join("check-result-generation.json"),
            &generation,
        )?;
        self.runner.invalidate_result_sources();
        Ok(())
    }

    /// Require observed worker collection before publishing terminal run evidence.
    pub(crate) fn is_collected(&self, run_id: &str) -> bool {
        !self.scopes.contains_key(run_id) && !self.queued.iter().any(|check| check.run.id == run_id)
    }

    /// Count accepted checks still waiting for execution.
    pub(crate) fn queued_count(&self) -> usize {
        self.queued.len()
    }

    fn can_start(&self, purpose: CheckPurpose) -> bool {
        !self
            .scopes
            .values()
            .any(|(_, active)| *active == CheckPurpose::Prepare || purpose == CheckPurpose::Prepare)
    }

    /// Create process ownership for one session's check supervisor.
    pub(crate) fn new(runner: Arc<CheckSupervisor>) -> Self {
        Self {
            published_queue: Vec::new(),
            runner,
            queued: VecDeque::new(),
            scopes: HashMap::new(),
            admitted: HashMap::new(),
            workers: tokio::task::JoinSet::new(),
        }
    }

    /// Publish only changes to the owner's waiting check selections.
    pub(crate) fn publish_queue(&mut self, sink: &SessionUpdateSink) -> anyhow::Result<()> {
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
            launch_hold,
        } = request;
        let key = (scope.clone(), call_id.clone());
        let fingerprint = crate::codec::to_vec(&request)
            .map_err(|error| CheckOwnerFailure::Worker(error.into()))?;
        if let Some((previous, run_id)) = self.admitted.get(&key) {
            let result = if previous == &fingerprint {
                Ok(run_id.clone())
            } else {
                Err(CheckOwnerFailure::ConflictingRequest)
            };
            let _ = reply.send(result);
            return Ok(());
        }
        let receipt_path = self.receipt_path(&scope, &call_id)?;
        let indexed = self
            .runner
            .indexed_tool_receipts(Some(scope.exchange_id.as_str()))
            .map_err(CheckOwnerFailure::Worker)?;
        if let Some(receipt) = indexed.as_ref().and_then(|receipts| {
            receipts
                .iter()
                .find(|receipt| receipt.scope == scope && receipt.call_id == call_id)
        }) {
            let _ = reply.send(receipt.replay(&scope, &call_id, &request));
            return Ok(());
        }
        if receipt_path.exists() {
            let receipt: CheckToolReceipt = crate::codec::from_slice(
                &std::fs::read(&receipt_path)
                    .map_err(|error| CheckOwnerFailure::Worker(error.into()))?,
            )
            .map_err(|error| CheckOwnerFailure::Worker(error.into()))?;
            let result = if indexed.is_some() {
                Err(CheckOwnerFailure::Unavailable)
            } else {
                receipt.replay(&scope, &call_id, &request)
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
        let purpose = request.purpose;
        let mut receipt = CheckToolReceipt {
            scope: scope.clone(),
            call_id,
            request,
            run_id: run.id.clone(),
            state: CheckToolReceiptState::Reserved,
            result_generation: result_generation(&self.runner.root)
                .map_err(CheckOwnerFailure::Worker)?,
        };
        write_receipt(&receipt_path, &receipt).map_err(CheckOwnerFailure::Worker)?;
        receipt.state = CheckToolReceiptState::Admitted;
        let encoded = crate::codec::to_vec(&receipt)
            .map_err(|error| CheckOwnerFailure::Worker(error.into()))?;
        if let Err(error) = self.runner.queue_tool(&run, &encoded) {
            receipt.state = CheckToolReceiptState::Rejected;
            write_receipt(&receipt_path, &receipt).map_err(CheckOwnerFailure::Worker)?;
            let _ = reply.send(Err(CheckOwnerFailure::Worker(error)));
            return Ok(());
        }
        let run_id = run.id.clone();
        let receipt_commit = if indexed.is_some() {
            if let Err(error) = write_receipt(&receipt_path, &receipt) {
                tracing::warn!(target: "forge::checks", run_id = %run_id, error = %format!("{error:#}"),
                    "could not refresh check receipt file after indexed admission");
            }
            Ok(())
        } else {
            write_receipt(&receipt_path, &receipt)
        };
        if let Err(error) = receipt_commit {
            let message = format!("could not retain queued check receipt: {error:#}");
            let settled = self.runner.finish_queued(run, sink.as_ref(), Some(error));
            let _ = reply.send(Err(CheckOwnerFailure::Worker(anyhow::anyhow!(message))));
            return settled.map_err(CheckOwnerFailure::Worker);
        }
        self.runner.retain_result_source(&receipt);
        self.admitted.insert(key, (fingerprint, run_id.clone()));
        self.queued.push_back(QueuedToolCheck {
            scope,
            purpose,
            run,
            sink,
            cancelled,
            launch_hold,
        });
        let _ = reply.send(Ok(run_id));
        Ok(())
    }

    /// Collect cancelled requests and start the ready prefix in queue order.
    pub(crate) fn advance_queue(&mut self, open: bool) {
        let mut index = 0;
        while index < self.queued.len() {
            let check = &self.queued[index];
            let cancelled =
                *check.cancelled.borrow() || self.runner.queued_cancelled(&check.run.id);
            if !cancelled && !(open && index == 0 && self.can_start(check.purpose)) {
                index += 1;
                continue;
            }
            let QueuedToolCheck {
                scope,
                purpose,
                run,
                sink,
                cancelled: invocation_cancelled,
                launch_hold,
            } = self
                .queued
                .remove(index)
                .expect("selected queued check exists");
            let run_id = run.id.clone();
            let started = if cancelled {
                Err(None)
            } else {
                self.runner
                    .launch_tool(run.clone(), sink.clone(), invocation_cancelled)
                    .map(|(_, receiver)| receiver)
                    .map_err(Some)
            };
            let completion = started.map_err(|error| {
                self.runner
                    .finish_queued(run, sink.as_ref(), error)
                    .map_err(CheckOwnerFailure::Worker)
            });
            self.scopes.insert(run_id.clone(), (scope.clone(), purpose));
            self.workers.spawn(async move {
                let outcome = match completion {
                    Ok(receiver) => receiver
                        .await
                        .map_err(|_| CheckOwnerFailure::Unavailable)
                        .and_then(|result| {
                            result
                                .map(|_| ())
                                .map_err(|error| CheckOwnerFailure::Worker(anyhow::anyhow!(error)))
                        }),
                    Err(settled) => settled,
                };
                drop(launch_hold);
                CheckOwnerCompletion {
                    scope,
                    run_id,
                    outcome,
                }
            });
        }
    }

    /// Resolve a receipt path from authenticated scope and tool identity, never caller-selected paths.
    fn receipt_path(
        &self,
        scope: &InvocationScope,
        call_id: &ToolCallId,
    ) -> Result<std::path::PathBuf, CheckOwnerFailure> {
        let identity = crate::codec::to_vec(&(scope, call_id))
            .map_err(|error| CheckOwnerFailure::Worker(error.into()))?;
        Ok(self
            .runner
            .root
            .join("owner-receipts")
            .join(format!("{}.json", crate::plan::digest(&identity))))
    }

    /// Interrupt every retained run and preserve all collection futures.
    pub(crate) fn cancel_all(&self) -> Result<(), CheckOwnerFailure> {
        let mut failures = Vec::new();
        for run_id in self
            .scopes
            .keys()
            .chain(self.queued.iter().map(|check| &check.run.id))
        {
            if let Err(error) = self.runner.cancel_for_collection(run_id) {
                failures.push(format!("{run_id}: {error:#}"));
            }
        }
        if !failures.is_empty() {
            failures.sort_unstable();
            return Err(CheckOwnerFailure::Worker(anyhow::anyhow!(
                "could not cancel check runs: {}",
                failures.join(", ")
            )));
        }
        Ok(())
    }

    /// Release replay receipts only after the owner retires the invocation and its workers are collected.
    pub(crate) fn retire_scope(
        &mut self,
        scope: &InvocationScope,
    ) -> Result<(), CheckOwnerFailure> {
        if self.scopes.values().any(|(active, _)| active == scope)
            || self.queued.iter().any(|check| &check.scope == scope)
        {
            return Err(CheckOwnerFailure::Unavailable);
        }
        self.admitted.retain(|(owner, _), _| owner != scope);
        Ok(())
    }

    /// Report whether actual worker collection is still required before replacement work.
    pub(crate) fn is_empty(&self) -> bool {
        self.workers.is_empty()
    }

    /// Await one worker completion without retaining a broker lock or a caller-command slot.
    pub(crate) async fn next(
        &mut self,
    ) -> Option<Result<CheckOwnerCompletion, tokio::task::JoinError>> {
        self.workers.join_next().await
    }

    /// Release invocation ownership only after the owner processes actual collection.
    pub(crate) fn settle(&mut self, completion: &CheckOwnerCompletion) {
        if self
            .scopes
            .get(&completion.run_id)
            .is_some_and(|(scope, _)| scope == &completion.scope)
        {
            self.scopes.remove(&completion.run_id);
        }
    }
}

fn result_generation(root: &std::path::Path) -> anyhow::Result<u64> {
    match std::fs::read(root.join("check-result-generation.json")) {
        Ok(bytes) => Ok(crate::codec::from_slice(&bytes)?),
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => Ok(0),
        Err(error) => Err(error.into()),
    }
}

/// Commit admission evidence before acknowledging a start or allowing it to be replayed.
fn write_receipt(path: &std::path::Path, receipt: &impl Serialize) -> anyhow::Result<()> {
    use std::io::Write;
    let directory = path
        .parent()
        .ok_or_else(|| anyhow::anyhow!("check receipt has no parent"))?;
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

#[cfg(test)]
mod tests {
    use super::*;
    use anyhow::Context;

    /// A saved terminal result cannot become a notification before its worker is collected.
    #[test]
    fn result_sources_wait_for_owner_collection() -> anyhow::Result<()> {
        let root = tempfile::tempdir()?;
        crate::checks::configure_fixture(root.path());
        let broker = crate::broker::HarnessBroker::initialize(serde_json::from_value(
            serde_json::json!({
                "workspace":root.path(),"data_root":root.path().join("data"),"client_id":"collection",
                "provider":{"kind":"mock","command":[]}
            }),
        )?)?;
        let mut owner = CheckOwnerRuns::new(broker.checks());
        let thread = crate::provider::ThreadOwner::root(&owner.runner.session_id);
        let scope = InvocationScope::new(thread.clone(), "exchange");
        let call = ToolCallId::new("call")?;
        retain_fixture_receipt(
            &owner,
            &CheckToolReceipt {
                scope: scope.clone(),
                call_id: call,
                request: RunRequest::default(),
                run_id: "run".into(),
                state: CheckToolReceiptState::Admitted,
                result_generation: 0,
            },
        )?;
        owner
            .scopes
            .insert("run".into(), (scope.clone(), CheckPurpose::Verify));
        assert_eq!(
            owner.result_sources()?,
            vec![("run".into(), "exchange".into())]
        );
        assert!(!owner.is_collected("run"));
        owner.settle(&CheckOwnerCompletion {
            scope,
            run_id: "run".into(),
            outcome: Ok(()),
        });
        assert!(owner.is_collected("run"));
        assert_eq!(
            owner.result_sources()?,
            vec![("run".into(), "exchange".into())]
        );
        let other = InvocationScope::new(thread, "other");
        let other_call = ToolCallId::new("other-call")?;
        let receipt = CheckToolReceipt {
            scope: other.clone(),
            call_id: other_call.clone(),
            request: RunRequest::default(),
            run_id: "other-run".into(),
            state: CheckToolReceiptState::Admitted,
            result_generation: 0,
        };
        retain_fixture_receipt(&owner, &receipt)?;
        owner.runner.retain_result_source(&receipt);
        owner.runner.retain_result_source(&receipt);

        let receipt_directory = owner.runner.root.join("owner-receipts");
        let unreadable = receipt_directory.join("unrelated.json");
        if receipt_directory.is_dir() {
            std::fs::write(&unreadable, b"invalid receipt")?;
        }
        let store = crate::storage::HistoryReader::current(&owner.runner.data_root)?;
        for (exchange, expected) in [("exchange", "run"), ("other", "other-run")] {
            let mut exchange = crate::storage::test::running_exchange(exchange);
            exchange.session_id.clone_from(&owner.runner.session_id);
            assert_eq!(
                owner.runner.pending_exchange_checks(&store, &exchange)?,
                [expected.to_owned()]
            );
        }
        assert_eq!(
            owner.result_sources()?,
            [
                ("run".to_owned(), "exchange".to_owned()),
                ("other-run".to_owned(), "other".to_owned()),
            ]
        );
        if unreadable.is_file() {
            std::fs::remove_file(unreadable)?;
        }
        assert!(owner.runner.retired_runs()?.is_empty());
        if store.uses_event_history() {
            let mut writer = crate::storage::SqliteStore::open(&owner.runner.data_root)?;
            for exchange in ["exchange", "other"] {
                let mut exchange = store.load_exchange(exchange)?.context("check owner")?;
                exchange.cancellation_requested = true;
                exchange.finish(crate::exchange::ExchangeOutcome::Cancelled, 5)?;
                writer.save_event_stopped_exchange(&exchange)?;
            }
        } else {
            owner.retire_results()?;
            assert!(owner.result_sources()?.is_empty());
        }
        // The Stop retired the run, so the check tools can tell the model not to wait for it.
        assert_eq!(owner.runner.retired_runs()?, ["other-run", "run"]);
        Ok(())
    }

    /// Commit an admission through the active backend without starting a check process.
    fn retain_fixture_receipt(
        owner: &CheckOwnerRuns,
        receipt: &CheckToolReceipt,
    ) -> anyhow::Result<()> {
        let mut store = crate::storage::SqliteStore::open(&owner.runner.data_root)?;
        if !store.uses_event_history() {
            return write_receipt(
                &owner.receipt_path(&receipt.scope, &receipt.call_id)?,
                receipt,
            );
        }
        let session = &owner.runner.session_id;
        let exchange_id = receipt.scope.exchange_id.as_str();
        let mut exchange = crate::storage::test::running_exchange(exchange_id);
        exchange.session_id.clone_from(session);
        exchange.agent_id = crate::session::HarnessSession::primary_agent_id(session);
        exchange.ordinal = store.next_exchange_ordinal(session)?;
        store.save_event_exchange_opening(&exchange)?;
        let run: super::super::CheckRun = serde_json::from_value(serde_json::json!({
            "id": receipt.run_id,
            "owner": {"kind": "exchange", "session_id": session, "exchange_id": exchange_id, "node_count": 0},
            "revision": 0, "shell": "system", "executable": null, "workspace": ".",
            "environment_digest": "test", "started_at_ms": 1, "completed_at_ms": null,
            "state": "running", "progress": crate::plan::execution::SemanticProgress::default(),
            "workspace_identity": null, "workspace_digest": {}, "commands": []
        }))?;
        assert!(store.event_check_write(&run, Some(&crate::codec::to_vec(receipt)?))?);
        Ok(())
    }

    /// A waiting fix has an immediately usable ID and prevents a later reader from passing it.
    #[tokio::test]
    async fn queued_fix_preserves_start_order() -> anyhow::Result<()> {
        let root = tempfile::tempdir()?;
        crate::checks::configure_fixture(root.path());
        let broker =
            crate::broker::HarnessBroker::initialize(serde_json::from_value(serde_json::json!({
                "workspace":root.path(),"data_root":root.path().join("data"),"client_id":"ordered",
                "provider":{"kind":"mock","command":[]}
            }))?)?;
        let mut owner = CheckOwnerRuns::new(broker.checks());
        let scope = InvocationScope::new(
            crate::provider::ThreadOwner::root(&owner.runner.session_id),
            "exchange",
        );
        let command = |purpose, id| -> anyhow::Result<_> {
            let request = RunRequest::Selected(super::super::SelectedChecks {
                purpose,
                ..Default::default()
            });
            let runner = broker.checks();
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
                    launch_hold: broker.agent_coordinator().hold_launches()?,
                    reply,
                })),
                response,
            ))
        };
        owner
            .scopes
            .insert("active".into(), (scope.clone(), CheckPurpose::Verify));
        let (fix, mut fix_reply) = command(CheckPurpose::Prepare, "fix")?;
        let (verify, mut verify_reply) = command(CheckPurpose::Verify, "last")?;
        owner.accept(fix)?;
        owner.accept(verify)?;
        let fix = fix_reply.try_recv()??;
        let verify = verify_reply.try_recv()??;
        owner.advance_queue(true);
        assert_eq!(owner.queued_count(), 2);
        assert_eq!(
            owner.runner.status(&fix, 0, false).await?.state,
            super::super::CheckState::Pending
        );
        assert_eq!(
            owner.runner.status(&verify, 0, false).await?.state,
            super::super::CheckState::Pending
        );
        let (duplicate, mut duplicate_reply) = command(CheckPurpose::Prepare, "fix")?;
        owner.accept(duplicate)?;
        assert_eq!(duplicate_reply.try_recv()??, fix);
        assert_eq!(owner.queued_count(), 2);

        owner.runner.cancel(&fix)?;
        owner.advance_queue(false);
        let completion = owner
            .next()
            .await
            .context("queued cancellation must settle")??;
        completion
            .outcome
            .as_ref()
            .expect("queue cancellation should succeed");
        owner.settle(&completion);
        assert_eq!(completion.run_id, fix);
        let record = owner.runner.status(&fix, 0, false).await?;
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

    /// Reopening a receipt replays admitted work, rejects conflicting intent, and never replays uncertainty.
    #[test]
    fn durable_tool_receipt_retains_admission_and_uncertain_start() -> anyhow::Result<()> {
        let root = tempfile::tempdir()?;
        let path = root.path().join("receipt.json");
        let scope = InvocationScope::new(
            crate::provider::ThreadOwner::root("checks-test"),
            "exchange",
        );
        let call_id = ToolCallId::new("call-1")?;
        let request = RunRequest::default();
        let mut receipt = CheckToolReceipt {
            scope: scope.clone(),
            call_id: call_id.clone(),
            request: request.clone(),
            run_id: "original-run".into(),
            state: CheckToolReceiptState::Reserved,
            result_generation: 0,
        };
        write_receipt(&path, &receipt)?;
        let reopened: CheckToolReceipt = crate::codec::from_slice(&std::fs::read(&path)?)?;
        assert!(matches!(
            reopened.replay(&scope, &call_id, &request),
            Err(CheckOwnerFailure::Unavailable)
        ));
        receipt.state = CheckToolReceiptState::Admitted;
        write_receipt(&path, &receipt)?;
        let reopened: CheckToolReceipt = crate::codec::from_slice(&std::fs::read(&path)?)?;
        assert_eq!(reopened.replay(&scope, &call_id, &request)?, "original-run");
        let changed = RunRequest::Selected(super::super::SelectedChecks {
            ids: vec!["different-check".into()],
            ..Default::default()
        });
        assert!(matches!(
            reopened.replay(&scope, &call_id, &changed),
            Err(CheckOwnerFailure::ConflictingRequest)
        ));
        Ok(())
    }
}
