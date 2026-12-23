use std::collections::HashMap;
use std::future::{Future, poll_fn};
use std::panic::{AssertUnwindSafe, catch_unwind};
use std::path::PathBuf;
use std::sync::atomic::Ordering;
use std::sync::{Arc, Mutex};
use std::time::{Duration, SystemTime, UNIX_EPOCH};

use crate::error::{Context, GithubError, Result, bail, ensure};
use serde::{Deserialize, Serialize};
use tokio::sync::oneshot;
use tokio::task::JoinSet;

use crate::issue_store::IssueStore;
use crate::lease::RepositoryLease;
use crate::metadata::{MetadataRequest, MetadataStore, RepositoryMetadata};
use crate::model::{
    DetailOutput, DetailRecord, DetailsOutput, GithubRepositoryId, IssueDetail, PageInput,
    RepoSyncState, SnapshotState, SyncScope, UpsertOutput,
};
use crate::pull_request::{PullRequestOperation, PullRequestRequest, PullRequestResult};
use crate::queue::{
    MAX_REMOTE_OPERATIONS, RemoteCompletion, RemoteIntent, RemoteOperation, RemoteQueue,
    RemoteResource, RemoteScope,
};
pub use crate::remote::ProjectEditOutcome;
use crate::remote::projects::{FieldValue, Projects};
use crate::remote::{GithubClient, GithubRemote, IssueDetailRequest, ProjectChange};
use crate::sync::{SyncOutcome, SyncProgress, SyncRequest};

/// Classifies a failure only when the caller proves no remote mutation was dispatched.
pub fn not_started(failure: GithubError) -> GithubError {
    failure.not_started()
}

const MAX_STORAGE_JOBS: usize = 8;
const MAX_REMOTE_JOBS: usize = 16;

/// Select a guarded write or a read-only reconciliation.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq)]
#[serde(rename_all = "snake_case")]
pub enum ProjectEditMode {
    /// Apply the edit after checking its baseline.
    #[default]
    Apply,
    /// Read the remote state without resubmitting the mutation.
    Reconcile,
}

/// One desired project membership or field edit and its original value.
pub struct ProjectEdit {
    /// Validated target and desired change.
    pub change: ProjectChange,
    /// Original field value, absent for unset fields and membership changes.
    pub baseline: Option<FieldValue>,
    /// Whether the caller authorizes a write.
    pub mode: ProjectEditMode,
}

/// Issue storage operation with owned inputs retained for the blocking worker's lifetime.
#[derive(Debug, Deserialize)]
#[serde(tag = "operation", rename_all = "snake_case", deny_unknown_fields)]
pub enum IssueOperation {
    /// Query one page of open issues, without loading descriptions.
    Search {
        search: Box<crate::issue_store::IssueSearch>,
    },
    /// Commits one issue page and its synchronization state.
    UpsertPage { scope: SyncScope, page: PageInput },
    /// Reads repository synchronization state.
    State {},
    /// Removes current-format repository data under exclusive operation ownership.
    DeleteCache {},
    /// Reads one issue detail, including explicit cache misses.
    Detail { number: u64 },
    /// Reads issue details in request order.
    Details { number: Vec<u64> },
    /// Commits a remote issue detail.
    UpsertDetail {
        number: u64,
        detail: Box<DetailRecord>,
    },
    /// Atomically publishes completion metadata to a local file.
    PublishSnapshot {
        state: SnapshotState,
        output: PathBuf,
    },
    /// Reconciles the completion file against the committed issue-state revision.
    ReconcileSnapshot {
        state: SnapshotState,
        output: PathBuf,
    },
}

/// Typed storage result serialized using the existing command payload shape.
#[derive(Debug, Serialize)]
#[serde(untagged)]
pub enum IssueResult {
    Search(crate::issue_store::SearchOutput),
    /// Issue state and whether its completion file was repaired before returning.
    Reconciled(Box<crate::model::SnapshotRecovery>),
    /// Committed page count and synchronization state.
    UpsertPage(Box<UpsertOutput>),
    /// Persisted repository synchronization state.
    State(Box<RepoSyncState>),
    /// Cached detail or explicit miss.
    Detail(DetailOutput),
    /// Ordered detail lookup results.
    Details(DetailsOutput),
    /// Normalized committed detail.
    UpsertDetail(DetailRecord),
    /// Number of completion records published to disk.
    Published {
        issue_count: usize,
    },
    /// Whether a repository directory existed and was removed.
    Deleted {
        deleted: bool,
    },
}

/// Retains issue storage work independently of callers and closes admission during shutdown.
///
/// Construction opens no files and needs no executor. At most eight admitted blocking storage jobs
/// and two async remote read jobs exist, plus 64 queued or running remote mutation jobs. Bounds
/// include completed-but-uncollected jobs. Dropping a
/// request receiver does not cancel its admitted work. Remote implementations retain native process
/// ownership independently of the read futures supplied to the sync lifecycle.
#[derive(Clone, Default)]
pub struct GithubService {
    storage: Arc<StorageTaskStore>,
    mutation: RemoteQueue,
    recovery: Arc<std::sync::OnceLock<crate::recovery::RecoveryStore>>,
}

#[derive(Default)]
struct StorageTaskStore {
    state: Mutex<StorageTaskState>,
    drainage: tokio::sync::Mutex<()>,
    closed: tokio::sync::Notify,
}

#[derive(Default)]
struct StorageTaskState {
    closed: bool,
    task: JoinSet<()>,
    remote_task: JoinSet<()>,
    mutation_task: JoinSet<()>,
    failed_jobs: usize,
    repository: HashMap<PathBuf, RepositoryActivity>,
}

enum RepositoryActivity {
    Operation(usize),
    Deletion,
}

struct RepositoryAdmission {
    storage: Arc<StorageTaskStore>,
    directory: PathBuf,
}

impl Drop for RepositoryAdmission {
    fn drop(&mut self) {
        let mut state = self
            .storage
            .state
            .lock()
            .expect("GitHub storage state poisoned");
        match state.repository.get_mut(&self.directory) {
            Some(RepositoryActivity::Operation(count)) if *count > 1 => *count -= 1,
            _ => {
                state.repository.remove(&self.directory);
            }
        }
    }
}

/// Native storage ownership remaining after a shutdown attempt.
#[derive(Debug, PartialEq, Eq)]
pub struct StorageShutdown {
    /// Admitted jobs whose completion has not been collected.
    pub unfinished_jobs: usize,
    /// Task join failures observed since service construction.
    pub failed_jobs: usize,
}

impl GithubService {
    pub fn recovery_configured(&self) -> bool {
        self.recovery.get().is_some()
    }

    /// Fixes the durable recovery root for this service lifetime without filesystem IO.
    pub fn configure_recovery(&self, directory: PathBuf) -> Result<()> {
        let configured = crate::recovery::RecoveryStore::new(directory)?;
        if let Some(current) = self.recovery.get() {
            ensure!(
                current.directory() == configured.directory(),
                "GitHub recovery directory cannot change during a service lifetime"
            );
            return Ok(());
        }
        self.recovery.set(configured).map_err(|_| {
            GithubError::Invalid("GitHub recovery directory was configured concurrently".to_owned())
        })
    }

    pub(crate) fn recovery_store(&self) -> Result<crate::recovery::RecoveryStore> {
        self.recovery
            .get()
            .cloned()
            .context("GitHub writes require a configured durable recovery directory")
    }

    /// Reads durable uncertainty through the existing bounded storage owner without issuing a write.
    pub async fn recovery_inspect(
        &self,
        resource: crate::recovery::RecoveryResource,
    ) -> Result<Option<crate::recovery::RecoveryRecord>> {
        let store = self.recovery_store()?;
        self.submit(move || store.inspect(&resource))?
            .await
            .context("GitHub recovery read ended without collection")?
    }

    /// Retires a terminal operation only after its matching durable draft acknowledgement.
    pub async fn recovery_acknowledge(
        &self,
        resource: crate::recovery::RecoveryResource,
        operation_id: String,
    ) -> Result<()> {
        let store = self.recovery_store()?;
        self.submit(move || {
            let journal = store.resume(&resource, &operation_id)?;
            ensure!(
                journal.record().capture.edit_sequence.is_none(),
                "editable mutations require durable draft settlement before acknowledgement"
            );
            journal.acknowledge(&operation_id)
        })?
        .await
        .context("GitHub recovery acknowledgement ended without collection")?
    }

    pub async fn recovery_settle_draft<Review: crate::draft::ReviewPartition>(
        &self,
        resource: crate::recovery::RecoveryResource,
        operation_id: String,
        draft: crate::draft::DraftFields<Review>,
    ) -> Result<()> {
        crate::draft::validate_patch(&resource, &draft)?;
        self.recovery_settle_draft_update(
            resource,
            operation_id,
            crate::draft::merge_settlement(draft),
        )
        .await
    }

    /// Writes one owner's fields of a terminal journaled operation's draft, then acknowledges the
    /// journal. The draft write commits first, so a failed acknowledgement is retried later by
    /// `recovery_acknowledge_settled` without repeating the owner's change.
    pub async fn recovery_settle_draft_update<Review: crate::draft::ReviewPartition>(
        &self,
        resource: crate::recovery::RecoveryResource,
        operation_id: String,
        apply: impl FnOnce(
            &mut crate::draft::DraftFields<Review>,
            &crate::recovery::RecoveryRecord,
        ) -> Result<()>
        + Send
        + 'static,
    ) -> Result<()> {
        let store = self.recovery_store()?;
        resource.validate()?;
        let publication = crate::draft::DraftStore::new(&store, &resource)?;
        self.submit(move || {
            let journal = store.resume(&resource, &operation_id)?;
            let record = journal.record();
            ensure!(
                record.state.is_terminal(),
                "uncertain operation cannot settle a draft"
            );
            publication.settle(record, apply)?;
            journal.acknowledge(&operation_id)
        })?
        .await
        .context("durable draft settlement ended without collection")?
    }

    /// Retries the acknowledgement of a journal whose draft settlement already committed. It
    /// acknowledges only while the stored draft no longer names the operation as its batched
    /// submission, so a newer draft is never cleared.
    pub async fn recovery_acknowledge_settled<Review: crate::draft::ReviewPartition>(
        &self,
        resource: crate::recovery::RecoveryResource,
        operation_id: String,
        settled: impl FnOnce(&crate::draft::DraftFields<Review>) -> Result<bool> + Send + 'static,
    ) -> Result<()> {
        let store = self.recovery_store()?;
        resource.validate()?;
        let publication = crate::draft::DraftStore::new(&store, &resource)?;
        self.submit(move || {
            let journal = store.resume(&resource, &operation_id)?;
            publication.update(|fields| {
                ensure!(
                    settled(fields)?,
                    "stored draft still references the operation"
                );
                Ok(())
            })?;
            journal.acknowledge(&operation_id)
        })?
        .await
        .context("settled recovery acknowledgement ended without collection")?
    }

    pub(crate) async fn recovery_prepare(
        &self,
        resource: crate::recovery::RecoveryResource,
        capture: crate::recovery::RecoveryCapture,
    ) -> Result<crate::recovery::RecoveryLease> {
        let store = self.recovery_store()?;
        self.submit(move || store.prepare(resource, capture))?
            .await
            .context("GitHub recovery preparation ended without collection")?
    }

    /// Retains one queued PR operation through remote completion, independently of its caller.
    ///
    /// At most 64 mutation jobs are admitted. Same-resource jobs execute in FIFO order, including
    /// reopen-then-draft or ready steps. Closing rejects queued work and drains running requests
    /// without dropping a possibly active native write. Unknown results require explicit reconcile.
    pub async fn pull_request(
        &self,
        remote: Arc<dyn GithubRemote>,
        request: PullRequestRequest,
    ) -> Result<PullRequestResult> {
        request.target.validate().map_err(not_started)?;
        let retained_bytes = request.target.node_id.capacity()
            + 1024
            + match &request.request {
                PullRequestOperation::Edit { edit }
                | PullRequestOperation::ReconcileEdit { edit } => {
                    edit.validate().map_err(not_started)?;
                    edit.retained_bytes()
                }
                _ => 0,
            };
        let resource =
            RemoteResource::new(request.target.repository.clone(), request.target.number)
                .map_err(not_started)?;
        let intent = match request.request {
            PullRequestOperation::Transition { .. } | PullRequestOperation::Edit { .. } => {
                RemoteIntent::Mutation
            }
            PullRequestOperation::Reconcile | PullRequestOperation::ReconcileEdit { .. } => {
                RemoteIntent::Reconcile
            }
        };
        self.run_mutation(
            resource,
            RemoteScope::PullRequest,
            intent,
            retained_bytes,
            move |operation| crate::pull_request::run_pull_request(remote, request, operation),
        )
        .await
    }

    /// Serialize project edits with other writes to the same issue or PR.
    pub async fn project_edit(
        &self,
        remote: Arc<GithubClient>,
        repository: GithubRepositoryId,
        number: Option<u64>,
        request: ProjectEdit,
    ) -> Result<ProjectEditOutcome> {
        let guard_baseline = number.is_some();
        let number = match number {
            Some(number) => number,
            None => remote
                .project_target_number(&repository, &request.change)
                .await
                .map_err(|failure| not_started(failure.into()))?,
        };
        let resource = RemoteResource::new(repository.clone(), number).map_err(not_started)?;
        let scope = request.change.scope();
        let intent = match request.mode {
            ProjectEditMode::Apply => RemoteIntent::Mutation,
            ProjectEditMode::Reconcile => RemoteIntent::Reconcile,
        };
        let retained_bytes = request.change.retained_bytes(request.baseline.as_ref());
        self.run_mutation(resource, scope, intent, retained_bytes, move |operation| {
            reconcile_or_apply_project_edit(
                remote,
                repository,
                number,
                guard_baseline,
                request,
                operation,
            )
        })
        .await
    }

    /// Read projects and reconcile an uncertain project write for this issue or PR.
    pub async fn projects(
        &self,
        remote: Arc<GithubClient>,
        repository: GithubRepositoryId,
        number: u64,
    ) -> Result<Projects> {
        let resource = RemoteResource::new(repository.clone(), number)?;
        self.run_mutation(
            resource,
            RemoteScope::ProjectRefresh,
            RemoteIntent::Reconcile,
            0,
            move |operation| refresh_project_scope(remote, repository, number, operation),
        )
        .await
    }

    /// Retains queued and active remote ownership independently of the response receiver.
    pub(crate) async fn run_mutation<Output, Run, Work>(
        &self,
        resource: RemoteResource,
        scope: RemoteScope,
        intent: RemoteIntent,
        retained_bytes: usize,
        run: Run,
    ) -> Result<Output>
    where
        Output: Send + 'static,
        Run: FnOnce(RemoteOperation) -> Work + Send + 'static,
        Work: Future<Output = Result<Output>> + Send + 'static,
    {
        let mut mutation_started = None;
        let result = async {
            tokio::runtime::Handle::try_current()
                .context("GitHub mutation requires a Tokio executor")?;
            let operation =
                self.mutation
                    .enqueue_scoped(resource, scope, intent, retained_bytes)?;
            mutation_started = Some(operation.mutation_observer());
            let (sender, receiver) = oneshot::channel();
            {
                let mut state = self
                    .storage
                    .state
                    .lock()
                    .expect("GitHub storage state poisoned");
                ensure!(!state.closed, "GitHub mutation admission is closed");
                while let Some(outcome) = state.mutation_task.try_join_next() {
                    if outcome.is_err() {
                        state.failed_jobs = state.failed_jobs.saturating_add(1);
                    }
                }
                ensure!(
                    state.mutation_task.len() < MAX_REMOTE_OPERATIONS,
                    "GitHub mutation task admission is full"
                );
                let service = self.clone();
                state.mutation_task.spawn(async move {
                    let outcome = async {
                        let operation = tokio::select! {
                            biased;
                            _ = service.closed() => bail!("GitHub mutation admission is closed"),
                            ready = operation.ready() => ready?,
                        };
                        run(operation).await
                    }
                    .await;
                    let _ = sender.send(outcome);
                });
            }
            receiver
                .await
                .context("GitHub mutation ended without a result")?
        }
        .await;
        result.map_err(|failure| {
            if mutation_started
                .as_ref()
                .is_none_or(|started| !started.load(Ordering::Acquire))
            {
                not_started(failure)
            } else {
                failure
            }
        })
    }

    /// Reuses fresh metadata or retains remote refresh ownership through atomic publication.
    ///
    /// Dropping the caller does not cancel admitted work. Shutdown interrupts remote waits and
    /// drains any blocking publication before releasing repository ownership.
    pub async fn metadata(
        &self,
        remote: Arc<dyn GithubRemote>,
        directory: PathBuf,
        request: MetadataRequest,
    ) -> Result<RepositoryMetadata> {
        let store = MetadataStore::new(directory, request.repository.clone())?;
        self.run_remote(store.directory().to_owned(), "metadata", move |service| async move {
            let preparation = store.clone();
            let prepared = service.submit(move || {
                let lease = RepositoryLease::metadata(preparation.directory())?;
                Ok((lease, preparation.read()?))
            })?;
            let (lease, cached) = prepared.await.context("GitHub metadata preparation ended without a result")??;
            let now = SystemTime::now().duration_since(UNIX_EPOCH)?.as_secs();
            if let Some(cached) = cached.filter(|cached| cached.fetched_at <= now && now - cached.fetched_at < request.ttl_seconds) {
                return Ok(cached);
            }
            let users = tokio::select! {
                biased;
                _ = service.closed() => bail!("GitHub metadata admission is closed"),
                result = tokio::time::timeout(Duration::from_secs(120), remote.read_repository_users(request.repository.clone())) => result.context("GitHub repository metadata deadline exceeded")??,
            };
            let metadata = RepositoryMetadata {
                repo: request.repository.repository_name(), hostname: Some(request.repository.hostname().into()),
                fetched_at: SystemTime::now().duration_since(UNIX_EPOCH)?.as_secs(),
                contributors: users.contributors, failure: users.failure,
            };
            service.submit(move || {
                let _lease = lease;
                store.publish(&metadata)?;
                Ok(metadata)
            })?.await.context("GitHub metadata publication ended without a result")?
        }).await
    }

    /// Runs an owned issue refresh with at most two concurrent sync jobs.
    ///
    /// Remote waits retain the repository operation and sync leases but no database handle.
    /// Dropping the caller does not abort publication. Closing the service stops remote reads and
    /// retry timers, while admitted blocking storage retains its own ownership until completion.
    pub async fn sync(
        &self,
        remote: Arc<dyn GithubRemote>,
        store: IssueStore,
        request: SyncRequest,
        progress: Option<tokio::sync::watch::Sender<SyncProgress>>,
    ) -> Result<SyncOutcome> {
        store.validate_repository(&request.repository)?;
        let directory = store.repository_directory()?;
        self.run_remote(directory.clone(), "sync", move |service| async move {
            let prepared_store = store.clone();
            let snapshot = request.snapshot.clone();
            let prepared = service.submit(move || {
                let lease = RepositoryLease::sync(&directory)?;
                let recovery = prepared_store.reconcile_snapshot(SnapshotState::Open, &snapshot)?;
                Ok((lease, recovery.state, recovery.ready))
            })?;
            let (_lease, state, exists) = prepared
                .await
                .context("GitHub sync preparation ended without a result")??;
            crate::sync::run(service, remote, store, request, state, exists, progress).await
        })
        .await
    }

    /// Fetches and commits a normalized issue detail while excluding cache deletion.
    ///
    /// Shares the sixteen-job remote admission bound with sync and review reads. Remote waits hold a repository lease
    /// but no database handle. Caller cancellation retains the owned job through persistence.
    pub async fn fetch_detail(
        &self,
        remote: Arc<dyn GithubRemote>,
        store: IssueStore,
        request: IssueDetailRequest,
    ) -> Result<DetailRecord> {
        self.fetch_detail_capture(remote, store, request)
            .await
            .map(|(_, record)| record)
    }

    /// Returns the typed remote capture only after its identical detail record commits to the cache.
    /// Shares admission, deletion exclusion, and cancellation ownership with `fetch_detail`.
    pub async fn fetch_issue_document(
        &self,
        remote: Arc<dyn GithubRemote>,
        store: IssueStore,
        request: IssueDetailRequest,
    ) -> Result<IssueDetail> {
        self.fetch_detail_capture(remote, store, request)
            .await
            .map(|(detail, _)| detail)
    }

    async fn fetch_detail_capture(
        &self,
        remote: Arc<dyn GithubRemote>,
        store: IssueStore,
        request: IssueDetailRequest,
    ) -> Result<(IssueDetail, DetailRecord)> {
        store.validate_repository(&request.repository)?;
        ensure!(
            request.number > 0 && request.number <= i32::MAX as u64,
            "invalid GitHub issue number"
        );
        let directory = store.repository_directory()?;
        self.run_remote(directory.clone(), "detail", move |service| async move {
            let lease = service.submit(move || RepositoryLease::operation(&directory))?;
            let _lease = lease.await.context("GitHub detail preparation ended without a result")??;
            let detail = tokio::select! {
                biased;
                _ = service.closed() => bail!("GitHub detail admission is closed"),
                result = tokio::time::timeout(Duration::from_secs(120), remote.read_issue_detail(request.clone())) => result.context("GitHub issue detail deadline exceeded")??,
            };
            ensure!(detail.repo == request.repository.repository_name() && detail.number == request.number,
                "GitHub remote returned a different issue detail");
            let record = DetailRecord {
                repo: detail.repo.clone(), number: detail.number,
                fetched_at: SystemTime::now().duration_since(UNIX_EPOCH)?.as_secs().try_into()?,
                item: detail.clone(),
            };
            match service.execute(store, IssueOperation::UpsertDetail { number: request.number, detail: Box::new(record) }).await? {
                IssueResult::UpsertDetail(record) => Ok((detail, record)),
                _ => bail!("GitHub detail persistence returned an invalid result"),
            }
        }).await
    }

    pub(crate) async fn run_remote<Response, Work>(
        &self,
        directory: PathBuf,
        operation: &'static str,
        work: impl FnOnce(GithubService) -> Work + Send + 'static,
    ) -> Result<Response>
    where
        Response: Send + 'static,
        Work: Future<Output = Result<Response>> + Send + 'static,
    {
        tokio::runtime::Handle::try_current()
            .context("GitHub remote work requires a Tokio executor")?;
        let admission = self.admit_repository(directory, false)?;
        let (sender, receiver) = oneshot::channel();
        {
            let mut state = self
                .storage
                .state
                .lock()
                .expect("GitHub storage state poisoned");
            ensure!(!state.closed, "GitHub {operation} admission is closed");
            while let Some(outcome) = state.remote_task.try_join_next() {
                if outcome.is_err() {
                    state.failed_jobs = state.failed_jobs.saturating_add(1);
                }
            }
            ensure!(
                state.remote_task.len() < MAX_REMOTE_JOBS,
                "GitHub {operation} admission is full"
            );
            let service = self.clone();
            state.remote_task.spawn(async move {
                let outcome = work(service).await;
                drop(admission);
                let _ = sender.send(outcome);
            });
        }
        receiver
            .await
            .with_context(|| format!("GitHub {operation} ended without a result"))?
    }

    /// Executes a typed operation on a retained blocking worker.
    ///
    /// Requires a Tokio executor. Closed or saturated admission fails before spawning work. Store
    /// errors and panic payloads reach the caller. Cancellation of this future leaves admitted work
    /// owned until it completes, so callers must reload after an unobserved write result.
    pub async fn execute(
        &self,
        store: IssueStore,
        operation: IssueOperation,
    ) -> Result<IssueResult> {
        let directory = store.repository_directory()?;
        let admission = self.admit_repository(
            directory,
            matches!(operation, IssueOperation::DeleteCache {}),
        )?;
        let result = self.submit(move || {
            let _admission = admission;
            match operation {
                IssueOperation::UpsertPage { scope, page } => Ok(IssueResult::UpsertPage(
                    Box::new(store.upsert_page(scope, page)?),
                )),
                IssueOperation::State {} => Ok(IssueResult::State(Box::new(store.read_state()?))),
                IssueOperation::Search { search } => {
                    Ok(IssueResult::Search(store.search(*search)?))
                }
                IssueOperation::DeleteCache {} => Ok(IssueResult::Deleted {
                    deleted: store.delete_repository_cache()?,
                }),
                IssueOperation::Detail { number } => {
                    Ok(IssueResult::Detail(store.read_detail(number)?))
                }
                IssueOperation::Details { number } => {
                    Ok(IssueResult::Details(store.read_details(&number)?))
                }
                IssueOperation::UpsertDetail { number, detail } => Ok(IssueResult::UpsertDetail(
                    store.upsert_detail(number, *detail)?,
                )),
                IssueOperation::PublishSnapshot { state, output } => Ok(IssueResult::Published {
                    issue_count: store.publish_snapshot(state, &output)?,
                }),
                IssueOperation::ReconcileSnapshot { state, output } => Ok(IssueResult::Reconciled(
                    Box::new(store.reconcile_snapshot(state, &output)?),
                )),
            }
        })?;
        result
            .await
            .context("GitHub storage worker ended without a result")?
    }

    fn admit_repository(&self, directory: PathBuf, deletion: bool) -> Result<RepositoryAdmission> {
        let mut state = self
            .storage
            .state
            .lock()
            .expect("GitHub storage state poisoned");
        ensure!(!state.closed, "GitHub storage admission is closed");
        match state.repository.get_mut(&directory) {
            Some(RepositoryActivity::Operation(count)) if !deletion => *count += 1,
            Some(_) => {
                return Err(GithubError::Invalid(
                    "Busy: repository has admitted issue storage work".to_owned(),
                ));
            }
            None => {
                state.repository.insert(
                    directory.clone(),
                    if deletion {
                        RepositoryActivity::Deletion
                    } else {
                        RepositoryActivity::Operation(1)
                    },
                );
            }
        }
        Ok(RepositoryAdmission {
            storage: Arc::clone(&self.storage),
            directory,
        })
    }

    /// Rejects subsequent storage admission without aborting admitted work.
    pub fn close(&self) {
        self.storage
            .state
            .lock()
            .expect("GitHub storage state poisoned")
            .closed = true;
        self.mutation.close();
        self.storage.closed.notify_waiters();
    }

    pub(crate) async fn closed(&self) {
        let notification = self.storage.closed.notified();
        tokio::pin!(notification);
        notification.as_mut().enable();
        if self
            .storage
            .state
            .lock()
            .expect("GitHub storage state poisoned")
            .closed
        {
            return;
        }
        notification.await;
    }

    /// Closes admission and collects job completion through the supplied deadline.
    ///
    /// A timeout retains queued and running jobs for a later attempt. Concurrent shutdown calls
    /// serialize collection within their own deadlines. Native calls are not forcibly interrupted.
    pub async fn shutdown(&self, deadline: Duration) -> StorageShutdown {
        self.close();
        let _ = tokio::time::timeout(deadline, async {
            let _drainage = self.storage.drainage.lock().await;
            loop {
                let outcome = poll_fn(|context| {
                    let mut state = self
                        .storage
                        .state
                        .lock()
                        .expect("GitHub storage state poisoned");
                    let remote = state.remote_task.poll_join_next(context);
                    let mutation = state.mutation_task.poll_join_next(context);
                    let storage = state.task.poll_join_next(context);
                    let mut completed = false;
                    for outcome in [remote, storage, mutation] {
                        if let std::task::Poll::Ready(Some(outcome)) = outcome {
                            completed = true;
                            if outcome.is_err() {
                                state.failed_jobs = state.failed_jobs.saturating_add(1);
                            }
                        }
                    }
                    if completed {
                        std::task::Poll::Ready(Some(()))
                    } else if state.task.is_empty()
                        && state.remote_task.is_empty()
                        && state.mutation_task.is_empty()
                    {
                        std::task::Poll::Ready(None)
                    } else {
                        std::task::Poll::Pending
                    }
                })
                .await;
                if outcome.is_none() {
                    break;
                }
            }
        })
        .await;
        let state = self
            .storage
            .state
            .lock()
            .expect("GitHub storage state poisoned");
        StorageShutdown {
            unfinished_jobs: state.task.len() + state.remote_task.len() + state.mutation_task.len(),
            failed_jobs: state.failed_jobs,
        }
    }

    pub(crate) fn submit<Output: Send + 'static>(
        &self,
        operation: impl FnOnce() -> Result<Output> + Send + 'static,
    ) -> Result<oneshot::Receiver<Result<Output>>> {
        tokio::runtime::Handle::try_current()
            .context("GitHub storage requires a Tokio executor")?;
        let mut state = self
            .storage
            .state
            .lock()
            .expect("GitHub storage state poisoned");
        ensure!(!state.closed, "GitHub storage admission is closed");
        while let Some(outcome) = state.task.try_join_next() {
            if outcome.is_err() {
                state.failed_jobs = state.failed_jobs.saturating_add(1);
            }
        }
        ensure!(
            state.task.len() < MAX_STORAGE_JOBS,
            "GitHub storage admission is full"
        );
        let (sender, receiver) = oneshot::channel();
        let ownership = Arc::clone(&self.storage);
        state.task.spawn_blocking(move || {
            let _ownership = ownership;
            let result = catch_unwind(AssertUnwindSafe(operation)).unwrap_or_else(|payload| {
                let message = payload
                    .downcast_ref::<String>()
                    .map(String::as_str)
                    .or_else(|| payload.downcast_ref::<&str>().copied())
                    .unwrap_or("unknown panic payload");
                Err(GithubError::Invalid(format!(
                    "GitHub storage operation panicked: {message}"
                )))
            });
            let _ = sender.send(result);
        });
        Ok(receiver)
    }
}

async fn reconcile_or_apply_project_edit(
    remote: Arc<GithubClient>,
    repository: GithubRepositoryId,
    number: u64,
    guard_baseline: bool,
    request: ProjectEdit,
    operation: RemoteOperation,
) -> Result<ProjectEditOutcome> {
    let ProjectEdit {
        change,
        baseline,
        mode,
    } = request;
    if guard_baseline || matches!(mode, ProjectEditMode::Reconcile) {
        let projects = remote.projects_for_write(&repository, number).await?;
        let observed = change.observe(&projects, baseline.as_ref())?;
        if matches!(mode, ProjectEditMode::Reconcile) {
            operation.complete(RemoteCompletion::Reconciled)?;
            return Ok(observed);
        }
        if observed != ProjectEditOutcome::Unchanged {
            return Ok(observed);
        }
    }
    let result = remote
        .project_change(&repository, number, change, operation)
        .await?;
    Ok(ProjectEditOutcome::Applied {
        item_id: result.item_id,
    })
}

async fn refresh_project_scope(
    remote: Arc<GithubClient>,
    repository: GithubRepositoryId,
    number: u64,
    mut operation: RemoteOperation,
) -> Result<Projects> {
    let Some((project, field)) = operation.project_uncertainty() else {
        return Ok(remote.projects(&repository, number).await?);
    };
    let projects = remote.projects_for_write(&repository, number).await?;
    if let (Some((project, _)), Some(field)) = (projects.membership(&project), field) {
        project.field(&field)?;
    }
    operation.complete(RemoteCompletion::Reconciled)?;
    Ok(projects)
}
