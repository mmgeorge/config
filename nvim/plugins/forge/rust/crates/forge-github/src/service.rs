pub use crate::remote::ProjectEditOutcome;
use {
  forge_rpc_macros::commands,
  crate::{
    comment::{CommentResult, CommentTarget},
    draft::{DraftFields, DraftStore, ReviewPartition, validate_patch},
    error::{Context, GithubError, Result, bail, ensure},
    issue_store::IssueStore,
    lease::RepositoryLease,
    metadata::{MetadataRequest, MetadataStore, RepositoryMetadata},
    model::{GithubRepositoryId, IssueDetail},
    notification::{
      GithubNotificationRemote, NotificationAction, NotificationActionParams,
      NotificationActionResult, NotificationChange, NotificationPage, NotificationReadRequest,
      thread_id,
    },
    pull_request::{PullRequestState, PullRequestTarget},
    queue::{
      MAX_REMOTE_OPERATIONS, RemoteIntent, RemoteOperation, RemoteQueue, RemoteResource,
      RemoteScope,
    },
    recovery::{RecoveryRecord, RecoveryResource, RecoveryResourceKind},
    remote::{
      GithubClient, GithubRemote, IssueDetailRequest, ProjectChange,
      projects::{FieldValue, Projects},
    },
    review_api::{ReviewPage, ReviewReadRequest},
    review_mutation::{
      self, RecoveryResolution, ReviewCreationRequest, ReviewCreationResult, ReviewMutation,
      ReviewMutationRequest,
    },
    sync::{SyncOutcome, SyncProgress, SyncRequest},
  },
  serde::{Deserialize, Serialize},
  std::{
    collections::HashMap,
    future::Future,
    panic::{AssertUnwindSafe, catch_unwind},
    path::PathBuf,
    sync::{Arc, Mutex, atomic::Ordering},
    time::{Duration, SystemTime, UNIX_EPOCH},
  },
  tokio::{sync::oneshot, task::JoinSet},
};

/// Classifies a failure only when the caller proves no remote mutation was
/// dispatched.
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

/// Issue storage operation with owned inputs retained for the blocking worker's
/// lifetime.
#[derive(Debug, Deserialize)]
#[serde(tag = "operation", rename_all = "snake_case", deny_unknown_fields)]
pub enum IssueOperation {
  /// Query one page of open issues, without loading descriptions.
  Search {
    search: Box<crate::issue_store::IssueSearch>,
  },
  /// Removes current-format repository data under exclusive operation
  /// ownership.
  DeleteCache {},
  /// Read every open issue for title annotations and suggestions.
  OpenIssues {},
}

/// Result of one issue storage operation.
#[derive(Debug, Serialize)]
#[serde(untagged)]
pub enum IssueResult {
  Search(crate::issue_store::SearchOutput),
  /// Open issues, most recently updated first.
  OpenIssues {
    issues: Vec<crate::model::OpenIssue>,
  },
  /// Whether a repository directory existed and was removed.
  Deleted {
    deleted: bool,
  },
}

/// Repository cache and operation requested by the editor.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct IssueListParams {
  database: PathBuf,
  repo: String,
  request: IssueOperation,
}

/// Resource whose recovery record the editor requests.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct RecoveryInspectParams {
  resource: RecoveryResource,
}

/// Recovered operation collected by the editor.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct RecoveryAcknowledgeParams {
  resource: RecoveryResource,
  operation_id: String,
}

/// Receipt confirming that a recovered operation was acknowledged.
#[derive(Serialize)]
pub struct RecoveryAcknowledged {
  /// Whether acknowledgement succeeded.
  pub acknowledged: bool,
}

/// Retains issue storage work independently of callers and closes admission
/// during shutdown.
///
/// Construction opens no files and needs no executor. At most eight admitted
/// blocking storage jobs and two async remote read jobs exist, plus 64 queued
/// or running remote mutation jobs. Bounds include completed-but-uncollected
/// jobs. Dropping a request receiver does not cancel its admitted work. Remote
/// implementations retain native process ownership independently of the read
/// futures supplied to the sync lifecycle.
#[derive(Clone, Default)]
pub struct GithubService {
  storage: Arc<StorageTaskStore>,
  mutation: RemoteQueue,
  recovery: Arc<std::sync::OnceLock<crate::recovery::RecoveryStore>>,
}

#[derive(Default)]
struct StorageTaskStore {
  state: Mutex<StorageTaskState>,
  // Keep the sets here across timed-out or cancelled shutdown attempts.
  draining: tokio::sync::Mutex<Option<StorageJobs>>,
  closed: tokio::sync::Notify,
}

#[derive(Default)]
struct StorageTaskState {
  closed: bool,
  repository: HashMap<PathBuf, RepositoryActivity>,
  jobs: StorageJobs,
}

#[derive(Default)]
struct StorageJobs {
  task: JoinSet<()>,
  remote_task: JoinSet<()>,
  mutation_task: JoinSet<()>,
  failed_jobs: usize,
  first_failure: Option<Arc<tokio::task::JoinError>>,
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
      },
    }
  }
}

impl StorageJobs {
  async fn join(&mut self) {
    loop {
      let outcome = tokio::select! {
        Some(result) = self.task.join_next() => result,
        Some(result) = self.remote_task.join_next() => result,
        Some(result) = self.mutation_task.join_next() => result,
        else => break,
      };
      self.record(outcome);
    }
  }

  fn unfinished(&self) -> usize {
    self.task.len() + self.remote_task.len() + self.mutation_task.len()
  }

  fn record(&mut self, outcome: Result<(), tokio::task::JoinError>) {
    if let Err(error) = outcome {
      self.failed_jobs = self.failed_jobs.saturating_add(1);
      self.first_failure.get_or_insert_with(|| Arc::new(error));
    }
  }
}

#[commands]
impl GithubService {
  pub fn recovery_configured(&self) -> bool {
    self.recovery.get().is_some()
  }

  /// Fixes the durable recovery root for this service lifetime without
  /// filesystem IO.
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
    self
      .recovery
      .get()
      .cloned()
      .context("GitHub writes require a configured durable recovery directory")
  }

  /// Reads durable uncertainty through the existing bounded storage owner
  /// without issuing a write.
  pub async fn recovery_inspect(
    &self,
    resource: RecoveryResource,
  ) -> Result<Option<RecoveryRecord>> {
    let store = self.recovery_store()?;
    self
      .submit(move || store.inspect(&resource))?
      .await
      .context("GitHub recovery read ended without collection")?
  }

  /// Retires a terminal operation only after its matching durable draft
  /// acknowledgement.
  pub async fn recovery_acknowledge(
    &self,
    resource: RecoveryResource,
    operation_id: String,
  ) -> Result<()> {
    let store = self.recovery_store()?;
    self
      .submit(move || {
        store.acknowledge(&resource, &operation_id, |record| {
          ensure!(
            record.capture.edit_sequence.is_none(),
            "editable mutations require durable draft settlement before acknowledgement"
          );
          Ok(())
        })
      })?
      .await
      .context("GitHub recovery acknowledgement ended without collection")?
  }

  pub async fn recovery_settle_draft<Review: ReviewPartition>(
    &self,
    resource: RecoveryResource,
    operation_id: String,
    draft: DraftFields<Review>,
  ) -> Result<()> {
    validate_patch(&resource, &draft)?;
    self
      .recovery_settle_draft_update(resource, operation_id, move |fields| fields.merge(draft))
      .await
  }

  /// Write the settled fields, then retire the recovery record and get what
  /// `apply` returned.
  pub async fn recovery_settle_draft_update<Review: ReviewPartition, Settled: Send + 'static>(
    &self,
    resource: RecoveryResource,
    operation_id: String,
    apply: impl FnOnce(&mut DraftFields<Review>) -> Result<Settled> + Send + 'static,
  ) -> Result<Settled> {
    let store = self.recovery_store()?;
    let draft = DraftStore::new(&store, &resource)?;
    self
      .submit(move || {
        store.acknowledge(&resource, &operation_id, |record| {
          ensure!(record.state.is_terminal(), "uncertain operation cannot settle a draft");
          draft.update(apply)
        })
      })?
      .await
      .context("durable draft settlement ended without collection")?
  }

  /// Read a pull request with its title and body after earlier writes to it
  /// settle.
  pub async fn reconcile_pull_request(
    &self,
    remote: Arc<dyn GithubRemote>,
    target: PullRequestTarget,
  ) -> Result<PullRequestState> {
    target.validate().map_err(not_started)?;
    let resource =
      RemoteResource::new(target.repository.clone(), target.number).map_err(not_started)?;
    self
      .run_mutation(
        resource,
        RemoteScope::PullRequest,
        RemoteIntent::Reconcile,
        move |operation| async move {
          let state = remote.read_pull_request(target.clone()).await?;
          state.validate(&target)?;
          ensure!(
            state.title.is_some() && state.body.is_some(),
            "GitHub PR read omitted editable text"
          );
          operation.reconcile()?;
          Ok(state)
        },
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
      None => crate::remote::project_target_number(&remote, &repository, &request.change)
        .await
        .map_err(|failure| not_started(failure.into()))?,
    };
    let resource = RemoteResource::new(repository.clone(), number).map_err(not_started)?;
    let scope = request.change.scope();
    let intent = match request.mode {
      ProjectEditMode::Apply => RemoteIntent::Mutation,
      ProjectEditMode::Reconcile => RemoteIntent::Reconcile,
    };
    self
      .run_mutation(resource, scope, intent, move |operation| {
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

  /// Read projects and reconcile an uncertain project write for this issue or
  /// PR.
  pub async fn projects(
    &self,
    remote: Arc<GithubClient>,
    repository: GithubRepositoryId,
    number: u64,
  ) -> Result<Projects> {
    let resource = RemoteResource::new(repository.clone(), number)?;
    self
      .run_mutation(
        resource,
        RemoteScope::ProjectRefresh,
        RemoteIntent::Reconcile,
        move |operation| refresh_project_scope(remote, repository, number, operation),
      )
      .await
  }

  /// Retains queued and active remote ownership independently of the response
  /// receiver.
  pub(crate) async fn run_mutation<Output, Run, Work>(
    &self,
    resource: RemoteResource,
    scope: RemoteScope,
    intent: RemoteIntent,
    run: Run,
  ) -> Result<Output>
  where
    Output: Send + 'static,
    Run: FnOnce(RemoteOperation) -> Work + Send + 'static,
    Work: Future<Output = Result<Output>> + Send + 'static,
  {
    let mut mutation_started = None;
    let result = async {
      tokio::runtime::Handle::try_current().context("GitHub mutation requires a Tokio executor")?;
      let operation = self.mutation.enqueue_scoped(resource, scope, intent)?;
      mutation_started = Some(operation.mutation_started_flag());
      let (sender, receiver) = oneshot::channel();
      {
        let mut state = self
          .storage
          .state
          .lock()
          .expect("GitHub storage state poisoned");
        ensure!(!state.closed, "GitHub mutation admission is closed");
        while let Some(outcome) = state.jobs.mutation_task.try_join_next() {
          state.jobs.record(outcome);
        }
        ensure!(
          state.jobs.mutation_task.len() < MAX_REMOTE_OPERATIONS,
          "GitHub mutation task admission is full"
        );
        let service = self.clone();
        state.jobs.mutation_task.spawn(async move {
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
      }
      else {
        failure
      }
    })
  }

  /// Reuses fresh metadata or retains remote refresh ownership through atomic
  /// publication.
  ///
  /// Dropping the caller does not cancel admitted work. Shutdown interrupts
  /// remote waits and drains any blocking publication before releasing
  /// repository ownership.
  pub async fn metadata(
    &self,
    remote: Arc<dyn GithubRemote>,
    directory: PathBuf,
    request: MetadataRequest,
  ) -> Result<RepositoryMetadata> {
    let store = MetadataStore::new(directory, request.repository.clone())?;
    self.run_remote(store.directory().to_owned(), "metadata", move |service| async move {
            let cache = store.clone();
            let read = service.submit(move || {
                let lease = RepositoryLease::metadata(cache.directory())?;
                Ok((lease, cache.read()?))
            })?;
            let (lease, cached) = read.await.context("GitHub metadata cache read ended without a result")??;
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
                repo: request.repository.repository_name(), hostname: request.repository.hostname().into(),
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
  /// Remote waits retain the repository operation and sync leases but no
  /// database handle. Dropping the caller does not abort publication. Closing
  /// the service stops remote reads and retry timers, while admitted blocking
  /// storage retains its own ownership until the operation ends.
  pub async fn sync(
    &self,
    remote: Arc<dyn GithubRemote>,
    store: IssueStore,
    request: SyncRequest,
    progress: Option<tokio::sync::watch::Sender<SyncProgress>>,
  ) -> Result<SyncOutcome> {
    store.validate_repository(&request.repository)?;
    let directory = store.repository_directory()?;
    self
      .run_remote(directory.clone(), "sync", move |service| async move {
        let state_store = store.clone();
        let opening = service.submit(move || {
          let lease = RepositoryLease::sync(&directory)?;
          let state = state_store.read_state()?;
          Ok((lease, state))
        })?;
        let (_lease, state) = opening
          .await
          .context("GitHub issue sync state read ended without a result")??;
        crate::sync::run(service, remote, store, request, state, progress).await
      })
      .await
  }

  /// Fetches and commits a normalized issue detail while excluding cache
  /// deletion.
  ///
  /// Shares the sixteen-job remote admission bound with sync and review reads.
  /// Remote waits hold a repository lease but no database handle. Caller
  /// cancellation retains the owned job through persistence.
  pub async fn fetch_detail(
    &self,
    remote: Arc<dyn GithubRemote>,
    store: IssueStore,
    request: IssueDetailRequest,
  ) -> Result<IssueDetail> {
    store.validate_repository(&request.repository)?;
    ensure!(
      request.number > 0 && request.number <= i32::MAX as u64,
      "invalid GitHub issue number"
    );
    let directory = store.repository_directory()?;
    self.run_remote(directory.clone(), "detail", move |service| async move {
            let lease = service.submit(move || RepositoryLease::operation(&directory))?;
            let _lease = lease.await.context("GitHub issue detail lease ended without a result")??;
            let detail = tokio::select! {
                biased;
                _ = service.closed() => bail!("GitHub detail admission is closed"),
                result = tokio::time::timeout(Duration::from_secs(120), remote.read_issue_detail(request.clone())) => result.context("GitHub issue detail deadline exceeded")??,
            };
            ensure!(detail.repo == request.repository.repository_name() && detail.number == request.number,
                "GitHub remote returned a different issue detail");
            service
                .with_store(store, false, move |store| {
                    store.upsert_detail(request.number, &detail)?;
                    Ok(detail)
                })
                .await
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
      while let Some(outcome) = state.jobs.remote_task.try_join_next() {
        state.jobs.record(outcome);
      }
      ensure!(
        state.jobs.remote_task.len() < MAX_REMOTE_JOBS,
        "GitHub {operation} admission is full"
      );
      let service = self.clone();
      state.jobs.remote_task.spawn(async move {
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
  /// Requires a Tokio executor. Closed or saturated admission fails before
  /// spawning work. Store errors and panic payloads reach the caller.
  /// Cancellation of this future leaves admitted work owned until it completes,
  /// so callers must reload when the write result is unknown.
  pub async fn execute(&self, store: IssueStore, operation: IssueOperation) -> Result<IssueResult> {
    let deletion = matches!(operation, IssueOperation::DeleteCache {});
    self
      .with_store(store, deletion, move |store| match operation {
        IssueOperation::Search { search } => Ok(IssueResult::Search(store.search(*search)?)),
        IssueOperation::DeleteCache {} => Ok(IssueResult::Deleted {
          deleted: store.delete_repository_cache()?,
        }),
        IssueOperation::OpenIssues {} => Ok(IssueResult::OpenIssues {
          issues: store.open_issues()?,
        }),
      })
      .await
  }

  /// Get one indexed issue without contacting GitHub.
  pub async fn cached_detail(&self, store: IssueStore, number: u64) -> Result<Option<IssueDetail>> {
    self
      .with_store(store, false, move |store| store.read_detail(number))
      .await
  }

  /// Run store work on a blocking worker while its repository admits the
  /// operation.
  pub(crate) async fn with_store<Output: Send + 'static>(
    &self,
    store: IssueStore,
    deletion: bool,
    work: impl FnOnce(&IssueStore) -> Result<Output> + Send + 'static,
  ) -> Result<Output> {
    let admission = self.admit_repository(store.repository_directory()?, deletion)?;
    self
      .submit(move || {
        let _admission = admission;
        work(&store)
      })?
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
      },
      None => {
        state.repository.insert(
          directory.clone(),
          if deletion {
            RepositoryActivity::Deletion
          }
          else {
            RepositoryActivity::Operation(1)
          },
        );
      },
    }
    Ok(RepositoryAdmission {
      storage: Arc::clone(&self.storage),
      directory,
    })
  }

  /// Rejects subsequent storage admission without aborting admitted work.
  pub fn close(&self) {
    self
      .storage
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

  /// Close admission and report unfinished jobs and join failures at the deadline.
  ///
  /// A timeout retains queued and running jobs for a later attempt. Concurrent
  /// shutdown calls serialize collection within their own deadlines. Native
  /// calls are not forcibly interrupted.
  pub async fn shutdown(&self, deadline: Duration) -> Result<()> {
    self.close();
    let end = tokio::time::Instant::now() + deadline;
    let mut draining = tokio::time::timeout_at(end, self.storage.draining.lock()).await?;
    let jobs = draining.get_or_insert_with(|| {
      let mut state = self.storage.state.lock().expect("GitHub storage state poisoned");
      std::mem::take(&mut state.jobs)
    });
    let _ = tokio::time::timeout_at(end, jobs.join()).await;
    let unfinished = jobs.unfinished();
    if let Some(source) = &jobs.first_failure {
      return Err(GithubError::Shutdown {
        unfinished,
        failed: jobs.failed_jobs,
        source: source.clone(),
      });
    }
    ensure!(unfinished == 0, "GitHub has {unfinished} unfinished jobs");
    Ok(())
  }

  pub(crate) fn submit<Output: Send + 'static>(
    &self,
    operation: impl FnOnce() -> Result<Output> + Send + 'static,
  ) -> Result<oneshot::Receiver<Result<Output>>> {
    tokio::runtime::Handle::try_current().context("GitHub storage requires a Tokio executor")?;
    let mut state = self
      .storage
      .state
      .lock()
      .expect("GitHub storage state poisoned");
    ensure!(!state.closed, "GitHub storage admission is closed");
    while let Some(outcome) = state.jobs.task.try_join_next() {
      state.jobs.record(outcome);
    }
    ensure!(state.jobs.task.len() < MAX_STORAGE_JOBS, "GitHub storage admission is full");
    let (sender, receiver) = oneshot::channel();
    let ownership = Arc::clone(&self.storage);
    state.jobs.task.spawn_blocking(move || {
      let _ownership = ownership;
      let result = catch_unwind(AssertUnwindSafe(operation)).unwrap_or_else(|payload| {
        let message = payload
          .downcast_ref::<String>()
          .map(String::as_str)
          .or_else(|| payload.downcast_ref::<&str>().copied())
          .unwrap_or("unknown panic payload");
        Err(GithubError::Invalid(format!("GitHub storage operation panicked: {message}")))
      });
      let _ = sender.send(result);
    });
    Ok(receiver)
  }

  /// Reads one bounded native page. Failed reads never become empty successful
  /// documents.
  pub async fn review_page(
    &self,
    directory: std::path::PathBuf,
    remote: Arc<dyn GithubRemote>,
    request: ReviewReadRequest,
  ) -> Result<ReviewPage> {
    request.validate()?;
    self
      .run_remote(directory, "review read", move |_| async move {
        remote.read_review(request).await.map_err(GithubError::from)
      })
      .await
  }

  /// Read one comment after earlier writes to its pull request settle.
  pub async fn reconcile_comment(
    &self,
    remote: Arc<dyn GithubRemote>,
    target: CommentTarget,
  ) -> Result<CommentResult> {
    target.validate().map_err(not_started)?;
    let resource =
      RemoteResource::new(target.pull_request.repository.clone(), target.pull_request.number)
        .map_err(not_started)?;
    let scope = RemoteScope::Comment(target.node_id.clone().into_boxed_str());
    self
      .run_mutation(resource, scope, RemoteIntent::Reconcile, move |operation| async move {
        let state = remote.read_comment(target.clone()).await?;
        if let Some(state) = &state {
          state.validate(&target)?;
        }
        operation.reconcile()?;
        Ok(CommentResult::Reconciled { state })
      })
      .await
  }

  /// Read a comment count or change one thread. Every action is safe to repeat
  /// after a failure.
  pub async fn notification_action(
    &self,
    remote: Arc<dyn GithubNotificationRemote>,
    params: NotificationActionParams,
  ) -> Result<NotificationActionResult> {
    let NotificationActionParams {
      directory,
      repository,
      id,
      action,
      number,
    } = params;
    let thread = thread_id(&id)?;
    let change = match action {
      NotificationAction::Count => {
        let number = number.context("notification count requires a subject number")?;
        let comments = self
          .run_remote(directory, "notification count", move |_| async move {
            remote
              .notification_count(repository, number)
              .await
              .map_err(GithubError::from)
          })
          .await?;
        return Ok(NotificationActionResult {
          comments: Some(comments),
        });
      },
      NotificationAction::Read => NotificationChange::Read,
      NotificationAction::Done => NotificationChange::Done,
      NotificationAction::Unsubscribe => NotificationChange::Unsubscribe,
    };
    ensure!(number.is_none(), "notification writes use only the thread ID");
    self
      .run_remote(directory, "notification change", move |_| async move {
        remote
          .change_notification(repository, thread, change)
          .await
          .map_err(GithubError::from)
      })
      .await?;
    Ok(NotificationActionResult { comments: None })
  }

  /// Read one participating page with shared remote job admission.
  pub async fn notification_page(
    &self,
    directory: PathBuf,
    remote: Arc<dyn GithubNotificationRemote>,
    request: NotificationReadRequest,
  ) -> Result<NotificationPage> {
    self
      .run_remote(directory, "notification read", move |_| async move {
        remote
          .notification_page(request)
          .await
          .map_err(GithubError::from)
      })
      .await
  }

  pub async fn review_draft<Review: ReviewPartition>(
    &self,
    resource: RecoveryResource,
  ) -> Result<Option<DraftFields<Review>>> {
    let store = DraftStore::new(&self.recovery_store()?, &resource)?;
    self
      .submit(move || store.read())?
      .await
      .context("review draft read ended without collection")?
  }

  pub async fn review_draft_write<Review: ReviewPartition>(
    &self,
    resource: RecoveryResource,
    draft: DraftFields<Review>,
  ) -> Result<()> {
    validate_patch(&resource, &draft)?;
    let store = DraftStore::new(&self.recovery_store()?, &resource)?;
    self
      .submit(move || store.merge(draft))?
      .await
      .context("review draft publication ended without collection")?
  }

  /// Run one owner-scoped read-validate-write of a review draft on the bounded
  /// storage pool. `apply` sees the stored fields under the draft-file lock and
  /// changes only the fields its caller owns.
  pub async fn review_draft_update<Review: ReviewPartition, T: Send + 'static>(
    &self,
    resource: RecoveryResource,
    apply: impl FnOnce(&mut DraftFields<Review>) -> Result<T> + Send + 'static,
  ) -> Result<T> {
    resource.validate()?;
    let store = DraftStore::new(&self.recovery_store()?, &resource)?;
    self
      .submit(move || store.update(apply))?
      .await
      .context("review draft update ended without collection")?
  }

  /// Save a new form, capture the actor and dispatch once. Keep a prior
  /// operation distinct from this submission, even when the two forms have
  /// identical content.
  pub async fn create_review_item<Review: ReviewPartition>(
    &self,
    remote: Arc<dyn GithubRemote>,
    intent: ReviewCreationRequest,
  ) -> Result<ReviewCreationResult> {
    let ReviewCreationRequest {
      resource,
      parent_node_id,
      mutation,
    } = intent;
    resource.validate()?;
    let queue = review_mutation::queue_resource(&resource)?;
    let store = self.recovery_store()?;
    let edit_sequence = match &mutation {
      ReviewMutation::PullRequestCreate { .. } => {
        ensure!(
          resource.kind == RecoveryResourceKind::Repository
            && resource.number == 0
            && parent_node_id.is_none(),
          "PR creation requires a repository resource"
        );
        let repository = resource.repository.clone();
        let form = mutation.clone();
        Some(
          self
            .review_draft_update(resource.clone(), move |fields: &mut DraftFields<Review>| {
              fields.save_creation(&repository, form)
            })
            .await?,
        )
      },
      ReviewMutation::ConversationCreate { body } => {
        ensure!(
          resource.kind == RecoveryResourceKind::PullRequest
            && parent_node_id.is_some()
            && !body.trim().is_empty(),
          "PR comment requires a parent identity and body"
        );
        None
      },
      _ => return Err(GithubError::Invalid("unsupported review creation".into())),
    };
    if let Some(record) = self.recovery_inspect(resource.clone()).await? {
      ensure!(
        review_mutation::is_creation(&record),
        "Resolve the pending document update before posting"
      );
      return Ok(ReviewCreationResult::RecoveryRequired { record });
    }
    let service = self.clone();
    self
      .run_mutation(
        queue,
        RemoteScope::PullRequest,
        RemoteIntent::Mutation,
        move |operation| async move {
          let actor = remote.read_actor(resource.repository.clone()).await?;
          let request = ReviewMutationRequest {
            resource,
            parent_node_id,
            operation_id: uuid::Uuid::new_v4().to_string(),
            actor_node_id: actor.node_id,
            edit_sequence,
            draft_target: edit_sequence.map(|_| "pr:create".into()),
            mutation,
          };
          request.validate()?;
          let record =
            review_mutation::write_review(&service, remote, store, operation, request).await?;
          if record.state.is_terminal()
            && let Err(failure) =
              review_mutation::settle_creation::<Review>(&service, &record).await
          {
            return Ok(ReviewCreationResult::SettlementFailed {
              record,
              diagnostic: failure.to_string(),
            });
          }
          Ok(ReviewCreationResult::Submitted { record })
        },
      )
      .await
  }

  /// Resolve or retry settlement of an existing creation. Never dispatch its
  /// captured write.
  pub async fn recover_review_creation<Review: ReviewPartition>(
    &self,
    remote: Arc<dyn GithubRemote>,
    resource: RecoveryResource,
    operation_id: String,
    decision: Option<RecoveryResolution>,
  ) -> Result<RecoveryRecord> {
    let store = self.recovery_store()?;
    resource.validate()?;
    let queue = review_mutation::queue_resource(&resource)?;
    let service = self.clone();
    self
      .run_mutation(
        queue,
        RemoteScope::PullRequest,
        RemoteIntent::Reconcile,
        move |operation| async move {
          let lease =
            review_mutation::resume_review(&service, store, resource, operation_id).await?;
          ensure!(
            review_mutation::is_creation(lease.record()),
            "recovery is not a PR creation or conversation comment"
          );
          let record = match decision {
            Some(resolution) => {
              review_mutation::resolve_review(&service, remote, lease, resolution).await?
            },
            None => lease.into_record(),
          };
          review_mutation::settle_creation::<Review>(&service, &record).await?;
          operation.reconcile()?;
          Ok(record)
        },
      )
      .await
  }

  /// Resolve a captured mutation for a document that owns its draft settlement.
  pub async fn recovery_resolve(
    &self,
    remote: Arc<dyn GithubRemote>,
    resource: RecoveryResource,
    operation_id: String,
    resolution: RecoveryResolution,
  ) -> Result<RecoveryRecord> {
    let store = self.recovery_store()?;
    resource.validate()?;
    let queue = review_mutation::queue_resource(&resource)?;
    let service = self.clone();
    self
      .run_mutation(
        queue,
        RemoteScope::PullRequest,
        RemoteIntent::Reconcile,
        move |operation| async move {
          let lease =
            review_mutation::resume_review(&service, store, resource, operation_id).await?;
          let record = review_mutation::resolve_review(&service, remote, lease, resolution).await?;
          operation.reconcile()?;
          Ok(record)
        },
      )
      .await
  }

  /// Retains immutable intent and resource ownership through durable outcome
  /// publication.
  pub async fn review_mutation(
    &self,
    remote: Arc<dyn GithubRemote>,
    request: ReviewMutationRequest,
  ) -> Result<RecoveryRecord> {
    request.validate()?;
    let store = self.recovery_store()?;
    let resource = review_mutation::queue_resource(&request.resource)?;
    let service = self.clone();
    self
      .run_mutation(
        resource,
        RemoteScope::PullRequest,
        RemoteIntent::Mutation,
        move |operation| async move {
          review_mutation::write_review(&service, remote, store, operation, request).await
        },
      )
      .await
  }
  #[command("github.issue.list")]
  async fn rpc_issue_list(&self, params: IssueListParams) -> Result<IssueResult> {
    let store = IssueStore::new(params.database, &params.repo, IssueStore::DEFAULT_LOCK_TIMEOUT)?;
    self.execute(store, params.request).await
  }

  #[command("github.recovery.inspect")]
  async fn rpc_recovery_inspect(
    &self,
    params: RecoveryInspectParams,
  ) -> Result<Option<RecoveryRecord>> {
    self.recovery_inspect(params.resource).await
  }

  #[command("github.recovery.acknowledge")]
  async fn rpc_recovery_acknowledge(
    &self,
    params: RecoveryAcknowledgeParams,
  ) -> Result<RecoveryAcknowledged> {
    self.recovery_acknowledge(params.resource, params.operation_id).await?;
    Ok(RecoveryAcknowledged { acknowledged: true })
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
    let projects =
      crate::remote::projects::projects_for_write(&remote, &repository, number).await?;
    let outcome = change.observe(&projects, baseline.as_ref())?;
    if matches!(mode, ProjectEditMode::Reconcile) {
      operation.reconcile()?;
      return Ok(outcome);
    }
    if outcome != ProjectEditOutcome::Unchanged {
      return Ok(outcome);
    }
  }
  let result =
    crate::remote::project_change(&remote, &repository, number, change, operation).await?;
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
  let Some((project, field)) = operation.project_uncertainty()
  else {
    return Ok(remote.projects(&repository, number).await?);
  };
  let projects = crate::remote::projects::projects_for_write(&remote, &repository, number).await?;
  if let (Some((project, _)), Some(field)) = (projects.membership(&project), field) {
    project.field(&field)?;
  }
  operation.reconcile()?;
  Ok(projects)
}

#[cfg(test)]
mod tests {
  use super::*;

  #[tokio::test(start_paused = true)]
  async fn timed_out_shutdown_keeps_remote_work_for_retry() {
    let service = GithubService::default();
    let (started, ready) = oneshot::channel();
    let (release, released) = oneshot::channel();
    let worker = service.clone();
    let request = tokio::spawn(async move {
      worker.run_remote(PathBuf::from("orchard"), "harvest", |_| async move {
        started.send(()).unwrap();
        released.await.unwrap();
        Ok(42)
      }).await
    });
    ready.await.unwrap();
    assert!(service.shutdown(Duration::from_secs(1)).await.is_err());
    release.send(()).unwrap();
    service.shutdown(Duration::from_secs(1)).await.unwrap();
    assert_eq!(request.await.unwrap().unwrap(), 42);
  }
}
