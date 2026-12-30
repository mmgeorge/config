//! One history writer per state directory.
//!
//! SQLite admits one write transaction at a time, so separate writable
//! connections would contend for its lock and fail once the busy timeout
//! passes. The store also caches facts about its rows, and live sessions hold
//! queues of pending inputs. Both must change in the same order as the commits
//! they reflect. One writer therefore owns the only shared writable
//! store and lends it to one thread at a time, in the order the threads asked.
//!
//! A failed write that rolls back leaves its session available for retry. When
//! the rollback cannot be verified, the writer blocks later writes to that
//! session before reporting the failure.
//!
//! Waiting for the store blocks the calling thread. Async callers use the
//! methods documented as moving that wait off a runtime worker, or
//! `tokio::task::spawn_blocking`.

use {
  super::{
    HistoryStore,
    live_session::CommittedSession,
    pending::{PendingInputRegistry, PendingInputs, PendingMessage, PendingRemoval},
    question_cache::QuestionCache,
  },
  crate::error::Result,
  forge_history::{Context, Result as StorageResult, StorageError, error::SharedStorageError},
  rusqlite::Connection,
  std::{
    cell::{Cell, RefCell},
    collections::HashMap,
    marker::PhantomData,
    path::{Path, PathBuf},
    sync::{Arc, Condvar, LazyLock, Mutex, MutexGuard, PoisonError, Weak},
  },
};

thread_local! {
    /// Whether this thread holds a lease. A second lease would wait on the first forever.
    static LEASE_HELD: Cell<bool> = const { Cell::new(false) };
}

static ROOTS: LazyLock<Mutex<HashMap<PathBuf, Weak<HistoryRoot>>>> =
  LazyLock::new(Mutex::default);

/// Share one state directory's writable store. The store closes with the last
/// handle.
#[derive(Clone)]
pub(crate) struct HistoryWriter {
  state: Arc<WriterState>,
}

impl HistoryWriter {
  /// Get the writer for a state root, opening its store on first use.
  pub(crate) fn for_root(root: &Path) -> Result<Self> {
    std::fs::create_dir_all(root)
      .with_context(|| format!("create Harness data directory {}", root.display()))?;
    let key = std::fs::canonicalize(root).map_err(StorageError::from)?;
    HistoryRoot::shared(key).open_writer(root)
  }

  /// Get an existing writer for the state root.
  pub(crate) fn started(root: &Path) -> Option<Self> {
    let key = std::fs::canonicalize(root).ok()?;
    let root = ROOTS
      .lock()
      .unwrap_or_else(PoisonError::into_inner)
      .get(&key)?
      .upgrade()?;
    root.started()
  }

  /// Commit one transaction, respecting the failure fence for its session.
  pub(crate) fn commit<Output>(
    &self,
    session_id: Option<&str>,
    command: impl FnOnce(&HistoryTransaction<'_>) -> StorageResult<Output>,
  ) -> Result<Output> {
    self.commit_then(session_id, command, |_| {})
  }

  /// Commit one transaction, then publish its output and queue changes before
  /// another thread can write. A failed write publishes nothing.
  ///
  /// The wait for earlier writes and the write itself move off a runtime worker
  /// thread.
  pub(crate) fn commit_then<Output>(
    &self,
    session_id: Option<&str>,
    command: impl FnOnce(&HistoryTransaction<'_>) -> StorageResult<Output>,
    publish: impl FnOnce(&Output),
  ) -> Result<Output> {
    off_worker(|| {
      let lease = self.lease()?;
      if let Some(failure) = session_id.and_then(|id| self.failure(id)) {
        return Err(failure.into());
      }
      let connection = lease.connection();
      connection
        .execute_batch("BEGIN IMMEDIATE")
        .context("begin history write")?;
      let transaction = HistoryTransaction {
        connection,
        pending_changes: RefCell::default(),
        pending_inputs: &self.state.pending_inputs,
      };
      let output = match command(&transaction) {
        Ok(output) => output,
        // Some SQLite errors end the transaction, which leaves nothing to roll
        // back.
        Err(error) if connection.is_autocommit() => return Err(error.into()),
        Err(error) => return Err(self.roll_back(connection, session_id, error).into()),
      };
      if let Err(error) = connection
        .execute_batch("COMMIT")
        .context("commit history write")
      {
        return Err(self.roll_back(connection, session_id, error).into());
      }
      publish(&output);
      transaction.publish_pending_changes();
      Ok(output)
    })
  }

  /// Roll back a failed write, and block its session if SQLite cannot confirm
  /// the rollback.
  fn roll_back(
    &self,
    connection: &Connection,
    session_id: Option<&str>,
    error: StorageError,
  ) -> StorageError {
    let Err(rollback) = connection.execute_batch("ROLLBACK")
    else {
      return error;
    };
    let failure = Arc::new(StorageError::RollbackFailure {
      rollback,
      source: Box::new(error),
    });
    if let Some(session_id) = session_id {
      self.block_session(session_id, failure.clone());
    }
    failure.into()
  }

  /// Stop later writes to a session whose last write has an unknown result.
  fn block_session(&self, session_id: &str, failure: Arc<StorageError>) {
    self
      .state
      .lock_failures()
      .entry(session_id.to_owned())
      .or_insert_with(|| HistoryWriteError {
        session_id: session_id.to_owned(),
        source: SharedStorageError(failure),
      });
    self.state.failed.send_modify(|count| *count += 1);
  }

  /// Get the failure that blocks a session's writes, if any.
  pub(crate) fn failure(&self, session_id: &str) -> Option<HistoryWriteError> {
    self.state.lock_failures().get(session_id).cloned()
  }

  /// Watch the count of failed writes. A watcher then asks `failure` about its
  /// own session.
  pub(crate) fn failed(&self) -> tokio::sync::watch::Receiver<u64> {
    self.state.failed.subscribe()
  }

  /// Run work that needs the whole store, such as a method that manages its own
  /// transactions. The outer error reports a store that could not be borrowed.
  /// The output is the command's own.
  ///
  /// The wait for earlier writes and the work itself move off a runtime worker
  /// thread.
  pub(crate) fn exclusive<Output>(
    &self,
    command: impl FnOnce(&mut HistoryStore) -> Output,
  ) -> Result<Output> {
    off_worker(|| Ok(command(&mut *self.lease()?)))
  }

  /// Borrow the store for one operation, opening the writer when needed.
  /// Move the wait for earlier writes off a runtime worker thread.
  pub(crate) fn lease_for(root: &Path) -> Result<WriterLease> {
    let writer = Self::for_root(root)?;
    off_worker(|| writer.lease())
  }

  /// Borrow the store after every thread that asked earlier has returned it.
  ///
  /// Fails if this thread already holds a lease.
  pub(crate) fn lease(&self) -> Result<WriterLease> {
    if LEASE_HELD.get() {
      return Err(forge_history::storage_error!("this thread already holds a history writer lease").into());
    }
    let store = self.state.take_store();
    LEASE_HELD.set(true);
    Ok(WriterLease {
      store: Some(store),
      writer: self.clone(),
      _thread_bound: PhantomData,
    })
  }

  /// Switch to the new session's inputs between history writes.
  pub(crate) fn attach_pending(&self, session_id: &str, pending: &Arc<PendingInputs>) -> Result<()> {
    let _lease = self.lease()?;
    self.state.pending_inputs.attach(session_id, pending);
    Ok(())
  }

  /// Get the currently attached recipient.
  pub(crate) fn pending(&self, session_id: &str) -> Option<Arc<PendingInputs>> {
    self.state.pending_inputs.get(session_id)
  }

  /// Get this root's pool of idle read-only handles.
  pub(super) fn reader_pool(&self) -> &Arc<Mutex<Vec<HistoryStore>>> {
    &self.state.readers
  }
}

/// Lend an open write transaction to one command.
pub(crate) struct HistoryTransaction<'write> {
  connection: &'write Connection,
  pending_changes: RefCell<Vec<PendingChange>>,
  pending_inputs: &'write PendingInputRegistry,
}

impl HistoryTransaction<'_> {
  /// Stage a discussion input that remains visible until an exchange admits it.
  pub(crate) fn save_view_input(&self, session_id: &str, input_id: &str) -> StorageResult<()> {
    let pending = self
      .pending_inputs
      .get(session_id)
      .context("pending input recipient is offline")?;
    self
      .pending_changes
      .borrow_mut()
      .push(PendingChange::View(pending, input_id.to_owned()));
    Ok(())
  }

  /// Retire an accepted queue item and its view reservation after commit.
  pub(crate) fn remove_pending(&self, session_id: &str, id: &str) -> StorageResult<()> {
    if let Some(pending) = self.pending_inputs.get(session_id) {
      self
        .pending_changes
        .borrow_mut()
        .push(PendingChange::Removed(pending, id.to_owned()));
    }
    Ok(())
  }

  /// Retire a view reservation when its live input leaves the queue.
  pub(crate) fn remove_pending_view(&self, session_id: &str, id: &str) {
    if let Some(pending) = self.pending_inputs.get(session_id) {
      self
        .pending_changes
        .borrow_mut()
        .push(PendingChange::RemovedView(pending, id.to_owned()));
    }
  }

  fn publish_pending_changes(self) {
    for change in self.pending_changes.into_inner() {
      match change {
        PendingChange::View(pending, id) => pending.publish_view(id),
        PendingChange::Removed(pending, id) => pending.remove(&id, PendingRemoval::Both),
        PendingChange::RemovedView(pending, id) => pending.remove(&id, PendingRemoval::Reservation),
      }
    }
  }
}

impl std::ops::Deref for HistoryTransaction<'_> {
  type Target = Connection;

  fn deref(&self) -> &Connection {
    self.connection
  }
}

enum PendingChange {
  View(Arc<PendingInputs>, String),
  Removed(Arc<PendingInputs>, String),
  RemovedView(Arc<PendingInputs>, String),
}

/// Borrow the writer's store on the calling thread until the lease drops.
///
/// No other thread can write while the lease lives. The lease stays on the
/// thread that took it.
pub(crate) struct WriterLease {
  /// Present until drop returns the store.
  store: Option<HistoryStore>,
  writer: HistoryWriter,
  _thread_bound: PhantomData<*const ()>,
}

impl WriterLease {
  /// Retain a steer in queue order without starting a database transaction.
  ///
  /// The input must still belong to the session that accepted it. Only an
  /// identical retry may reuse its ID.
  pub(crate) fn claim_pending(&self, pending: &Arc<PendingInputs>, message: PendingMessage) -> Result<()> {
    let session = &message.recipient_session_id;
    if let Some(error) = self.writer.failure(session) {
      return Err(error.into());
    }
    if !self
      .writer
      .pending(session)
      .is_some_and(|live| Arc::ptr_eq(&live, pending))
    {
      return Err(forge_history::storage_error!("pending input recipient changed before send").into());
    }
    if let Some(previous) = pending.get(&message.id)
      && message != *previous
    {
      return Err(forge_history::storage_error!("pending message ID {:?} is already in use", message.id).into());
    }
    pending.publish(message);
    Ok(())
  }
}

impl std::ops::Deref for WriterLease {
  type Target = HistoryStore;

  fn deref(&self) -> &HistoryStore {
    self.store.as_ref().expect("a live lease holds the store")
  }
}

impl std::ops::DerefMut for WriterLease {
  fn deref_mut(&mut self) -> &mut HistoryStore {
    self.store.as_mut().expect("a live lease holds the store")
  }
}

impl Drop for WriterLease {
  fn drop(&mut self) {
    LEASE_HELD.set(false);
    let Some(store) = self.store.take()
    else {
      return;
    };
    // A panic can leave a transaction open. The next holder would write inside
    // it.
    let connection = store.connection();
    if !connection.is_autocommit()
      && let Err(error) = connection.execute_batch("ROLLBACK")
    {
      tracing::error!(
        event_name = "history.lease_rollback_failed",
        cause = forge_history::database::storage_cause(&error)
      );
    }
    self.writer.state.return_store(store);
  }
}

/// Report that an earlier write with an unknown result blocks a session's
/// writes.
#[derive(Clone, Debug, thiserror::Error)]
#[error("history write failed for session {session_id}: {source}")]
pub(crate) struct HistoryWriteError {
  session_id: String,
  #[source]
  source: SharedStorageError,
}

/// Share the current writer, session state, and question snapshots by root.
#[derive(Default)]
pub(super) struct HistoryRoot {
  writer: Mutex<Weak<WriterState>>,
  opening_writer: Mutex<()>,
  sessions: Mutex<HashMap<String, SessionRegistration>>,
}

impl HistoryRoot {
  /// Keep one registration alive while any store handle uses this root.
  pub(super) fn shared(canonical_root: PathBuf) -> Arc<Self> {
    let mut roots = ROOTS.lock().unwrap_or_else(PoisonError::into_inner);
    if let Some(root) = roots.get(&canonical_root).and_then(Weak::upgrade) {
      return root;
    }
    roots.retain(|_, root| root.strong_count() > 0);
    let root = Arc::new(Self::default());
    roots.insert(canonical_root, Arc::downgrade(&root));
    root
  }

  /// Get the writer if opening has already completed.
  pub(super) fn started(&self) -> Option<HistoryWriter> {
    let state = self.writer.lock().unwrap_or_else(PoisonError::into_inner).upgrade()?;
    Some(HistoryWriter { state })
  }

  /// Share the committed facts for this opening or load them once.
  pub(super) fn bind_committed_session(
    &self,
    session_id: &str,
    open: impl FnOnce() -> Result<CommittedSession>,
  ) -> Result<Arc<CommittedSession>> {
    let mut sessions = self.lock_sessions()?;
    if let Some(session) = sessions.get(session_id).and_then(|entry| entry.committed.upgrade()) {
      return Ok(session);
    }
    sessions.retain(|_, entry| entry.is_live());
    let session = Arc::new(open()?);
    sessions.entry(session_id.to_owned()).or_default().committed = Arc::downgrade(&session);
    Ok(session)
  }

  /// Get an open session's committed facts without loading history.
  pub(super) fn committed_session(&self, session_id: &str) -> Result<Option<Arc<CommittedSession>>> {
    Ok(self.lock_sessions()?.get(session_id).and_then(|entry| entry.committed.upgrade()))
  }

  /// Find the committed questions that the live session reads.
  pub(super) fn question_cache(&self, session_id: &str) -> Result<Option<Arc<QuestionCache>>> {
    Ok(self.lock_sessions()?.get(session_id).and_then(|entry| entry.questions.upgrade()))
  }

  /// Register the committed question snapshot under the writer lease.
  pub(super) fn register_questions(
    &self,
    session_id: &str,
    questions: &Arc<QuestionCache>,
  ) -> Result<()> {
    let mut sessions = self.lock_sessions()?;
    sessions.retain(|_, entry| entry.is_live());
    sessions.entry(session_id.to_owned()).or_default().questions = Arc::downgrade(questions);
    Ok(())
  }

  #[expect(clippy::disallowed_methods, reason = "the writer opens the store borrowed by its leases")]
  fn open_writer(&self, path: &Path) -> Result<HistoryWriter> {
    // Serialize opens without blocking readers that only need an existing writer.
    let _opening = self.opening_writer.lock().unwrap_or_else(PoisonError::into_inner);
    if let Some(writer) = self.started() {
      return Ok(writer);
    }
    let state = Arc::new(WriterState::new(HistoryStore::open(path)?));
    *self.writer.lock().unwrap_or_else(PoisonError::into_inner) = Arc::downgrade(&state);
    Ok(HistoryWriter { state })
  }

  fn lock_sessions(&self) -> Result<MutexGuard<'_, HashMap<String, SessionRegistration>>> {
    self
      .sessions
      .lock()
      .map_err(|_| crate::HarnessError::Poisoned("live session registry lock poisoned"))
  }
}

#[derive(Default)]
struct SessionRegistration {
  committed: Weak<CommittedSession>,
  questions: Weak<QuestionCache>,
}

impl SessionRegistration {
  fn is_live(&self) -> bool {
    self.committed.strong_count() > 0 || self.questions.strong_count() > 0
  }
}

struct WriterState {
  queue: Mutex<StoreQueue>,
  /// Wakes waiting threads when a lease returns the store.
  returned: Condvar,
  /// First unverified failure of each blocked session.
  failures: Mutex<HashMap<String, HistoryWriteError>>,
  /// Counts failed writes, so a watcher that subscribes late still observes a
  /// failure.
  failed: tokio::sync::watch::Sender<u64>,
  pending_inputs: PendingInputRegistry,
  /// Idle read-only stores for this root, closed when the writer drops.
  readers: Arc<Mutex<Vec<HistoryStore>>>,
}

impl WriterState {
  fn new(store: HistoryStore) -> Self {
    Self {
      queue: Mutex::new(StoreQueue {
        store: Some(store),
        next_ticket: 0,
        serving: 0,
      }),
      returned: Condvar::new(),
      failures: Mutex::default(),
      failed: tokio::sync::watch::Sender::new(0),
      pending_inputs: PendingInputRegistry::default(),
      readers: Arc::default(),
    }
  }

  /// Wait in line for the store and take it.
  fn take_store(&self) -> HistoryStore {
    let mut queue = self.lock_queue();
    let ticket = queue.next_ticket;
    queue.next_ticket += 1;
    while queue.serving != ticket {
      queue = self
        .returned
        .wait(queue)
        .unwrap_or_else(PoisonError::into_inner);
    }
    queue
      .store
      .take()
      .expect("the served ticket finds the store returned")
  }

  /// Put the store back and serve the next ticket.
  fn return_store(&self, store: HistoryStore) {
    let mut queue = self.lock_queue();
    queue.store = Some(store);
    queue.serving += 1;
    self.returned.notify_all();
  }

  fn lock_queue(&self) -> MutexGuard<'_, StoreQueue> {
    self.queue.lock().unwrap_or_else(PoisonError::into_inner)
  }

  fn lock_failures(&self) -> MutexGuard<'_, HashMap<String, HistoryWriteError>> {
    self.failures.lock().unwrap_or_else(PoisonError::into_inner)
  }
}

/// Hand the store to waiting threads in ticket order.
struct StoreQueue {
  /// Absent while a lease holds it.
  store: Option<HistoryStore>,
  next_ticket: u64,
  /// Ticket that holds the store or may take it next.
  serving: u64,
}

/// Recognize saved storage and live writer failures through error wrappers.
pub(crate) fn is_storage_error(cause: &(dyn std::error::Error + 'static)) -> bool {
  cause.is::<HistoryWriteError>() || forge_history::is_storage_error(cause)
}

/// Run blocking work without holding a runtime worker that other tasks queue
/// behind.
///
/// A multi-thread runtime hands the worker's queued tasks to another thread for
/// the duration. A current-thread runtime has no second worker, and a thread
/// outside any runtime has no queue, so both run the work in place.
pub(crate) fn off_worker<Output>(work: impl FnOnce() -> Output) -> Output {
  let multi_thread = tokio::runtime::Handle::try_current()
    .is_ok_and(|runtime| runtime.runtime_flavor() == tokio::runtime::RuntimeFlavor::MultiThread);
  if multi_thread {
    tokio::task::block_in_place(work)
  }
  else {
    work()
  }
}


#[cfg(test)]
mod tests;
