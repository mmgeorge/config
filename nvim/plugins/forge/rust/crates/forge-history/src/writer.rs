//! One history writer per state directory.
//!
//! SQLite admits one write transaction at a time, so separate writable connections would
//! contend for its lock and fail once the busy timeout passes. The store also caches facts
//! about its rows, and live sessions hold queues of pending inputs. Both must change in the
//! same order as the commits they reflect. One writer therefore owns the only shared writable
//! store and lends it to one thread at a time, in the order the threads asked.
//!
//! A failed write that rolls back leaves its session available for retry. When the rollback
//! cannot be verified, the writer blocks later writes to that session before reporting the
//! failure.
//!
//! Waiting for the store blocks the calling thread. Async callers use the methods documented
//! as moving that wait off a runtime worker, or `tokio::task::spawn_blocking`.

use std::{
    cell::{Cell, RefCell},
    collections::HashMap,
    marker::PhantomData,
    path::{Path, PathBuf},
    sync::{Arc, Condvar, Mutex, MutexGuard, PoisonError, Weak},
};

use crate::{Context, Result};
use rusqlite::Connection;

use super::pending_messages::{PendingInputRegistry, PendingInputs, PendingMessage};
use crate::backend::HistoryBackend;

thread_local! {
    /// Whether this thread holds a lease. A second lease would wait on the first forever.
    static LEASE_HELD: Cell<bool> = const { Cell::new(false) };
}

/// Keep one live writer per canonical state directory for this backend.
pub struct WriterRegistry<Backend: HistoryBackend> {
    writers: Mutex<HashMap<PathBuf, Weak<WriterState<Backend::Store>>>>,
}

impl<Backend: HistoryBackend> WriterRegistry<Backend> {
    fn lock(&self) -> MutexGuard<'_, HashMap<PathBuf, Weak<WriterState<Backend::Store>>>> {
        self.writers.lock().unwrap_or_else(PoisonError::into_inner)
    }
}

impl<Backend: HistoryBackend> Default for WriterRegistry<Backend> {
    fn default() -> Self {
        Self {
            writers: Mutex::default(),
        }
    }
}

/// Share one state directory's writable store. The store closes with the last handle.
pub struct HistoryWriter<Backend: HistoryBackend> {
    state: Arc<WriterState<Backend::Store>>,
}

impl<Backend: HistoryBackend> HistoryWriter<Backend> {
    /// Get the writer for a state root, opening its store on first use.
    pub fn for_root(root: &Path) -> Result<Self> {
        std::fs::create_dir_all(root)
            .with_context(|| format!("create Harness data directory {}", root.display()))?;
        let key = super::state::directory(&std::fs::canonicalize(root)?);
        let mut writers = Backend::registry().lock();
        writers.retain(|_, state| state.strong_count() > 0);
        if let Some(state) = writers.get(&key).and_then(Weak::upgrade) {
            return Ok(Self { state });
        }
        let state = Arc::new(WriterState::new(Backend::open(root)?));
        writers.insert(key, Arc::downgrade(&state));
        Ok(Self { state })
    }

    /// Get an existing writer for the state root.
    pub fn started(root: &Path) -> Option<Self> {
        let key = super::state::directory(&std::fs::canonicalize(root).ok()?);
        let state = Backend::registry().lock().get(&key)?.upgrade()?;
        Some(Self { state })
    }

    /// Commit one transaction that no session's earlier failure can block.
    pub fn commit<Output>(
        &self,
        command: impl FnOnce(&HistoryTransaction<'_>) -> Result<Output>,
    ) -> Result<Output> {
        self.commit_then(None, command, |_| {})
    }

    /// Commit one transaction for a session, unless an unresolved failure blocks its writes.
    pub fn commit_session<Output>(
        &self,
        session_id: &str,
        command: impl FnOnce(&HistoryTransaction<'_>) -> Result<Output>,
    ) -> Result<Output> {
        self.commit_then(Some(session_id), command, |_| {})
    }

    /// Commit one transaction, then publish its output and queue changes before another
    /// thread can write. A failed write publishes nothing.
    ///
    /// The wait for earlier writes and the write itself move off a runtime worker thread.
    pub fn commit_then<Output>(
        &self,
        session_id: Option<&str>,
        command: impl FnOnce(&HistoryTransaction<'_>) -> Result<Output>,
        publish: impl FnOnce(&Output),
    ) -> Result<Output> {
        off_worker(|| {
            let lease = self.lease()?;
            if let Some(failure) = session_id.and_then(|id| self.failure(id)) {
                return Err(failure.into());
            }
            let connection = Backend::connection(&lease);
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
                // Some SQLite errors end the transaction, which leaves nothing to roll back.
                Err(error) if connection.is_autocommit() => return Err(error),
                Err(error) => return Err(self.roll_back(connection, session_id, error)),
            };
            if let Err(error) = connection
                .execute_batch("COMMIT")
                .context("commit history write")
            {
                return Err(self.roll_back(connection, session_id, error));
            }
            publish(&output);
            transaction.publish_pending_changes();
            Ok(output)
        })
    }

    /// Roll back a failed write, and block its session if SQLite cannot confirm the rollback.
    fn roll_back(
        &self,
        connection: &Connection,
        session_id: Option<&str>,
        error: crate::StorageError,
    ) -> crate::StorageError {
        let Err(rollback) = connection.execute_batch("ROLLBACK") else {
            return error;
        };
        let failure = Arc::new(crate::StorageError::RollbackFailure {
            rollback,
            source: Box::new(error),
        });
        if let Some(session_id) = session_id {
            self.block_session(session_id, failure.clone());
        }
        failure.into()
    }

    /// Stop later writes to a session whose last write has an unknown result.
    fn block_session(&self, session_id: &str, failure: Arc<crate::StorageError>) {
        self.state
            .lock_failures()
            .entry(session_id.to_owned())
            .or_insert_with(|| HistoryWriteError {
                session_id: session_id.to_owned(),
                source: crate::error::SharedStorageError(failure),
            });
        self.state.failed.send_modify(|count| *count += 1);
    }

    /// Get the failure that blocks a session's writes, if any.
    pub fn failure(&self, session_id: &str) -> Option<HistoryWriteError> {
        self.state.lock_failures().get(session_id).cloned()
    }

    /// Watch the count of failed writes. A watcher then asks `failure` about its own session.
    pub fn failed(&self) -> tokio::sync::watch::Receiver<u64> {
        self.state.failed.subscribe()
    }

    /// Run work that needs the whole store, such as a method that manages its own
    /// transactions. The outer error reports a store that could not be borrowed. The output is
    /// the command's own.
    ///
    /// The wait for earlier writes and the work itself move off a runtime worker thread.
    pub fn exclusive<Output>(
        &self,
        command: impl FnOnce(&mut Backend::Store) -> Output,
    ) -> Result<Output> {
        off_worker(|| Ok(command(&mut *self.lease()?)))
    }

    /// Borrow the store for one operation, opening the writer when needed.
    /// Move the wait for earlier writes off a runtime worker thread.
    pub fn lease_for(root: &Path) -> Result<WriterLease<Backend>> {
        let writer = Self::for_root(root)?;
        off_worker(|| writer.lease())
    }

    /// Borrow the store after every thread that asked earlier has returned it.
    ///
    /// Fails if this thread already holds a lease.
    pub fn lease(&self) -> Result<WriterLease<Backend>> {
        crate::ensure!(
            !LEASE_HELD.get(),
            "this thread already holds a history writer lease"
        );
        let store = self.state.take_store();
        LEASE_HELD.set(true);
        Ok(WriterLease {
            store: Some(store),
            writer: self.clone(),
            _thread_bound: PhantomData,
        })
    }

    /// Borrow only the store's SQLite connection, in the same order as `lease`.
    pub fn connection(&self) -> Result<ConnectionLease<Backend>> {
        self.lease().map(ConnectionLease)
    }

    /// Switch to the new session's inputs between history writes.
    pub fn attach_pending(&self, session_id: &str, pending: &Arc<PendingInputs>) -> Result<()> {
        let _lease = self.lease()?;
        self.state.pending_inputs.attach(session_id, pending);
        Ok(())
    }

    /// Get the currently attached recipient.
    pub fn pending(&self, session_id: &str) -> Option<Arc<PendingInputs>> {
        self.state.pending_inputs.get(session_id)
    }

    /// Read the discussion inputs still waiting for an exchange, as session and input IDs.
    pub fn pending_view_inputs(&self) -> Vec<(String, String)> {
        self.state.pending_inputs.view_inputs()
    }

    /// Get this root's pool of idle read-only handles.
    pub(super) fn reader_pool(&self) -> &Arc<Mutex<Vec<Backend::Store>>> {
        &self.state.readers
    }
}

impl<Backend: HistoryBackend> Clone for HistoryWriter<Backend> {
    fn clone(&self) -> Self {
        Self {
            state: self.state.clone(),
        }
    }
}

/// Lend an open write transaction to one command.
pub struct HistoryTransaction<'write> {
    connection: &'write Connection,
    pending_changes: RefCell<Vec<PendingChange>>,
    pending_inputs: &'write PendingInputRegistry,
}

impl HistoryTransaction<'_> {
    /// Stage a discussion input that remains visible until an exchange admits it.
    pub fn save_view_input(&self, session_id: &str, input_id: &str) -> Result<()> {
        let pending = self
            .pending_inputs
            .get(session_id)
            .context("pending input recipient is offline")?;
        self.pending_changes
            .borrow_mut()
            .push(PendingChange::View(pending, input_id.to_owned()));
        Ok(())
    }

    /// Retire an accepted queue item and its view reservation after commit.
    pub fn remove_pending(&self, session_id: &str, id: &str) -> Result<()> {
        if let Some(pending) = self.pending_inputs.get(session_id) {
            self.pending_changes
                .borrow_mut()
                .push(PendingChange::Removed(pending, id.to_owned()));
        }
        Ok(())
    }

    /// Retire a view reservation when its live input leaves the queue.
    pub fn remove_pending_view(&self, session_id: &str, id: &str) {
        if let Some(pending) = self.pending_inputs.get(session_id) {
            self.pending_changes
                .borrow_mut()
                .push(PendingChange::RemovedView(pending, id.to_owned()));
        }
    }

    fn publish_pending_changes(self) {
        for change in self.pending_changes.into_inner() {
            match change {
                PendingChange::View(pending, id) => pending.publish_view(id),
                PendingChange::Removed(pending, id) => pending.remove_with_view(&id),
                PendingChange::RemovedView(pending, id) => pending.remove_view(&id),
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
/// No other thread can write while the lease lives. The lease stays on the thread that took it.
pub struct WriterLease<Backend: HistoryBackend> {
    /// Present until drop returns the store.
    store: Option<Backend::Store>,
    writer: HistoryWriter<Backend>,
    _thread_bound: PhantomData<*const ()>,
}

impl<Backend: HistoryBackend> WriterLease<Backend> {
    /// Retain a steer in queue order without starting a database transaction.
    ///
    /// The input must still belong to the session that accepted it. Only an
    /// identical retry may reuse its ID.
    pub fn claim_pending(
        &self,
        pending: &Arc<PendingInputs>,
        message: PendingMessage,
    ) -> Result<()> {
        let session = &message.recipient_session_id;
        if let Some(error) = self.writer.failure(session) {
            return Err(error.into());
        }
        crate::ensure!(
            self.writer
                .pending(session)
                .is_some_and(|live| Arc::ptr_eq(&live, pending)),
            "pending input recipient changed before send"
        );
        if let Some(previous) = pending.get(&message.id) {
            crate::ensure!(
                message == *previous,
                "pending message ID {:?} is already in use",
                message.id
            );
        }
        pending.publish(message);
        Ok(())
    }
}

impl<Backend: HistoryBackend> std::ops::Deref for WriterLease<Backend> {
    type Target = Backend::Store;
    fn deref(&self) -> &Backend::Store {
        self.store.as_ref().expect("a live lease holds the store")
    }
}

impl<Backend: HistoryBackend> std::ops::DerefMut for WriterLease<Backend> {
    fn deref_mut(&mut self) -> &mut Backend::Store {
        self.store.as_mut().expect("a live lease holds the store")
    }
}

impl<Backend: HistoryBackend> Drop for WriterLease<Backend> {
    fn drop(&mut self) {
        LEASE_HELD.set(false);
        let Some(store) = self.store.take() else {
            return;
        };
        // A panic can leave a transaction open. The next holder would write inside it.
        let connection = Backend::connection(&store);
        if !connection.is_autocommit()
            && let Err(error) = connection.execute_batch("ROLLBACK")
        {
            tracing::error!(
                event_name = "history.lease_rollback_failed",
                cause = crate::database::storage_cause(&error)
            );
        }
        self.writer.state.return_store(store);
    }
}

/// Borrow just the writer's SQLite connection.
pub struct ConnectionLease<Backend: HistoryBackend>(WriterLease<Backend>);

impl<Backend: HistoryBackend> std::ops::Deref for ConnectionLease<Backend> {
    type Target = Connection;
    fn deref(&self) -> &Connection {
        Backend::connection(&self.0)
    }
}

/// Report that an earlier write with an unknown result blocks a session's writes.
#[derive(Clone, Debug, thiserror::Error)]
#[error("history write failed for session {session_id}: {source}")]
pub struct HistoryWriteError {
    session_id: String,
    #[source]
    source: crate::error::SharedStorageError,
}

struct WriterState<Store> {
    queue: Mutex<StoreQueue<Store>>,
    /// Wakes waiting threads when a lease returns the store.
    returned: Condvar,
    /// First unverified failure of each blocked session.
    failures: Mutex<HashMap<String, HistoryWriteError>>,
    /// Counts failed writes, so a watcher that subscribes late still observes a failure.
    failed: tokio::sync::watch::Sender<u64>,
    pending_inputs: PendingInputRegistry,
    /// Idle read-only stores for this root, closed when the writer drops.
    readers: Arc<Mutex<Vec<Store>>>,
}

impl<Store> WriterState<Store> {
    fn new(store: Store) -> Self {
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
    fn take_store(&self) -> Store {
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
    fn return_store(&self, store: Store) {
        let mut queue = self.lock_queue();
        queue.store = Some(store);
        queue.serving += 1;
        self.returned.notify_all();
    }

    fn lock_queue(&self) -> MutexGuard<'_, StoreQueue<Store>> {
        self.queue.lock().unwrap_or_else(PoisonError::into_inner)
    }

    fn lock_failures(&self) -> MutexGuard<'_, HashMap<String, HistoryWriteError>> {
        self.failures.lock().unwrap_or_else(PoisonError::into_inner)
    }
}

/// Hand the store to waiting threads in ticket order.
struct StoreQueue<Store> {
    /// Absent while a lease holds it.
    store: Option<Store>,
    next_ticket: u64,
    /// Ticket that holds the store or may take it next.
    serving: u64,
}

/// Run blocking work without holding a runtime worker that other tasks queue behind.
///
/// A multi-thread runtime hands the worker's queued tasks to another thread for the duration.
/// A current-thread runtime has no second worker, and a thread outside any runtime has no
/// queue, so both run the work in place.
fn off_worker<Output>(work: impl FnOnce() -> Output) -> Output {
    let multi_thread = tokio::runtime::Handle::try_current().is_ok_and(|runtime| {
        runtime.runtime_flavor() == tokio::runtime::RuntimeFlavor::MultiThread
    });
    if multi_thread {
        tokio::task::block_in_place(work)
    } else {
        work()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::tests::{FixtureBackend, seed_session};
    type HistoryWriter = super::HistoryWriter<FixtureBackend>;

    /// Open two sessions and a separate read-only connection.
    fn fixture() -> Result<(
        tempfile::TempDir,
        HistoryWriter,
        crate::database::HistoryConnection,
    )> {
        let root = tempfile::tempdir()?;
        let store = FixtureBackend::open(root.path())?;
        for id in ["session", "other"] {
            seed_session(&store, id)?;
        }
        drop(store);
        let reader = FixtureBackend::read_only(root.path())?;
        let writer = HistoryWriter::for_root(root.path())?;
        Ok((root, writer, reader))
    }

    fn insert_notice(connection: &Connection, session: &str, message: &str) -> Result<()> {
        connection.execute(
            "INSERT INTO notice (session_id, display_at_ms, kind, heading) VALUES (?1, 0, 0, ?2)",
            [session, message],
        )?;
        Ok(())
    }

    fn notices(reader: &Connection) -> Result<Vec<String>> {
        let mut statement = reader.prepare("SELECT heading FROM notice ORDER BY id")?;
        let rows = statement.query_map([], |row| row.get(0))?;
        Ok(rows.collect::<rusqlite::Result<_>>()?)
    }

    /// Insert a notice whose missing owner SQLite verifies at commit.
    fn defer_missing_owner(transaction: &HistoryTransaction<'_>) -> Result<()> {
        transaction.pragma_update(None, "defer_foreign_keys", "ON")?;
        insert_notice(transaction, "missing", "orphan")
    }

    /// Reject every rollback on this connection so the writer cannot confirm one.
    fn deny_rollback(connection: &Connection) -> Result<()> {
        use rusqlite::hooks::{AuthAction, AuthContext, Authorization, TransactionOperation};

        connection.authorizer(Some(|context: AuthContext<'_>| match context.action {
            AuthAction::Savepoint {
                operation: TransactionOperation::Rollback,
                ..
            }
            | AuthAction::Transaction {
                operation: TransactionOperation::Rollback,
            } => Authorization::Deny,
            _ => Authorization::Allow,
        }))?;
        Ok(())
    }

    #[test]
    fn view_input_requires_an_open_session_and_appears_after_commit() -> Result<()> {
        let (_root, writer, _reader) = fixture()?;
        assert!(
            writer
                .commit(|transaction| transaction.save_view_input("session", "format"))
                .is_err()
        );
        let first = Arc::default();
        writer.attach_pending("session", &first)?;
        assert!(
            writer
                .commit(|transaction| {
                    transaction.save_view_input("session", "format")?;
                    defer_missing_owner(transaction)
                })
                .is_err()
        );
        assert!(writer.pending_view_inputs().is_empty());
        writer.commit(|transaction| transaction.save_view_input("session", "format"))?;
        assert_eq!(
            writer.pending_view_inputs(),
            [("session".to_owned(), "format".to_owned())]
        );
        Ok(())
    }

    #[test]
    fn replaced_session_cannot_claim_pending_input() -> Result<()> {
        let (_root, writer, _reader) = fixture()?;
        let first = Arc::default();
        writer.attach_pending("session", &first)?;
        let replacement = Arc::default();
        writer.attach_pending("session", &replacement)?;
        let message = PendingMessage::prepare(
            "format".into(),
            "session".into(),
            &forge_exchange::input::ProviderInput::from_user_text("Format the report"),
        )?;
        assert!(writer.lease()?.claim_pending(&first, message).is_err());
        assert!(first.is_empty());
        assert!(replacement.is_empty());
        Ok(())
    }

    /// Threads that wait for the store receive it in the order they asked.
    #[test]
    fn waiting_threads_take_the_lease_in_order() -> Result<()> {
        let (_root, writer, reader) = fixture()?;
        let held = writer.lease()?;
        let waiting = ["first", "second"].map(|message| {
            let tickets = writer.state.lock_queue().next_ticket;
            let waiter = writer.clone();
            let thread = std::thread::spawn(move || {
                waiter.commit(|transaction| insert_notice(transaction, "session", message))
            });
            while writer.state.lock_queue().next_ticket == tickets {
                std::thread::yield_now();
            }
            thread
        });
        assert!(notices(&reader)?.is_empty());
        drop(held);
        for thread in waiting {
            thread.join().unwrap()?;
        }
        assert_eq!(notices(&reader)?, ["first", "second"]);
        Ok(())
    }

    /// A panic discards its write and returns the store without an open transaction.
    #[test]
    fn panicking_write_rolls_back_and_returns_the_store() -> Result<()> {
        let (_root, writer, reader) = fixture()?;
        let panicked = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            writer.commit_session("session", |transaction| -> Result<()> {
                insert_notice(transaction, "session", "discarded")?;
                panic!("fixture write panic");
            })
        }));
        assert!(panicked.is_err());
        assert!(writer.connection()?.is_autocommit());
        writer.commit_session("session", |transaction| {
            insert_notice(transaction, "session", "retried")
        })?;
        assert_eq!(notices(&reader)?, ["retried"]);
        Ok(())
    }

    /// Block settled writes to a blocked session while other sessions can still commit.
    #[test]
    fn unresolved_history_write_blocks_only_its_session() -> Result<()> {
        let (_root, writer, reader) = fixture()?;
        let failures = writer.failed();
        writer.block_session(
            "session",
            Arc::new(crate::StorageError::InvalidState(
                "commit result unavailable".into(),
            )),
        );
        let refused = writer.commit_session("session", |transaction| {
            insert_notice(transaction, "session", "refused")
        });
        assert!(refused.is_err());
        writer.commit_session("other", |transaction| {
            insert_notice(transaction, "other", "unrelated")
        })?;
        assert_eq!(notices(&reader)?, ["unrelated"]);
        assert!(
            writer
                .failure("session")
                .is_some_and(|failure| failure.to_string().contains("commit result unavailable"))
        );
        assert!(writer.failure("other").is_none());
        assert!(failures.has_changed().unwrap());
        Ok(())
    }

    /// A rejected write whose rollback succeeds leaves its session retryable.
    #[test]
    fn rolled_back_write_does_not_block_its_session() -> Result<()> {
        let (_root, writer, reader) = fixture()?;
        let refused = writer.commit_session("session", |transaction| -> Result<()> {
            insert_notice(transaction, "session", "discarded")?;
            crate::bail!("refused");
        });
        assert!(refused.is_err());
        let error = writer
            .commit_session("session", defer_missing_owner)
            .unwrap_err();
        assert!(
            error
                .chain_display()
                .contains("FOREIGN KEY constraint failed")
        );
        assert!(notices(&reader)?.is_empty());
        assert!(writer.failure("session").is_none());
        writer.commit_session("session", |transaction| {
            insert_notice(transaction, "session", "retried")
        })?;
        assert_eq!(notices(&reader)?, ["retried"]);
        Ok(())
    }

    /// An unconfirmed rollback blocks its session with the failure returned to the caller.
    #[test]
    fn failed_rollback_blocks_its_session_with_both_sqlite_failures() -> Result<()> {
        let (_root, writer, _reader) = fixture()?;
        let error = writer
            .commit_session("session", |transaction| {
                deny_rollback(transaction)?;
                insert_notice(transaction, "missing", "orphan")
            })
            .unwrap_err();
        let crate::StorageError::Shared(reported) = &error else {
            panic!("the caller did not receive the shared typed failure");
        };
        assert!(matches!(
            reported.0.as_ref(),
            crate::StorageError::RollbackFailure { .. }
        ));
        let failure = writer
            .failure("session")
            .expect("unconfirmed rollback blocks writes");
        assert!(Arc::ptr_eq(&reported.0, &failure.source.0));
        for diagnostic in [error.chain_display(), failure.source.0.chain_display()] {
            assert!(diagnostic.contains("FOREIGN KEY constraint failed"));
            assert!(diagnostic.contains("not authorized"));
        }
        assert!(writer.failure("other").is_none());
        Ok(())
    }
}
