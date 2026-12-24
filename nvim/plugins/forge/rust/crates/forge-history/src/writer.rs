//! One history writer thread per state root.
//!
//! A commit with `synchronous=FULL` waits on the disk, so a caller that commits inline paces
//! itself, and every task queued behind it, by the disk. This module moves those commits to
//! one named thread. Callers queue commands; the thread drains the queue, runs every queued
//! command inside one transaction, and commits once, so a burst of writes shares one sync.
//!
//! Commands return their outputs only after their batch commits. A command whose rollback can
//! be verified leaves its scope available for retry. When the writer cannot establish the
//! durable result, it fences the affected scope before reporting the failure.
//!
//! The API blocks on standard-library primitives. Async callers wrap the blocking calls in
//! `tokio::task::spawn_blocking`.

use std::{
    cell::RefCell,
    collections::{HashMap, VecDeque},
    path::{Path, PathBuf},
    sync::{Arc, Condvar, Mutex, MutexGuard, Weak, mpsc},
    thread::{JoinHandle, ThreadId},
};

use crate::{Context, Result};
use rusqlite::Connection;

use super::pending_messages::{PendingInputs, PendingInputRegistry, PendingMessage, PendingView};
use crate::backend::HistoryBackend;

/// Name the state protected by a write fence.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum WriteScope {
    Session(String),
}

impl std::fmt::Display for WriteScope {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Session(session) => write!(formatter, "session {session}"),
        }
    }
}

/// Report that a scope's saved state stopped at an earlier write.
#[derive(Clone, Debug, thiserror::Error)]
#[error("history write failed for {scope}: {source}")]
pub struct HistoryWriteError {
    scope: WriteScope,
    #[source]
    source: crate::error::SharedStorageError,
}

/// Lend the batch transaction to one command. The command runs inside its own savepoint.
pub struct HistoryTransaction<'batch> {
    connection: &'batch Connection,
    pending_changes: RefCell<Vec<PendingChange>>,
    pending_inputs: &'batch PendingInputRegistry,
}

enum PendingChange {
    Enqueued(Arc<PendingInputs>, PendingMessage),
    View(Arc<PendingInputs>, PendingView),
    Removed(Arc<PendingInputs>, String),
    RemovedView(Arc<PendingInputs>, String),
}

impl HistoryTransaction<'_> {
    /// Queue input only after the surrounding transaction commits.
    pub fn enqueue_pending(&self, message: PendingMessage) -> Result<()> {
        let pending = self
            .pending_inputs
            .get(&message.recipient_session_id)
            .context("pending input recipient is offline")?;
        let mut changes = self.pending_changes.borrow_mut();
        let exists = changes.iter().rev().find_map(|change| match change {
            PendingChange::Enqueued(target, existing)
                if Arc::ptr_eq(target, &pending) && existing.id == message.id => Some(true),
            PendingChange::Removed(target, id)
                if Arc::ptr_eq(target, &pending) && id == &message.id => Some(false),
            _ => None,
        }).unwrap_or_else(|| pending.contains(&message.id));
        crate::ensure!(!exists, "pending message ID {:?} is already in use", message.id);
        changes.push(PendingChange::Enqueued(pending, message));
        Ok(())
    }

    /// Stage a view reservation before committing the command receipt.
    pub fn save_view_input(
        &self,
        session_id: &str,
        message: &forge_exchange::input::InputMessage,
        discussion: bool,
    ) -> Result<()> {
        let pending = self
            .pending_inputs
            .get(session_id)
            .context("pending input recipient is offline")?;
        let message = Arc::new(message.clone());
        let reservation = if discussion {
            PendingView::DiscussionInput(message)
        } else {
            PendingView::StatusChange(message)
        };
        self.pending_changes
            .borrow_mut()
            .push(PendingChange::View(pending, reservation));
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
}

impl std::ops::Deref for HistoryTransaction<'_> {
    type Target = Connection;
    fn deref(&self) -> &Connection {
        self.connection
    }
}

type TransactionCommand = Box<dyn FnOnce(&HistoryTransaction<'_>) -> Result<()> + Send>;
type CommandSettlement = Box<dyn FnOnce(Result<()>) + Send>;

enum QueuedCommand<Store> {
    Awaited {
        scope: Option<WriteScope>,
        run: TransactionCommand,
        settle: CommandSettlement,
    },
    /// A caller waiting to borrow the store between batches.
    Lend(LendOffer<Store>),
}

/// Pass the writer's store to one caller thread and back.
struct LendSlot<Store> {
    state: Mutex<LendState<Store>>,
    changed: Condvar,
}

enum LendState<Store> {
    /// The caller waits for the writer to reach its place in the queue.
    Waiting,
    Lent(Box<Store>),
    /// The caller holds the store.
    Held,
    Returned(Box<Store>),
    /// The writer stopped before it reached this offer.
    Abandoned,
}

impl<Store> LendSlot<Store> {
    fn lock(&self) -> MutexGuard<'_, LendState<Store>> {
        self.state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
    }
}

/// The queued half of a lease. Dropping it unserved releases the waiting caller.
struct LendOffer<Store>(Arc<LendSlot<Store>>);

impl<Store> LendOffer<Store> {
    /// Lend the store and wait on this thread until the caller returns it.
    fn lend(self, store: Box<Store>) -> Box<Store> {
        let mut state = self.0.lock();
        *state = LendState::Lent(store);
        self.0.changed.notify_all();
        loop {
            if let LendState::Returned(_) = &*state {
                let LendState::Returned(store) = std::mem::replace(&mut *state, LendState::Held)
                else {
                    unreachable!("the state was matched as returned");
                };
                return store;
            }
            state = self
                .0
                .changed
                .wait(state)
                .unwrap_or_else(std::sync::PoisonError::into_inner);
        }
    }
}

impl<Store> Drop for LendOffer<Store> {
    fn drop(&mut self) {
        let mut state = self.0.lock();
        if matches!(*state, LendState::Waiting) {
            *state = LendState::Abandoned;
            self.0.changed.notify_all();
        }
    }
}

thread_local! {
    /// Whether this thread holds a lease. A second lease would wait on the first forever.
    static LEASE_HELD: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// Borrow the writer's store on the calling thread, in queue order.
///
/// The writer thread waits while the lease lives, so every statement the holder runs is
/// ordered after the commands queued before the lease and before those queued after it. The
/// lease stays on the thread that took it.
pub struct WriterLease<Backend: HistoryBackend> {
    slot: Arc<LendSlot<Backend::Store>>,
    store: Option<Box<Backend::Store>>,
    /// Keeps the writer alive until the borrowed store returns.
    writer: HistoryWriter<Backend>,
    _thread_bound: std::marker::PhantomData<*const ()>,
}

impl<Backend: HistoryBackend> WriterLease<Backend> {
    /// Retain a steer in queue order without starting a database transaction.
    ///
    /// The input must still belong to the session that accepted it. Only an
    /// identical retry may reuse its ID.
    pub fn claim_pending(&self, pending: &Arc<PendingInputs>, message: PendingMessage) -> Result<()> {
        let session = &message.recipient_session_id;
        if let Some(error) = self.writer.failure(&WriteScope::Session(session.clone())) {
            return Err(error.into());
        }
        crate::ensure!(
            self.writer.pending(session).is_some_and(|live| Arc::ptr_eq(&live, pending)),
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

/// Borrow just the writer's SQLite connection.
pub struct ConnectionLease<Backend: HistoryBackend>(WriterLease<Backend>);

impl<Backend: HistoryBackend> std::ops::Deref for ConnectionLease<Backend> {
    type Target = Connection;
    fn deref(&self) -> &Connection {
        Backend::connection(&self.0)
    }
}

impl<Backend: HistoryBackend> std::ops::DerefMut for ConnectionLease<Backend> {
    fn deref_mut(&mut self) -> &mut Connection {
        Backend::connection_mut(&mut self.0)
    }
}

impl<Backend: HistoryBackend> Drop for WriterLease<Backend> {
    fn drop(&mut self) {
        LEASE_HELD.with(|held| held.set(false));
        if let Some(store) = self.store.take() {
            *self.slot.lock() = LendState::Returned(store);
            self.slot.changed.notify_all();
        }
    }
}

struct WriterQueue<Store> {
    commands: VecDeque<QueuedCommand<Store>>,
    failure: HashMap<WriteScope, HistoryWriteError>,
    closing: bool,
    stopped: bool,
}

struct WriterShared<Store> {
    queue: Mutex<WriterQueue<Store>>,
    /// Wakes the writer thread for new work or closing.
    work: Condvar,
    /// Counts failed scopes, so a watcher that subscribes late still observes a failure.
    failed: tokio::sync::watch::Sender<u64>,
    /// Advance after a batch changes durable history.
    committed: tokio::sync::watch::Sender<u64>,
    pending_inputs: PendingInputRegistry,
}

impl<Store> WriterShared<Store> {
    fn lock(&self) -> MutexGuard<'_, WriterQueue<Store>> {
        self.queue
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
    }
}

/// Stop and join the writer thread when the last handle drops, so the state lease and the
/// database file are released before the owner continues.
struct WriterThread<Store> {
    shared: Arc<WriterShared<Store>>,
    thread: Option<JoinHandle<()>>,
    thread_id: ThreadId,
    /// Idle read-only stores for this root, closed when the writer drops.
    readers: Arc<Mutex<Vec<Store>>>,
}

impl<Store> Drop for WriterThread<Store> {
    fn drop(&mut self) {
        self.shared.lock().closing = true;
        self.shared.work.notify_all();
        if std::thread::current().id() != self.thread_id
            && let Some(thread) = self.thread.take()
        {
            let _ = thread.join();
        }
    }
}

/// Keep one live writer per canonical state directory for this backend.
pub struct WriterRegistry<Backend: HistoryBackend> {
    writers: Mutex<HashMap<PathBuf, Weak<WriterThread<Backend::Store>>>>,
}

impl<Backend: HistoryBackend> Default for WriterRegistry<Backend> {
    fn default() -> Self {
        Self {
            writers: Mutex::default(),
        }
    }
}

/// Queue history writes for the one thread that commits them.
pub struct HistoryWriter<Backend: HistoryBackend> {
    thread: Arc<WriterThread<Backend::Store>>,
}

impl<Backend: HistoryBackend> Clone for HistoryWriter<Backend> {
    fn clone(&self) -> Self {
        Self {
            thread: self.thread.clone(),
        }
    }
}

impl<Backend: HistoryBackend> HistoryWriter<Backend> {
    /// Get the writer for a state root, starting its thread on first use.
    pub fn for_root(root: &Path) -> Result<Self> {
        std::fs::create_dir_all(root)
            .with_context(|| format!("create Harness data directory {}", root.display()))?;
        let key = super::state::directory(&std::fs::canonicalize(root)?);
        let mut registry = Backend::registry()
            .writers
            .lock()
            .map_err(|_| crate::storage_error!("history writer registry lock poisoned"))?;
        registry.retain(|_, entry| entry.strong_count() > 0);
        if let Some(thread) = registry.get(&key).and_then(Weak::upgrade)
            && !thread.shared.lock().closing
        {
            return Ok(Self { thread });
        }
        let shared = Arc::new(WriterShared {
            queue: Mutex::new(WriterQueue {
                commands: VecDeque::new(),
                failure: HashMap::new(),
                closing: false,
                stopped: false,
            }),
            work: Condvar::new(),
            failed: tokio::sync::watch::Sender::new(0),
            committed: tokio::sync::watch::Sender::new(0),
            pending_inputs: PendingInputRegistry::default(),
        });
        let (opened, open_result) = mpsc::sync_channel(1);
        let thread_shared = shared.clone();
        let thread_root = root.to_owned();
        let thread = std::thread::Builder::new()
            .name("forge-history-writer".into())
            .spawn(move || {
                let _stopped = StoppedOnExit(thread_shared.clone());
                let opened_store = Backend::open(&thread_root);
                let store = match opened_store {
                    Ok(store) => {
                        let _ = opened.send(Ok(()));
                        store
                    }
                    Err(error) => {
                        let _ = opened.send(Err(error));
                        return;
                    }
                };
                run::<Backend>(Box::new(store), &thread_shared);
            })
            .context("start history writer thread")?;
        let thread_id = thread.thread().id();
        let thread = Arc::new(WriterThread {
            shared,
            thread: Some(thread),
            thread_id,
            readers: Arc::default(),
        });
        open_result
            .recv()
            .context("history writer thread ended before opening storage")??;
        registry.insert(key, Arc::downgrade(&thread));
        Ok(Self { thread })
    }

    /// Get an existing writer for the state root.
    pub fn started(root: &Path) -> Option<Self> {
        let key = super::state::directory(&std::fs::canonicalize(root).ok()?);
        let thread = Backend::registry()
            .writers
            .lock()
            .ok()?
            .get(&key)
            .and_then(Weak::upgrade)?;
        let open = !thread.shared.lock().closing;
        open.then_some(Self { thread })
    }

    /// Get this root's pool of idle read-only handles.
    pub(super) fn reader_pool(&self) -> &Arc<Mutex<Vec<Backend::Store>>> {
        &self.thread.readers
    }

    fn shared(&self) -> &WriterShared<Backend::Store> {
        &self.thread.shared
    }

    /// Switch to the new session's inputs between history writes.
    pub fn attach_pending(
        &self,
        session_id: &str,
        pending: &Arc<PendingInputs>,
    ) -> Result<()> {
        let _lease = self.lease()?;
        self.shared().pending_inputs.attach(session_id, pending);
        Ok(())
    }

    /// Get the currently attached recipient.
    pub fn pending(&self, session_id: &str) -> Option<Arc<PendingInputs>> {
        self.shared().pending_inputs.get(session_id)
    }

    /// Read live view reservations for discussion and Status cards.
    pub fn pending_view_inputs(&self) -> Vec<(String, PendingView)> {
        self.shared().pending_inputs.view_inputs()
    }

    /// Run one command in the next batch and return its output after that batch commits.
    pub fn commit<Output: Send + 'static>(
        &self,
        command: impl FnOnce(&HistoryTransaction<'_>) -> Result<Output> + Send + 'static,
    ) -> Result<Output> {
        self.commit_with_scope(None, command)
    }

    /// Wait for a live write whose owner can retry a confirmed rollback.
    pub fn commit_scoped<Output: Send + 'static>(
        &self,
        scope: WriteScope,
        command: impl FnOnce(&HistoryTransaction<'_>) -> Result<Output> + Send + 'static,
    ) -> Result<Output> {
        self.commit_with_scope(Some(scope), command)
    }

    /// Commit one transaction over borrowed cached facts in writer queue order.
    /// Update the captured queues while the lease still excludes other writers.
    pub fn commit_borrowed<Output>(
        &self,
        scope: WriteScope,
        command: impl FnOnce(&HistoryTransaction<'_>) -> Result<Output>,
    ) -> Result<Output> {
        self.commit_borrowed_then(Some(scope), command, |_| {})
    }

    /// Publish a prepared cached value after commit and before returning the writer lease.
    pub fn commit_borrowed_then<Output>(
        &self,
        scope: Option<WriteScope>,
        command: impl FnOnce(&HistoryTransaction<'_>) -> Result<Output>,
        publish: impl FnOnce(&Output),
    ) -> Result<Output> {
        off_worker(|| {
            let mut lease = self.connection()?;
            if let Some(failure) = scope.as_ref().and_then(|scope| self.failure(scope)) {
                return Err(failure.into());
            }
            let write = lease
                .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)
                .context("begin history write")?;
            let connection: &Connection = &write;
            let transaction = HistoryTransaction {
                connection,
                pending_changes: RefCell::new(Vec::new()),
                pending_inputs: &self.shared().pending_inputs,
            };
            let changed = connection.total_changes();
            let output = match command(&transaction) {
                Ok(output) => output,
                Err(error) => {
                    if !connection.is_autocommit()
                        && let Err(rollback) = connection.execute_batch("ROLLBACK")
                    {
                        let error = std::sync::Arc::new(crate::StorageError::RollbackFailure {
                            rollback,
                            source: Box::new(error),
                        });
                        if let Some(scope) = scope {
                            self.fence_scope(scope, error.clone());
                        }
                        return Err(crate::StorageError::from(error));
                    }
                    return Err(error);
                }
            };
            if let Err(error) = connection
                .execute_batch("COMMIT")
                .context("commit history write")
            {
                if let Err(rollback) = connection.execute_batch("ROLLBACK") {
                    let error = std::sync::Arc::new(crate::StorageError::RollbackFailure {
                        rollback,
                        source: Box::new(error),
                    });
                    if let Some(scope) = scope {
                        self.fence_scope(scope, error.clone());
                    }
                    return Err(crate::StorageError::from(error));
                }
                return Err(error);
            }
            publish(&output);
            publish_pending_changes(transaction.pending_changes.into_inner());
            if changed != connection.total_changes() {
                self.publish_commit();
            }
            Ok(output)
        })
    }

    fn commit_with_scope<Output: Send + 'static>(
        &self,
        scope: Option<WriteScope>,
        command: impl FnOnce(&HistoryTransaction<'_>) -> Result<Output> + Send + 'static,
    ) -> Result<Output> {
        let output = Arc::new(Mutex::new(None));
        let written = output.clone();
        let (settled, settlement) = mpsc::sync_channel(1);
        self.push(QueuedCommand::Awaited {
            scope,
            run: Box::new(move |transaction| {
                let value = command(transaction)?;
                *written
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner) = Some(value);
                Ok(())
            }),
            settle: Box::new(move |result| {
                let _ = settled.send(result);
            }),
        })?;
        off_worker(|| settlement.recv())
            .context("history writer stopped before the command settled")??;
        output
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .take()
            .context("history writer settled a command without its output")
    }

    /// Borrow the store after every command queued before this call has settled.
    pub fn lease(&self) -> Result<WriterLease<Backend>> {
        crate::ensure!(
            std::thread::current().id() != self.thread.thread_id,
            "the history writer thread cannot lease its own store"
        );
        crate::ensure!(
            !LEASE_HELD.with(std::cell::Cell::get),
            "this thread already holds a history writer lease"
        );
        let slot = Arc::new(LendSlot {
            state: Mutex::new(LendState::Waiting),
            changed: Condvar::new(),
        });
        self.push(QueuedCommand::Lend(LendOffer(slot.clone())))?;
        let mut state = slot.lock();
        loop {
            match &*state {
                LendState::Lent(_) => break,
                LendState::Abandoned => {
                    crate::bail!("the history writer stopped before lending its store")
                }
                LendState::Waiting | LendState::Held | LendState::Returned(_) => {
                    state = slot
                        .changed
                        .wait(state)
                        .unwrap_or_else(std::sync::PoisonError::into_inner);
                }
            }
        }
        let LendState::Lent(store) = std::mem::replace(&mut *state, LendState::Held) else {
            unreachable!("the state was matched as lent");
        };
        drop(state);
        LEASE_HELD.with(|held| held.set(true));
        Ok(WriterLease {
            slot,
            store: Some(store),
            writer: self.clone(),
            _thread_bound: std::marker::PhantomData,
        })
    }

    /// Borrow the store for one operation, starting the writer when needed.
    /// Move the wait for earlier work off a runtime worker thread.
    pub fn lease_for(root: &Path) -> Result<WriterLease<Backend>> {
        let writer = Self::for_root(root)?;
        off_worker(|| writer.lease())
    }

    /// Borrow the writer's connection after every command queued before this call has settled.
    pub fn connection(&self) -> Result<ConnectionLease<Backend>> {
        self.lease().map(ConnectionLease)
    }

    /// Run work that needs the whole store, such as a method that manages its own
    /// transactions, after every command queued before it has settled. The outer error
    /// reports a writer that could not lend its store; the output is the command's own.
    ///
    /// The caller waits for the queue ahead of it and for its own commits. On a runtime worker
    /// thread that wait moves off the worker first, so no other task queues behind it.
    pub fn exclusive<Output>(
        &self,
        command: impl FnOnce(&mut Backend::Store) -> Output,
    ) -> Result<Output> {
        off_worker(|| Ok(command(&mut *self.lease()?)))
    }

    fn push(&self, command: QueuedCommand<Backend::Store>) -> Result<()> {
        let shared = self.shared();
        let mut queue = shared.lock();
        crate::ensure!(
            !queue.closing && !queue.stopped,
            "the history writer is closed"
        );
        queue.commands.push_back(command);
        drop(queue);
        shared.work.notify_one();
        Ok(())
    }

    /// Get the failure that ended a scope's saved prefix, if any.
    pub fn failure(&self, scope: &WriteScope) -> Option<HistoryWriteError> {
        self.shared().lock().failure.get(scope).cloned()
    }

    /// Stop later writes to a scope whose commit could not be verified or rolled back.
    fn fence_scope(&self, scope: WriteScope, failure: std::sync::Arc<crate::StorageError>) {
        let shared = self.shared();
        fence_scopes(shared, vec![(scope, failure)]);
    }

    /// Watch the count of failed scopes. A watcher then asks `failure` about its own scope.
    pub fn failed(&self) -> tokio::sync::watch::Receiver<u64> {
        self.shared().failed.subscribe()
    }

    /// Watch durable changes made through queued transactions on this writer.
    ///
    /// Subscribe before the first read. The revision wakes readers to probe
    /// durable state and can coalesce several successful writes.
    pub fn commits(&self) -> tokio::sync::watch::Receiver<u64> {
        self.shared().committed.subscribe()
    }

    /// Wake commit subscribers after a direct transaction returned success.
    pub fn publish_commit(&self) {
        self.shared()
            .committed
            .send_modify(|revision| *revision = revision.wrapping_add(1));
    }
}

/// Run blocking work without holding a runtime worker that other tasks queue behind.
///
/// A multi-thread runtime hands the worker's queued tasks to another thread for the duration.
/// A current-thread runtime has no second worker, and a thread outside any runtime has no
/// queue, so both run the work in place.
pub fn off_worker<Output>(work: impl FnOnce() -> Output) -> Output {
    let multi_thread = tokio::runtime::Handle::try_current().is_ok_and(|runtime| {
        runtime.runtime_flavor() == tokio::runtime::RuntimeFlavor::MultiThread
    });
    if multi_thread {
        tokio::task::block_in_place(work)
    } else {
        work()
    }
}

/// Release every waiter when the writer thread ends, including by panic.
struct StoppedOnExit<Store>(Arc<WriterShared<Store>>);

impl<Store> Drop for StoppedOnExit<Store> {
    fn drop(&mut self) {
        let mut queue = self.0.lock();
        queue.stopped = true;
        queue.commands.clear();
    }
}

/// Drain the queue in batches until the last handle closes the writer.
fn run<Backend: HistoryBackend>(
    mut store: Box<Backend::Store>,
    shared: &WriterShared<Backend::Store>,
) {
    loop {
        let mut queue = shared.lock();
        while queue.commands.is_empty() && !queue.closing {
            queue = shared
                .work
                .wait(queue)
                .unwrap_or_else(std::sync::PoisonError::into_inner);
        }
        if queue.commands.is_empty() {
            return;
        }
        if matches!(queue.commands.front(), Some(QueuedCommand::Lend(_))) {
            let Some(QueuedCommand::Lend(offer)) = queue.commands.pop_front() else {
                unreachable!("the front command was matched as a lease");
            };
            drop(queue);
            store = offer.lend(store);
            continue;
        }
        let end = queue
            .commands
            .iter()
            .position(|command| matches!(command, QueuedCommand::Lend(_)))
            .unwrap_or(queue.commands.len());
        let batch: Vec<_> = queue.commands.drain(..end).collect();
        let fenced: std::collections::HashSet<WriteScope> = queue.failure.keys().cloned().collect();
        drop(queue);
        run_batch(Backend::connection(&store), shared, batch, fenced);
    }
}

/// Commit one batch and update its queues before acknowledging callers.
fn run_batch<Store>(
    connection: &Connection,
    shared: &WriterShared<Store>,
    batch: Vec<QueuedCommand<Store>>,
    fenced: std::collections::HashSet<WriteScope>,
) {
    if let Err(error) = connection.execute_batch("BEGIN IMMEDIATE") {
        let failure = std::sync::Arc::new(crate::StorageError::Context {
            message: "begin history batch".into(),
            source: Box::new(crate::StorageError::from(error)),
        });
        for command in batch {
            let QueuedCommand::Awaited { settle, .. } = command else {
                unreachable!("a batch holds no lease");
            };
            settle(Err(crate::StorageError::from(failure.clone())));
        }
        return;
    }

    // Prepare each command in its savepoint and collect the acknowledgements.
    let transaction = HistoryTransaction {
        connection,
        pending_changes: RefCell::new(Vec::new()),
        pending_inputs: &shared.pending_inputs,
    };
    let mut awaiting = Vec::new();
    let mut unconfirmed_rollback: Option<(
        Option<WriteScope>,
        std::sync::Arc<crate::StorageError>,
        CommandSettlement,
    )> = None;
    let mut unexecuted = Vec::new();
    let mut changed = false;
    for command in batch {
        let QueuedCommand::Awaited { scope, run, settle } = command else {
            unreachable!("a batch holds no lease");
        };
        if unconfirmed_rollback.is_some() {
            unexecuted.push(settle);
            continue;
        }
        if let Some(scope) = &scope
            && fenced.contains(scope)
        {
            settle(Err(crate::storage_error!(
                "{scope} has an unresolved history write"
            )));
            continue;
        }
        let before = connection.total_changes();
        match run_transaction_command(&transaction, run) {
            Ok(()) => {
                changed |= connection.total_changes() != before;
                awaiting.push((scope, settle));
            }
            Err(error @ crate::StorageError::RollbackFailure { .. }) => {
                unconfirmed_rollback = Some((scope, std::sync::Arc::new(error), settle));
            }
            Err(error) => settle(Err(error)),
        }
    }

    // Resolve the durability of the batch before publishing or fencing its scopes.
    let commit = if unconfirmed_rollback.is_some() {
        Err(crate::storage_error!("history batch lost its transaction"))
    } else {
        connection
            .execute_batch("COMMIT")
            .context("commit history batch")
    };
    if let Err(error) = commit {
        let rollback_error = connection
            .execute_batch("ROLLBACK")
            .err()
            .filter(|_| !(unconfirmed_rollback.is_some() && connection.is_autocommit()));
        let rollback_failed = rollback_error.is_some();
        let unconfirmed = unconfirmed_rollback;
        let (primary, command_scope, command_settle) = match unconfirmed {
            Some((scope, command_error, settle)) => (
                Box::new(crate::StorageError::from(command_error)),
                scope,
                Some(settle),
            ),
            None => (Box::new(error), None, None),
        };
        let mut secondary = Vec::new();
        if let Some(rollback) = rollback_error {
            secondary.push(crate::StorageError::Sqlite(rollback));
        }
        let failure = std::sync::Arc::new(crate::StorageError::BatchFailure {
            source: primary,
            secondary: crate::error::BatchSecondary(secondary),
        });
        if rollback_failed {
            let mut scopes = awaiting
                .iter()
                .filter_map(|(scope, _)| scope.clone().map(|scope| (scope, failure.clone())))
                .collect::<Vec<_>>();
            if let Some(scope) = command_scope {
                scopes.push((scope, failure.clone()));
            }
            fence_scopes(shared, scopes);
        }
        if let Some(settle) = command_settle {
            settle(Err(crate::StorageError::from(failure.clone())));
        }
        for (_, settle) in awaiting {
            settle(Err(crate::StorageError::from(failure.clone())));
        }
        for settle in unexecuted {
            settle(Err(crate::StorageError::from(failure.clone())));
        }
        return;
    }

    publish_pending_changes(transaction.pending_changes.into_inner());
    if changed {
        shared
            .committed
            .send_modify(|revision| *revision = revision.wrapping_add(1));
    }
    for (_, settle) in awaiting {
        settle(Ok(()));
    }
}

fn publish_pending_changes(changes: Vec<PendingChange>) {
    for change in changes {
        match change {
            PendingChange::Enqueued(pending, message) => pending.publish(message),
            PendingChange::View(pending, view) => pending.publish_view(view),
            PendingChange::Removed(pending, id) => pending.remove_with_view(&id),
            PendingChange::RemovedView(pending, id) => pending.remove_view(&id),
        }
    }
}

fn run_transaction_command(
    transaction: &HistoryTransaction<'_>,
    command: TransactionCommand,
) -> Result<()> {
    let start = transaction.pending_changes.borrow().len();
    let result = in_savepoint(transaction.connection, || command(transaction));
    if result.is_err() {
        transaction.pending_changes.borrow_mut().truncate(start);
    }
    result
}

/// Run one command inside a savepoint so its failure leaves the rest of the batch intact.
fn in_savepoint(connection: &Connection, command: impl FnOnce() -> Result<()>) -> Result<()> {
    connection.execute_batch("SAVEPOINT history_command")?;
    match command().and_then(|()| {
        connection
            .execute_batch("RELEASE history_command")
            .context("release history command")
    }) {
        Ok(()) => Ok(()),
        Err(error) => {
            if let Err(rollback) =
                connection.execute_batch("ROLLBACK TO history_command; RELEASE history_command")
            {
                return Err(crate::StorageError::RollbackFailure {
                    rollback,
                    source: Box::new(error),
                });
            }
            Err(error)
        }
    }
}

/// Block later writes for scopes whose last result cannot be established.
fn fence_scopes<Store>(
    shared: &WriterShared<Store>,
    failures: Vec<(WriteScope, std::sync::Arc<crate::StorageError>)>,
) {
    if failures.is_empty() {
        return;
    }
    let mut queue = shared.lock();
    for (scope, source) in failures {
        queue
            .failure
            .entry(scope.clone())
            .or_insert(HistoryWriteError {
                scope,
                source: crate::error::SharedStorageError(source),
            });
    }
    drop(queue);
    shared.failed.send_modify(|count| *count += 1);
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
        let observer = FixtureBackend::read_only(root.path())?;
        let writer = HistoryWriter::for_root(root.path())?;
        Ok((root, writer, observer))
    }

    fn scope(session: &str) -> WriteScope {
        WriteScope::Session(session.into())
    }

    fn queue_commit(
        writer: &HistoryWriter,
        session: &str,
        queue_length: usize,
        command: impl FnOnce(&HistoryTransaction<'_>) -> Result<()> + Send + 'static,
    ) -> std::thread::JoinHandle<Result<()>> {
        let background_writer = writer.clone();
        let scope = scope(session);
        let pending = std::thread::spawn(move || background_writer.commit_scoped(scope, command));
        while writer.shared().lock().commands.len() < queue_length {
            std::thread::yield_now();
        }
        pending
    }

    fn insert_notice(connection: &Connection, session: &str, message: &str) -> Result<()> {
        connection.execute(
            "INSERT INTO notice (session_id, display_at_ms, kind, heading) VALUES (?1, 0, 0, ?2)",
            [session, message],
        )?;
        Ok(())
    }

    fn notices(observer: &Connection) -> Result<Vec<String>> {
        let mut statement = observer.prepare("SELECT heading FROM notice ORDER BY id")?;
        let rows = statement.query_map([], |row| row.get(0))?;
        Ok(rows.collect::<rusqlite::Result<_>>()?)
    }

    /// Insert a notice whose missing owner SQLite verifies at the batch commit.
    fn defer_missing_owner(transaction: &HistoryTransaction<'_>) -> Result<()> {
        transaction.pragma_update(None, "defer_foreign_keys", "ON")?;
        insert_notice(transaction, "missing", "orphan")
    }

    #[test]
    fn pending_input_requires_an_open_session_and_appears_after_commit() -> Result<()> {
        fn prepare() -> Result<PendingMessage> {
            PendingMessage::prepare(
                "format".into(),
                "session".into(),
                &forge_exchange::input::ProviderInput::from_user_text("Format the report"),
            )
        }

        let (_root, writer, _observer) = fixture()?;
        assert!(
            writer
                .commit(|transaction| transaction.enqueue_pending(prepare()?))
                .is_err()
        );
        let first = Arc::default();
        writer.attach_pending("session", &first)?;
        assert!(
            writer
                .commit(|transaction| {
                    transaction.enqueue_pending(prepare()?)?;
                    defer_missing_owner(transaction)
                })
                .is_err()
        );
        assert!(first.is_empty());
        writer.commit(|transaction| transaction.enqueue_pending(prepare()?))?;
        assert!(first.contains("format"));
        let replacement = Arc::default();
        writer.attach_pending("session", &replacement)?;
        assert!(
            writer.lease()?.claim_pending(&first, prepare()?).is_err()
        );
        assert!(replacement.is_empty());
        Ok(())
    }

    #[test]
    fn commit_watch_only_wakes_after_the_batch_persists()
    -> std::result::Result<(), Box<dyn std::error::Error>> {
        let (_root, writer, observer) = fixture()?;
        let mut commits = writer.commits();

        let error = writer.commit(defer_missing_owner).unwrap_err();
        assert!(error.to_string().contains("commit history batch"));
        assert!(!commits.has_changed()?);

        writer.commit(|transaction| {
            assert!(notices(transaction)?.is_empty());
            Ok(())
        })?;
        assert!(!commits.has_changed()?);

        writer.commit(|transaction| insert_notice(transaction, "session", "committed"))?;
        assert!(commits.has_changed()?);
        assert_eq!(*commits.borrow_and_update(), 1);
        assert_eq!(notices(&observer)?, ["committed"]);
        Ok(())
    }

    /// Hold the writer inside an exclusive command so later commands queue deterministically.
    fn park(writer: &HistoryWriter) -> (mpsc::Sender<()>, std::thread::JoinHandle<Result<()>>) {
        let (release, released) = mpsc::channel::<()>();
        let (started, is_waiting) = mpsc::channel::<()>();
        let parking = writer.clone();
        let holder = std::thread::spawn(move || {
            parking.exclusive(move |_| {
                let _ = started.send(());
                let _ = released.recv();
            })
        });
        is_waiting.recv().unwrap();
        (release, holder)
    }

    /// Commands queued while the writer is busy share one commit.
    #[test]
    fn queued_commands_commit_as_one_batch() -> Result<()> {
        let (_root, writer, observer) = fixture()?;
        let version = |observer: &Connection| -> i64 {
            observer
                .pragma_query_value(None, "data_version", |row| row.get(0))
                .unwrap()
        };
        let (release, holder) = park(&writer);
        let first = queue_commit(&writer, "session", 1, |transaction| {
            insert_notice(transaction, "session", "one")
        });
        let second = queue_commit(&writer, "session", 2, |transaction| {
            insert_notice(transaction, "session", "two")
        });
        let last = queue_commit(&writer, "other", 3, |transaction| {
            insert_notice(transaction, "other", "three")
        });
        let before = version(&observer);
        release.send(()).unwrap();
        holder.join().unwrap()?;
        for command in [first, second, last] {
            command.join().unwrap()?;
        }
        assert_eq!(notices(&observer)?, ["one", "two", "three"]);
        assert_eq!(
            version(&observer),
            before + 1,
            "the batch used several commits"
        );
        Ok(())
    }

    /// A failed awaited command reports its own error and leaves its neighbours committed.
    #[test]
    fn failed_command_rolls_back_alone() -> Result<()> {
        let (_root, writer, observer) = fixture()?;
        let (release, holder) = park(&writer);
        let kept = queue_commit(&writer, "session", 1, |transaction| {
            insert_notice(transaction, "session", "kept")
        });
        let refused = queue_commit(&writer, "session", 2, |transaction| {
            insert_notice(transaction, "session", "discarded")?;
            crate::bail!("refused");
        });
        let retried = queue_commit(&writer, "session", 3, |transaction| {
            insert_notice(transaction, "session", "retried")
        });
        release.send(()).unwrap();
        holder.join().unwrap()?;
        assert!(refused.join().unwrap().is_err());
        kept.join().unwrap()?;
        retried.join().unwrap()?;
        assert_eq!(notices(&observer)?, ["kept", "retried"]);
        assert!(writer.failure(&scope("session")).is_none());
        Ok(())
    }

    /// Block settled writes to a fenced scope while other scopes can still commit.
    #[test]
    fn unresolved_history_write_fences_only_its_scope() -> Result<()> {
        let (_root, writer, observer) = fixture()?;
        let failures = writer.failed();
        writer.fence_scope(
            scope("session"),
            std::sync::Arc::new(crate::StorageError::InvalidState(
                "commit result unavailable".into(),
            )),
        );
        let refused = writer.commit_scoped(scope("session"), |transaction| {
            insert_notice(transaction, "session", "refused")
        });
        assert!(refused.is_err());
        writer.commit_scoped(scope("other"), |transaction| {
            insert_notice(transaction, "other", "unrelated")
        })?;
        assert_eq!(notices(&observer)?, ["unrelated"]);
        assert!(
            writer
                .failure(&scope("session"))
                .is_some_and(|failure| failure.to_string().contains("commit result unavailable"))
        );
        assert!(writer.failure(&scope("other")).is_none());
        assert!(failures.has_changed().unwrap());
        Ok(())
    }

    /// A rejected batch whose rollback succeeds leaves every command retryable.
    #[test]
    fn rolled_back_batch_does_not_fence_its_scopes() -> Result<()> {
        let (_root, writer, observer) = fixture()?;
        let (release, holder) = park(&writer);
        let first = queue_commit(&writer, "session", 1, |transaction| {
            insert_notice(transaction, "session", "lost")
        });
        let orphan = queue_commit(&writer, "other", 2, defer_missing_owner);
        release.send(()).unwrap();
        holder.join().unwrap()?;

        for command in [first, orphan] {
            let error = command.join().unwrap().unwrap_err();
            assert!(error.to_string().contains("commit history batch"));
            assert!(error.to_string().contains("FOREIGN KEY constraint failed"));
        }
        assert!(notices(&observer)?.is_empty());
        assert!(writer.failure(&scope("session")).is_none());
        assert!(writer.failure(&scope("other")).is_none());
        writer.commit_scoped(scope("session"), |transaction| {
            insert_notice(transaction, "session", "retried")
        })?;
        assert_eq!(notices(&observer)?, ["retried"]);
        Ok(())
    }

    #[test]
    fn failed_batch_rollback_reports_both_sqlite_failures() -> Result<()> {
        use rusqlite::hooks::{AuthAction, AuthContext, Authorization, TransactionOperation};

        let (_root, writer, _observer) = fixture()?;
        let scope = scope("session");
        let (release, holder) = park(&writer);
        let failed = queue_commit(&writer, "session", 1, |transaction| {
            transaction.authorizer(Some(|context: AuthContext<'_>| match context.action {
                AuthAction::Savepoint {
                    operation: TransactionOperation::Rollback,
                    ..
                }
                | AuthAction::Transaction {
                    operation: TransactionOperation::Rollback,
                } => Authorization::Deny,
                _ => Authorization::Allow,
            }))?;
            insert_notice(transaction, "missing", "orphan")
        });
        let skipped = queue_commit(&writer, "other", 2, |transaction| {
            insert_notice(transaction, "other", "not executed")
        });
        release.send(()).unwrap();
        holder.join().unwrap()?;
        let error = failed.join().unwrap().unwrap_err();
        let skipped_error = skipped.join().unwrap().unwrap_err();

        let crate::StorageError::Shared(batch) = &error else {
            panic!("batch waiter did not receive the shared typed failure");
        };
        let crate::StorageError::BatchFailure { source, secondary } = batch.0.as_ref() else {
            panic!("batch failure did not retain its aggregate");
        };
        assert!(matches!(
            source.as_ref(),
            crate::StorageError::Shared(source)
                if matches!(source.0.as_ref(), crate::StorageError::RollbackFailure { .. })
        ));
        assert!(
            secondary
                .0
                .iter()
                .any(|failure| matches!(failure, crate::StorageError::Sqlite(_)))
        );
        assert!(std::sync::Arc::ptr_eq(
            &batch.0,
            match &skipped_error {
                crate::StorageError::Shared(shared) => &shared.0,
                _ => panic!("queued waiter did not receive the same shared failure"),
            }
        ));

        let failure = writer
            .failure(&scope)
            .expect("unconfirmed rollback fences writes");
        assert!(std::sync::Arc::ptr_eq(&batch.0, &failure.source.0));
        for diagnostic in [error.chain_display(), failure.source.0.chain_display()] {
            assert!(diagnostic.contains("FOREIGN KEY constraint failed"));
            assert!(diagnostic.contains("not authorized"));
        }
        Ok(())
    }
}
