use std::collections::BTreeMap;
use std::sync::{Arc, Mutex};

use crate::error::{Context, Result, ensure};

use crate::mutation::{MutationScope, OperationId};

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum OperationState {
    Queued,
    Running {
        cancellation_requested: bool,
    },
    /// The writer disappeared without reporting whether its process ended.
    Abandoned,
    /// The write ended but its result needs a read-only reconciliation.
    Quarantined,
}

struct Operation {
    scopes: Vec<MutationScope>,
    state: OperationState,
    waiting: bool,
}

impl Operation {
    fn intersects(&self, scopes: &[MutationScope]) -> bool {
        self.scopes.iter().any(|scope| scopes.contains(scope))
    }
}

#[derive(Default)]
struct QueueState {
    operations: BTreeMap<OperationId, Operation>,
    next_id: u64,
    closed: bool,
}

impl QueueState {
    /// Remove queued work immediately. A running writer keeps its entry until its process ends.
    fn cancel(&mut self, id: OperationId) {
        match self.operations.get_mut(&id).map(|entry| &mut entry.state) {
            Some(OperationState::Queued) => {
                self.operations.remove(&id);
            }
            Some(OperationState::Running {
                cancellation_requested,
            }) => *cancellation_requested = true,
            Some(OperationState::Abandoned | OperationState::Quarantined) | None => {}
        }
    }
}

/// Bounds admitted operations while preserving order on intersecting scopes.
///
/// An entry leaves the queue when its write finishes or is cancelled before starting. A
/// quarantined entry stays until `reconciled` removes it.
pub struct WriteQueue {
    state: Arc<Mutex<QueueState>>,
    capacity: usize,
    changed: tokio::sync::watch::Sender<()>,
}

/// Retains the writer's reservation until the child process ends. Drop quarantines its scopes.
pub struct AdmissionGuard {
    state: Arc<Mutex<QueueState>>,
    id: OperationId,
    finished: bool,
    changed: tokio::sync::watch::Sender<()>,
}

struct QueuedWait {
    state: Arc<Mutex<QueueState>>,
    changed: tokio::sync::watch::Sender<()>,
    id: OperationId,
    active: bool,
}

impl WriteQueue {
    pub fn new(capacity: usize) -> Result<Self> {
        ensure!(capacity > 0, "mutation admission capacity must be positive");
        Ok(Self {
            state: Arc::default(),
            capacity,
            changed: tokio::sync::watch::channel(()).0,
        })
    }

    /// Reserve a queue position before source capture.
    pub fn admit(&self, scopes: Vec<MutationScope>) -> Result<OperationId> {
        ensure!(!scopes.is_empty(), "mutation requires at least one scope");
        for (index, scope) in scopes.iter().enumerate() {
            ensure!(!scopes[..index].contains(scope), "duplicate mutation scope");
        }
        let mut state = self.state.lock().expect("Git write queue lock");
        ensure!(!state.closed, "mutation admission is closed");
        ensure!(
            !state
                .operations
                .values()
                .any(|previous| previous.state == OperationState::Quarantined
                    && previous.intersects(&scopes)),
            "repository writes require read-only reconciliation"
        );
        ensure!(
            state.operations.len() < self.capacity,
            "mutation admission is full"
        );
        let id = OperationId::from_value(state.next_id)?;
        state.next_id = state
            .next_id
            .checked_add(1)
            .context("mutation identity exhausted")?;
        state.operations.insert(
            id,
            Operation {
                scopes,
                state: OperationState::Queued,
                waiting: false,
            },
        );
        Ok(id)
    }

    /// Waits for earlier writers before capturing disk preconditions without starting this write.
    pub(crate) async fn wait_ready(&self, id: OperationId) -> Result<()> {
        let mut changed = self.changed.subscribe();
        loop {
            let blocked = {
                let state = self.state.lock().expect("Git write queue lock");
                let operation = state
                    .operations
                    .get(&id)
                    .context("mutation is no longer queued")?;
                ensure!(
                    operation.state == OperationState::Queued,
                    "mutation is no longer queued"
                );
                let mut blocked = false;
                for (_, previous) in state.operations.range(..id) {
                    if previous.intersects(&operation.scopes) {
                        ensure!(
                            previous.state != OperationState::Quarantined,
                            "repository writes require read-only reconciliation"
                        );
                        blocked = true;
                    }
                }
                blocked
            };
            if !blocked {
                return Ok(());
            }
            changed
                .changed()
                .await
                .context("Git write queue closed before source capture")?;
        }
    }

    /// Returns no guard while an earlier intersecting operation owns queue order or execution.
    /// The writer must validate source preconditions after obtaining this guard and before Git starts.
    pub fn start(&self, id: OperationId) -> Result<Option<AdmissionGuard>> {
        self.try_start(id, false)
    }

    /// Register a queue waiter before the returned future is first polled.
    /// Dropping the future cancels queued work.
    pub fn wait_start(
        &self,
        id: OperationId,
    ) -> Result<impl std::future::Future<Output = Result<AdmissionGuard>> + Send + '_> {
        let mut state = self.state.lock().expect("Git write queue lock");
        let operation = state
            .operations
            .get_mut(&id)
            .context("mutation is not queued")?;
        ensure!(
            operation.state == OperationState::Queued && !operation.waiting,
            "mutation already has a waiter or is not queued"
        );
        operation.waiting = true;
        drop(state);
        let mut changed = self.changed.subscribe();
        let mut waiter = QueuedWait {
            state: Arc::clone(&self.state),
            changed: self.changed.clone(),
            id,
            active: true,
        };
        Ok(async move {
            loop {
                if let Some(guard) = self.try_start(id, true)? {
                    waiter.active = false;
                    // Keep the whole waiter so cancellation drops its registration.
                    drop(waiter);
                    return Ok(guard);
                }
                changed
                    .changed()
                    .await
                    .context("Git write queue notifications closed")?;
            }
        })
    }

    fn try_start(&self, id: OperationId, waiting: bool) -> Result<Option<AdmissionGuard>> {
        let mut state = self.state.lock().expect("Git write queue lock");
        let operation = state
            .operations
            .get(&id)
            .context("mutation is not queued")?;
        ensure!(
            operation.state == OperationState::Queued,
            "mutation is not queued"
        );
        ensure!(operation.waiting == waiting, "mutation has another waiter");
        let blocker = state
            .operations
            .range(..id)
            .find(|(_, previous)| previous.intersects(&operation.scopes));
        if let Some((blocker, _)) = blocker {
            tracing::info!(target: "forge::record", event_name = "git.write.blocked",
                operation_id = id.value(), "blocked by Git write {}", blocker.value());
            return Ok(None);
        }
        state.operations.get_mut(&id).expect("known mutation").state = OperationState::Running {
            cancellation_requested: false,
        };
        Ok(Some(AdmissionGuard {
            state: Arc::clone(&self.state),
            id,
            finished: false,
            changed: self.changed.clone(),
        }))
    }

    /// Get the state of a write that still holds a queue entry.
    pub fn state(&self, id: OperationId) -> Option<OperationState> {
        self.state
            .lock()
            .expect("Git write queue lock")
            .operations
            .get(&id)
            .map(|operation| operation.state)
    }

    /// Cancel a queued write immediately or ask a running write to stop.
    /// A write that already left the queue needs no cancellation.
    pub fn cancel(&self, id: OperationId) {
        self.state.lock().expect("Git write queue lock").cancel(id);
        self.changed.send_replace(());
    }

    pub fn quarantined(&self, scopes: &[MutationScope]) -> Vec<OperationId> {
        self.state
            .lock()
            .expect("Git write queue lock")
            .operations
            .iter()
            .filter(|(_, operation)| {
                operation.state == OperationState::Quarantined && operation.intersects(scopes)
            })
            .map(|(id, _)| *id)
            .collect()
    }

    /// Release quarantined writes after a read-only repository scan.
    pub(crate) fn reconciled(&self, operation: &[OperationId]) {
        let mut state = self.state.lock().expect("Git write queue lock");
        for id in operation {
            state.operations.remove(id);
        }
        self.changed.send_replace(());
    }

    /// Closes admission and requests cancellation without releasing running or abandoned scopes.
    pub fn close(&self) -> Vec<OperationId> {
        self.close_except(&[])
    }

    /// Reject new writes and cancel all but the reservations owned by the draining Status journals.
    /// Get the writes whose processes may still be running.
    pub fn close_except(&self, retained: &[OperationId]) -> Vec<OperationId> {
        let mut state = self.state.lock().expect("Git write queue lock");
        state.closed = true;
        let admitted: Vec<_> = state.operations.keys().copied().collect();
        for id in admitted {
            if !retained.contains(&id) {
                state.cancel(id);
            }
        }
        self.changed.send_replace(());
        state
            .operations
            .iter()
            .filter(|(_, operation)| operation.state != OperationState::Quarantined)
            .map(|(id, _)| *id)
            .collect()
    }
}

impl AdmissionGuard {
    /// Keep the scopes blocked after the process ended without a verified repository state.
    pub fn finish_quarantined(mut self) {
        self.leave(OperationState::Quarantined);
        self.finished = true;
    }

    pub fn cancellation_requested(&self) -> bool {
        matches!(
            self.state.lock().expect("Git write queue lock").operations[&self.id].state,
            OperationState::Running {
                cancellation_requested: true
            }
        )
    }

    /// Release the queue entry after the process ended.
    pub fn finish(mut self) {
        self.state
            .lock()
            .expect("Git write queue lock")
            .operations
            .remove(&self.id);
        self.finished = true;
        self.changed.send_replace(());
    }

    /// Block later intersecting writes with a state that outlives this guard.
    fn leave(&self, next: OperationState) {
        if let Some(operation) = self
            .state
            .lock()
            .expect("Git write queue lock")
            .operations
            .get_mut(&self.id)
        {
            operation.state = next;
        }
        self.changed.send_replace(());
    }
}

impl Drop for AdmissionGuard {
    fn drop(&mut self) {
        if !self.finished {
            self.leave(OperationState::Abandoned);
        }
    }
}

impl Drop for QueuedWait {
    fn drop(&mut self) {
        if self.active {
            // Only a queued write has an active waiter, so cancellation removes its entry.
            self.state
                .lock()
                .expect("Git write queue lock")
                .cancel(self.id);
            self.changed.send_replace(());
        }
    }
}
