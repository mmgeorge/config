use std::collections::{HashMap, VecDeque};
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex};

use crate::error::{GithubError, Result, ensure};
use tokio::sync::oneshot;

use crate::model::GithubRepositoryId;

pub(crate) const MAX_REMOTE_OPERATIONS: usize = 64;
const MAX_RESOURCE: usize = 64;

/// Remote issue or PR identity. Both use GitHub's shared repository number namespace.
#[derive(Clone, Debug, Eq, Hash, PartialEq)]
pub struct RemoteResource {
    repository: GithubRepositoryId,
    number: u64,
}

impl RemoteResource {
    pub fn repository(repository: GithubRepositoryId) -> Self {
        Self {
            repository,
            number: 0,
        }
    }
    /// Rejects numbers outside GitHub's positive GraphQL integer range.
    pub fn new(repository: GithubRepositoryId, number: u64) -> Result<Self> {
        ensure!(
            number > 0 && number <= i32::MAX as u64,
            "invalid GitHub resource number"
        );
        Ok(Self { repository, number })
    }
}

/// Evidence scope within one FIFO resource.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum RemoteScope {
    PullRequest,
    /// Read the current project state under the resource lease.
    ProjectRefresh,
    /// A membership or field affected by a project write.
    Project {
        /// Project node ID.
        project: Box<str>,
        /// Field node ID, absent for membership changes.
        field: Option<Box<str>>,
    },
    Comment(Box<str>),
}

/// Admission intent. Reconciliation reads remote truth and never resubmits a write.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum RemoteIntent {
    Mutation,
    Reconcile,
}

#[derive(Clone, Copy)]
enum UncertaintyUpdate {
    Keep,
    Record,
    Clear,
}

/// Owns process-local FIFO admission for at most 64 operations and 64 remote resources.
///
/// Clones share admission and uncertainty state. Uncertain resources retain a slot until a
/// successful reconciliation. This queue does not exclude other processes or external writers.
#[derive(Clone, Default)]
pub struct RemoteQueue {
    state: Arc<Mutex<QueueState>>,
}

#[derive(Default)]
struct QueueState {
    resource: HashMap<RemoteResource, ResourceState>,
    admitted: usize,
    next: u64,
    closed: bool,
}

#[derive(Default)]
struct ResourceState {
    active: Option<u64>,
    pending: VecDeque<PendingOperation>,
    uncertain: Option<RemoteScope>,
}

struct PendingOperation {
    id: u64,
    intent: RemoteIntent,
    sender: oneshot::Sender<Result<()>>,
}

/// Retains queued admission until FIFO ownership is granted or the waiter drops.
///
/// Mutation and release methods require the active owner returned by `ready`.
///
/// ```compile_fail
/// use forge_github::queue::QueuedRemoteOperation;
/// fn release_queued(operation: QueuedRemoteOperation) {
///     operation.finish_known();
/// }
/// ```
pub struct QueuedRemoteOperation {
    lease: RemoteLease,
    receiver: oneshot::Receiver<Result<()>>,
}

/// Owns an admitted remote resource until its lease is released.
/// Dropping after `begin_mutation` preserves uncertainty until reconciliation.
pub struct RemoteOperation {
    lease: RemoteLease,
}

struct RemoteLease {
    mutation_started: Arc<AtomicBool>,
    queue: RemoteQueue,
    resource: RemoteResource,
    scope: RemoteScope,
    id: u64,
    intent: RemoteIntent,
    uncertainty: UncertaintyUpdate,
}

impl RemoteQueue {
    /// Admits in call order or rejects closed, full, or unresolved mutation admission.
    ///
    /// No remote work begins here. The returned owner must await ready before accessing the
    /// resource. Reconciliation remains admissible for an uncertain resource at capacity.
    ///
    /// One resource serializes all of its scopes, and only an observation of the uncertain scope
    /// clears its uncertainty.
    pub fn enqueue_scoped(
        &self,
        resource: RemoteResource,
        scope: RemoteScope,
        intent: RemoteIntent,
    ) -> Result<QueuedRemoteOperation> {
        let mut state = self.state.lock().expect("GitHub remote queue poisoned");
        ensure!(!state.closed, "GitHub mutation admission is closed");
        ensure!(
            state.admitted < MAX_REMOTE_OPERATIONS,
            "GitHub mutation admission is full"
        );
        if let Some(entry) = state.resource.get(&resource) {
            ensure!(
                entry.uncertain.is_none() || intent == RemoteIntent::Reconcile,
                "OutcomeUnknown: reconcile the remote resource before another mutation"
            );
        } else {
            ensure!(
                state.resource.len() < MAX_RESOURCE,
                "GitHub remote resource admission is full"
            );
        }
        let id = state.next.checked_add(1).ok_or_else(|| {
            GithubError::Invalid("GitHub operation identity exhausted".to_owned())
        })?;
        state.next = id;
        state.admitted += 1;
        let entry = state.resource.entry(resource.clone()).or_default();
        let (sender, receiver) = oneshot::channel();
        if entry.active.is_none() {
            entry.active = Some(id);
            let _ = sender.send(Ok(()));
        } else {
            entry
                .pending
                .push_back(PendingOperation { id, intent, sender });
        }
        Ok(QueuedRemoteOperation {
            receiver,
            lease: RemoteLease {
                mutation_started: Arc::new(AtomicBool::new(false)),
                queue: self.clone(),
                resource,
                scope,
                id,
                intent,
                uncertainty: UncertaintyUpdate::Keep,
            },
        })
    }

    /// Rejects new operations and queued work without releasing an active resource owner.
    pub(crate) fn close(&self) {
        let mut state = self.state.lock().expect("GitHub remote queue poisoned");
        state.closed = true;
        let mut removed = 0;
        for entry in state.resource.values_mut() {
            for pending in entry.pending.drain(..) {
                removed += 1;
                let _ = pending.sender.send(Err(GithubError::Invalid(
                    "GitHub mutation admission is closed".to_owned(),
                )));
            }
        }
        state.admitted -= removed;
    }

    fn release(
        &self,
        resource: &RemoteResource,
        scope: &RemoteScope,
        id: u64,
        uncertainty: UncertaintyUpdate,
    ) {
        let mut state = self.state.lock().expect("GitHub remote queue poisoned");
        let Some(entry) = state.resource.get_mut(resource) else {
            return;
        };
        if entry.active != Some(id) {
            if let Some(position) = entry.pending.iter().position(|pending| pending.id == id) {
                entry.pending.remove(position);
                state.admitted -= 1;
            }
            return;
        }
        entry.active = None;
        match uncertainty {
            UncertaintyUpdate::Record => entry.uncertain = Some(scope.clone()),
            UncertaintyUpdate::Clear if entry.uncertain.as_ref() == Some(scope) => {
                entry.uncertain = None
            }
            UncertaintyUpdate::Clear | UncertaintyUpdate::Keep => {}
        }
        let mut removed = 1;
        while let Some(pending) = entry.pending.pop_front() {
            if entry.uncertain.is_some() && pending.intent == RemoteIntent::Mutation {
                removed += 1;
                let _ = pending.sender.send(Err(GithubError::Invalid(
                    "OutcomeUnknown: preceding mutation requires reconciliation".to_string(),
                )));
            } else if pending.sender.send(Ok(())).is_ok() {
                entry.active = Some(pending.id);
                break;
            } else {
                removed += 1;
            }
        }
        if entry.active.is_none() && entry.uncertain.is_none() {
            state.resource.remove(resource);
        }
        state.admitted -= removed;
    }
}

impl QueuedRemoteOperation {
    /// Share the flag that records whether GitHub may have received the mutation.
    pub(crate) fn mutation_started_flag(&self) -> Arc<AtomicBool> {
        Arc::clone(&self.lease.mutation_started)
    }

    /// Transfers the resource lease only after FIFO ownership has been granted.
    pub async fn ready(self) -> Result<RemoteOperation> {
        let Self { lease, receiver } = self;
        receiver.await.map_err(|_| {
            GithubError::Invalid("GitHub mutation queue ended without admission".to_owned())
        })??;
        Ok(RemoteOperation { lease })
    }
}

impl RemoteOperation {
    /// Bind a project refresh to the exact scope held uncertain at admission.
    pub(crate) fn project_uncertainty(&mut self) -> Option<(Box<str>, Option<Box<str>>)> {
        let state = self
            .lease
            .queue
            .state
            .lock()
            .expect("GitHub remote queue poisoned");
        let scope = state
            .resource
            .get(&self.lease.resource)?
            .uncertain
            .as_ref()?;
        let RemoteScope::Project { project, field } = scope else {
            return None;
        };
        self.lease.scope = scope.clone();
        Some((project.clone(), field.clone()))
    }

    /// Release a write reservation known to have sent no request.
    pub(crate) fn mutation_not_sent(mut self) {
        self.lease.mutation_started.store(false, Ordering::Release);
        self.lease.uncertainty = UncertaintyUpdate::Keep;
    }

    /// Record that a remote mutation may run before sending its request.
    pub fn begin_mutation(&mut self) -> Result<()> {
        ensure!(
            self.lease.intent == RemoteIntent::Mutation,
            "GitHub mutation has no active write admission"
        );
        self.lease.mutation_started.store(true, Ordering::Release);
        self.lease.uncertainty = UncertaintyUpdate::Record;
        Ok(())
    }

    /// Release the resource after confirming the write result or ruling out dispatch.
    pub fn finish_known(mut self) {
        self.lease.uncertainty = UncertaintyUpdate::Keep;
    }

    /// Release the resource while requiring reconciliation before another write.
    pub(crate) fn finish_uncertain(mut self) -> Result<()> {
        ensure!(
            self.lease.intent == RemoteIntent::Mutation,
            "read-only reconciliation cannot create mutation uncertainty"
        );
        self.lease.uncertainty = UncertaintyUpdate::Record;
        Ok(())
    }

    /// Clear an uncertain outcome after reading the same remote resource and scope.
    pub fn reconcile(mut self) -> Result<()> {
        ensure!(
            self.lease.intent == RemoteIntent::Reconcile,
            "GitHub mutation cannot clear an uncertain resource"
        );
        self.lease.uncertainty = UncertaintyUpdate::Clear;
        Ok(())
    }
}

impl Drop for RemoteLease {
    fn drop(&mut self) {
        self.queue
            .release(&self.resource, &self.scope, self.id, self.uncertainty);
    }
}
