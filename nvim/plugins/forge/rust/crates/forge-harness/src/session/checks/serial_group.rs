//! Host-wide order for checks sharing a workspace resource. Session owners keep the runs.
mod target;

use super::PreparedCheckRun;
use std::{
    collections::{HashMap, VecDeque},
    path::{Path, PathBuf},
    sync::{Arc, LazyLock, Mutex, Weak},
};
use tokio::sync::{Notify, Semaphore, SemaphorePermit};

type Group = (PathBuf, String);
type Queue = VecDeque<Arc<Waiter>>;
static GROUPS: LazyLock<Mutex<HashMap<Group, Queue>>> = LazyLock::new(Default::default);
static WORKERS: LazyLock<Mutex<HashMap<PathBuf, Weak<TestWorkers>>>> =
    LazyLock::new(Default::default);

/// Keep a place through collection or the handoff to isolated test artifacts.
pub(super) struct Ticket {
    group: Group,
    waiter: Arc<Waiter>,
    workers: Option<Arc<TestWorkers>>,
}

/// Share a nextest profile's concurrency across runs using the same target.
pub(super) struct TestWorkers {
    available: Semaphore,
    capacity: u32,
}

impl TestWorkers {
    /// Reuse the active budget until all its runs have been collected.
    fn shared(target: PathBuf, capacity: u32) -> Arc<Self> {
        let mut budgets = WORKERS.lock().expect("test worker registry poisoned");
        budgets.retain(|_, budget| budget.strong_count() != 0);
        if let Some(budget) = budgets.get(&target).and_then(Weak::upgrade) {
            return budget;
        }
        let workers = Arc::new(Self {
            available: Semaphore::new(capacity as usize),
            capacity,
        });
        budgets.insert(target, Arc::downgrade(&workers));
        workers
    }

    /// Leave room for a second run and reserve only workers the selection can use.
    pub(super) async fn acquire(&self, cases: usize) -> SemaphorePermit<'_> {
        let share = self.capacity.div_ceil(2);
        let count = share.min(u32::try_from(cases).unwrap_or(share)).max(1);
        let free = self.available.available_permits() as u32;
        let count = if free == 0 { count } else { count.min(free) };
        self.available
            .acquire_many(count)
            .await
            .expect("worker pool stays open")
    }
}

struct Waiter {
    wake: Arc<Notify>,
}

impl Ticket {
    pub(super) fn register(
        workspace: &Path,
        run: &PreparedCheckRun,
        wake: Arc<Notify>,
    ) -> Option<Self> {
        let definitions = run.context.snapshot.explicit.as_ref()?;
        let check = &run.commands.first()?.context.definition_id;
        let definition = definitions.iter().find(|definition| definition.name() == check)?;
        let name = definition.serial_group()?;
        let mut workers = None;
        let root = if name == "cargo" {
            let directory = workspace.join(definition.directory());
            let target = target::directory(&directory);
            if definition.shares_test_workers() {
                workers = Some(TestWorkers::shared(target.clone(), target::threads(&directory)));
            }
            target
        } else {
            workspace.to_owned()
        };
        Some(Self::enqueue((root, name.to_owned()), wake, workers))
    }

    fn enqueue(
        group: Group,
        wake: Arc<Notify>,
        workers: Option<Arc<TestWorkers>>,
    ) -> Self {
        let ticket = Self {
            group,
            waiter: Arc::new(Waiter { wake }),
            workers,
        };
        let mut queues = GROUPS.lock().expect("serial group registry poisoned");
        queues
            .entry(ticket.group.clone())
            .or_default()
            .push_back(ticket.waiter.clone());
        ticket
    }

    pub(super) fn ready(&self) -> bool {
        let queues = GROUPS.lock().expect("serial group registry poisoned");
        queues[&self.group]
            .front()
            .is_some_and(|head| Arc::ptr_eq(head, &self.waiter))
    }

    /// Get the pool only for a standalone nextest invocation with the default group.
    pub(super) fn workers(&self) -> Option<&TestWorkers> {
        self.workers.as_deref()
    }

    /// Release the build queue once the adapter owns all the files it needs.
    pub(super) fn release(&self) {
        let mut queues = GROUPS.lock().expect("serial group registry poisoned");
        let Some(queue) = queues.get_mut(&self.group) else {
            return;
        };
        let first = queue
            .front()
            .is_some_and(|head| Arc::ptr_eq(head, &self.waiter));
        if first {
            queue.pop_front();
        } else {
            queue.retain(|entry| !Arc::ptr_eq(entry, &self.waiter));
        }
        if queue.is_empty() {
            queues.remove(&self.group);
        } else if first {
            queue[0].wake.notify_one();
        }
    }
}

impl Drop for Ticket {
    fn drop(&mut self) {
        self.release();
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use futures_util::FutureExt;

    fn enqueue(root: &Path, name: &str, wake: Arc<Notify>) -> Ticket {
        Ticket::enqueue((root.to_owned(), name.to_owned()), wake, None)
    }

    #[tokio::test]
    async fn isolated_tests_release_cargo_and_share_workers_until_collection() {
        let root = Path::new("shared-target");
        let first = enqueue(root, "cargo", Arc::default());
        let second = enqueue(root, "cargo", Arc::default());
        let workers = TestWorkers::shared(root.into(), 8);
        let other = TestWorkers::shared(root.into(), 8);
        assert!(!second.ready());
        first.release();
        let running = workers.acquire(16).await;
        assert!(second.ready());
        let small = other.acquire(1).await;
        assert_eq!(workers.available.available_permits(), 3);
        let remainder = other.acquire(8).await;
        assert_eq!(remainder.num_permits(), 3);
        assert!(other.acquire(8).now_or_never().is_none());
        drop(first);
        assert!(second.ready());
        drop((running, small, remainder));
        assert_eq!(other.available.available_permits(), 8);
    }

    #[test]
    fn fifo_survives_waiter_cancellation_and_wakes_the_next_session() {
        let root = Path::new("first-workspace");
        let first = enqueue(root, "cargo", Arc::default());
        let cancelled = enqueue(root, "cargo", Arc::default());
        let wake = Arc::new(Notify::new());
        let last = enqueue(root, "cargo", wake.clone());
        let next = enqueue(root, "cargo", Arc::default());
        assert!(!next.ready());
        assert!(first.ready());
        assert!(!cancelled.ready());
        assert!(enqueue(root, "other", Arc::default()).ready());
        assert!(enqueue(Path::new("other-workspace"), "cargo", Arc::default()).ready());
        drop(cancelled);
        assert!(!last.ready());
        assert!(wake.notified().now_or_never().is_none());
        drop(first);
        assert!(wake.notified().now_or_never().is_some());
        assert!(last.ready());
        assert!(!next.ready());
        drop(last);
        assert!(next.ready());
    }
}
