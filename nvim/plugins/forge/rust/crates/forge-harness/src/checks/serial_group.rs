//! Host-wide order for checks sharing a workspace resource. Session owners keep the runs.
mod target;

use super::PreparedCheckRun;
use std::{
    collections::{BTreeSet, HashMap, VecDeque},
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
    groups: Vec<Group>,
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
        let names = run
            .commands
            .iter()
            .filter(|command| command.selected)
            .map(|command| command.context.definition_id.as_str())
            .collect::<BTreeSet<_>>();
        let mut groups = BTreeSet::new();
        let mut workers = None;
        for definition in definitions
            .iter()
            .filter(|definition| names.contains(definition.name()))
        {
            let Some(name) = definition.serial_group() else {
                continue;
            };
            let root = if name == "cargo" {
                let directory = workspace.join(definition.directory());
                let target = target::directory(&directory);
                if names.len() == 1 && definition.shares_test_workers() {
                    workers = Some(TestWorkers::shared(
                        target.clone(),
                        target::threads(&directory),
                    ));
                }
                target
            } else {
                workspace.to_owned()
            };
            groups.insert((root, name.to_owned()));
        }
        if groups.is_empty() {
            return None;
        }
        Some(Self::enqueue(groups, wake, workers))
    }

    fn enqueue(
        groups: BTreeSet<Group>,
        wake: Arc<Notify>,
        workers: Option<Arc<TestWorkers>>,
    ) -> Self {
        let ticket = Self {
            groups: groups.into_iter().collect(),
            waiter: Arc::new(Waiter { wake }),
            workers,
        };
        // Register a batch atomically so two batches cannot take opposite places in two groups.
        let mut queues = GROUPS.lock().expect("serial group registry poisoned");
        for group in &ticket.groups {
            queues
                .entry(group.clone())
                .or_default()
                .push_back(ticket.waiter.clone());
        }
        ticket
    }

    pub(super) fn ready(&self) -> bool {
        let queues = GROUPS.lock().expect("serial group registry poisoned");
        self.groups.iter().all(|group| {
            queues[group]
                .front()
                .is_some_and(|head| Arc::ptr_eq(head, &self.waiter))
        })
    }

    /// Get the pool only for a standalone nextest invocation with the default group.
    pub(super) fn workers(&self) -> Option<&TestWorkers> {
        self.workers.as_deref()
    }

    /// Release the build queue once the adapter owns all the files it needs.
    pub(super) fn release(&self) {
        let mut queues = GROUPS.lock().expect("serial group registry poisoned");
        for group in &self.groups {
            let Some(queue) = queues.get_mut(group) else {
                continue;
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
                queues.remove(group);
            } else if first {
                queue[0].wake.notify_one();
            }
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

    fn enqueue<'a>(
        root: &Path,
        names: impl IntoIterator<Item = &'a str>,
        wake: Arc<Notify>,
    ) -> Ticket {
        let groups = names
            .into_iter()
            .map(|name| (root.to_owned(), name.to_owned()))
            .collect();
        Ticket::enqueue(groups, wake, None)
    }

    #[tokio::test]
    async fn isolated_tests_release_cargo_and_share_workers_until_collection() {
        let root = Path::new("shared-target");
        let first = enqueue(root, ["cargo"], Arc::default());
        let second = enqueue(root, ["cargo"], Arc::default());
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
        let first = enqueue(root, ["cargo"], Arc::default());
        let cancelled = enqueue(root, ["cargo"], Arc::default());
        let wake = Arc::new(Notify::new());
        let last = enqueue(root, ["cargo", "node"], wake.clone());
        let next = enqueue(root, ["node"], Arc::default());
        assert!(!next.ready());
        assert!(first.ready());
        assert!(!cancelled.ready());
        assert!(enqueue(root, ["other"], Arc::default()).ready());
        assert!(enqueue(Path::new("other-workspace"), ["cargo"], Arc::default()).ready());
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
