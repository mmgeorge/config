//! Host-wide order for checks sharing a workspace resource. Session owners keep the runs.
use super::PreparedCheckRun;
use std::{
    collections::{BTreeSet, HashMap, VecDeque},
    path::{Path, PathBuf},
    sync::{Arc, LazyLock, Mutex},
};
use tokio::sync::Notify;

type Group = (PathBuf, String);
type Queue = VecDeque<Arc<Waiter>>;
static GROUPS: LazyLock<Mutex<HashMap<Group, Queue>>> = LazyLock::new(Default::default);

/// Keep a place from admission through collection, even if the caller drops its receiver.
pub(super) struct Ticket {
    groups: Vec<Group>,
    waiter: Arc<Waiter>,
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
        let names = run.commands.iter()
            .filter(|command| command.selected)
            .map(|command| command.context.definition_id.as_str())
            .collect::<BTreeSet<_>>();
        let groups = definitions.iter()
            .filter(|definition| names.contains(definition.name()))
            .filter_map(|definition| definition.serial_group())
            .collect::<BTreeSet<_>>();
        if groups.is_empty() {
            return None;
        }
        Some(Self::enqueue(workspace, groups, wake))
    }

    fn enqueue<'a>(
        workspace: &Path,
        groups: impl IntoIterator<Item = &'a str>,
        wake: Arc<Notify>,
    ) -> Self {
        let ticket = Self {
            groups: groups.into_iter().map(|name| (workspace.to_owned(), name.to_owned())).collect(),
            waiter: Arc::new(Waiter { wake }),
        };
        // Register a batch atomically so two batches cannot take opposite places in two groups.
        let mut queues = GROUPS.lock().expect("serial group registry poisoned");
        for group in &ticket.groups {
            queues.entry(group.clone()).or_default().push_back(ticket.waiter.clone());
        }
        ticket
    }

    pub(super) fn ready(&self) -> bool {
        let queues = GROUPS.lock().expect("serial group registry poisoned");
        self.groups.iter().all(|group| {
            queues[group].front().is_some_and(|head| Arc::ptr_eq(head, &self.waiter))
        })
    }
}

impl Drop for Ticket {
    fn drop(&mut self) {
        let mut queues = GROUPS.lock().expect("serial group registry poisoned");
        for group in &self.groups {
            let queue = queues.get_mut(group).expect("registered serial group");
            let first = queue.front().is_some_and(|head| Arc::ptr_eq(head, &self.waiter));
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

#[cfg(test)]
mod tests {
    use super::*;
    use futures_util::FutureExt;

    #[test]
    fn a_batch_waits_for_every_group_and_releases_each_on_failure() {
        let root = Path::new("batch-workspace");
        let first = Ticket::enqueue(root, ["cargo"], Arc::default());
        let batch = Ticket::enqueue(root, ["cargo", "node"], Arc::default());
        let next = Ticket::enqueue(root, ["node"], Arc::default());
        assert!(!batch.ready());
        assert!(!next.ready());
        drop(first);
        assert!(batch.ready());
        assert!(!next.ready());
        drop(batch);
        assert!(next.ready());
    }

    #[test]
    fn fifo_survives_waiter_cancellation_and_wakes_the_next_session() {
        let root = Path::new("first-workspace");
        let first = Ticket::enqueue(root, ["cargo"], Arc::default());
        let cancelled = Ticket::enqueue(root, ["cargo"], Arc::default());
        let wake = Arc::new(Notify::new());
        let last = Ticket::enqueue(root, ["cargo"], wake.clone());
        assert!(first.ready());
        assert!(!cancelled.ready());
        assert!(Ticket::enqueue(root, ["other"], Arc::default()).ready());
        assert!(Ticket::enqueue(Path::new("other-workspace"), ["cargo"], Arc::default()).ready());
        drop(cancelled);
        assert!(!last.ready());
        assert!(wake.notified().now_or_never().is_none());
        drop(first);
        assert!(wake.notified().now_or_never().is_some());
        assert!(last.ready());
    }
}
