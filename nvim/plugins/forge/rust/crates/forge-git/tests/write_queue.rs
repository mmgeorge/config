use forge_git::test_support as support;

use forge_git::mutation::MutationScope;
use forge_git::write_queue::{OperationState, WriteQueue};
use forge_git::{RepositoryIdentity, discover_identity};
use support::init_repository;

fn fixture() -> (tempfile::TempDir, RepositoryIdentity) {
    let root = tempfile::tempdir().unwrap();
    init_repository(root.path());
    let identity = discover_identity(root.path()).unwrap().unwrap();
    (root, identity)
}

#[test]
fn intersecting_scopes_keep_admission_order_without_blocking_unrelated_work() {
    let (_root, identity) = fixture();
    let queue = WriteQueue::new(4).unwrap();
    let index = MutationScope::Index(identity.worktree.clone().unwrap());
    let files = MutationScope::WorktreeFiles(identity.worktree.unwrap());
    let first = queue.admit(vec![index.clone()]).unwrap();
    let second = queue.admit(vec![index, files.clone()]).unwrap();
    let third = queue.admit(vec![files]).unwrap();
    let unrelated = queue
        .admit(vec![MutationScope::SharedRefs(identity.storage)])
        .unwrap();
    assert!(queue.start(second).unwrap().is_none());
    assert!(queue.start(third).unwrap().is_none());
    queue.start(unrelated).unwrap().unwrap().finish();
    queue.start(first).unwrap().unwrap().finish();
    let running = queue.start(second).unwrap().unwrap();
    assert!(queue.start(third).unwrap().is_none());
    running.finish();
    queue.start(third).unwrap().unwrap().finish();
}

#[test]
fn running_cancellation_retains_scopes_until_process_exit() {
    let (_root, identity) = fixture();
    let queue = WriteQueue::new(2).unwrap();
    let scope = MutationScope::Index(identity.worktree.unwrap());
    let first = queue.admit(vec![scope.clone()]).unwrap();
    let second = queue.admit(vec![scope]).unwrap();
    let running = queue.start(first).unwrap().unwrap();
    queue.cancel(first);
    assert!(running.cancellation_requested());
    assert!(queue.start(second).unwrap().is_none());
    running.finish();
    assert_eq!(queue.state(first), None);
    queue.start(second).unwrap().unwrap().finish();
}

#[test]
fn dropped_write_guard_quarantines_scopes_through_shutdown() {
    let (_root, identity) = fixture();
    let queue = WriteQueue::new(2).unwrap();
    let scope = MutationScope::Index(identity.worktree.unwrap());
    let first = queue.admit(vec![scope.clone()]).unwrap();
    let second = queue.admit(vec![scope.clone()]).unwrap();
    drop(queue.start(first).unwrap().unwrap());
    assert_eq!(queue.state(first), Some(OperationState::Abandoned));
    assert!(queue.start(second).unwrap().is_none());
    assert_eq!(queue.close(), vec![first]);
    assert_eq!(queue.state(second), None);
    assert!(queue.admit(vec![scope]).is_err());
}

#[tokio::test]
async fn waiter_acquires_scope_released_before_first_poll() {
    let (_root, identity) = fixture();
    let queue = WriteQueue::new(2).unwrap();
    let scope = MutationScope::Index(identity.worktree.unwrap());
    let first = queue.admit(vec![scope.clone()]).unwrap();
    let second = queue.admit(vec![scope]).unwrap();
    let running = queue.start(first).unwrap().unwrap();
    let waiting = queue.wait_start(second).unwrap();
    assert!(queue.wait_start(second).is_err());
    assert!(queue.start(second).is_err());
    running.finish();
    let next = waiting.await.unwrap();
    next.finish();
}

#[tokio::test]
async fn cancelled_waiter_leaves_the_queue_and_wakes_the_next_write() {
    use std::future::Future;
    use std::task::Poll;

    let (_root, identity) = fixture();
    let queue = WriteQueue::new(3).unwrap();
    let index = MutationScope::Index(identity.worktree.clone().unwrap());
    let files = MutationScope::WorktreeFiles(identity.worktree.unwrap());
    let first = queue.admit(vec![index.clone()]).unwrap();
    let second = queue.admit(vec![index, files.clone()]).unwrap();
    let third = queue.admit(vec![files]).unwrap();
    let running = queue.start(first).unwrap().unwrap();
    let second_wait = queue.wait_start(second).unwrap();
    let mut third_wait = Box::pin(queue.wait_start(third).unwrap());
    std::future::poll_fn(|context| {
        assert!(third_wait.as_mut().poll(context).is_pending());
        Poll::Ready(())
    })
    .await;
    drop(second_wait);
    assert_eq!(queue.state(second), None);
    let next = third_wait.await.unwrap();
    next.finish();
    running.finish();
}

#[test]
fn finished_and_cancelled_writes_release_queue_capacity() {
    let (_root, identity) = fixture();
    let queue = WriteQueue::new(1).unwrap();
    let scope = MutationScope::Index(identity.worktree.unwrap());
    let first = queue.admit(vec![scope.clone()]).unwrap();
    assert!(queue.admit(vec![scope.clone()]).is_err());
    queue.start(first).unwrap().unwrap().finish();
    let second = queue.admit(vec![scope.clone()]).unwrap();
    queue.cancel(second);
    queue.admit(vec![scope]).unwrap();
}
