use forge_git::test_support as support;

use forge_git::write_queue::{WriteQueue, OperationState};
use forge_git::mutation::{MutationScope, MutationOutcome};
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
    let first = queue.admit(vec![index.clone()], 0).unwrap();
    let second = queue.admit(vec![index, files.clone()], 0).unwrap();
    let third = queue.admit(vec![files], 0).unwrap();
    let unrelated = queue
        .admit(vec![MutationScope::SharedRefs(identity.storage)], 0)
        .unwrap();
    assert!(queue.start(second).unwrap().is_none());
    assert!(queue.start(third).unwrap().is_none());
    queue
        .start(unrelated)
        .unwrap()
        .unwrap()
        .finish(MutationOutcome::Completed)
        .unwrap();
    queue
        .start(first)
        .unwrap()
        .unwrap()
        .finish(MutationOutcome::Completed)
        .unwrap();
    let running = queue.start(second).unwrap().unwrap();
    assert!(queue.start(third).unwrap().is_none());
    running.finish(MutationOutcome::Completed).unwrap();
    queue
        .start(third)
        .unwrap()
        .unwrap()
        .finish(MutationOutcome::Completed)
        .unwrap();
}

#[test]
fn running_cancellation_retains_scopes_until_process_exit() {
    let (_root, identity) = fixture();
    let queue = WriteQueue::new(2).unwrap();
    let scope = MutationScope::Index(identity.worktree.unwrap());
    let first = queue.admit(vec![scope.clone()], 0).unwrap();
    let second = queue.admit(vec![scope], 0).unwrap();
    let running = queue.start(first).unwrap().unwrap();
    queue.cancel(first).unwrap();
    assert!(running.cancellation_requested());
    assert!(queue.start(second).unwrap().is_none());
    assert!(queue.take_receipt(first).is_none());
    running.finish(MutationOutcome::Uncertain).unwrap();
    assert_eq!(
        queue.take_receipt(first),
        Some(MutationOutcome::Uncertain)
    );
    queue
        .start(second)
        .unwrap()
        .unwrap()
        .finish(MutationOutcome::Completed)
        .unwrap();
}

#[test]
fn dropped_write_guard_quarantines_scopes_through_shutdown() {
    let (_root, identity) = fixture();
    let queue = WriteQueue::new(2).unwrap();
    let scope = MutationScope::Index(identity.worktree.unwrap());
    let first = queue.admit(vec![scope.clone()], 0).unwrap();
    let second = queue.admit(vec![scope.clone()], 0).unwrap();
    drop(queue.start(first).unwrap().unwrap());
    assert_eq!(queue.state(first), Some(OperationState::Abandoned));
    assert!(queue.start(second).unwrap().is_none());
    assert_eq!(queue.close(), vec![first]);
    assert!(queue.take_receipt(first).is_none());
    assert_eq!(
        queue.take_receipt(second),
        Some(MutationOutcome::CancelledBeforeStart)
    );
    assert!(queue.admit(vec![scope], 0).is_err());
}

#[tokio::test]
async fn waiter_acquires_scope_released_before_first_poll() {
    let (_root, identity) = fixture();
    let queue = WriteQueue::new(2).unwrap();
    let scope = MutationScope::Index(identity.worktree.unwrap());
    let first = queue.admit(vec![scope.clone()], 0).unwrap();
    let second = queue.admit(vec![scope], 0).unwrap();
    let running = queue.start(first).unwrap().unwrap();
    let waiting = queue.wait_start(second).unwrap();
    assert!(queue.wait_start(second).is_err());
    assert!(queue.start(second).is_err());
    running.finish(MutationOutcome::Completed).unwrap();
    let next = waiting.await.unwrap();
    next.finish(MutationOutcome::Completed).unwrap();
}

#[tokio::test]
async fn cancelled_waiter_keeps_its_receipt_and_wakes_the_next_write() {
    use std::future::Future;
    use std::task::Poll;

    let (_root, identity) = fixture();
    let queue = WriteQueue::new(3).unwrap();
    let index = MutationScope::Index(identity.worktree.clone().unwrap());
    let files = MutationScope::WorktreeFiles(identity.worktree.unwrap());
    let first = queue.admit(vec![index.clone()], 0).unwrap();
    let second = queue.admit(vec![index, files.clone()], 0).unwrap();
    let third = queue.admit(vec![files], 0).unwrap();
    let running = queue.start(first).unwrap().unwrap();
    let second_wait = queue.wait_start(second).unwrap();
    let mut third_wait = Box::pin(queue.wait_start(third).unwrap());
    std::future::poll_fn(|context| {
        assert!(third_wait.as_mut().poll(context).is_pending());
        Poll::Ready(())
    })
    .await;
    drop(second_wait);
    assert_eq!(
        queue.take_receipt(second),
        Some(MutationOutcome::CancelledBeforeStart)
    );
    let next = third_wait.await.unwrap();
    next.finish(MutationOutcome::Completed).unwrap();
    running.finish(MutationOutcome::Completed).unwrap();
}
