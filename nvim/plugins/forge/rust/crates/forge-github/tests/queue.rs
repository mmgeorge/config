use forge_github::model::GithubRepositoryId;
use forge_github::queue::{
    QueuedRemoteOperation, RemoteIntent, RemoteQueue, RemoteResource, RemoteScope,
};

fn resource(hostname: &str, number: u64) -> RemoteResource {
    RemoteResource::new(
        GithubRepositoryId::new(hostname, "Owner", "Repo").unwrap(),
        number,
    )
    .unwrap()
}

fn enqueue(
    queue: &RemoteQueue,
    resource: &RemoteResource,
    intent: RemoteIntent,
) -> forge_github::error::Result<QueuedRemoteOperation> {
    queue.enqueue_scoped(resource.clone(), RemoteScope::PullRequest, intent)
}

#[tokio::test]
async fn unknown_write_outcome_rejects_waiting_writes_until_reconciliation() {
    let queue = RemoteQueue::default();
    let key = resource("github.com", 1);
    let mut active = enqueue(&queue, &key, RemoteIntent::Mutation)
        .unwrap()
        .ready()
        .await
        .unwrap();
    let waiting = enqueue(&queue, &key, RemoteIntent::Mutation).unwrap();
    let reconcile = enqueue(&queue, &key, RemoteIntent::Reconcile).unwrap();
    active.begin_mutation().unwrap();
    drop(active);
    assert!(
        waiting
            .ready()
            .await
            .err()
            .unwrap()
            .to_string()
            .contains("OutcomeUnknown")
    );
    assert!(enqueue(&queue, &key, RemoteIntent::Mutation).is_err());
    reconcile.ready().await.unwrap().finish_known();
    assert!(enqueue(&queue, &key, RemoteIntent::Mutation).is_err());
    enqueue(&queue, &key, RemoteIntent::Reconcile)
        .unwrap()
        .ready()
        .await
        .unwrap()
        .reconcile()
        .unwrap();
    enqueue(&queue, &key, RemoteIntent::Mutation)
        .unwrap()
        .ready()
        .await
        .unwrap()
        .finish_known();
}
