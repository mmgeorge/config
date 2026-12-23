use forge_provider_api::ProviderError;
use forge_provider_bindings::cleanup::{
    CleanupError, CleanupLedger, CleanupWorkKind, RetainedCleanupFailure,
};
use std::sync::Arc;
use tokio::sync::oneshot;

#[derive(Debug, thiserror::Error)]
enum TestError {
    #[error(transparent)]
    Admission(#[from] CleanupError<ProviderError>),
    #[error(transparent)]
    Collection(#[from] RetainedCleanupFailure<ProviderError>),
    #[error("retained work was dropped")]
    Release,
}

#[tokio::test]
async fn abandoned_waiter_keeps_work_until_collection() -> Result<(), TestError> {
    let ledger = Arc::new(CleanupLedger::<ProviderError>::default());
    let (release, wait) = oneshot::channel::<()>();
    let receiver = ledger.start(CleanupWorkKind::OwnerFence, async move {
        wait.await.map_err(|_| ProviderError::Cancelled)?;
        Ok(())
    })?;
    drop(receiver);
    let collector = {
        let ledger = Arc::clone(&ledger);
        tokio::spawn(async move { ledger.collect().await })
    };
    tokio::task::yield_now().await;
    collector.abort();
    let _ = collector.await;
    release.send(()).map_err(|_| TestError::Release)?;
    ledger.collect().await?;
    Ok(())
}

#[tokio::test]
async fn worker_join_failure_keeps_typed_source_and_safe_display() {
    let ledger = CleanupLedger::<ProviderError>::default();
    let _receiver = ledger
        .start(CleanupWorkKind::OwnerFence, async move {
            panic!("private panic payload")
        })
        .expect("cleanup admission succeeds");
    let error = ledger
        .collect()
        .await
        .expect_err("worker panic is collected");
    let join = error
        .failures()
        .next()
        .and_then(|failure| match failure {
            forge_provider_bindings::cleanup::CleanupError::Join { failure, .. } => Some(failure),
            _ => None,
        })
        .and_then(std::error::Error::source)
        .and_then(|source| source.downcast_ref::<tokio::task::JoinError>());
    assert!(join.is_some());
    assert!(error.to_string().contains("cleanup worker panicked"));
    assert!(!error.to_string().contains("private panic payload"));
}
