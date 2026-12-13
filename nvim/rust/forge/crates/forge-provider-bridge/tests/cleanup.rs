use forge_provider_api::ProviderError;
use forge_provider_bridge::cleanup::{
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
