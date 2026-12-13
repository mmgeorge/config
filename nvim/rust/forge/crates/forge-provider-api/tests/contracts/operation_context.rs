use forge_provider_api::{OperationCancellation, OperationContext, OperationId, ProviderOperation};
use std::time::Duration;

/// Keep operation cancellation explicit when every source is dropped before its observer.
#[tokio::test]
async fn dropping_cancellation_source_never_requests_interruption() {
    let (source, cancellation) = OperationCancellation::channel();
    let context = OperationContext::new(
        OperationId::new("explicit-cancellation").unwrap(),
        Duration::from_secs(60),
        cancellation.clone(),
    )
    .unwrap();
    drop(source);
    assert!(!cancellation.is_cancelled());
    assert!(
        context
            .check_admission(ProviderOperation::ThreadOpen)
            .is_ok()
    );
    let (source, cancellation) = OperationCancellation::channel();
    let clone = cancellation.clone();
    source.cancel();
    clone.cancelled().await;
    drop(source);
    cancellation.cancelled().await;
    assert!(cancellation.is_cancelled());
}
