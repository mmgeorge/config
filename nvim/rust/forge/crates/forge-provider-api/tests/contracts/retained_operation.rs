use forge_provider_api::retained_operation::{Interruption, Store};
use forge_provider_api::{
    FailureDisposition, OperationContext, OperationId, OperationInterruption, ProviderError,
    ProviderOperation, ProviderPhase,
};
use forge_provider_api::{OperationCancellation, OperationCancellationSource};
use std::sync::Arc;
use std::{
    sync::atomic::{AtomicUsize, Ordering},
    time::Duration,
};

/// Create one bounded host operation whose clones preserve identical cancellation authority.
fn context(id: &str) -> (OperationCancellationSource, OperationContext) {
    let (source, cancellation) = OperationCancellation::channel();
    (
        source,
        OperationContext::new(
            OperationId::new(id).unwrap(),
            Duration::from_secs(2),
            cancellation,
        )
        .unwrap(),
    )
}

/// Preserve uncertainty while a native owner retains its already dispatched work.
fn interrupted(
    reason: OperationInterruption,
) -> Interruption<impl Future<Output = Result<(), ProviderError>> + Send> {
    Interruption::new(
        reason.failure(
            ProviderOperation::ThreadFork,
            ProviderPhase::Observation,
            FailureDisposition::Uncertain,
        ),
        async { Ok(()) },
    )
}

/// Retain native work across dropped observers and resolve exact expired replay from evidence.
#[tokio::test]
async fn dropped_observer_does_not_cancel_or_repeat_native_work() {
    let store = Arc::new(Store::new());
    let (source, operation) = context("retained");
    let (entered, entry) = tokio::sync::oneshot::channel();
    let (release, released) = tokio::sync::oneshot::channel();
    let count = Arc::new(AtomicUsize::new(0));
    let native_count = count.clone();
    let interruptions = Arc::new(AtomicUsize::new(0));
    let observed_interruptions = interruptions.clone();
    let owner = store.clone();
    let observed_context = operation.clone();
    let observer = tokio::spawn(async move {
        owner
            .observe(
                observed_context,
                ProviderOperation::ThreadFork,
                1_u8,
                async move {
                    native_count.fetch_add(1, Ordering::AcqRel);
                    let _ = entered.send(());
                    let _ = released.await;
                    Ok(7_u8)
                },
                move |reason| {
                    observed_interruptions.fetch_add(1, Ordering::AcqRel);
                    interrupted(reason)
                },
            )
            .await
    });
    entry.await.unwrap();
    observer.abort();
    drop(source);
    release.send(()).unwrap();
    store.join_all().await.unwrap();
    let result = store
        .observe(
            operation,
            ProviderOperation::ThreadFork,
            1_u8,
            async { panic!("exact replay dispatched twice") },
            interrupted,
        )
        .await
        .unwrap();
    assert_eq!(result, 7);
    assert_eq!(count.load(Ordering::Acquire), 1);
    assert_eq!(interruptions.load(Ordering::Acquire), 0);
}

/// Report both failed utility workers when one generation releases its private operations.
#[tokio::test]
async fn generation_release_retains_each_failed_worker() {
    use forge_provider_api::catalog::QueryContext;
    use forge_provider_api::provider::TemporaryGenerationOperations;
    use forge_provider_api::{BindingId, ProviderFailureKind};

    let models = Store::new();
    let close = Store::new();
    let (_models_source, models_operation) = context("temporary-models");
    let (_close_source, close_operation) = context("temporary-close");
    let binding = BindingId::new("temporary-binding").unwrap();
    assert!(
        models
            .observe(
                models_operation.clone(),
                ProviderOperation::ModelList,
                QueryContext::Binding(binding.clone()),
                async { panic!("model worker failed") },
                interrupted,
            )
            .await
            .is_err()
    );
    assert!(
        close
            .observe(
                close_operation.clone(),
                ProviderOperation::ThreadClose,
                binding,
                async { panic!("close worker failed") },
                interrupted,
            )
            .await
            .is_err()
    );

    let error = TemporaryGenerationOperations {
        models: Some(models_operation.id().clone()),
        close: Some(close_operation.id().clone()),
        ..Default::default()
    }
    .release(&Store::new(), &models, &Store::new(), &close)
    .await
    .unwrap_err();
    let ProviderError::Combined { primary, secondary } = error else {
        panic!("release lost an independent worker failure");
    };
    assert_eq!(secondary.len(), 1);
    for (error, operation) in std::iter::once(*primary)
        .chain(secondary)
        .zip([ProviderOperation::ModelList, ProviderOperation::ThreadClose])
    {
        let ProviderError::Failure { failure, .. } = error else {
            panic!("release lost the typed collection failure");
        };
        assert_eq!(
            failure,
            forge_provider_api::ProviderFailure::new(operation, ProviderFailureKind::Runtime)
                .at_phase(ProviderPhase::Collection, FailureDisposition::Invalidated),
        );
    }
}

/// Keep a retained worker's join failure typed through the authoritative operation result.
#[tokio::test]
async fn retained_worker_panic_keeps_its_join_error_source() {
    use forge_provider_api::ProviderFailureKind;
    use std::error::Error;

    let store = Store::<u8, u8>::new();
    let (_source, operation) = context("retained-panic-source");
    let error = store
        .observe(
            operation,
            ProviderOperation::ThreadFork,
            1,
            async { panic!("private panic detail") },
            interrupted,
        )
        .await
        .unwrap_err();
    let ProviderError::Failure { failure, .. } = &error else {
        panic!("worker join did not retain the classified failure");
    };
    assert_eq!(failure.kind(), ProviderFailureKind::Runtime);
    assert!(
        error
            .source()
            .unwrap()
            .downcast_ref::<tokio::task::JoinError>()
            .is_some()
    );
    assert!(!format!("{error:?}").contains("private panic detail"));
}
