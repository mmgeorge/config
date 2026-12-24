use forge_provider_api::{
    FailureDisposition, OperationCancellation, OperationContext, OperationId, ProviderError,
    ProviderOperation, ProviderPhase, retained_operation::Interruption,
};
use forge_provider_runtime::operations::Operations;

/// Report both failed utility workers when one generation releases its private operations.
#[tokio::test]
async fn generation_release_retains_each_failed_worker() {
    use forge_provider_api::catalog::QueryContext;
    use forge_provider_api::provider::TemporaryGenerationOperations;
    use forge_provider_api::{BindingId, ProviderErrorKind};

    let operations = Operations::new();
    let (_source, cancellation) = OperationCancellation::channel();
    let context = |id| OperationContext::unbounded(OperationId::new(id).unwrap(), cancellation.clone());
    let models_operation = context("temporary-models");
    let close_operation = context("temporary-close");
    let interrupted = |_| -> Interruption<std::future::Ready<Result<(), ProviderError>>> {
        unreachable!("utility operations have no deadline and are never cancelled")
    };
    let binding = BindingId::new("temporary-binding").unwrap();
    assert!(
        operations.models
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
        operations.close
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

    let utility = TemporaryGenerationOperations {
        models: Some(models_operation.id().clone()),
        close: Some(close_operation.id().clone()),
        ..Default::default()
    };
    let error = operations.release_utility(&utility).await.unwrap_err();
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
            forge_provider_api::ProviderOperationError::new(operation, ProviderErrorKind::Runtime)
                .at_phase(ProviderPhase::Collection, FailureDisposition::Invalidated),
        );
    }
}
