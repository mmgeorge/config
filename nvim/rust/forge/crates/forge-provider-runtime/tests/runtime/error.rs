use forge_provider_api::{ProviderError, ProviderFailure, ProviderFailureKind, ProviderOperation};
use forge_provider_runtime::error::operation_failure;

/// Preserve leaf details while projecting a composite cause to the existing unknown category.
#[test]
fn provider_error_message_operation_failure() {
    use forge_provider_api::terminal::TerminalInventoryError;
    use forge_provider_api::{FailureDisposition, ProviderPhase};

    let original = ProviderFailure::terminal_inventory(
        ProviderOperation::TurnStart,
        TerminalInventoryError::MissingIdentity,
    );
    let error = ProviderError::from_failure(original, Some("missing identity".into()));
    let operation = ProviderOperation::ThreadOpen;
    let project = |cause: &ProviderError| {
        operation_failure(
            operation,
            cause,
            ProviderPhase::Preparation,
            FailureDisposition::Unchanged,
        )
    };
    let leaf = project(&error);
    assert_eq!(leaf.message(), error.message());
    assert_eq!(
        leaf.primary_failure(),
        Some(
            &original
                .for_operation(operation)
                .at_phase(ProviderPhase::Preparation, FailureDisposition::Unchanged,)
        )
    );
    let wrapped = project(&ProviderError::PreparationFailed(Box::new(error)));
    assert_eq!(wrapped.message(), leaf.message());
    assert_eq!(
        wrapped.primary_failure().unwrap().kind(),
        ProviderFailureKind::Unknown
    );
    assert_eq!(
        project(&ProviderError::Cancelled)
            .primary_failure()
            .unwrap()
            .kind(),
        ProviderFailureKind::Cancelled
    );
}
