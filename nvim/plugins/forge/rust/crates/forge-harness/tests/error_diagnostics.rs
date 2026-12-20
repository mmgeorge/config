use forge_harness::HarnessError;
use forge_harness::storage::error_message;
use forge_provider_api::error::{ProviderError, ProviderFailureKind, ProviderOperation};

#[test]
fn alternate_format_preserves_context_and_typed_source() {
    let cause = std::io::Error::other("access failed");
    let error = HarnessError::from(cause)
        .context("open history journal")
        .context("restore session");

    assert!(matches!(error.kind(), HarnessError::Io(_)));
    assert_eq!(error.to_string(), "restore session");
    assert_eq!(
        format!("{error:#}"),
        "restore session: open history journal: access failed"
    );
}

#[test]
fn harness_diagnostics_render_combined_provider_failures_once() {
    let cause = ProviderError::Combined {
        primary: Box::new(ProviderError::failure(
            ProviderOperation::Shutdown,
            ProviderFailureKind::Runtime,
        )),
        secondary: vec![ProviderError::failure(
            ProviderOperation::ThreadClose,
            ProviderFailureKind::Transport,
        )],
    };
    let expected = format!("collect provider: {cause}");
    let error = HarnessError::from(cause).context("collect provider");

    assert_eq!(format!("{error:#}"), expected);
    assert_eq!(error_message(&error), expected);
}
