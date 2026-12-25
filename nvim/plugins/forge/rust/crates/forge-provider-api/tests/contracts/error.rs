use forge_provider_api::error::*;
use std::error::Error;

/// Preserve the typed fallback for absent and blank explanations.
#[test]
fn provider_error_message_blank_uses_failure_display() {
    for kind in [
        ProviderErrorKind::Authentication,
        ProviderErrorKind::HistoryConflict,
        ProviderErrorKind::Unknown,
    ] {
        let failure = ProviderOperationError::new(ProviderOperation::ThreadOpen, kind);
        for message in [None, Some(String::new()), Some(" \n\t\u{2003}".into())] {
            let error = ProviderError::from_failure(failure, message);
            assert!(matches!(
                error,
                ProviderError::Failure { message: None, .. }
            ));
            assert_eq!(error.message(), None);
            assert_eq!(error.to_string(), failure.to_string());
            assert_eq!(error.primary_failure(), Some(&failure));
        }
    }
}

/// Keep the original text and typed source when only the requested operation changes.
#[test]
fn provider_error_message_reattribution_preserves_source_and_terminal_detail() {
    let text = "  未知のエラー\nthread α-42!  ";
    for failure in [
        ProviderOperationError::new(ProviderOperation::ThreadOpen, ProviderErrorKind::Unknown),
        ProviderOperationError::terminal_inventory(
            ProviderOperation::ThreadOpen,
            forge_provider_api::terminal::TerminalInventoryError::MissingIdentity,
        ),
    ] {
        let failure = failure.at_phase(ProviderPhase::ReadingResult, FailureDisposition::Uncertain);
        let original = ProviderError::from_failure(failure, Some(text.into()));
        let error = original.clone().for_operation(ProviderOperation::TurnStart);
        let expected = failure.for_operation(ProviderOperation::TurnStart);
        assert_eq!(original.primary_failure(), Some(&failure));
        assert_eq!(error.message(), Some(text));
        assert_eq!(
            error.to_string(),
            format!("provider TurnStart failed: {text}")
        );
        assert_eq!(error.primary_failure(), Some(&expected));
        assert_eq!(
            error.source().unwrap().downcast_ref::<ProviderOperationError>(),
            Some(&expected)
        );
    }
}

/// Retain native source types through cloning and operation reattribution without displaying them.
#[test]
fn provider_failure_source_is_typed_and_redacted_from_debug_and_display() {
    use std::error::Error;

    let error = ProviderError::failure(ProviderOperation::ThreadOpen, ProviderErrorKind::Runtime)
        .with_source(std::io::Error::other("private native detail"));
    let reattributed = error.clone().for_operation(ProviderOperation::TurnStart);
    assert_eq!(
        reattributed.primary_failure().unwrap().operation(),
        ProviderOperation::TurnStart
    );
    assert!(reattributed.to_string().contains("Runtime"));
    assert!(!reattributed.to_string().contains("private native detail"));
    assert!(!format!("{reattributed:?}").contains("private native detail"));
    assert!(
        reattributed
            .source()
            .unwrap()
            .downcast_ref::<std::io::Error>()
            .is_some()
    );
}

/// Preserve protocol classification and typed causes without changing its serialized wire tag.
#[test]
fn invalid_provider_event_retains_typed_cause_outside_its_wire_shape() {
    use std::error::Error;

    let failure = forge_provider_api::ExecutionError::InvalidRequiredEvent.with_cause(
        "native event normalization failed",
        std::io::Error::other("private detail"),
    );
    assert_eq!(
        failure.kind(),
        forge_provider_api::ExecutionErrorKind::InvalidRequiredEvent
    );
    assert_eq!(
        failure.to_string(),
        "invalid required provider event: native event normalization failed"
    );
    assert!(!format!("{failure:?}").contains("private detail"));
    assert!(
        failure
            .source()
            .unwrap()
            .downcast_ref::<std::io::Error>()
            .is_some()
    );
    assert_eq!(
        serde_json::to_value(&failure).unwrap(),
        serde_json::json!({"kind": "invalid_required_event"})
    );
    let restored: forge_provider_api::ExecutionError =
        serde_json::from_value(serde_json::json!({"kind": "invalid_required_event"})).unwrap();
    assert_eq!(restored.kind(), failure.kind());
    assert!(restored.causes().next().is_none());
}

/// Keep malformed host-thread JSON as a typed, safely displayed identity source.
#[test]
fn host_thread_identity_error_retains_json_decoder_source() {
    use std::error::Error;

    let error = forge_provider_api::ThreadId::new("thread:not-json")
        .unwrap()
        .host_parts()
        .unwrap_err();
    assert_eq!(error.to_string(), "host thread identity is invalid");
    assert!(!format!("{error:?}").contains("not-json"));
    assert!(
        error
            .source()
            .unwrap()
            .downcast_ref::<serde_json::Error>()
            .is_some()
    );
}

/// Keep independent cleanup causes out of the requested operation's diagnostic.
#[test]
fn provider_error_message_follows_only_the_primary_cause() {
    let failure = ProviderOperationError::new(
        ProviderOperation::TurnStart,
        ProviderErrorKind::ResourceConflict,
    )
    .at_phase(ProviderPhase::TransportSetup, FailureDisposition::Unchanged);
    let cleanup = ProviderError::from_failure(
        ProviderOperationError::new(ProviderOperation::ThreadClose, ProviderErrorKind::Runtime),
        Some("close refused".into()),
    );
    for message in [None, Some("writer busy")] {
        let cause = ProviderError::from_failure(failure, message.map(String::from));
        let error = ProviderError::Combined {
            primary: Box::new(ProviderError::InputNotConsumed(Some(Box::new(cause)))),
            secondary: vec![cleanup.clone()],
        }
        .for_operation(ProviderOperation::ThreadOpen);
        let expected = failure.for_operation(ProviderOperation::ThreadOpen);
        assert_eq!(error.primary_failure(), Some(&expected));
        assert_eq!(error.message(), message);
        let primary = message.unwrap_or("ResourceConflict");
        assert_eq!(
            error.to_string(),
            format!(
                "provider did not consume input: provider ThreadOpen failed: {primary}; cleanup: provider ThreadClose failed: close refused"
            )
        );

        let report = ExecutionCleanupError::new(
            forge_provider_api::lifecycle::ExecutionError::ResultUnconfirmed,
            None,
            None,
            None,
        )
        .with_origin(error);
        let wrapped = ProviderError::OperationAndCleanupFailed {
            cause: Box::new(ProviderError::Cleanup(report.into())),
            cleanup: Box::new(cleanup.clone()),
        }
        .for_operation(ProviderOperation::TurnStart);
        assert!(matches!(wrapped.primary_cause(), ProviderError::Cleanup(_)));
        assert_eq!(wrapped.primary_failure(), Some(&expected));
        assert_eq!(wrapped.message(), message);
        assert!(!wrapped.is_clean_cancellation());
    }
}

/// A thread whose saved history cannot be resumed names the remedy instead of a bare kind.
#[test]
fn unresumable_history_names_the_remedy() {
    let message = ProviderOperationError::new(
        ProviderOperation::ThreadOpen,
        ProviderErrorKind::HistoryConflict,
    )
    .to_string();
    assert!(message.contains("cannot be resumed"), "{message}");
    assert!(message.contains("/new"), "{message}");
    assert_eq!(
        ProviderOperationError::new(
            ProviderOperation::ThreadRewind,
            ProviderErrorKind::HistoryConflict
        )
        .to_string(),
        "provider ThreadRewind failed: HistoryConflict"
    );
}

/// Preserve the original failure alongside independently failed collection in UI diagnostics.
#[test]
fn cleanup_display_preserves_origin_and_inventory_failure() {
    let origin = ProviderOperationError::new(ProviderOperation::TurnStart, ProviderErrorKind::Runtime)
        .at_phase(ProviderPhase::ReadingResult, FailureDisposition::Uncertain);
    let collection = ProviderOperationError::terminal_inventory(
        ProviderOperation::ThreadClose,
        forge_provider_api::terminal::TerminalInventoryError::MissingIdentity,
    )
    .at_phase(ProviderPhase::Collection, FailureDisposition::Invalidated);
    let retained: ProviderOperationError =
        serde_json::from_slice(&serde_json::to_vec(&collection).unwrap()).unwrap();
    let report = ExecutionCleanupError::new(
        forge_provider_api::lifecycle::ExecutionError::ResultUnconfirmed,
        None,
        None,
        Some(ProviderCleanupError::Failed(Box::new(retained.into()))),
    )
    .with_origin(origin.into());
    let message = report.to_string();
    assert!(
        message.contains("origin: provider TurnStart failed: Runtime"),
        "{message}"
    );
    assert!(
        message.contains("collection: provider ThreadClose failed: Protocol: background terminal identity is missing"),
        "{message}"
    );
    assert!(!report.collected());
    assert_eq!(report.origin().unwrap().to_string(), origin.to_string());
}

/// Result-reading notices carry normalized evidence while native sources stay private.
#[test]
fn result_reading_error_preserves_operation_and_safe_reason() {
    assert_eq!(
        serde_json::to_value(ProviderPhase::ReadingResult).unwrap(),
        serde_json::json!("observation"),
    );
    let failure = ProviderOperationError::new(ProviderOperation::TurnStart, ProviderErrorKind::Protocol)
        .at_phase(ProviderPhase::ReadingResult, FailureDisposition::Uncertain);
    let error = ProviderError::from_failure(failure, Some("missing result owner".into()))
        .with_source(std::io::Error::other("private transport bytes"));
    let observation = forge_provider_api::ExecutionError::InvalidRequiredEvent
        .with_cause("result decoding", error);
    let message = observation.to_string();
    assert!(message.contains("result decoding [TurnStart, Protocol, ReadingResult, Uncertain]"));
    assert!(message.ends_with("missing result owner"));
    assert!(!message.contains("private transport bytes"));
    assert_eq!(
        observation.diagnostics().collect::<Vec<_>>(),
        ["result decoding"]
    );
    assert_eq!(
        serde_json::to_value(observation).unwrap(),
        serde_json::json!({"kind":"invalid_required_event"})
    );
}

/// Reclassifying a lower-level loss must preserve its reason and original category.
#[test]
fn observation_notice_preserves_nested_stage_without_repeating_header() {
    let inner = forge_provider_api::ExecutionError::EventStreamClosed.with_cause(
        "stream ended before acknowledgement",
        std::io::Error::other("private"),
    );
    let outer = forge_provider_api::ExecutionError::InvalidRequiredEvent
        .at_provider_stage("fixture event intake", &ProviderError::Execution(inner));
    assert_eq!(
        outer.kind(),
        forge_provider_api::ExecutionErrorKind::EventStreamClosed
    );
    let text = outer.to_string();
    assert_eq!(text.matches("provider event stream closed").count(), 1);
    assert!(text.contains("stream ended before acknowledgement"));
    assert!(text.contains("fixture event intake"));
    assert!(!text.contains("private"));
}
