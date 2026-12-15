use forge_harness::trace::open;
use forge_provider_api::{
    FailureDisposition, ProviderFailureKind, ProviderOperation, ProviderPhase,
    terminal::TerminalInventoryError,
};
use forge_trace::LogLevel;
use serde::{Deserialize, Serialize};
use tempfile::tempdir;

#[derive(Deserialize)]
struct InspectedEvent {
    payload: CollectionFailure,
}

#[derive(Deserialize)]
struct CollectionFailure {
    kind: ProviderFailureKind,
    disposition: FailureDisposition,
    terminal_inventory_error: TerminalInventoryError,
}

#[derive(Serialize)]
struct CollectionDiagnostic {
    operation: ProviderOperation,
    kind: ProviderFailureKind,
    phase: ProviderPhase,
    disposition: FailureDisposition,
    terminal_inventory_error: Option<TerminalInventoryError>,
    reason: &'static str,
    command: &'static str,
}
#[derive(Serialize)]
struct ModelRequest<T> {
    params: T,
}
#[derive(Serialize)]
struct Prompt {
    prompt: &'static str,
    authorization: &'static str,
}
#[derive(Serialize)]
struct ConfiguredModel {
    config: ModelConfig,
}
#[derive(Serialize)]
struct ModelConfig {
    mcp_servers: std::collections::BTreeMap<&'static str, ServerCredentials>,
}
#[derive(Serialize)]
struct ServerCredentials {
    env: std::collections::BTreeMap<&'static str, &'static str>,
    http_headers: std::collections::BTreeMap<&'static str, &'static str>,
}
#[derive(Serialize)]
struct ModelText {
    text: &'static str,
}

/// Feed a structured event to the subscriber without relying on application instrumentation.
fn record(
    trace: &forge_trace::TraceStore,
    session_id: &str,
    event_name: &str,
    payload: impl Serialize,
) {
    tracing::dispatcher::with_default(&trace.dispatch(), || {
        tracing::trace!(target: "forge::record", session_id, event_name,
            payload = %serde_json::to_string(&payload).unwrap());
    });
}

/// Retain normalized collection diagnostics through storage and inspection without native text.
#[test]
fn terminal_collection_diagnostics_survive_trace_policy() {
    let directory = tempdir().unwrap();
    let trace = open(directory.path()).unwrap();
    trace.configure(LogLevel::Trace).unwrap();
    let failure = forge_provider_api::ProviderFailure::terminal_inventory(
        forge_provider_api::ProviderOperation::ThreadClose,
        forge_provider_api::terminal::TerminalInventoryError::MissingIdentity,
    )
    .at_phase(
        forge_provider_api::ProviderPhase::Collection,
        forge_provider_api::FailureDisposition::Invalidated,
    );
    record(
        &trace,
        "session",
        "provider.operation.completed",
        CollectionDiagnostic {
            operation: failure.operation(),
            kind: failure.kind(),
            phase: failure.phase(),
            disposition: failure.disposition(),
            terminal_inventory_error: failure.terminal_inventory_error(),
            reason: "private native response",
            command: "private command",
        },
    );
    trace.flush().unwrap();
    let contents = std::fs::read_to_string(trace.session_status("session").path).unwrap();
    let inspected: forge_trace::InspectionRecord =
        forge_protocol::codec::from_str(&contents).unwrap();
    let InspectedEvent { payload } = forge_protocol::codec::from_str(&contents).unwrap();
    assert_eq!(payload.kind, ProviderFailureKind::Protocol);
    assert_eq!(
        payload.terminal_inventory_error,
        TerminalInventoryError::MissingIdentity
    );
    assert_eq!(payload.disposition, FailureDisposition::Invalidated);
    assert!(!contents.contains("private"));
    assert_eq!(
        contents.trim(),
        forge_protocol::codec::to_string(&inspected).unwrap()
    );
}

/// Check that logging isolates sessions, strips credentials and honors a saved opt-out.
#[test]
fn detailed_logs_exclude_bodies_isolate_sessions_and_redact_credentials() {
    let directory = tempdir().unwrap();
    let trace = open(directory.path()).unwrap();
    trace.configure(LogLevel::Trace).unwrap();
    record(
        &trace,
        "session-a",
        "model.sent",
        ModelRequest {
            params: Prompt {
                prompt: "full prompt",
                authorization: "secret",
            },
        },
    );
    record(
        &trace,
        "session-a",
        "model.sent",
        ModelRequest {
            params: ConfiguredModel {
                config: ModelConfig {
                    mcp_servers: [(
                        "fixture",
                        ServerCredentials {
                            env: [("CUSTOM_NAME", "credential-value")].into(),
                            http_headers: [("X-Custom", "header-value")].into(),
                        },
                    )]
                    .into(),
                },
            },
        },
    );
    record(
        &trace,
        "session-b",
        "model.received",
        ModelText {
            text: "other conversation",
        },
    );
    trace.flush().unwrap();
    let contents = std::fs::read_to_string(trace.session_status("session-a").path).unwrap();
    assert!(!contents.contains("full prompt"));
    assert!(!contents.contains("params"));
    assert!(!contents.contains("secret"));
    assert!(!contents.contains("credential-value") && !contents.contains("header-value"));
    assert!(!contents.contains("other conversation"));
    trace.configure(LogLevel::None).unwrap();
    record(
        &trace,
        "session-a",
        "model.sent",
        ModelText { text: "disabled" },
    );
    assert_eq!(
        contents,
        std::fs::read_to_string(trace.session_status("session-a").path).unwrap()
    );
    drop(trace);
    let reopened = open(directory.path()).unwrap();
    assert_eq!(
        reopened.configure_default(LogLevel::Info).unwrap().level,
        LogLevel::None
    );
}

/// Surface malformed logging settings when opening the next session.
#[test]
fn malformed_logging_settings_are_rejected() {
    let directory = tempdir().unwrap();
    open(directory.path())
        .unwrap()
        .configure(LogLevel::None)
        .unwrap();
    forge_harness_storage::preferences::open(directory.path())
        .unwrap()
        .execute(
            "UPDATE host_preference SET payload=?1 WHERE name='logging'",
            [r#""unsupported""#],
        )
        .unwrap();
    let error = open(directory.path()).err().unwrap();
    assert!(error.to_string().contains("logging"), "{error}");
}
