use std::path::{Path, PathBuf};
use std::sync::Arc;

use super::{LogLevel, TraceResult, TraceStorage, TraceStore};
use tempfile::tempdir;

pub(super) struct Storage(Arc<PathBuf>);

impl Storage {
    pub(super) fn new(root: &Path) -> Self {
        Self(Arc::new(root.to_owned()))
    }
}

impl TraceStorage for Storage {
    fn directory(&self) -> &Path {
        &self.0
    }

    fn saved_level(&self) -> Option<LogLevel> {
        None
    }

    fn save_level(&self, _: LogLevel) -> TraceResult<()> {
        Ok(())
    }
}

fn open(directory: &Path) -> TraceResult<TraceStore> {
    TraceStore::open(directory, |root| Ok(Storage::new(root)))
}

#[test]
fn shared_writer_initializes_once_and_drains_after_the_final_lease() {
    let directory = tempdir().unwrap();
    let storage = Storage::new(directory.path());
    let lease = Arc::downgrade(&storage.0);
    let first = TraceStore::open(directory.path(), |_| Ok(storage)).unwrap();
    let second = TraceStore::open::<Storage>(&directory.path().join("."), |_| {
        panic!("a second lease must not initialize storage")
    })
    .unwrap();
    first.configure(LogLevel::Trace).unwrap();
    assert_eq!(second.status().level, LogLevel::Trace);
    first.close().unwrap();
    assert!(lease.upgrade().is_some());
    second.record("session", "after.close", serde_json::json!({}));
    let path = second.session_status("session").path;
    second.close().unwrap();
    assert!(lease.upgrade().is_none());
    assert!(
        std::fs::read_to_string(path)
            .unwrap()
            .contains("after.close")
    );
}

/// Preserve check delivery correlation at Info while excluding diagnostic and prompt bodies.
#[test]
fn check_delivery_info_events_preserve_correlation_without_contents() {
    let directory = tempdir().unwrap();
    let trace = open(directory.path()).unwrap();
    trace.configure(LogLevel::Info).unwrap();
    tracing::dispatcher::with_default(&trace.dispatch(), || {
        tracing::info!(target: "forge::harness", event_name = "check_result.deferred",
            session_id = "session", exchange_id = "exchange", run_id = "run",
            input_id = "input", submission_id = "submission", deferral = "ProviderBusy",
            route = "Steering", state = "Queued", complete = true,
            prompt = "private prompt", diagnostic = "private diagnostic");
    });
    trace.flush().unwrap();
    let contents = std::fs::read_to_string(trace.session_status("session").path).unwrap();
    let record: serde_json::Value = serde_json::from_str(contents.trim()).unwrap();
    for (key, expected) in [
        ("run_id", "run"),
        ("exchange_id", "exchange"),
        ("input_id", "input"),
        ("submission_id", "submission"),
        ("deferral", "ProviderBusy"),
        ("route", "Steering"),
    ] {
        assert_eq!(record["payload"][key], expected);
    }
    assert_eq!(record["payload"]["complete"], true);
    assert!(!contents.contains("private"));
}

/// Dependency messages can contain raw protocol frames even when a field looks diagnostic.
#[test]
fn dependency_trace_retains_metadata_without_free_text() {
    let directory = tempdir().unwrap();
    let trace = open(directory.path()).unwrap();
    trace.configure(LogLevel::Trace).unwrap();
    tracing::dispatcher::with_default(&trace.dispatch(), || {
        let native = tracing::info_span!(target: "agent_client_protocol::jsonrpc", "native", error = "private native span");
        let _entered = native.enter();
        tracing::trace!(target: "agent_client_protocol::jsonrpc",
            session_id = "session", method = "session/new", message = "private native payload");
        tracing::warn!(target: "forge::test", session_id = "session", error = "Forge normalized diagnostic");
    });
    trace.flush().unwrap();
    let contents = std::fs::read_to_string(trace.session_status("session").path).unwrap();
    assert!(contents.contains("agent_client_protocol::jsonrpc"));
    assert!(contents.contains("session/new"));
    assert!(contents.contains("Forge normalized diagnostic"));
    assert!(!contents.contains("private native"));
}

/// Filter the same callsites dynamically while retaining error correlation below Info.
#[test]
fn logging_levels_filter_events_and_preserve_redacted_span_context() {
    struct PrivatePayload;
    impl std::fmt::Debug for PrivatePayload {
        /// Reject accidental formatting of native request or response bodies.
        fn fmt(&self, _formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
            panic!("native payload fields must not be formatted");
        }
    }
    let directory = tempdir().unwrap();
    let trace = open(directory.path()).unwrap();
    assert_eq!(trace.status().level, LogLevel::Info);
    let dispatch = trace.dispatch();
    for (level, expected) in [
        (LogLevel::None, vec![]),
        (LogLevel::Error, vec!["error"]),
        (LogLevel::Warn, vec!["warn", "error"]),
        (LogLevel::Info, vec!["info", "warn", "error"]),
        (LogLevel::Trace, vec!["trace", "info", "warn", "error"]),
    ] {
        trace.configure(level).unwrap();
        trace.clear_session("session").unwrap();
        tracing::dispatcher::with_default(&dispatch, || {
            let span = tracing::info_span!(
                "ipc",
                session_id = "session",
                request_id = 17,
                method = "session.active.prompt.submit"
            );
            let _entered = span.enter();
            tracing::trace!(target: "forge::test", event_name = "trace", prompt = "private prompt", payload = ?PrivatePayload);
            tracing::info!(target: "forge::ipc", event_name = "info", elapsed_ms = 1.5);
            tracing::warn!(target: "forge::test", event_name = "warn", token = "private token");
            tracing::error!(target: "forge::test", event_name = "error",
                error = "connection failed: Authorization=Bearer private-credential; github_pat_privatevalue");
        });
        trace.flush().unwrap();
        let contents = std::fs::read_to_string(trace.session_status("session").path).unwrap();
        let records = contents
            .lines()
            .map(|line| serde_json::from_str::<serde_json::Value>(line).unwrap())
            .collect::<Vec<_>>();
        assert_eq!(
            records
                .iter()
                .map(|record| record["event"].as_str().unwrap())
                .collect::<Vec<_>>(),
            expected
        );
        assert!(!contents.contains("private"), "{contents}");
        if let Some(record) = records.last() {
            assert_eq!(record["payload"]["request_id"], 17);
            assert_eq!(record["payload"]["method"], "session.active.prompt.submit");
            assert!(
                record["payload"]["error"]
                    .as_str()
                    .unwrap()
                    .contains("connection failed")
            );
            assert_eq!(record["payload"]["span_path"][0]["name"], "ipc");
            assert!(
                super::inspection_record(record)["payload"]
                    .get("error")
                    .is_none()
            );
        }
    }
}

/// Keep concurrent coarse events instead of treating ordinary producer contention as lost diagnostics.
#[test]
fn concurrent_info_events_survive_shared_writer_admission() {
    let directory = tempdir().unwrap();
    let trace = open(directory.path()).unwrap();
    let ready = std::sync::Barrier::new(4);
    std::thread::scope(|scope| {
        for worker_index in 0..4 {
            let dispatch = trace.dispatch();
            let ready = &ready;
            scope.spawn(move || {
                ready.wait();
                tracing::dispatcher::with_default(&dispatch, || {
                    for request_index in 0..8 {
                        tracing::info!(target: "forge::ipc", session_id = "session",
                            event_name = "ipc.completed", request_id = worker_index * 8 + request_index);
                    }
                });
            });
        }
    });
    trace.flush().unwrap();
    let contents = std::fs::read_to_string(trace.session_status("session").path).unwrap();
    assert_eq!(contents.lines().count(), 32);
    assert_eq!(trace.status().rejected_record_count, 0);
}

/// Keep logical operation identity across async suspension without entering a span across await.
#[tokio::test]
async fn logging_preserves_async_span_context() {
    use tracing::{Instrument, instrument::WithSubscriber};
    let directory = tempdir().unwrap();
    let trace = open(directory.path()).unwrap();
    let span = tracing::dispatcher::with_default(&trace.dispatch(), || {
        tracing::info_span!(
            "provider",
            session_id = "session",
            operation_id = "operation"
        )
    });
    async {
        tokio::task::yield_now().await;
        tracing::error!(target: "forge::test", event_name = "provider.failure", error = "socket closed");
    }.instrument(span).with_subscriber(trace.dispatch()).await;
    trace.flush().unwrap();
    let contents = std::fs::read_to_string(trace.session_status("session").path).unwrap();
    let record: serde_json::Value = serde_json::from_str(contents.trim()).unwrap();
    assert_eq!(record["payload"]["operation_id"], "operation");
    assert_eq!(record["payload"]["error"], "socket closed");
}
