use {
  forge_trace::{LogLevel, TraceResult, TraceStorage, TraceStore},
  serde::Deserialize,
  std::{
    path::{Path, PathBuf},
    sync::Arc,
  },
  tempfile::tempdir,
};

#[derive(Deserialize)]
struct Record<T> {
  event: String,
  payload: T,
}

#[derive(Deserialize)]
struct DeferredCheck {
  run_id: String,
  exchange_id: String,
  input_id: String,
  submission_id: String,
  deferral: String,
  route: String,
  complete: bool,
}

struct Storage(Arc<PathBuf>);

impl Storage {
  fn new(root: &Path) -> Self {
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

fn session_log(trace: &TraceStore) -> String {
  trace.flush().unwrap();
  std::fs::read_to_string(trace.session_status("session").path).unwrap()
}

#[test]
fn unavailable_aggregate_trace_preserves_session_detail() {
  let directory = tempdir().unwrap();
  std::fs::create_dir(directory.path().join("harness-trace.jsonl")).unwrap();
  let trace = open(directory.path()).unwrap();
  tracing::dispatcher::with_default(&trace.dispatch(), || {
    tracing::warn!(target: "forge::test", session_id = "session", event_name = "scan.delayed");
  });

  assert!(trace.flush().is_err());
  let path = trace.session_status("session").path;
  let detail = std::fs::read_to_string(path).unwrap();
  assert!(detail.contains("scan.delayed"));
  trace.close().unwrap();
}

#[test]
fn trace_preference_applies_when_its_diagnostic_write_fails() {
  let directory = tempdir().unwrap();
  let trace = open(directory.path()).unwrap();
  std::fs::File::create(directory.path().join("logs")).unwrap();

  assert_eq!(trace.configure(LogLevel::Trace).unwrap().level, LogLevel::Trace);
  assert!(trace.flush().is_err());
  trace.close().unwrap();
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
  tracing::dispatcher::with_default(&second.dispatch(), || {
    tracing::trace!(target: "forge::test", session_id = "session", event_name = "after.close");
  });
  let path = second.session_status("session").path;
  second.close().unwrap();
  assert!(lease.upgrade().is_none());
  assert!(
    std::fs::read_to_string(path)
      .unwrap()
      .contains("after.close")
  );
}

/// Preserve check delivery correlation at Info while excluding diagnostic and
/// prompt bodies.
#[test]
fn deferred_check_logs_keep_ids_and_omit_contents() {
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
  let contents = session_log(&trace);
  let Record { event, payload }: Record<DeferredCheck> =
    serde_json::from_str(contents.trim()).unwrap();
  assert_eq!(event, "check_result.deferred");
  assert_eq!(payload.run_id, "run");
  assert_eq!(payload.exchange_id, "exchange");
  assert_eq!(payload.input_id, "input");
  assert_eq!(payload.submission_id, "submission");
  assert_eq!(payload.deferral, "ProviderBusy");
  assert_eq!(payload.route, "Steering");
  assert!(payload.complete);
  assert!(!contents.contains("private"));
}

/// Dependency messages can contain raw protocol frames even when a field looks
/// diagnostic.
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
  let contents = session_log(&trace);
  assert!(contents.contains("agent_client_protocol::jsonrpc"));
  assert!(contents.contains("session/new"));
  assert!(contents.contains("Forge normalized diagnostic"));
  assert!(!contents.contains("private native"));
}

fn emit_request_events() {
  struct PrivatePayload;
  impl std::fmt::Debug for PrivatePayload {
    /// Reject accidental formatting of native request or response bodies.
    fn fmt(&self, _formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
      panic!("native payload fields must not be formatted");
    }
  }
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
        cause = "upstream closed", message = "transfer interrupted",
        error = "connection failed: Authorization=Bearer private-credential; github_pat_privatevalue");
}

#[derive(Deserialize)]
struct EventMetadata {
  level: String,
}

#[derive(Deserialize)]
struct RequestFailure {
  request_id: u64,
  method: String,
  error: String,
  span_path: Vec<Span>,
}

#[derive(Deserialize)]
struct Span {
  name: String,
}

fn assert_redacted_failure(record: &str) {
  let Record { payload, .. } = serde_json::from_str::<Record<RequestFailure>>(record).unwrap();
  assert_eq!(payload.request_id, 17);
  assert_eq!(payload.method, "session.active.prompt.submit");
  assert!(payload.error.contains("connection failed"));
  assert_eq!(payload.span_path[0].name, "ipc");

  let inspected: forge_trace::InspectionRecord = serde_json::from_str(record).unwrap();
  let public = serde_json::to_string(&inspected).unwrap();
  assert!(public.contains(&payload.error));
  assert!(public.contains("upstream closed"));
  assert!(public.contains("transfer interrupted"));
  assert!(!public.contains("span_path"));
}

/// Filter the same callsites dynamically while retaining error correlation
/// below Info.
#[test]
fn logging_levels_filter_events_and_preserve_redacted_span_context() {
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
    tracing::dispatcher::with_default(&dispatch, emit_request_events);
    let contents = session_log(&trace);
    let records = contents.lines().collect::<Vec<_>>();
    assert_eq!(
      records
        .iter()
        .map(|record| {
          let event: Record<EventMetadata> = serde_json::from_str(record).unwrap();
          assert_eq!(event.payload.level, event.event);
          event.event
        })
        .collect::<Vec<_>>(),
      expected
    );
    assert!(!contents.contains("private"), "{contents}");
    if let Some(record) = records.last() {
      assert_redacted_failure(record);
    }
  }
}

/// Preserve the complete failure across inspection while excluding the
/// successful reply.
#[test]
fn provider_results_expose_redacted_errors_without_reply_bodies() {
  let directory = tempdir().unwrap();
  let trace = open(directory.path()).unwrap();
  trace.configure(LogLevel::Trace).unwrap();
  let detail = "missing sector ".repeat(40);
  tracing::dispatcher::with_default(&trace.dispatch(), || {
    tracing::trace!(target: "forge::result", session_id = "session",
            event_name = "reply", return = ?"private response");
    tracing::trace!(target: "forge::result", session_id = "session",
            event_name = "reply", error = %format!("{detail}token=private-value"));
  });
  let contents = session_log(&trace);
  assert!(!contents.contains("private"));
  let records = contents
    .lines()
    .map(|line| {
      let record: forge_trace::InspectionRecord = serde_json::from_str(line).unwrap();
      serde_json::to_value(record).unwrap()
    })
    .collect::<Vec<_>>();
  assert_eq!(records[0]["payload"]["succeeded"], true);
  assert_eq!(records[1]["payload"]["succeeded"], false);
  assert_eq!(records[1]["payload"]["error"], format!("{detail}[REDACTED]"));
}

/// Keep concurrent coarse events instead of treating ordinary producer
/// contention as lost diagnostics.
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
  let contents = session_log(&trace);
  assert_eq!(contents.lines().count(), 32);
  assert_eq!(trace.status().rejected_record_count, 0);
}

/// Keep logical operation identity across async suspension without entering a
/// span across await.
#[tokio::test]
async fn logging_preserves_async_span_context() {
  use tracing::{Instrument, instrument::WithSubscriber};
  let directory = tempdir().unwrap();
  let trace = open(directory.path()).unwrap();
  let span = tracing::dispatcher::with_default(&trace.dispatch(), || {
    tracing::info_span!("provider", session_id = "session", operation_id = "operation")
  });
  async {
        tokio::task::yield_now().await;
        tracing::error!(target: "forge::test", event_name = "provider.failure", error = "socket closed");
    }.instrument(span).with_subscriber(trace.dispatch()).await;
  let contents = session_log(&trace);
  #[derive(Deserialize)]
  struct OperationFailure {
    operation_id: String,
    error: String,
  }
  let Record { payload, .. }: Record<OperationFailure> =
    serde_json::from_str(contents.trim()).unwrap();
  assert_eq!(payload.operation_id, "operation");
  assert_eq!(payload.error, "socket closed");
}

#[tokio::test]
async fn queued_response_keeps_request_timing_and_session() {
  use tracing::instrument::WithSubscriber;

  let directory = tempdir().unwrap();
  let trace = open(directory.path()).unwrap();
  let request = tracing::dispatcher::with_default(&trace.dispatch(), || {
    tracing::info_span!(target: "forge::record", "ipc.request", request_id = 17,
      method = "catalog.lookup", session_id = "session", prompt = "private lookup")
  });
  tokio::spawn(
    async move {
      tracing::info!(target: "forge::record", parent: &request, event_name = "ipc.response");
      tracing::info!(target: "forge::record", parent: &request, event_name = "catalog.queued");
    }
    .with_subscriber(trace.dispatch()),
  )
  .await
  .unwrap();

  let contents = session_log(&trace);
  assert!(!contents.contains("private lookup"));
  let records: Vec<Record<serde_json::Value>> = contents
    .lines()
    .map(|line| serde_json::from_str(line).unwrap())
    .collect();
  assert_eq!(records.len(), 2);
  assert_eq!(records[0].event, "ipc.response");
  assert_eq!(records[0].payload["request_id"], 17);
  assert_eq!(records[0].payload["method"], "catalog.lookup");
  assert!(records[0].payload["elapsed_ms"].is_u64());
  assert_eq!(records[1].event, "catalog.queued");
  assert!(records[1].payload.get("elapsed_ms").is_none());
}
