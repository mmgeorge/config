use crate::trace::TraceStore;
use anyhow::Result;
use serde_json::{Value, json};
use std::sync::Arc;
use std::time::Instant;

#[derive(Clone)]
/// Correlates review-edit latency without recording plan or comment contents.
pub(crate) struct PlanEditTrace {
    store: Arc<TraceStore>,
    session: Arc<str>,
    identity: Value,
    enabled: bool,
}

impl PlanEditTrace {
    /// Shares an operation identity across the UI, service, and persistence stages.
    pub(crate) fn new(store: Arc<TraceStore>, session: &str, method: &str, params: &Value) -> Self {
        let enabled = store.is_enabled();
        Self {
            store,
            session: session.into(),
            identity: json!({"method":method, "operation_id":params.get("operation_id"),
                "plan_id":params.get("plan_id"), "document":params.get("document"),
                "revision":params.get("expected_version")}),
            enabled,
        }
    }

    /// Records an unfinished stage even when its caller returns early or is cancelled.
    pub(crate) fn stage(&self, phase: &str) -> PlanEditStage {
        let payload = if self.enabled {
            let mut payload = self.identity.clone();
            payload["phase"] = json!(phase);
            payload["status"] = json!("started");
            self.store.record_ref(&self.session, "plan.edit", &payload);
            payload
        } else {
            Value::Null
        };
        PlanEditStage {
            store: Arc::clone(&self.store),
            session: Arc::clone(&self.session),
            enabled: self.enabled,
            payload,
            started: Instant::now(),
            completed: false,
        }
    }
}

/// Measures enabled synchronous work without changing its success or failure result.
pub(crate) fn measure<T>(
    trace: Option<&PlanEditTrace>,
    phase: &str,
    action: impl FnOnce() -> Result<T>,
) -> Result<T> {
    let Some(trace) = trace.filter(|trace| trace.enabled) else {
        return action();
    };
    let stage = trace.stage(phase);
    let result = action();
    stage.complete(json!({"status":if result.is_ok() { "completed" } else { "failed" }}));
    result
}

/// Emits elapsed time when a synchronous or asynchronous review-edit stage ends.
pub(crate) struct PlanEditStage {
    store: Arc<TraceStore>,
    session: Arc<str>,
    enabled: bool,
    payload: Value,
    started: Instant,
    completed: bool,
}

impl PlanEditStage {
    /// Adds bounded counts and marks the stage complete before its final record.
    pub(crate) fn complete(mut self, details: Value) {
        if !self.enabled {
            return;
        }
        self.payload["status"] = json!("completed");
        if let Value::Object(details) = details {
            self.payload
                .as_object_mut()
                .unwrap()
                .extend(details);
        }
        self.completed = true;
    }
}

impl Drop for PlanEditStage {
    fn drop(&mut self) {
        if !self.enabled {
            return;
        }
        if !self.completed {
            self.payload["status"] = json!("interrupted");
        }
        self.payload["duration_ms"] = json!(self.started.elapsed().as_secs_f64() * 1000.0);
        self.store
            .record_ref(&self.session, "plan.edit", &self.payload);
    }
}
