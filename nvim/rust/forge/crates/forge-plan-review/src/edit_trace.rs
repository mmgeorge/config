use anyhow::Result;
use forge_plan::diagnostics::PlanTrace;
use std::sync::Arc;
use std::time::Instant;

#[derive(Clone)]
/// Correlates review-edit latency without recording plan or comment contents.
pub struct PlanEditTrace {
    store: Arc<dyn PlanTrace>,
    session: Arc<str>,
    identity: Arc<EditIdentity>,
    enabled: bool,
}

#[derive(serde::Serialize)]
struct EditIdentity {
    method: String,
    #[serde(flatten)]
    selection: EditSelection,
}

/// Correlation fields shared by editor previews and owner-side edits.
#[derive(Default, serde::Deserialize, serde::Serialize)]
pub struct EditSelection {
    pub operation_id: Option<String>,
    pub plan_id: Option<String>,
    pub document: Option<String>,
    #[serde(rename(deserialize = "expected_version"))]
    pub revision: Option<u64>,
}

impl PlanEditTrace {
    /// Shares an operation identity across the UI, service, and persistence stages.
    pub fn new(
        store: Arc<dyn PlanTrace>,
        session: &str,
        method: &str,
        selection: EditSelection,
    ) -> Self {
        let enabled = store.is_enabled();
        Self {
            store,
            session: session.into(),
            identity: Arc::new(EditIdentity {
                method: method.into(),
                selection,
            }),
            enabled,
        }
    }

    /// Records an unfinished stage even when its caller returns early or is cancelled.
    pub fn stage(&self, phase: &str) -> PlanEditStage {
        let stage = PlanEditStage {
            trace: self.clone(),
            phase: phase.into(),
            started: Instant::now(),
            completed: false,
        };
        stage.record("started", None, ());
        stage
    }
}

/// Measures enabled synchronous work without changing its success or failure result.
pub fn measure<T>(
    trace: Option<&PlanEditTrace>,
    phase: &str,
    action: impl FnOnce() -> Result<T>,
) -> Result<T> {
    let Some(trace) = trace.filter(|trace| trace.enabled) else {
        return action();
    };
    let stage = trace.stage(phase);
    let result = action();
    stage.finish(
        if result.is_ok() {
            "completed"
        } else {
            "failed"
        },
        (),
    );
    result
}

/// Emits elapsed time when a synchronous or asynchronous review-edit stage ends.
pub struct PlanEditStage {
    trace: PlanEditTrace,
    phase: String,
    started: Instant,
    completed: bool,
}

impl PlanEditStage {
    /// Add bounded counts and mark the stage complete before its final record.
    pub fn complete(self, details: impl serde::Serialize) {
        self.finish("completed", details);
    }

    fn finish(mut self, status: &str, details: impl serde::Serialize) {
        self.completed = true;
        self.record(
            status,
            Some(self.started.elapsed().as_secs_f64() * 1000.0),
            details,
        );
    }

    fn record(&self, status: &str, duration_ms: Option<f64>, details: impl serde::Serialize) {
        if !self.trace.enabled {
            return;
        }
        #[derive(serde::Serialize)]
        struct EditEvent<'a, Details> {
            #[serde(flatten)]
            identity: &'a EditIdentity,
            phase: &'a str,
            status: &'a str,
            #[serde(flatten)]
            details: Details,
            #[serde(skip_serializing_if = "Option::is_none")]
            duration_ms: Option<f64>,
        }
        let event = EditEvent {
            identity: &self.trace.identity,
            phase: &self.phase,
            status,
            details,
            duration_ms,
        };
        if let Ok(payload) = serde_json::to_value(event) {
            self.trace
                .store
                .record_ref(&self.trace.session, "plan.edit", &payload);
        }
    }
}

impl Drop for PlanEditStage {
    fn drop(&mut self) {
        if !self.completed {
            self.record(
                "interrupted",
                Some(self.started.elapsed().as_secs_f64() * 1000.0),
                (),
            );
        }
    }
}
