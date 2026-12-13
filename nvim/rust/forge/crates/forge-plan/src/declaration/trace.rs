use serde_json::{Value, json};
use std::sync::Arc;
use std::time::Instant;

#[derive(Clone)]
/// Correlates opt-in declaration jump timings with one review input.
pub struct DeclarationTrace {
    store: Arc<dyn crate::diagnostics::PlanTrace>,
    session: Arc<str>,
    identity: Value,
}

impl DeclarationTrace {
    /// Capture identity only when the existing Harness log is enabled.
    pub fn new(
        store: Arc<dyn crate::diagnostics::PlanTrace>,
        session: &str,
        identity: Value,
    ) -> Option<Self> {
        store.is_enabled().then(|| Self {
            store,
            session: session.into(),
            identity,
        })
    }

    /// Emit a start record so an unfinished lookup still identifies its active phase.
    pub fn stage(&self, phase: &str, baseline: Option<bool>) -> DeclarationStage {
        let mut payload = self.identity.clone();
        payload["phase"] = json!(phase);
        payload["status"] = json!("started");
        if let Some(baseline) = baseline {
            payload["side"] = json!(if baseline { "baseline" } else { "proposed" });
        }
        self.store
            .record_ref(&self.session, "declaration.jump", &payload);
        DeclarationStage {
            store: Arc::clone(&self.store),
            session: Arc::clone(&self.session),
            payload,
            started: Instant::now(),
            completed: false,
        }
    }
}

/// Retains an interrupted phase's elapsed time on errors or cancellation.
pub struct DeclarationStage {
    store: Arc<dyn crate::diagnostics::PlanTrace>,
    session: Arc<str>,
    payload: Value,
    started: Instant,
    completed: bool,
}

impl DeclarationStage {
    /// Append bounded work counts and the outcome without recording source contents.
    pub fn complete(mut self, details: Value) {
        if let Value::Object(details) = details {
            self.payload.as_object_mut().unwrap().extend(details);
        }
        self.payload["status"] = json!("completed");
        self.completed = true;
    }
}

impl Drop for DeclarationStage {
    fn drop(&mut self) {
        if !self.completed {
            self.payload["status"] = json!("interrupted");
        }
        self.payload["duration_ms"] = json!(self.started.elapsed().as_secs_f64() * 1000.0);
        self.store
            .record_ref(&self.session, "declaration.jump", &self.payload);
    }
}
