use std::sync::Arc;
use std::time::Instant;

/// Identify the document position that initiated a declaration jump.
#[derive(Clone, serde::Serialize)]
pub struct DeclarationInput {
    pub document: String,
    pub view: String,
    pub sequence: u64,
    pub revision: u64,
    pub block: String,
    pub row: usize,
    pub column: usize,
}

#[derive(Clone)]
/// Correlates opt-in declaration jump timings with one review input.
pub struct DeclarationTrace {
    store: Arc<dyn crate::diagnostics::PlanTrace>,
    session: Arc<str>,
    identity: DeclarationInput,
}

impl DeclarationTrace {
    /// Capture identity only when the existing Harness log is enabled.
    pub fn new(
        store: Arc<dyn crate::diagnostics::PlanTrace>,
        session: &str,
        identity: DeclarationInput,
    ) -> Option<Self> {
        store.is_enabled().then(|| Self {
            store,
            session: session.into(),
            identity,
        })
    }

    /// Emit a start record so an unfinished lookup still identifies its active phase.
    pub fn stage(&self, phase: &str, baseline: Option<bool>) -> DeclarationStage {
        let stage = DeclarationStage {
            trace: self.clone(),
            phase: phase.to_owned(),
            side: baseline.map(|baseline| if baseline { "baseline" } else { "proposed" }),
            started: Instant::now(),
            completed: false,
        };
        stage.record("started", None, ());
        stage
    }
}

/// Retains an interrupted phase's elapsed time on errors or cancellation.
pub struct DeclarationStage {
    trace: DeclarationTrace,
    phase: String,
    side: Option<&'static str>,
    started: Instant,
    completed: bool,
}

impl DeclarationStage {
    /// Append bounded work counts and the outcome without recording source contents.
    pub fn complete(mut self, details: impl serde::Serialize) {
        self.completed = true;
        self.record(
            "completed",
            Some(self.started.elapsed().as_secs_f64() * 1000.0),
            details,
        );
    }

    fn record(&self, status: &str, duration_ms: Option<f64>, details: impl serde::Serialize) {
        #[derive(serde::Serialize)]
        struct DeclarationEvent<'a, Details> {
            #[serde(flatten)]
            identity: &'a DeclarationInput,
            phase: &'a str,
            #[serde(skip_serializing_if = "Option::is_none")]
            side: Option<&'static str>,
            #[serde(flatten)]
            details: Details,
            status: &'a str,
            #[serde(skip_serializing_if = "Option::is_none")]
            duration_ms: Option<f64>,
        }
        let event = DeclarationEvent {
            identity: &self.trace.identity,
            phase: &self.phase,
            side: self.side,
            details,
            status,
            duration_ms,
        };
        if let Ok(payload) = serde_json::to_value(event) {
            self.trace
                .store
                .record_ref(&self.trace.session, "declaration.jump", &payload);
        }
    }
}

impl Drop for DeclarationStage {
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
