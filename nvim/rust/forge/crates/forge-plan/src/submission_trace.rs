//! Attribute submission latency to processing stages without recording authored content.

use super::resolution_deadline::ResolutionDeadline;

use std::{future::Future, sync::Arc};
use tokio::time::Instant;

tokio::task_local! {
    static ATTEMPT: Attempt;
}

/// A stage observation contains timings and identifiers only.
#[derive(serde::Serialize)]
pub struct SubmissionStage {
    pub plan_id: String,
    pub operation_id: String,
    pub phase: &'static str,
    pub stage_item: Option<String>,
    pub status: &'static str,
    pub duration_ms: f64,
    pub remaining_ms: f64,
}

/// Receive submission timings without exposing the trace writer or its storage format.
pub trait SubmissionObserver: Send + Sync {
    fn is_enabled(&self) -> bool;
    fn observe(&self, session: &str, stage: SubmissionStage);
}

impl SubmissionObserver for forge_trace::TraceStore {
    fn is_enabled(&self) -> bool {
        forge_trace::TraceStore::is_enabled(self)
    }
    fn observe(&self, session: &str, stage: SubmissionStage) {
        self.record(session, "plan.submit.stage", stage);
    }
}

/// Bind diagnostics to the broker's plan and session, independently of tool arguments.
#[derive(Clone)]
pub struct SubmissionLog {
    store: Arc<dyn SubmissionObserver>,
    session: String,
    plan: String,
}

impl SubmissionLog {
    /// Select the session log for a plan's automatic processing.
    pub fn new(store: Arc<dyn SubmissionObserver>, session: &str, plan: &str) -> Self {
        Self {
            store,
            session: session.into(),
            plan: plan.into(),
        }
    }

    /// Correlate stage records across awaits without holding a thread-local subscriber open.
    pub async fn scope<T>(
        log: Option<Self>,
        call: Option<&str>,
        deadline: ResolutionDeadline,
        work: impl Future<Output = T>,
    ) -> T {
        let Some(log) = log.filter(|log| log.store.is_enabled()) else {
            return work.await;
        };
        let attempt = Attempt {
            log,
            id: call.map_or_else(|| uuid::Uuid::new_v4().to_string(), str::to_owned),
            deadline,
        };
        ATTEMPT.scope(attempt, work).await
    }
}

#[derive(Clone)]
struct Attempt {
    log: SubmissionLog,
    id: String,
    deadline: ResolutionDeadline,
}

/// Carry the submitting task's trace identity onto its blocking worker.
pub fn worker<T>(work: impl FnOnce() -> T) -> impl FnOnce() -> T {
    let work = super::analysis::worker(work);
    let attempt = ATTEMPT.try_with(Clone::clone).ok();
    move || match attempt {
        Some(attempt) => ATTEMPT.sync_scope(attempt, work),
        None => work(),
    }
}

struct Stage<'item> {
    attempt: Attempt,
    phase: &'static str,
    item: Option<&'item str>,
    started: Instant,
    status: &'static str,
}

impl<'item> Stage<'item> {
    fn start(phase: &'static str, item: Option<&'item str>) -> Option<Self> {
        ATTEMPT
            .try_with(|attempt| {
                let stage = Self {
                    attempt: attempt.clone(),
                    phase,
                    item,
                    started: Instant::now(),
                    status: "interrupted",
                };
                stage.record("started");
                stage
            })
            .ok()
    }

    fn record(&self, status: &'static str) {
        let attempt = &self.attempt;
        attempt.log.store.observe(
            &attempt.log.session,
            SubmissionStage {
                plan_id: attempt.log.plan.clone(),
                operation_id: attempt.id.clone(),
                phase: self.phase,
                stage_item: self.item.map(str::to_owned),
                status,
                duration_ms: self.started.elapsed().as_secs_f64() * 1000.0,
                remaining_ms: attempt
                    .deadline
                    .remaining()
                    .unwrap_or_default()
                    .as_secs_f64()
                    * 1000.0,
            },
        );
    }

    fn finish<T, E>(&mut self, result: &Result<T, E>) {
        self.status = if result.is_ok() {
            "completed"
        } else {
            "failed"
        };
    }
}

impl Drop for Stage<'_> {
    fn drop(&mut self) {
        self.record(self.status);
    }
}

/// Time synchronous work and preserve its original result or unwind.
pub fn measure<T, E>(
    phase: &'static str,
    item: Option<&str>,
    work: impl FnOnce() -> Result<T, E>,
) -> Result<T, E> {
    let mut stage = Stage::start(phase, item);
    let result = work();
    if let Some(stage) = &mut stage {
        stage.finish(&result);
    }
    result
}

/// Time async work, including cancellation before the future supplies a result.
pub async fn observe<T, E>(
    phase: &'static str,
    item: Option<&str>,
    work: impl Future<Output = Result<T, E>>,
) -> Result<T, E> {
    let mut stage = Stage::start(phase, item);
    let result = work.await;
    if let Some(stage) = &mut stage {
        stage.finish(&result);
    }
    result
}
