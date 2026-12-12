//! Attribute submission latency to processing stages without recording authored content.

use super::resolution_deadline::ResolutionDeadline;
use crate::trace::TraceStore;
use serde_json::json;
use std::{future::Future, sync::Arc};
use tokio::time::Instant;

tokio::task_local! {
    static ATTEMPT: Attempt;
}

/// Bind diagnostics to the broker's plan and session, independently of tool arguments.
#[derive(Clone)]
pub(crate) struct SubmissionLog {
    store: Arc<TraceStore>,
    session: String,
    plan: String,
}

impl SubmissionLog {
    /// Select the session log for a plan's automatic processing.
    pub(crate) fn new(store: Arc<TraceStore>, session: &str, plan: &str) -> Self {
        Self {
            store,
            session: session.into(),
            plan: plan.into(),
        }
    }

    /// Correlate stage records across awaits without holding a thread-local subscriber open.
    pub(crate) async fn scope<T>(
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
pub(super) fn worker<T>(work: impl FnOnce() -> T) -> impl FnOnce() -> T {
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

    fn record(&self, status: &str) {
        let attempt = &self.attempt;
        attempt.log.store.record_ref(&attempt.log.session, "plan.submit.stage", &json!({
            "plan_id": attempt.log.plan, "operation_id": attempt.id, "phase": self.phase,
            "stage_item": self.item, "status": status,
            "duration_ms": self.started.elapsed().as_secs_f64() * 1000.0,
            "remaining_ms": attempt.deadline.remaining().unwrap_or_default().as_secs_f64() * 1000.0,
        }));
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
pub(crate) fn measure<T, E>(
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
pub(crate) async fn observe<T, E>(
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

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{plan::resolution_deadline::LIMIT, trace::LogLevel};
    use anyhow::Result;

    #[tokio::test(start_paused = true)]
    async fn submission_trace_retains_worker_and_interrupted_stage_at_deadline() -> Result<()> {
        let root = tempfile::tempdir()?;
        let store = Arc::new(TraceStore::open(root.path())?);
        store.configure(LogLevel::Trace)?;
        let deadline = ResolutionDeadline::new(LIMIT);
        let log = SubmissionLog::new(store.clone(), "session", "plan");
        SubmissionLog::scope(Some(log), Some("call"), deadline, async {
            deadline
                .process(|| measure("parse", Some("src/lib.rs"), || Ok(())))
                .await?;
            let pending = std::future::pending::<Result<()>>();
            assert!(
                deadline
                    .wait(observe("adapter", Some("rust-test"), pending))
                    .await
                    .is_err()
            );
            Ok::<_, anyhow::Error>(())
        })
        .await?;
        store.flush()?;
        let text = std::fs::read_to_string(store.session_status("session").path)?;
        let stages: Vec<_> = text
            .lines()
            .map(serde_json::from_str::<serde_json::Value>)
            .collect::<Result<_, _>>()?;
        let stages: Vec<_> = stages
            .iter()
            .filter(|row| row["event"] == "plan.submit.stage")
            .map(crate::trace::inspection_record)
            .collect();
        assert_eq!(stages.len(), 4);
        assert!(
            stages
                .iter()
                .all(|row| row["payload"]["operation_id"] == "call"
                    && row["payload"]["plan_id"] == "plan")
        );
        assert_eq!(stages[0]["payload"]["stage_item"], "src/lib.rs");
        assert_eq!(stages[1]["payload"]["status"], "completed");
        assert_eq!(stages[2]["payload"]["status"], "started");
        assert_eq!(stages[3]["payload"]["stage_item"], "rust-test");
        assert_eq!(stages[3]["payload"]["status"], "interrupted");
        assert_eq!(stages[3]["payload"]["remaining_ms"], 0.0);
        assert_eq!(
            stages[3]["payload"]["duration_ms"],
            LIMIT.as_secs_f64() * 1000.0
        );
        Ok(())
    }
}
