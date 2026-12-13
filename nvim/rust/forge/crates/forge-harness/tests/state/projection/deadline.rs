use anyhow::Result;
use forge_plan::{
    diagnostics::PlanTrace,
    resolution_deadline::{LIMIT, ResolutionDeadline, ResolutionTimeout},
    submission_trace::{SubmissionLog, measure, observe},
};
use std::{
    sync::{Arc, Mutex},
    time::Duration,
};

#[derive(serde::Deserialize)]
struct SubmissionStage {
    plan_id: String,
    operation_id: String,
    stage_item: Option<String>,
    status: String,
    remaining_ms: f64,
    duration_ms: f64,
}

#[derive(Default)]
struct Stages(Mutex<Vec<SubmissionStage>>);

impl PlanTrace for Stages {
    fn is_enabled(&self) -> bool {
        true
    }

    fn record_ref(&self, session: &str, event: &str, payload: &serde_json::Value) {
        assert_eq!(session, "session");
        if event == "plan.submit.stage" {
            self.0
                .lock()
                .unwrap()
                .push(serde::Deserialize::deserialize(payload).expect("submission stage"));
        }
    }
}

/// A hand-off transfers only the unused budget. Its deadline must also close
/// the interrupted stage under the same operation as the worker that ran first.
#[tokio::test(start_paused = true)]
async fn submission_handoff_preserves_the_remaining_budget_and_records_the_interrupted_stage()
-> Result<()> {
    let tool = ResolutionDeadline::new(LIMIT);
    tokio::time::advance(LIMIT - Duration::from_secs(3)).await;
    let remaining = tool.remaining()?;
    tokio::time::advance(Duration::from_secs(20)).await;
    let deadline = ResolutionDeadline::new(remaining);
    let stages = Arc::new(Stages::default());
    let log = SubmissionLog::new(stages.clone(), "session", "plan");
    SubmissionLog::scope(Some(log), Some("call"), deadline, async {
        deadline
            .process(|| measure("parse", Some("src/lib.rs"), || Ok(())))
            .await?;
        let pending = std::future::pending::<Result<()>>();
        let error = deadline
            .wait(observe("adapter", Some("rust-test"), pending))
            .await
            .unwrap_err();
        assert!(error.is::<ResolutionTimeout>());
        Ok::<_, anyhow::Error>(())
    })
    .await?;
    let stages = stages.0.lock().unwrap();
    assert_eq!(stages.len(), 4);
    assert!(
        stages
            .iter()
            .all(|row| row.operation_id == "call" && row.plan_id == "plan")
    );
    assert_eq!(stages[0].stage_item.as_deref(), Some("src/lib.rs"));
    assert_eq!(stages[1].status, "completed");
    assert_eq!(stages[2].status, "started");
    assert_eq!(stages[3].stage_item.as_deref(), Some("rust-test"));
    assert_eq!(stages[3].status, "interrupted");
    assert_eq!(stages[3].remaining_ms, 0.0);
    assert_eq!(stages[3].duration_ms, 3000.0);
    Ok(())
}
