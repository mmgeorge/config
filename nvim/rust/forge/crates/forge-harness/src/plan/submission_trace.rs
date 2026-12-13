pub use forge_plan::submission_trace::*;
#[cfg(test)]
use {super::resolution_deadline::ResolutionDeadline, std::sync::Arc};
#[cfg(test)]
mod tests {
    use super::*;
    use crate::plan::resolution_deadline::LIMIT;
    use anyhow::Result;
    use forge_trace::LogLevel;

    #[tokio::test(start_paused = true)]
    async fn submission_trace_retains_worker_and_interrupted_stage_at_deadline() -> Result<()> {
        let root = tempfile::tempdir()?;
        let store = Arc::new(crate::trace::open(root.path())?);
        store.configure(LogLevel::Trace)?;
        let deadline = ResolutionDeadline::new(LIMIT);
        let log = SubmissionLog::new(crate::plan::diagnostics(store.clone()), "session", "plan");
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
            .map(forge_trace::inspection_record)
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
