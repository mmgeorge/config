use forge_plan::error::Result;
use forge_plan::resolution_deadline::{LIMIT, ResolutionDeadline, ResolutionTimeoutError};

/// A timed-out read-only worker observes the same deadline before returning its result.
#[tokio::test(start_paused = true)]
async fn expired_worker_cannot_supply_a_result_to_commit() -> Result<()> {
    let deadline = ResolutionDeadline::new(LIMIT);
    let (started, ready) = tokio::sync::oneshot::channel();
    let (release, resume) = std::sync::mpsc::channel();
    let (stopped, worker_result) = tokio::sync::oneshot::channel();
    let processing = tokio::spawn(deadline.process(move || {
        let _ = started.send(());
        resume.recv()?;
        let expired = ResolutionDeadline::check();
        let _ = stopped.send(expired.is_err());
        expired
    }));
    ready.await?;
    tokio::time::advance(LIMIT).await;
    let result = processing.await?;
    release.send(())?;
    assert!(matches!(
        result.unwrap_err().kind(),
        forge_plan::PlanError::Timeout(ResolutionTimeoutError)
    ));
    assert!(worker_result.await?);
    Ok(())
}
