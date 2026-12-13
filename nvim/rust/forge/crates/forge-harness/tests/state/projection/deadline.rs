use anyhow::Result;
use forge_plan::resolution_deadline::{LIMIT, ResolutionDeadline, ResolutionTimeout};
use std::time::Duration;

/// Charge the worker only for the processing budget left after the tool hands off.
#[tokio::test(start_paused = true)]
async fn submission_handoff_preserves_the_remaining_budget() -> Result<()> {
    let tool = ResolutionDeadline::new(LIMIT);
    tokio::time::advance(LIMIT - Duration::from_secs(3)).await;
    let remaining = tool.remaining()?;
    tokio::time::advance(Duration::from_secs(20)).await;
    let deadline = ResolutionDeadline::new(remaining);
    assert_eq!(deadline.remaining()?, Duration::from_secs(3));
    deadline.process(ResolutionDeadline::check).await?;
    let error = deadline
        .wait(std::future::pending::<Result<()>>())
        .await
        .unwrap_err();
    assert!(error.is::<ResolutionTimeout>());
    assert!(deadline.remaining().unwrap_err().is::<ResolutionTimeout>());
    Ok(())
}
