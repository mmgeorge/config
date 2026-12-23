use super::*;
use forge_harness::protocol::SessionCommand;
use forge_test::storage::WriteFailure;

#[tokio::test]
async fn rejected_goal_progress_pauses_the_goal_and_releases_the_next_prompt() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    let hold = test.client.hold(&test.session).await?;
    test.client
        .rpc(
            Some(&test.session),
            SessionCommand::goal("goal", "Fail while recording progress"),
        )
        .await?;
    test.client.wait(&test.session, &hold).await?;
    let failure = test.reject_write(WriteFailure::GoalObservation)?;
    test.client.release(&test.session, &hold).await?;
    let failed = settled(&test.store, &test.session, 1).await?.remove(0);
    failure.restore()?;
    assert_eq!(failed.state(), ExchangeState::Failed);
    loop {
        let state = test.client.state(&test.session).await?;
        if state.task_status() == Some(forge_harness::session::tasks::TaskStatus::Paused) {
            break;
        }
        tokio::task::yield_now().await;
    }
    assert_eq!(
        test.chat("Check the failure").await?.state(),
        ExchangeState::Complete
    );
    test.shutdown().await
}
