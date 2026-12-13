//! The parent's native turn can finish while a child still owns work.
use super::*;
use forge_harness::protocol::configuration::ConfigureSession;
use forge_test::provider::step::{response, tool};

async fn delegate(test: &mut Test) -> Result<ChildPrompt> {
    let mut arrivals = test.providers.hold_children();
    test.provider()
        .turn([
            tool(
                "agent_spawn",
                serde_json::to_value(worker("Inspect the sources"))?,
            ),
            response("Waiting for the child"),
        ])
        .await?;
    test.client
        .submit(&test.session, "delegate", "Delegate an inspection")
        .await?;
    let child = arrivals.recv().await.context("child never started")?;
    tokio::time::sleep(Duration::from_secs(1)).await;
    Ok(child)
}

#[tokio::test(start_paused = true)]
async fn parent_settings_preserve_the_running_child_and_resume_with_its_result() -> Result<()> {
    let mut test = open(Test::new(), 2).await?;
    let child = delegate(&mut test).await?;
    test.client
        .rpc(
            Some(&test.session),
            ConfigureSession::default().subagent_tools(false),
        )
        .await?;
    let change = test.client.rpc(
        Some(&test.session),
        ConfigureSession::default().effort("high")?,
    );
    let release = async {
        tokio::time::sleep(Duration::from_secs(1)).await;
        assert!(
            test.store.list_agent_task(&test.session)?[0]
                .completed_at_ms
                .is_none()
        );
        child.release().await?;
        Ok::<_, anyhow::Error>(())
    };
    tokio::try_join!(change, release)?;
    let exchanges = settled(&test.store, &test.session, 1).await?;
    assert_eq!(exchanges[0].state(), ExchangeState::Complete);
    assert!(exchanges[0].turn.len() >= 2, "parent never resumed");
    let children = wait_for_children(&test.store, &test.session, 1).await?;
    assert!(children[0].parent_reported && children[0].cancelled_by.is_none());
    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn stopping_a_parent_waiting_for_its_child_releases_the_conversation() -> Result<()> {
    let mut test = open(Test::new(), 2).await?;
    let _child = delegate(&mut test).await?;
    test.client.cancel_turn(&test.session).await?;
    test.client
        .submit(&test.session, "after", "Continue after Stop")
        .await?;
    let exchanges = settled(&test.store, &test.session, 2).await?;
    assert_eq!(exchanges[0].state(), ExchangeState::Cancelled);
    assert_eq!(exchanges[1].state(), ExchangeState::Complete);
    assert!(
        wait_for_children(&test.store, &test.session, 1).await?[0]
            .cancelled_by
            .is_some()
    );
    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn editor_exit_during_child_work_reopens_a_cancelled_parent() -> Result<()> {
    let mut test = open(Test::new(), 2).await?;
    let _child = delegate(&mut test).await?;
    let id = test.session.clone();
    let state = test.state.clone();
    test.shutdown().await?;
    let replacement = service();
    let mut options = super::super::initialize(&state)?;
    options.session_id = Some(id.clone());
    replacement
        .open_session(1, options)
        .await?
        .result()
        .context("could not reopen session")?;
    let history = Client::new(&replacement)
        .rpc(
            Some(&id),
            forge_harness::protocol::history::ListExchanges {},
        )
        .await?;
    assert_eq!(
        history[0].state,
        forge_harness::exchange::ExchangeState::Cancelled
    );
    replacement.sessions.shutdown(Duration::from_secs(5)).await
}
