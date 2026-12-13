//! The parent's native turn can finish while a child still owns work.
use super::*;

async fn delegate(
    client: &mut Client<'_>,
    root: &tempfile::TempDir,
    session: &str,
) -> Result<ChildPrompt> {
    let (_registration, mut arrivals) = hold_children(root);
    client.mock(session, json!({"operation":"script","script":{"steps":[
        {"kind":"tool_call","name":"agent_spawn","arguments":{"profile":"worker","text":"Inspect the sources"}},
        {"kind":"message","content":"response","text":"Waiting for the child"}
    ],"terminal":"completed"}})).await?;
    client
        .submit(session, "delegate", "Delegate an inspection")
        .await?;
    let child = arrivals.recv().await.context("child never started")?;
    tokio::time::sleep(Duration::from_secs(1)).await;
    Ok(child)
}

#[tokio::test(start_paused = true)]
async fn parent_settings_preserve_the_running_child_and_resume_with_its_result() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (id, store) = open(&mut client, &root, 2).await?;
    let child = delegate(&mut client, &root, &id).await?;
    client
        .call(
            Some(&id),
            "session.active.configure",
            json!({"subagent_tools":false}),
        )
        .await?;
    let change = client.call(
        Some(&id),
        "session.active.configure",
        json!({"effort":"high"}),
    );
    let release = async {
        tokio::time::sleep(Duration::from_secs(1)).await;
        assert!(store.list_agent_task(&id)?[0].completed_at_ms.is_none());
        child.release().await
    };
    tokio::try_join!(change, release)?;
    let exchanges = settled(&store, &id, 1).await?;
    assert_eq!(exchanges[0].state(), ExchangeState::Complete);
    assert!(exchanges[0].turn.len() >= 2, "parent never resumed");
    let children = wait_for_children(&store, &id, 1).await?;
    assert!(children[0].parent_reported && children[0].cancelled_by.is_none());
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test(start_paused = true)]
async fn stopping_a_parent_waiting_for_its_child_releases_the_conversation() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (id, store) = open(&mut client, &root, 2).await?;
    let _child = delegate(&mut client, &root, &id).await?;
    client
        .call(Some(&id), "session.active.turn.cancel", json!({}))
        .await?;
    client.submit(&id, "after", "Continue after Stop").await?;
    let exchanges = settled(&store, &id, 2).await?;
    assert_eq!(exchanges[0].state(), ExchangeState::Cancelled);
    assert_eq!(exchanges[1].state(), ExchangeState::Complete);
    assert!(
        wait_for_children(&store, &id, 1).await?[0]
            .cancelled_by
            .is_some()
    );
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test(start_paused = true)]
async fn editor_exit_during_child_work_reopens_a_cancelled_parent() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (id, store) = open(&mut client, &root, 2).await?;
    let _child = delegate(&mut client, &root, &id).await?;
    drop(store);
    host.sessions.shutdown(Duration::from_secs(5)).await?;
    let replacement = service();
    let mut options = super::super::initialize(&root)?;
    options.session_id = Some(id.clone());
    replacement
        .open_session(1, options)
        .await?
        .result()
        .context("could not reopen session")?;
    let history = Client::new(&replacement)
        .call(Some(&id), "session.exchange.list", json!({}))
        .await?;
    assert_eq!(history[0]["state"], "cancelled", "{history}");
    replacement.sessions.shutdown(Duration::from_secs(5)).await
}
