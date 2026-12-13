//! Session ownership, empty fork boundaries, and rollback through the public service.
use super::{Client, initialize, service, settled};
use anyhow::{Context, Result};
use forge_harness::{
    exchange::{ExchangeState, HistoryDisposition},
    session::SessionStore,
};
use serde_json::json;
use std::time::Duration;

#[tokio::test]
async fn startup_and_resume_keep_the_session_already_opened_by_services() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let earlier = service();
    let opened = earlier.open_session(1, initialize(&fixture)?).await?;
    let session = opened.result().context("first open failed")?["session"]["id"]
        .as_str()
        .context("missing session")?;
    earlier.sessions.shutdown(Duration::from_secs(5)).await?;

    let host = service();
    let services = host.initialize_services(1, initialize(&fixture)?).await?;
    assert!(services.error().is_none(), "{services:?}");
    let mut client = Client::new(&host);
    let resume = json!({"session_id":session});
    let owned = client
        .call(Some(session), "session.resume", resume.clone())
        .await?;
    let epoch = owned["runtime_epoch"]
        .as_str()
        .context("missing owner epoch")?;
    let opened = host.open_session(2, initialize(&fixture)?).await?;
    let snapshot = opened.result().context("could not adopt session")?;
    assert_eq!(snapshot["session"]["id"], session);
    assert_eq!(snapshot["runtime_epoch"], epoch);
    let resumed = client.call(Some(session), "session.resume", resume).await?;
    assert_eq!(resumed["runtime_epoch"], epoch);
    host.sessions.shutdown(Duration::from_secs(5)).await
}

/// The first turn has no completed checkpoint. Neither the child nor its unused fork
/// should ask for a native copy or wait for the source to finish.
#[tokio::test]
async fn forks_before_the_first_completed_turn_start_fresh() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store) = client.open_session(&fixture).await?;
    let session = session.as_str();
    let hold = client.hold_turn(session).await?;
    let mut source = session.to_owned();
    for _ in 0..2 {
        let fork = client
            .call(Some(&source), "session.fork", json!({"session_id":source}))
            .await?;
        assert_eq!(
            fork["fork_performance"]["provider_pending"], false,
            "{fork}"
        );
        source = fork["session"]["id"]
            .as_str()
            .context("missing child")?
            .to_owned();
        assert!(store.list_exchange(&source)?.is_empty());
    }
    client
        .submit(&source, "nested", "Start the forked work")
        .await?;
    assert_eq!(
        settled(&store, &source, 1).await?[0].state(),
        ExchangeState::Complete
    );
    client
        .mock(session, json!({"operation":"release","id":hold["id"]}))
        .await?;
    settled(&store, session, 1).await?;
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn undo_releases_automatic_names_and_preserves_chosen_names() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store) = client.open_session(&fixture).await?;
    let session = session.as_str();
    let name = || -> Result<String> {
        Ok(store
            .load_session(session)?
            .context("session missing")?
            .name)
    };
    for (index, prompt) in ["First name", "Name the session again"]
        .into_iter()
        .enumerate()
    {
        client
            .submit(session, &format!("input-{index}"), prompt)
            .await?;
        let exchanges = settled(&store, session, index + 1).await?;
        assert_eq!(name()?, prompt);
        if index == 1 {
            client
                .call(
                    Some(session),
                    "session.active.rename",
                    json!({"session_id":session,"name":"Chosen name"}),
                )
                .await?;
        }
        let exchange = &exchanges[index].id;
        undo(&mut client, session, exchange, exchange).await?;
        assert_eq!(name()?, if index == 0 { "" } else { "Chosen name" });
    }
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn stop_requires_an_explicit_resume_and_keeps_queued_text_in_recall_only() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store) = client.open_session(&fixture).await?;
    let session = session.as_str();
    client.hold_turn(session).await?;
    let queue = client
        .call(Some(session), "session.active.input.get", json!({}))
        .await?;
    client
        .call(
            Some(session),
            "session.active.input.apply",
            json!({
                "id":"queued","control_revision":queue["control_revision"],
                "action":{"kind":"submit","message":{
                    "id":"queued","text":"Keep this queued","intent":"queue","attachments":[]
                }}
            }),
        )
        .await?;
    let queue = client
        .call(Some(session), "session.active.input.get", json!({}))
        .await?;
    assert!(
        queue["messages"]
            .as_array()
            .context("missing queue")?
            .iter()
            .any(|input| input["id"] == "queued")
    );
    let stopped = client
        .call(Some(session), "session.active.stop", json!({}))
        .await?;
    assert_eq!(stopped["stopped"], session);
    let old_epoch = stopped["runtime_epoch"]
        .as_str()
        .context("missing stopped epoch")?;
    let exchanges = store.list_exchange(session)?;
    assert_eq!(exchanges.len(), 1);
    assert_eq!(exchanges[0].state(), ExchangeState::Cancelled);
    client
        .request(Some(session), "session.active.state.get", json!({}))
        .await
        .expect_err("a late read must not reopen a stopped session");
    let listed = client
        .call(None, "session.list", json!({"scope":"all"}))
        .await?;
    let saved = listed
        .as_array()
        .context("session list")?
        .iter()
        .find(|item| item["id"] == session)
        .context("stopped session missing")?;
    assert_eq!(saved["active"], false);
    assert_eq!(
        client
            .call(Some(session), "session.active.stop", json!({}))
            .await?,
        stopped
    );
    let resumed = client
        .call(
            Some(session),
            "session.resume",
            json!({"session_id":session}),
        )
        .await?;
    assert_ne!(
        resumed["runtime_epoch"]
            .as_str()
            .context("missing resumed epoch")?,
        old_epoch
    );
    let queue = client
        .call(Some(session), "session.active.input.get", json!({}))
        .await?;
    assert_eq!(queue["messages"], json!([]));
    assert!(
        store
            .list_prompt_history()?
            .iter()
            .any(|prompt| prompt.text == "Keep this queued")
    );
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn conversation_undo_can_target_the_running_turn_or_its_predecessor() -> Result<()> {
    for target in [0, 1] {
        let fixture = tempfile::tempdir()?;
        let host = service();
        let mut client = Client::new(&host);
        let (session, store) = client.open_session(&fixture).await?;
        let session = session.as_str();
        client
            .submit(session, "first", "A settled exchange")
            .await?;
        settled(&store, session, 1).await?;
        client.hold_turn(session).await?;
        client
            .call(Some(session), "session.active.exchange.recovery", json!({}))
            .await?;
        let listed = client
            .call(Some(session), "session.exchange.list", json!({}))
            .await?;
        assert_eq!(listed[1]["state"], "running", "{listed}");
        let selected = listed[target]["id"].as_str().context("selected exchange")?;
        let running = listed[1]["id"].as_str().context("running exchange")?;
        undo(&mut client, session, selected, running).await?;
        let exchanges = store.list_exchange(session)?;
        assert_eq!(exchanges[1].state(), ExchangeState::Cancelled);
        assert_eq!(
            exchanges[target].disposition(),
            HistoryDisposition::RolledBack
        );
        if target == 1 {
            assert_eq!(exchanges[0].disposition(), HistoryDisposition::Current);
        }
        host.sessions.shutdown(Duration::from_secs(5)).await?;
    }
    Ok(())
}

#[tokio::test]
async fn continue_without_a_workflow_rejects_the_latest_exchange() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store) = client.open_session(&fixture).await?;
    client
        .submit(&session, "ordinary", "An ordinary prompt")
        .await?;
    settled(&store, &session, 1).await?;
    let result = client
        .request(
            Some(&session),
            "session.active.question.continue",
            json!({"operation_id":"untargeted"}),
        )
        .await;
    let message = match result {
        Ok(response) => response["error"].to_string(),
        Err(error) => format!("{error:#}"),
    };
    assert!(
        message.contains("Continue requires a question target or a plan awaiting review"),
        "{message}"
    );
    assert_eq!(store.list_exchange(&session)?.len(), 1);
    host.sessions.shutdown(Duration::from_secs(5)).await
}

pub(super) async fn undo(
    client: &mut Client<'_>,
    session: &str,
    selected: &str,
    latest: &str,
) -> Result<()> {
    let response = client
        .call(
            Some(session),
            "session.active.command.apply",
            json!({
                "operation_id":format!("undo-{selected}"), "action":"undo","rollback":{
                    "scope":"conversation","exchange_id":selected,"latest_exchange_id":latest
                }
            }),
        )
        .await?;
    assert_eq!(response["id"], format!("undo-{selected}"));
    assert_eq!(response["operation_id"], response["id"]);
    assert_eq!(response["state"], "completed");
    assert_eq!(response["action"], "undo");
    assert_eq!(response["restored"], true);
    let receipt = &response["command_result"];
    assert_eq!(receipt["id"], response["id"]);
    assert!(receipt["sequence"].is_u64());
    assert_eq!(receipt["outcome"]["outcome"], "rollback");
    Ok(())
}
