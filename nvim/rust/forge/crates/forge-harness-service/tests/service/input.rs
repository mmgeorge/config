//! Exercise queue admission, authored history, and delivery through one service client.

use super::{Client, initialize, service};
use anyhow::{Context, Result};
use forge_protocol::message::Request;
use serde_json::{Value, json};
use std::time::Duration;

const APPLY: &str = "session.active.input.apply";
const GET: &str = "session.active.input.get";

/// Replay the same submission after a lost response, then reject fresh operations on its removed ID.
#[tokio::test]
async fn removed_prompt_id_cannot_requeue_in_the_same_owner() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let session = hold_opening(&mut client, &root).await?;
    let owner = Some(session.as_str());
    let submit = |operation: &str| {
        json!({"id": operation, "action":{"kind":"submit","message":{
            "id":"original-prompt","text":"Retain this draft","intent":"queue"
        }}})
    };
    let (sink, unread) = forge_protocol::outbound::channel();
    host.dispatch(
        Some(session.clone()),
        Request {
            id: 1,
            method: APPLY.into(),
            params: submit("first-send"),
        },
        &sink,
    )
    .await?;
    drop(unread);
    let initial = client.call(owner, GET, json!({})).await?;
    let replay = client.call(owner, APPLY, submit("first-send")).await?;
    let original = queued_drafts(&initial)?;
    let [draft] = original.as_slice() else {
        anyhow::bail!("expected one queued draft: {initial}");
    };
    assert_eq!(draft["id"], "original-prompt");
    assert_eq!(queued_drafts(&replay["snapshot"])?, original);
    let remove = |operation: &str| {
        json!({"id":operation,"action":{
            "kind":"remove","id":"original-prompt","revision":draft["revision"]
        }})
    };
    let removed = client.call(owner, APPLY, remove("first-remove")).await?;
    assert!(queued_drafts(&removed["snapshot"])?.is_empty());
    for operation in [submit("repeat-send"), remove("repeat-remove")] {
        let rejected = client.call(owner, APPLY, operation.clone()).await?;
        assert!(rejected["error"].is_string(), "{rejected}");
        assert_eq!(rejected["operation_id"], operation["id"]);
        assert!(queued_drafts(&rejected["snapshot"])?.is_empty());
    }
    let latest = client
        .call(owner, "session.prompt.history.recall", json!({}))
        .await?;
    let older = client
        .call(
            owner,
            "session.prompt.history.recall",
            json!({
                "before":latest["entry"]["cursor"]
            }),
        )
        .await?;
    assert_eq!(latest["entry"]["draft"]["text"], "Retain this draft");
    assert_eq!(older["entry"]["draft"]["text"], "Hold the opening turn");
    host.sessions.shutdown(Duration::from_secs(5)).await
}

/// Omit unavailable attachments and recover only the authored history after the owner exits.
#[tokio::test]
async fn reopening_recalls_drafts_without_replaying_the_queue() -> Result<()> {
    let root = tempfile::tempdir()?;
    let source = root.path().join("資料.txt");
    std::fs::write(&source, "retained notes")?;
    let session = {
        let host = service();
        let mut client = Client::new(&host);
        let session = hold_opening(&mut client, &root).await?;
        let submit = |id: &str, attachments: Value| {
            json!({
                "id":format!("submit-{id}"), "action":{"kind":"submit","message":{
                    "id":id,"text":format!("draft {id}"),"intent":"queue","attachments":attachments
                }}
            })
        };
        host.dispatch(
            Some(session.clone()),
            Request {
                id: 2,
                method: APPLY.into(),
                params: submit("first", json!([root.path().join("missing.txt"), source])),
            },
            &client.sink,
        )
        .await?;
        let mut warning = false;
        let mut acknowledged = false;
        while !warning || !acknowledged {
            let frame = client
                .output
                .recv()
                .await?
                .context("missing attachment warning or receipt")?;
            let message: Value = serde_json::from_slice(frame.bytes())?;
            if message["id"] == 2 {
                assert!(
                    message["result"]["error"].is_null() && message["error"].is_null(),
                    "{message}"
                );
                acknowledged = true;
            } else if message["event"] == "provider_event"
                && message["payload"]["text"]
                    .as_str()
                    .is_some_and(|text| text.contains("missing.txt not attached:"))
            {
                assert_eq!(message["payload"]["data"]["severity"], "warning");
                warning = true;
            }
        }
        let receipt = client
            .call(Some(&session), APPLY, submit("second", json!([source])))
            .await?;
        let drafts = queued_drafts(&receipt["snapshot"])?;
        assert_eq!(drafts.len(), 2);
        for (draft, id) in drafts.iter().zip(["first", "second"]) {
            assert_eq!(draft["text"], format!("draft {id}"));
            assert_eq!(draft["attachments"], json!([source]));
        }
        host.sessions.shutdown(Duration::from_secs(5)).await?;
        session
    };
    std::fs::remove_file(&source)?;
    let host = service();
    let mut settings = initialize(&root)?;
    settings.session_id = Some(session.clone());
    let opened = host.open_session(3, settings).await?;
    opened.result().context("session failed to reopen")?;
    let mut client = Client::new(&host);
    let owner = Some(session.as_str());
    let queue = client.call(owner, GET, json!({})).await?;
    assert_eq!(queue["messages"], json!([]));
    let mut cursor = json!({});
    for id in ["second", "first"] {
        let reply = client
            .call(owner, "session.prompt.history.recall", cursor)
            .await?;
        assert_eq!(reply["entry"]["draft"]["text"], format!("draft {id}"));
        assert_eq!(reply["entry"]["draft"]["attachments"], json!([source]));
        cursor = json!({"before":reply["entry"]["cursor"]});
    }
    host.sessions.shutdown(Duration::from_secs(5)).await
}

/// A failed entry remains available for explicit retry while a new prompt resumes delivery.
#[tokio::test]
async fn prompt_after_a_failed_exchange_runs_and_leaves_the_failure_to_retry() -> Result<()> {
    let root = tempfile::tempdir()?;
    std::fs::write(root.path().join(".forge.json"), r#"{"checks":[]}"#)?;
    let host = service();
    let mut client = Client::new(&host);
    let opened = host.open_session(1, initialize(&root)?).await?;
    let session = opened.result().context("session did not open")?["session"]["id"]
        .as_str()
        .context("missing session id")?;
    host.sessions
        .start_provider_session(session, &client.sink)
        .await?;
    client.mock(session, json!({
        "operation":"script","script":{"steps":[],"terminal":{"rejected_before_dispatch":"runtime"}}
    })).await?;
    client
        .submit(session, "failed-prompt", "Prompt whose exchange fails")
        .await?;
    let failed_entry = |queue: &Value| {
        queue["messages"].as_array().is_some_and(|messages| {
            messages
                .iter()
                .any(|message| message["id"] == "failed-prompt" && message["delivery"] == "failed")
        })
    };
    loop {
        let queue = client.call(Some(session), GET, json!({})).await?;
        if failed_entry(&queue) {
            assert_eq!(queue["suspended"], true);
            break;
        }
        tokio::task::yield_now().await;
    }
    client
        .submit(session, "next-prompt", "Prompt after the failure")
        .await?;
    #[expect(
        clippy::disallowed_methods,
        reason = "observe completed exchanges from an independent reader"
    )]
    let store = forge_harness::storage::SqliteStore::read_only(&root.path().join("data"))?;
    loop {
        let exchanges = store.list_exchange(session)?;
        if let Some(next) = exchanges.iter().find(|exchange| {
            exchange.input_message_id.as_deref() == Some("next-prompt") && exchange.is_finished()
        }) {
            let queue = client.call(Some(session), GET, json!({})).await?;
            assert_eq!(
                next.state(),
                forge_harness::exchange::ExchangeState::Complete,
                "{queue}"
            );
            assert!(failed_entry(&queue), "{queue}");
            break;
        }
        tokio::task::yield_now().await;
    }
    host.sessions.shutdown(Duration::from_secs(5)).await
}

/// Ignore the held opening turn, which can still be visible as a delivering input.
fn queued_drafts(snapshot: &Value) -> Result<Vec<&Value>> {
    Ok(snapshot["messages"]
        .as_array()
        .context("missing queue")?
        .iter()
        .filter(|draft| draft["id"] != "opening")
        .collect())
}

/// Hold delivery at the mock provider so the queue remains available until owner shutdown.
async fn hold_opening(client: &mut Client<'_>, root: &tempfile::TempDir) -> Result<String> {
    std::fs::write(root.path().join(".forge.json"), r#"{"checks":[]}"#)?;
    let opened = client.service.open_session(1, initialize(root)?).await?;
    let session = opened.result().context("session did not open")?["session"]["id"]
        .as_str()
        .context("missing session id")?;
    client
        .service
        .sessions
        .start_provider_session(session, &client.sink)
        .await?;
    let hold = client.mock(session, json!({"operation":"hold"})).await?;
    client
        .submit(session, "opening", "Hold the opening turn")
        .await?;
    client
        .mock(session, json!({"operation":"wait","id":hold["id"]}))
        .await?;
    Ok(session.to_owned())
}
