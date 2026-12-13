//! Exercise queue admission, authored history, and delivery through one service client.

use anyhow::{Context, Result};
use forge_protocol::message::Request;
use forge_test::{Test, TestState};
use serde_json::{Value, json};

const APPLY: &str = "session.active.input.apply";
const GET: &str = "session.active.input.get";

/// Replay the same submission after a lost response, then reject fresh operations on its removed ID.
#[tokio::test]
async fn removed_prompt_id_cannot_requeue_in_the_same_owner() -> Result<()> {
    let mut test = held_opening(TestState::new()?).await?;
    let client = &mut test.client;
    let session = &test.session;
    let owner = Some(session.as_str());
    let submit = |operation: &str| {
        json!({"id": operation, "action":{"kind":"submit","message":{
            "id":"original-prompt","text":"Retain this draft","intent":"queue"
        }}})
    };
    let (sink, unread) = forge_protocol::outbound::channel();
    client
        .service
        .dispatch(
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
    test.shutdown().await
}

/// Omit unavailable attachments and recover only the authored history after the owner exits.
#[tokio::test]
async fn reopening_recalls_drafts_without_replaying_the_queue() -> Result<()> {
    let root = TestState::new()?;
    let source = root.path().join("資料.txt");
    std::fs::write(&source, "retained notes")?;
    let session = {
        let mut test = held_opening(root.clone()).await?;
        let session = test.session.clone();
        let client = &mut test.client;
        let submit = |id: &str, attachments: Value| {
            json!({
                "id":format!("submit-{id}"), "action":{"kind":"submit","message":{
                    "id":id,"text":format!("draft {id}"),"intent":"queue","attachments":attachments
                }}
            })
        };
        client
            .service
            .dispatch(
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
            let message = client.frame().await?;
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
        test.shutdown().await?;
        session
    };
    std::fs::remove_file(&source)?;
    let mut test = Test::new().state(root).resume(session).await?;
    let client = &mut test.client;
    let owner = Some(test.session.as_str());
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
    test.shutdown().await
}

/// A failed entry remains available for explicit retry while a new prompt resumes delivery.
#[tokio::test]
async fn prompt_after_a_failed_exchange_runs_and_leaves_the_failure_to_retry() -> Result<()> {
    let mut test = Test::new().await?;
    let session = test.session.as_str();
    let client = &mut test.client;
    client
        .provider(session)
        .outcome(
            [],
            forge_provider_api::testing::TestPromptTerminal::RejectedBeforeDispatch(
                forge_provider_api::ProviderFailureKind::Runtime,
            ),
        )
        .await?;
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
    let store = &test.store;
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
    test.shutdown().await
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
async fn held_opening(state: TestState) -> Result<Test> {
    let mut test = Test::new().state(state).await?;
    let hold = test.client.hold(&test.session).await?;
    test.client
        .submit(&test.session, "opening", "Hold the opening turn")
        .await?;
    test.client.wait(&test.session, &hold).await?;
    Ok(test)
}
