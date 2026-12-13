use super::super::{Client, service};
use anyhow::{Context, Result};
use serde_json::{Value, json};
use std::time::Duration;

const APPLY: &str = "session.active.input.apply";
const GET: &str = "session.active.input.get";

fn message<'a>(queue: &'a Value, id: &str) -> Result<&'a Value> {
    queue["messages"]
        .as_array()
        .context("missing messages")?
        .iter()
        .find(|message| message["id"] == id)
        .with_context(|| format!("missing {id} in {queue}"))
}

async fn edit(
    client: &mut Client<'_>,
    session: &str,
    operation: &str,
    action: Value,
) -> Result<Value> {
    let mut response = client
        .call(
            Some(session),
            APPLY,
            json!({"id":operation,"action":action}),
        )
        .await?;
    anyhow::ensure!(response["error"].is_null(), "{response}");
    Ok(response["snapshot"].take())
}

/// An editor may release one draft without losing its other reservation or editing a compact operation.
#[tokio::test]
async fn queue_edits_reject_stale_revisions_and_keep_other_reservations() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, _store) = client.open_session(&root).await?;
    client.hold_turn(&session).await?;
    for id in ["earlier", "later"] {
        let queued = edit(
            &mut client,
            &session,
            id,
            json!({
                "kind":"submit","message":{"id":id,"text":id,"intent":"queue"}
            }),
        )
        .await?;
        edit(&mut client, &session, &format!("reserve-{id}"), json!({
            "kind":"reserve","id":id,"reservation":"editor","revision":message(&queued,id)?["revision"]
        })).await?;
    }
    let released = edit(
        &mut client,
        &session,
        "release",
        json!({
            "kind":"release","id":"earlier","reservation":"editor"
        }),
    )
    .await?;
    assert!(message(&released, "earlier")?["reservation"].is_null());
    assert_eq!(message(&released, "later")?["reservation"], "editor");
    let queued = edit(
        &mut client,
        &session,
        "compact",
        json!({"kind":"compact","id":"compact"}),
    )
    .await?;
    let compact = message(&queued, "compact")?;
    for (id, revision) in [
        ("earlier", json!(1)),
        ("compact", compact["revision"].clone()),
    ] {
        let rejected = client
            .call(
                Some(&session),
                APPLY,
                json!({
                    "id":format!("invalid-{id}"), "action":{
                        "kind":"reserve","id":id,"revision":revision,"reservation":"other"
                    }
                }),
            )
            .await?;
        assert!(rejected["error"].is_string(), "{rejected}");
    }
    let remaining = edit(
        &mut client,
        &session,
        "remove-compact",
        json!({
            "kind":"remove","id":"compact","revision":compact["revision"]
        }),
    )
    .await?;
    assert!(message(&remaining, "compact").is_err());
    assert_eq!(message(&remaining, "later")?["reservation"], "editor");
    host.sessions.shutdown(Duration::from_secs(5)).await
}

/// A failed history commit must leave the active editor queue and its existing draft unchanged.
#[tokio::test]
async fn rejected_prompt_insert_preserves_existing_drafts() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, _store) = client.open_session(&root).await?;
    client.hold_turn(&session).await?;
    edit(
        &mut client,
        &session,
        "first",
        json!({"kind":"submit","message":{
            "id":"first","text":"Retain this draft","intent":"queue"
        }}),
    )
    .await?;
    #[expect(
        clippy::disallowed_methods,
        reason = "inject an authored prompt failure at the history boundary"
    )]
    let history = rusqlite::Connection::open(forge_harness::storage::state::database(
        &root.path().join("data"),
    ))?;
    let before = client.call(Some(&session), GET, json!({})).await?;
    history.execute_batch("CREATE TRIGGER refuse_prompt BEFORE INSERT ON prompt BEGIN SELECT RAISE(ABORT, 'authored prompt refused'); END;")?;
    let refused = client.request(Some(&session), APPLY,json!({
        "id":"refused-operation","action":{"kind":"submit","message":{"id":"refused-draft","text":"refused-draft","intent":"queue"}}
    })).await?;
    history.execute_batch("DROP TRIGGER refuse_prompt;")?;
    assert_eq!(
        refused["error"]["code"], "command_outcome_uncommitted",
        "{refused}"
    );
    // The held turn may publish its acceptance while the failed draft is rolled back.
    let after = client.call(Some(&session), GET, json!({})).await?;
    assert_eq!(message(&after, "first")?, message(&before, "first")?);
    assert!(message(&after, "refused-draft").is_err());
    assert_eq!(after["control_revision"], before["control_revision"]);
    host.sessions.shutdown(Duration::from_secs(5)).await
}

/// Only an explicit retry resumes a failed draft. Forged control input must leave the pause intact.
#[tokio::test]
async fn failed_delivery_retry_resumes_the_original_prompt_before_queued_work() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store) = client.open_session(&root).await?;
    client.mock(&session, json!({
        "operation":"script","script":{"steps":[],"terminal":{"rejected_before_dispatch":"runtime"}}
    })).await?;
    client
        .submit(&session, "original", "Retry this request")
        .await?;
    let failed = loop {
        let snapshot = client.call(Some(&session), GET, json!({})).await?;
        if message(&snapshot, "original").is_ok_and(|entry| entry["delivery"] == "failed") {
            break snapshot;
        }
        tokio::task::yield_now().await;
    };
    assert_eq!(failed["suspended"], true);
    let error = client.request(Some(&session), APPLY, json!({
        "id":"forged","action":{"kind":"submit","message":{
            "id":"forged","text":"forged","purpose":{"kind":"check_result","exchange_id":"exchange","run_id":"run"}
        }}
    })).await.expect_err("editor supplied a host-only result");
    assert!(
        format!("{error:#}").contains("only be generated by Harness"),
        "{error:#}"
    );
    let queued = client.call(Some(&session),APPLY,json!({
        "id":"queue","control_revision":failed["control_revision"],
        "action":{"kind":"submit","message":{"id":"later","text":"Follow up","intent":"queue"}}
    })).await?;
    let snapshot = &queued["snapshot"];
    assert_eq!(snapshot["suspended"], true, "{queued}");
    assert!(message(snapshot, "forged").is_err());
    let retried = client.call(Some(&session),APPLY,json!({
        "id":"retry","control_revision":snapshot["control_revision"],
        "action":{"kind":"retry","id":"original","revision":message(snapshot,"original")?["revision"]}
    })).await?;
    assert_eq!(retried["snapshot"]["suspended"], false, "{retried}");
    loop {
        let completed: Vec<_> = store
            .list_exchange(&session)?
            .into_iter()
            .filter(|exchange| exchange.state() == forge_harness::exchange::ExchangeState::Complete)
            .filter_map(|exchange| exchange.input_message_id)
            .collect();
        if completed.iter().any(|id| id == "later") {
            assert_eq!(completed, ["original", "later"]);
            break;
        }
        tokio::task::yield_now().await;
    }
    host.sessions.shutdown(Duration::from_secs(5)).await
}
