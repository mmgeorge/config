use super::{Client, history::undo, initialize, service, settled};
use anyhow::{Context, Result};
use forge_harness::{exchange::HistoryDisposition, session::SessionStore};
use forge_protocol::message::Request;
use serde_json::{Value, json};
use std::time::Duration;

/// Undo rewinds native history without replaying the retained exchange into the next prompt.
#[tokio::test]
async fn conversation_undo_rewinds_native_history_and_keeps_provider_session() -> Result<()> {
    let root = tempfile::tempdir()?;
    let service = service();
    let mut client = Client::new(&service);
    let (session, store) = client.open_session(&root).await?;
    client
        .submit(&session, "kept-input", "Keep this exchange")
        .await?;
    settled(&store, &session, 1).await?;
    client
        .submit(&session, "removed-input", "Roll back this exchange")
        .await?;
    let exchanges = settled(&store, &session, 2).await?;
    let native = client
        .mock(&session, json!({"operation":"history"}))
        .await?;
    let checkpoints = native["checkpoints"]
        .as_array()
        .context("history checkpoints missing")?;
    assert_eq!(checkpoints.len(), 2, "{native}");
    assert_eq!(exchanges[0].native_checkpoint(), checkpoints[0].as_str());
    let provider = store
        .load_session(&session)?
        .context("session missing")?
        .provider_session_id;
    assert!(provider.is_some());

    undo(&mut client, &session, &exchanges[1].id, &exchanges[1].id).await?;
    let after = client
        .mock(&session, json!({"operation":"history"}))
        .await?;
    assert_eq!(after["checkpoints"], json!([checkpoints[0]]));
    let saved = store
        .load_session(&session)?
        .context("session missing after undo")?;
    assert_eq!(saved.provider_session_id, provider);
    assert_eq!(
        saved.provider_checkpoint_id.as_deref(),
        checkpoints[0].as_str()
    );
    assert_eq!(
        store.list_exchange(&session)?[1].disposition(),
        HistoryDisposition::RolledBack
    );

    let hold = client.mock(&session, json!({"operation":"hold"})).await?;
    client
        .submit(&session, "after-undo", "Continue after undo")
        .await?;
    let pending = client
        .mock(&session, json!({"operation":"wait","id":hold["id"]}))
        .await?;
    let prompt = pending["prompt"].as_str().context("held prompt missing")?;
    assert!(prompt.contains("Continue after undo"), "{prompt}");
    assert!(
        !prompt.contains("Roll back this exchange") && !prompt.contains("Keep this exchange"),
        "{prompt}"
    );
    client
        .mock(&session, json!({"operation":"release","id":hold["id"]}))
        .await?;
    settled(&store, &session, 3).await?;
    drop(store);
    service.sessions.shutdown(Duration::from_secs(5)).await
}

/// Reconnect captures every earlier wake. Exiting from that running state cancels
/// the exchange in the history the next editor opens.
#[tokio::test]
async fn reconnect_during_a_running_turn_covers_every_sent_document_wake() -> Result<()> {
    let root = tempfile::tempdir()?;
    let service = service();
    let mut client = Client::new(&service);
    let (session, store) = client.open_session(&root).await?;
    let hold = client.mock(&session, json!({"operation":"hold"})).await?;

    // Keep interleaved wakes on the same connection as the reconnect response.
    let dispatch = |id, method: &str, params| {
        service.dispatch(
            Some(session.clone()),
            Request {
                id,
                method: method.into(),
                params,
            },
            &client.sink,
        )
    };
    dispatch(
        10,
        "session.active.prompt.submit",
        json!({"operation_id":"running-input","text":"Stay running"}),
    )
    .await?;
    dispatch(
        11,
        "session.active.provider.mock_response",
        json!({"operation":"wait","id":hold["id"]}),
    )
    .await?;
    let mut latest = None;
    let mut requested = false;
    let snapshot = loop {
        let frame = client
            .output
            .recv()
            .await?
            .context("reconnect transport closed")?;
        let message: Value = serde_json::from_slice(frame.bytes())?;
        assert!(message["error"].is_null(), "{message}");
        if message["id"] == 12 {
            break message;
        }
        if message["event"] == "document_changed" {
            let payload = &message["payload"];
            let revision = payload["revision"]
                .as_u64()
                .context("document wake missing revision")?;
            let epoch = payload["_live_owner_epoch"]
                .as_str()
                .context("document wake missing epoch")?;
            if latest.as_ref().is_none_or(|(sent, _)| revision > *sent) {
                latest = Some((revision, epoch.to_owned()));
            }
            if !requested {
                dispatch(12, "session.active.state.get", json!({})).await?;
                requested = true;
            }
        }
    };
    let response = &snapshot["result"];
    let (sent, epoch) = latest.context("running turn sent no document wake")?;
    let captured = response["timeline_revision"]
        .as_u64()
        .context("snapshot missing revision")?;
    assert!(
        captured >= sent,
        "reconnect captured revision {captured} behind wake {sent}"
    );
    assert_eq!(response["live_publication"]["epoch"], epoch);
    assert!(response["live_publication"]["sequence"].is_u64());
    assert!(response.get("owner_publication").is_none());

    let running = store.list_exchange(&session)?;
    assert_eq!(running.len(), 1);
    assert!(!running[0].is_finished());
    drop(store);
    service.sessions.shutdown(Duration::from_secs(5)).await?;
    let restarted = super::service();
    let mut options = initialize(&root)?;
    options.session_id = Some(session.clone());
    let reopened = restarted.open_session(1, options).await?;
    reopened
        .result()
        .context("could not reopen stopped session")?;
    let exchanges = Client::new(&restarted)
        .call(Some(&session), "session.exchange.list", json!({}))
        .await?;
    assert_eq!(exchanges[0]["id"], running[0].id);
    assert_eq!(exchanges[0]["state"], "cancelled", "{exchanges}");
    restarted.sessions.shutdown(Duration::from_secs(5)).await
}
