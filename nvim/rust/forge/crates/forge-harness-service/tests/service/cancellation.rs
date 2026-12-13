use super::{history::undo, settled};
use anyhow::{Context, Result};
use forge_harness::{exchange::HistoryDisposition, session::SessionStore};
use serde_json::json;

/// Undo rewinds native history without replaying the retained exchange into the next prompt.
#[tokio::test]
async fn conversation_undo_rewinds_native_history_and_keeps_provider_session() -> Result<()> {
    let mut test = forge_test::Test::new().await?;
    let client = &mut test.client;
    let session = &test.session;
    let store = &test.store;
    client
        .submit(session, "kept-input", "Keep this exchange")
        .await?;
    settled(store, session, 1).await?;
    client
        .submit(session, "removed-input", "Roll back this exchange")
        .await?;
    let exchanges = settled(store, session, 2).await?;
    let native = client.provider(session).history().await?;
    let checkpoints = native["checkpoints"]
        .as_array()
        .context("history checkpoints missing")?;
    assert_eq!(checkpoints.len(), 2, "{native}");
    assert_eq!(exchanges[0].native_checkpoint(), checkpoints[0].as_str());
    let provider = store
        .load_session(session)?
        .context("session missing")?
        .provider_session_id;
    assert!(provider.is_some());

    undo(client, session, &exchanges[1].id, &exchanges[1].id).await?;
    let after = client.provider(session).history().await?;
    assert_eq!(after["checkpoints"], json!([checkpoints[0]]));
    let saved = store
        .load_session(session)?
        .context("session missing after undo")?;
    assert_eq!(saved.provider_session_id, provider);
    assert_eq!(
        saved.provider_checkpoint_id.as_deref(),
        checkpoints[0].as_str()
    );
    assert_eq!(
        store.list_exchange(session)?[1].disposition(),
        HistoryDisposition::RolledBack
    );

    let hold = client.hold(session).await?;
    client
        .submit(session, "after-undo", "Continue after undo")
        .await?;
    let pending = client.wait(session, &hold).await?;
    let prompt = pending["prompt"].as_str().context("held prompt missing")?;
    assert!(prompt.contains("Continue after undo"), "{prompt}");
    assert!(
        !prompt.contains("Roll back this exchange") && !prompt.contains("Keep this exchange"),
        "{prompt}"
    );
    client.release(session, &hold).await?;
    settled(store, session, 3).await?;
    test.shutdown().await
}

/// Reconnect captures every earlier wake. Exiting from that running state cancels
/// the exchange in the history the next editor opens.
#[tokio::test]
async fn reconnect_during_a_running_turn_covers_every_sent_document_wake() -> Result<()> {
    let mut test = forge_test::Test::new().await?;
    let client = &mut test.client;
    let session = &test.session;
    let store = &test.store;
    let hold = client.hold(session).await?;

    // Keep interleaved wakes on the same connection as the reconnect response.
    client.discard_buffered_notifications();
    client
        .send(
            Some(session),
            "session.active.prompt.submit",
            json!({"operation_id":"running-input","text":"Stay running"}),
        )
        .await?;
    client.send_wait(session, &hold).await?;
    let mut latest = None;
    let mut requested = None;
    let snapshot = loop {
        let message = client.frame().await?;
        assert!(message["error"].is_null(), "{message}");
        if requested.is_some_and(|id: u64| message["id"] == id) {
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
            if requested.is_none() {
                requested = Some(
                    client
                        .send(Some(session), "session.active.state.get", json!({}))
                        .await?,
                );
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

    let running = store.list_exchange(session)?;
    assert_eq!(running.len(), 1);
    assert!(!running[0].is_finished());
    let state = test.state.clone();
    let session = session.clone();
    test.shutdown().await?;
    let mut reopened = forge_test::Test::new()
        .state(state)
        .resume(session.clone())
        .await?;
    let exchanges = reopened
        .client
        .call(Some(&session), "session.exchange.list", json!({}))
        .await?;
    assert_eq!(exchanges[0]["id"], running[0].id);
    assert_eq!(exchanges[0]["state"], "cancelled", "{exchanges}");
    reopened.shutdown().await
}
