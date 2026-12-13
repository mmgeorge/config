use super::{history::undo, settled};
use anyhow::{Context, Result};
use forge_harness::{exchange::HistoryDisposition, session::SessionStore};
use serde::Deserialize;

/// Undo rewinds native history without replaying the retained exchange into the next prompt.
#[tokio::test]
async fn conversation_undo_rewinds_native_history_and_keeps_provider_session() -> Result<()> {
    let mut test = forge_test::Test::new().await?;
    let kept = test.chat("Keep this exchange").await?;
    let removed = test.chat("Roll back this exchange").await?;
    let client = &mut test.client;
    let session = &test.session;
    let store = &test.store;
    let checkpoints = client.provider(session).history().await?;
    assert_eq!(checkpoints.len(), 2);
    assert_eq!(kept.native_checkpoint(), Some(checkpoints[0].as_str()));
    let provider = store
        .load_session(session)?
        .context("session missing")?
        .provider_session_id;
    assert!(provider.is_some());

    undo(client, session, &removed.id, &removed.id).await?;
    let after = client.provider(session).history().await?;
    assert_eq!(after, checkpoints[..1]);
    let saved = store
        .load_session(session)?
        .context("session missing after undo")?;
    assert_eq!(saved.provider_session_id, provider);
    assert_eq!(
        saved.provider_checkpoint_id.as_deref(),
        Some(checkpoints[0].as_str())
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
    let prompt = pending;
    assert!(prompt.contains("Continue after undo"), "{prompt}");
    assert!(
        !prompt.contains("Roll back this exchange") && !prompt.contains("Keep this exchange"),
        "{prompt}"
    );
    client.release(session, &hold).await?;
    settled(store, session, 3).await?;
    test.shutdown().await
}

#[derive(Deserialize)]
struct FrameHeader {
    id: Option<u64>,
    event: Option<String>,
    error: Option<forge_protocol::message::ProtocolError>,
}

#[derive(Deserialize)]
struct DocumentChanged {
    payload: DocumentWake,
}

#[derive(Deserialize)]
struct DocumentWake {
    revision: u64,
    #[serde(rename = "_live_owner_epoch")]
    epoch: String,
}

#[derive(Deserialize)]
struct Reconnect {
    result: Snapshot,
}

#[derive(Deserialize)]
struct Snapshot {
    timeline_revision: u64,
    live_publication: forge_harness::protocol::input::PublicationBoundary,
    #[serde(default, deserialize_with = "supplied")]
    owner_publication: Option<serde::de::IgnoredAny>,
}

// Even a null legacy publication field would expose the obsolete editor contract.
fn supplied<'de, D: serde::Deserializer<'de>>(
    input: D,
) -> Result<Option<serde::de::IgnoredAny>, D::Error> {
    serde::de::IgnoredAny::deserialize(input).map(Some)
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
        .send_rpc(
            Some(session),
            forge_harness::protocol::input::SubmitPrompt::identified(
                "running-input",
                "Stay running",
            )?,
        )
        .await?;
    client.send_wait(session, &hold).await?;
    let mut latest = None;
    let mut requested = None;
    let snapshot = loop {
        let message = client.frame().await?;
        let header = FrameHeader::deserialize(&message)?;
        assert!(header.error.is_none(), "{message}");
        if requested.is_some() && header.id == requested {
            break Reconnect::deserialize(&message)?.result;
        }
        if header.event.as_deref() == Some("document_changed") {
            let DocumentWake { revision, epoch } = DocumentChanged::deserialize(&message)?.payload;
            if latest.as_ref().is_none_or(|(sent, _)| revision > *sent) {
                latest = Some((revision, epoch));
            }
            if requested.is_none() {
                requested = Some(
                    client
                        .send_rpc(Some(session), forge_harness::protocol::input::GetState {})
                        .await?,
                );
            }
        }
    };
    let (sent, epoch) = latest.context("running turn sent no document wake")?;
    let captured = snapshot.timeline_revision;
    assert!(
        captured >= sent,
        "reconnect captured revision {captured} behind wake {sent}"
    );
    assert_eq!(snapshot.live_publication.epoch, epoch);
    assert!(snapshot.owner_publication.is_none());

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
        .rpc(
            Some(&session),
            forge_harness::protocol::history::ListExchanges {},
        )
        .await?;
    assert_eq!(exchanges[0].id, running[0].id);
    assert_eq!(
        exchanges[0].state,
        forge_harness::exchange::ExchangeState::Cancelled
    );
    reopened.shutdown().await
}
