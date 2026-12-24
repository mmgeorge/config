use forge_protocol::outbound::MessageSender;

use crate::session::{
    PlanQuestionSource,
    phase::{SessionPhase, WorkflowActivity},
};

use super::*;

#[derive(Deserialize)]
struct PublishedWake {
    revision: u64,
    status_revision: Option<u64>,
    status: Option<SessionPhase>,
}

/// A lost caller cannot pin output forever, and its late token cannot release a newer lease.
#[tokio::test(start_paused = true)]
async fn reconnect_lease_expiration_rejects_late_confirmation() -> Result<(), PublicationError>
{
    let publications = Arc::new(SessionPublications::new("session")?);
    publications.publish(event("retained"))?;
    let lease = publications.lease_reconnect()?;
    let expiry = publications.reconnect_lease_expiry();
    tokio::pin!(expiry);
    assert!(futures_util::poll!(expiry.as_mut()).is_pending());
    tokio::time::advance(std::time::Duration::from_secs(31)).await;
    expiry.await;
    assert!(matches!(
        publications.confirm_reconnect(&lease),
        Err(PublicationError::ReconnectExpired)
    ));
    let current = publications.lease_reconnect()?;
    drop(lease);
    assert!(matches!(
        publications.lease_reconnect(),
        Err(PublicationError::OutputBusy)
    ));
    assert!(publications.begin_offer()?.is_none());
    publications.confirm_reconnect(&current)?;
    drop(current);
    assert!(publications.begin_offer()?.is_some());
    Ok(())
}

#[tokio::test]
async fn uncertain_admission_is_not_resent()
-> Result<(), PublicationError> {
    let publications = &SessionPublications::new("session")?;
    let (sender, receiver) = forge_protocol::outbound::channel();
    let mut publication_sender = PublicationSender::default();
    let origin = || PublicationOrigin::Questions(1);
    let first = publications
        .publish_once(origin(), event("uncertain"))?
        .unwrap();
    assert!(matches!(publication_sender.update(publications, Some(&sender))?,
        Some(PublicationProgress::Offering(sequence)) if sequence == first.sequence()));
    drop(receiver);
    publication_sender.next().await;
    assert!(matches!(publication_sender.update(publications, Some(&sender))?,
        Some(PublicationProgress::Uncertain(sequence)) if sequence == first.sequence()));

    let (replacement, mut output) = forge_protocol::outbound::channel();
    let replay = publications
        .publish_once(origin(), event("uncertain"))?
        .unwrap();
    assert_eq!(replay.sequence(), first.sequence());
    assert_eq!(replay.state(), PublicationState::Uncertain);
    assert!(publication_sender.update(publications, Some(&replacement))?.is_none());
    assert!(output.try_recv().is_err());
    let later = publications
        .publish(event("after uncertainty"))?
        .unwrap();
    admit_next(&mut publication_sender, publications, &replacement, later.sequence()).await?;
    let frame = output.try_recv().unwrap();
    let sent: SessionEvent = serde_json::from_slice(frame.bytes())?;
    #[derive(Deserialize)]
    struct DeliveredMessage<'a> {
        text: &'a str,
        #[serde(rename = "_live_publication")]
        publication: LivePublication,
    }
    let delivered = sent.decode_payload::<DeliveredMessage>()?;
    assert_eq!(delivered.text, "after uncertainty");
    assert_eq!(delivered.publication.sequence, later.sequence().get());
    assert!(output.try_recv().is_err());
    Ok(())
}

#[test]
fn malformed_document_wake_does_not_discard_ordered_publications()
-> Result<(), PublicationError> {
    let publications = SessionPublications::new("session")?;
    let malformed = SessionEvent::new(
        "session".into(),
        forge_protocol::contract::SessionEventName::DocumentChanged,
        serde_json::json!({"session_id": "session", "revision": "invalid"}),
    )?;
    publications.publish_batch(vec![event("first"), malformed, event("second")])?;
    for text in ["first", "second"] {
        let (sequence, event) = publications.begin_offer()?.unwrap();
        assert_eq!(event.decode_payload::<Message>()?.text, text);
        publications.complete_offer(sequence, SendOutcome::Admitted)?;
    }
    assert!(!publications.retention_failed());
    assert!(publications.begin_offer()?.is_none());
    Ok(())
}

// A previous write failure forces the next turn through the same retry queue.
#[tokio::test]
async fn retry_preserves_every_event_in_a_pending_turn_reply() -> Result<(), PublicationError> {
    use crate::session::{CommandReply, ForegroundResult, input::send::PendingTurnReply};

    let publications = Arc::new(SessionPublications::new("session")?);
    publications.retries.lock().unwrap().push_back(RetentionRetry::Batch(vec![event("earlier")]));
    let (reply, response) = tokio::sync::oneshot::channel();
    let pending = PendingTurnReply { work: uuid::Uuid::new_v4(), response };
    assert!(reply.send(Ok(ForegroundResult {
        response: Ok(CommandReply::Empty),
        event: vec![event("first"), event("second")],
    })).is_ok());
    let (_, result) = pending.forward(publications.clone()).await;
    assert!(matches!(result, Err(PublicationError::Unavailable)));
    assert!(publications.begin_offer()?.is_none());

    publications.retry_retention()?;
    for text in ["earlier", "first", "second"] {
        let (sequence, event) = publications.begin_offer()?.unwrap();
        assert_eq!(event.decode_payload::<Message>()?.text, text);
        publications.complete_offer(sequence, SendOutcome::Admitted)?;
    }
    assert!(publications.begin_offer()?.is_none());
    Ok(())
}

#[test]
fn invalid_batch_preserves_sequence_and_order_of_later_publications()
-> Result<(), PublicationError> {
    let publications = &SessionPublications::new("session")?;
    let mut foreign = event("second");
    foreign.session_id = "other-session".into();
    assert!(matches!(
        publications.publish_batch(vec![event("first"), foreign]),
        Err(PublicationError::SessionMismatch)
    ));
    assert_eq!(publications.live_boundary().sequence, 0);
    assert!(publications.begin_offer()?.is_none());
    assert!(!publications.has_retention_retries());

    publications.publish_batch(vec![event("first"), event("second")])?;
    let origin = || PublicationOrigin::Questions(2);
    let later = publications
        .publish_once(origin(), event("third"))?
        .unwrap();
    let replay = publications
        .publish_once(origin(), event("third"))?
        .unwrap();
    assert_eq!(later.sequence(), replay.sequence());
    for (sequence, text) in [(1, "first"), (2, "second"), (3, "third")] {
        let (offered, event) = publications.begin_offer()?.unwrap();
        assert_eq!(offered.get(), sequence);
        assert_eq!(event.decode_payload::<Message>()?.text, text);
        publications.complete_offer(offered, SendOutcome::Admitted)?;
    }
    assert!(publications.begin_offer()?.is_none());
    Ok(())
}

/// Inspect raw frames to distinguish coalesced wakes from sequenced handoffs.
#[tokio::test(start_paused = true)]
async fn document_wakes_merge_behind_sequenced_events()
-> Result<(), PublicationError> {
    let publications = Arc::new(SessionPublications::new("session")?);
    let (sender, mut receiver) = forge_protocol::outbound::channel();
    let mut publication_sender = PublicationSender::default();
    let mut timeline =
        SessionTimeline::new("session".into());
    let mut received = move || {
        let frame = receiver.try_recv().ok()?;
        serde_json::from_slice::<SessionEvent>(frame.bytes()).ok()
    };

    // Document wakes wait behind the first sequenced frame.
    let first = publications.publish(event("first"))?.unwrap();
    assert_eq!(first.sequence().get(), 1);
    let status = SessionPhase::Idle;
    assert!(
        publications
            .publish(wake(7, Some(status.clone())))?
            .is_none()
    );
    let deadline = publications.document_deadline().unwrap();
    tokio::time::advance(std::time::Duration::from_millis(32)).await;
    publications.publish_batch(vec![wake(9, None)])?;
    assert_eq!(publications.document_deadline(), Some(deadline));
    publications.publish_batch(vec![wake(
        6,
        Some(SessionPhase::AwaitingInput {
            source: PlanQuestionSource::Interaction,
            plan_id: None,
            exchange_id: Some("exchange".into()),
        }),
    )])?;
    assert!(received().is_none());

    admit_next(&mut publication_sender, &publications, &sender, first.sequence()).await?;
    assert_eq!(
        received().unwrap().decode_payload::<Message>()?.text,
        "first"
    );
    publications
        .flush_document(&mut timeline, false)
        .unwrap();
    publication_sender.update(&publications, Some(&sender))?;
    assert!(received().is_none());
    tokio::time::advance(std::time::Duration::from_millis(32)).await;
    publications
        .flush_document(&mut timeline, false)
        .unwrap();
    publication_sender.update(&publications, Some(&sender))?;
    let merged = received().unwrap();
    assert_eq!(merged.event, "document_changed");
    #[derive(Deserialize)]
    struct WakeStamps {
        #[serde(rename = "_publication", default, deserialize_with = "present")]
        publication: bool,
        #[serde(rename = "_live_publication", default, deserialize_with = "present")]
        live: bool,
    }
    fn present<'de, D: serde::Deserializer<'de>>(input: D) -> Result<bool, D::Error> {
        serde::de::IgnoredAny::deserialize(input).map(|_| true)
    }
    let stamps = merged.decode_payload::<WakeStamps>()?;
    assert!(!stamps.publication && !stamps.live);
    let change = merged.decode_payload::<PublishedWake>()?;
    assert_eq!(change.revision, 9);
    assert_eq!(change.status_revision, Some(7));
    assert_eq!(change.status, Some(status));

    // Deliver a later wake while the live queue is drained.
    publications.publish(wake(10, None))?;
    {
        publications
            .flush_document(&mut timeline, true)
            .unwrap();
        assert!(publications.document_deadline().is_none());
        publication_sender.update(&publications, Some(&sender))?;
        assert_eq!(
            received()
                .unwrap()
                .decode_payload::<PublishedWake>()?
                .revision,
            10
        );
    }
    let second = publications
        .publish(event("second"))?
        .unwrap();
    assert_eq!(second.sequence().get(), 2);
    {
        admit_next(&mut publication_sender, &publications, &sender, second.sequence()).await?;
    }
    assert_eq!(
        received().unwrap().decode_payload::<Message>()?.text,
        "second"
    );
    publications.publish(wake(11, None))?;
    let handoff = publications
        .publish(
            wake(
                12,
                Some(SessionPhase::Working {
                    activity: WorkflowActivity::HandingOff,
                    duration_ms: 0,
                    started_at_ms: None,
                    reasoning_summary: None,
                    running_tool: None,
                    execution: None,
                }),
            ),
        )?
        .unwrap();
    assert!(publication_sender.update(&publications, Some(&sender))?.is_none());
    assert!(received().is_none());
    publications
        .flush_document(&mut timeline, false)
        .unwrap();
    assert!(publications.document_deadline().is_none());
    admit_next(&mut publication_sender, &publications, &sender, handoff.sequence()).await?;
    assert_eq!(
        received()
            .unwrap()
            .decode_payload::<PublishedWake>()?
            .revision,
        12
    );
    assert!(received().is_none());
    Ok(())
}

async fn admit_next(
    publication_sender: &mut PublicationSender,
    publications: &SessionPublications,
    transport: &MessageSender,
    sequence: PublicationSequence,
) -> Result<(), PublicationError> {
    assert!(matches!(publication_sender.update(publications, Some(transport))?,
        Some(PublicationProgress::Offering(offered)) if offered == sequence));
    publication_sender.next().await;
    assert!(matches!(publication_sender.update(publications, Some(transport))?,
        Some(PublicationProgress::Admitted(admitted)) if admitted == sequence));
    Ok(())
}



#[derive(serde::Serialize)]
struct Wake {
    session_id: &'static str,
    revision: u64,
    #[serde(skip_serializing_if = "Option::is_none")]
    status: Option<SessionPhase>,
}

#[derive(serde::Deserialize, serde::Serialize)]
struct Message<'a> {
    text: &'a str,
}

/// Create a document notification for the test session.
fn wake(revision: u64, status: Option<SessionPhase>) -> SessionEvent {
    SessionEvent::new(
        "session".into(),
        forge_protocol::contract::SessionEventName::DocumentChanged,
        Wake {
            session_id: "session",
            revision,
            status,
        },
    )
    .unwrap()
}

/// Create valid transport content whose exact order and body survive retention.
fn event(text: &str) -> SessionEvent {
    SessionEvent::new(
        "session".into(),
        forge_protocol::contract::SessionEventName::ExchangeUpdated,
        Message { text },
    )
    .unwrap()
}
