use forge_protocol::MAX_FRAME_BYTES;
use forge_protocol::message::{Message, Response, SessionEvent};
use forge_protocol::outbound::{FrameTrace, InlineDelivery, RequestTrace, SendTiming, channel, encode};
use serde::{Deserialize, Serialize};
use std::{io, num::NonZeroU64, sync::Arc, time::Instant};

#[tokio::test]
async fn responses_keep_request_trace_across_reordered_output() {
    let (sender, mut receiver) = channel();
    let search = sender.for_request(Arc::new(RequestTrace {
        request_id: 12,
        session_id: Some("library".into()),
        method: "catalog.search".into(),
        received: Instant::now(),
    }));
    let update = sender.for_request(Arc::new(RequestTrace {
        request_id: 13,
        session_id: Some("archive".into()),
        method: "catalog.update".into(),
        received: Instant::now(),
    }));
    let found = Response::success(12, vec!["atlas"]).unwrap();
    let rejected = Response::failure(13, "unknown_volume", "No matching volume");
    search.send_response(found.clone()).await.unwrap();
    update.try_send_control_response(rejected.clone()).unwrap();

    for (response, session, method, code) in [
        (rejected, "archive", "catalog.update", Some("unknown_volume")),
        (found, "library", "catalog.search", None),
    ] {
        let frame = receiver.recv().await.unwrap().unwrap();
        let FrameTrace::Response {
            request_id,
            request: Some(request),
            error_code,
            part: false,
        } = frame.trace()
        else {
            panic!("missing response trace");
        };
        assert_eq!(*request_id, response.id);
        assert_eq!(request.session_id.as_deref(), Some(session));
        assert_eq!(request.method, method);
        assert_eq!(error_code.as_deref(), code);
        assert_eq!(
            frame.bytes(),
            encode(&Message::Response(response), MAX_FRAME_BYTES).unwrap().as_slice()
        );
    }
}

/// Verify that publishing a stamped event leaves a later plain delivery unchanged.
#[test]
fn borrowed_publication_replaces_the_stamp_without_mutating_the_event() {
    let (sender, mut receiver) = channel();
    let sequence = NonZeroU64::new(42).unwrap();
    #[derive(Serialize, Deserialize)]
    struct Payload {
        body: String,
        #[serde(rename = "_publication", skip_serializing_if = "Option::is_none")]
        stamp: Option<Stamp>,
    }
    #[derive(Serialize, Deserialize)]
    struct Stamp {
        sequence: u64,
    }

    for prior in [None, Some(17)] {
        let payload = Payload {
            body: "reference".into(),
            stamp: prior.map(|sequence| Stamp { sequence }),
        };
        let event = SessionEvent::new(
            "session".into(),
            forge_protocol::contract::SessionEventName::ExchangeUpdated,
            payload,
        )
        .unwrap();
        sender.try_send_publication(&event, sequence).unwrap();
        sender.try_send_event(&event).unwrap();
        for expected in [Some(sequence.get()), prior] {
            let frame = receiver.try_recv().unwrap();
            let event: SessionEvent = frame.decode().unwrap();
            let payload: Payload = event.decode_payload().unwrap();
            assert_eq!(payload.stamp.map(|stamp| stamp.sequence), expected);
            assert_eq!(payload.body, "reference");
        }
    }
}

/// Include the newline in the size limit and leave the lane usable for multipart delivery.
#[tokio::test]
async fn inline_overflow_publishes_no_partial_frame() {
    let (sender, mut receiver) = channel();
    let mut timing = SendTiming::default();
    let mut text = "a".repeat(MAX_FRAME_BYTES - 3);
    assert!(matches!(
        sender.send_inline(&text, None).await.unwrap(),
        InlineDelivery::Sent {
            bytes: MAX_FRAME_BYTES
        }
    ));
    drop(receiver.try_recv().unwrap());
    {
        text.push('a');
        assert!(matches!(
            sender.send_inline(&text, Some(&mut timing)).await.unwrap(),
            InlineDelivery::NeedsTransfer { .. }
        ));
        assert!(
            matches!(receiver.try_recv(), Err(error) if error.kind() == io::ErrorKind::WouldBlock)
        );
    }
    assert!(!timing.has_traffic());
    sender.send_wait(42).await.unwrap();
    assert_eq!(receiver.try_recv().unwrap().bytes(), b"42\n");
}
