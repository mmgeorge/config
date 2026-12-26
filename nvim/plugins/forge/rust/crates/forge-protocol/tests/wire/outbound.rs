use forge_protocol::MAX_FRAME_BYTES;
use forge_protocol::message::{Message, Response, SessionEvent};
use forge_protocol::outbound::{FrameTrace, InlineSend, RequestTrace, SendTiming, channel, encode};
use serde::{Deserialize, Serialize};
use std::{io, sync::Arc, time::Instant};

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
        (
            rejected,
            "archive",
            "catalog.update",
            Some("unknown_volume"),
        ),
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
            encode(&Message::Response(response), MAX_FRAME_BYTES)
                .unwrap()
                .as_slice()
        );
    }
}

#[test]
fn event_cursor_replaces_a_previous_stamp_and_preserves_the_payload() {
    let (sender, mut receiver) = channel();
    #[derive(Serialize, Deserialize)]
    struct Payload {
        body: String,
        #[serde(rename = "_live_publication", skip_serializing_if = "Option::is_none")]
        cursor: Option<Cursor>,
    }
    #[derive(Debug, PartialEq, Serialize, Deserialize)]
    struct Cursor {
        epoch: String,
        sequence: u64,
    }

    let previous_cursor = Cursor {
        epoch: "spring".into(),
        sequence: 17,
    };
    for prior in [None, Some(previous_cursor)] {
        let payload = Payload {
            body: "reference".into(),
            cursor: prior,
        };
        let mut event = SessionEvent::new(
            "session".into(),
            forge_protocol::contract::SessionEventName::StateChanged,
            payload,
        )
        .unwrap();
        let cursor = Cursor {
            epoch: "summer".into(),
            sequence: 42,
        };
        event.stamp_event_cursor(&cursor).unwrap();
        sender.try_send_event(&event).unwrap();
        let frame = receiver.try_recv().unwrap();
        let event: SessionEvent = frame.decode().unwrap();
        let payload: Payload = event.decode_payload().unwrap();
        assert_eq!(payload.cursor, Some(cursor));
        assert_eq!(payload.body, "reference");
    }
}

/// Include the newline in the size limit and leave the lane usable for multipart output.
#[tokio::test]
async fn inline_overflow_publishes_no_partial_frame() {
    let (sender, mut receiver) = channel();
    let mut timing = SendTiming::default();
    let mut text = "a".repeat(MAX_FRAME_BYTES - 3);
    assert!(matches!(
        sender.send_inline(&text, None).await.unwrap(),
        InlineSend::Sent {
            bytes: MAX_FRAME_BYTES
        }
    ));
    drop(receiver.try_recv().unwrap());
    {
        text.push('a');
        assert!(matches!(
            sender.send_inline(&text, Some(&mut timing)).await.unwrap(),
            InlineSend::NeedsTransfer { .. }
        ));
        assert!(
            matches!(receiver.try_recv(), Err(error) if error.kind() == io::ErrorKind::WouldBlock)
        );
    }
    let timing = serde_json::to_value(&timing).unwrap();
    assert_eq!(
        (&timing["frames"], &timing["wire_bytes"]),
        (&0.into(), &0.into())
    );
    sender.send_wait(42).await.unwrap();
    assert_eq!(receiver.try_recv().unwrap().bytes(), b"42\n");
}
