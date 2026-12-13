use forge_protocol::MAX_FRAME_BYTES;
use forge_protocol::message::SessionEvent;
use forge_protocol::outbound::{InlineDelivery, SendTiming, channel};
use serde::{Deserialize, Serialize};
use std::{io, num::NonZeroU64};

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
        let event = SessionEvent {
            session_id: "session".into(),
            event: "exchange_updated".into(),
            payload: serde_json::to_value(payload).unwrap(),
        };
        sender.try_send_publication(&event, sequence).unwrap();
        sender.try_send_event(&event).unwrap();
        for expected in [Some(sequence.get()), prior] {
            let frame = receiver.try_recv().unwrap();
            let event: SessionEvent = serde_json::from_slice(frame.bytes()).unwrap();
            let payload: Payload = serde_json::from_value(event.payload).unwrap();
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
    #[derive(Deserialize)]
    struct Traffic {
        frames: usize,
        wire_bytes: usize,
    }
    let traffic = Traffic::deserialize(serde_json::to_value(timing).unwrap()).unwrap();
    assert_eq!(traffic.frames, 0);
    assert_eq!(traffic.wire_bytes, 0);
    sender.send_wait(42).await.unwrap();
    assert_eq!(receiver.try_recv().unwrap().bytes(), b"42\n");
}
