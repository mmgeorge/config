use forge_protocol::MAX_FRAME_BYTES;
use forge_protocol::message::SessionEvent;
use forge_protocol::outbound::{InlineDelivery, SendTiming, channel};
use serde_json::{Value, json};
use std::{io, num::NonZeroU64};

/// Check the borrowed offer against the owned stamp used for full delivery.
#[test]
fn borrowed_publication_replaces_the_stamp_without_mutating_the_event() {
    let (sender, mut receiver) = channel();
    let sequence = NonZeroU64::new(42).unwrap();
    let event = SessionEvent {
        session_id: "session".into(),
        event: "exchange_updated".into(),
        payload: json!({"body":{"text":"reference"}, "_publication":{"sequence":17}}),
    };
    sender.try_send_event(&event).unwrap();
    let plain = receiver.try_recv().unwrap();
    assert_eq!(
        serde_json::from_slice::<Value>(plain.bytes()).unwrap(),
        serde_json::to_value(&event).unwrap(),
    );
    drop(plain);

    sender.try_send_publication(&event, sequence).unwrap();
    let frame = receiver.try_recv().unwrap();
    assert_eq!(event.payload["_publication"]["sequence"], 17);
    let mut expected = event;
    expected.stamp_publication(sequence);
    let actual: Value = serde_json::from_slice(frame.bytes()).unwrap();
    assert_eq!(actual["payload"]["_publication"], json!({"sequence":42}));
    assert_eq!(actual, serde_json::to_value(&expected).unwrap());

    assert!(
        expected
            .payload
            .as_object_mut()
            .unwrap()
            .remove("_publication")
            .is_some()
    );
    sender.try_send_publication(&expected, sequence).unwrap();
    let frame = receiver.try_recv().unwrap();
    assert_eq!(
        serde_json::from_slice::<Value>(frame.bytes()).unwrap(),
        actual,
    );
    assert!(expected.payload.get("_publication").is_none());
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
    let timing = serde_json::to_value(timing).unwrap();
    assert_eq!(timing["frames"], 0);
    assert_eq!(timing["wire_bytes"], 0);
    sender.send_wait(42).await.unwrap();
    assert_eq!(receiver.try_recv().unwrap().bytes(), b"42\n");
}
