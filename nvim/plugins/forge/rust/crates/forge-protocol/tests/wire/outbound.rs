use {
  forge_protocol::{
    CommandOutput, MAX_FRAME_BYTES, RESERVED_CONTROL_RECORDS,
    message::{OutboundMessage, Response, SessionEvent},
    outbound::{FrameTrace, InlineSend, SendTiming, channel, encode},
  },
  serde::{Deserialize, Serialize},
  std::io,
  tracing::{Instrument, instrument::WithSubscriber},
};

#[tokio::test]
async fn typed_replies_preserve_text_and_structured_failure_details() {
  let (sender, mut receiver) = channel();
  let first = CommandOutput::encode("001").unwrap();
  let second = CommandOutput::control_failure_with_details("missing", "Unknown volume", 2).unwrap();
  second.send(42, &sender).await.unwrap();
  let rejected: Response = receiver.recv().await.unwrap().unwrap().decode().unwrap();
  assert_eq!(rejected.id, 42);
  let error = rejected.error().unwrap();
  assert_eq!(error.code, "missing");
  assert_eq!(error.details::<u32>().unwrap(), Some(2));

  first.send(41, &sender).await.unwrap();
  let found: Response = receiver.recv().await.unwrap().unwrap().decode().unwrap();
  assert_eq!(found.id, 41);
  assert_eq!(found.decode_result::<String>().unwrap().as_deref(), Some("001"));
}

#[tokio::test]
async fn rejected_requests_follow_reserved_frames_and_precede_shutdown() {
  let (sender, mut receiver) = channel();
  for id in 0..RESERVED_CONTROL_RECORDS {
    sender.send_control(id).unwrap();
  }
  assert_eq!(sender.send_control(0).unwrap_err().kind(), io::ErrorKind::WouldBlock);
  for id in [41, 42] {
    sender.queue_control_response(Response::failure(id, "invalid_request", "missing title")).unwrap();
  }
  sender.try_send_response(Response::success(43, true).unwrap()).unwrap();
  receiver.close();

  for id in 0..RESERVED_CONTROL_RECORDS {
    assert_eq!(receiver.try_recv().unwrap().decode::<usize>().unwrap(), id);
  }
  for id in [41, 42, 43] {
    let reply: Response = receiver.recv().await.unwrap().unwrap().decode().unwrap();
    assert_eq!(reply.id, id);
    assert_eq!(reply.error().is_some(), id != 43);
  }
  assert!(receiver.recv().await.unwrap().is_none());
}

#[tokio::test]
async fn responses_keep_their_spans_across_reordered_output() {
  check_reordered_response_spans()
    .with_subscriber(tracing_subscriber::registry())
    .await;
}

async fn check_reordered_response_spans() {
  let (sender, mut receiver) = channel();
  let search = tracing::info_span!("catalog.search", request_id = 12);
  let update = tracing::info_span!("catalog.update", request_id = 13);
  let found = Response::success(12, vec!["atlas"]).unwrap();
  let rejected = Response::failure(13, "unknown_volume", "No matching volume");
  sender
    .send_response(found.clone())
    .instrument(search.clone())
    .await
    .unwrap();
  update
    .in_scope(|| sender.queue_control_response(rejected.clone()))
    .unwrap();

  for (response, expected_span, code) in [
    (rejected, update, Some("unknown_volume")),
    (found, search, None),
  ] {
    let frame = receiver.recv().await.unwrap().unwrap();
    let FrameTrace::Response {
      request_id,
      span,
      error_code,
      part: false,
    } = frame.trace()
    else {
      panic!("missing response trace");
    };
    assert_eq!(*request_id, response.id);
    assert!(expected_span.id().is_some());
    assert_eq!(span.id(), expected_span.id());
    assert_eq!(error_code.as_deref(), code);
    assert_eq!(
      frame.bytes(),
      encode(&OutboundMessage::Response(response), MAX_FRAME_BYTES)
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

/// Include the newline in the size limit and leave the lane usable for
/// multipart output.
#[tokio::test]
async fn inline_overflow_publishes_no_partial_frame() {
  let (sender, mut receiver) = channel();
  let mut timing = SendTiming::default();
  let mut text = "a".repeat(MAX_FRAME_BYTES - 3);
  assert!(matches!(sender.send_inline(&text, None).await.unwrap(), InlineSend::Sent {
    bytes: MAX_FRAME_BYTES
  }));
  drop(receiver.try_recv().unwrap());
  {
    text.push('a');
    assert!(matches!(
      sender.send_inline(&text, Some(&mut timing)).await.unwrap(),
      InlineSend::NeedsTransfer { .. }
    ));
    assert!(matches!(receiver.try_recv(), Err(error) if error.kind() == io::ErrorKind::WouldBlock));
  }
  let timing = serde_json::to_value(&timing).unwrap();
  assert_eq!((&timing["frames"], &timing["wire_bytes"]), (&0.into(), &0.into()));
  sender.send_wait(42).await.unwrap();
  assert_eq!(receiver.try_recv().unwrap().bytes(), b"42\n");
}
