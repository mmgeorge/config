use {
  forge_protocol::{
    CommandOutput, MAX_PENDING_FRAMES,
    message::{ProtocolError, Response, SessionEvent},
    outbound::{self, channel},
  },
  serde::{Deserialize, Serialize},
  std::io,
  tracing::{Instrument, instrument::WithSubscriber},
};

#[tokio::test]
async fn typed_replies_preserve_text_and_structured_failure_details() {
  let (sender, mut receiver) = channel();
  let first = CommandOutput::encode("001").unwrap();
  let second = CommandOutput::failure_with_details("missing", "Unknown volume", 2).unwrap();
  second.send(42, &sender).await.unwrap();
  let (outbound::Message::Response(rejected), _) = receiver.recv().await.unwrap() else {
    panic!("expected a reply");
  };
  assert_eq!(rejected.id, 42);
  let error = rejected.error().unwrap();
  assert_eq!(error.code, "missing");
  assert_eq!(error.details::<u32>().unwrap(), Some(2));

  first.send(41, &sender).await.unwrap();
  let (outbound::Message::Response(found), _) = receiver.recv().await.unwrap() else {
    panic!("expected a reply");
  };
  assert_eq!(found.id, 41);
  assert_eq!(found.decode_result::<String>().unwrap().as_deref(), Some("001"));
}

#[tokio::test]
async fn responses_keep_their_spans_in_send_order() {
  check_response_spans()
    .with_subscriber(tracing_subscriber::registry())
    .await;
}

async fn check_response_spans() {
  let (sender, mut receiver) = channel();
  let search = tracing::info_span!("catalog.search", request_id = 12);
  let update = tracing::info_span!("catalog.update", request_id = 13);
  let found = Response::success(12, vec!["atlas"]).unwrap();
  let rejected = Response::failure(13, ProtocolError::new("unknown_volume", "No matching volume"));
  sender
    .send(found.clone())
    .instrument(search.clone())
    .await
    .unwrap();
  sender.send(rejected.clone()).instrument(update.clone()).await.unwrap();

  for (response, expected_span, code) in [
    (found, search, None),
    (rejected, update, Some("unknown_volume")),
  ] {
    let (message, span) = receiver.recv().await.unwrap();
    assert!(expected_span.id().is_some());
    assert_eq!(span.id(), expected_span.id());
    assert_eq!(serde_json::to_vec(&message).unwrap(), serde_json::to_vec(&response).unwrap());
    let outbound::Message::Response(reply) = message else { panic!("expected a reply") };
    assert_eq!(reply.id, response.id);
    assert_eq!(reply.error().map(|error| error.code.as_str()), code);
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
    sender.try_send(event).unwrap();
    let (outbound::Message::SessionEvent(event), _) = receiver.try_recv().unwrap() else {
      panic!("expected a session event");
    };
    let payload: Payload = event.decode_payload().unwrap();
    assert_eq!(payload.cursor, Some(cursor));
    assert_eq!(payload.body, "reference");
  }
}

#[tokio::test]
async fn advisory_progress_can_be_skipped_only_while_the_queue_is_full() {
  let (sender, mut receiver) = channel();
  let event = SessionEvent::new(
    "session".into(),
    forge_protocol::contract::SessionEventName::StateChanged,
    serde_json::json!({ "body": "pending" }),
  ).unwrap();
  for _ in 0..MAX_PENDING_FRAMES {
    sender.try_send(event.clone()).unwrap();
  }

  let error = sender.try_send(event.clone()).unwrap_err();
  assert!(matches!(error, tokio::sync::mpsc::error::TrySendError::Full(pending) if pending == event));
  sender.send_progress(event.clone()).unwrap();
  receiver.recv().await.unwrap();
  sender.try_send(event.clone()).unwrap();

  drop(receiver);
  assert_eq!(sender.send_progress(event.clone()).unwrap_err().kind(), io::ErrorKind::BrokenPipe);
  assert_eq!(sender.send(event).await.unwrap_err().kind(), io::ErrorKind::BrokenPipe);
}
