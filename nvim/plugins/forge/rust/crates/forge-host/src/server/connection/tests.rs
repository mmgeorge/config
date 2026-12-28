use {
  super::{Connection, Reader, Writer},
  crate::{
    error::{Context, Result},
    services::SHUTDOWN_DEADLINE,
  },
  forge_protocol::{
    codec,
    contract::{DocumentEventName, SessionEventName},
    message::{DocumentEvent, OutboundMessage, Response, SessionEvent},
    outbound::channel,
  },
  std::sync::Arc,
  tokio::{
    io::{AsyncBufReadExt, AsyncWriteExt, BufReader},
    sync::Semaphore,
    time::timeout,
  },
};

#[tokio::test]
async fn malformed_handshake_reports_decode_failure() {
  let reader = Reader::new(&b"malformed\n"[..]);
  let connection = Connection::new(reader, tokio::io::sink());
  assert!(matches!(
    connection.handshake().await,
    Err(crate::HostError::Json(_))
  ));
}

/// EOF must release the host even if the client never reads the handshake.
#[tokio::test(start_paused = true)]
async fn eof_abandons_a_stalled_writer() -> Result<()> {
  let input = serde_json::to_vec(&forge_protocol::message::Request::new(
    1,
    "host.initialize",
    serde_json::json!({ "protocol_version": crate::WIRE_VERSION }),
  )?)?;
  let reader = Reader::new(std::io::Cursor::new(input));
  let (output, _editor_frames) = tokio::io::duplex(1);
  let connection = Connection::new(reader, output);
  let run = async {
    let (connection, config) = connection.handshake().await?;
    let services = crate::services::Services::new(config)?.connect(connection.sender());
    let router = services.router();
    crate::Server { connection, services, router }.run().await
  };

  // Outer guard on the paused clock; it fires only if shutdown never ends.
  timeout(SHUTDOWN_DEADLINE * 10, run)
    .await
    .context("shutdown waited on undrained output forever")?
}

#[derive(serde::Serialize)]
struct Payload {
  text: String,
}

fn large_payload() -> Payload {
  // Exceed the former 16 MiB limit without involving feature-specific paging.
  Payload { text: "a".repeat(16 * 1024 * 1024) + "\n最後" }
}

#[tokio::test]
async fn writer_sends_a_large_response_as_one_line() -> Result<()> {
  let payload = large_payload();
  let reply = write_message(Response::success(29, &payload)?).await?;
  assert_eq!(reply["id"], 29);
  assert!(reply["result"]["text"].as_str() == Some(payload.text.as_str()));
  Ok(())
}

#[tokio::test]
async fn writer_sends_a_large_session_event_as_one_line() -> Result<()> {
  let payload = large_payload();
  let event = SessionEvent::new("garden".into(), SessionEventName::StateChanged, &payload)?;
  let session = write_message(event).await?;
  assert_eq!(session["session_id"], "garden");
  assert!(session["payload"]["text"].as_str() == Some(payload.text.as_str()));
  Ok(())
}

#[tokio::test]
async fn writer_sends_a_large_document_update_as_one_line() -> Result<()> {
  let payload = large_payload();
  let event = DocumentEvent::new("orchard".into(), DocumentEventName::StatusChanged, &payload)?;
  let document = write_message(event).await?;
  assert_eq!(document["document"], "orchard");
  assert!(document["payload"]["text"].as_str() == Some(payload.text.as_str()));
  Ok(())
}

#[tokio::test]
async fn writer_compacts_pre_encoded_results_and_preserves_escaped_newlines() -> Result<()> {
  // A RawValue can carry formatting newlines that would split a JSON line.
  let payload = serde_json::value::RawValue::from_string(
    r#"{
      "text": "Order\nPlant"
    }"#.into(),
  )?;
  let reply = write_message(Response::from_encoded(31, payload)).await?;
  assert_eq!(reply["id"], 31);
  assert_eq!(reply["result"]["text"], "Order\nPlant");
  Ok(())
}

/// A later request can fail while the first is still running.
#[tokio::test]
async fn messages_reply_in_completion_order_with_their_own_ids() -> Result<()> {
  let input = b"{\"id\":3,\"method\":\"git.initialize\"}\n{\"id\":7,\"method\":\"history.prune\"}\n";
  let (output, stream) = tokio::io::duplex(1024);
  let (mut client, requests) = tokio::io::duplex(256);
  let connection = Connection::new(Reader::new(BufReader::new(requests)), output);
  let mut router = crate::router::Router::default();
  let release = std::sync::Arc::new(tokio::sync::Notify::new());
  let gate = release.clone();
  router.register("git.initialize", Box::new(move |context, request| {
    let gate = gate.clone();
    Ok(Box::pin(async move {
      gate.notified().await;
      Ok(context.reply(request.method).await?)
    }))
  }));
  router.register("history.prune", Box::new(|_, _| {
    Ok(Box::pin(async { Err(crate::HostError::Rejected("unavailable".into())) }))
  }));
  let server = tokio::spawn(async move { connection.run(&router).await });
  client.write_all(input).await?;

  let mut lines = BufReader::new(stream).lines();
  let failure: serde_json::Value = serde_json::from_str(&lines.next_line().await?.context("error reply")?)?;
  release.notify_one();
  let success: serde_json::Value = serde_json::from_str(&lines.next_line().await?.context("success reply")?)?;
  assert_eq!(failure["id"], 7);
  assert_eq!(failure["error"]["code"], "request_failed");
  assert_eq!(success["id"], 3);
  assert_eq!(success["result"], "git.initialize");
  client.shutdown().await?;
  server.await?
}

#[tokio::test]
async fn result_encoding_failure_keeps_the_request_id() -> Result<()> {
  let (mut client, input) = tokio::io::duplex(256);
  let (output, stream) = tokio::io::duplex(1024);
  let connection = Connection::new(Reader::new(BufReader::new(input)), output);
  let mut router = crate::router::Router::default();
  router.register("history.prune", Box::new(|context, _| Ok(Box::pin(async move {
    let invalid = std::collections::BTreeMap::from([((1, 2), "seed")]);
    Ok(context.reply(invalid).await?)
  }))));
  let server = tokio::spawn(async move { connection.run(&router).await });
  client.write_all(b"{\"id\":31,\"method\":\"history.prune\"}\n").await?;
  let mut lines = BufReader::new(stream).lines();
  let response: Response = codec::from_str(&lines.next_line().await?.context("missing reply")?)?;
  assert_eq!(response.id, 31);
  assert_eq!(response.error().unwrap().code, "result_encoding_failed");
  client.shutdown().await?;
  server.await?
}

#[tokio::test]
async fn panicked_command_ends_the_connection() -> Result<()> {
  let (mut client, input) = tokio::io::duplex(256);
  let connection = Connection::new(Reader::new(BufReader::new(input)), tokio::io::sink());
  let mut router = crate::router::Router::default();
  router.register("history.prune", Box::new(|_, _| Ok(Box::pin(async { panic!("test panic") }))));
  client.write_all(b"{\"id\":19,\"method\":\"history.prune\"}\n").await?;

  let error = connection.run(&router).await.unwrap_err();
  assert!(matches!(error, crate::HostError::Join(error) if error.is_panic()));
  Ok(())
}

/// A process pipe cannot force one-byte reads or guarantee which requests arrive together.
#[tokio::test]
async fn reads_utf8_and_a_final_unterminated_request() -> Result<()> {
  let input = concat!(
    "{\"id\":1,\"method\":\"garden\",\"params\":\"\u{1F331}\"}\n",
    "{\"id\":2,\"method\":\"harvest\"}"
  );
  for capacity in [1, input.len()] {
    let mut reader = Reader::new(BufReader::with_capacity(capacity, input.as_bytes()));
    let first = reader.next().await?.expect("first request");
    assert_eq!(first.request.params, "\u{1F331}");
    assert_eq!(reader.next().await?.expect("last request").request.id, 2);
    assert!(reader.next().await?.is_none());
  }
  Ok(())
}

/// Force the request loop to lose a select race after consuming a partial request.
/// The editor cannot observe when the host has consumed that prefix over stdio.
#[tokio::test]
async fn cancelled_read_retains_partial_request() -> Result<()> {
  let (mut writer, stream) = tokio::io::duplex(64);
  let mut reader = Reader::new(BufReader::with_capacity(2, stream));
  writer.write_all(br#"{"id":1,"method":"gar"#).await?;
  tokio::select! {
    biased;
    _ = reader.next() => panic!("partial request completed"),
    _ = tokio::task::yield_now() => {}
  }
  writer.write_all(b"den\"}\n").await?;
  let request = reader.next().await?.expect("completed request");
  assert_eq!(request.request.method, "garden");
  Ok(())
}

async fn write_message(message: impl Into<OutboundMessage>) -> Result<serde_json::Value> {
  let (sender, receiver) = channel();
  sender.send(message).await?;
  drop(sender);

  let capacity = Arc::new(Semaphore::new(forge_protocol::MAX_PENDING_FRAMES));
  let mut bytes = Vec::new();
  Writer::new(&mut bytes, receiver, capacity).run().await?;
  assert_eq!(bytes.pop(), Some(b'\n'));
  assert!(!bytes.contains(&b'\n'));
  Ok(codec::from_slice(&bytes)?)
}
