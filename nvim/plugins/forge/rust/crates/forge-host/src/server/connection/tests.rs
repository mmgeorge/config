use {
  super::{Connection, Reader, Writer},
  crate::{
    error::{Context, Result},
    services::SHUTDOWN_DEADLINE,
  },
  tokio::{io::{AsyncBufReadExt, AsyncWriteExt, BufReader}, time::timeout},
};

#[tokio::test]
async fn malformed_handshake_reports_decode_failure() {
  let reader = Reader::new(&b"malformed\n"[..]);
  let mut connection = test_connection(reader, tokio::io::sink());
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
  let mut connection = test_connection(reader, output);
  let run = async {
    let Some(config) = connection.handshake().await? else {
      panic!("input ended before the handshake");
    };
    let services = crate::services::Services::new(config)?.connect(connection.sender());
    let router = services.router();
    crate::Server { connection, services, router }.run().await
  };

  // Outer guard on the paused clock; it fires only if shutdown never ends.
  timeout(SHUTDOWN_DEADLINE * 10, run)
    .await
    .context("shutdown waited on undrained output forever")?
}

#[tokio::test]
async fn rejected_requests_follow_reserved_frames() -> Result<()> {
  use forge_protocol::{RESERVED_CONTROL_RECORDS, message::Response};
  let (output, stream) = tokio::io::duplex(4096);
  let connection = test_connection(Reader::new(tokio::io::empty()), output);
  for id in 0..RESERVED_CONTROL_RECORDS {
    connection.sender().try_send_control(id)?;
  }
  assert_eq!(connection.sender().try_send_control(0).unwrap_err().kind(), std::io::ErrorKind::WouldBlock);
  for id in [41, 42] {
    connection.writer.reject(Response::failure(id, "invalid_request", "missing title"))?;
  }
  let mut lines = BufReader::new(stream).lines();
  for id in 0..RESERVED_CONTROL_RECORDS {
    assert_eq!(lines.next_line().await?.unwrap(), id.to_string());
  }
  for id in [41, 42] {
    let reply: Response = serde_json::from_str(&lines.next_line().await?.unwrap())?;
    assert_eq!(reply.id, id);
    assert_eq!(reply.error().unwrap().code, "invalid_request");
  }
  Ok(())
}

/// A later request can fail while the first is still running.
#[tokio::test]
async fn messages_reply_in_completion_order_with_their_own_ids() -> Result<()> {
  let input = b"{\"id\":3,\"method\":\"git.initialize\"}\n{\"id\":7,\"method\":\"history.prune\"}\n";
  let (output, stream) = tokio::io::duplex(1024);
  let mut connection = test_connection(Reader::new(&input[..]), output);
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
  for _ in 0..2 {
    let request = connection.receive().await?.context("expected request")?;
    connection.spawn(request, &router)?;
  }

  let mut lines = BufReader::new(stream).lines();
  let failure: serde_json::Value = serde_json::from_str(&lines.next_line().await?.context("error reply")?)?;
  release.notify_one();
  let success: serde_json::Value = serde_json::from_str(&lines.next_line().await?.context("success reply")?)?;
  assert_eq!(failure["id"], 7);
  assert_eq!(failure["error"]["code"], "request_failed");
  assert_eq!(success["id"], 3);
  assert_eq!(success["result"], "git.initialize");
  Ok(())
}

#[tokio::test]
async fn panicked_command_reports_its_id_and_allows_reuse() -> Result<()> {
  let (mut client, input) = tokio::io::duplex(256);
  let (output, stream) = tokio::io::duplex(1024);
  let mut connection = test_connection(Reader::new(BufReader::new(input)), output);
  let mut router = crate::router::Router::default();
  router.register("history.prune", Box::new(|_, _| Ok(Box::pin(async { panic!("test panic") }))));
  client.write_all(b"{\"id\":19,\"method\":\"history.prune\"}\n").await?;
  let request = connection.receive().await?.context("expected request")?;
  connection.spawn(request, &router)?;
  let mut lines = BufReader::new(stream).lines();
  let line = tokio::select! {
    line = lines.next_line() => line?.context("missing panic response")?,
    _ = connection.receive() => panic!("connection stopped while waiting for the next request"),
  };
  let failure: forge_protocol::message::Response = serde_json::from_str(&line)?;
  assert_eq!(failure.id, 19);
  assert_eq!(failure.error().context("missing error")?.code, "request_failed");
  client.write_all(b"{\"id\":19,\"method\":\"git.initialize\"}\n").await?;
  assert_eq!(connection.receive().await?.context("expected reused ID")?.request.id, 19);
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

fn test_connection(reader: Reader, output: impl tokio::io::AsyncWrite + Unpin + Send + 'static) -> Connection {
  Connection { reader, writer: Writer::new(output), tasks: tokio_util::task::JoinMap::new() }
}
