use {
  super::message_channel::Reader,
  crate::{
    error::{Context, Result},
    services::{SHUTDOWN_DEADLINE, Services},
  },
  tokio::{io::{AsyncBufReadExt, AsyncWriteExt, BufReader}, time::timeout},
};

#[tokio::test]
async fn malformed_handshake_reports_decode_failure() {
  let mut reader = Reader::new(&b"malformed\n"[..]);
  let error = reader.next()
    .await
    .err()
    .expect("malformed request");
  assert!(matches!(error, crate::HostError::Json(_)));
}

/// An editor that never drains output cannot hold shutdown past the
/// cancellation deadline that follows the connection deadline; the host
/// reports the stall and releases stdio. Only the in-process clock can advance
/// the deadlines while the one-byte output pipe stays blocked.
#[tokio::test(start_paused = true)]
async fn shutdown_ends_after_cancellation_deadline_when_output_never_drains() -> Result<()> {
  let mut input = serde_json::to_vec(&forge_protocol::message::Request::new(
    1,
    "host.initialize",
    serde_json::json!({ "protocol_version": crate::WIRE_VERSION }),
  )?)?;
  input.extend_from_slice(b"\n{\"id\":2,\"method\":\"host.shutdown\"}\n");
  let reader = Reader::new(std::io::Cursor::new(input));
  let (output, _editor_frames) = tokio::io::duplex(1);
  let channel = super::MessageChannel::new(reader, output);
  let mut connection = super::Connection::new(channel);
  let services = connection.handshake(|request| Services::new(request.config))
    .await?.context("expected handshake")?.connect(connection.sender());
  let (_, shutdown) = connection.receive().await?.context("expected shutdown")?;

  // Outer guard on the paused clock; it fires only if shutdown never ends.
  let ended = timeout(SHUTDOWN_DEADLINE * 10, super::super::shutdown::drain(&mut connection, &services, Ok(Some(shutdown))))
    .await
    .context("shutdown waited on undrained output forever")?;
  let error = ended.expect_err("an undrained terminal response is a shutdown failure");
  assert!(format!("{error:#}").contains("cancellation deadline"), "{error:#}");
  Ok(())
}

/// A later request can complete while the first still owns its reply sender.
#[tokio::test]
async fn messages_reply_in_completion_order_with_their_own_ids() -> Result<()> {
  let input = b"{\"id\":3,\"method\":\"garden\"}\n{\"id\":7,\"method\":\"harvest\"}\n";
  let (output, stream) = tokio::io::duplex(1024);
  let mut channel = super::MessageChannel::new(Reader::new(&input[..]), output);
  let (first, _) = channel.receive().await?.context("first message")?;
  let (_, second) = channel.receive().await?.context("second message")?;
  let message = forge_protocol::Message::<_, String>::new(
    first.request.id, first.session_id, first.request.method, channel.sink().clone(),
  );
  super::Reply::finish_request(
    second.id, channel.sink().clone(), Err(crate::HostError::Rejected("unavailable".into())),
  ).await?;
  let result = message.request().clone();
  message.reply(result).await?;

  let mut lines = BufReader::new(stream).lines();
  let failure: serde_json::Value = serde_json::from_str(&lines.next_line().await?.context("error reply")?)?;
  let success: serde_json::Value = serde_json::from_str(&lines.next_line().await?.context("success reply")?)?;
  assert_eq!(failure["id"], 7);
  assert_eq!(failure["error"]["code"], "request_failed");
  assert_eq!(success["id"], 3);
  assert_eq!(success["result"], "garden");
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
