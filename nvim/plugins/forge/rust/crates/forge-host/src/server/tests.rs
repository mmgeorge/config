use {
  super::{Server, reader::Reader},
  crate::{
    error::{Context, Result},
    router::IncomingRequest,
    rpc::HandshakeRequest,
    services::{SHUTDOWN_DEADLINE, Services},
  },
  forge_harness::session::ordering::SessionOrder,
  tokio::{io::{AsyncWriteExt, BufReader}, sync::oneshot, time::timeout},
  forge_protocol::{RpcRequest, message::Request},
};

/// A test-local gate holds the decoded question before reaching its owner.
/// The public adapter has no pre-enqueue wait to control over stdio.
#[tokio::test]
async fn question_admission_precedes_later_mutations() -> Result<()> {
  use std::{future::poll_fn, task::Poll};

  let services = Services::new()?;
  let mut session_order = SessionOrder::default();
  let mut ticket = |id, session: &str, method| -> Result<_> {
    let operation = crate::router::admit(&services, IncomingRequest {
      session_id: Some(session.to_owned()),
      request: forge_protocol::message::Request::new(id, method, ())?,
    })?;
    Ok(
      operation
        .ordered_session()
        .map(|id| session_order.ticket(id)),
    )
  };
  let question =
    ticket(1, "first", "session.active.question.answer")?.context("question must be ordered")?;
  let cancelled = ticket(2, "first", "session.active.command.apply")?;
  let later =
    ticket(5, "first", "session.active.command.apply")?.context("mutation must be ordered")?;
  assert!(ticket(3, "first", "session.active.input.get")?.is_none());
  let other = ticket(4, "second", "session.active.command.apply")?
    .context("other session mutation must be ordered")?;

  let (release, gate) = oneshot::channel();
  let sent = std::cell::Cell::new(false);
  let deciding = question.run(async {
    gate.await?;
    sent.set(true);
    Ok::<_, crate::HostError>(())
  });
  let following = later.run(async {
    assert!(sent.get(), "a mutation passed the pending question");
  });
  tokio::pin!(deciding, following);

  assert!(poll_fn(|cx| Poll::Ready(deciding.as_mut().poll(cx).is_pending())).await);
  assert!(poll_fn(|cx| Poll::Ready(following.as_mut().poll(cx).is_pending())).await);
  other.run(async {}).await;
  drop(cancelled);
  assert!(poll_fn(|cx| Poll::Ready(following.as_mut().poll(cx).is_pending())).await);
  release.send(()).expect("test owns the question gate");
  deciding.await?;
  following.await;
  Ok(())
}

#[tokio::test]
async fn malformed_handshake_reports_decode_failure() {
  let mut reader = Reader::new(&b"malformed\n"[..]);
  let error = Server::handshake(&mut reader)
    .await
    .err()
    .expect("malformed request");
  assert!(matches!(error, crate::HostError::Json(_)));
}

#[tokio::test]
async fn eof_before_handshake_reports_disconnect() {
  let mut reader = Reader::new(tokio::io::empty());
  let error = Server::handshake(&mut reader)
    .await
    .err()
    .expect("missing handshake");
  assert!(matches!(error, crate::HostError::Rejected(message) if message == "Client disconnected before handshake"));
}

/// Process exit would hide a failed configuration leaving repository admission open.
#[tokio::test]
async fn rejected_configuration_closes_runtime_admission() -> Result<()> {
  let services = Services::new()?;
  let repositories = services.repositories.clone();
  let options = HandshakeRequest {
    protocol_version: crate::WIRE_VERSION,
    math_converter: Some(vec!["relative-converter".into()]),
    ..HandshakeRequest::default()
  };
  let trace = IncomingRequest { request: handshake_request()?, session_id: None }.trace();
  let connection = Server::connect(services, options, trace, tokio::io::sink()).await?;
  assert!(connection.is_none());
  let error = repositories
    .open(std::env::current_dir()?)
    .await
    .err()
    .expect("admission closed");
  assert!(error.to_string().contains("closed"));
  Ok(())
}

/// An editor that never drains output cannot hold shutdown past the
/// cancellation deadline that follows the connection deadline; the host
/// reports the stall and releases stdio. Only the in-process clock can advance
/// the deadlines while the one-byte output pipe stays blocked.
#[tokio::test(start_paused = true)]
async fn shutdown_ends_after_cancellation_deadline_when_output_never_drains() -> Result<()> {
  let reader = Reader::new(tokio::io::empty());
  let incoming = IncomingRequest { request: handshake_request()?, session_id: None };
  let trace = incoming.trace();
  let request = HandshakeRequest::try_from(incoming.request)?;
  let (output, _editor_frames) = tokio::io::duplex(1);
  let (services, writer) = Server::connect(Services::new()?, request, trace, output)
    .await?
    .context("expected successful initialization")?;
  let mut server = Server { services, reader, writer, tasks: Default::default() };
  let shutdown = IncomingRequest { request: shutdown_request()?, session_id: None }.trace();

  // Outer guard on the paused clock; it fires only if shutdown never ends.
  let ended = timeout(SHUTDOWN_DEADLINE * 10, server.shutdown(Ok(Some(shutdown))))
    .await
    .context("shutdown waited on undrained output forever")?;
  let error = ended.expect_err("an undrained terminal response is a shutdown failure");
  assert!(format!("{error:#}").contains("cancellation deadline"), "{error:#}");
  Ok(())
}

fn handshake_request() -> serde_json::Result<Request> {
  HandshakeRequest {
    protocol_version: crate::WIRE_VERSION,
    ..HandshakeRequest::default()
  }
  .into_request(1)
}

fn shutdown_request() -> serde_json::Result<Request> {
  Request::new(2, "host.shutdown", serde_json::json!({}))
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
    let first = reader.next_request().await?.expect("first request");
    assert_eq!(first.request.params, "\u{1F331}");
    assert_eq!(reader.next_request().await?.expect("last request").request.id, 2);
    assert!(reader.next_request().await?.is_none());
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
    _ = reader.next_request() => panic!("partial request completed"),
    _ = tokio::task::yield_now() => {}
  }
  writer.write_all(b"den\"}\n").await?;
  let request = reader.next_request().await?.expect("completed request");
  assert_eq!(request.request.method, "garden");
  Ok(())
}
