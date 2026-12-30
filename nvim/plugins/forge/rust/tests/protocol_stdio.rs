use std::process::{ExitStatus, Stdio};

mod support;
use {
  forge_buffer::{
    block::BufferBlock,
    identity::{BlockId, TargetId},
    width::WidthProfile,
  },
  forge_harness::session::provider::mock_response::{MockReply, MockResponseCommand},
  forge_host::handshake::{HandshakeRequest, HandshakeResponse, VersionMismatch},
  forge_markdown::{PreviewRequest, SourceStyleRequest},
  forge_protocol::{message::Response, outbound},
  forge_test::protocol::input::GetState,
  support::{HostRequest, SessionOpening, credit, handshake_request, initialize, result, routed},
  tokio::io::{AsyncBufReadExt, AsyncWriteExt, BufReader},
};

struct HostProcess {
  process: tokio::process::Child,
  input: Option<tokio::process::ChildStdin>,
  output: BufReader<tokio::process::ChildStdout>,
}

impl HostProcess {
  fn launch() -> Self {
    let mut process = tokio::process::Command::new(support::executable())
      .stdin(Stdio::piped())
      .stdout(Stdio::piped())
      .stderr(Stdio::inherit())
      .kill_on_drop(true)
      .spawn()
      .unwrap();
    let input = process.stdin.take();
    let output = BufReader::new(process.stdout.take().unwrap());
    Self { process, input, output }
  }

  async fn start() -> Self {
    Self::start_with(handshake_request()).await
  }

  async fn start_with(handshake: HandshakeRequest) -> Self {
    let mut host = Self::launch();
    host.send(routed(1, None, handshake)).await;
    let handshake: HandshakeResponse = result(&host.response(1).await);
    assert_eq!(handshake.protocol_version, forge_host::WIRE_VERSION);
    host
  }

  async fn send(&mut self, request: impl serde::Serialize) {
    let mut frame = forge_protocol::codec::to_vec(&request).unwrap();
    frame.push(b'\n');
    self
      .input
      .as_mut()
      .unwrap()
      .write_all(&frame)
      .await
      .unwrap();
  }

  async fn send_unknown_methods(&mut self, count: usize) {
    for id in 2..=count as u64 + 1 {
      self.send(forge_protocol::message::Request::new(id, "unknown.method", ()).unwrap()).await;
    }
  }

  async fn read(&mut self, return_credit: bool) -> outbound::Message {
    let mut frame = Vec::new();
    self.output.read_until(b'\n', &mut frame).await.unwrap();
    assert!(frame.ends_with(b"\n"), "host closed before a complete message");
    let message: outbound::Message = forge_protocol::codec::from_slice(&frame).unwrap();
    if return_credit && self.input.is_some() {
      self.send(credit(1)).await;
    }
    message
  }

  async fn response(&mut self, id: u64) -> Response {
    loop {
      if let outbound::Message::Response(response) = self.read(true).await {
        assert_eq!(response.id, id, "unexpected response: {response:?}");
        return response;
      }
    }
  }

  /// Leave request 3 in flight on a hold that no prompt ever reaches. Prompt
  /// submission now answers at owner acceptance, so a mock hold wait is the
  /// request that stays active until the connection cancels it.
  async fn start_blocked_request(&mut self, workspace: &std::path::Path, data: &std::path::Path) {
    self
      .send(routed(2, None, initialize(workspace, data, "eof-test")))
      .await;
    let opened: SessionOpening = result(&self.response(2).await);
    let session = opened.session.unwrap().details;
    let owner = Some(session.id.as_str());
    self
      .send(routed(4, owner, MockResponseCommand::Hold {
        mode: None,
        any_session: false,
      }))
      .await;
    let MockReply::Held { id } = result(&self.response(4).await)
    else {
      panic!("mock hold was not armed")
    };
    self
      .send(routed(3, owner, MockResponseCommand::Wait { id }))
      .await;
    self.send(routed(5, owner, GetState {})).await;
    self.response(5).await;
  }

  async fn finish(mut self) -> (Vec<outbound::Message>, ExitStatus) {
    self.input.take();
    let mut messages = Vec::new();
    loop {
      let mut frame = Vec::new();
      if self.output.read_until(b'\n', &mut frame).await.unwrap() == 0 {
        break;
      }
      // Disconnect can interrupt an in-progress write.
      if !frame.ends_with(b"\n") {
        break;
      }
      assert!(messages.len() < forge_protocol::MAX_PENDING_FRAMES * 2);
      messages.push(forge_protocol::codec::from_slice(&frame).unwrap());
    }
    let status = self.process.wait().await.unwrap();
    (messages, status)
  }
}

#[tokio::test]
async fn closing_input_before_handshake_fails_without_a_reply() {
  let (messages, status) = HostProcess::launch().finish().await;
  assert!(!status.success(), "{status}");
  assert!(messages.is_empty());
}

#[tokio::test]
async fn prune_preserves_a_live_session_and_works_before_harness_opens() {
  use forge_harness::history::{PruneHistory, PruneReport};

  let data = tempfile::tempdir().unwrap();
  let workspace = tempfile::tempdir().unwrap();
  let mut host = HostProcess::launch();
  let mut handshake = handshake_request();
  handshake.config.history_data_root = Some(data.path().to_owned());
  host.send(routed(1, None, handshake)).await;
  let _: HandshakeResponse = result(&host.response(1).await);
  host.send(routed(2, None, PruneHistory {})).await;
  let cold: PruneReport = result(&host.response(2).await);
  assert_eq!(cold.removed_objects, Some(0));
  host
    .send(routed(3, None, initialize(workspace.path(), data.path(), "orchard")))
    .await;
  let opened: SessionOpening = result(&host.response(3).await);
  let session = opened.session.unwrap().details;
  host.send(routed(4, None, PruneHistory {})).await;
  let live: PruneReport = result(&host.response(4).await);
  assert!(live.current_failure.is_none());
  assert_eq!(live.removed_objects, None);
  host.send(routed(5, Some(&session.id), GetState {})).await;
  assert!(host.response(5).await.error().is_none());
  assert!(host.finish().await.1.success());
}

#[tokio::test]
async fn diagram_render_uses_only_the_host_handshake() {
  use {
    base64::{Engine, engine::general_purpose::STANDARD},
    forge_diagram::{RenderRequest, RenderResult},
  };

  let mut host = HostProcess::start().await;
  let request = RenderRequest {
    id: 1,
    source: "flowchart LR\nSeed --> Sprout".into(),
    grid: None,
  };
  host.send(routed(2, None, request)).await;
  let image: RenderResult = result(&host.response(2).await);
  let png = STANDARD.decode(image.png_base64).unwrap();
  assert!(png.starts_with(b"\x89PNG\r\n\x1a\n"));
  assert!(host.finish().await.1.success());
}

#[tokio::test]
async fn extra_acknowledgements_leave_the_connection_open() {
  let mut host = HostProcess::start().await;
  // Startup already acknowledged the only response.
  host.send(credit(0)).await;
  host.send(credit(1)).await;
  host.send_unknown_methods(1).await;
  assert_eq!(host.response(2).await.error().unwrap().code, "request_failed");
  assert!(host.finish().await.1.success());
}

#[tokio::test]
async fn malformed_revision_request_gets_one_correlated_error_and_keeps_the_host_open() {
  let mut host = HostProcess::start().await;
  let invalid = forge_protocol::message::Request::new(37, "repository.revision.list", ()).unwrap();
  host.send(invalid).await;
  let rejected = host.response(37).await;
  assert_eq!(rejected.error().unwrap().code, "request_failed");

  let cache = tempfile::tempdir().unwrap();
  let request = forge_git::rpc::InitializeGit { cache_path: cache.path().join("location.json") };
  host.send(routed(38, None, request)).await;
  let _: forge_git::rpc::CacheStatus = result(&host.response(38).await);
  let (messages, status) = host.finish().await;
  assert!(messages.is_empty());
  assert!(status.success());
}

#[tokio::test]
async fn stdio_and_embedded_configuration_preserve_the_request_id_and_update_session_policy() {
  use {
    forge_harness::{
      protocol::configuration::{ConfigurationReceipt, ConfigurationState},
      session::ApprovalMode,
    },
    forge_protocol::RpcRequest,
    forge_test::{
      SessionFixture,
      protocol::{input::ActiveState, settings::ConfigureSession},
    },
  };

  let id = 43;
  let configure = || ConfigureSession::default()
    .approval_mode(ApprovalMode::Allow)
    .session_policy();
  let mut embedded = SessionFixture::builder().open().await.unwrap();
  let client = &mut embedded.client;
  client.reserve_request(
    Some(&embedded.session),
    configure().into_request(id).unwrap(),
    &client.sink,
  ).unwrap().await.unwrap();
  let response = client.response(id).await.unwrap();
  assert_eq!(response.id, id);
  let embedded_reply: ConfigurationReceipt = result(&response);
  let embedded_policy = client.state(&embedded.session).await.unwrap().session.details.settings.approval_mode;
  embedded.shutdown().await.unwrap();

  let workspace = tempfile::tempdir().unwrap();
  let data = tempfile::tempdir().unwrap();
  let mut host = HostProcess::start().await;
  host.send(routed(2, None, initialize(workspace.path(), data.path(), "policy-test"))).await;
  let opened: SessionOpening = result(&host.response(2).await);
  let session = opened.session.unwrap().details.id;
  host.send(routed(id, Some(&session), configure())).await;
  let stdio_reply: ConfigurationReceipt = result(&host.response(id).await);
  host.send(routed(44, Some(&session), GetState {})).await;
  let stdio_state: ActiveState = result(&host.response(44).await);
  assert_eq!(embedded_reply.state, ConfigurationState::Completed);
  assert_eq!(stdio_reply.state, embedded_reply.state);
  assert_eq!(embedded_policy, ApprovalMode::Allow);
  assert_eq!(stdio_state.session.details.settings.approval_mode, embedded_policy);
  assert!(host.finish().await.1.success());
}

#[tokio::test]
async fn malformed_json_ends_the_connection_without_a_reply() {
  let mut host = HostProcess::start().await;
  host.input.as_mut().unwrap().write_all(b"not a request\n").await.unwrap();
  let (messages, status) = host.finish().await;
  assert!(messages.is_empty());
  assert!(!status.success());
}

#[tokio::test]
async fn broken_stdout_ends_the_connection_while_stdin_is_open() {
  let mut host = HostProcess::start().await;
  drop(host.output);
  host.input.as_mut().unwrap().write_all(b"{\"id\":2,\"method\":\"unknown.method\"}\n").await.unwrap();

  let status = host.process.wait().await.unwrap();
  assert!(!status.success(), "{status}");
}

#[tokio::test]
async fn saturated_output_delays_rejections_without_closing_the_connection() {
  let mut host = HostProcess::start().await;
  // Withhold acknowledgements past both the receive window and the outbound queue.
  let window = forge_protocol::MAX_PENDING_FRAMES;
  let rejected = 2 * window + 64;
  host.send_unknown_methods(rejected).await;

  for received in 1..=rejected {
    let outbound::Message::Response(response) = host.read(false).await else {
      panic!("expected a rejection");
    };
    assert_eq!(response.id, received as u64 + 1);
    assert_eq!(response.error().unwrap().code, "request_failed");
    if received % window == 0 {
      host.send(credit(window)).await;
    }
  }
  let (messages, status) = host.finish().await;
  assert!(messages.is_empty());
  assert!(status.success());
}

#[tokio::test]
async fn eof_exits_with_output_waiting_for_credit() {
  let mut host = HostProcess::start().await;
  let window = forge_protocol::MAX_PENDING_FRAMES;
  host.send_unknown_methods(window + 1).await;
  for _ in 0..window {
    let outbound::Message::Response(response) = host.read(false).await else {
      panic!("expected a rejection");
    };
    assert_eq!(response.error().unwrap().code, "request_failed");
  }

  // The extra reply has no credit. Closing stdin must release the blocked writer.
  let (messages, status) = host.finish().await;
  assert!(messages.is_empty());
  assert!(status.success(), "{status}");
}

#[tokio::test]
async fn handshake_settings_stay_flat_and_reject_unknown_fields() {
  let mut request = handshake_request();
  request.config.status_send_timing = true;
  let mut message = routed(9, None, request);
  assert_eq!(message.params["status_delivery_timing"], true);
  assert!(message.params.get("config").is_none());

  message.params["unknown_option"] = true.into();
  let mut host = HostProcess::launch();
  host.send(message).await;
  let (messages, status) = host.finish().await;
  assert!(!status.success());
  let [outbound::Message::Response(response)] = messages.as_slice() else {
    panic!("expected one rejection");
  };
  assert_eq!(response.id, 9);
  assert_eq!(response.error().unwrap().code, "invalid_request");
}

#[tokio::test]
async fn repository_preferences_are_available_before_session_initialization() {
  let mut host = HostProcess::start().await;
  let directory = tempfile::tempdir().unwrap();
  let path = directory.path().join("config.toml");
  std::fs::write(&path, "[settings]\ndiff_delimiters = false\n").unwrap();
  let request = forge_protocol::message::Request::new(
    2,
    "repository.preferences",
    serde_json::json!({ "paths": [path] }),
  ).unwrap();
  host.send(request).await;
  let settings: serde_json::Value = result(&host.response(2).await);
  assert_eq!(settings["diff_delimiters"], false);
  let (remaining, status) = host.finish().await;
  assert!(status.success());
  assert!(remaining.is_empty());
}

#[tokio::test]
async fn git_cache_initialization_is_a_separate_host_request() {
  use forge_git::rpc::{CacheStatus, InitializeGit};

  let mut host = HostProcess::start().await;
  host.send(routed(8, None, InitializeGit { cache_path: "relative".into() })).await;
  let failure = host.response(8).await;
  assert_eq!(failure.error().unwrap().code, "request_failed");
  let data = tempfile::tempdir().unwrap();
  let request = InitializeGit { cache_path: data.path().join("location.json") };
  host.send(routed(2, None, request)).await;
  let _: CacheStatus = result(&host.response(2).await);
  let (remaining, status) = host.finish().await;
  assert!(status.success());
  assert!(remaining.is_empty());
}

#[tokio::test]
async fn handshake_parameters_cannot_initialize_a_different_method() {
  let mut host = HostProcess::launch();
  let mut request = routed(3, None, handshake_request());
  request.method = "git.initialize".into();
  host.send(request).await;
  let (messages, status) = host.finish().await;
  assert!(!status.success());
  let [outbound::Message::Response(response)] = messages.as_slice() else {
    panic!("expected one rejection");
  };
  assert_eq!(response.id, 3);
  assert_eq!(response.error().unwrap().code, "invalid_request");
}

#[tokio::test]
async fn invalid_converter_receives_a_rejection_before_exit() {
  let mut host = HostProcess::launch();
  let mut request = handshake_request();
  request.config.math_converter = Some(vec!["relative-converter".into()]);
  host.send(routed(7, None, request)).await;
  let (messages, status) = host.finish().await;
  assert!(!status.success());
  let [outbound::Message::Response(response)] = messages.as_slice() else {
    panic!("expected one rejection");
  };
  assert_eq!(response.id, 7);
  assert_eq!(response.error().unwrap().code, "invalid_request");
}

#[tokio::test]
async fn relative_history_root_is_rejected_before_the_host_exits() {
  let mut host = HostProcess::launch();
  let mut request = handshake_request();
  request.config.history_data_root = Some("local-history".into());
  host.send(routed(7, None, request)).await;
  let outbound::Message::Response(response) = host.read(false).await else {
    panic!("expected initialization rejection");
  };
  assert_eq!(response.id, 7);
  let error = response.error().expect("relative root was accepted");
  assert_eq!(error.code, "invalid_request");
  assert!(error.message.contains("absolute path"));
  assert!(!host.process.wait().await.unwrap().success());
}

#[tokio::test]
async fn mismatched_editors_receive_the_embedded_version_before_host_exit() {
  let version = forge_host::WIRE_VERSION;
  for editor_version in [version.checked_sub(1), Some(version + 1)]
    .into_iter()
    .flatten()
  {
    let mut host = HostProcess::launch();
    tokio::time::timeout(std::time::Duration::from_secs(3), async {
      let mut request = routed(1, None, HandshakeRequest {
        protocol_version: editor_version,
        ..HandshakeRequest::default()
      });
      // A newer editor may send fields that this host cannot deserialize.
      if editor_version > version {
        request.params["future_option"] = true.into();
      }
      host.send(request).await;
      // Rejection ends the connection before transport credit starts.
      let outbound::Message::Response(response) = host.read(false).await
      else {
        panic!("missing mismatch reply")
      };
      assert_eq!(response.id, 1);
      let error = response.error().unwrap();
      assert_eq!(error.code, "protocol_mismatch");
      assert_eq!(
        error.message,
        "Forge client and host wire versions differ. Rebuild Forge and restart the client."
      );
      let mismatch: VersionMismatch = error.details().unwrap().unwrap();
      assert_eq!(mismatch.expected_version, forge_host::WIRE_VERSION);
      assert!(!host.process.wait().await.unwrap().success());
    })
    .await
    .expect("host did not reject the mismatched editor and exit");
  }
}

#[tokio::test]
async fn disconnect_with_a_status_log_skips_pending_replies() {
  let workspace = tempfile::tempdir().unwrap();
  let data = tempfile::tempdir().unwrap();
  let mut handshake = handshake_request();
  handshake.config.status_exit_log = Some(data.path().join("status.log"));
  let mut host = HostProcess::start_with(handshake).await;
  host.start_blocked_request(workspace.path(), data.path()).await;

  let (messages, status) = host.finish().await;
  assert!(status.success(), "{status}");
  assert!(!messages.iter().any(|message| {
    matches!(message, outbound::Message::Response(response) if response.id == 3)
  }));
}

#[tokio::test]
async fn eof_cancels_pending_requests_without_a_status_log() {
  let workspace = tempfile::tempdir().unwrap();
  let data = tempfile::tempdir().unwrap();
  let deadline = std::time::Duration::from_secs(3);
  let mut host = tokio::time::timeout(deadline, HostProcess::start())
    .await
    .expect("host did not acknowledge initialization");
  tokio::time::timeout(deadline, host.start_blocked_request(workspace.path(), data.path()))
    .await
    .expect("host did not acknowledge the request behind the blocked producer");
  let (messages, status) = tokio::time::timeout(deadline, host.finish())
    .await
    .expect("host did not exit after EOF");
  assert!(status.success(), "{status}");
  assert!(!messages.iter().any(|message| {
    matches!(message, outbound::Message::Response(response) if response.id == 3)
  }));
}

/// Rendered block and link destinations from either Markdown operation.
#[derive(serde::Deserialize)]
struct RenderedMarkdown {
  generation: u64,
  block: BufferBlock,
  #[serde(default)]
  link: Vec<RenderedLink>,
}

#[derive(serde::Deserialize)]
struct RenderedLink {
  target: TargetId,
  destination: String,
}

async fn markdown_after_handshake(request: impl HostRequest) -> RenderedMarkdown {
  let mut host = HostProcess::start().await;
  host.send(routed(2, None, request)).await;
  let response = host.response(2).await;
  assert!(host.finish().await.1.success());
  result(&response)
}

#[tokio::test]
async fn markdown_preview_uses_only_the_host_handshake() {
  let preview = markdown_after_handshake(PreviewRequest {
    id: BlockId("preview:test".into()),
    generation: 9,
    source: "**See** [label](https://example.test) for $x^2$".into(),
    width: WidthProfile {
      columns: 40,
      tabstop: 8,
      ..WidthProfile::default()
    },
    suggestion: None,
  })
  .await;
  assert_eq!(preview.generation, 9);
  assert_eq!(preview.block.id.0, "preview:test");
  assert_eq!(preview.block.text.wire_rows(), ["See label for x^2"]);
  assert_eq!(preview.link[0].destination, "https://example.test");
  assert_eq!(preview.block.metadata.target[0].id, preview.link[0].target);
}

#[tokio::test]
async fn markdown_source_style_uses_only_the_host_handshake() {
  let style = markdown_after_handshake(SourceStyleRequest {
    id: BlockId("description:test".into()),
    generation: 7,
    source: "# Title\nbody".into(),
  })
  .await;
  assert_eq!(style.generation, 7);
  assert_eq!(style.block.id.0, "description:test");
  assert_eq!(style.block.text.wire_rows(), ["# Title", "body"]);
  assert!(
    style
      .block
      .metadata
      .conceal
      .iter()
      .any(|mark| mark.range.start.row == 0)
  );
}
