use std::process::{ExitStatus, Stdio};

use serde_json::{Value, json};
use tokio::io::{AsyncBufReadExt, AsyncWriteExt, BufReader};

struct HostProcess {
    process: tokio::process::Child,
    input: Option<tokio::process::ChildStdin>,
    output: BufReader<tokio::process::ChildStdout>,
    bytes: usize,
    frames: usize,
}

impl HostProcess {
    fn launch() -> Self {
        let mut process = tokio::process::Command::new(env!("CARGO_BIN_EXE_forge"))
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::inherit())
            .kill_on_drop(true)
            .spawn()
            .unwrap();
        let input = process.stdin.take();
        let output = BufReader::new(process.stdout.take().unwrap());
        Self {
            process,
            input,
            output,
            bytes: 0,
            frames: 0,
        }
    }

    async fn start() -> Self {
        let mut host = Self::launch();
        host.send(json!({"id":1,"method":"host.initialize","params":{"protocol_version":forge::WIRE_VERSION}})).await;
        let response = host.response(1).await;
        assert_eq!(
            response["result"]["protocol_version"],
            forge::WIRE_VERSION,
            "{response}"
        );
        host
    }

    async fn send(&mut self, request: Value) {
        let mut frame = serde_json::to_vec(&request).unwrap();
        frame.push(b'\n');
        self.input
            .as_mut()
            .unwrap()
            .write_all(&frame)
            .await
            .unwrap();
    }

    async fn read(&mut self, return_credit: bool) -> Value {
        let mut frame = Vec::new();
        self.output.read_until(b'\n', &mut frame).await.unwrap();
        assert!(!frame.is_empty());
        assert!(frame.len() <= forge_protocol::MAX_FRAME_BYTES);
        self.bytes += frame.len();
        self.frames += 1;
        let message: Value = serde_json::from_slice(&frame).unwrap();
        if return_credit && self.input.is_some() {
            self.send(json!({"id":0,"method":"host.transport.consumed","params":{"bytes":self.bytes,"frames":self.frames}})).await;
        }
        message
    }

    async fn response(&mut self, id: u64) -> Value {
        loop {
            let message = self.read(true).await;
            if message["id"].as_u64() == Some(id) {
                return message;
            }
        }
    }

    /// Leave request 3 in flight on a hold that no prompt ever reaches. Prompt submission now
    /// answers at owner acceptance, so a mock hold wait is the request that stays active until
    /// the connection cancels it.
    async fn start_blocked_request(&mut self, workspace: &std::path::Path, data: &std::path::Path) {
        self.send(json!({"id":2,"method":"session.initialize","params":{
            "workspace":workspace,"data_root":data,"client_id":"eof-test",
            "provider":{"kind":"mock","command":["mock"]}
        }}))
        .await;
        let initialized = self.response(2).await;
        assert!(initialized.get("error").is_none(), "{initialized}");
        let session_id = initialized["result"]["session"]["id"].as_str().unwrap();
        self.send(json!({"id":4,"session_id":session_id,"method":"session.active.provider.mock_response","params":{"operation":"hold"}})).await;
        let hold = self.response(4).await;
        let hold_id = hold["result"]["id"]
            .as_str()
            .unwrap_or_else(|| panic!("mock hold was not armed: {hold}"))
            .to_owned();
        self.send(json!({"id":3,"session_id":session_id,"method":"session.active.provider.mock_response","params":{"operation":"wait","id":hold_id}})).await;
        self.send(
            json!({"id":5,"session_id":session_id,"method":"session.active.state.get","params":{}}),
        )
        .await;
        loop {
            let message = self.read(true).await;
            assert_ne!(
                message["id"].as_u64(),
                Some(3),
                "blocked request ended before EOF: {message}"
            );
            if message["id"].as_u64() == Some(5) {
                break;
            }
        }
    }

    async fn finish(mut self) -> (Vec<Value>, ExitStatus) {
        self.input.take();
        let mut messages = Vec::new();
        loop {
            let mut frame = Vec::new();
            if self.output.read_until(b'\n', &mut frame).await.unwrap() == 0 {
                break;
            }
            assert!(frame.len() <= forge_protocol::MAX_FRAME_BYTES);
            assert!(messages.len() < forge_protocol::MAX_PENDING_FRAMES * 2);
            messages.push(serde_json::from_slice(&frame).unwrap());
        }
        let status = self.process.wait().await.unwrap();
        (messages, status)
    }
}

#[tokio::test]
async fn mismatched_editors_receive_the_embedded_version_before_host_exit() {
    let version = u64::from(forge::WIRE_VERSION);
    for editor_version in [version.checked_sub(1), Some(version + 1)]
        .into_iter()
        .flatten()
    {
        let mut host = HostProcess::launch();
        tokio::time::timeout(std::time::Duration::from_secs(3), async {
            host.send(json!({
                "id": 1,
                "method": "host.initialize",
                "params": { "protocol_version": editor_version },
            })).await;
            // Rejection ends the connection before transport credit starts.
            let response = host.read(false).await;
            assert_eq!(response["id"], 1);
            assert_eq!(response["error"], json!({
                "code": "protocol_mismatch",
                "message": "Forge client and host wire versions differ. Rebuild Forge and restart the client.",
                "data": { "expected_version": forge::WIRE_VERSION },
            }));
            assert!(host.process.wait().await.unwrap().success());
        })
        .await
        .expect("host did not reject the mismatched editor and exit");
    }
}

#[tokio::test]
async fn eof_cancels_active_producers_before_waiting_for_output_drainage() {
    let workspace = tempfile::tempdir().unwrap();
    let data = tempfile::tempdir().unwrap();
    let deadline = std::time::Duration::from_secs(3);
    let mut host = tokio::time::timeout(deadline, HostProcess::start())
        .await
        .expect("host did not acknowledge initialization");
    tokio::time::timeout(
        deadline,
        host.start_blocked_request(workspace.path(), data.path()),
    )
    .await
    .expect("host did not acknowledge the request behind the blocked producer");
    let (messages, status) = tokio::time::timeout(deadline, host.finish())
        .await
        .expect("host did not drain output after EOF");
    assert!(status.success(), "{status}");
    let cancelled = messages
        .iter()
        .find(|message| message["id"].as_u64() == Some(3))
        .unwrap();
    assert_eq!(
        cancelled.pointer("/error/code").and_then(Value::as_str),
        Some("request_failed"),
        "{cancelled}"
    );
}

async fn markdown_after_handshake(method: &str, params: Value) -> Value {
    let mut host = HostProcess::start().await;
    host.send(json!({"id":2,"method":method,"params":params}))
        .await;
    let response = host.response(2).await;
    assert!(response.get("error").is_none(), "{response}");
    host.send(json!({"id":3,"method":"host.shutdown","params":{}}))
        .await;
    let shutdown = host.read(false).await;
    assert_eq!(shutdown["id"], 3);
    assert!(host.process.wait().await.unwrap().success());
    response["result"].clone()
}

#[tokio::test]
async fn markdown_preview_uses_only_the_host_handshake() {
    let result = markdown_after_handshake(
        "markdown.preview",
        json!({
            "id": "preview:test", "generation": 9,
            "source": "**See** [label](https://example.test) for $x^2$",
            "width": { "columns": 40, "tabstop": 8 },
        }),
    )
    .await;
    assert_eq!(result["generation"], 9);
    assert_eq!(result["block"]["id"], "preview:test");
    assert_eq!(result["block"]["text"], json!(["See label for x^2"]));
    assert_eq!(result["link"][0]["destination"], "https://example.test");
    assert_eq!(
        result["block"]["metadata"]["target"][0]["id"],
        result["link"][0]["target"]
    );
}

#[tokio::test]
async fn markdown_source_style_uses_only_the_host_handshake() {
    let result = markdown_after_handshake(
        "markdown.source_style",
        json!({
            "id": "description:test", "generation": 7, "source": "# Title\nbody"
        }),
    )
    .await;
    assert_eq!(result["generation"], 7);
    assert_eq!(result["block"]["id"], "description:test");
    assert_eq!(result["block"]["text"], json!(["# Title", "body"]));
    assert!(
        result["block"]["metadata"]["conceal"]
            .as_array()
            .is_some_and(|conceal| conceal
                .iter()
                .any(|mark| mark["range"]["start"]["row"] == 0)),
        "{result}"
    );
}
