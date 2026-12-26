// This fixture builds storage through a handle of its own, outside any running host.
#![allow(clippy::disallowed_methods)]
#[path = "provider_multiplexing/cases.rs"]
mod provider_multiplexing;
mod support;
use forge::rpc::{Initialized, ShutdownResult};
use forge_harness::{
    protocol::{
        input::ApplyInput,
        session::{NewSessionRequest, ResumeSession, SessionSnapshot},
    },
    session::provider::mock_response::{MockReply, MockResponseCommand},
    session::timeline::ViewRequest,
};
use forge_protocol::message::{Message, Request, Response};
use forge_test::protocol::{input::GetInput, task::TaskCommand};
use std::io::{BufRead, BufReader, Write};
use std::path::Path;
use std::process::{Child, ChildStdin, Command, Stdio};
use support::{
    Envelope, SessionOpening, Shutdown, credit, host_initialize, initialize, result, routed,
};

/// Transcript of a saved session, opened read-only.
#[derive(serde::Deserialize)]
struct SavedTranscript {
    document: SavedDocument,
}

#[derive(serde::Deserialize)]
struct SavedDocument {
    transcript: forge_buffer::patch::BufferSnapshot,
}

impl SavedTranscript {
    /// Build the request that opens a saved transcript, or refreshes it when it is already open.
    fn request(document: &str) -> forge_harness::protocol::history::TranscriptRequest {
        forge_harness::protocol::history::TranscriptRequest {
            attachment: forge_harness::protocol::session::Attachment {
                editor_instance_id: "saved-editor".into(),
                request_id: "saved-open".into(),
                document_id: forge_buffer::identity::DocumentId(document.into()),
                view_id: forge_buffer::identity::ViewId("saved-view".into()),
                width: Default::default(),
                viewport_rows: None,
            },
        }
    }

    /// Count the rendered rows that contain `text`.
    fn matching_rows(&self, text: &str) -> usize {
        self.document
            .transcript
            .block
            .iter()
            .flat_map(|block| block.text.rows())
            .filter(|row| row.contains(text))
            .count()
    }
}

struct BrokerProcess {
    child: Child,
    stdin: ChildStdin,
    stdout: std::sync::mpsc::Receiver<std::io::Result<String>>,
    pending_response: std::collections::HashMap<u64, Response>,
    provider_notices: Vec<forge_protocol::message::SessionEvent>,
    consumed_bytes: usize,
    consumed_frames: usize,
    next_query_id: u64,
}

impl BrokerProcess {
    fn start() -> Self {
        let mut child = Command::new(support::executable())
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::inherit())
            .spawn()
            .unwrap();
        let stdin = child.stdin.take().unwrap();
        let reader = BufReader::new(child.stdout.take().unwrap());
        let (sender, stdout) = std::sync::mpsc::channel();
        std::thread::spawn(move || {
            for line in reader.lines() {
                if sender.send(line).is_err() {
                    break;
                }
            }
        });
        let mut broker = Self {
            child,
            stdin,
            stdout,
            pending_response: Default::default(),
            provider_notices: Vec::new(),
            consumed_bytes: 0,
            consumed_frames: 0,
            next_query_id: 10_000,
        };
        broker.request(routed(0, None, host_initialize()));
        let handshake: Initialized = result(&broker.read_response(0));
        assert_eq!(handshake.protocol_version, forge::WIRE_VERSION);
        broker
    }

    fn request(&mut self, request: impl serde::Serialize) {
        forge_protocol::codec::to_writer(&mut self.stdin, &request).unwrap();
        self.stdin.write_all(b"\n").unwrap();
        self.stdin.flush().unwrap();
    }

    fn read_response(&mut self, request_id: u64) -> Response {
        if let Some(response) = self.pending_response.remove(&request_id) {
            return response;
        }
        loop {
            if let Message::Response(response) = self.read_message() {
                if response.id == request_id {
                    return response;
                }
                self.pending_response.insert(response.id, response);
            }
        }
    }

    fn read_message(&mut self) -> Message {
        let line = self
            .stdout
            .recv()
            .expect("broker did not produce a JSONL message within 30 seconds")
            .unwrap();
        let message = forge_protocol::codec::from_str(&line).unwrap();
        if let Message::Event(event) = &message
            && event.event == "provider_event"
        {
            self.provider_notices.push(event.clone());
        }
        self.consumed_bytes += line.len() + 1;
        self.consumed_frames += 1;
        let credit = credit(self.consumed_bytes, self.consumed_frames);
        let encoded = forge_protocol::codec::to_string(&credit).unwrap() + "\n";
        let _ = self.stdin.write_all(encoded.as_bytes());
        let _ = self.stdin.flush();
        message
    }

    /// Arm a mock response hold so the session's next prompt stays running until the test
    /// cancels it. The hold replaces fixed blocking scenarios that mock commands once selected.
    fn hold_next_prompt(&mut self, session_id: &str) -> String {
        let query_id = self.next_query_id;
        self.next_query_id += 1;
        self.request(routed(
            query_id,
            Some(session_id),
            MockResponseCommand::Hold {
                mode: None,
                any_session: false,
            },
        ));
        let MockReply::Held { id } = result(&self.read_response(query_id)) else {
            panic!("mock hold was not armed")
        };
        id
    }

    /// Wait until a prompt reaches the armed hold.
    fn wait_for_held_prompt(&mut self, session_id: &str, hold_id: &str) {
        let query_id = self.next_query_id;
        self.next_query_id += 1;
        self.request(routed(
            query_id,
            Some(session_id),
            MockResponseCommand::Wait { id: hold_id.into() },
        ));
        assert!(matches!(
            result(&self.read_response(query_id)),
            MockReply::Pending { .. }
        ));
    }
}

impl Drop for BrokerProcess {
    fn drop(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

/// Lay out an empty repository on disk, which the host reads in-process, without launching Git.
fn initialize_repository(workspace: &Path) {
    forge_git::test_support::init_repository_with_branch(workspace, "main");
}

/// Surface a missing Copilot executable to the background caller even without a session.
#[test]
fn background_copilot_failure_reaches_caller_without_session() {
    verify_background_failure(BackgroundFailureProvider::Copilot);
}

/// Explain a missing configured executable instead of reporting model discovery as a transport loss.
#[test]
fn background_missing_codex_names_executable_and_remedy() {
    verify_background_failure(BackgroundFailureProvider::Codex);
}

/// Select the real native startup boundary exercised by the missing-executable fixture.
#[derive(Clone, Copy)]
enum BackgroundFailureProvider {
    Copilot,
    Codex,
}

/// Exercise native launch failure through IPC without contacting a live provider.
fn verify_background_failure(provider: BackgroundFailureProvider) {
    let provider_name = match provider {
        BackgroundFailureProvider::Copilot => "copilot",
        BackgroundFailureProvider::Codex => "codex",
    };
    let workspace = tempfile::tempdir().unwrap();
    initialize_repository(workspace.path());
    std::fs::write(workspace.path().join("change.txt"), "Background fixture\n").unwrap();
    let data = tempfile::tempdir().unwrap();
    let missing_program = data.path().join(format!("missing-{provider_name}"));
    let mut broker = BrokerProcess::start();
    for request_id in [41, 43] {
        broker.request(Envelope {
            session_id: None,
            request: Request::new(
                request_id,
                "repository.generation",
                serde_json::json!({
                    "operation": "generate",
                    "workspace": workspace.path(),
                    "comparison": "head",
                    "generation": {
                        "provider": {"kind": provider_name, "command": [missing_program]},
                        "model": "default",
                        "data_root": data.path(),
                    },
                }),
            )
            .unwrap(),
        });
        let response = broker.read_response(request_id);
        let message = &response.error().unwrap().message;
        match provider {
            BackgroundFailureProvider::Codex => {
                assert!(
                    message.contains("cannot launch provider codex"),
                    "{message}"
                );
                assert!(
                    message.contains(missing_program.to_string_lossy().as_ref()),
                    "{message}"
                );
                assert!(message.contains("executable not found"), "{message}");
                assert!(
                    message.contains("installation or provider settings"),
                    "{message}"
                );
                assert!(!message.contains("Transport"), "{message}");
            }
            BackgroundFailureProvider::Copilot => {
                assert!(message.contains("ThreadOpen"), "{message}");
            }
        }
        assert!(!message.contains("os error"), "{message}");
        assert!(!message.contains("request_id"), "{message}");
        assert!(!message.contains("operation_id"), "{message}");
    }
    broker.request(routed(42, None, Shutdown {}));
    assert!(broker.read_response(42).error().is_none());
    assert!(broker.child.wait().unwrap().success());
    let path = forge_harness::history::state::directory(data.path()).join("harness-trace.jsonl");
    let contents = read_optional_log(&path);
    assert!(!contents.contains("Background fixture"));
}

/// A writer that received no events may never create the log.
fn read_optional_log(path: &Path) -> String {
    match std::fs::read_to_string(path) {
        Ok(contents) => contents,
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => String::new(),
        Err(error) => panic!("read {}: {error}", path.display()),
    }
}

#[test]
fn shutdown_cancels_all_sessions_before_its_terminal_response() {
    let workspace = tempfile::tempdir().unwrap();
    let data = tempfile::tempdir().unwrap();
    let mut broker = BrokerProcess::start();
    broker.request(routed(
        1,
        None,
        initialize(workspace.path(), data.path(), "shutdown-test"),
    ));
    let opened: SessionOpening = result(&broker.read_response(1));
    let fixture_session_id = opened.session.unwrap().id;
    let first_hold_id = broker.hold_next_prompt(&fixture_session_id);
    broker.request(routed(
        2,
        Some(&fixture_session_id),
        ApplyInput::submit("prompt-1", "first active turn").unwrap(),
    ));
    broker.wait_for_held_prompt(&fixture_session_id, &first_hold_id);
    let request = NewSessionRequest {
        name: Some("second active session".into()),
        ..NewSessionRequest::default()
    };
    broker.request(routed(3, None, request));
    let created: SessionSnapshot = result(&broker.read_response(3));
    let child = created.session.id.as_str();
    let second_hold_id = broker.hold_next_prompt(child);
    broker.request(routed(
        4,
        Some(child),
        ApplyInput::submit("prompt-2", "second active turn").unwrap(),
    ));
    broker.wait_for_held_prompt(child, &second_hold_id);
    broker.request(routed(5, None, Shutdown {}));
    let stopped: ShutdownResult = result(&broker.read_response(5));
    assert!(stopped.shutdown);
    assert!(broker.child.wait().unwrap().success());
    // Both prompts were acknowledged at acceptance, so the durable exchange records carry the
    // cancellation that shutdown committed before its terminal response.
    let store = forge_harness::history::HistoryStore::open(data.path()).unwrap();
    for session_id in [fixture_session_id.as_str(), child] {
        let exchanges = store.list_exchange(session_id).unwrap();
        assert_eq!(exchanges.len(), 1, "{session_id}");
        assert_eq!(
            exchanges[0].state(),
            forge_harness::session::ExchangeState::Cancelled
        );
    }
    let trace_path =
        forge_harness::history::state::directory(data.path()).join("harness-trace.jsonl");
    let trace_contents = read_optional_log(&trace_path);
    assert!(
        !trace_contents.contains("first active turn")
            && !trace_contents.contains("second active turn")
    );
}

#[test]
fn leased_session_reads_committed_history_and_resumes_after_release() {
    let repository = tempfile::tempdir().unwrap();
    initialize_repository(repository.path());
    let data = tempfile::tempdir().unwrap();
    let start = |id: u64, client_id: &str, services_only: bool, name: Option<&str>| {
        let mut request = initialize(repository.path(), data.path(), client_id);
        request.services_only = services_only;
        request.initialize.model = "mock-model".into();
        request.initialize.effort = "low".into();
        request.initialize.new_session_name = name.map(str::to_owned);
        routed(id, None, request)
    };

    let mut owner = BrokerProcess::start();
    owner.request(start(1, "owner", false, None));
    let opening: SessionOpening = result(&owner.read_response(1));
    let owner_session_id = opening.session.unwrap().id;
    let session = Some(owner_session_id.as_str());
    let hold = owner.hold_next_prompt(&owner_session_id);
    owner.request(routed(
        2,
        session,
        ApplyInput::submit("prompt-3", "Inspect the saved opening").unwrap(),
    ));
    assert!(owner.read_response(2).error().is_none());
    owner.wait_for_held_prompt(&owner_session_id, &hold);

    let mut blocked = BrokerProcess::start();
    blocked.request(start(3, "blocked", false, None));
    let assert_conflict = |response: Response| {
        #[derive(serde::Deserialize)]
        #[serde(deny_unknown_fields)]
        struct Conflict {
            session_id: String,
        }
        let error = response.error().unwrap();
        assert_eq!(error.code, "session_lease_conflict");
        let conflict: Conflict = error.details().unwrap().unwrap();
        assert_eq!(conflict.session_id, owner_session_id);
    };
    assert_conflict(blocked.read_response(3));
    blocked.request(start(4, "blocked", true, None));
    assert!(blocked.read_response(4).is_success());
    let resume = |id| {
        routed(
            id,
            session,
            ResumeSession {
                session_id: owner_session_id.clone(),
            },
        )
    };
    blocked.request(resume(5));
    assert_conflict(blocked.read_response(5));

    let verify_unowned = |broker: &mut BrokerProcess, first_id: u64| {
        let open = ViewRequest::Open {
            document: forge_buffer::identity::DocumentId("saved".into()),
            view: forge_buffer::identity::ViewId("saved".into()),
            width: Default::default(),
        };
        for request in [
            routed(first_id, session, GetInput {}),
            routed(
                first_id + 1,
                session,
                TaskCommand::pause(format!("pause-{first_id}")),
            ),
            routed(first_id + 2, session, open),
        ] {
            let id = request.request.id;
            broker.request(request);
            let response = broker.read_response(id);
            let error = response.error().unwrap();
            assert_eq!(error.code, "session_not_active");
            assert!(
                error.message.contains("not owned by this host"),
                "{error:?}"
            );
        }
    };
    verify_unowned(&mut blocked, 6);
    blocked.request(routed(9, session, SavedTranscript::request("first")));
    let saved: SavedTranscript = result(&blocked.read_response(9));
    assert!(saved.matching_rows("Inspect the saved opening") > 0);
    // Two windows can show the same saved session, each with its own document.
    blocked.request(routed(18, session, SavedTranscript::request("second")));
    assert!(blocked.read_response(18).is_success());
    let first = || forge_buffer::identity::DocumentId("first".into());
    blocked.request(routed(
        19,
        session,
        ViewRequest::Snapshot { document: first() },
    ));
    assert!(blocked.read_response(19).is_success());
    let second = forge_buffer::identity::DocumentId("second".into());
    blocked.request(routed(17, session, ViewRequest::Close { document: second }));
    assert!(blocked.read_response(17).is_success());
    owner.wait_for_held_prompt(&owner_session_id, &hold);
    owner.request(routed(10, None, Shutdown {}));
    owner.read_response(10);
    verify_unowned(&mut blocked, 11);
    blocked.request(resume(14));
    let resumed: SessionSnapshot = result(&blocked.read_response(14));
    assert_eq!(resumed.session.id, owner_session_id);
    // The saved view stays usable until the editor closes it, even though the session is now live.
    blocked.request(routed(
        20,
        session,
        ViewRequest::Snapshot { document: first() },
    ));
    assert!(blocked.read_response(20).is_success());
    blocked.request(routed(
        21,
        session,
        ViewRequest::Close { document: first() },
    ));
    assert!(blocked.read_response(21).is_success());

    blocked.request(start(15, "blocked", false, Some("")));
    let replacement: SessionOpening = result(&blocked.read_response(15));
    let replacement = replacement.session.unwrap();
    assert_ne!(replacement.id, owner_session_id);
    assert!(replacement.name.is_empty());
    blocked.request(routed(16, None, Shutdown {}));
    blocked.read_response(16);
}
