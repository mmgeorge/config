// This fixture builds storage through a handle of its own, outside any running host.
#![allow(clippy::disallowed_methods)]
mod support;
use forge::rpc::{
    Comparison, GenerationInput, GenerationRequest, HostInitialize, Initialized, SessionOpening,
    Shutdown, ShutdownResult,
};
use forge_harness::{
    buffer::session::PresentationRequest,
    protocol::{
        SessionCommand,
        history::{TranscriptRequest, TranscriptResponse},
        input::{GetInput, SubmitPrompt},
        session::{NewSessionRequest, ResumeSession, SessionSnapshot},
    },
    provider::{
        ProviderId, ProviderLaunch,
        mock_response::{MockReply, MockResponseCommand},
    },
};
use forge_protocol::message::{Message, Response};
use std::io::{BufRead, BufReader, Write};
use std::path::Path;
use std::process::{Child, ChildStdin, Command, Stdio};
use std::sync::{Mutex, MutexGuard};
use support::{credit, initialize, result, routed};

static BROKER_TEST_LOCK: Mutex<()> = Mutex::new(());

#[derive(serde::Deserialize)]
#[serde(tag = "event")]
enum BackgroundTrace {
    #[serde(rename = "provider.startup.failed")]
    Startup {
        session_id: String,
        payload: StartupFailure,
    },
    #[serde(rename = "isolated.generation.failed")]
    Generation { payload: GenerationFailure },
    #[serde(other)]
    Other,
}

#[derive(serde::Deserialize)]
struct StartupFailure {
    request_id: u64,
    process_id: u64,
    operation_id: String,
    error: String,
}

#[derive(serde::Deserialize)]
struct GenerationFailure {
    request_id: u64,
}

#[derive(serde::Deserialize)]
struct HostTrace {
    event: String,
    payload: HostFields,
}

#[derive(serde::Deserialize)]
struct HostFields {
    method: Option<String>,
    elapsed_ms: Option<f64>,
    level: Option<String>,
}

struct BrokerProcess {
    child: Child,
    stdin: ChildStdin,
    stdout: std::sync::mpsc::Receiver<std::io::Result<String>>,
    pending_response: std::collections::HashMap<u64, Response>,
    consumed_bytes: usize,
    consumed_frames: usize,
    next_query_id: u64,
}

impl BrokerProcess {
    fn start() -> Self {
        let mut child = Command::new(env!("CARGO_BIN_EXE_forge"))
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
            consumed_bytes: 0,
            consumed_frames: 0,
            next_query_id: 10_000,
        };
        broker.request(routed(0, None, HostInitialize::current()));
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

fn serial_test() -> MutexGuard<'static, ()> {
    BROKER_TEST_LOCK
        .lock()
        .unwrap_or_else(|poisoned| poisoned.into_inner())
}

/// Keep Background preparation diagnostics after its failed runtime releases the last writer.
#[test]
fn background_model_failure_retains_native_cause_and_request_identity() {
    verify_background_failure_logs(None, BackgroundFailureProvider::Copilot);
}

/// Route diagnostics to their owning Background root rather than the interactive writer.
#[test]
fn background_model_failure_isolates_logging_roots() {
    let interactive_data = tempfile::tempdir().unwrap();
    verify_background_failure_logs(
        Some(interactive_data.path()),
        BackgroundFailureProvider::Copilot,
    );
}

/// Explain a missing configured executable instead of reporting model discovery as a transport loss.
#[test]
fn background_missing_codex_names_executable_and_remedy() {
    let interactive_data = tempfile::tempdir().unwrap();
    verify_background_failure_logs(
        Some(interactive_data.path()),
        BackgroundFailureProvider::Codex,
    );
}

/// Select the real native startup boundary exercised by the missing-executable fixture.
#[derive(Clone, Copy)]
enum BackgroundFailureProvider {
    Copilot,
    Codex,
}

/// Exercise native launch failure through IPC without contacting a live provider.
fn verify_background_failure_logs(
    interactive_data: Option<&Path>,
    provider: BackgroundFailureProvider,
) {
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
    if let Some(interactive_data) = interactive_data {
        broker.request(routed(
            40,
            None,
            initialize(workspace.path(), interactive_data, "diagnostic-fixture"),
        ));
        assert!(broker.read_response(40).error().is_none());
    }
    for request_id in [41, 43] {
        let request = GenerationRequest::Generate(GenerationInput {
            workspace: workspace.path().to_str().unwrap().into(),
            comparison: Comparison::Head,
            ignored_paths: Vec::new(),
            generation: Some(forge_harness::generation::TextGenerationConfig {
                provider: ProviderLaunch {
                    kind: ProviderId::new(provider_name).unwrap(),
                    command: vec![missing_program.to_str().unwrap().into()],
                },
                model: "default".into(),
                data_root: data.path().into(),
                reasoning_effort: None,
                service_tier: Default::default(),
                auto_compaction: forge_harness::session::AutoCompaction {
                    enabled: true,
                    ..Default::default()
                },
            }),
        });
        broker.request(routed(request_id, None, request));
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
    let path = forge_harness::storage::state::directory(data.path()).join("harness-trace.jsonl");
    let contents = std::fs::read_to_string(path).unwrap();
    let records = contents
        .lines()
        .map(|line| forge_protocol::codec::from_str::<BackgroundTrace>(line).unwrap())
        .collect::<Vec<_>>();
    for request_id in [41, 43] {
        let (session_id, failure) = records
            .iter()
            .find_map(|record| match record {
                BackgroundTrace::Startup {
                    session_id,
                    payload,
                } if payload.request_id == request_id => Some((session_id, payload)),
                _ => None,
            })
            .unwrap_or_else(|| panic!("missing native startup diagnostic: {contents}"));
        assert!(!failure.error.is_empty());
        if let BackgroundFailureProvider::Codex = provider {
            let native_error = &failure.error;
            assert!(native_error.contains("os error"), "{native_error}");
            assert!(
                native_error.contains(missing_program.to_string_lossy().as_ref()),
                "{native_error}"
            );
        }
        assert!(failure.process_id > 0);
        assert!(!failure.operation_id.is_empty());
        assert_ne!(session_id, "global");
        assert!(records.iter().any(|record|matches!(record,BackgroundTrace::Generation {payload} if payload.request_id==request_id)), "{contents}");
    }
    assert!(!contents.contains("Background fixture"));
    if let Some(interactive_data) = interactive_data {
        let path =
            forge_harness::storage::state::directory(interactive_data).join("harness-trace.jsonl");
        let contents = std::fs::read_to_string(path).unwrap();
        assert!(!contents.contains("provider.startup.failed"), "{contents}");
    }
}

#[test]
fn shutdown_cancels_all_sessions_before_its_terminal_response() {
    let _serial_guard = serial_test();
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
        SubmitPrompt::new("first active turn"),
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
        SubmitPrompt::new("second active turn"),
    ));
    broker.wait_for_held_prompt(child, &second_hold_id);
    broker.request(routed(5, None, Shutdown {}));
    let stopped: ShutdownResult = result(&broker.read_response(5));
    assert!(stopped.shutdown);
    assert!(broker.child.wait().unwrap().success());
    // Both prompts were acknowledged at acceptance, so the durable exchange records carry the
    // cancellation that shutdown committed before its terminal response.
    let store = forge_harness::storage::SqliteStore::open(data.path()).unwrap();
    for session_id in [fixture_session_id.as_str(), child] {
        let exchanges = store.list_exchange(session_id).unwrap();
        assert_eq!(exchanges.len(), 1, "{session_id}");
        assert_eq!(
            exchanges[0].state(),
            forge_harness::exchange::ExchangeState::Cancelled
        );
    }
    let path = forge_harness::storage::state::directory(data.path()).join("harness-trace.jsonl");
    let contents = std::fs::read_to_string(path).unwrap();
    let records = contents
        .lines()
        .map(|line| forge_protocol::codec::from_str::<HostTrace>(line).unwrap())
        .collect::<Vec<_>>();
    assert!(records.iter().any(|record| record.event == "ipc.started"
        && record.payload.method.as_deref() == Some("session.active.prompt.submit")));
    assert!(
        records
            .iter()
            .any(|record| record.event == "ipc.completed" && record.payload.elapsed_ms.is_some())
    );
    assert!(
        records
            .iter()
            .all(|record| record.payload.level.as_deref() != Some("trace"))
    );
    assert!(!contents.contains("first active turn") && !contents.contains("second active turn"));
}

#[test]
fn leased_session_reads_committed_history_and_resumes_after_release() {
    let _serial_guard = serial_test();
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
        SubmitPrompt::new("Inspect the saved opening"),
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
        let open = PresentationRequest::Open {
            document: forge_buffer::identity::DocumentId("saved".into()),
            view: forge_buffer::identity::ViewId("saved".into()),
            width: Default::default(),
        };
        for request in [
            routed(first_id, session, GetInput {}),
            routed(
                first_id + 1,
                session,
                SessionCommand::pause(format!("pause-{first_id}")),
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
    blocked.request(routed(9, session, TranscriptRequest::default()));
    let saved: TranscriptResponse = result(&blocked.read_response(9));
    assert!(
        saved
            .snapshot
            .block
            .iter()
            .flat_map(|block| block.text.rows())
            .any(|row| row.contains("Inspect the saved opening"))
    );
    owner.wait_for_held_prompt(&owner_session_id, &hold);
    owner.request(routed(10, None, Shutdown {}));
    owner.read_response(10);
    verify_unowned(&mut blocked, 11);
    blocked.request(resume(14));
    let resumed: SessionSnapshot = result(&blocked.read_response(14));
    assert_eq!(resumed.session.id, owner_session_id);

    blocked.request(start(15, "blocked", false, Some("")));
    let replacement: SessionOpening = result(&blocked.read_response(15));
    let replacement = replacement.session.unwrap();
    assert_ne!(replacement.id, owner_session_id);
    assert!(replacement.name.is_empty());
    blocked.request(routed(16, None, Shutdown {}));
    blocked.read_response(16);
}
