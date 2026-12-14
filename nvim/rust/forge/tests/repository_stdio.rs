// This fixture builds storage through a handle of its own, outside any running host.
#![allow(clippy::disallowed_methods)]
use base64::{Engine, engine::general_purpose::STANDARD};
use forge_buffer::{
    node::{NodeDisplay, NodeKind, NodeState},
    patch::BufferSnapshot,
    width::WidthProfile,
};
mod support;
use forge::{
    WriteAction, WriteRequest, WriteResponse,
    rpc::{HostInitialize, Initialized, RevisionRequest, SessionOpening, Shutdown},
};
use forge_buffer::{
    identity::{DocumentId, ViewId},
    patch::BufferPatch,
};
use forge_harness::{
    buffer::{NodeAction, NodeRequest, session::PresentationRequest},
    protocol::{
        history::{ExchangeChoice, ListExchanges},
        input::{ComposerSubmission, GetState, SubmitPrompt},
        session::SessionSnapshot,
    },
    provider::mock_response::{MockReply, MockResponseCommand},
};
use forge_protocol::{
    RpcRequest,
    message::{Message, Response},
    transfer::JsonPart,
};
use forge_provider_api::{
    InspectableArguments, ItemId, ReasoningKind, ToolDescriptor, ToolOutcome,
    testing::{
        TestMessageContent, TestPromptScript, TestPromptStep, TestPromptTerminal, TestToolEvent,
    },
};
use serde::Deserialize;
use support::{credit, initialize, result, routed};

#[derive(Deserialize)]
struct CompletedTransfer {
    part_count: usize,
    total_bytes: usize,
}

#[derive(Deserialize)]
struct OpenDocument {
    transcript: BufferSnapshot,
    composer: Option<serde::de::IgnoredAny>,
}

#[derive(Deserialize)]
struct Synchronized {
    patch: Vec<BufferPatch>,
}

#[derive(Deserialize)]
struct Closed {
    closed: bool,
}
use std::process::Stdio;
use tokio::io::{AsyncBufReadExt, AsyncWriteExt, BufReader};

struct Host {
    process: tokio::process::Child,
    input: tokio::process::ChildStdin,
    output: BufReader<tokio::process::ChildStdout>,
    consumed_bytes: usize,
    consumed_frames: usize,
    progress: Vec<Message>,
    terminal_request: Option<u64>,
    recovery: tempfile::TempDir,
}

impl Host {
    async fn start() -> Self {
        let mut command = tokio::process::Command::new(env!("CARGO_BIN_EXE_forge"));
        let mut process = command
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::inherit())
            .kill_on_drop(true)
            .spawn()
            .unwrap();
        let input = process.stdin.take().unwrap();
        let output = BufReader::new(process.stdout.take().unwrap());
        let mut host = Self {
            process,
            input,
            output,
            consumed_bytes: 0,
            consumed_frames: 0,
            progress: Vec::new(),
            terminal_request: None,
            recovery: tempfile::tempdir().unwrap(),
        };
        let recovery_directory = host.recovery.path().join("forge/recovery/github/v1");
        let request = HostInitialize {
            recovery_directory: Some(recovery_directory),
            ..HostInitialize::current()
        };
        let initialized: Initialized = result(&host.request(1, None, request).await);
        assert_eq!(initialized.protocol_version, forge::WIRE_VERSION);
        host
    }

    async fn request<R: support::HostRequest>(
        &mut self,
        id: u64,
        session: Option<&str>,
        request: R,
    ) -> Response {
        if request.method() == Shutdown::METHOD {
            self.terminal_request = Some(id);
        }
        let encoded = forge_protocol::codec::to_vec(&routed(id, session, request)).unwrap();
        self.input.write_all(&encoded).await.unwrap();
        self.input.write_all(b"\n").await.unwrap();
        self.response(id).await
    }

    async fn response(&mut self, id: u64) -> Response {
        let mut assembled = String::new();
        let mut sequence = 0;
        let mut part_count = 0;
        let mut total_bytes = 0;
        loop {
            let mut bytes = Vec::new();
            self.output.read_until(b'\n', &mut bytes).await.unwrap();
            assert!(!bytes.is_empty());
            assert!(bytes.len() <= forge_protocol::MAX_FRAME_BYTES);
            let response: Message = forge_protocol::codec::from_slice(&bytes).unwrap();
            self.consumed_bytes += bytes.len();
            self.consumed_frames += 1;
            let credit =
                forge_protocol::codec::to_vec(&credit(self.consumed_bytes, self.consumed_frames))
                    .unwrap();
            let terminal = self.terminal_request == Some(id)
                && matches!(&response, Message::Response(reply) if reply.id==id && reply.error().is_none());
            if !terminal {
                self.input
                    .write_all(&credit)
                    .await
                    .expect("host closed before consuming response credit");
                self.input
                    .write_all(b"\n")
                    .await
                    .expect("host closed during response credit");
            }
            match response {
                Message::Response(reply) => {
                    assert_eq!(reply.id, id);
                    return reply;
                }
                Message::RequestEvent(event) => {
                    assert_eq!(event.request_id, id);
                    match event.event.as_str() {
                        "result.part" => {
                            let part: JsonPart = event.decode_payload().unwrap();
                            if sequence == 0 {
                                part_count = part.part_count;
                                total_bytes = part.total_bytes;
                            }
                            assert_eq!(part.sequence, sequence);
                            assert_eq!(part.part_count, part_count);
                            assert_eq!(part.total_bytes, total_bytes);
                            assembled.push_str(&part.payload);
                            sequence += 1;
                        }
                        "result.complete" => {
                            let complete: CompletedTransfer = event.decode_payload().unwrap();
                            assert_eq!(sequence, part_count);
                            assert_eq!(assembled.len(), total_bytes);
                            assert_eq!(complete.part_count, part_count);
                            assert_eq!(complete.total_bytes, total_bytes);
                            let reply: Response =
                                forge_protocol::codec::from_str(&assembled).unwrap();
                            assert_eq!(reply.id, id);
                            return reply;
                        }
                        _ => self.progress.push(Message::RequestEvent(event)),
                    }
                }
                event => self.progress.push(event),
            }
        }
    }

    async fn stop(mut self) {
        let response = self.request(1000, None, Shutdown {}).await;
        assert!(response.error().is_none(), "{response:?}");
        drop(self.input);
        assert!(self.process.wait().await.unwrap().success());
    }
}

struct SavedSession {
    host: Host,
    workspace: tempfile::TempDir,
    data: tempfile::TempDir,
    document: &'static str,
    view: &'static str,
    session_id: String,
    request_id: u64,
    sequence: u64,
    ordinal: usize,
}

enum NodeChange {
    Expand,
    Collapse,
    LoadMore,
}

impl SavedSession {
    async fn attach(host: Host, document: &'static str, view: &'static str) -> Self {
        let mut session = Self {
            host,
            workspace: tempfile::tempdir().unwrap(),
            data: tempfile::tempdir().unwrap(),
            document,
            view,
            session_id: String::new(),
            request_id: 2,
            sequence: 0,
            ordinal: 0,
        };
        session.initialize().await;
        session
    }

    async fn initialize(&mut self) {
        let mut params = initialize(self.workspace.path(), self.data.path(), self.document);
        params.initialize.provider.command.clear();
        params.initialize.session_id =
            (!self.session_id.is_empty()).then(|| self.session_id.clone());
        let opening: SessionOpening = result(&self.host.request(2, None, params).await);
        let id = opening.session.unwrap().id;
        if self.session_id.is_empty() {
            self.session_id = id;
        } else {
            assert_eq!(id, self.session_id);
        }
    }

    async fn reopen(mut self) -> Self {
        self.host.stop().await;
        self.host = Host::start().await;
        self.request_id = 2;
        self.sequence = 0;
        self.initialize().await;
        self
    }

    async fn request(&mut self, request: impl support::HostRequest) -> Response {
        self.request_id += 1;
        let response = self
            .host
            .request(self.request_id, Some(&self.session_id), request)
            .await;
        assert!(response.error().is_none(), "{response:?}");
        response
    }

    async fn submit(&mut self, text: &str, steps: Vec<TestPromptStep>) {
        self.request(MockResponseCommand::Script {
            script: TestPromptScript {
                steps,
                terminal: TestPromptTerminal::Completed,
                acceptance: Default::default(),
            },
        })
        .await;
        self.request(SubmitPrompt::new(text)).await;
        loop {
            let exchanges: Vec<ExchangeChoice> = result(&self.request(ListExchanges {}).await);
            if let Some(exchange) = exchanges.get(self.ordinal) {
                use forge_harness::exchange::ExchangeState;
                match exchange.state {
                    ExchangeState::Complete => break,
                    ExchangeState::Queued | ExchangeState::Running | ExchangeState::Finalizing => {}
                    state => panic!("Mock exchange failed to finish: {state:?}"),
                }
            }
        }
        self.ordinal += 1;
    }

    async fn open(&mut self) -> (BufferSnapshot, usize) {
        let response = self
            .request(PresentationRequest::Open {
                document: DocumentId(self.document.into()),
                view: ViewId(self.view.into()),
                width: WidthProfile::default(),
            })
            .await;
        let bytes = forge_protocol::codec::to_vec(&response).unwrap().len();
        let opened: OpenDocument = result(&response);
        (opened.transcript, bytes)
    }

    async fn change(
        &mut self,
        node: &NodeState,
        change: NodeChange,
        rows: usize,
    ) -> BufferSnapshot {
        self.sequence += 1;
        let action = match change {
            NodeChange::Expand => NodeAction::SetExpansion { expanded: true },
            NodeChange::Collapse => NodeAction::SetExpansion { expanded: false },
            NodeChange::LoadMore => NodeAction::LoadMore,
        };
        let document = DocumentId(self.document.into());
        self.request(PresentationRequest::Node {
            request: NodeRequest {
                document: document.clone(),
                view: ViewId(self.view.into()),
                sequence: self.sequence,
                node: node.id.0.clone(),
                generation: node.generation,
                action,
                rows,
                width: WidthProfile::default(),
            },
        })
        .await;
        result(
            &self
                .request(PresentationRequest::Snapshot { document })
                .await,
        )
    }
}

fn reply_step(text: &str) -> TestPromptStep {
    TestPromptStep::Message {
        content: TestMessageContent::Response,
        text: text.into(),
    }
}

fn inspection_steps() -> Vec<TestPromptStep> {
    let mut steps = vec![TestPromptStep::Message {
        content: TestMessageContent::Reasoning(ReasoningKind::Summary),
        text: "Inspect each input".into(),
    }];
    for ordinal in 1..=65 {
        let id = ItemId::new(format!("call-{ordinal}")).unwrap();
        let descriptor = ToolDescriptor {
            name: "inspect".into(),
            title: format!("Inspect fixture {ordinal:03}"),
            semantics: Default::default(),
            arguments: InspectableArguments::empty(),
        };
        for event in [
            TestToolEvent::Announced { descriptor },
            TestToolEvent::ExecutionStarted,
            TestToolEvent::Completed {
                outcome: ToolOutcome::Succeeded,
            },
        ] {
            steps.push(TestPromptStep::ToolEvent {
                id: id.clone(),
                event,
            });
        }
    }
    steps.push(reply_step("Inspection completed"));
    steps
}

fn call_order(snapshot: &BufferSnapshot) -> Vec<u32> {
    snapshot
        .block
        .iter()
        .flat_map(|block| block.text.rows())
        .filter_map(|row| row.split_once("Inspect fixture "))
        .map(|(_, suffix)| suffix[..3].parse::<u32>().unwrap())
        .collect::<Vec<_>>()
}

fn heading_node<'a>(snapshot: &'a BufferSnapshot, kind: NodeKind, heading: &str) -> &'a NodeState {
    snapshot
        .block
        .iter()
        .find_map(|block| {
            block.metadata.node.as_ref().filter(|node| {
                node.kind == kind && block.text.rows().any(|row| row.contains(heading))
            })
        })
        .unwrap_or_else(|| panic!("missing {heading} heading"))
}

#[tokio::test]
async fn reopening_a_large_thought_loads_all_tool_calls_when_expanded() {
    let mut session =
        SavedSession::attach(Host::start().await, "large-thought", "thought-view").await;
    session
        .submit("Inspect the fixtures", inspection_steps())
        .await;
    let mut session = session.reopen().await;
    let (snapshot, _) = session.open().await;
    let exchange = heading_node(&snapshot, NodeKind::Exchange, "Thought");
    let snapshot = session.change(exchange, NodeChange::Expand, 48).await;
    let thought = heading_node(&snapshot, NodeKind::Thought, "Considering initial steps");
    let mut snapshot = session.change(thought, NodeChange::Expand, 48).await;
    let expected: Vec<u32> = (1..=65).collect();
    for (change, calls) in [
        (NodeChange::Expand, expected.as_slice()),
        (NodeChange::Collapse, &[]),
        (NodeChange::Expand, expected.as_slice()),
    ] {
        let tools = heading_node(&snapshot, NodeKind::ToolGroup, "Tools");
        snapshot = session.change(tools, change, 48).await;
        assert_eq!(call_order(&snapshot), calls);
    }
    let sync: Synchronized = result(
        &session
            .request(PresentationRequest::Sync {
                document: DocumentId("large-thought".into()),
                revision: snapshot.revision,
            })
            .await,
    );
    assert!(sync.patch.is_empty());
    session.host.stop().await;
}

fn assert_replies(snapshot: &BufferSnapshot, conversation: &[(&str, &str)]) {
    for &(_, reply) in conversation {
        assert_eq!(
            snapshot
                .block
                .iter()
                .flat_map(|block| block.text.rows())
                .filter(|row| row.contains(reply))
                .count(),
            1,
            "expected one copy of {reply:?} in the transcript"
        );
    }
}

async fn load_prompt(session: &mut SavedSession, snapshot: &BufferSnapshot) -> String {
    let preview = snapshot
        .block
        .iter()
        .find(|block| {
            block
                .metadata
                .node
                .as_ref()
                .is_some_and(|node| node.display == NodeDisplay::Preview)
                && block.text.rows().any(|row| row.contains("Saved history "))
        })
        .expect("reopened prompt preview");
    assert!(preview.text.row_count() <= 3);
    let node = preview.metadata.node.as_ref().expect("prompt node");
    let mut snapshot = session.change(node, NodeChange::Expand, 8192).await;
    let mut previous_bytes = 0;
    loop {
        let block = snapshot
            .block
            .iter()
            .find(|block| block.id == preview.id)
            .expect("reopened prompt block");
        let node = block.metadata.node.as_ref().expect("retained prompt node");
        if previous_bytes == 0 {
            assert!(node.more, "opening the prompt must retain a continuation");
        }
        if !node.more {
            return block.text.wire_rows().join("\n");
        }
        assert!(
            node.loaded_bytes > previous_bytes,
            "each demand must extend the retained prompt"
        );
        previous_bytes = node.loaded_bytes;
        snapshot = session.change(node, NodeChange::LoadMore, 8192).await;
    }
}

#[tokio::test]
async fn reopening_large_harness_history_transfers_document_without_poisoning_host() {
    // Cross the snapshot part boundary while avoiding extra full-document reads on every page.
    let phrase = "Saved history ";
    let mut prompt = phrase.repeat(forge_protocol::MAX_SNAPSHOT_PART_BYTES / phrase.len() + 1);
    prompt.push_str("final word");
    let conversation = [
        (prompt.as_str(), "The fixture turn completed."),
        ("Continue the fixture", "The follow-up turn completed."),
    ];
    let mut session =
        SavedSession::attach(Host::start().await, "large-history", "history-view").await;
    for (text, reply) in conversation {
        session.submit(text, vec![reply_step(reply)]).await;
    }
    let (live, _) = session.open().await;
    assert_replies(&live, &conversation);
    let mut session = session.reopen().await;
    let (snapshot, open_bytes) = session.open().await;
    assert_replies(&snapshot, &conversation);
    assert!(open_bytes < forge_protocol::MAX_SNAPSHOT_PART_BYTES);
    let displayed = load_prompt(&mut session, &snapshot).await;
    // An indexed native start can add an access label before the authored text.
    let displayed = {
        &displayed[displayed
            .find("Saved history ")
            .expect("retained prompt prefix")..]
    };
    assert!(
        displayed
            .split_whitespace()
            .filter(|word| *word != "●")
            .eq(prompt.split_whitespace()),
        "reopened transcript must preserve every saved prompt word"
    );
    let subsequent = session
        .host
        .request(
            session.request_id + 1,
            None,
            RevisionRequest {
                workspace: session.workspace.path().into(),
                ..RevisionRequest::default()
            },
        )
        .await;
    assert_eq!(
        subsequent.error().unwrap().message,
        "revision completion requires a Git repository"
    );
    session.host.stop().await;
}

/// A compiled commit-editor fixture whose directory lives as long as the test that uses it.
struct CommitEditorExecutable {
    directory: tempfile::TempDir,
}

impl CommitEditorExecutable {
    /// Create the editor by compiling the fixture source into a test-owned directory.
    fn compile() -> Self {
        let directory = tempfile::tempdir().unwrap();
        let source = directory.path().join("commit_editor.rs");
        std::fs::write(&source, include_str!("fixtures/commit_editor.rs")).unwrap();
        let editor = Self { directory };
        let compiled = std::process::Command::new("rustup")
            .args(["run", "1.94.0", "rustc", "--edition=2024"])
            .arg(source)
            .arg("-o")
            .arg(editor.path())
            .output()
            .unwrap();
        assert!(
            compiled.status.success(),
            "{}",
            String::from_utf8_lossy(&compiled.stderr)
        );
        editor
    }

    /// Get the compiled editor's path.
    fn path(&self) -> std::path::PathBuf {
        self.directory.path().join(if cfg!(windows) {
            "commit-editor.exe"
        } else {
            "commit-editor"
        })
    }
}

/// Git evaluates GIT_EDITOR through its shell, including on Git for Windows.
/// Quote one executable path as a POSIX shell word so Windows separators and spaces reach it.
fn git_editor_command(path: &std::path::Path) -> String {
    let path = path.to_string_lossy();
    format!("'{}'", path.replace('\'', "'\"'\"'"))
}

async fn commit_with_editor(
    host: &mut Host,
    id: u64,
    root: &std::path::Path,
    editor: &str,
    nvim_server: &str,
    amend: bool,
) -> u64 {
    let prepare = WriteRequest::Prepare {
        workspace: root.into(),
        action: WriteAction::CommitEditor {
            command: editor.into(),
            nvim_server: nvim_server.into(),
            amend,
        },
    };
    let WriteResponse::Prepared { intent, .. } = result(&host.request(id, None, prepare).await)
    else {
        panic!("missing prepared intent")
    };
    let response = host
        .request(id + 1, None, WriteRequest::Submit { intent })
        .await;
    let WriteResponse::Submitted {
        operation_id,
        success,
    } = result(&response)
    else {
        panic!("missing submission receipt")
    };
    assert!(success, "{response:?}");
    #[derive(Deserialize)]
    struct Commit {
        target: Vec<Outcome>,
    }
    #[derive(Deserialize)]
    struct Outcome {
        completion: String,
    }
    assert_eq!(
        result::<Commit>(&response).target[0].completion,
        "completed"
    );
    operation_id
}

fn has_commit_progress(event: &Message) -> bool {
    #[derive(Deserialize)]
    struct Progress {
        stream: String,
        #[serde(rename = "sequence")]
        _sequence: u64,
        bytes: String,
    }
    let Message::RequestEvent(event) = event else {
        return false;
    };
    if event.request_id != 3 || event.event != "repository.write.progress" {
        return false;
    }
    let progress = event.decode_payload::<Progress>().unwrap();
    matches!(progress.stream.as_str(), "stdout" | "stderr")
        && STANDARD
            .decode(progress.bytes)
            .is_ok_and(|decoded| !decoded.is_empty())
}

#[tokio::test]
async fn commit_editor_options_and_progress_receipts_use_the_copied_host_fixture() {
    let fixture = tempfile::tempdir().unwrap();
    let root = fixture.path();
    git(root, &["init", "--quiet"]);
    git(root, &["config", "user.name", "Forge Fixture"]);
    git(root, &["config", "user.email", "forge@example.test"]);
    std::fs::write(root.join("commit.txt"), "commit through editor\n").unwrap();
    git(root, &["add", "commit.txt"]);

    let editor_executable = CommitEditorExecutable::compile();
    let editor = git_editor_command(&editor_executable.path());
    let nvim_server = "fixture-nvim-server";
    let mut host = Host::start().await;
    let operation_id = commit_with_editor(&mut host, 2, root, &editor, nvim_server, false).await;
    assert_eq!(
        std::fs::read_to_string(root.join("commit-editor-nvim")).unwrap(),
        nvim_server
    );
    let target = std::fs::read_to_string(root.join("commit-editor-target")).unwrap();
    assert!(target.ends_with("COMMIT_EDITMSG"), "{target}");
    assert!(
        host.progress.iter().any(has_commit_progress),
        "missing bounded commit progress receipt: {:?}",
        host.progress
    );
    let reply = host
        .request(4, None, WriteRequest::Acknowledge { operation_id })
        .await;
    assert!(matches!(
        result(&reply),
        WriteResponse::Acknowledged { acknowledged: true }
    ));
    let original_tree = git(root, &["rev-parse", "HEAD^{tree}"]);
    std::fs::write(
        root.join("commit.txt"),
        "staged after the original commit\n",
    )
    .unwrap();
    git(root, &["add", "commit.txt"]);
    commit_with_editor(&mut host, 5, root, &editor, nvim_server, true).await;
    assert_eq!(git(root, &["rev-parse", "HEAD^{tree}"]), original_tree);
    assert_eq!(
        git(root, &["diff", "--cached", "--name-only"]),
        b"commit.txt\n"
    );
    host.stop().await;
}

impl SavedSession {
    async fn submit_draft(&mut self, token: u64, text: &str) -> Response {
        self.request_id += 1;
        let request = SubmitPrompt {
            submission: Some(ComposerSubmission {
                document: Some(DocumentId(self.document.into())),
                token,
            }),
            ..SubmitPrompt::new(text)
        };
        self.host
            .request(self.request_id, Some(&self.session_id), request)
            .await
    }

    async fn hold_first_draft(&mut self, text: &str) {
        let armed = self
            .request(MockResponseCommand::Hold {
                mode: None,
                any_session: false,
            })
            .await;
        let MockReply::Held { id } = result(&armed) else {
            panic!("mock hold was not armed")
        };
        let submitted = self.submit_draft(1, text).await;
        assert!(submitted.error().is_none(), "{submitted:?}");
        self.request(MockResponseCommand::Wait { id }).await;
    }
}

/// Match the admission observer attached to this document and draft token.
fn accepted_second_draft(message: &Message) -> bool {
    #[derive(Deserialize)]
    struct Submission {
        kind: String,
        data: Transition,
    }
    #[derive(Deserialize)]
    #[serde(deny_unknown_fields)]
    struct Transition {
        document: String,
        token: u64,
        state: String,
    }
    let Message::Event(event) = message else {
        return false;
    };
    if event.event != "provider_event" {
        return false;
    }
    event
        .decode_payload::<Submission>()
        .is_ok_and(|submission| {
            submission.kind == "prompt_submission"
                && submission.data.document == "transcript"
                && submission.data.token == 2
                && submission.data.state == "accepted"
        })
}

#[tokio::test]
async fn harness_submits_complete_text_with_document_lifetime_admission() {
    let mut host = Host::start().await;
    let document = DocumentId("transcript".into());
    let unavailable = host
        .request(
            99,
            Some("uninitialized"),
            PresentationRequest::Snapshot {
                document: document.clone(),
            },
        )
        .await;
    assert!(
        unavailable
            .error()
            .unwrap()
            .message
            .contains("Harness is not initialized")
    );
    let mut session = SavedSession::attach(host, "transcript", "view").await;
    let opened: OpenDocument = result(
        &session
            .request(PresentationRequest::Open {
                document: document.clone(),
                view: ViewId("view".into()),
                width: WidthProfile {
                    columns: 80,
                    tabstop: 4,
                    ..WidthProfile::default()
                },
            })
            .await,
    );
    assert!(opened.composer.is_none());
    let complete_text = format!("{}complete tail", "complete λ\n".repeat(6000));
    session.hold_first_draft(&complete_text).await;
    let sync: Synchronized = result(
        &session
            .request(PresentationRequest::Sync {
                document: document.clone(),
                revision: opened.transcript.revision,
            })
            .await,
    );
    assert!(!sync.patch.is_empty());
    let submitted = session.submit_draft(2, "newer λ\n\ndraft").await;
    assert!(submitted.error().is_none(), "{submitted:?}");
    // Drain the admission event before checking it.
    session.request(GetState {}).await;
    assert!(
        session.host.progress.iter().any(accepted_second_draft),
        "missing prompt admission event"
    );
    let duplicate = session.submit_draft(2, "duplicate").await;
    assert!(duplicate.error().is_some(), "{duplicate:?}");
    let closed: Closed = result(
        &session
            .request(PresentationRequest::Close { document })
            .await,
    );
    assert!(closed.closed);
    let stale = session.submit_draft(3, "late prompt").await;
    assert!(
        stale.error().unwrap().message.contains("not open"),
        "{stale:?}"
    );
    let state: SessionSnapshot = result(&session.request(GetState {}).await);
    let exchanges: Vec<ExchangeChoice> = result(&session.request(ListExchanges {}).await);
    assert_eq!(exchanges[0].prompt, complete_text);
    assert_eq!(state.session.id, session.session_id);
    session.host.stop().await;
}

fn git(root: &std::path::Path, arguments: &[&str]) -> Vec<u8> {
    let output = std::process::Command::new("git")
        .arg("-C")
        .arg(root)
        .args(arguments)
        .output()
        .unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    output.stdout
}
