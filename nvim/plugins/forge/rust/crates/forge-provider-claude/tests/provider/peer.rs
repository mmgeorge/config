//! Serve Claude Code stream-json from an in-process peer so provider tests launch no process.
//!
//! `PeerLauncher` implements the production `ClaudeLauncher` boundary with duplex streams. Each
//! launch builds a fresh `PeerHandler` that receives every frame Forge writes and returns the
//! frames the CLI would print. Control requests the handler declines receive the generic
//! success the CLI gives for configuration controls or a missing-target rewind refusal. A launch
//! whose arguments the CLI would refuse builds no handler. The peer prints an error `result`,
//! `LAUNCH_REFUSAL` unless the test supplies the CLI's own words, and closes its output before the
//! initialize answer, as the CLI does when it exits at startup.

use async_trait::async_trait;
use forge_provider_api::ProviderError;
use forge_provider_claude::{ClaudeCommand, ClaudeLauncher, ProcessIo};
use serde::{Deserialize, Serialize};
use std::path::PathBuf;
use std::sync::{Arc, Mutex};
use tokio::io::{AsyncBufReadExt, AsyncWriteExt, BufReader};
use tokio_util::sync::CancellationToken;
use uuid::Uuid;

/// Answer one inbound frame with the frames the CLI prints, or `None` to use the default answer.
pub(super) type PeerHandler = Box<dyn FnMut(&Frame) -> Option<Vec<Reply>> + Send>;

/// Record every launch and inbound frame for assertions.
#[derive(Default)]
pub(super) struct PeerRecord {
    pub launches: Vec<Vec<String>>,
    pub frames: Vec<Frame>,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct LaunchSettings {
    #[serde(default)]
    pub skill_overrides: std::collections::BTreeMap<String, String>,
    #[serde(default)]
    pub denied_mcp_servers: Vec<DeniedServer>,
    pub permissions: Permissions,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct DeniedServer {
    pub server_name: String,
}

#[derive(Deserialize)]
pub(super) struct Permissions {
    pub ask: Vec<String>,
}

impl PeerRecord {
    pub(super) fn native_settings(&self) -> Vec<LaunchSettings> {
        self.launches
            .iter()
            .map(|arguments| {
                assert!(!arguments.iter().any(|argument| {
                    argument.starts_with("--setting-sources")
                        || argument.starts_with("--plugin-dir")
                        || argument == "--strict-mcp-config"
                }));
                let settings = arguments
                    .iter()
                    .find_map(|argument| argument.strip_prefix("--settings="))
                    .unwrap();
                serde_json::from_str(settings).unwrap()
            })
            .collect()
    }
}

/// Build the handler of one launch from its CLI arguments, or the reason the CLI would print
/// before it exits.
type LaunchHandlerFactory = Box<dyn Fn(&[String]) -> Result<PeerHandler, String> + Send + Sync>;

/// Launch in-memory peers in place of `claude`.
pub(super) struct PeerLauncher {
    handler_factory: LaunchHandlerFactory,
    pub record: Arc<Mutex<PeerRecord>>,
    exited: CancellationToken,
}

impl PeerLauncher {
    pub(super) fn new(
        handler_factory: impl Fn() -> PeerHandler + Send + Sync + 'static,
    ) -> Arc<Self> {
        Self::with_arguments(move |_| Some(handler_factory()))
    }

    /// Launch peers whose behavior depends on the command line, such as a resume point.
    pub(super) fn with_arguments(
        handler_factory: impl Fn(&[String]) -> Option<PeerHandler> + Send + Sync + 'static,
    ) -> Arc<Self> {
        Self::with_refusals(move |arguments| {
            handler_factory(arguments).ok_or_else(|| LAUNCH_REFUSAL.to_owned())
        })
    }

    /// Launch peers that refuse some command lines with the reason the CLI prints for them.
    pub(super) fn with_refusals(
        handler_factory: impl Fn(&[String]) -> Result<PeerHandler, String> + Send + Sync + 'static,
    ) -> Arc<Self> {
        Arc::new(Self {
            handler_factory: Box::new(handler_factory),
            record: Arc::default(),
            exited: CancellationToken::new(),
        })
    }

    /// End every running CLI process without a final frame.
    pub(super) fn exit(&self) {
        self.exited.cancel();
    }

    /// Get every inbound frame of one `type`, in order.
    pub(super) fn frames(&self, kind: &str) -> Vec<Frame> {
        self.record
            .lock()
            .unwrap()
            .frames
            .iter()
            .filter(|frame| frame.kind == kind)
            .cloned()
            .collect()
    }
}

#[async_trait]
impl ClaudeLauncher for PeerLauncher {
    fn available(&self) -> bool {
        true
    }

    fn executable(&self) -> PathBuf {
        PathBuf::from("claude")
    }

    async fn version(
        &self,
        _: &forge_provider_api::OperationContext,
        _: &forge_provider_runtime::resource_cleanup::ResourceCleanup,
    ) -> Result<String, ProviderError> {
        Ok("2.1.317".into())
    }

    fn launch(&self, invocation: ClaudeCommand<'_>) -> Result<ProcessIo, ProviderError> {
        let arguments = invocation.arguments;
        let handler = (self.handler_factory)(&arguments);
        self.record.lock().unwrap().launches.push(arguments);
        let (client_stdin, peer_stdin) = tokio::io::duplex(1 << 20);
        let (mut peer_stdout, client_stdout) = tokio::io::duplex(1 << 20);
        let record = self.record.clone();
        let exited = self.exited.clone();
        tokio::spawn(async move {
            let mut handler = match handler {
                Ok(handler) => handler,
                Err(reason) => {
                    let mut line = serde_json::to_vec(&launch_refusal(&reason)).unwrap();
                    line.push(b'\n');
                    let _ = peer_stdout.write_all(&line).await;
                    drop(peer_stdout);
                    drop(peer_stdin);
                    return;
                }
            };
            let mut lines = BufReader::new(peer_stdin).lines();
            while let Some(Ok(Some(line))) = exited.run_until_cancelled(lines.next_line()).await {
                let frame: Frame = serde_json::from_str(&line).expect("Forge writes JSON lines");
                record.lock().unwrap().frames.push(frame.clone());
                let replies = handler(&frame).unwrap_or_else(|| default_reply(&frame));
                for reply in replies {
                    let mut line = serde_json::to_vec(&reply).unwrap();
                    line.push(b'\n');
                    if peer_stdout.write_all(&line).await.is_err() {
                        return;
                    }
                }
            }
        });
        Ok(ProcessIo {
            stdout: Box::new(client_stdout),
            stdin: Box::new(client_stdin),
            process: None,
        })
    }
}

/// The reason the peer gives for a command line it refuses.
pub(super) const LAUNCH_REFUSAL: &str =
    "Error: resuming would discard entries not attributable to the declared turn";

/// Decode the fields the CLI peer observes independently of the adapter's encoder.
#[derive(Clone, Debug, Default, Deserialize)]
#[serde(default)]
pub(super) struct Frame {
    #[serde(rename = "type")]
    pub kind: String,
    pub request_id: String,
    pub request: Request,
    pub response: Answer,
    pub uuid: String,
    pub client_composed: Option<bool>,
    #[serde(rename = "shouldQuery")]
    pub should_query: Option<bool>,
    pub origin: Origin,
    pub message: Prompt,
}

#[derive(Clone, Debug, Default, Deserialize)]
#[serde(default)]
pub(super) struct Request {
    pub subtype: String,
    pub target_message_uuid: String,
    pub last_seen_user_message_uuid: String,
    pub title: String,
    pub source: String,
    pub cancel_queued: bool,
    #[serde(rename = "sdkMcpServers")]
    pub sdk_mcp_servers: Option<Vec<String>>,
    #[serde(rename = "systemPrompt")]
    pub system_prompt: String,
}

#[derive(Clone, Debug, Default, Deserialize)]
#[serde(default)]
pub(super) struct Answer {
    pub request_id: String,
    pub response: Decision,
}

#[derive(Clone, Debug, Default, Deserialize)]
#[serde(default)]
pub(super) struct Decision {
    pub behavior: String,
    #[serde(rename = "hookSpecificOutput")]
    pub hook: Option<HookOutput>,
}

#[derive(Clone, Debug, Deserialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct HookOutput {
    pub permission_decision: Option<String>,
    pub updated_input: Option<AgentCall>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub(super) struct AgentCall {
    pub subagent_type: String,
    pub prompt: String,
    pub description: String,
    pub model: Option<String>,
    pub effort: Option<String>,
}

#[derive(Clone, Debug, Default, Deserialize)]
pub(super) struct Origin {
    pub kind: String,
}

#[derive(Clone, Debug, Default, Deserialize)]
pub(super) struct Prompt {
    pub content: Vec<PromptBlock>,
}

#[derive(Clone, Debug, Deserialize)]
#[serde(tag = "type", rename_all = "snake_case")]
pub(super) enum PromptBlock {
    Text { text: String },
    Image { source: Image },
}

impl PromptBlock {
    pub(super) fn text(&self) -> &str {
        match self {
            Self::Text { text } => text,
            Self::Image { .. } => panic!("expected text"),
        }
    }
}

#[derive(Clone, Debug, Deserialize)]
pub(super) struct Image {
    #[serde(rename = "type")]
    pub kind: String,
    pub media_type: String,
    pub data: String,
}

/// Encode native replies independently from Forge's decoder.
#[derive(Clone, Serialize)]
#[serde(tag = "type", rename_all = "snake_case")]
pub(super) enum Reply {
    ControlResponse {
        response: Control,
    },
    ControlRequest {
        request_id: &'static str,
        request: Hook,
    },
    CommandLifecycle {
        command_uuid: String,
        state: &'static str,
        uuid: Uuid,
    },
    StreamEvent {
        event: Event,
        parent_tool_use_id: Option<&'static str>,
        uuid: Uuid,
        #[serde(skip_serializing_if = "Option::is_none")]
        api_message_id: Option<String>,
    },
    Assistant {
        message: Message,
        #[serde(skip_serializing_if = "Option::is_none")]
        agent_id: Option<&'static str>,
        parent_tool_use_id: Option<&'static str>,
        uuid: Uuid,
    },
    Result(TurnResult),
    #[serde(rename = "result")]
    ResultWithMalformedUsage {
        subtype: &'static str,
        is_error: bool,
        uuid: Uuid,
        usage: &'static str,
    },
    ToolProgress {
        tool_use_id: &'static str,
        elapsed_time_seconds: u64,
    },
    #[serde(rename = "tool_progress")]
    ToolProgressWithoutIdentity {
        elapsed_time_seconds: u64,
    },
    ToolUseSummary {
        preceding_tool_use_ids: Vec<&'static str>,
        summary: &'static str,
    },
    ConversationReset,
    CompactStart {
        uuid: Uuid,
    },
    CompactProgress {
        uuid: Uuid,
        compact_metadata: Compaction,
    },
    CompactEnd {
        uuid: Uuid,
    },
    System {
        uuid: Uuid,
        #[serde(flatten)]
        update: System,
    },
    User {
        message: ToolResultMessage,
        parent_tool_use_id: (),
        #[serde(skip_serializing_if = "Option::is_none")]
        tool_use_result: Option<AgentResult>,
        uuid: Uuid,
    },
}

impl Reply {
    pub(super) fn pond_advisories() -> Vec<Self> {
        [
            System::ModelFallback {
                original_model: "Heron",
                fallback_model: "Crane",
            },
            System::PermissionDenied {
                tool_name: "Survey",
                decision_reason: "Stream survey blocked",
            },
            System::InstructionSizeWarning {
                message: "Field notes too large",
            },
        ]
        .into_iter()
        .map(|update| Self::System {
            uuid: Uuid::new_v4(),
            update,
        })
        .chain([Self::ConversationReset])
        .collect()
    }

    pub(super) fn pond_tool_progress() -> Vec<Self> {
        let message = Message::start("pond-survey", None);
        let tool = Block::ToolUse {
            id: "pond-tool",
            name: "Bash",
            input: ShellCommand {
                command: "survey pond",
            },
        };
        vec![
            stream_event(
                Event::MessageStart {
                    message: message.clone(),
                },
                Some("pond-survey"),
            ),
            stream_event(
                Event::ContentBlockStart {
                    index: 0,
                    content_block: tool.clone(),
                },
                Some("pond-survey"),
            ),
            stream_event(
                Event::ContentBlockDelta {
                    index: 0,
                    delta: Delta::InputJsonDelta {
                        partial_json: r#"{"command":"survey pond"}"#,
                    },
                },
                Some("pond-survey"),
            ),
            message.assistant(tool),
            Self::ToolProgress {
                tool_use_id: "pond-tool",
                elapsed_time_seconds: 3,
            },
            Self::ToolUseSummary {
                preceding_tool_use_ids: vec!["pond-tool"],
                summary: "Surveyed the pond",
            },
        ]
    }

    pub(super) fn assistant_id(&self) -> Option<String> {
        if let Self::Assistant { uuid, .. } = self {
            Some(uuid.to_string())
        } else {
            None
        }
    }

    pub(super) fn turn_result(&mut self) -> &mut TurnResult {
        let Self::Result(result) = self else {
            panic!("expected terminal result")
        };
        result
    }

    pub(super) fn tool_start() -> Self {
        Message::start("msg-1", Some(Usage::basic(2))).assistant(Block::ToolUse {
            id: "toolu_1",
            name: "Bash",
            input: ShellCommand {
                command: "sleep 60",
            },
        })
    }

    pub(super) fn tool_interrupted() -> Self {
        Self::User {
            tool_use_result: None,
            message: ToolResultMessage {
                role: "user",
                content: vec![Block::ToolResult {
                    tool_use_id: "toolu_1",
                    is_error: true,
                    content: "[Request interrupted by user for tool use]",
                }],
            },
            parent_tool_use_id: (),
            uuid: Uuid::new_v4(),
        }
    }

    /// Report Main's reply separately from the annotated output shown to Main.
    pub(super) fn agent_reply(forwarded: Option<&str>, parents: &[&'static str]) -> Vec<Self> {
        let [start, _] = Self::agent_start(None);
        let mut replies = vec![start];
        if let Some(text) = forwarded {
            for update in [
                System::TaskStarted {
                    task_id: "palette-task",
                    tool_use_id: "toolu_1",
                },
                System::TaskProgress {
                    task_id: "palette-task",
                    summary: "Mixing the palette",
                },
            ] {
                replies.push(Self::System {
                    uuid: Uuid::new_v4(),
                    update,
                });
            }
            let split = text
                .char_indices()
                .nth(1)
                .map_or(text.len(), |(index, _)| index);
            let mut partial = text_message("paint", &[&text[..split], &text[split..]]);
            partial.retain(|reply| matches!(reply, Self::StreamEvent { .. }));
            for reply in &mut partial {
                if let Self::StreamEvent {
                    parent_tool_use_id, ..
                } = reply
                {
                    *parent_tool_use_id = Some("toolu_1");
                }
            }
            replies.extend(partial);
            let mut message = Message::start("paint", None);
            message.content.push(Block::Text { text: text.into() });
            replies.push(Self::Assistant {
                message,
                agent_id: Some("artist"),
                parent_tool_use_id: Some("toolu_1"),
                uuid: Uuid::new_v4(),
            });
            let mut other = Message::start("sketch", None);
            other.content.push(Block::Text {
                text: "Unrelated".into(),
            });
            replies.push(Self::Assistant {
                message: other,
                agent_id: Some("sculptor"),
                parent_tool_use_id: Some("toolu_1"),
                uuid: Uuid::new_v4(),
            });
        }
        replies.push(Self::User {
            message: ToolResultMessage {
                role: "user",
                content: parents
                    .iter()
                    .map(|&parent| Block::ToolResult {
                        tool_use_id: parent,
                        is_error: false,
                        content: "Blue with annotations",
                    })
                    .collect(),
            },
            parent_tool_use_id: (),
            tool_use_result: Some(AgentResult {
                agent_id: "artist",
                status: "completed",
                content: vec![
                    Block::Thinking {
                        thinking: "private",
                        signature: None,
                    },
                    Block::Text {
                        text: "Blue".into(),
                    },
                ],
            }),
            uuid: Uuid::new_v4(),
        });
        replies
    }

    /// Emit a native Agent call and the pre-tool hook for the same tool use.
    pub(super) fn agent_start(effort: Option<&str>) -> [Self; 2] {
        let input = AgentCall {
            subagent_type: "painter".into(),
            prompt: "Pick two colors".into(),
            description: "Palette".into(),
            model: Some("opus".into()),
            effort: effort.map(str::to_owned),
        };
        [
            Message::start("palette", None).assistant(Block::Agent {
                id: "toolu_1",
                name: "Agent",
                input: input.clone(),
            }),
            Self::ControlRequest {
                request_id: "palette-hook",
                request: Hook::Agent {
                    callback_id: "forge-agent",
                    input: AgentHook {
                        hook_event_name: "PreToolUse",
                        tool_name: "Agent",
                        tool_use_id: "toolu_1",
                        tool_input: input,
                    },
                },
            },
        ]
    }

    pub(super) fn permission() -> Self {
        Self::ControlRequest {
            request_id: "cli-1",
            request: Hook::CanUseTool {
                tool_name: "Bash",
                input: ShellCommand {
                    command: "rm -rf build",
                },
                tool_use_id: "toolu_1",
                requires_user_interaction: false,
            },
        }
    }

    pub(super) fn interactive_permission() -> Self {
        Self::ControlRequest {
            request_id: "pond-question",
            request: Hook::CanUseTool {
                tool_name: "AskUserQuestion",
                tool_use_id: "pond_question",
                input: ShellCommand { command: "" },
                requires_user_interaction: true,
            },
        }
    }
}

#[derive(Clone, Serialize)]
#[serde(tag = "subtype", rename_all = "snake_case")]
pub(super) enum System {
    ModelFallback {
        original_model: &'static str,
        fallback_model: &'static str,
    },
    PermissionDenied {
        tool_name: &'static str,
        decision_reason: &'static str,
    },
    InstructionSizeWarning {
        message: &'static str,
    },
    TaskStarted {
        task_id: &'static str,
        tool_use_id: &'static str,
    },
    TaskProgress {
        task_id: &'static str,
        summary: &'static str,
    },
    Init {
        session_id: &'static str,
        skills: [&'static str; 1],
    },
    ApiRetry {
        attempt: u64,
        max_retries: u64,
        error: &'static str,
    },
    Status {
        status: Option<&'static str>,
        #[serde(skip_serializing_if = "Option::is_none")]
        compact_result: Option<&'static str>,
        #[serde(skip_serializing_if = "Option::is_none")]
        compact_error: Option<String>,
    },
    CompactBoundary {
        compact_metadata: Compaction,
    },
}

#[derive(Clone, Serialize)]
pub(super) struct Compaction {
    pub trigger: String,
    pub pre_tokens: u64,
    pub post_tokens: u64,
}

#[derive(Clone, Serialize)]
#[serde(tag = "subtype", rename_all = "snake_case")]
pub(super) enum Control {
    Success {
        request_id: String,
        response: ControlResult,
    },
    Error {
        request_id: String,
        error: String,
        data: &'static str,
    },
}

#[derive(Clone, Serialize)]
#[serde(tag = "subtype", rename_all = "snake_case")]
pub(super) enum Hook {
    #[serde(rename = "hook_callback")]
    Agent {
        callback_id: &'static str,
        input: AgentHook,
    },
    HookCallback {
        callback_id: &'static str,
        input: Instructions,
    },
    CanUseTool {
        tool_name: &'static str,
        input: ShellCommand,
        tool_use_id: &'static str,
        requires_user_interaction: bool,
    },
}

#[derive(Clone, Serialize)]
pub(super) struct AgentHook {
    hook_event_name: &'static str,
    tool_name: &'static str,
    tool_use_id: &'static str,
    tool_input: AgentCall,
}

#[derive(Clone, Serialize)]
pub(super) struct ShellCommand {
    command: &'static str,
}

#[derive(Clone, Serialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct AgentResult {
    agent_id: &'static str,
    status: &'static str,
    content: Vec<Block>,
}

#[derive(Clone, Serialize)]
pub(super) struct ToolResultMessage {
    role: &'static str,
    content: Vec<Block>,
}

#[derive(Clone, Serialize)]
pub(super) struct Instructions {
    pub hook_event_name: &'static str,
    pub file_path: PathBuf,
    pub prompt_id: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub cwd: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub load_reason: Option<&'static str>,
}

#[derive(Clone, Serialize)]
#[serde(untagged)]
pub(super) enum ControlResult {
    Acknowledged {},
    #[serde(rename_all = "camelCase")]
    Context {
        total_tokens: u64,
        max_tokens: u64,
        #[serde(skip_serializing_if = "Vec::is_empty")]
        memory_files: Vec<MemoryFile>,
    },
    #[serde(rename_all = "camelCase")]
    Rewound {
        rewound: bool,
        target_message_uuid: String,
    },
    Refused {
        rewound: bool,
        reason: &'static str,
        error: &'static str,
    },
    Cancelled {
        still_queued: [String; 0],
        cancelled: [String; 1],
    },
    Catalog {
        models: Vec<Model>,
        commands: [String; 0],
        claude_code_version: &'static str,
    },
    Agents {
        models: Vec<Model>,
        agents: Vec<Agent>,
        claude_code_version: &'static str,
    },
    #[serde(rename_all = "camelCase")]
    Servers {
        mcp_servers: Vec<Server>,
    },
    #[serde(rename_all = "camelCase")]
    Breakdown {
        total_tokens: u64,
        max_tokens: u64,
        memory_files: Vec<MemoryFile>,
        categories: Vec<Category>,
        skills: Skills,
        mcp_tools: Vec<ContextTool>,
    },
}

impl ControlResult {
    pub(super) fn servers(status: &'static str) -> Self {
        Self::Servers {
            mcp_servers: vec![
                Server {
                    name: "sample",
                    status,
                    tools: Some([Tool { name: "search" }]),
                },
                Server {
                    name: "inherited",
                    status: "connected",
                    tools: None,
                },
                Server {
                    name: "forge-harness-control",
                    status: "connected",
                    tools: None,
                },
            ],
        }
    }

    pub(super) fn context_breakdown() -> Self {
        Self::Breakdown {
            total_tokens: 174,
            max_tokens: 1000,
            memory_files: vec![MemoryFile {
                path: "CLAUDE.md".into(),
                kind: "Project",
                tokens: 25,
            }],
            categories: vec![
                Category {
                    id: Some("messages"),
                    name: "Localized messages",
                    tokens: 120,
                    kind: Some("used"),
                },
                Category {
                    id: None,
                    name: "Memory files",
                    tokens: 25,
                    kind: None,
                },
                Category {
                    id: Some("skills"),
                    name: "Skills",
                    tokens: 9,
                    kind: Some("used"),
                },
                Category {
                    id: Some("mcp_tools"),
                    name: "MCP tools",
                    tokens: 20,
                    kind: Some("used"),
                },
                Category {
                    id: Some("mcp_tools_deferred"),
                    name: "Deferred MCP tools",
                    tokens: 81,
                    kind: Some("deferred"),
                },
            ],
            skills: Skills {
                skill_frontmatter: [Category {
                    id: None,
                    name: "review",
                    tokens: 9,
                    kind: None,
                }],
            },
            mcp_tools: vec![
                ContextTool {
                    name: "read",
                    server_name: "files",
                    tokens: 7,
                    is_loaded: true,
                },
                ContextTool {
                    name: "list",
                    server_name: "files",
                    tokens: 13,
                    is_loaded: true,
                },
                ContextTool {
                    name: "search",
                    server_name: "files",
                    tokens: 81,
                    is_loaded: false,
                },
            ],
        }
    }
}

#[derive(Clone, Serialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct Model {
    value: &'static str,
    display_name: &'static str,
    supported_effort_levels: [&'static str; 2],
}

#[derive(Clone, Serialize)]
pub(super) struct Server {
    name: &'static str,
    status: &'static str,
    #[serde(skip_serializing_if = "Option::is_none")]
    tools: Option<[Tool; 1]>,
}

#[derive(Clone, Serialize)]
struct Tool {
    name: &'static str,
}

#[derive(Clone, Serialize)]
pub(super) struct Category {
    #[serde(skip_serializing_if = "Option::is_none")]
    id: Option<&'static str>,
    name: &'static str,
    tokens: u64,
    #[serde(skip_serializing_if = "Option::is_none")]
    kind: Option<&'static str>,
}

#[derive(Clone, Serialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct Skills {
    skill_frontmatter: [Category; 1],
}

#[derive(Clone, Serialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct ContextTool {
    name: &'static str,
    server_name: &'static str,
    tokens: u64,
    is_loaded: bool,
}

#[derive(Clone, Serialize)]
pub(super) struct MemoryFile {
    pub path: PathBuf,
    #[serde(rename = "type")]
    pub kind: &'static str,
    pub tokens: u64,
}

#[derive(Clone, Serialize)]
pub(super) struct TurnResult {
    pub subtype: &'static str,
    pub is_error: bool,
    pub uuid: Uuid,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub duration_ms: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub num_turns: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub result: Option<Diagnostic>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub stop_reason: Option<&'static str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub terminal_reason: Option<&'static str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub usage: Option<Usage>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub errors: Vec<Diagnostic>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub local_command: Option<&'static str>,
}

#[derive(Clone, Serialize)]
#[serde(untagged)]
pub(super) enum Diagnostic {
    Text(String),
    Structured { data: &'static str },
}

impl From<&str> for Diagnostic {
    fn from(text: &str) -> Self {
        Self::Text(text.into())
    }
}

#[derive(Clone, Copy, Default, Serialize)]
pub(super) struct Usage {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub input_tokens: Option<u64>,
    pub output_tokens: u64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub cache_creation_input_tokens: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub cache_read_input_tokens: Option<u64>,
}

impl Usage {
    fn basic(output_tokens: u64) -> Self {
        Self {
            input_tokens: Some(1),
            output_tokens,
            cache_creation_input_tokens: None,
            cache_read_input_tokens: None,
        }
    }
}

#[derive(Clone, Serialize)]
pub(super) struct Message {
    pub id: String,
    #[serde(rename = "type")]
    pub kind: &'static str,
    pub role: &'static str,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub model: Option<&'static str>,
    pub content: Vec<Block>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub usage: Option<Usage>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub stop_reason: Option<Option<&'static str>>,
}

impl Message {
    pub(super) fn start(id: &str, usage: Option<Usage>) -> Self {
        Self {
            id: id.into(),
            kind: "message",
            role: "assistant",
            model: Some("claude-haiku-5-5"),
            content: Vec::new(),
            usage,
            stop_reason: None,
        }
    }

    pub(super) fn assistant(mut self, block: Block) -> Reply {
        self.content.push(block);
        Reply::Assistant {
            message: self,
            agent_id: None,
            parent_tool_use_id: None,
            uuid: Uuid::new_v4(),
        }
    }
}

#[derive(Clone, Serialize)]
#[serde(tag = "type", rename_all = "snake_case")]
pub(super) enum Block {
    #[serde(rename = "tool_use")]
    Agent {
        id: &'static str,
        name: &'static str,
        input: AgentCall,
    },
    ToolUse {
        id: &'static str,
        name: &'static str,
        input: ShellCommand,
    },
    ToolResult {
        tool_use_id: &'static str,
        is_error: bool,
        content: &'static str,
    },
    Text {
        text: String,
    },
    Thinking {
        thinking: &'static str,
        #[serde(skip_serializing_if = "Option::is_none")]
        signature: Option<&'static str>,
    },
}

#[derive(Clone, Serialize)]
#[serde(tag = "type", rename_all = "snake_case")]
pub(super) enum Event {
    MessageStart { message: Message },
    ContentBlockStart { index: u64, content_block: Block },
    ContentBlockDelta { index: u64, delta: Delta },
    ContentBlockStop { index: u64 },
    MessageDelta { delta: Stop, usage: Usage },
    MessageStop,
}

#[derive(Clone, Serialize)]
pub(super) struct Stop {
    pub stop_reason: Option<&'static str>,
}

#[derive(Clone, Serialize)]
#[serde(tag = "type", rename_all = "snake_case")]
pub(super) enum Delta {
    InputJsonDelta {
        partial_json: &'static str,
    },
    #[serde(rename = "text_delta")]
    Text {
        text: String,
    },
    #[serde(rename = "thinking_delta")]
    Thinking {
        thinking: &'static str,
    },
}

pub(super) fn stream_event(event: Event, message_id: Option<&str>) -> Reply {
    Reply::StreamEvent {
        event,
        parent_tool_use_id: None,
        uuid: Uuid::new_v4(),
        api_message_id: message_id.map(str::to_owned),
    }
}

fn launch_refusal(reason: &str) -> Reply {
    let mut reply = result_interrupted();
    let result = reply.turn_result();
    result.duration_ms = Some(0);
    result.num_turns = Some(0);
    result.terminal_reason = None;
    result.errors.push(reason.into());
    reply
}

#[derive(Clone, Serialize)]
pub(super) struct Agent {
    pub name: &'static str,
    pub description: &'static str,
    pub model: &'static str,
}

/// Answer configuration controls with success and the initialize request with a model catalog.
pub(super) fn catalog_models() -> Vec<Model> {
    [("default", "Default"), ("haiku", "Haiku")]
        .into_iter()
        .map(|(value, display_name)| Model {
            value,
            display_name,
            supported_effort_levels: ["low", "high"],
        })
        .collect()
}

pub(super) fn default_reply(frame: &Frame) -> Vec<Reply> {
    if frame.kind != "control_request" {
        return Vec::new();
    }
    let response = match frame.request.subtype.as_str() {
        "initialize" => ControlResult::Catalog {
            models: catalog_models(),
            commands: [],
            claude_code_version: "2.1.317",
        },
        "get_context_usage" => ControlResult::Context {
            total_tokens: 1200,
            max_tokens: 200000,
            memory_files: Vec::new(),
        },
        "rewind_conversation" => ControlResult::Refused {
            rewound: false,
            reason: "target_not_found",
            error: "target not found",
        },
        _ => ControlResult::Acknowledged {},
    };
    vec![success(frame.request_id.clone(), response)]
}

/// Build a successful control response.
pub(super) fn success(request_id: String, response: ControlResult) -> Reply {
    Reply::ControlResponse {
        response: Control::Success {
            request_id,
            response,
        },
    }
}

/// Build a `command_lifecycle` frame for one input uuid.
pub(super) fn lifecycle(uuid: &str, state: &'static str) -> Reply {
    Reply::CommandLifecycle {
        command_uuid: uuid.into(),
        state,
        uuid: Uuid::new_v4(),
    }
}

/// Build the streamed frames of one complete text answer from one API message.
pub(super) fn text_message(message_id: &str, chunks: &[&str]) -> Vec<Reply> {
    let event = |event| stream_event(event, Some(message_id));
    let mut frames = vec![
        event(Event::MessageStart {
            message: Message::start(message_id, Some(Usage::basic(0))),
        }),
        event(Event::ContentBlockStart {
            index: 0,
            content_block: Block::Text {
                text: String::new(),
            },
        }),
    ];
    for chunk in chunks {
        frames.push(event(Event::ContentBlockDelta {
            index: 0,
            delta: Delta::Text {
                text: (*chunk).into(),
            },
        }));
    }
    frames.push(
        Message::start(message_id, Some(Usage::basic(2))).assistant(Block::Text {
            text: chunks.concat(),
        }),
    );
    frames.push(event(Event::ContentBlockStop { index: 0 }));
    frames.push(event(Event::MessageDelta {
        delta: Stop {
            stop_reason: Some("end_turn"),
        },
        usage: Usage::basic(2),
    }));
    frames.push(event(Event::MessageStop));
    frames
}

/// Build the successful end of one CLI turn.
pub(super) fn result_success() -> Reply {
    Reply::Result(TurnResult {
        subtype: "success",
        is_error: false,
        uuid: Uuid::new_v4(),
        duration_ms: Some(10),
        num_turns: Some(1),
        result: Some("".into()),
        stop_reason: Some("end_turn"),
        usage: Some(Usage::basic(2)),
        terminal_reason: None,
        local_command: None,
        errors: Vec::new(),
    })
}

/// Build the end of a CLI turn that the client interrupted.
pub(super) fn result_interrupted() -> Reply {
    Reply::Result(TurnResult {
        subtype: "error_during_execution",
        is_error: true,
        uuid: Uuid::new_v4(),
        duration_ms: Some(10),
        num_turns: Some(1),
        result: None,
        stop_reason: None,
        usage: None,
        terminal_reason: Some("aborted_streaming"),
        local_command: None,
        errors: Vec::new(),
    })
}
