//! Frames the Claude Code CLI writes to stdout in `--output-format stream-json` mode.
//!
//! Decoding has two stages. The first reads only the `type` (and, for `system` and `result`, the
//! `subtype`) tag. The second decodes the kinds this adapter interprets into typed structs and
//! fails on malformed payloads, keeps kinds the CLI schema names but the adapter ignores as
//! `Recognized`, and reports only kinds the schema does not name as
//! `Unknown`. A CLI upgrade that adds frames therefore never breaks decoding.

use super::content::{AssistantMessage, Usage, UserMessage};
use super::control::{ControlResponse, InboundControlRequest};
use serde::Deserialize;
use serde::de::IgnoredAny;

/// One decoded stdout frame.
#[derive(Clone, Debug, PartialEq)]
pub(crate) enum StdoutFrame {
    Assistant(AssistantFrame),
    User(UserFrame),
    Result(ResultFrame),
    System(SystemFrame),
    StreamEvent(StreamEventFrame),
    /// Usage information observed by the process's stdout reader.
    RateLimit(Box<RateLimit>),
    ControlRequest(InboundControlRequest),
    ControlResponse(ControlResponse),
    ControlCancelRequest {
        request_id: String,
    },
    CommandLifecycle(CommandLifecycleFrame),
    Notice { title: &'static str, frame: NativeNotice },
    ToolProgress(ToolProgress),
    ToolSummary(ToolSummary),
    Compaction(StatusFrame),
    /// A frame kind the CLI schema names but this adapter does not interpret.
    Recognized {
        kind: String,
    },
    /// A frame kind the CLI schema does not name.
    Unknown {
        kind: String,
    },
}

/// Frame kinds the CLI schema names that carry nothing Harness normalizes.
const RECOGNIZED_KINDS: &[&str] = &[
    "keep_alive",
    "auth_status",
    "prompt_suggestion",
    "streamlined_text",
    "streamlined_tool_use_summary",
    "transcript_mirror",
    "active_goal",
    "api_metrics",
    "attachment",
    "hint_clears",
    "hooks_start",
    "open_message_selector",
    "os_notification",
    "refusal_continuation",
    "response_length",
    "set_expanded_view",
    "set_in_progress_tool_use_ids",
    "stream_mode",
    "thinking_progress",
    "thinking_signature",
    "tombstone",
    "turn_duration",
];

/// Fail decoding of one line without exposing its content.
#[derive(Debug, thiserror::Error)]
pub(crate) enum FrameDecodeError {
    #[error("stdout line is not JSON")]
    NotJson(#[source] serde_json::Error),
    #[error("stdout frame has no type")]
    MissingType(#[source] serde_json::Error),
    #[error("stdout frame `{kind}` has an invalid payload")]
    InvalidPayload {
        kind: String,
        #[source]
        source: serde_json::Error,
    },
}

impl StdoutFrame {
    /// Decode one complete stdout line.
    pub(crate) fn decode(line: &str) -> Result<Self, FrameDecodeError> {
        let super::TypeTag { kind } = serde_json::from_str(line).map_err(|error| {
            if error.is_data() {
                FrameDecodeError::MissingType(error)
            } else {
                FrameDecodeError::NotJson(error)
            }
        })?;
        let invalid = |source| FrameDecodeError::InvalidPayload {
            kind: kind.clone(),
            source,
        };
        Ok(match kind.as_str() {
            "assistant" => Self::Assistant(serde_json::from_str(line).map_err(invalid)?),
            "user" => Self::User(serde_json::from_str(line).map_err(invalid)?),
            "result" => Self::Result(ResultFrame::decode(line).map_err(invalid)?),
            "system" => Self::System(SystemFrame::decode(line).map_err(invalid)?),
            "stream_event" => Self::StreamEvent(serde_json::from_str(line).map_err(invalid)?),
            "rate_limit_event" => {
                #[derive(Deserialize)]
                struct Frame {
                    #[serde(default, deserialize_with = "super::optional_field")]
                    rate_limit_info: Option<RateLimit>,
                }
                let frame: Frame = serde_json::from_str(line).map_err(invalid)?;
                Self::RateLimit(Box::new(frame.rate_limit_info.unwrap_or_default()))
            }
            "control_request" => {
                Self::ControlRequest(InboundControlRequest::decode(line).map_err(invalid)?)
            }
            "control_response" => {
                Self::ControlResponse(ControlResponse::decode(line).map_err(invalid)?)
            }
            "control_cancel_request" => {
                #[derive(Deserialize)]
                struct Cancellation {
                    request_id: String,
                }
                let Cancellation { request_id } = serde_json::from_str(line).map_err(invalid)?;
                Self::ControlCancelRequest { request_id }
            }
            "command_lifecycle" => {
                Self::CommandLifecycle(serde_json::from_str(line).map_err(invalid)?)
            }
            "tool_progress" => Self::ToolProgress(serde_json::from_str(line).map_err(invalid)?),
            "tool_use_summary" => Self::ToolSummary(serde_json::from_str(line).map_err(invalid)?),
            "compact_start" | "compact_progress" | "compact_end" | "autocompact_state" => {
                let mut status: StatusFrame = serde_json::from_str(line).map_err(invalid)?;
                if matches!(kind.as_str(), "compact_start" | "compact_progress") {
                    status.status = Some("compacting".into());
                } else if kind == "compact_end" && status.compact_result.is_none() {
                    let outcome = if status.compact_error.is_some() { "error" } else { "success" };
                    status.compact_result = Some(outcome.into());
                }
                Self::Compaction(status)
            }
            known if RECOGNIZED_KINDS.contains(&known) || known.starts_with("ui_") => {
                Self::Recognized { kind }
            }
            known => match notice_title(known) {
                Some(title) => Self::Notice {
                    title,
                    frame: serde_json::from_str(line).map_err(invalid)?,
                },
                None => Self::Unknown { kind },
            },
        })
    }
}

/// Display fields shared by native advisory frames.
#[derive(Clone, Debug, Default, Deserialize, PartialEq)]
#[serde(default)]
pub(crate) struct NativeNotice {
    #[serde(deserialize_with = "super::optional_field")]
    pub message: Option<String>,
    #[serde(deserialize_with = "super::optional_field")]
    pub text: Option<String>,
    #[serde(deserialize_with = "super::optional_field")]
    pub content: Option<String>,
    #[serde(deserialize_with = "super::optional_field")]
    pub error: Option<String>,
    #[serde(deserialize_with = "super::optional_field")]
    pub decision_reason: Option<String>,
    #[serde(deserialize_with = "super::optional_field")]
    pub tool_name: Option<String>,
    #[serde(deserialize_with = "super::optional_field")]
    pub original_model: Option<String>,
    #[serde(deserialize_with = "super::optional_field")]
    pub fallback_model: Option<String>,
}

/// Running tool and elapsed execution time.
#[derive(Clone, Debug, Deserialize, PartialEq)]
pub(crate) struct ToolProgress {
    pub tool_use_id: String,
    #[serde(default, deserialize_with = "super::optional_field")]
    pub elapsed_time_seconds: Option<f64>,
}

/// Summary of one or more preceding tool calls.
#[derive(Clone, Debug, Deserialize, PartialEq)]
pub(crate) struct ToolSummary {
    #[serde(default, deserialize_with = "super::optional_field")]
    pub summary: Option<String>,
    #[serde(default, deserialize_with = "super::optional_rows")]
    pub preceding_tool_use_ids: Vec<String>,
}

fn notice_title(kind: &str) -> Option<&'static str> {
    Some(match kind {
        "session_notice" => "Session notice",
        "api_error" => "API error",
        "conversation_reset" => "Conversation reset",
        "instruction_size_warning" => "Instruction size warning",
        "file_attachments_missing" => "File attachments missing",
        "model_fallback" => "Model fallback",
        "model_refusal_fallback" => "Model refusal triggered a fallback",
        "model_refusal_no_fallback" => "Model refusal without fallback",
        "model_consent_fallback" => "Model fallback requires consent",
        "per_turn_effort_changed" => "Turn effort changed",
        "permission_denied" => "Permission denied",
        "permission_retry" => "Retrying permission request",
        "permission_check_status" => "Permission check status",
        "turn_preempted" => "Turn preempted",
        _ => return None,
    })
}

/// Observe quota fields independently across partial native events.
#[derive(Clone, Debug, Default, Deserialize, PartialEq)]
#[serde(default, rename_all = "camelCase")]
pub(crate) struct RateLimit {
    #[serde(deserialize_with = "super::optional_field")]
    pub rate_limit_type: Option<String>,
    #[serde(flatten)]
    pub subject: Window,
    #[serde(deserialize_with = "windows")]
    pub unified_windows: std::collections::HashMap<String, Window>,
    #[serde(deserialize_with = "super::optional_field")]
    pub overage_status: Option<String>,
    #[serde(deserialize_with = "super::optional_field")]
    pub is_using_overage: Option<bool>,
    #[serde(deserialize_with = "super::optional_field")]
    pub overage_resets_at: Option<i64>,
}

/// Preserve other windows when the CLI reports an unsupported quota bucket.
fn windows<'de, D: serde::Deserializer<'de>>(
    deserializer: D,
) -> Result<std::collections::HashMap<String, Window>, D::Error> {
    let windows: Option<std::collections::HashMap<String, super::OptionalField<Window>>> =
        super::optional_field(deserializer)?;
    Ok(windows
        .unwrap_or_default()
        .into_iter()
        .filter_map(|(name, window)| window.known().map(|window| (name, window)))
        .collect())
}

/// Decode fields that can arrive separately for one native quota window.
#[derive(Clone, Debug, Default, Deserialize, PartialEq)]
#[serde(default, rename_all = "camelCase")]
pub(crate) struct Window {
    #[serde(deserialize_with = "super::optional_field")]
    pub resets_at: Option<i64>,
    #[serde(deserialize_with = "super::optional_field")]
    pub utilization: Option<f64>,
    #[serde(deserialize_with = "super::optional_field")]
    pub status: Option<String>,
}

/// One completed assistant content block, which shares its API message id with its siblings.
#[derive(Clone, Debug, Deserialize, PartialEq)]
pub(crate) struct AssistantFrame {
    pub message: AssistantMessage,
    #[serde(default)]
    pub agent_id: Option<String>,
    #[serde(default)]
    pub parent_tool_use_id: Option<String>,
    #[serde(default)]
    pub uuid: Option<String>,
    #[serde(default)]
    pub error: Option<String>,
}

/// A user message the CLI authored or echoed.
#[derive(Clone, Debug, Deserialize, PartialEq)]
pub(crate) struct UserFrame {
    pub message: UserMessage,
    #[serde(default)]
    pub agent_id: Option<String>,
    #[serde(default)]
    pub parent_tool_use_id: Option<String>,
    #[serde(default)]
    pub uuid: Option<String>,
    #[serde(default, rename = "isReplay")]
    pub is_replay: bool,
    #[serde(default, rename = "isSynthetic")]
    pub is_synthetic: bool,
    #[serde(default)]
    pub tool_use_result: Option<ToolUseResult>,
}

/// Native tools other than Write and Edit can return arbitrary result metadata.
#[derive(Clone, Debug, Deserialize, PartialEq)]
#[serde(untagged, rename_all_fields = "camelCase")]
pub(crate) enum ToolUseResult {
    Agent {
        #[serde(alias = "agent_id")]
        agent_id: String,
        status: String,
        #[serde(default, deserialize_with = "super::optional_field")]
        content: Option<Vec<super::content::ContentBlock>>,
        #[serde(default, deserialize_with = "super::optional_field")]
        usage: Option<super::content::Usage>,
        #[serde(default, deserialize_with = "super::optional_field")]
        total_duration_ms: Option<u64>,
    },
    Write {
        file_path: String,
        #[serde(default, deserialize_with = "super::optional_field")]
        original_file: Option<String>,
        content: String,
    },
    Edit {
        file_path: String,
        original_file: String,
        old_string: String,
        new_string: String,
        #[serde(default, deserialize_with = "super::optional_field")]
        replace_all: Option<bool>,
    },
    Other(IgnoredAny),
}

/// The end of one CLI turn, which begins when a queued user input starts.
#[derive(Clone, Debug, Deserialize, PartialEq)]
pub(crate) struct ResultFrame {
    /// Cumulative estimated conversation cost, when the CLI reports a number.
    #[serde(default, deserialize_with = "super::optional_field")]
    pub total_cost_usd: Option<f64>,
    pub subtype: String,
    pub is_error: bool,
    #[serde(default, deserialize_with = "super::optional_field")]
    pub result: Option<String>,
    #[serde(default, deserialize_with = "super::optional_rows")]
    pub errors: Vec<String>,
    #[serde(default)]
    pub stop_reason: Option<String>,
    #[serde(default)]
    pub terminal_reason: Option<String>,
    #[serde(default, deserialize_with = "super::optional_field")]
    pub num_turns: Option<u64>,
    #[serde(default, deserialize_with = "super::optional_field")]
    pub duration_ms: Option<u64>,
    #[serde(default, deserialize_with = "super::optional_field")]
    pub usage: Option<Usage>,
    #[serde(default)]
    pub local_command: Option<String>,
    #[serde(default, deserialize_with = "super::optional_field")]
    pub api_error_status: Option<u64>,
    #[serde(default, deserialize_with = "super::optional_field")]
    pub origin: Option<Origin>,
    pub uuid: String,
    #[serde(default)]
    pub session_id: Option<String>,
}

/// Identify CLI-initiated turns separately from human prompts.
#[derive(Clone, Debug, Deserialize, PartialEq)]
pub(crate) struct Origin {
    kind: String,
}

impl ResultFrame {
    fn decode(line: &str) -> serde_json::Result<Self> {
        use serde::de::Error as _;

        let frame: Self = serde_json::from_str(line)?;
        if !matches!(
            frame.subtype.as_str(),
            "success"
                | "error_during_execution"
                | "error_max_turns"
                | "error_max_budget_usd"
                | "error_max_structured_output_retries"
        ) {
            return Err(serde_json::Error::custom("unsupported Claude result subtype"));
        }
        if frame.uuid.trim().is_empty() {
            return Err(serde_json::Error::custom("Claude result identity is empty"));
        }
        Ok(frame)
    }

    /// Collect the CLI's errors in order, using its answer only for an explicit error.
    pub(crate) fn failure_message(&self) -> Option<String> {
        let errors = self
            .errors
            .iter()
            .map(String::as_str)
            .filter(|text| !text.trim().is_empty())
            .collect::<Vec<_>>();
        if !errors.is_empty() {
            return Some(errors.join("\n"));
        }
        self.result
            .as_ref()
            .filter(|text| self.is_error && !text.trim().is_empty())
            .cloned()
    }

    /// Report whether the turn ended because the client interrupted it.
    pub(crate) fn interrupted(&self) -> bool {
        self.subtype == "error_during_execution"
            && matches!(
                self.terminal_reason.as_deref(),
                Some("aborted_streaming" | "aborted_tools")
            )
    }

    /// Report whether the CLI started this turn on its own instead of for client input.
    pub(crate) fn unsolicited(&self) -> bool {
        self.origin
            .as_ref()
            .is_some_and(|origin| origin.kind != "human")
    }
}

/// One raw Messages API stream event, forwarded with `--include-partial-messages`.
#[derive(Clone, Debug, Deserialize, PartialEq)]
pub(crate) struct StreamEventFrame {
    pub event: StreamEvent,
    #[serde(default)]
    pub agent_id: Option<String>,
    #[serde(default)]
    pub parent_tool_use_id: Option<String>,
}

/// The stream events this adapter interprets; other events decode as `Other`.
#[derive(Clone, Debug, PartialEq)]
pub(crate) enum StreamEvent {
    MessageStart {
        message_id: String,
        /// Prompt usage the API reports once it accepts the request.
        usage: Option<Usage>,
    },
    ContentBlockStart {
        index: u64,
    },
    ContentBlockDelta {
        index: u64,
        delta: StreamDelta,
    },
    ContentBlockStop {
        index: u64,
    },
    MessageDelta {
        stop_reason: Option<String>,
        usage: Option<Usage>,
    },
    MessageStop,
    Other {
        kind: String,
    },
}

/// One content delta of a streamed block.
#[derive(Clone, Debug, PartialEq)]
pub(crate) enum StreamDelta {
    Text(String),
    Thinking(String),
    InputJson(String),
}

impl<'de> Deserialize<'de> for StreamEvent {
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        #[derive(Deserialize)]
        #[serde(tag = "type", rename_all = "snake_case")]
        enum Event {
            MessageStart {
                message: Message,
            },
            ContentBlockStart {
                index: u64,
            },
            ContentBlockDelta {
                #[serde(default, deserialize_with = "super::optional_field")]
                index: Option<u64>,
                delta: Delta,
            },
            ContentBlockStop {
                index: u64,
            },
            MessageDelta {
                #[serde(default, deserialize_with = "super::optional_field")]
                delta: Option<Stop>,
                #[serde(default, deserialize_with = "super::optional_field")]
                usage: Option<Usage>,
            },
            MessageStop,
            #[serde(untagged)]
            Other(super::TypeTag),
        }
        #[derive(Deserialize)]
        struct Message {
            id: String,
            #[serde(default, deserialize_with = "super::optional_field")]
            usage: Option<Usage>,
        }
        #[derive(Deserialize)]
        struct Stop {
            stop_reason: Option<String>,
        }
        #[derive(Deserialize)]
        #[serde(tag = "type", rename_all = "snake_case")]
        enum Delta {
            TextDelta {
                #[serde(default, deserialize_with = "super::optional_field")]
                text: Option<String>,
            },
            ThinkingDelta {
                #[serde(default, deserialize_with = "super::optional_field")]
                thinking: Option<String>,
            },
            InputJsonDelta { partial_json: String },
            #[serde(other)]
            Other,
        }
        Ok(match Event::deserialize(deserializer)? {
            Event::MessageStart { message } => Self::MessageStart {
                message_id: message.id,
                usage: message.usage,
            },
            Event::ContentBlockStart { index } => Self::ContentBlockStart { index },
            Event::ContentBlockDelta { index, delta } => match (index, delta) {
                (Some(index), Delta::TextDelta { text: Some(text) }) => Self::ContentBlockDelta {
                    index,
                    delta: StreamDelta::Text(text),
                },
                (
                    Some(index),
                    Delta::ThinkingDelta {
                        thinking: Some(thinking),
                    },
                ) => Self::ContentBlockDelta {
                    index,
                    delta: StreamDelta::Thinking(thinking),
                },
                (Some(index), Delta::InputJsonDelta { partial_json }) => Self::ContentBlockDelta {
                    index,
                    delta: StreamDelta::InputJson(partial_json),
                },
                (None, Delta::InputJsonDelta { .. }) => {
                    return Err(serde::de::Error::custom("missing Claude tool delta index"));
                }
                (_, Delta::TextDelta { .. } | Delta::ThinkingDelta { .. }) => {
                    tracing::warn!("Claude reported a malformed text delta");
                    Self::Other {
                        kind: "content_block_delta".into(),
                    }
                }
                (_, Delta::Other) => Self::Other {
                    kind: "content_block_delta".into(),
                },
            },
            Event::ContentBlockStop { index } => Self::ContentBlockStop { index },
            Event::MessageDelta { delta, usage } => Self::MessageDelta {
                stop_reason: delta.and_then(|delta| delta.stop_reason),
                usage,
            },
            Event::MessageStop => Self::MessageStop,
            // An untagged extension must never swallow a malformed known event.
            Event::Other(super::TypeTag { kind }) => match kind.as_str() {
                "message_start"
                | "content_block_start"
                | "content_block_delta"
                | "content_block_stop"
                | "message_delta"
                | "message_stop" => {
                    return Err(serde::de::Error::custom("malformed Claude stream event"));
                }
                _ => Self::Other { kind },
            },
        })
    }
}

/// Delivery progress of one client user frame stamped with a `uuid`.
#[derive(Clone, Debug, Deserialize, PartialEq)]
pub(crate) struct CommandLifecycleFrame {
    pub command_uuid: String,
    pub state: CommandState,
}

/// Lifecycle state of a client command.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq)]
#[serde(rename_all = "snake_case")]
pub(crate) enum CommandState {
    /// The CLI received the command and queued it.
    Queued,
    /// The command entered the conversation, either starting a turn or joining the running one.
    Started,
    /// The turn that consumed the command finished.
    Completed,
    /// An interrupt discarded the command, either while it was still queued or with the turn that
    /// consumed it. The CLI prints a `result` only in the second case.
    Cancelled,
    #[serde(other)]
    Other,
}

/// A `system` frame, discriminated by `subtype`.
#[derive(Clone, Debug, PartialEq)]
pub(crate) enum SystemFrame {
    Init(InitFrame),
    Status(StatusFrame),
    CompactBoundary(CompactBoundaryFrame),
    ThinkingTokens,
    TaskStarted(TaskFrame),
    TaskNotification(TaskFrame),
    TaskProgress(TaskFrame),
    AgentsKilled(AgentsKilled),
    Notice { title: &'static str, frame: NativeNotice },
    SessionStateChanged {
        state: String,
    },
    ApiRetry(ApiRetryFrame),
    Informational(InformationalFrame),
    Notification(NotificationFrame),
    /// A subtype the CLI schema names that carries nothing Harness normalizes.
    Recognized {
        subtype: String,
    },
    /// A subtype the CLI schema does not name.
    Unknown {
        subtype: String,
    },
}

/// System subtypes the CLI schema names that carry nothing Harness normalizes.
const RECOGNIZED_SYSTEM_SUBTYPES: &[&str] = &[
    "control_request_progress",
    "local_command_output",
    "hook_started",
    "hook_progress",
    "hook_response",
    "plugin_install",
    "background_tasks_changed",
    "worker_shutting_down",
    "commands_changed",
    "files_persisted",
    "memory_recall",
    "elicitation_complete",
    "mirror_error",
    "post_turn_summary",
    "session_metadata",
    "away_summary",
    "cloud_session_delta",
    "code_change_published",
    "dev_intent",
    "feedback_draft_queued",
    "file_snapshot",
    "inherited_asks_settled",
    "memory_saved",
    "peer_message_hold",
    "scheduled_task_fire",
    "session_title_changed",
    "stop_hook_summary",
    "turn_handoff",
    "turn_handoff_available",
    "vcs_state_changed",
];

impl SystemFrame {
    fn decode(line: &str) -> Result<Self, serde_json::Error> {
        let super::Subtype { subtype } = serde_json::from_str(line).unwrap_or_default();
        Ok(match subtype.as_str() {
            "init" => Self::Init(serde_json::from_str(line)?),
            "status" => Self::Status(serde_json::from_str(line)?),
            "compact_boundary" => Self::CompactBoundary(serde_json::from_str(line)?),
            "thinking_tokens" => Self::ThinkingTokens,
            "task_started" => Self::TaskStarted(serde_json::from_str(line)?),
            "task_notification" => Self::TaskNotification(serde_json::from_str(line)?),
            "task_progress" | "task_updated" | "task_summary" => {
                Self::TaskProgress(serde_json::from_str(line)?)
            }
            "agents_killed" => Self::AgentsKilled(serde_json::from_str(line)?),
            "session_state_changed" => {
                #[derive(Deserialize, Default)]
                struct Change {
                    state: String,
                }
                let Change { state } = serde_json::from_str(line).unwrap_or_default();
                Self::SessionStateChanged { state }
            }
            "api_retry" => Self::ApiRetry(serde_json::from_str(line)?),
            "informational" => Self::Informational(serde_json::from_str(line)?),
            "notification" => Self::Notification(serde_json::from_str(line)?),
            known if RECOGNIZED_SYSTEM_SUBTYPES.contains(&known) => Self::Recognized { subtype },
            known => match notice_title(known) {
                Some(title) => Self::Notice {
                    title,
                    frame: serde_json::from_str(line)?,
                },
                None => Self::Unknown { subtype },
            },
        })
    }
}

/// Session metadata reported when a turn starts.
#[derive(Clone, Debug, Deserialize, PartialEq)]
pub(crate) struct InitFrame {
    pub session_id: String,
    #[serde(default, deserialize_with = "super::optional_field")]
    pub model: Option<String>,
    #[serde(default, rename = "permissionMode")]
    pub permission_mode: Option<String>,
    #[serde(default, deserialize_with = "super::optional_field")]
    pub claude_code_version: Option<String>,
    #[serde(default)]
    pub tools: Vec<String>,
    #[serde(default)]
    pub mcp_servers: Vec<InitMcpServer>,
    #[serde(default, deserialize_with = "super::reported_rows")]
    pub skills: Option<Vec<String>>,
    #[serde(default)]
    pub capabilities: Vec<String>,
}

/// One MCP server's connection state at turn start.
#[derive(Clone, Debug, Deserialize, PartialEq)]
pub(crate) struct InitMcpServer {
    pub name: String,
    pub status: String,
    #[serde(default)]
    pub error: Option<forge_provider_runtime::error::McpError>,
}

/// Run status, including the compaction phase of `/compact`.
#[derive(Clone, Debug, Deserialize, PartialEq)]
pub(crate) struct StatusFrame {
    #[serde(default)]
    pub status: Option<String>,
    #[serde(default, rename = "permissionMode")]
    pub permission_mode: Option<String>,
    #[serde(default)]
    pub compact_result: Option<String>,
    /// The CLI's explanation of a failed `compact_result`, such as "Not enough messages to
    /// compact."; the CLI omits it in some sessions.
    #[serde(default, deserialize_with = "super::optional_field")]
    pub compact_error: Option<String>,
    #[serde(default)]
    pub compact_metadata: Option<CompactMetadata>,
    /// The frame's identity, which names a compaction the CLI started on its own.
    #[serde(default)]
    pub uuid: Option<String>,
}

/// The boundary a completed compaction leaves in the transcript.
#[derive(Clone, Debug, Deserialize, PartialEq)]
pub(crate) struct CompactBoundaryFrame {
    pub compact_metadata: CompactMetadata,
    pub uuid: String,
}

/// Token accounting of one compaction.
#[derive(Clone, Debug, Deserialize, PartialEq)]
pub(crate) struct CompactMetadata {
    #[serde(default, deserialize_with = "super::optional_field")]
    pub trigger: Option<String>,
    #[serde(default, deserialize_with = "super::optional_field")]
    pub pre_tokens: Option<u64>,
    #[serde(default, deserialize_with = "super::optional_field")]
    pub post_tokens: Option<u64>,
    #[serde(default, deserialize_with = "super::optional_field")]
    pub duration_ms: Option<u64>,
}

/// A native task, which a foreground shell or subagent tool also reports.
#[derive(Clone, Debug, Deserialize, PartialEq)]
pub(crate) struct TaskFrame {
    pub task_id: String,
    #[serde(default)]
    pub tool_use_id: Option<String>,
    #[serde(default)]
    pub is_backgrounded: Option<bool>,
    #[serde(default)]
    pub status: Option<String>,
    #[serde(default)]
    pub task_type: Option<String>,
    #[serde(default, deserialize_with = "super::optional_field")]
    pub description: Option<String>,
    #[serde(default, deserialize_with = "super::optional_field")]
    pub summary: Option<String>,
    #[serde(default, deserialize_with = "super::optional_field")]
    pub patch: Option<TaskPatch>,
}

/// Display metadata changed on a native task.
#[derive(Clone, Debug, Deserialize, PartialEq)]
pub(crate) struct TaskPatch {
    pub description: Option<String>,
}

/// Native agent IDs the CLI reports having stopped.
#[derive(Clone, Debug, Deserialize, PartialEq)]
pub(crate) struct AgentsKilled {
    #[serde(default)]
    pub agent_ids: Vec<String>,
}

/// A retry the CLI schedules after an API failure.
#[derive(Clone, Debug, Deserialize, PartialEq)]
pub(crate) struct ApiRetryFrame {
    #[serde(default)]
    pub attempt: Option<u64>,
    #[serde(default)]
    pub max_retries: Option<u64>,
}

/// An informational notice attached to the conversation.
#[derive(Clone, Debug, Deserialize, PartialEq)]
pub(crate) struct InformationalFrame {
    #[serde(default)]
    pub content: String,
    #[serde(default)]
    pub level: Option<String>,
}

/// A user-facing notification.
#[derive(Clone, Debug, Deserialize, PartialEq)]
pub(crate) struct NotificationFrame {
    #[serde(default)]
    pub text: String,
    #[serde(default)]
    pub priority: Option<String>,
}

#[cfg(test)]
mod tests {
    use super::StdoutFrame;

    #[test]
    fn invalid_payload_keeps_json_source_without_echoing_frame_contents() {
        let error =
            StdoutFrame::decode(r#"{"type":"assistant","secretMarker":"value"}"#).unwrap_err();

        assert!(!error.to_string().contains("secretMarker"));
        let mut source = std::error::Error::source(&error);
        let mut retained_json_error = false;
        while let Some(error) = source {
            retained_json_error |= error.is::<serde_json::Error>();
            source = error.source();
        }
        assert!(retained_json_error);
    }
}
