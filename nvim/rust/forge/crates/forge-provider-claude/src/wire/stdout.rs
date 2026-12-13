//! Frames the Claude Code CLI writes to stdout in `--output-format stream-json` mode.
//!
//! Decoding has two stages. The first reads only the `type` (and, for `system` and `result`, the
//! `subtype`) tag. The second decodes the kinds this adapter interprets into typed structs and
//! fails on malformed payloads, keeps kinds the CLI schema names but the adapter ignores as
//! `Recognized` with their raw payload, and reports only kinds the schema does not name as
//! `Unknown`. A CLI upgrade that adds frames therefore never breaks decoding.

use super::content::{AssistantMessage, Usage, UserMessage};
use super::control::{ControlResponse, InboundControlRequest};
use serde::Deserialize;
use serde_json::Value;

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
    /// A frame kind the CLI schema names but this adapter does not interpret.
    Recognized {
        kind: String,
        payload: Value,
    },
    /// A frame kind the CLI schema does not name.
    Unknown {
        kind: String,
        payload: Value,
    },
}

/// Frame kinds the CLI schema names that carry nothing Harness normalizes.
const RECOGNIZED_KINDS: &[&str] = &[
    "keep_alive",
    "tool_progress",
    "tool_use_summary",
    "auth_status",
    "prompt_suggestion",
    "streamlined_text",
    "streamlined_tool_use_summary",
    "transcript_mirror",
    "active_goal",
    "autocompact_state",
    "conversation_reset",
    "api_error",
    "api_metrics",
    "attachment",
    "compact_start",
    "compact_progress",
    "compact_end",
    "hint_clears",
    "hooks_start",
    "open_message_selector",
    "os_notification",
    "refusal_continuation",
    "response_length",
    "session_notice",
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
    NotJson,
    #[error("stdout frame has no type")]
    MissingType,
    #[error("stdout frame `{kind}` has an invalid payload")]
    InvalidPayload { kind: String },
}

impl StdoutFrame {
    /// Decode one complete stdout line.
    pub(crate) fn decode(line: &str) -> Result<Self, FrameDecodeError> {
        let value: Value = serde_json::from_str(line).map_err(|_| FrameDecodeError::NotJson)?;
        Self::from_value(value)
    }

    /// Decode one parsed stdout frame.
    pub(crate) fn from_value(value: Value) -> Result<Self, FrameDecodeError> {
        let super::TypeTag { kind } =
            super::TypeTag::deserialize(&value).map_err(|_| FrameDecodeError::MissingType)?;
        let invalid = |_| FrameDecodeError::InvalidPayload { kind: kind.clone() };
        Ok(match kind.as_str() {
            "assistant" => Self::Assistant(serde_json::from_value(value).map_err(invalid)?),
            "user" => Self::User(serde_json::from_value(value).map_err(invalid)?),
            "result" => Self::Result(serde_json::from_value(value).map_err(invalid)?),
            "system" => Self::System(SystemFrame::from_value(value).map_err(invalid)?),
            "stream_event" => Self::StreamEvent(serde_json::from_value(value).map_err(invalid)?),
            "rate_limit_event" => {
                #[derive(Deserialize)]
                struct Frame {
                    #[serde(default, deserialize_with = "super::optional_field")]
                    rate_limit_info: Option<RateLimit>,
                }
                let frame: Frame = serde_json::from_value(value).map_err(invalid)?;
                Self::RateLimit(Box::new(frame.rate_limit_info.unwrap_or_default()))
            }
            "control_request" => {
                Self::ControlRequest(InboundControlRequest::from_value(value).map_err(invalid)?)
            }
            "control_response" => {
                Self::ControlResponse(ControlResponse::from_value(value).map_err(invalid)?)
            }
            "control_cancel_request" => {
                #[derive(Deserialize)]
                struct Cancellation {
                    request_id: String,
                }
                let Cancellation { request_id } = serde_json::from_value(value).map_err(invalid)?;
                Self::ControlCancelRequest { request_id }
            }
            "command_lifecycle" => {
                Self::CommandLifecycle(serde_json::from_value(value).map_err(invalid)?)
            }
            known if RECOGNIZED_KINDS.contains(&known) || known.starts_with("ui_") => {
                Self::Recognized {
                    kind,
                    payload: value,
                }
            }
            _ => Self::Unknown {
                kind,
                payload: value,
            },
        })
    }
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
    pub parent_tool_use_id: Option<String>,
    #[serde(default)]
    pub uuid: Option<String>,
    #[serde(default, rename = "isReplay")]
    pub is_replay: bool,
    #[serde(default, rename = "isSynthetic")]
    pub is_synthetic: bool,
    #[serde(default)]
    pub tool_use_result: Option<Value>,
}

/// The end of one CLI turn, which begins when a queued user input starts.
#[derive(Clone, Debug, Deserialize, PartialEq)]
pub(crate) struct ResultFrame {
    /// Cumulative estimated conversation cost, when the CLI reports a number.
    #[serde(default, deserialize_with = "super::optional_field")]
    pub total_cost_usd: Option<f64>,
    pub subtype: String,
    #[serde(default)]
    pub is_error: bool,
    #[serde(default, deserialize_with = "super::optional_field")]
    pub result: Option<String>,
    #[serde(default, deserialize_with = "super::optional_rows")]
    pub errors: Vec<String>,
    #[serde(default)]
    pub stop_reason: Option<String>,
    #[serde(default)]
    pub terminal_reason: Option<String>,
    #[serde(default)]
    pub num_turns: Option<u64>,
    #[serde(default)]
    pub duration_ms: Option<u64>,
    #[serde(default)]
    pub usage: Option<Usage>,
    #[serde(default)]
    pub local_command: Option<String>,
    #[serde(default)]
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
        block_kind: String,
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
    /// Signature, partial tool input, citation, or another delta with no displayed text.
    Other,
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
                #[serde(default, deserialize_with = "super::optional_field")]
                content_block: Option<super::TypeTag>,
            },
            ContentBlockDelta {
                index: u64,
                #[serde(default, deserialize_with = "super::optional_field")]
                delta: Option<Delta>,
            },
            ContentBlockStop {
                index: u64,
            },
            MessageDelta {
                #[serde(default, deserialize_with = "super::optional_field")]
                delta: Option<Stop>,
                #[serde(default, deserialize_with = "usage")]
                usage: Option<Usage>,
            },
            MessageStop,
            #[serde(other)]
            Other,
        }
        #[derive(Deserialize)]
        struct Message {
            id: String,
            #[serde(default, deserialize_with = "usage")]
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
        }
        // Omitted usage is allowed. Explicit null is an invalid usage report.
        fn usage<'de, D: serde::Deserializer<'de>>(
            deserializer: D,
        ) -> Result<Option<Usage>, D::Error> {
            Usage::deserialize(deserializer).map(Some)
        }
        let value = Value::deserialize(deserializer)?;
        let super::TypeTag { kind } =
            super::TypeTag::deserialize(&value).map_err(serde::de::Error::custom)?;
        Ok(
            match Event::deserialize(value).map_err(serde::de::Error::custom)? {
                Event::MessageStart { message } => Self::MessageStart {
                    message_id: message.id,
                    usage: message.usage,
                },
                Event::ContentBlockStart {
                    index,
                    content_block,
                } => Self::ContentBlockStart {
                    index,
                    block_kind: content_block.map(|block| block.kind).unwrap_or_default(),
                },
                Event::ContentBlockDelta { index, delta } => Self::ContentBlockDelta {
                    index,
                    delta: match delta {
                        Some(Delta::TextDelta { text }) => {
                            StreamDelta::Text(text.unwrap_or_default())
                        }
                        Some(Delta::ThinkingDelta { thinking }) => {
                            StreamDelta::Thinking(thinking.unwrap_or_default())
                        }
                        None => StreamDelta::Other,
                    },
                },
                Event::ContentBlockStop { index } => Self::ContentBlockStop { index },
                Event::MessageDelta { delta, usage } => Self::MessageDelta {
                    stop_reason: delta.and_then(|delta| delta.stop_reason),
                    usage,
                },
                Event::MessageStop => Self::MessageStop,
                Event::Other => Self::Other { kind },
            },
        )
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
    SessionStateChanged {
        state: String,
    },
    ApiRetry(ApiRetryFrame),
    Informational(InformationalFrame),
    Notification(NotificationFrame),
    /// A subtype the CLI schema names that carries nothing Harness normalizes.
    Recognized {
        subtype: String,
        payload: Value,
    },
    /// A subtype the CLI schema does not name.
    Unknown {
        subtype: String,
        payload: Value,
    },
}

/// System subtypes the CLI schema names that carry nothing Harness normalizes.
const RECOGNIZED_SYSTEM_SUBTYPES: &[&str] = &[
    "control_request_progress",
    "model_refusal_fallback",
    "model_refusal_no_fallback",
    "local_command_output",
    "hook_started",
    "hook_progress",
    "hook_response",
    "plugin_install",
    "task_progress",
    "task_updated",
    "background_tasks_changed",
    "worker_shutting_down",
    "commands_changed",
    "files_persisted",
    "memory_recall",
    "elicitation_complete",
    "permission_denied",
    "mirror_error",
    "post_turn_summary",
    "task_summary",
    "session_metadata",
    "agents_killed",
    "away_summary",
    "cloud_session_delta",
    "code_change_published",
    "dev_intent",
    "feedback_draft_queued",
    "file_attachments_missing",
    "file_snapshot",
    "inherited_asks_settled",
    "instruction_size_warning",
    "memory_saved",
    "model_consent_fallback",
    "model_fallback",
    "peer_message_hold",
    "per_turn_effort_changed",
    "permission_check_status",
    "permission_retry",
    "scheduled_task_fire",
    "session_title_changed",
    "stop_hook_summary",
    "turn_handoff",
    "turn_handoff_available",
    "turn_preempted",
    "vcs_state_changed",
];

impl SystemFrame {
    fn from_value(value: Value) -> Result<Self, serde_json::Error> {
        let super::Subtype { subtype } = super::Subtype::deserialize(&value).unwrap_or_default();
        Ok(match subtype.as_str() {
            "init" => Self::Init(serde_json::from_value(value)?),
            "status" => Self::Status(serde_json::from_value(value)?),
            "compact_boundary" => Self::CompactBoundary(serde_json::from_value(value)?),
            "thinking_tokens" => Self::ThinkingTokens,
            "task_started" => Self::TaskStarted(serde_json::from_value(value)?),
            "task_notification" => Self::TaskNotification(serde_json::from_value(value)?),
            "session_state_changed" => {
                #[derive(Deserialize, Default)]
                struct Change {
                    state: String,
                }
                let Change { state } = serde_json::from_value(value).unwrap_or_default();
                Self::SessionStateChanged { state }
            }
            "api_retry" => Self::ApiRetry(serde_json::from_value(value)?),
            "informational" => Self::Informational(serde_json::from_value(value)?),
            "notification" => Self::Notification(serde_json::from_value(value)?),
            known if RECOGNIZED_SYSTEM_SUBTYPES.contains(&known) => Self::Recognized {
                subtype,
                payload: value,
            },
            _ => Self::Unknown {
                subtype,
                payload: value,
            },
        })
    }
}

/// Session metadata reported when a turn starts.
#[derive(Clone, Debug, Deserialize, PartialEq)]
pub(crate) struct InitFrame {
    pub session_id: String,
    #[serde(default)]
    pub model: Option<String>,
    #[serde(default, rename = "permissionMode")]
    pub permission_mode: Option<String>,
    #[serde(default)]
    pub claude_code_version: Option<String>,
    #[serde(default)]
    pub tools: Vec<String>,
    #[serde(default)]
    pub mcp_servers: Vec<InitMcpServer>,
    #[serde(default)]
    pub skills: Vec<serde::de::IgnoredAny>,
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
    #[serde(default)]
    pub compact_error: Option<String>,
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
    #[serde(default)]
    pub trigger: Option<String>,
    #[serde(default)]
    pub pre_tokens: Option<u64>,
    #[serde(default)]
    pub post_tokens: Option<u64>,
    #[serde(default)]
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
}

/// A retry the CLI schedules after an API failure.
#[derive(Clone, Debug, Deserialize, PartialEq)]
pub(crate) struct ApiRetryFrame {
    #[serde(default)]
    pub attempt: Option<u64>,
    #[serde(default)]
    pub max_retries: Option<u64>,
    #[serde(default)]
    pub error: Option<String>,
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
