//! Antigravity extensions and the subset of native discovery data used by Forge.
use agent_client_protocol::JsonRpcMessage;
use agent_client_protocol::v1::schema::{
    CreateElicitationRequest, McpServer, RequestPermissionResponse,
};
use serde::{Deserialize, Serialize};
use serde_json::Value;

pub(crate) mod transcript;

/// Initialize ACP with the client features that this adapter handles.
#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct Initialize {
    protocol_version: u8,
    client_info: ClientInfo,
    client_capabilities: ClientCapabilities,
}

impl Default for Initialize {
    fn default() -> Self {
        Self {
            protocol_version: 1,
            client_info: ClientInfo {
                name: "forge-harness",
                title: "Forge Harness",
                version: env!("CARGO_PKG_VERSION"),
            },
            client_capabilities: ClientCapabilities::default(),
        }
    }
}

/// Match a capability object regardless of its optional fields.
#[derive(Default, Serialize, Deserialize)]
pub(super) struct Capability {}

/// Read the version and capabilities that Antigravity negotiated.
#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
pub(super) struct Handshake {
    pub(super) protocol_version: u64,
    pub(super) agent_info: AgentInfo,
    pub(super) agent_capabilities: AgentCapabilities,
}

/// Recognize versions without requiring a display name.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct AgentInfo {
    pub(super) version: Option<String>,
}

/// Keep optional features independent of each other.
#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
pub(super) struct AgentCapabilities {
    pub(super) session_capabilities: SessionCapabilities,
    pub(super) mcp_capabilities: McpCapabilities,
    pub(super) prompt_capabilities: PromptCapabilities,
    #[serde(rename = "_meta")]
    pub(super) meta: Option<Metadata<SystemSupport>>,
}

/// Record supported operations.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct SessionCapabilities {
    pub(super) resume: Option<Capability>,
    pub(super) close: Option<Capability>,
    pub(super) title: Option<Capability>,
    pub(super) fork: Option<Capability>,
    pub(super) subagents: Option<Capability>,
}

/// Read the required MCP transport.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct McpCapabilities {
    pub(super) http: bool,
}

/// Read optional image support.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct PromptCapabilities {
    pub(super) image: bool,
}

/// Open or resume a session with the negotiated append extension.
#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct OpenSession<'a> {
    pub(super) cwd: &'a str,
    pub(super) mcp_servers: Vec<McpServer>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(super) session_id: Option<&'a str>,
    #[serde(rename = "_meta", skip_serializing_if = "Option::is_none")]
    pub(super) meta: Option<Metadata<SystemPrompt<&'a str>>>,
}

/// Scope extensions to the provider namespace.
#[derive(Serialize, Deserialize)]
pub(super) struct Metadata<T> {
    pub(super) antigravity: Option<T>,
}

/// Encode the append request or read advertised support.
#[derive(Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct SystemPrompt<T> {
    pub(super) system_prompt: Append<T>,
}

/// Read optional support in a metadata object that may contain unrelated fields.
#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct SystemSupport {
    pub(super) system_prompt: Option<Append<bool>>,
}

/// Bind appended content to its negotiated operation.
#[derive(Serialize, Deserialize)]
pub(super) struct Append<T> {
    pub(super) append: T,
}

/// Select a model on runtimes without a model config control.
#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct SetModel<'a> {
    pub(super) session_id: &'a str,
    pub(super) model_id: &'a str,
}

/// Change a session title.
#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct SetTitle<'a> {
    pub(super) session_id: &'a str,
    pub(super) title: &'a str,
}

/// Read opening metadata separately from the mutable configuration.
#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct Opened {
    pub(super) session_id: Option<String>,
    #[serde(rename = "_meta")]
    pub(super) meta: Option<Metadata<Subscription>>,
    #[serde(flatten)]
    pub(super) catalog: Catalog,
}

/// Read a subscription name if the provider supplies one.
#[derive(Deserialize)]
pub(super) struct Subscription {
    pub(super) tier: Option<Tier>,
}

/// Read the provider tier label.
#[derive(Deserialize)]
pub(super) struct Tier {
    pub(super) name: Option<String>,
}

/// Retain the opening model and mode snapshots across config replacements.
#[derive(Clone, Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
pub(super) struct Catalog {
    pub(super) models: Models,
    pub(super) modes: Modes,
    pub(super) config_options: Vec<ConfigOption>,
}

/// Preserve the active native model independently from its config control.
#[derive(Clone, Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
pub(super) struct Models {
    pub(super) current_model_id: Option<String>,
    pub(super) available_models: Vec<Choice>,
}

/// Read advertised mode identifiers.
#[derive(Clone, Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
pub(super) struct Modes {
    pub(super) available_modes: Vec<Mode>,
}

/// Identify an available session mode.
#[derive(Clone, Deserialize)]
pub(super) struct Mode {
    pub(super) id: String,
}

/// Decode both legacy concrete models and the choices of select controls.
#[derive(Clone, Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
pub(super) struct Choice {
    pub(super) model_id: Option<String>,
    pub(super) value: Option<String>,
    #[serde(deserialize_with = "selection")]
    pub(super) name: Option<String>,
    #[serde(deserialize_with = "selection")]
    pub(super) description: Option<String>,
}

/// Read a select control without interpreting unrelated boolean controls.
#[derive(Clone, Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
pub(super) struct ConfigOption {
    pub(super) id: String,
    pub(super) category: Option<String>,
    #[serde(rename = "type")]
    pub(super) kind: Option<String>,
    #[serde(deserialize_with = "selection")]
    pub(super) current_value: Option<String>,
    pub(super) options: Option<Vec<Choice>>,
}

#[derive(Serialize)]
struct ClientInfo {
    name: &'static str,
    title: &'static str,
    version: &'static str,
}

#[derive(Default, Serialize)]
struct ClientCapabilities {
    session: ClientSession,
    subagents: Capability,
}

#[derive(Default, Serialize)]
#[serde(rename_all = "camelCase")]
struct ClientSession {
    compaction: Capability,
    config_options: ClientConfig,
    notices: Capability,
}

#[derive(Default, Serialize)]
struct ClientConfig {
    boolean: Capability,
}

/// Ignore non-string values published by other control types.
fn selection<'de, D: serde::Deserializer<'de>>(input: D) -> Result<Option<String>, D::Error> {
    Ok(String::deserialize(input).ok())
}

/// Combine sparse updates. Keep extension fields because a changed observation
/// invalidates an approval that was still pending for the previous snapshot.
#[derive(Clone, Default, Deserialize, Serialize, PartialEq)]
#[serde(default, rename_all = "camelCase")]
pub(super) struct Tool {
    pub(super) tool_call_id: String,
    pub(super) status: Option<String>,
    pub(super) name: Option<String>,
    pub(super) title: Option<String>,
    pub(super) kind: Option<String>,
    pub(super) raw_input: Value,
    pub(super) raw_output: Value,
    pub(super) locations: Option<Reported<Vec<Reported<Location>>>>,
    pub(super) content: Option<Reported<Vec<Reported<Block>>>>,
    #[serde(rename = "_meta")]
    pub(super) meta: Option<Reported<ToolMetadata>>,
    #[serde(flatten)]
    extensions: std::collections::BTreeMap<String, Value>,
}

impl Tool {
    /// Require evidence of an operation on an unobserved permission callback.
    pub(super) fn has_descriptor(&self) -> bool {
        self.name.is_some()
            || self.title.is_some()
            || self.kind.is_some()
            || !self.raw_input.is_null()
            || self.locations.is_some()
            || self.content.is_some()
            || self.meta.is_some()
    }

    /// Preserve the last non-null value of each field across partial frames.
    pub(super) fn merge(&mut self, update: Self) {
        if !update.tool_call_id.is_empty() {
            self.tool_call_id = update.tool_call_id;
        }
        self.status = update.status.or(self.status.take());
        self.name = update.name.or(self.name.take());
        self.title = update.title.or(self.title.take());
        self.kind = update.kind.or(self.kind.take());
        self.locations = update.locations.or(self.locations.take());
        self.content = update.content.or(self.content.take());
        self.meta = update.meta.or(self.meta.take());
        for (field, replacement) in [
            (&mut self.raw_input, update.raw_input),
            (&mut self.raw_output, update.raw_output),
        ] {
            if !replacement.is_null() {
                *field = replacement;
            }
        }
        self.extensions.extend(
            update
                .extensions
                .into_iter()
                .filter(|(_, value)| !value.is_null()),
        );
    }
}

/// Classify requests before dispatch. Only permissions receive permission outcomes.
pub(super) enum ClientRequest {
    Permission(Box<Permission>),
    MalformedPermission,
    Elicitation,
    Unsupported,
}

pub(super) enum ClientReply {
    Permission(RequestPermissionResponse),
    UnsupportedElicitation,
}

impl ClientRequest {
    pub(super) fn decode(method: &str, params: &Value) -> Self {
        match method {
            "session/request_permission" => Box::<Permission>::deserialize(params)
                .map(Self::Permission)
                .unwrap_or(Self::MalformedPermission),
            method
                if CreateElicitationRequest::matches_method(method)
                    && CreateElicitationRequest::deserialize(params).is_ok() =>
            {
                Self::Elicitation
            }
            _ => Self::Unsupported,
        }
    }
}

/// Read the authority offered by the current permission request.
#[derive(Deserialize, Serialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct Permission {
    pub(super) session_id: String,
    pub(super) tool_call: Tool,
    pub(super) options: Vec<PermissionOption>,
}

/// Keep unrecognized option kinds so they still participate in ID uniqueness checks.
#[derive(Deserialize, Serialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct PermissionOption {
    pub(super) option_id: String,
    pub(super) kind: String,
}

/// Route by session and update kind before validating any method-specific evidence.
#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct Notification {
    #[serde(default)]
    pub(super) session_id: String,
    #[serde(default, rename = "update", deserialize_with = "update_kind")]
    pub(super) kind: UpdateKind,
}

#[derive(Deserialize)]
#[serde(field_identifier, rename_all = "snake_case")]
pub(super) enum UpdateKind {
    AvailableCommandsUpdate,
    ConfigOptionUpdate,
    CurrentModeUpdate,
    CompactionUpdate,
    CompactionSummaryChunk,
    UsageUpdate,
    SubagentSpawned,
    SubagentStateUpdate,
    SubagentUpdate,
    SessionRewound,
    AgentMessageChunk,
    AgentThoughtChunk,
    Plan,
    ToolCall,
    ToolCallUpdate,
    SessionInfoUpdate,
    UserMessageChunk,
    Notice,
    Other(String),
}

impl Default for UpdateKind {
    fn default() -> Self {
        Self::Other(String::new())
    }
}

fn update_kind<'de, D: serde::Deserializer<'de>>(input: D) -> Result<UpdateKind, D::Error> {
    #[derive(Deserialize)]
    #[serde(rename_all = "camelCase")]
    struct Tag {
        session_update: UpdateKind,
    }
    Ok(Tag::deserialize(input)
        .map(|tag| tag.session_update)
        .unwrap_or_default())
}

/// An admitted update. Incomplete compactions still produce a warning at the owning thread.
pub(super) enum SessionUpdate<'a> {
    Spawned(ChildSession<'a>),
    ChildState(ChildSession<'a>),
    ChildMetadata(ChildMetadata),
    AvailableCommands,
    Configuration(Catalog),
    Message { thought: bool, chunk: Chunk<'a> },
    Tool(Box<Tool>),
    Compaction(Option<Compaction<'a>>),
    Summary(Chunk<'a>),
    Usage(Window),
    Notice(Notice<'a>),
    Ignored,
    Unsupported(String),
}

impl UpdateKind {
    /// Borrow only the fields the session consumes. A malformed tool or catalog must
    /// fail the observation, while malformed optional display data can be ignored.
    pub(super) fn decode(self, parameter: &Value) -> serde_json::Result<SessionUpdate<'_>> {
        #[derive(Deserialize)]
        struct Payload<T> {
            update: T,
        }
        fn body<'a, T: Deserialize<'a>>(parameter: &'a Value) -> serde_json::Result<T> {
            Ok(Payload::<T>::deserialize(parameter)?.update)
        }
        Ok(match self {
            Self::AvailableCommandsUpdate => SessionUpdate::AvailableCommands,
            Self::ConfigOptionUpdate => SessionUpdate::Configuration(body(parameter)?),
            Self::AgentMessageChunk | Self::AgentThoughtChunk => SessionUpdate::Message {
                thought: matches!(self, Self::AgentThoughtChunk),
                chunk: body(parameter).unwrap_or_default(),
            },
            Self::ToolCall | Self::ToolCallUpdate => SessionUpdate::Tool(body(parameter)?),
            Self::CompactionUpdate => SessionUpdate::Compaction(body(parameter).ok()),
            Self::CompactionSummaryChunk => {
                SessionUpdate::Summary(body(parameter).unwrap_or_default())
            }
            Self::UsageUpdate => SessionUpdate::Usage(body(parameter).unwrap_or_default()),
            Self::Notice => SessionUpdate::Notice(body(parameter).unwrap_or_default()),
            Self::SubagentSpawned => SessionUpdate::Spawned(body(parameter).unwrap_or_default()),
            Self::SubagentStateUpdate => {
                SessionUpdate::ChildState(body(parameter).unwrap_or_default())
            }
            Self::SubagentUpdate => match body::<ChildMetadata>(parameter) {
                Ok(child) => SessionUpdate::ChildMetadata(child),
                Err(_) => {
                    tracing::warn!("Antigravity reported child metadata without a usable identity");
                    SessionUpdate::Ignored
                }
            },
            // The host tracks steers itself. A live user chunk cannot identify a submission.
            Self::Plan
            | Self::SessionRewound
            | Self::CurrentModeUpdate
            | Self::SessionInfoUpdate
            | Self::UserMessageChunk => SessionUpdate::Ignored,
            Self::Other(kind) => SessionUpdate::Unsupported(kind),
        })
    }
}

/// Link a child only through its parent's explicit ACP announcement.
#[derive(Default, Deserialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct ChildSession<'a> {
    pub(super) subagent_session_id: &'a str,
    pub(super) state: Option<&'a str>,
}

/// Keep valid child labels independently while preserving explicit clears.
#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct ChildMetadata {
    pub(super) session_id: String,
    #[serde(default, deserialize_with = "optional_label")]
    pub(super) title: Option<Option<String>>,
    #[serde(default, deserialize_with = "optional_label")]
    pub(super) description: Option<Option<String>>,
}

fn optional_label<'de, D: serde::Deserializer<'de>>(
    input: D,
) -> Result<Option<Option<String>>, D::Error> {
    match Option::<Reported<String>>::deserialize(input)? {
        None => Ok(Some(None)),
        Some(Reported::Valid(text)) => Ok(Some(Some(text))),
        Some(Reported::Malformed(_)) => {
            tracing::warn!("Antigravity reported a malformed child label");
            Ok(None)
        }
    }
}

/// Read a piece of model output or a compaction summary.
#[derive(Deserialize, Default)]
#[serde(default, rename_all = "camelCase")]
pub(super) struct Chunk<'a> {
    pub(super) message_id: Option<&'a str>,
    pub(super) compaction_id: Option<&'a str>,
    #[serde(borrow)]
    pub(super) content: Option<Text<'a>>,
}

/// Read plain text from a native content block.
#[derive(Default, Deserialize)]
pub(super) struct Text<'a> {
    pub(super) text: Option<&'a str>,
}

/// Interpret window usage only when both fields are available.
#[derive(Deserialize, Default)]
pub(super) struct Window {
    pub(super) used: Option<u64>,
    pub(super) size: Option<u64>,
}

/// Read display text independently of optional metadata.
#[derive(Deserialize, Default)]
pub(super) struct Notice<'a> {
    pub(super) title: Option<&'a str>,
    pub(super) description: Option<&'a str>,
}

/// Identify compaction and its trigger.
#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct Compaction<'a> {
    pub(super) compaction_id: &'a str,
    pub(super) status: &'a str,
    pub(super) trigger: Option<&'a str>,
    #[serde(borrow)]
    pub(super) summary: Option<Vec<Text<'a>>>,
    #[serde(rename = "_meta", borrow)]
    pub(super) meta: Option<Trigger<'a>>,
}

/// Read an optional trigger from compaction metadata.
#[derive(Deserialize)]
pub(super) struct Trigger<'a> {
    pub(super) trigger: Option<&'a str>,
}

/// Extract command output when the opaque native result carries command evidence.
#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct CommandOutput<'a> {
    pub(super) combined_output: &'a str,
    pub(super) exit_code: Option<i64>,
}

/// Keep malformed evidence so it can invalidate prior approvals and fail authorization.
#[derive(Clone, Deserialize, Serialize, PartialEq)]
#[serde(untagged)]
pub(super) enum Reported<T> {
    Valid(T),
    Malformed(Value),
}

impl<T> Reported<T> {
    pub(super) fn checked(&self) -> Result<&T, InvalidEvidenceError> {
        match self {
            Self::Valid(value) => Ok(value),
            Self::Malformed(_) => Err(InvalidEvidenceError),
        }
    }
}

/// Identify a malformed ACP evidence value retained for display and authorization checks.
#[derive(Debug, thiserror::Error)]
#[error("malformed ACP tool evidence")]
pub(super) struct InvalidEvidenceError;

/// Display can use individual valid rows even when other evidence is malformed.
pub(super) fn display_rows<T>(
    collection: &Option<Reported<Vec<Reported<T>>>>,
) -> impl Iterator<Item = &T> {
    collection
        .iter()
        .filter_map(|rows| rows.checked().ok())
        .flatten()
        .filter_map(|row| row.checked().ok())
}

/// An omitted field and an explicit null differ when comparing approval snapshots.
fn present<'de, D: serde::Deserializer<'de>, T: Deserialize<'de>>(
    input: D,
) -> Result<Option<T>, D::Error> {
    T::deserialize(input).map(Some)
}

#[derive(Clone, Deserialize, Serialize, PartialEq, Default)]
pub(super) struct ToolMetadata {
    #[serde(
        default,
        deserialize_with = "present",
        skip_serializing_if = "Option::is_none"
    )]
    pub(super) mcp: Option<Option<Identity>>,
    #[serde(flatten)]
    pub(super) extensions: std::collections::BTreeMap<String, Value>,
}

#[derive(Clone, Deserialize, Serialize, PartialEq, Default)]
pub(super) struct Identity {
    pub(super) server: String,
    pub(super) tool: String,
    #[serde(flatten)]
    pub(super) extensions: std::collections::BTreeMap<String, Value>,
}

/// Preserve unknown block types without accepting malformed known blocks.
#[derive(Clone, Deserialize, Serialize, PartialEq)]
#[serde(tag = "type", rename_all = "snake_case")]
pub(super) enum Block {
    Diff {
        path: String,
        #[serde(
            rename = "newText",
            default,
            deserialize_with = "present",
            skip_serializing_if = "Option::is_none"
        )]
        new_text: Option<Option<String>>,
        #[serde(
            rename = "oldText",
            default,
            deserialize_with = "present",
            skip_serializing_if = "Option::is_none"
        )]
        old_text: Option<Option<String>>,
        #[serde(flatten)]
        extensions: std::collections::BTreeMap<String, Value>,
    },
    Content {
        #[serde(
            default,
            deserialize_with = "present",
            skip_serializing_if = "Option::is_none"
        )]
        content: Option<Option<Body>>,
        #[serde(flatten)]
        extensions: std::collections::BTreeMap<String, Value>,
    },
    #[serde(untagged)]
    Other(ExtensionBlock),
}

#[derive(Clone, Deserialize, Serialize, PartialEq)]
pub(super) struct ExtensionBlock {
    #[serde(rename = "type", deserialize_with = "extension_kind")]
    kind: String,
    #[serde(flatten)]
    extensions: std::collections::BTreeMap<String, Value>,
}

fn extension_kind<'de, D: serde::Deserializer<'de>>(input: D) -> Result<String, D::Error> {
    let kind = String::deserialize(input)?;
    match kind.as_str() {
        "diff" | "content" => Err(serde::de::Error::custom("invalid ACP tool content")),
        _ => Ok(kind),
    }
}

/// Read plain text only from a block explicitly identified as text.
#[derive(Clone, Deserialize, Serialize, PartialEq, Default)]
pub(super) struct Body {
    #[serde(rename = "type")]
    pub(super) kind: String,
    #[serde(
        default,
        deserialize_with = "present",
        skip_serializing_if = "Option::is_none"
    )]
    pub(super) text: Option<Option<String>>,
    #[serde(flatten)]
    pub(super) extensions: std::collections::BTreeMap<String, Value>,
}

/// Resolve locations attached to a native tool.
#[derive(Clone, Deserialize, Serialize, PartialEq, Default)]
pub(super) struct Location {
    pub(super) path: String,
    #[serde(flatten)]
    pub(super) extensions: std::collections::BTreeMap<String, Value>,
}
