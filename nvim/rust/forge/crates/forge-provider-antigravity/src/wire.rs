//! Antigravity extensions and the subset of native discovery data used by Forge.
use agent_client_protocol::schema::v1::McpServer;
use serde::{Deserialize, Serialize};
use serde_json::Value;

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
    pub(super) name: Option<String>,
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
    pub(super) locations: Value,
    pub(super) content: Value,
    #[serde(rename = "_meta")]
    pub(super) meta: Value,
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
            || !self.locations.is_null()
            || !self.content.is_null()
            || !self.meta.is_null()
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
        for (field, replacement) in [
            (&mut self.raw_input, update.raw_input),
            (&mut self.raw_output, update.raw_output),
            (&mut self.locations, update.locations),
            (&mut self.content, update.content),
            (&mut self.meta, update.meta),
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

/// Read the authority offered by the current permission request.
#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct Permission {
    pub(super) session_id: String,
    pub(super) tool_call: Tool,
    pub(super) options: Vec<PermissionOption>,
}

/// Keep unrecognized option kinds so they still participate in ID uniqueness checks.
#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct PermissionOption {
    pub(super) option_id: String,
    pub(super) kind: String,
}

/// Select applicable events before interpreting the payload at the owning session.
#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct Notification {
    #[serde(default)]
    pub(super) session_id: String,
    #[serde(default)]
    pub(super) update: Value,
}

/// Preserve the name of unknown updates for a diagnostic.
#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct Update<'a> {
    pub(super) session_update: &'a str,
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

/// Inspect the parts of a tool content block used for display and permission checks.
#[derive(Deserialize, Serialize)]
#[serde(tag = "type", rename_all = "snake_case")]
pub(super) enum Block<'a> {
    Diff {
        path: &'a str,
        #[serde(rename = "newText")]
        new_text: Option<&'a str>,
        #[serde(rename = "oldText")]
        old_text: Option<&'a str>,
    },
    Content {
        #[serde(borrow)]
        content: Option<Body<'a>>,
    },
    #[serde(other)]
    Other,
}

/// Read plain text only from a block explicitly identified as text.
#[derive(Deserialize, Serialize)]
pub(super) struct Body<'a> {
    #[serde(rename = "type")]
    pub(super) kind: &'a str,
    pub(super) text: Option<&'a str>,
}

/// Resolve locations attached to a native tool or its arguments.
#[derive(Deserialize, Serialize)]
pub(super) struct Location<'a> {
    pub(super) path: &'a str,
}
