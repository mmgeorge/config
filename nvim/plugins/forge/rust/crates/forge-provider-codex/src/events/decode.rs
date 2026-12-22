use crate::transport::protocol::NativeMessage;
use forge_provider_api::context::ContextUsage;
use forge_provider_api::{ProviderChangeKind, ProviderChangeSet, ProviderFileChange};
use serde::Deserialize;
use serde_json::Value;
use std::{borrow::Cow, path::Path, time::Duration};

type Result<T, E = CodexDecodeError> = std::result::Result<T, E>;

#[derive(Debug, thiserror::Error)]
pub(crate) enum CodexDecodeError {
    #[error(transparent)]
    Json(#[from] serde_json::Error),
    #[error("invalid Codex collaboration item: {0}")]
    CollaborationItem(serde_json::Error),
    #[error("invalid Codex tool status")]
    ToolStatus(#[source] InvalidCodexToolStatus),
    #[error(transparent)]
    Provider(#[from] forge_provider_api::ProviderError),
    #[error(transparent)]
    Delivery(#[from] forge_provider_api::events::EventDeliveryError),
}

#[derive(serde::Deserialize)]
pub(crate) struct DynamicToolCall {
    #[serde(rename = "callId")]
    id: forge_provider_api::control::ToolCallId,
    tool: String,
    arguments: Value,
}

/// Decode the app-server dynamic-tool request into the normalized host call.
pub(crate) fn dynamic_tool_call(call: DynamicToolCall) -> forge_provider_api::control::ToolCall {
    forge_provider_api::control::ToolCall {
        item_id: None,
        id: call.id,
        name: call.tool,
        arguments: call.arguments.into(),
    }
}

/// Native replies share the JSON-RPC envelope but carry callback-specific results.
#[derive(serde::Serialize)]
#[serde(untagged)]
pub(crate) enum CallbackReply {
    Tool {
        #[serde(rename = "contentItems")]
        content_items: [ContentItem; 1],
        success: bool,
    },
    Elicitation {
        action: &'static str,
        content: Option<crate::transport::requests::Empty>,
    },
    Permissions {
        permissions: Value,
        scope: &'static str,
    },
    Approval {
        decision: &'static str,
    },
}

/// Text returned from a dynamic tool.
#[derive(serde::Serialize)]
#[serde(tag = "type", rename = "inputText")]
pub(crate) struct ContentItem {
    text: String,
}

#[derive(serde::Serialize)]
struct CommandArguments<'a> {
    command: Option<&'a NativeCommand<'a>>,
    cwd: Option<&'a str>,
}

/// Encode tool output with the app-server response fields and content discriminator.
pub(crate) fn dynamic_tool_response(text: String, success: bool) -> CallbackReply {
    CallbackReply::Tool {
        content_items: [ContentItem { text }],
        success,
    }
}

#[derive(Debug, thiserror::Error)]
#[error("invalid Codex tool status")]
pub(crate) struct InvalidCodexToolStatus;

/// Classify the native item representation before constructing the canonical typed start.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum NativeToolKind {
    Command,
    FileChange,
    ToolCall,
}

/// Carry normalized native tool observations before resolving retained descriptor fields.
pub(crate) struct CodexToolSnapshot<'native> {
    pub id: String,
    pub kind: NativeToolKind,
    pub descriptor: CodexToolDescriptor<'native>,
    pub output: Option<String>,
    pub status: Option<forge_provider_api::ToolStatus>,
    pub change: ProviderChangeSet,
    pub output_delta: bool,
}

/// Retain native arguments for inspection, borrowing the absent value on updates.
pub(crate) struct CodexToolDescriptor<'native> {
    pub name: &'native str,
    pub title: String,
    pub arguments: Cow<'native, Value>,
    pub arguments_supplied: bool,
}

/// Name the collaboration tool recorded by Codex app-server `collabAgentToolCall` items.
#[derive(Clone, Copy, Debug, Eq, PartialEq, serde::Deserialize)]
#[serde(rename_all = "camelCase")]
pub enum CollabAgentTool {
    /// Create a new child agent; its receiver thread is the spawned child.
    SpawnAgent,
    /// Send additional input to an existing child.
    SendInput,
    /// Resume a previously stopped child.
    ResumeAgent,
    /// Wait for child results without changing child ownership.
    Wait,
    /// Close a child conversation.
    CloseAgent,
    /// Send a message to an existing child.
    SendMessage,
    /// Assign a follow-up task to an existing child.
    FollowupTask,
    /// Interrupt an existing child.
    InterruptAgent,
    /// List known children without changing their state.
    ListAgents,
}

impl CollabAgentTool {
    /// Report whether the tool restarts work in an already-owned child.
    pub fn resumes_child(self) -> bool {
        matches!(self, Self::SendInput | Self::ResumeAgent | Self::FollowupTask)
    }
}

/// Preserve the pinned collaboration tool-call status.
#[derive(Clone, Copy, Debug, Eq, PartialEq, serde::Deserialize)]
#[serde(rename_all = "camelCase")]
enum CollabAgentToolCallStatus {
    /// The tool call has not finished.
    InProgress,
    /// The tool call finished.
    Completed,
    /// The tool call failed.
    Failed,
    /// The tool call was interrupted.
    Interrupted,
}

/// Preserve the pinned last-known child status reported inside `agentsStates`.
#[derive(Clone, Copy, Debug, Eq, PartialEq, serde::Deserialize)]
#[serde(rename_all = "camelCase")]
enum CollabAgentStatus {
    /// The child is initializing.
    PendingInit,
    /// The child is running.
    Running,
    /// The child was interrupted.
    Interrupted,
    /// The child completed normally.
    Completed,
    /// The child ended with an error.
    Errored,
    /// The child was shut down.
    Shutdown,
    /// The child conversation no longer exists.
    NotFound,
}

/// Preserve the pinned kind of a `subAgentActivity` record.
#[derive(Clone, Copy, Debug, Eq, PartialEq, serde::Deserialize)]
#[serde(rename_all = "camelCase")]
enum SubAgentActivityKind {
    /// The child was created.
    Started,
    /// The parent interacted with an existing child without a reported state change.
    Interacted,
    /// The child was interrupted.
    Interrupted,
    /// The child completed.
    Completed,
}

#[derive(serde::Deserialize)]
struct CollabAgentState {
    status: CollabAgentStatus,
}

/// Decode V2 collaboration items without treating tool completion as child collection.
#[derive(serde::Deserialize)]
#[serde(tag = "type", rename_all = "camelCase")]
enum CollaborationItem {
    #[serde(rename_all = "camelCase")]
    CollabAgentToolCall {
        tool: CollabAgentTool,
        status: CollabAgentToolCallStatus,
        sender_thread_id: String,
        receiver_thread_ids: Vec<String>,
        prompt: Option<Observation<String>>,
        #[serde(default)]
        agents_states: std::collections::HashMap<String, CollabAgentState>,
    },
    #[serde(rename_all = "camelCase")]
    SubAgentActivity {
        kind: SubAgentActivityKind,
        agent_thread_id: String,
        agent_path: Option<Observation<String>>,
        model: Option<Observation<String>>,
        reasoning_effort: Option<Observation<String>>,
    },
}

/// Distinguish live child work from an observed child end without an impossible combination.
#[derive(Clone, Debug)]
pub enum NativeAgentStatus {
    /// A V2 message may resume a previous child or just queue input.
    Interacted,
    /// The child still has live work or a resumable wait.
    Active,
    /// The child reported a terminal outcome.
    Finished,
}

impl NativeAgentStatus {
    /// Report whether the child can still receive input or interruption.
    pub fn is_active(&self) -> bool {
        matches!(self, Self::Active)
    }
}

/// Retain native ancestry evidence privately until the adapter normalizes it.
#[derive(Clone, Debug)]
pub struct NativeAgentLifecycle {
    pub effort: Option<String>,
    pub task: Option<String>,
    pub path: Option<String>,
    pub model: Option<String>,
    /// The collaboration tool, absent for `subAgentActivity` records.
    pub tool: Option<CollabAgentTool>,
    pub starts_child: bool,
    pub parent_thread_id: Option<String>,
    pub provider_thread_id: Option<String>,
    pub status: NativeAgentStatus,
}

/// Translate the pinned last-known child status into the normalized lifecycle vocabulary.
fn agent_status(status: CollabAgentStatus) -> NativeAgentStatus {
    match status {
        CollabAgentStatus::PendingInit | CollabAgentStatus::Running => NativeAgentStatus::Active,
        CollabAgentStatus::Interrupted
        | CollabAgentStatus::Completed
        | CollabAgentStatus::Errored
        | CollabAgentStatus::Shutdown
        | CollabAgentStatus::NotFound => NativeAgentStatus::Finished,
    }
}

#[derive(Deserialize)]
struct CollaborationParams {
    #[serde(rename = "threadId")]
    parent: Option<String>,
    item: CollaborationItem,
}

/// Retain the recipient and optional message from a completed interaction.
pub(crate) struct NativeAgentInteraction {
    pub target: String,
    pub label: Option<String>,
    pub detail: Option<String>,
}

/// Decode delivered interactions even when the recipient's lifecycle state is absent.
pub(crate) fn agent_interactions(
    message: &NativeMessage,
    sender: &str,
    params: &NativeAddress<'_>,
) -> Vec<NativeAgentInteraction> {
    if message.method != "item/completed"
        || !matches!(
            params.item.as_ref().and_then(|item| item.kind.text()),
            Some("collabAgentToolCall" | "subAgentActivity")
        )
    {
        return Vec::new();
    }
    let Ok(event) = CollaborationParams::deserialize(&message.params) else {
        return Vec::new();
    };
    match event.item {
        CollaborationItem::SubAgentActivity {
            kind: SubAgentActivityKind::Interacted, agent_thread_id, agent_path, ..
        } => vec![NativeAgentInteraction {
            target: agent_thread_id,
            label: display_observation(agent_path),
            detail: None,
        }],
        CollaborationItem::CollabAgentToolCall {
            tool: CollabAgentTool::SendInput | CollabAgentTool::SendMessage | CollabAgentTool::FollowupTask,
            status: CollabAgentToolCallStatus::Completed,
            sender_thread_id,
            receiver_thread_ids,
            prompt,
            ..
        } if sender_thread_id == sender => {
            let detail = display_observation(prompt);
            receiver_thread_ids.into_iter().map(|target| NativeAgentInteraction {
                target,
                label: None,
                detail: detail.clone(),
            }).collect()
        }
        _ => Vec::new(),
    }
}

fn display_observation(observation: Option<Observation<String>>) -> Option<String> {
    match observation {
        Some(Observation::Known(text)) if !text.trim().is_empty() => Some(text),
        _ => None,
    }
}

/// Only pinned collaboration item variants establish child ownership.
pub(crate) fn agent_lifecycle_list(
    message: &NativeMessage,
    method: &str,
    params: &NativeAddress<'_>,
    warnings: &mut Vec<&'static str>,
) -> Result<Vec<NativeAgentLifecycle>> {
    if !matches!(method, "item/started" | "item/completed")
        || !matches!(
            params.item.as_ref().and_then(|item| item.kind.text()),
            Some("collabAgentToolCall" | "subAgentActivity")
        )
    {
        return Ok(Vec::new());
    }
    let event = CollaborationParams::deserialize(&message.params)
        .map_err(CodexDecodeError::CollaborationItem)?;
    let mut optional = |value: Option<Observation<String>>, diagnostic: &'static str| {
        match value {
            Some(Observation::Known(text)) if !text.trim().is_empty() => Some(text),
            Some(_) => {
                warnings.push(diagnostic);
                None
            }
            None => None,
        }
    };
    match event.item {
        CollaborationItem::SubAgentActivity {
            kind,
            agent_thread_id,
            agent_path,
            model,
            reasoning_effort,
        } => {
            let status = match kind {
                SubAgentActivityKind::Started => NativeAgentStatus::Active,
                SubAgentActivityKind::Interacted => NativeAgentStatus::Interacted,
                SubAgentActivityKind::Interrupted | SubAgentActivityKind::Completed => {
                    NativeAgentStatus::Finished
                }
            };
            Ok(vec![NativeAgentLifecycle {
                effort: optional(reasoning_effort, "Codex child reasoning effort is invalid. Omitted the effort."),
                path: optional(agent_path, "Codex child display path is invalid. Omitted the path."),
                model: optional(model, "Codex child model is invalid. Omitted the model."),
                task: None,
                tool: None,
                starts_child: kind == SubAgentActivityKind::Started,
                parent_thread_id: event.parent.filter(|id| !id.is_empty()),
                provider_thread_id: Some(agent_thread_id),
                status,
            }])
        }
        CollaborationItem::CollabAgentToolCall {
            tool,
            status,
            sender_thread_id,
            receiver_thread_ids,
            prompt,
            agents_states,
        } => {
            let prompt = optional(prompt, "Codex delegation prompt is invalid. Omitted the task description.");
            let spawn = tool == CollabAgentTool::SpawnAgent;
            let mut lifecycle_list = Vec::new();
            for receiver_thread_id in receiver_thread_ids {
                let status = match agents_states.get(&receiver_thread_id) {
                    Some(state) => agent_status(state.status),
                    None if spawn => NativeAgentStatus::Active,
                    None if tool == CollabAgentTool::CloseAgent
                        && method == "item/completed"
                        && status == CollabAgentToolCallStatus::Completed =>
                    {
                        NativeAgentStatus::Finished
                    }
                    None => continue,
                };
                lifecycle_list.push(NativeAgentLifecycle {
                    effort: None,
                    path: None,
                    model: None,
                    task: prompt.clone(),
                    tool: Some(tool),
                    starts_child: spawn,
                    parent_thread_id: Some(sender_thread_id.clone()),
                    provider_thread_id: Some(receiver_thread_id),
                    status,
                });
            }
            if lifecycle_list.is_empty() && spawn {
                lifecycle_list.push(NativeAgentLifecycle {
                    effort: None,
                    path: None,
                    model: None,
                    task: prompt,
                    tool: Some(tool),
                    starts_child: true,
                    parent_thread_id: Some(sender_thread_id),
                    provider_thread_id: None,
                    status: NativeAgentStatus::Active,
                });
            }
            Ok(lifecycle_list)
        }
    }
}

/// Ignore unsupported optional fields without dropping the native event that contains them.
#[derive(Deserialize)]
#[serde(untagged)]
pub(crate) enum Observation<T> {
    Known(T),
    Other(serde::de::IgnoredAny),
}

impl<T> Observation<T> {
    pub(crate) fn value(&self) -> Option<&T> {
        match self {
            Self::Known(value) => Some(value),
            Self::Other(_) => None,
        }
    }
    pub(crate) fn known(self) -> Option<T> {
        match self {
            Self::Known(value) => Some(value),
            Self::Other(_) => None,
        }
    }
}

/// Preserve absent, null and malformed identities separately for callback validation.
#[derive(Deserialize, Default, Clone, Copy)]
#[serde(untagged)]
pub(crate) enum NativeField<'a> {
    #[default]
    #[serde(skip)]
    Absent,
    Null,
    Text(&'a str),
    Invalid(serde::de::IgnoredAny),
}

impl<'a> NativeField<'a> {
    pub(crate) fn text(self) -> Option<&'a str> {
        match self {
            Self::Text(text) => Some(text),
            _ => None,
        }
    }

    pub(crate) fn or(self, other: Self) -> Self {
        if matches!(self, Self::Absent) {
            other
        } else {
            self
        }
    }
}

#[derive(Deserialize, Default)]
#[serde(default)]
pub(crate) struct NativeTurn<'a> {
    #[serde(borrow)]
    pub id: NativeField<'a>,
    #[serde(rename = "threadId")]
    pub thread: NativeField<'a>,
    pub thread_id: NativeField<'a>,
    pub model: NativeField<'a>,
    pub status: NativeField<'a>,
    pub error: Option<Observation<crate::events::retry::Failure<'a>>>,
}

#[derive(Deserialize, Default)]
#[serde(default)]
pub(crate) struct NativeAddress<'a> {
    #[serde(borrow, rename = "threadId")]
    pub thread: NativeField<'a>,
    pub thread_id: NativeField<'a>,
    #[serde(rename = "turnId")]
    pub turn: NativeField<'a>,
    pub turn_id: NativeField<'a>,
    #[serde(rename = "turn")]
    pub nested: Option<NativeTurn<'a>>,
    #[serde(rename = "thread")]
    pub owner: Option<NativeIdentity<'a>>,
    pub item: Option<NativeItemData<'a>>,
    #[serde(rename = "itemId")]
    pub item_key: NativeField<'a>,
    pub item_id: NativeField<'a>,
    #[serde(rename = "processId")]
    pub process: NativeField<'a>,
    pub process_id: NativeField<'a>,
    pub model: NativeField<'a>,
    pub delta: NativeField<'a>,
    pub phase: NativeField<'a>,
    pub stdin: NativeField<'a>,
    #[serde(rename = "summaryIndex")]
    pub summary_index: Option<Observation<u64>>,
    #[serde(rename = "contentIndex")]
    pub content_index: Option<Observation<u64>>,
}

#[derive(Deserialize, Default)]
#[serde(default)]
pub(crate) struct NativeIdentity<'a> {
    #[serde(borrow)]
    pub id: NativeField<'a>,
}

#[derive(Deserialize, Default)]
#[serde(default, rename_all = "camelCase")]
pub(crate) struct NativeItemData<'a> {
    #[serde(borrow)]
    pub id: NativeField<'a>,
    #[serde(rename = "type")]
    pub kind: NativeField<'a>,
    pub client_id: NativeField<'a>,
    #[serde(rename = "call_id")]
    pub call_id: NativeField<'a>,
    pub output: NativeField<'a>,
    pub text: NativeField<'a>,
    pub phase: NativeField<'a>,
    pub source: NativeField<'a>,
    pub process_id: NativeField<'a>,
}

pub(crate) fn first_identity<'a>(
    fields: impl IntoIterator<Item = NativeField<'a>>,
) -> Option<String> {
    fields
        .into_iter()
        .filter_map(NativeField::text)
        .find(|id| !id.is_empty())
        .map(str::to_owned)
}

impl<'a> NativeAddress<'a> {
    pub(crate) fn primary_thread(&self) -> Option<String> {
        first_identity([self.thread, self.thread_id])
    }

    pub(crate) fn item_identity(&self) -> Option<String> {
        first_identity([
            self.item_key,
            self.item_id,
            self.item.as_ref().map(|item| item.id).unwrap_or_default(),
        ])
    }
}

impl<'a> NativeAddress<'a> {
    pub(crate) fn turn_fields(&self) -> [NativeField<'a>; 3] {
        [
            self.turn,
            self.turn_id,
            self.nested.as_ref().map(|turn| turn.id).unwrap_or_default(),
        ]
    }

    pub(crate) fn thread_fields(&self) -> [NativeField<'a>; 4] {
        [
            self.thread,
            self.thread_id,
            self.nested
                .as_ref()
                .map(|turn| turn.thread)
                .unwrap_or_default(),
            self.nested
                .as_ref()
                .map(|turn| turn.thread_id)
                .unwrap_or_default(),
        ]
    }
}

/// Tokens Codex reserves inside each model context window for its own instructions and tools.
const CODEX_RESERVED_CONTEXT_TOKENS: u64 = 12_000;

#[derive(Deserialize, Default)]
#[serde(rename_all = "camelCase")]
pub(crate) struct NativeUsageReport {
    #[serde(alias = "token_usage")]
    token_usage: Option<TokenReport>,
    update: Option<ContextReport>,
    used: Option<u64>,
    size: Option<u64>,
}

#[derive(Deserialize)]
struct ContextReport {
    used: Option<u64>,
    size: Option<u64>,
}

#[derive(Deserialize)]
struct TokenReport {
    #[serde(rename = "modelContextWindow", alias = "model_context_window")]
    window: Option<u64>,
    last: Option<NativeCounts>,
    total: Option<NativeCounts>,
}

#[derive(Deserialize, Default)]
#[serde(rename_all = "camelCase")]
struct NativeCounts {
    #[serde(alias = "input_tokens")]
    input_tokens: Option<u64>,
    #[serde(alias = "cached_input_tokens")]
    cached_input_tokens: Option<u64>,
    #[serde(alias = "reasoning_output_tokens")]
    reasoning_output_tokens: Option<u64>,
    #[serde(alias = "output_tokens")]
    output_tokens: Option<u64>,
    #[serde(alias = "total_tokens")]
    total_tokens: Option<u64>,
}

impl NativeCounts {
    fn usage(&self) -> forge_provider_api::usage::TokenUsage {
        forge_provider_api::usage::TokenUsage {
            input: self.input_tokens,
            cached_input: self.cached_input_tokens,
            reasoning: self.reasoning_output_tokens,
            output: self.output_tokens,
        }
    }
}

pub(crate) fn context_usage(params: &NativeUsageReport) -> Option<ContextUsage> {
    if let Some(report) = &params.token_usage {
        let last = report.last.as_ref()?;
        let used = last.total_tokens?;
        let usage =
            ContextUsage::with_reserved(used, report.window?, CODEX_RESERVED_CONTEXT_TOKENS)?;
        // After compacting, Codex reports the new history estimate without a request.
        let estimated = used > 0 && last.input_tokens == Some(0) && last.output_tokens == Some(0);
        return Some(if estimated { usage.estimate() } else { usage });
    }
    match &params.update {
        Some(update) => ContextUsage::reported(update.used?, update.size?),
        None => ContextUsage::reported(params.used?, params.size?),
    }
}

/// Represent a native expenditure observation separately from context correction.
pub(crate) enum NativeUsageObservation {
    Expenditure {
        report_key: String,
        usage: forge_provider_api::usage::TokenUsage,
        cumulative: forge_provider_api::usage::TokenUsage,
        cumulative_total: Option<u64>,
    },
    ContextAdjustment,
}

/// Parse native token counts without turning context corrections into expenditure.
pub(crate) fn usage_update(params: &NativeUsageReport) -> Option<NativeUsageObservation> {
    let token_usage = params.token_usage.as_ref()?;
    let usage = token_usage.last.as_ref()?.usage();
    if usage.input.is_none() && usage.output.is_none() {
        return None;
    }
    let total = token_usage.total.as_ref()?;
    let cumulative = total.usage();
    let cumulative_total = total.total_tokens;
    let id = serde_json::to_string(&(cumulative_total, &cumulative)).ok()?;
    if usage.input == Some(0)
        && usage.output == Some(0)
        && cumulative_total.is_some_and(|total| total > 0)
    {
        return Some(NativeUsageObservation::ContextAdjustment);
    }
    Some(NativeUsageObservation::Expenditure {
        report_key: id,
        usage,
        cumulative,
        cumulative_total,
    })
}

#[derive(Deserialize, serde::Serialize)]
#[serde(untagged)]
enum NativeCommand<'a> {
    Text(&'a str),
    Arguments(Vec<String>),
}

#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct ToolFields<'a> {
    #[serde(borrow, rename = "type")]
    kind: NativeField<'a>,
    id: NativeField<'a>,
    item_id: NativeField<'a>,
    #[serde(rename = "item_id")]
    alternate_item_id: NativeField<'a>,
    tool_call_id: NativeField<'a>,
    #[serde(rename = "tool_call_id")]
    alternate_tool_call_id: NativeField<'a>,
    call_id: NativeField<'a>,
    tool: NativeField<'a>,
    name: NativeField<'a>,
    tool_name: NativeField<'a>,
    #[serde(rename = "tool_name")]
    alternate_tool_name: NativeField<'a>,
    server: NativeField<'a>,
    namespace: NativeField<'a>,
    status: NativeField<'a>,
    aggregated_output: NativeField<'a>,
    #[serde(rename = "aggregated_output")]
    alternate_output: NativeField<'a>,
    output: NativeField<'a>,
    delta: NativeField<'a>,
    message: NativeField<'a>,
    cwd: NativeField<'a>,
    title: NativeField<'a>,
    update: Option<Box<ToolFields<'a>>>,
    item: Option<Box<ToolFields<'a>>>,
    #[serde(deserialize_with = "supplied")]
    arguments: Option<Value>,
    #[serde(deserialize_with = "supplied")]
    command: Option<Observation<NativeCommand<'a>>>,
    #[serde(deserialize_with = "supplied")]
    changes: Option<Observation<Vec<Observation<NativeChange<'a>>>>>,
    #[serde(rename = "change_list", deserialize_with = "supplied")]
    alternate_changes: Option<Observation<Vec<Observation<NativeChange<'a>>>>>,
    #[serde(borrow)]
    content_items: Option<Observation<Vec<DisplayText<'a>>>>,
    #[serde(borrow)]
    content: Option<DisplayText<'a>>,
    success: Option<Observation<bool>>,
    error: Option<Observation<McpFailure>>,
    result: Option<Observation<McpResult<'a>>>,
}

/// Distinguish an explicit null from omission when merging updates with retained descriptors.
fn supplied<'de, D: serde::Deserializer<'de>, T: Deserialize<'de>>(
    input: D,
) -> Result<Option<T>, D::Error> {
    T::deserialize(input).map(Some)
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct ToolIdentity<'a> {
    #[serde(borrow)]
    id: NativeField<'a>,
    #[serde(rename = "type")]
    kind: NativeField<'a>,
    update: Option<Box<ToolIdentity<'a>>>,
    item: Option<Box<ToolIdentity<'a>>>,
}

/// Preserve a new built-in tool's whole item for inspection when its schema is unknown.
#[derive(Deserialize)]
#[serde(untagged)]
enum UnrecognizedTool {
    Update { update: ToolPayload },
    Direct(ToolPayload),
}

#[derive(Deserialize)]
#[serde(untagged)]
enum ToolPayload {
    Wrapped { item: Value },
    Direct(Value),
}

fn unrecognized_item(message: &NativeMessage) -> Option<Value> {
    let payload = match UnrecognizedTool::deserialize(&message.params).ok()? {
        UnrecognizedTool::Update { update } | UnrecognizedTool::Direct(update) => update,
    };
    Some(match payload {
        ToolPayload::Wrapped { item } | ToolPayload::Direct(item) => item,
    })
}

pub(crate) fn is_tool_lifecycle_event(method_lower: &str, message: &NativeMessage) -> bool {
    if matches!(
        method_lower,
        "item/commandexecution/requestapproval"
            | "item/filechange/requestapproval"
            | "item/permissions/requestapproval"
    ) {
        return false;
    }
    let params = ToolIdentity::deserialize(&message.params).unwrap_or_default();
    let envelope = params.update.as_deref().unwrap_or(&params);
    let item = envelope.item.as_deref().unwrap_or(envelope);
    let item_type = item.kind.text().unwrap_or_default();
    match item_type.to_ascii_lowercase().as_str() {
        "usermessage"
        | "agentmessage"
        | "reasoning"
        | "plan"
        | "contextcompaction"
        | "enteredreviewmode"
        | "exitedreviewmode"
        | "collabagenttoolcall"
        | "subagentactivity"
        | "error" => false,
        "commandexecution" | "command_execution" | "filechange" | "file_change"
        | "dynamictoolcall" | "mcptoolcall" => true,
        _ if !item_type.is_empty() && matches!(method_lower, "item/started" | "item/completed") => {
            item.id.text().is_some_and(|id| !id.is_empty())
        }
        _ => {
            method_lower.starts_with("item/")
                && (method_lower.contains("tool")
                    || method_lower.contains("commandexecution")
                    || method_lower.contains("filechange"))
        }
    }
}

/// Decode one native item update, borrowing stable identity and text from the notification.
pub(crate) fn normalize_tool_activity<'native>(
    method: &str,
    message: &'native NativeMessage,
    workspace: &str,
) -> Result<Option<CodexToolSnapshot<'native>>> {
    let mut params = ToolFields::deserialize(&message.params)?;
    let mut outer = params.update.take().map(|update| *update).unwrap_or(params);
    let mut item = outer.item.take();
    let arguments = item.as_deref_mut().unwrap_or(&mut outer).arguments.take();
    let fields = item.as_deref().unwrap_or(&outer);
    let Some(id) = first_identity([
        fields.id,
        outer.item_id,
        outer.alternate_item_id,
        outer.tool_call_id,
        outer.alternate_tool_call_id,
        outer.call_id,
    ]) else {
        return Ok(None);
    };
    let item_type = fields.kind.text().unwrap_or_default().to_ascii_lowercase();
    let method_lower = method.to_ascii_lowercase();
    let kind = if item_type.contains("commandexecution")
        || item_type.contains("command_execution")
        || method_lower.contains("commandexecution")
    {
        NativeToolKind::Command
    } else if item_type.contains("filechange")
        || item_type.contains("file_change")
        || method_lower.contains("filechange")
    {
        NativeToolKind::FileChange
    } else {
        NativeToolKind::ToolCall
    };
    let generic_item = kind == NativeToolKind::ToolCall
        && !item_type.is_empty()
        && !matches!(item_type.as_str(), "mcptoolcall" | "dynamictoolcall");
    let generic = generic_item.then(|| unrecognized_item(message)).flatten();
    let command = fields
        .command
        .as_ref()
        .or(outer.command.as_ref())
        .and_then(Observation::value);
    let title = callable_tool_title(fields, arguments.as_ref())
        .or_else(|| {
            generic
                .as_ref()
                .and_then(|item| BuiltinTool::deserialize(item).ok())
                .and_then(builtin_tool_title)
        })
        .or_else(|| command.and_then(tool_title))
        .or_else(|| {
            [
                fields.title,
                outer.title,
                fields.tool,
                outer.tool,
                fields.name,
                outer.name,
            ]
            .into_iter()
            .filter_map(NativeField::text)
            .find_map(compact_tool_title)
        })
        .or_else(|| {
            generic.as_ref().and_then(|item| {
                forge_provider_runtime::tool_display::call_title(fields.kind.text()?, item)
            })
        })
        .unwrap_or_else(|| match kind {
            NativeToolKind::Command => "command".into(),
            NativeToolKind::FileChange => "file changes".into(),
            NativeToolKind::ToolCall if generic_item => fields
                .kind
                .text()
                .and_then(compact_tool_title)
                .unwrap_or_else(|| "tool".into()),
            NativeToolKind::ToolCall => "tool".into(),
        });
    let output = if let Some(item) = generic.as_ref() {
        method_lower
            .ends_with("/completed")
            .then(|| serde_json::to_string_pretty(item).ok())
            .flatten()
            .map(strip_ansi_escapes::strip_str)
    } else {
        mcp_tool_output(fields)
            .or_else(|| {
                fields
                    .content_items
                    .as_ref()
                    .and_then(Observation::value)
                    .map(|contents| {
                        contents
                            .iter()
                            .filter_map(|item| item.display)
                            .map(strip_ansi_escapes::strip_str)
                            .collect::<Vec<_>>()
                            .join("\n")
                    })
                    .filter(|text| !text.is_empty())
            })
            .or_else(|| {
                [
                    fields.aggregated_output,
                    fields.alternate_output,
                    fields.output,
                    outer.output,
                    outer.delta,
                    outer.message,
                ]
                    .into_iter()
                    .find_map(NativeField::text)
                    .map(strip_ansi_escapes::strip_str)
                    .or_else(|| {
                        outer
                            .content
                            .as_ref()
                            .and_then(|item| item.display)
                            .map(strip_ansi_escapes::strip_str)
                    })
            })
    };
    let status = fields
        .success
        .as_ref()
        .and_then(Observation::value)
        .copied()
        .map(|success| if success { "completed" } else { "failed" }.to_owned())
        .or_else(|| {
            fields
                .status
                .or(outer.status)
                .text()
                .map(str::to_owned)
                .or_else(|| {
                    method_lower
                        .ends_with("/started")
                        .then(|| "inProgress".to_owned())
                })
                .or_else(|| {
                    method_lower
                        .eq("item/mcptoolcall/progress")
                        .then(|| "inProgress".to_owned())
                })
        });
    let status = match status.as_deref().map(parse_tool_status) {
        Some(Ok(status)) => Some(status),
        None | Some(Err(_)) if method_lower.ends_with("/completed") => {
            Some(forge_provider_api::ToolStatus::Unknown)
        }
        None => None,
        Some(Err(error)) => return Err(CodexDecodeError::ToolStatus(error)),
    };
    let arguments_supplied = arguments.is_some()
        || outer.arguments.is_some()
        || fields.command.is_some()
        || outer.command.is_some()
        || !matches!(fields.cwd.or(outer.cwd), NativeField::Absent);
    let changes = fields
        .changes
        .as_ref()
        .or(fields.alternate_changes.as_ref())
        .or(outer.changes.as_ref())
        .or(outer.alternate_changes.as_ref())
        .and_then(Observation::value);
    Ok(Some(CodexToolSnapshot {
        descriptor: CodexToolDescriptor {
            name: fields
                .tool
                .or(fields.name)
                .or(fields.tool_name)
                .or(fields.alternate_tool_name)
                .or(fields.kind)
                .text()
                .unwrap_or("tool"),
            title,
            arguments: if let Some(arguments) = arguments {
                Cow::Owned(arguments)
            } else if kind == NativeToolKind::Command {
                Cow::Owned(
                    serde_json::to_value(CommandArguments {
                        command,
                        cwd: fields.cwd.or(outer.cwd).text(),
                    })
                    .expect("native command fields contain only JSON values"),
                )
            } else {
                Cow::Borrowed(&Value::Null)
            },
            arguments_supplied,
        },
        id,
        kind,
        output,
        status,
        change: normalize_file_change_set(
            changes
                .into_iter()
                .flatten()
                .filter_map(Observation::value)
                .copied(),
            workspace,
        ),
        output_delta: method_lower.ends_with("/outputdelta")
            || method_lower.ends_with("/output_delta"),
    }))
}

/// Decode native Codex lifecycle spellings before exposing the canonical host status.
fn parse_tool_status(
    status: &str,
) -> Result<forge_provider_api::ToolStatus, InvalidCodexToolStatus> {
    use forge_provider_api::ToolStatus;
    match status.to_ascii_lowercase().as_str() {
        "pending" | "running" | "inprogress" | "in_progress" => Ok(ToolStatus::Running),
        "completed" | "complete" | "success" | "succeeded" => Ok(ToolStatus::Succeeded),
        "failed" | "error" => Ok(ToolStatus::Failed),
        "denied" | "declined" | "rejected" => Ok(ToolStatus::Denied),
        "cancelled" | "canceled" => Ok(ToolStatus::Cancelled),
        "interrupted" => Ok(ToolStatus::Interrupted),
        _ => Err(InvalidCodexToolStatus),
    }
}

#[derive(Deserialize, Clone, Copy)]
struct NativeChange<'a> {
    #[serde(alias = "filePath", alias = "file_path")]
    path: &'a str,
    #[serde(alias = "operation", borrow)]
    kind: Option<ChangeOperation<'a>>,
    #[serde(alias = "patch")]
    diff: Option<&'a str>,
    #[serde(alias = "movePath")]
    move_path: Option<&'a str>,
}

#[derive(Deserialize, Clone, Copy)]
#[serde(untagged)]
enum ChangeOperation<'a> {
    Name(&'a str),
    Tagged { r#type: &'a str },
    Unknown(serde::de::IgnoredAny),
}

fn normalize_file_change_set<'a>(
    changes: impl Iterator<Item = NativeChange<'a>>,
    workspace: &str,
) -> ProviderChangeSet {
    let file: Vec<_> = changes
        .map(|change| {
            let path = change.path;
            let path = provider_change_path(path, workspace);
            let operation = match change.kind {
                Some(ChangeOperation::Name(name) | ChangeOperation::Tagged { r#type: name }) => {
                    name
                }
                Some(ChangeOperation::Unknown(_)) | None => "update",
            };
            let kind = match operation.to_ascii_lowercase().as_str() {
                "add" | "create" | "created" => ProviderChangeKind::Add,
                "delete" | "deleted" | "remove" => ProviderChangeKind::Delete,
                "move" | "rename" => ProviderChangeKind::Move,
                _ => ProviderChangeKind::Update,
            };
            let source = change.diff.unwrap_or_default();
            let (diff, reported_move) = split_move_report(kind, source);
            let move_path = change
                .move_path
                .or(reported_move)
                .map(|path| provider_change_path(path, workspace));
            let kind = if move_path.is_some() {
                ProviderChangeKind::Move
            } else {
                kind
            };
            // Codex can leave a single line ending in place of a pure move's empty patch.
            let diff = match (kind, diff) {
                (ProviderChangeKind::Move, "\n" | "\r\n") => "",
                _ => diff,
            };
            ProviderFileChange {
                path,
                move_path,
                kind,
                diff: diff.to_owned(),
            }
        })
        .collect();
    ProviderChangeSet::from(file)
}

/// Separate a trailing move annotation from complete patch content.
fn split_move_report(kind: ProviderChangeKind, diff: &str) -> (&str, Option<&str>) {
    if matches!(kind, ProviderChangeKind::Add | ProviderChangeKind::Delete) {
        return (diff, None);
    }
    let Some((patch, destination)) = diff.rsplit_once("\nMoved to: ") else {
        return (diff, None);
    };
    let destination = destination.trim_end_matches(['\r', '\n']);
    if destination.is_empty() || destination.contains(['\r', '\n']) {
        return (diff, None);
    }
    (patch, Some(destination))
}

fn provider_change_path(path: &str, workspace: &str) -> String {
    if workspace.is_empty() {
        return path.to_owned();
    }
    let path = path.replace('\\', "/");
    let workspace = workspace.replace('\\', "/");
    Path::new(&path)
        .strip_prefix(Path::new(&workspace))
        .unwrap_or_else(|_| Path::new(&path))
        .to_string_lossy()
        .into_owned()
}

fn tool_title(value: &NativeCommand<'_>) -> Option<String> {
    match value {
        NativeCommand::Text(title) => compact_tool_title(title),
        NativeCommand::Arguments(arguments) => {
            // An argv launcher passes its script as one argument, so no outer shell can append
            // commands; the same launcher test as permission analysis decides what to hide.
            if let Some((marker, interpreter)) =
                forge_shell::command::shell_script_argument(arguments)
            {
                let display =
                    forge_shell::command::display_command(&arguments[marker + 1], interpreter);
                return compact_tool_title(&display.source);
            }
            compact_tool_title(&arguments.join(" "))
        }
    }
}

fn callable_tool_title(item: &ToolFields<'_>, arguments: Option<&Value>) -> Option<String> {
    let item_type = item.kind.text().unwrap_or_default();
    if !item_type.is_empty()
        && !item_type.eq_ignore_ascii_case("mcpToolCall")
        && !item_type.eq_ignore_ascii_case("dynamicToolCall")
    {
        return None;
    }
    let tool = item.tool.text()?;
    let namespace = item.server.or(item.namespace).text();
    let title = namespace
        .filter(|namespace| !namespace.is_empty())
        .map_or_else(
            || tool.to_owned(),
            |namespace| format!("{namespace}.{tool}"),
        );
    let empty = Value::Object(Default::default());
    forge_provider_runtime::tool_display::call_title(&title, arguments.unwrap_or(&empty))
}

#[derive(Deserialize)]
struct BuiltinTool<'a> {
    #[serde(rename = "type")]
    kind: &'a str,
    query: Option<&'a str>,
    #[serde(rename = "durationMs")]
    duration_ms: Option<u64>,
    #[serde(borrow)]
    action: Option<WebAction<'a>>,
}

#[derive(Deserialize)]
struct WebAction<'a> {
    #[serde(rename = "type")]
    kind: &'a str,
    url: Option<&'a str>,
    query: Option<&'a str>,
    pattern: Option<&'a str>,
    #[serde(borrow)]
    queries: Option<Vec<NativeField<'a>>>,
}

fn builtin_tool_title(item: BuiltinTool<'_>) -> Option<String> {
    match item.kind {
        "webSearch" => web_tool_title(item),
        "sleep" => Some(format!(
            "Wait · {}s",
            Duration::from_millis(item.duration_ms?).as_secs_f64()
        )),
        _ => None,
    }
}

fn web_tool_title(item: BuiltinTool<'_>) -> Option<String> {
    let Some(action) = item.action else {
        return Some(
            item.query
                .filter(|query| !query.trim().is_empty())
                .and_then(|query| compact_tool_title(&format!("Web Search · {query}")))
                .unwrap_or_else(|| "Web Search".into()),
        );
    };
    let url = action.url.filter(|url| !url.trim().is_empty()).map(|url| {
        url.strip_prefix("https://")
            .or_else(|| url.strip_prefix("http://"))
            .unwrap_or(url)
    });
    match action.kind {
        "search" => {
            let mut queries: Vec<&str> = action
                .queries
                .into_iter()
                .flatten()
                .filter_map(NativeField::text)
                .filter(|query| !query.trim().is_empty())
                .collect();
            if queries.is_empty() {
                queries.extend(
                    action
                        .query
                        .or(item.query)
                        .filter(|query| !query.trim().is_empty()),
                );
            }
            let first = queries.first()?;
            let remaining = queries.len() - 1;
            let suffix = if remaining == 0 {
                String::new()
            } else {
                format!(
                    " · +{remaining} {}",
                    if remaining == 1 { "query" } else { "queries" }
                )
            };
            compact_tool_title(&format!("Web Search · {first}{suffix}"))
        }
        "openPage" => {
            let url = url.or_else(|| {
                item.query.filter(|url| !url.trim().is_empty()).map(|url| {
                    url.strip_prefix("https://")
                        .or_else(|| url.strip_prefix("http://"))
                        .unwrap_or(url)
                })
            })?;
            compact_tool_title(&format!("Open web · {url}"))
        }
        "findInPage" => {
            let pattern = action.pattern?;
            if pattern.trim().is_empty() {
                return None;
            }
            let pattern = serde_json::to_string(pattern).ok()?;
            let suffix = url.map_or(String::new(), |url| format!(" · {url}"));
            compact_tool_title(&format!("Find in page · {pattern}{suffix}"))
        }
        _ => None,
    }
}

#[derive(Deserialize, Default)]
struct McpResult<'a> {
    #[serde(borrow)]
    content: Option<Observation<Vec<McpContent<'a>>>>,
    #[serde(default, rename = "structuredContent", deserialize_with = "supplied")]
    structured_content: Option<Value>,
}

#[derive(Deserialize)]
struct McpFailure {
    message: Option<serde::de::IgnoredAny>,
}

#[derive(Deserialize)]
struct McpContent<'a> {
    text: Option<&'a str>,
}

fn mcp_tool_output(fields: &ToolFields<'_>) -> Option<String> {
    if !fields.kind.text()?.eq_ignore_ascii_case("mcpToolCall") {
        return None;
    }
    if fields
        .error
        .as_ref()
        .and_then(Observation::value)
        .is_some_and(|error| error.message.is_some())
    {
        return Some("The MCP tool call failed.".into());
    }
    let response = fields.result.as_ref()?.value()?;
    let text_list = response
        .content
        .as_ref()
        .and_then(Observation::value)
        .into_iter()
        .flatten()
        .filter_map(|part| part.text)
        .map(format_mcp_text)
        .collect::<Vec<_>>();
    if !text_list.is_empty() {
        return Some(text_list.join("\n"));
    }
    response
        .structured_content
        .as_ref()
        .and_then(|content| serde_json::to_string_pretty(content).ok())
}

fn format_mcp_text(text: &str) -> String {
    let text = strip_ansi_escapes::strip_str(text);
    serde_json::from_str::<Value>(&text)
        .and_then(|mut value| {
            value.sort_all_objects();
            serde_json::to_string_pretty(&value)
        })
        .unwrap_or(text)
}

fn compact_tool_title(title: &str) -> Option<String> {
    let compact = title.split_whitespace().collect::<Vec<_>>().join(" ");
    (!compact.is_empty()).then_some(compact)
}

/// Reduce an open native content tree to the fields its parent can use for display.
/// An explicit field outranks an earlier extension, even when that extension contains text.
#[derive(Default)]
struct DisplayText<'a> {
    literal: Option<&'a str>,
    text: Option<&'a str>,
    content_text: Option<&'a str>,
    message: Option<&'a str>,
    display: Option<&'a str>,
}

impl<'de: 'a, 'a> Deserialize<'de> for DisplayText<'a> {
    fn deserialize<D: serde::Deserializer<'de>>(input: D) -> Result<Self, D::Error> {
        input.deserialize_any(DisplayVisitor)
    }
}

struct DisplayVisitor;

impl<'de> serde::de::Visitor<'de> for DisplayVisitor {
    type Value = DisplayText<'de>;

    fn expecting(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str("a native tool content item")
    }

    fn visit_borrowed_str<E>(self, text: &'de str) -> Result<Self::Value, E> {
        Ok(DisplayText {
            literal: Some(text),
            ..Default::default()
        })
    }

    fn visit_map<M: serde::de::MapAccess<'de>>(self, mut map: M) -> Result<Self::Value, M::Error> {
        let mut fields = DisplayText::default();
        let mut delta = None;
        let mut update = None;
        let mut item = None;
        let mut error = None;
        while let Some((key, child)) = map.next_entry::<&'de str, DisplayText<'de>>()? {
            match key {
                "delta" => delta = child.literal,
                "text" => fields.text = child.literal,
                "content" => fields.content_text = child.text,
                "update" => update = child.content_text,
                "item" => item = child.content_text,
                "message" => fields.message = child.literal,
                "msg" => error = child.message,
                _ => {}
            }
            fields.display = fields.display.or(child.display);
        }
        fields.display = delta
            .or(fields.text)
            .or(fields.content_text)
            .or(update)
            .or(item)
            .or(error)
            .or(fields.display);
        Ok(fields)
    }

    fn visit_seq<S: serde::de::SeqAccess<'de>>(
        self,
        mut sequence: S,
    ) -> Result<Self::Value, S::Error> {
        let mut fields = DisplayText::default();
        while let Some(child) = sequence.next_element::<DisplayText<'de>>()? {
            fields.display = fields.display.or(child.display);
        }
        Ok(fields)
    }

    fn visit_unit<E>(self) -> Result<Self::Value, E> {
        Ok(DisplayText::default())
    }

    fn visit_bool<E>(self, _: bool) -> Result<Self::Value, E> {
        Ok(DisplayText::default())
    }

    fn visit_i64<E>(self, _: i64) -> Result<Self::Value, E> {
        Ok(DisplayText::default())
    }

    fn visit_u64<E>(self, _: u64) -> Result<Self::Value, E> {
        Ok(DisplayText::default())
    }

    fn visit_f64<E>(self, _: f64) -> Result<Self::Value, E> {
        Ok(DisplayText::default())
    }
}

#[cfg(test)]
mod tests {
    use super::{NativeCounts, NativeUsageReport, TokenReport};

    /// Codex reports its post-compaction estimate with no request behind it.
    #[test]
    fn post_compaction_estimate_is_marked_estimated() {
        let report = |input_tokens, output_tokens, total_tokens| NativeUsageReport {
            token_usage: Some(TokenReport {
                last: Some(NativeCounts {
                    input_tokens: Some(input_tokens),
                    output_tokens: Some(output_tokens),
                    total_tokens: Some(total_tokens),
                    ..NativeCounts::default()
                }),
                window: Some(475_000),
                total: None,
            }),
            ..NativeUsageReport::default()
        };
        let estimate = super::context_usage(&report(0, 0, 45_307)).unwrap();
        assert!(estimate.estimated);
        assert_eq!(estimate.used, 45_307);
        let measured = super::context_usage(&report(34_009, 172, 34_181)).unwrap();
        assert!(!measured.estimated);
    }
}
