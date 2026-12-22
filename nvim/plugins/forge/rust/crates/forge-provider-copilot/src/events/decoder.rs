use forge_provider_runtime::error::LockUnpoisoned;
use std::collections::{HashMap, HashSet};
use std::sync::Arc;

use crate::transport::wire::{Identity, Row, Text, ToolEvent, ToolRequest, Usage, fields};
use copilot_sdk::SessionEvent;
use serde::Deserialize;
use sha2::{Digest, Sha256};
use std::hash::{Hash, Hasher};

use forge_provider_api::progress::TurnProgress;
use forge_provider_api::identity::{IdentityError, ModelCallId, UsageReportId};
use forge_provider_api::model::ModelId;
use forge_provider_api::turn::TurnOutcome;
use forge_provider_api::{
    AdapterActivity, AdapterActivityWriter, AgentMessageRole, AgentMessageStart,
    InspectableArguments, InvocationScope, ItemCompletion, ItemEvent, ItemId, ItemStart,
    MessageClassification, MessageCompletion, MessageItemEvent, MessageOutcome, ProviderError,
    ProviderFailureKind, ReasoningKind, ReasoningStart, SanitizedMessage, TextUpdate, ThreadEvent,
    ToolCompletion, ToolDescriptor, ToolDiagnostic, ToolInputUpdate, ToolItemEvent, ToolOutcome,
    TurnAddress, TurnMetadataEvent,
};

use crate::events::message_state::{CopilotMessageStore, CopilotPhase, CopilotPhaseMetadata};
use crate::tools::semantics::{NativeToolDescription, NativeToolKind};

#[derive(Clone)]
struct ItemAddress {
    turn: TurnAddress,
    item_id: ItemId,
    reasoning: bool,
}

impl ItemAddress {
    /// Address activity to the item originally admitted by this decoder.
    fn activity(&self, event: ItemEvent) -> AdapterActivity {
        AdapterActivity::Item {
            thread_id: self.turn.thread_id.clone(),
            turn_id: self.turn.turn_id.clone(),
            item_id: self.item_id.clone(),
            event,
        }
    }
    /// Freeze a message snapshot while preserving its immutable reasoning or prose type.
    fn completion(&self, text: Arc<String>, outcome: MessageOutcome) -> AdapterActivity {
        let completion = MessageCompletion { text, outcome };
        self.activity(ItemEvent::Completed(if self.reasoning {
            ItemCompletion::Reasoning(completion)
        } else {
            ItemCompletion::AgentMessage(completion)
        }))
    }
}

struct NativeTurn {
    address: TurnAddress,
    native_id: String,
    completed_at_ms: Option<i64>,
    settled: bool,
    model: Option<ModelId>,
    writer: AdapterActivityWriter,
}

#[derive(Default, Deserialize)]
#[serde(rename_all = "camelCase")]
struct CallIdentity {
    api_call_id: Option<Row<ModelCallId>>,
}

/// Process-local replay evidence. Hash SDK data structurally so object order is irrelevant.
/// Retaining the full payload here duplicates every streamed event for the life of the turn.
#[derive(PartialEq, Eq)]
pub(crate) struct ReplayDigest([u8; 32]);

impl ReplayDigest {
    pub(crate) fn payload(event: &SessionEvent) -> Self {
        Self::capture(&event.data)
    }

    fn event(event: &SessionEvent) -> Self {
        let SessionEvent {
            id,
            timestamp,
            parent_id,
            ephemeral,
            agent_id,
            debug_cli_received_at_ms,
            debug_ws_forwarded_at_ms,
            event_type,
            data,
        } = event;
        Self::capture(&(
            id,
            timestamp,
            parent_id,
            ephemeral,
            agent_id,
            debug_cli_received_at_ms,
            debug_ws_forwarded_at_ms,
            event_type,
            data,
        ))
    }

    fn capture(content: &impl Hash) -> Self {
        struct ReplayHasher(Sha256);

        impl Hasher for ReplayHasher {
            fn write(&mut self, bytes: &[u8]) {
                self.0.update(bytes);
            }

            fn finish(&self) -> u64 {
                let digest = self.0.clone().finalize();
                u64::from_be_bytes(digest[..8].try_into().expect("SHA-256 has 32 bytes"))
            }
        }

        let mut hasher = ReplayHasher(Sha256::new());
        content.hash(&mut hasher);
        Self(hasher.0.finalize().into())
    }
}

struct NativeTool {
    address: ItemAddress,
    kind: NativeToolKind,
    descriptor: ToolDescriptor,
    started: bool,
    finished: bool,
    output_sequence: Option<u64>,
    output_chunks: HashMap<u64, String>,
    final_native: Option<(ReplayDigest, Option<bool>)>,
    has_changes: bool,
    sandbox_denial: Option<SanitizedMessage>,
}

/// Remember which unapplied notification types one binding has already warned about.
///
/// Every turn builds its own decoder, so the binding owns this memory and lends it to each one.
#[derive(Clone, Default)]
pub(crate) struct ReportedEventTypes(std::sync::Arc<std::sync::Mutex<HashSet<String>>>);

impl ReportedEventTypes {
    /// Record a notification type and report whether the binding had not recorded it before.
    fn insert(&self, event_type: &str) -> bool {
        self.0.lock_unpoisoned().insert(event_type.to_owned())
    }
}

pub struct CopilotEventDecoder {
    history: std::sync::Weak<copilot_sdk::session::Session>,
    dispatch: crate::agent_settings::Dispatch,
    children: HashMap<String, NativeChild>,
    scope: InvocationScope,
    workspace: String,
    spill_directory: Option<std::sync::Arc<crate::file_change::SpillDirectory>>,
    root_thread: Option<String>,
    turn: HashMap<String, NativeTurn>,
    message: CopilotMessageStore,
    unphased_answer: Option<ItemAddress>,
    reasoning: CopilotMessageStore,
    message_address: HashMap<(String, String), ItemAddress>,
    reasoning_address: HashMap<(String, String), ItemAddress>,
    tool: HashMap<(String, String), NativeTool>,
    pending_input: HashMap<(String, String), String>,
    observed: HashMap<String, ReplayDigest>,
    pending_todos: bool,
    settlement: Option<TurnOutcome>,
    pending_model: HashMap<String, ModelId>,
    callbacks: Option<std::sync::Arc<dyn crate::provider::callbacks::NativeCallbackRouter>>,
    reported_event_types: ReportedEventTypes,
    instructions:
        std::sync::Arc<std::sync::Mutex<forge_provider_runtime::instructions::InstructionTracker>>,
}

impl CopilotEventDecoder {
    pub fn new(scope: InvocationScope, workspace: String) -> Self {
        Self {
            history: std::sync::Weak::new(),
            children: HashMap::new(),
            dispatch: Default::default(),
            scope,
            workspace,
            spill_directory: None,
            root_thread: None,
            turn: HashMap::new(),
            message: Default::default(),
            unphased_answer: None,
            reasoning: Default::default(),
            message_address: HashMap::new(),
            reasoning_address: HashMap::new(),
            tool: HashMap::new(),
            pending_input: HashMap::new(),
            observed: HashMap::new(),
            pending_todos: false,
            settlement: None,
            pending_model: HashMap::new(),
            callbacks: None,
            reported_event_types: Default::default(),
            instructions: Default::default(),
        }
    }

    /// Retired decoders cannot keep their SDK session alive for history reads.
    pub(crate) fn with_history(mut self, session: std::sync::Weak<copilot_sdk::session::Session>) -> Self {
        self.history = session;
        self
    }

    /// Associate observed child settings with the preference revision admitted for this turn.
    pub(crate) fn with_agent_dispatch(mut self, dispatch: crate::agent_settings::Dispatch) -> Self {
        self.dispatch = dispatch;
        self
    }

    /// Restrict spill recovery to the SDK client that owns these native events.
    pub(crate) fn with_spill_directory(
        mut self,
        directory: Option<std::sync::Arc<crate::file_change::SpillDirectory>>,
    ) -> Self {
        self.spill_directory = directory;
        self
    }

    /// Share startup discovery and per-turn read deduplication across this binding's decoders.
    pub(crate) fn with_instructions(
        mut self,
        instructions: std::sync::Arc<
            std::sync::Mutex<forge_provider_runtime::instructions::InstructionTracker>,
        >,
    ) -> Self {
        self.instructions = instructions;
        self
    }

    /// Share the binding's warned notification types so a later turn does not repeat a warning.
    pub(crate) fn with_reported_event_types(mut self, reported: ReportedEventTypes) -> Self {
        self.reported_event_types = reported;
        self
    }

    /// Keep exact callback routing alive with the retained decoder after the foreground finishes.
    pub(crate) fn with_callbacks(
        mut self,
        callbacks: std::sync::Arc<dyn crate::provider::callbacks::NativeCallbackRouter>,
    ) -> Self {
        self.callbacks = Some(callbacks);
        self
    }

    /// Get exact native tool ownership after its item publication succeeds.
    pub(crate) fn callback_address(&self, event: &SessionEvent) -> Option<TurnAddress> {
        if !self.observed.contains_key(&event.id) {
            return None;
        }
        let call_id = fields::<Identity>(&event.data).tool_call_id?;
        self.tool
            .iter()
            .find(|((_, id), tool)| id == call_id && tool.address.turn.scope == self.scope)
            .map(|(_, tool)| tool.address.turn.clone())
    }

    /// Match late events only against native identities already owned by this invocation.
    pub(crate) fn owns_event(&self, event: &SessionEvent) -> bool {
        if self.observed.contains_key(&event.id) {
            return true;
        }
        if child_event(event) {
            return if event.event_type == "subagent.started" {
                event.agent_id.is_some() && fields::<Identity>(&event.data).tool_call_id
                    .is_some_and(|id| self.tool.keys().any(|(_, call)| call == id))
            } else {
                self.child_actor(event).is_some()
            };
        }
        let Some(thread) = self.root_thread.as_ref() else {
            return false;
        };
        let identity: Identity = fields(&event.data);
        if let Some(id) = identity.message_id.or(identity.reasoning_id) {
            let key = (thread.clone(), id.to_owned());
            if self.message_address.contains_key(&key) || self.reasoning_address.contains_key(&key)
            {
                return true;
            }
        }
        if let Some(id) = identity.tool_call_id
            && self.tool.contains_key(&(thread.clone(), id.to_owned()))
        {
            return true;
        }
        // Native background wakeups may reuse turnId; it cannot distinguish old output here.
        false
    }

    pub fn root_address(&self) -> Option<TurnAddress> {
        self.root_thread
            .as_ref()
            .and_then(|thread| self.turn.get(thread))
            .map(|turn| turn.address.clone())
    }

    fn protocol(_message: impl Into<String>) -> ProviderError {
        ProviderError::from(
            forge_provider_api::error::ProviderFailure::new(
                forge_provider_api::error::ProviderOperation::TurnStart,
                forge_provider_api::error::ProviderFailureKind::Protocol,
            )
            .at_phase(
                forge_provider_api::ProviderPhase::Observation,
                forge_provider_api::FailureDisposition::Uncertain,
            ),
        )
    }

    fn thread(&self, output: &impl TurnProgress) -> Result<String, ProviderError> {
        output
            .session_id()
            .map(|id| id.as_str().to_owned())
            .ok_or_else(|| Self::protocol("Copilot event has no conversation identity"))
    }

    fn address(&self, thread: &str) -> Result<TurnAddress, ProviderError> {
        self.turn
            .get(thread)
            .map(|turn| turn.address.clone())
            .ok_or_else(|| {
                Self::protocol(format!(
                    "Copilot event precedes turn admission for {thread}"
                ))
            })
    }

    /// Publish the point where Copilot consumed accepted steering input inside the running turn.
    ///
    /// Copilot can hold steering until the current model call ends, so the input's acknowledgement
    /// is not where the model read it. Only input consumed after the root turn started is
    /// published; the turn's own prompt precedes that start and is already the exchange prompt.
    pub async fn consumed_input(
        &mut self,
        event: &SessionEvent,
        submission_id: forge_provider_api::SubmissionId,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        let Some(thread) = self.root_thread.clone() else {
            return Ok(());
        };
        if self.turn.get(&thread).is_none_or(|turn| turn.settled) {
            return Ok(());
        }
        let text = fields::<Text>(&event.data)
            .content
            .ok_or_else(|| Self::protocol("Copilot user message omitted content"))?;
        let turn = self.address(&thread)?;
        for activity in AdapterActivity::input_consumed(
            &turn.thread_id,
            &turn.turn_id,
            &allocated_item_id(),
            submission_id,
            text.to_owned(),
        ) {
            sink.send_wait(activity).await?;
        }
        Ok(())
    }

    /// Warn once per binding about a native notification type this adapter does not apply.
    async fn unsupported(
        &mut self,
        event_type: &str,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        if !self.reported_event_types.insert(event_type) {
            return Ok(());
        }
        sink.send_wait(AdapterActivity::Warning(
            forge_provider_api::ProviderWarning {
                scope: forge_provider_api::WarningScope::Thread {
                    thread_id: sink.scope().thread_id().clone(),
                },
                kind: forge_provider_api::ProviderWarningKind::UnsupportedNativeEvent,
                severity: forge_provider_api::ProviderNoticeSeverity::Warning,
                message: SanitizedMessage::new(format!(
                    "Copilot reported `{event_type}`, which Forge does not apply"
                ))
                .map_err(|_| Self::protocol("unsupported native event has no type"))?,
            },
        ))
        .await?;
        Ok(())
    }

    /// Report a recoverable native limitation without changing turn availability.
    async fn diagnostic(
        sink: &AdapterActivityWriter,
        detail: &'static str,
    ) -> Result<(), ProviderError> {
        sink.send_wait(AdapterActivity::Warning(
            forge_provider_api::ProviderWarning {
                scope: forge_provider_api::WarningScope::Thread {
                    thread_id: sink.scope().thread_id().clone(),
                },
                kind: forge_provider_api::ProviderWarningKind::NativeNotice { category: ProviderFailureKind::Protocol },
                severity: forge_provider_api::ProviderNoticeSeverity::Warning,
                message: SanitizedMessage::new(detail)
                    .expect("static diagnostic is nonempty"),
            },
        ))
        .await?;
        Ok(())
    }

    async fn observation_warning(sink: &AdapterActivityWriter, detail: &'static str) {
        if let Err(error) = Self::diagnostic(sink, detail).await {
            tracing::debug!(%error, "Could not deliver Copilot observation warning");
        }
    }

    /// Normalize a fixture observation at its local receipt boundary.
    #[cfg(test)]
    pub async fn decode(
        &mut self,
        event: &SessionEvent,
        output: &mut impl TurnProgress,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        self.decode_at(event, forge_provider_runtime::error::now_ms(), output, sink)
            .await
    }

    /// Normalize one native event with its original SDK receipt timestamp.
    pub async fn decode_at(
        &mut self,
        event: &SessionEvent,
        observed_at_ms: i64,
        output: &mut impl TurnProgress,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        if child_event(event) {
            return self.decode_child(event, observed_at_ms, sink).await;
        }
        self.decode_addressed(event, observed_at_ms, output, sink).await
    }

    /// Late events must resolve to the same launch before and after the parent goes idle.
    /// Only lifecycle terminals use their own toolCallId to identify the spawning task.
    fn child_actor(&self, event: &SessionEvent) -> Option<&str> {
        #[derive(Default, serde::Deserialize)]
        #[serde(default, rename_all = "camelCase")]
        struct Link<'a> {
            parent_tool_call_id: Option<&'a str>,
            tool_call_id: Option<&'a str>,
            interaction_id: Option<&'a str>,
        }
        let link: Link<'_> = serde::Deserialize::deserialize(&event.data).ok()?;
        let terminal = matches!(event.event_type.as_str(), "subagent.completed" | "subagent.failed");
        let (actor, child) = if let Some(actor) = &event.agent_id {
            self.children.get_key_value(actor)?
        } else {
            let parent = if terminal { link.tool_call_id? } else { link.parent_tool_call_id? };
            let mut matches = self.children.iter().filter(|(_, child)| child.call == parent);
            let found = matches.next()?;
            if matches.next().is_some() {
                return None;
            }
            found
        };
        if link.parent_tool_call_id.is_some_and(|id| id != child.call)
            || (terminal && (link.tool_call_id != Some(child.call.as_str())
                || link.interaction_id.zip(child.interaction.as_deref()).is_some_and(|(a, b)| a != b)))
        {
            return None;
        }
        Some(actor)
    }

    /// Link child activity to a native launch and retain its actor on tool callbacks.
    async fn decode_child(&mut self, event: &SessionEvent, at: i64, sink: &AdapterActivityWriter) -> Result<(), ProviderError> {
        use copilot_sdk::session_events::{SubagentStartedData, SubagentCompletedData};
        let Some(callbacks) = &self.callbacks else { return Ok(()) };
        let lifecycle = matches!(event.event_type.as_str(),
            "subagent.started" | "subagent.completed" | "subagent.failed");
        if lifecycle {
            if event.id.trim().is_empty() {
                return Self::diagnostic(sink, "Copilot omitted the child lifecycle event ID. Skipped the event.").await;
            }
            if let Some(previous) = self.observed.get(&event.id) {
                if previous != &ReplayDigest::event(event) {
                    return Self::diagnostic(sink, "Copilot replay changed a child lifecycle event. Kept the original event.").await;
                }
                return Ok(());
            }
        }
        if event.event_type == "subagent.started" {
            let Some(actor) = event.agent_id.as_deref().filter(|id| !id.trim().is_empty()) else {
                return Self::diagnostic(sink, "Copilot subagent.started omitted the agent ID. Skipped the launch.").await;
            };
            let data: SubagentStartedData = fields(&event.data);
            if self.children.contains_key(actor) {
                return Self::diagnostic(sink, "Copilot reused an active child agent ID. Kept the original launch.").await;
            }
            if data.tool_call_id.trim().is_empty() || !self.tool.keys().any(|(_, call)| call == &data.tool_call_id) {
                return Self::diagnostic(sink, "Copilot subagent.started had no matching tool call. Skipped the launch.").await;
            }
            let Some(agent) = callbacks.start_child(&self.scope, actor, &data, at).await? else {
                return Ok(());
            };
            let mut decoder = Self::new(agent.address().scope.clone(), self.workspace.clone());
            decoder.spill_directory.clone_from(&self.spill_directory);
            let mut output = forge_provider_api::completion::ProviderCompletion::default();
            output.provider_session_id = Some(actor.to_owned().try_into()
                .map_err(|_| Self::protocol("invalid Copilot actor"))?);
            self.observed.insert(event.id.clone(), ReplayDigest::event(event));
            self.children.insert(actor.to_owned(), NativeChild {
                launch: event.id.clone(),
                interaction: data.interaction_id,
                role: data.agent_type.filter(|name| !name.is_empty()).unwrap_or(data.agent_name),
                configured: None,
                call: data.tool_call_id, agent, decoder, output,
            });
            return Ok(());
        }
        let Some(actor) = self.child_actor(event).map(str::to_owned) else { return Ok(()) };
        let actor = actor.as_str();
        let child = self.children.get_mut(actor).expect("matched actor");
        let outcome = match event.event_type.as_str() {
            "subagent.configured" => {
                let data: copilot_sdk::session_events::SubagentConfiguredData = fields(&event.data);
                child.decoder.decode_addressed(event, at, &mut child.output, child.agent.writer()).await?;
                child.configured = Some(data);
                return Ok(());
            }
            "subagent.completed" => {
                let Ok(data) = <SubagentCompletedData as serde::Deserialize>::deserialize(&event.data)
                else { return Ok(()) };
                // A task argument is only a request. Copilot identifies the actual
                // inference model separately and can override the configured choice.
                if let Some(model) = data.first_dispatched_model.or(data.model) {
                    let effort = child.configured.take()
                        .filter(|settings| settings.model == model)
                        .and_then(|settings| settings.reasoning_effort);
                    child.agent.confirm_model(&model, effort.as_deref());
                    self.dispatch.observe(&child.role, model, effort);
                }
                if data.cancelled == Some(true) {
                    TurnOutcome::Interrupted
                } else {
                    TurnOutcome::Completed { stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal }
                }
            }
            "subagent.failed" => {
                TurnOutcome::Failed {
                    error: forge_provider_api::ProviderFailure::new(
                        forge_provider_api::ProviderOperation::TurnStart, ProviderFailureKind::Unknown),
                    retry: forge_provider_api::turn::RetryDecision::NotAllowed,
                }
            }
            "assistant.idle" | "session.idle" | "user.message" | "session.todos_changed" => return Ok(()),
            _ => {
                child.decoder.decode_addressed(event, at, &mut child.output, child.agent.writer()).await?;
                if let Some(call) = fields::<Identity>(&event.data).tool_call_id {
                    match event.event_type.as_str() {
                        "tool.execution_start" => callbacks.bind_child_call(actor, call).await?,
                        "tool.execution_complete" => callbacks.release_owned_native_call(call, &self.scope).await,
                        _ => {}
                    }
                }
                return Ok(());
            }
        };
        if matches!(outcome, TurnOutcome::Completed { .. })
            && child.decoder.message.has_unfinished_text(Some(actor))
        {
            if let Some(session) = self.history.upgrade() {
                let session = &session;
                child.recover_messages(actor, &event.id, |request: copilot_sdk::rpc::EventLogReadRequest| async move {
                    crate::transport::request::typed(
                        "session.eventLog.read",
                        session.rpc().event_log().read(request),
                    ).await.ok()
                }).await?;
            }
            // An observed task completion cannot certify missing message text.
            // Keep unmatched fragments partial without failing the parent's turn.
            child.decoder.interrupt_messages(child.agent.writer()).await?;
        }
        child.decoder.finish_native(outcome, child.agent.writer()).await?;
        let result = forge_provider_api::TurnResult::new(outcome, at, None, Vec::new(), Vec::new(), None)
            .map_err(|_| Self::protocol("invalid child completion"))?;
        callbacks.end_child(actor).await;
        let child = self.children.remove(actor).expect("matched actor");
        self.observed.insert(event.id.clone(), ReplayDigest::event(event));
        child.agent.collected(result, at).await
    }

    /// Apply a single event to the decoder that owns its conversation.
    async fn decode_addressed(
        &mut self,
        event: &SessionEvent,
        observed_at_ms: i64,
        output: &mut impl TurnProgress,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        let snapshot = ReplayDigest::event(event);
        if let Some(previous) = self.observed.get(&event.id) {
            if previous != &snapshot {
                return Err(Self::protocol(
                    "native event replay conflicts with retained content",
                ));
            }
            return Ok(());
        }
        if event.id.trim().is_empty() {
            return Err(Self::protocol("native event identity is empty"));
        }
        if event.event_type == "session.error" {
            sink.send_wait(crate::error::session_error(
                sink.scope().thread_id().clone(),
                fields(&event.data),
            ))
            .await?;
            self.observed.insert(event.id.clone(), snapshot);
            return Ok(());
        }
        let thread = self.thread(output)?;
        match event.event_type.as_str() {
            "session.warning" => {
                let warning: copilot_sdk::session_events::SessionWarningData = fields(&event.data);
                let category = match warning.warning_type.as_str() {
                    "policy" => ProviderFailureKind::Policy,
                    "subscription" => ProviderFailureKind::Quota,
                    _ => ProviderFailureKind::Unknown,
                };
                if let Ok(message) = SanitizedMessage::new(warning.message) {
                    sink.send_wait(AdapterActivity::Warning(forge_provider_api::ProviderWarning {
                        scope: forge_provider_api::WarningScope::Thread {
                            thread_id: sink.scope().thread_id().clone(),
                        },
                        kind: forge_provider_api::ProviderWarningKind::NativeNotice { category },
                        severity: forge_provider_api::ProviderNoticeSeverity::Warning,
                        message,
                    })).await?;
                }
            }
            "model.tool_execution" => {
                #[derive(serde::Deserialize)]
                struct Message<'a> {
                    source: &'a str,
                    content: &'a str,
                }
                #[derive(serde::Deserialize)]
                #[serde(rename_all = "camelCase")]
                struct ToolResult<'a> {
                    result_type: String,
                    #[serde(borrow)]
                    new_messages: Vec<Row<Message<'a>>>,
                }
                #[derive(serde::Deserialize)]
                #[serde(rename_all = "camelCase")]
                struct Execution<'a> {
                    tool_call_id: String,
                    #[serde(borrow)]
                    tool_result: ToolResult<'a>,
                }
                if let Ok(Execution {
                    tool_call_id,
                    tool_result,
                }) = serde::Deserialize::deserialize(&event.data)
                    && tool_result.result_type == "success"
                    && let Some(tool) = self.tool.get(&(thread.clone(), tool_call_id))
                    && !self.turn.get(&thread).is_some_and(|turn| turn.settled)
                {
                    let mut reads = Vec::new();
                    {
                        let mut tracker = self.instructions.lock_unpoisoned();
                        for message in tool_result.new_messages {
                            if let Some(Message {
                                source: "instruction-discovery",
                                content,
                            }) = message.0
                            {
                                for path in crate::instructions::copilot_discovery_paths(content) {
                                    reads.extend(tracker.read(
                                        &tool.address.turn,
                                        &path,
                                        &self.workspace,
                                    ));
                                }
                            }
                        }
                    }
                    for read in reads {
                        sink.send_wait(read).await?;
                    }
                }
            }
            "assistant.turn_start" => {
                self.unphased_answer = None;
                let native_id = fields::<Identity>(&event.data)
                    .turn_id
                    .map(str::to_owned)
                    .ok_or_else(|| Self::protocol("Copilot turn start omitted turnId"))?;
                if let Some(turn) = self.turn.get_mut(&thread) {
                    if turn.settled {
                        return Err(Self::protocol(
                            "Copilot started unowned work after collection",
                        ));
                    }
                    turn.native_id = native_id;
                    turn.completed_at_ms = None;
                } else {
                    self.root_thread = Some(thread.clone());
                    let address = TurnAddress {
                        scope: self.scope.clone(),
                        thread_id: self.scope.thread_id.clone(),
                        turn_id: self
                            .scope
                            .turn_id()
                            .map_err(|_| Self::protocol("Copilot host turn identity is invalid"))?,
                    };
                    self.turn.insert(
                        thread.clone(),
                        NativeTurn {
                            address,
                            native_id,
                            completed_at_ms: None,
                            settled: false,
                            model: None,
                            writer: sink.clone(),
                        },
                    );
                }
                if event.agent_id.is_none() {
                    let address = self.address(&thread)?;
                    let reads = self
                        .instructions
                        .lock_unpoisoned()
                        .initial(&address, &self.workspace);
                    for read in reads {
                        sink.send_wait(read).await?;
                    }
                }
                if event.agent_id.is_none() && std::mem::take(&mut self.pending_todos) {
                    self.todos_changed(sink).await?;
                }
            }
            "assistant.turn_end" => {
                let native_id = fields::<Identity>(&event.data).turn_id;
                let turn = self
                    .turn
                    .get_mut(&thread)
                    .ok_or_else(|| Self::protocol("Copilot turn end precedes turn start"))?;
                if native_id.is_some_and(|id| id != turn.native_id) {
                    return Err(Self::protocol(
                        "Copilot turn end changed native turn identity",
                    ));
                }
                let completed_at_ms = *turn.completed_at_ms.get_or_insert(observed_at_ms);
                let address = turn.address.clone();
                Self::publish_call_end(event, address, observed_at_ms, completed_at_ms, sink).await?;
            }
            "assistant.message_start" | "assistant.message_delta" | "assistant.message" => {
                self.message(event, &thread, sink).await?;
                #[derive(Default, serde::Deserialize)]
                #[serde(rename_all = "camelCase")]
                struct Requests {
                    tool_requests: Option<Vec<Row<ToolRequest>>>,
                }
                if event.event_type == "assistant.message" {
                    let requests = fields::<Requests>(&event.data).tool_requests.unwrap_or_default();
                    if !requests.is_empty() {
                        self.unphased_answer = None;
                    }
                    for request in requests {
                        self.request_tool(&thread, request.0.unwrap_or_default(), sink)
                            .await?;
                    }
                }
            }
            "assistant.reasoning_delta" | "assistant.reasoning" => {
                self.reasoning(event, &thread, sink).await?;
            }
            "assistant.tool_call_delta" => {
                #[derive(Default, serde::Deserialize)]
                #[serde(rename_all = "camelCase")]
                struct Input<'a> {
                    input_delta: Option<&'a str>,
                }
                let id = fields::<Identity>(&event.data)
                    .tool_call_id
                    .ok_or_else(|| Self::protocol("Copilot tool input omitted toolCallId"))?;
                if let Some(text) = fields::<Input>(&event.data).input_delta {
                    if let Some(tool) = self.tool.get(&(thread.clone(), id.into())) {
                        sink.send_wait(tool.address.clone().activity(ItemEvent::Tool {
                            event: ToolItemEvent::Input(ToolInputUpdate::Text(TextUpdate::Append(
                                text.into(),
                            ))),
                        }))
                        .await?;
                    } else {
                        self.pending_input
                            .entry((thread.clone(), id.into()))
                            .or_default()
                            .push_str(text);
                    }
                } else {
                    Self::observation_warning(sink, "Copilot sent a malformed tool input fragment. Skipped the fragment.").await;
                }
            }
            "tool.execution_start"
            | "tool.execution_partial_result"
            | "tool.execution_progress"
            | "tool.execution_complete"
            | "tool.shell_output" => {
                if event.event_type == "tool.execution_start" {
                    self.unphased_answer = None;
                }
                self.tool(event, &thread, output, sink).await?;
            }
            "assistant.intent" | "assistant.turn_retry" | "assistant.service_tier_wait"
            | "session.permission_recovery" => {
                if let Some(status) = turn_status(event) {
                    self.publish_status(&thread, status, sink).await?;
                }
            }
            "assistant.server_tool_progress" => {
                self.server_tool_progress(&thread, event, sink).await?;
            }
            "sandbox.decision" => self.sandbox_decision(&thread, event, sink).await?,
            // Native progress and root idle are consumed by the retained prompt owner.
            "assistant.streaming_delta" | "assistant.idle" => {}
            "session.idle" => {}
            "session.usage_info" => {
                let snapshot: Usage = fields(&event.data);
                if let Some(usage) = snapshot
                    .current_tokens
                    .or(snapshot.used)
                    .zip(snapshot.token_limit.or(snapshot.size))
                    .and_then(|(used, size)| {
                        forge_provider_api::context::ContextUsage::reported(used, size)
                    })
                {
                    output.set_context_usage(usage.clone());
                    sink.send_wait(AdapterActivity::Thread {
                        thread_id: self.scope.thread_id.clone(),
                        event: ThreadEvent::ContextUsage(usage),
                    })
                    .await?;
                } else {
                    Self::observation_warning(sink, "Copilot sent an invalid context usage snapshot. Kept the last known usage.").await;
                }
            }
            "assistant.usage" => {
                self.publish_usage(event, &thread, observed_at_ms, sink).await?;
            }
            "abort" => {}
            // The session's `CompactionMonitor` owns root-thread compaction: it is the reader
            // that correlates a manual request with its notifications. Decoding the same
            // notifications here, in a turn or a retained idle decoder, published each root
            // compaction a second time under its native identity.
            "session.compaction_start" | "session.compaction_summarized"
            | "session.compaction_complete" => {}
            "model.call_failure"
            | "session.info"
            | "session.truncation"
            | "session.context_cleared"
            | "session.managed_settings_enforced"
            | "session.sensitivity_label_observation"
            | "session.sandbox_state_changed"
            | "session.auto_tier_switch_failed"
            | "session.escalated"
            | "session.model_deselected"
            | "user_input.requested"
            | "elicitation.requested"
            | "exit_plan_mode.requested"
            | "sampling.requested"
            | "auto_mode_switch.requested"
            | "auto_mode_recovery_consent.requested"
            | "session_limits_exhausted.requested" => {
                if let Some(activity) = super::notice::session(event, sink.scope().thread_id()) {
                    sink.send_wait(activity).await?;
                }
            }
            other => match unmapped_disposition(other) {
                UnmappedDisposition::OwnedElsewhere | UnmappedDisposition::NoNormalizedMeaning => {}
                UnmappedDisposition::Unsupported => self.unsupported(other, sink).await?,
            },
        }
        self.publish_model(event, &thread, observed_at_ms, sink).await?;
        self.observed.insert(event.id.clone(), snapshot);
        if let Some(callbacks) = &self.callbacks
            && let Some(address) = self.callback_address(event)
            && let Some(call_id) = fields::<Identity>(&event.data).tool_call_id
        {
            if event.event_type == "tool.execution_complete" {
                callbacks
                    .release_owned_native_call(call_id, &address.scope)
                    .await;
            } else {
                callbacks.bind_native_call(call_id, &address.scope).await?;
            }
        }
        Ok(())
    }

    async fn publish_model(
        &mut self,
        event: &SessionEvent,
        thread: &str,
        observed_at_ms: i64,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        #[derive(Default, Deserialize)]
        struct Model {
            model: Option<Row<ModelId>>,
        }
        if matches!(event.event_type.as_str(), "assistant.turn_start" | "subagent.configured"
            | "assistant.turn_end" | "assistant.turn_retry" | "assistant.usage")
            && let Some(model) = fields::<Model>(&event.data).model
        {
            if let Some(model) = model.0 {
                self.pending_model.insert(thread.to_owned(), model);
            } else {
                Self::observation_warning(sink, "Copilot sent an invalid model identity. Kept the last known model.").await;
            }
        }
        let Some(turn) = self.turn.get_mut(thread) else { return Ok(()) };
        if let Some(model_id) = self.pending_model.remove(thread)
            && turn.model.as_ref() != Some(&model_id)
        {
            turn.writer.send_wait(turn_activity(
                turn.address.clone(),
                TurnMetadataEvent::ModelResolved(forge_provider_api::ResolvedModel {
                    model_id: model_id.clone(),
                    observed_at_ms,
                }),
            )).await?;
            turn.model = Some(model_id);
        }
        Ok(())
    }

    async fn publish_call_end(
        event: &SessionEvent,
        address: TurnAddress,
        observed_at_ms: i64,
        completed_at_ms: i64,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        let Ok(model_call_id) = model_call_id(event) else {
            Self::observation_warning(sink, "Copilot sent an invalid model-call identity. Skipped the timing report.").await;
            return Ok(());
        };
        let report_id = UsageReportId::new(format!("copilot:call-end:{}", event.id))
            .expect("call-end report has a nonempty prefix");
        let report = forge_provider_api::TurnUsageReport::interval(
            report_id, model_call_id, observed_at_ms, None, Some(completed_at_ms),
        ).expect("call-end report has a completion timestamp");
        sink.send_wait(turn_activity(address, TurnMetadataEvent::Usage(report))).await?;
        Ok(())
    }

    async fn publish_usage(
        &self,
        event: &SessionEvent,
        thread: &str,
        observed_at_ms: i64,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        let Ok(model_call_id) = model_call_id(event) else {
            Self::observation_warning(sink, "Copilot sent an invalid model-call identity. Skipped the usage report.").await;
            return Ok(());
        };
        let (usage, duration, invalid_measurement) = call_measurements(fields(&event.data));
        let report_id = UsageReportId::new(
            model_call_id.as_ref().map_or(event.id.as_str(), ModelCallId::as_str),
        ).expect("native call or event has a validated identity");
        let Ok(report) = forge_provider_api::TurnUsageReport::call(
            report_id, model_call_id, observed_at_ms, Some(usage), duration,
        ) else {
            Self::observation_warning(sink, "Copilot sent an invalid usage report. Kept the last known usage.").await;
            return Ok(());
        };
        if invalid_measurement {
            Self::observation_warning(sink, "Copilot sent invalid usage measurements. Kept the other measurements.").await;
        }
        let Some(turn) = self.turn.get(thread) else {
            Self::observation_warning(sink, "Copilot sent usage before turn start. Skipped the report.").await;
            return Ok(());
        };
        sink.send_wait(turn_activity(turn.address.clone(), TurnMetadataEvent::Usage(report))).await?;
        Ok(())
    }

    async fn publish_status(
        &self,
        thread: &str,
        status: Option<SanitizedMessage>,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        if let Some(turn) = self.turn.get(thread).filter(|turn| !turn.settled) {
            sink.send_wait(turn_activity(
                turn.address.clone(),
                TurnMetadataEvent::Status(status),
            ))
            .await?;
        }
        Ok(())
    }

    async fn server_tool_progress(
        &self,
        thread: &str,
        event: &SessionEvent,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        use copilot_sdk::session_events::AssistantServerToolProgressData;
        let progress: AssistantServerToolProgressData = fields(&event.data);
        let label = match progress.kind.as_str() {
            "" => return Ok(()),
            "web_search" => "Web search",
            kind => kind,
        };
        let text = match progress.status.as_str() {
            "searching" => format!("{label}: searching..."),
            "in_progress" => format!("{label}: in progress..."),
            "completed" => format!("{label}: completed"),
            _ => return Ok(()),
        };
        if let Some(id) = fields::<Identity>(&event.data).tool_call_id
            && let Some(tool) = self.tool.get(&(thread.to_owned(), id.to_owned()))
            && !tool.finished
        {
            sink.send_wait(tool.address.activity(ItemEvent::Tool {
                event: ToolItemEvent::Output(TextUpdate::Append(format!("{text}\n"))),
            }))
            .await?;
            return Ok(());
        }
        let status = (progress.status != "completed")
            .then(|| SanitizedMessage::new(text).expect("progress text is nonempty"));
        self.publish_status(thread, status, sink).await
    }

    async fn sandbox_decision(
        &mut self,
        thread: &str,
        event: &SessionEvent,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        use forge_provider_api::ProviderNoticeSeverity::{Info, Warning};
        let Ok(decision) = SandboxDecision::deserialize(&event.data) else {
            return Ok(());
        };
        let (severity, message) = match decision {
            SandboxDecision::AccessDenied { tool_call_id, control, denial_class, denied_resource } => {
                self.record_sandbox_denial(thread, tool_call_id, control, denial_class, denied_resource);
                return Ok(());
            }
            SandboxDecision::BypassDecided { outcome: "approved" } =>
                (Warning, "Copilot approved a command outside the sandbox"),
            SandboxDecision::PermissiveRetryDecided { outcome: "approved" } =>
                (Warning, "Copilot approved a permissive sandbox retry"),
            SandboxDecision::PermissiveRetryDecided { outcome: "declined" } =>
                (Info, "Copilot declined a permissive sandbox retry"),
            SandboxDecision::PolicyResolved { outcome: "degraded" } =>
                (Warning, "Copilot resolved a degraded sandbox policy"),
            _ => return Ok(()),
        };
        if let Some(activity) = super::notice::activity(
            sink.scope().thread_id(), severity, ProviderFailureKind::Policy, message,
        ) {
            sink.send_wait(activity).await?;
        }
        Ok(())
    }

    fn record_sandbox_denial(
        &mut self,
        thread: &str,
        tool_call_id: Option<&str>,
        control: &str,
        denial_class: &str,
        denied_resource: Option<&str>,
    ) {
        if let Some(id) = tool_call_id
            && let Some(tool) = self.tool.get_mut(&(thread.to_owned(), id.to_owned()))
            && !tool.finished
        {
            let resource = denied_resource.map(|resource| format!(" for {resource}")).unwrap_or_default();
            tool.sandbox_denial = SanitizedMessage::new(
                format!("Copilot sandbox denied {control} access{resource} ({denial_class})"),
            ).ok();
        }
    }

    async fn message(
        &mut self,
        event: &SessionEvent,
        thread: &str,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        let body: Text = fields(&event.data);
        let Some(id) = fields::<Identity>(&event.data)
            .message_id
            .filter(|id| !id.trim().is_empty())
        else {
            if event.event_type == "assistant.message_delta" {
                tracing::warn!("Copilot message fragment omitted its item ID");
                return Ok(());
            }
            return Err(Self::protocol("Copilot message omitted messageId"));
        };
        let text = if event.event_type == "assistant.message_delta" {
            let Some(text) = body.delta_content else {
                Self::observation_warning(sink, "Copilot sent a malformed message fragment. Skipped the fragment.").await;
                return Ok(());
            };
            Some(text)
        } else if event.event_type == "assistant.message" {
            Some(body.content.ok_or_else(|| Self::protocol("Copilot message omitted text content"))?)
        } else {
            None
        };
        let phase = CopilotPhaseMetadata::parse(body.phase);
        if let CopilotPhaseMetadata::Unknown(_) = &phase {
            Self::observation_warning(sink, "Copilot sent an unknown assistant message phase. Ignored the phase.").await;
        }
        let key = (thread.into(), id.into());
        if (self.settlement.is_some() && self.root_thread.as_deref() == Some(thread)
            || self.turn.get(thread).is_some_and(|turn| turn.settled))
            && !self.message_address.contains_key(&key)
        {
            return Err(Self::protocol(
                "new foreground message follows native completion",
            ));
        }
        let address = if let Some(address) = self.message_address.get(&key) {
            address.clone()
        } else {
            let address = ItemAddress {
                turn: self.address(thread)?,
                item_id: allocated_item_id(),
                reasoning: false,
            };
            self.message_address.insert(key, address.clone());
            address
        };
        let message = self
            .message
            .observe(thread, id, phase, event.agent_id.is_none())
            .map_err(|error| Self::protocol(error.to_string()))?;
        let Some(text) = text else {
            return Ok(());
        };
        let classification = match message.phase {
            CopilotPhaseMetadata::Known(CopilotPhase::Commentary) => {
                MessageClassification::Known(AgentMessageRole::Commentary)
            }
            CopilotPhaseMetadata::Known(CopilotPhase::FinalAnswer) => {
                MessageClassification::Known(AgentMessageRole::Response)
            }
            _ => MessageClassification::Unclassified,
        };
        let was_completed = message.completed;
        if !was_completed && event.event_type == "assistant.message" {
            self.unphased_answer = (message.phase == CopilotPhaseMetadata::Missing
                && !text.trim().is_empty()).then(|| address.clone());
        }
        if event.event_type == "assistant.message_delta" {
            CopilotMessageStore::append(message, text)
                .map_err(|error| Self::protocol(error.to_string()))?;
        } else {
            CopilotMessageStore::complete(message, text)
                .map_err(|error| Self::protocol(error.to_string()))?;
        }
        if was_completed {
            if message.published
                && let MessageClassification::Known(role) = classification
            {
                sink.send_wait(address.activity(ItemEvent::Message {
                    event: MessageItemEvent::Classified(MessageClassification::Known(role)),
                }))
                .await?;
            }
            return Ok(());
        }
        if !message.published {
            if message.text.is_empty() {
                return Ok(());
            }
            sink.send_wait(
                address
                    .clone()
                    .activity(ItemEvent::Started(ItemStart::AgentMessage(
                        AgentMessageStart {
                            classification,
                            text: message.text.clone(),
                        },
                    ))),
            )
            .await?;
            message.published = true;
        } else if event.event_type == "assistant.message_delta" {
            sink.send_wait(address.clone().activity(ItemEvent::Message {
                event: MessageItemEvent::Delta(text.into()),
            }))
            .await?;
        }
        if event.event_type == "assistant.message" {
            if let MessageClassification::Known(role) = classification {
                sink.send_wait(address.clone().activity(ItemEvent::Message {
                    event: MessageItemEvent::Classified(MessageClassification::Known(role)),
                }))
                .await?;
            }
            sink.send_wait(address.completion(message.text.clone(), MessageOutcome::Completed))
                .await?;
        }
        Ok(())
    }

    async fn reasoning(
        &mut self,
        event: &SessionEvent,
        thread: &str,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        let Some(id) = fields::<Identity>(&event.data)
            .reasoning_id
            .filter(|id| !id.trim().is_empty())
        else {
            tracing::warn!("Copilot reasoning omitted its item ID");
            return Ok(());
        };
        let complete = event.event_type == "assistant.reasoning";
        let body: Text = fields(&event.data);
        let Some(text) = (if complete { body.content } else { body.delta_content }) else {
            Self::observation_warning(sink, "Copilot sent malformed reasoning text. Skipped the observation.").await;
            return Ok(());
        };
        let key = (thread.into(), id.into());
        if (self.settlement.is_some() && self.root_thread.as_deref() == Some(thread)
            || self.turn.get(thread).is_some_and(|turn| turn.settled))
            && !self.reasoning_address.contains_key(&key)
        {
            return Err(Self::protocol(
                "new foreground reasoning follows native completion",
            ));
        }
        let address = if let Some(address) = self.reasoning_address.get(&key) {
            address.clone()
        } else {
            let address = ItemAddress {
                turn: self.address(thread)?,
                item_id: allocated_item_id(),
                reasoning: true,
            };
            self.reasoning_address.insert(key, address.clone());
            address
        };
        let message = self
            .reasoning
            .observe(thread, id, CopilotPhaseMetadata::Missing, false)
            .map_err(|error| Self::protocol(error.to_string()))?;
        if complete {
            CopilotMessageStore::complete(message, text)
                .map_err(|error| Self::protocol(error.to_string()))?;
        } else {
            CopilotMessageStore::append(message, text)
                .map_err(|error| Self::protocol(error.to_string()))?;
        }
        if !message.published {
            if message.text.is_empty() {
                return Ok(());
            }
            sink.send_wait(
                address
                    .clone()
                    .activity(ItemEvent::Started(ItemStart::Reasoning(ReasoningStart {
                        text: message.text.as_ref().clone(),
                        // Creation, resume, and model changes request concise summaries.
                        kind: ReasoningKind::Summary,
                    }))),
            )
            .await?;
            message.published = true;
        } else if !complete {
            sink.send_wait(address.clone().activity(ItemEvent::Message {
                event: MessageItemEvent::Delta(text.into()),
            }))
            .await?;
        }
        if complete {
            sink.send_wait(address.completion(message.text.clone(), MessageOutcome::Completed))
                .await?;
        }
        Ok(())
    }

    async fn request_tool(
        &mut self,
        thread: &str,
        request: ToolRequest,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        let id = request
            .tool_call_id
            .or(request.id)
            .ok_or_else(|| Self::protocol("Copilot tool request omitted toolCallId"))?;
        let key = (thread.into(), id.clone());
        if (self.settlement.is_some() && self.root_thread.as_deref() == Some(thread)
            || self.turn.get(thread).is_some_and(|turn| turn.settled))
            && !self.tool.contains_key(&key)
        {
            return Err(Self::protocol(
                "new foreground tool follows native completion",
            ));
        }
        let name = request
            .name
            .or(request.tool_name)
            .ok_or_else(|| Self::protocol("Copilot tool request omitted tool name"))?;
        let arguments = request.arguments;
        #[derive(Default, serde::Deserialize)]
        struct Edit<'a> {
            command: Option<&'a str>,
        }
        let file_tool = matches!(name.as_str(), "apply_patch" | "edit" | "create")
            || name == "str_replace_editor"
                && matches!(
                    fields::<Edit>(&arguments).command,
                    Some("str_replace" | "create" | "insert" | "undo_edit")
                );
        let NativeToolDescription {
            name,
            title,
            semantics,
            arguments,
            kind,
        } = crate::tools::semantics::normalize_invocation(
            NativeToolDescription {
                semantics: Default::default(),
                kind: if file_tool {
                    NativeToolKind::FileChange
                } else {
                    NativeToolKind::ToolCall
                },
                title: forge_provider_runtime::tool_display::call_title(&name, &arguments)
                    .unwrap_or_else(|| name.clone()),
                name,
                arguments,
            },
            &self.workspace,
        );
        let descriptor = ToolDescriptor {
            name,
            title,
            semantics,
            arguments: InspectableArguments::new(arguments),
        };
        if let Some(existing) = self.tool.get_mut(&key) {
            if existing.kind != kind || existing.finished && existing.descriptor != descriptor {
                return Err(Self::protocol(
                    "tool replay conflicts with its immutable item",
                ));
            }
            if existing.descriptor != descriptor {
                sink.send_wait(existing.address.activity(ItemEvent::Tool {
                    event: ToolItemEvent::DescriptorUpdated(descriptor.clone()),
                }))
                .await?;
                existing.descriptor = descriptor;
            }
            return Ok(());
        }
        let address = ItemAddress {
            turn: self.address(thread)?,
            item_id: allocated_item_id(),
            reasoning: false,
        };
        sink.send_wait(address.activity(tool_start(kind, descriptor.clone())))
            .await?;
        if let Some(callbacks) = &self.callbacks {
            callbacks
                .observe_native_tool_item(&id, &address.item_id)
                .await;
        }
        let input = self.pending_input.remove(&key).unwrap_or_default();
        if !input.is_empty() {
            sink.send_wait(address.clone().activity(ItemEvent::Tool {
                event: ToolItemEvent::Input(ToolInputUpdate::Text(TextUpdate::Append(
                    input.clone(),
                ))),
            }))
            .await?;
        }
        self.tool.insert(
            key,
            NativeTool {
                address,
                kind,
                descriptor,
                started: false,
                finished: false,
                output_sequence: None,
                output_chunks: HashMap::new(),
                final_native: None,
                has_changes: false,
                sandbox_denial: None,
            },
        );
        Ok(())
    }

    async fn tool(
        &mut self,
        event: &SessionEvent,
        thread: &str,
        output: &mut impl TurnProgress,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        let detail: ToolEvent = fields(&event.data);
        let mut changes = crate::events::decode::provider_change_set(fields(&event.data));
        let Some(id) = detail
            .tool_call_id
            .or(detail.id)
            .filter(|id| !id.trim().is_empty())
        else {
            if changes.is_empty()
                && matches!(
                    event.event_type.as_str(),
                    "tool.shell_output"
                        | "tool.execution_partial_result"
                        | "tool.execution_progress"
                )
            {
                tracing::warn!("Copilot tool progress omitted its tool ID");
                return Ok(());
            }
            return Err(Self::protocol("Copilot tool event omitted identity"));
        };
        let shell_chunk = if event.event_type == "tool.shell_output" {
            let Some(chunk) = detail.sequence.zip(detail.text) else {
                Self::observation_warning(sink, "Copilot sent an incomplete shell output fragment. Skipped the fragment.").await;
                return Ok(());
            };
            Some(chunk)
        } else {
            None
        };
        let progress = detail.partial_output.or(detail.progress_message)
            .or(detail.text).or(detail.output).or(detail.chunk);
        if matches!(event.event_type.as_str(), "tool.execution_partial_result" | "tool.execution_progress")
            && progress.is_none() && changes.is_empty()
        {
            Self::observation_warning(sink, "Copilot sent malformed tool progress. Skipped the observation.").await;
            return Ok(());
        }
        let key = (thread.into(), id.to_owned());
        if !self.tool.contains_key(&key) {
            self.request_tool(thread, fields(&event.data), sink).await?;
        }
        let tool = self.tool.get_mut(&key).expect("tool request inserted");
        if let Some((sequence, chunk)) = shell_chunk {
            if let Some(previous) = tool.output_chunks.get(&sequence) {
                if previous != chunk {
                    return Err(Self::protocol(
                        "shell output sequence conflicts with retained text",
                    ));
                }
                return Ok(());
            }
            if tool
                .output_sequence
                .is_some_and(|previous| sequence < previous)
            {
                return Err(Self::protocol("shell output sequence arrived out of order"));
            }
            if tool
                .output_sequence
                .is_some_and(|previous| previous.checked_add(1) != Some(sequence))
            {
                sink.send_wait(AdapterActivity::Warning(
                    forge_provider_api::ProviderWarning {
                        scope: forge_provider_api::WarningScope::Thread {
                            thread_id: sink.scope().thread_id().clone(),
                        },
                        kind: forge_provider_api::ProviderWarningKind::NativeNotice {
                            category: ProviderFailureKind::Protocol,
                        },
                        severity: forge_provider_api::ProviderNoticeSeverity::Warning,
                        message: SanitizedMessage::new(
                            "Provider tool output sequence was incomplete",
                        )
                        .expect("static diagnostic is nonempty"),
                    },
                ))
                .await?;
            }
            tool.output_chunks.insert(sequence, chunk.to_owned());
            tool.output_sequence = Some(sequence);
        }
        output.record_tool_call();
        if event.event_type == "tool.execution_start" {
            if !tool.started && !tool.finished {
                sink.send_wait(tool.address.clone().activity(ItemEvent::Tool {
                    event: ToolItemEvent::ExecutionStarted,
                }))
                .await?;
                tool.started = true;
            }
            if !changes.is_empty() {
                tool.has_changes = true;
                sink.send_wait(tool.address.clone().activity(ItemEvent::Tool {
                    event: ToolItemEvent::Changes(changes),
                }))
                .await?;
            }
            return Ok(());
        }
        let complete = event.event_type == "tool.execution_complete";
        if complete && let Some((digest, success)) = &mut tool.final_native {
            if digest != &ReplayDigest::payload(event) {
                if !changes.is_empty() {
                    return Err(Self::protocol(
                        "tool completion replay conflicts with retained effects",
                    ));
                }
                tracing::warn!("Copilot reported conflicting tool completion data");
                if self.settlement.is_none()
                    && success.is_some()
                    && detail.success.is_some()
                    && *success != detail.success
                    && tool.sandbox_denial.is_none()
                {
                    sink.send_wait(tool.address.clone().activity(ItemEvent::Tool {
                        event: ToolItemEvent::OutcomeUnconfirmed,
                    }))
                    .await?;
                    *success = None;
                }
            }
            return Ok(());
        }
        let succeeded = complete && detail.success == Some(true);
        let detailed = detail
            .result
            .as_ref()
            .and_then(|result| result.detailed_content.as_ref());
        let text = if complete {
            match detailed {
                Some(field) => field.0,
                None => detail.result.as_ref().and_then(|result| result.content),
            }
            .map(strip_ansi_escapes::strip_str)
        } else {
            progress.map(str::to_owned)
        };
        if complete
            && succeeded
            && changes.is_empty()
            && !tool.has_changes
            && tool.kind == NativeToolKind::FileChange
        {
            match crate::file_change::from_result(
                text.as_deref().unwrap_or_default(),
                &self.workspace,
                self.spill_directory.as_deref(),
            )
            .await
            {
                Ok(reported) => changes = reported,
                Err(_) => {
                    sink.send_wait(AdapterActivity::Warning(
                        forge_provider_api::ProviderWarning {
                            scope: forge_provider_api::WarningScope::Thread {
                                thread_id: sink.scope().thread_id().clone(),
                            },
                            kind: forge_provider_api::ProviderWarningKind::NativeNotice {
                                category: ProviderFailureKind::Protocol,
                            },
                            severity: forge_provider_api::ProviderNoticeSeverity::Warning,
                            message: SanitizedMessage::new(
                                "Provider file changes could not be normalized",
                            )
                            .expect("static diagnostic is nonempty"),
                        },
                    ))
                    .await?;
                }
            }
        }
        let retain_streamed_output =
            complete && tool.output_sequence.is_some() && detailed.is_none();
        let denial = tool.sandbox_denial.as_ref().map(SanitizedMessage::as_str)
            .or_else(|| crate::events::decode::denial_reason(&detail));
        let failed = complete && (detail.success == Some(false) || detail.error.is_some());
        let failure_message = if failed && !succeeded && denial.is_none() {
            detail
                .error
                .as_ref()
                .and_then(|error| error.message)
                .map(strip_ansi_escapes::strip_str)
                .filter(|message| !message.trim().is_empty())
        } else {
            None
        };
        let final_output = text.as_deref().filter(|_| !retain_streamed_output);
        let additional_error = failure_message
            .as_deref()
            .filter(|message| !final_output.is_some_and(|output| output.contains(message)));
        let has_output =
            final_output.is_some_and(|output| !output.is_empty()) || retain_streamed_output;
        if let Some(text) = text.filter(|_| !retain_streamed_output) {
            let update = if event.event_type == "tool.shell_output" {
                TextUpdate::Append(text)
            } else {
                TextUpdate::Replace(text)
            };
            sink.send_wait(tool.address.clone().activity(ItemEvent::Tool {
                event: ToolItemEvent::Output(update),
            }))
            .await?;
        }
        if let Some(message) = additional_error {
            // Keep the actual error with tool output, not in sanitized transport metadata.
            let update = if has_output {
                TextUpdate::Append(format!("\n{message}"))
            } else {
                TextUpdate::Replace(message.to_owned())
            };
            sink.send_wait(tool.address.clone().activity(ItemEvent::Tool {
                event: ToolItemEvent::Output(update),
            }))
            .await?;
        }
        if !changes.is_empty() {
            tool.has_changes = true;
            sink.send_wait(tool.address.clone().activity(ItemEvent::Tool {
                event: ToolItemEvent::Changes(changes),
            }))
            .await?;
        }
        output.record_workspace_change(complete && succeeded && tool.has_changes);
        if complete && !tool.finished {
            let outcome = if succeeded {
                ToolOutcome::Succeeded
            } else if let Some(reason) = denial {
                ToolOutcome::Denied {
                    reason: forge_provider_api::diagnostic::SanitizedMessage::new(reason)
                        .expect("static denial is nonempty"),
                }
            } else if failed {
                ToolOutcome::Failed {
                    diagnostic: ToolDiagnostic {
                        kind: crate::error::tool_failure_kind(&detail),
                        message: SanitizedMessage::new(if failure_message.is_some() {
                            "Copilot reported a tool failure"
                        } else {
                            "Copilot reported failure without an error message"
                        })
                        .expect("static diagnostic is nonempty"),
                    },
                }
            } else {
                ToolOutcome::Unknown
            };
            let activity = tool
                .address
                .clone()
                .activity(tool_completion(tool.kind, outcome));
            let reads = {
                let mut tracker = self.instructions.lock_unpoisoned();
                tracker.observe(
                    &tool
                        .address
                        .activity(tool_start(tool.kind, tool.descriptor.clone())),
                    &self.workspace,
                );
                tracker.observe(&activity, &self.workspace)
            };
            sink.send_wait(activity).await?;
            for read in reads {
                sink.send_wait(read).await?;
            }
            tool.finished = true;
            tool.final_native = Some((ReplayDigest::payload(event), detail.success));
        }
        Ok(())
    }

    /// Coalesce early notifications until the root turn can address the read.
    pub async fn todos_changed(
        &mut self,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        if let Some(address) = self.root_address() {
            sink.send_wait(turn_activity(address, TurnMetadataEvent::TodosChanged))
                .await?;
        } else {
            self.pending_todos = true;
        }
        Ok(())
    }

    pub async fn finish_success(
        &mut self,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        match self.settlement {
            Some(TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
            }) => return Ok(()),
            Some(_) => {
                return Err(Self::protocol(
                    "unsuccessful Copilot invocation cannot become successful",
                ));
            }
            None => {}
        }
        if self.tool.values().any(|tool| {
            !tool.finished && tool.address.turn.thread_id == self.scope.thread_id.clone()
        }) {
            return Err(Self::protocol(
                "Copilot became idle before completing a foreground tool",
            ));
        }
        if self
            .message
            .has_unfinished_text(self.root_thread.as_deref())
        {
            Self::observation_warning(sink, "Copilot became idle with incomplete message text. Kept the partial message.").await;
            self.interrupt_messages(sink).await?;
        }
        let thread = self
            .root_thread
            .clone()
            .ok_or_else(|| Self::protocol("Copilot completed without a root conversation"))?;
        if self.reasoning.has_unfinished_text(Some(&thread)) {
            Self::observation_warning(sink, "Copilot became idle with an incomplete reasoning summary. Kept the partial summary.").await;
            self.interrupt_reasoning(sink).await?;
        }
        // Non-phased models can finish with ordinary message text. Classify the original
        // item only after successful idle so a tool preamble never becomes the answer.
        if let Some(address) = self.unphased_answer.take() {
            sink.send_wait(address.activity(ItemEvent::Message {
                event: MessageItemEvent::Classified(MessageClassification::Known(AgentMessageRole::Response)),
            })).await?;
        } else if let Some((_id, text)) = self.message.fallback(&thread) {
            let address = ItemAddress {
                turn: self.address(&thread)?,
                item_id: allocated_item_id(),
                reasoning: false,
            };
            sink.send_wait(
                address
                    .clone()
                    .activity(ItemEvent::Started(ItemStart::AgentMessage(
                        AgentMessageStart {
                            classification: MessageClassification::Known(
                                AgentMessageRole::Response,
                            ),
                            text: text.clone(),
                        },
                    ))),
            )
            .await?;
            sink.send_wait(address.completion(text, MessageOutcome::Completed))
                .await?;
        }
        self.settlement = Some(TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
        });
        Ok(())
    }

    async fn interrupt_messages(
        &mut self,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        for (key, text) in self.message.interrupt_open(self.root_thread.as_deref()) {
            let address = self
                .message_address
                .get(&key)
                .expect("published Copilot message has an address")
                .clone();
            sink.send_wait(address.completion(text, MessageOutcome::Interrupted))
                .await?;
        }
        Ok(())
    }

    async fn interrupt_reasoning(
        &mut self,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        for (key, text) in self.reasoning.interrupt_open(self.root_thread.as_deref()) {
            let address = self
                .reasoning_address
                .get(&key)
                .expect("published Copilot reasoning has an address")
                .clone();
            sink.send_wait(address.completion(text, MessageOutcome::Interrupted))
                .await?;
        }
        Ok(())
    }

    /// Interrupt unfinished content without inventing a native turn outcome.
    pub(crate) async fn interrupt_content(
        &mut self,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        self.interrupt_messages(sink).await?;
        self.interrupt_reasoning(sink).await?;
        for tool in self.tool.values_mut().filter(|tool| {
            !tool.finished && tool.address.turn.thread_id == self.scope.thread_id.clone()
        }) {
            sink.send_wait(
                tool.address
                    .clone()
                    .activity(tool_completion(tool.kind, ToolOutcome::Interrupted)),
            )
            .await?;
            tool.finished = true;
        }
        Ok(())
    }

    /// Close native foreground content before callback collection can delay its deadlines.
    pub(crate) async fn finish_native(
        &mut self,
        outcome: TurnOutcome,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        if self.settlement.is_some_and(|retained| retained != outcome) {
            return Err(Self::protocol(
                "Copilot collected outcome conflicts with retained completion",
            ));
        }
        match outcome {
            TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
            } => self.finish_success(sink).await?,
            TurnOutcome::Completed {
                stop_reason:
                    forge_provider_api::turn::TurnCompletionReason::TokenLimit
                    | forge_provider_api::turn::TurnCompletionReason::RequestLimit
                    | forge_provider_api::turn::TurnCompletionReason::Refusal,
            } => {
                return Err(Self::protocol(
                    "Copilot did not establish this completion reason",
                ));
            }
            TurnOutcome::Unknown | TurnOutcome::Interrupted | TurnOutcome::Failed { .. } => {
                self.finish_failure(outcome, sink).await?
            }
        }
        if let Some(root) = self
            .root_thread
            .as_ref()
            .and_then(|thread| self.turn.get_mut(thread))
        {
            root.settled = true;
        }
        Ok(())
    }

    pub async fn finish_failure(
        &mut self,
        outcome: TurnOutcome,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        if self.settlement
            == Some(TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
            })
        {
            return Err(Self::protocol(
                "completed Copilot invocation cannot change its outcome",
            ));
        }
        self.settlement = Some(outcome);
        self.interrupt_content(sink).await?;
        Ok(())
    }
}

/// Retain the native lease and independent content reducer through terminal evidence.
struct NativeChild {
    launch: String,
    interaction: Option<String>,
    role: String,
    configured: Option<copilot_sdk::session_events::SubagentConfiguredData>,
    call: String,
    agent: forge_provider_runtime::agent::ObservedAgent,
    decoder: CopilotEventDecoder,
    output: forge_provider_api::completion::ProviderCompletion,
}

impl NativeChild {
    async fn recover_messages<F>(
        &mut self,
        actor: &str,
        terminal: &str,
        read: impl FnMut(copilot_sdk::rpc::EventLogReadRequest) -> F,
    ) -> Result<(), ProviderError>
    where
        F: Future<Output = Option<copilot_sdk::types::EventsReadResultWithMetadata>> + Send,
    {
        if let Some(snapshot) = self.reply_snapshot(actor, terminal, read).await {
            self.decoder.message(&snapshot, actor, self.agent.writer()).await?;
        }
        Ok(())
    }

    /// Read only the current launch's durable snapshots. SDK pages are chronological
    /// even in reverse reads. Do not publish anything before proving both boundaries.
    async fn reply_snapshot<F>(
        &self,
        actor: &str,
        terminal: &str,
        mut read: impl FnMut(copilot_sdk::rpc::EventLogReadRequest) -> F,
    ) -> Option<SessionEvent>
    where
        F: Future<Output = Option<copilot_sdk::types::EventsReadResultWithMetadata>> + Send,
    {
        use copilot_sdk::rpc::{EventLogReadRequest, EventsCursorStatus, EventsReadDirection};
        #[derive(serde::Deserialize)]
        #[serde(rename_all = "camelCase")]
        struct Reply<'a> {
            message_id: &'a str,
            content: &'a str,
            phase: Option<&'a str>,
            // A tool request means the text is a preamble. Never replay its arguments.
            tool_requests: Option<Vec<serde::de::IgnoredAny>>,
        }
        let mut cursor = None;
        let mut seen = HashSet::new();
        let mut snapshot: Option<SessionEvent> = None;
        let mut ended = false;
        loop {
            let page = read(EventLogReadRequest {
                agent_ids: Some(vec![actor.to_owned()]),
                direction: Some(EventsReadDirection::Backward),
                include_ephemeral: Some(false),
                wait_ms: Some(0),
                cursor,
                ..Default::default()
            }).await?;
            if page.cursor_status != EventsCursorStatus::Ok {
                return None;
            }
            for entry in page.events.into_iter().rev() {
                let event = entry.event;
                if event.agent_id.as_deref() != Some(actor) || entry.checkpoint == Some(true)
                    || event.ephemeral == Some(true) || event.id.trim().is_empty()
                {
                    continue;
                }
                let identity: Identity = fields(&event.data);
                match event.event_type.as_str() {
                    "subagent.completed" if event.id == terminal
                        && identity.tool_call_id == Some(self.call.as_str()) && !ended => ended = true,
                    "subagent.started" if event.id == self.launch
                        && identity.tool_call_id == Some(self.call.as_str()) && ended => {
                        return snapshot;
                    }
                    "subagent.started" | "subagent.completed" | "subagent.failed" => return None,
                    "assistant.message" if ended => {
                        let reply: Reply<'_> = serde::Deserialize::deserialize(&event.data).ok()?;
                        if let Some(previous) = &snapshot {
                            if fields::<Identity>(&previous.data).message_id == Some(reply.message_id) {
                                return None;
                            }
                            continue;
                        }
                        if reply.content.trim().is_empty()
                            || reply.tool_requests.is_some_and(|tools| !tools.is_empty())
                            || !self.decoder.message.can_recover(
                                actor, reply.message_id, CopilotPhaseMetadata::parse(reply.phase),
                            )
                        {
                            return None;
                        }
                        snapshot = Some(event);
                    }
                    _ => {}
                }
            }
            if !page.has_more || !seen.insert(page.cursor.clone()) {
                return None;
            }
            cursor = Some(page.cursor);
        }
    }
}

fn model_call_id(event: &SessionEvent) -> Result<Option<ModelCallId>, IdentityError> {
    fields::<CallIdentity>(&event.data)
        .api_call_id
        .map(|row| row.0.ok_or(IdentityError))
        .transpose()
}

fn call_measurements(usage: Usage) -> (forge_provider_api::usage::TokenUsage, Option<u64>, bool) {
    let measurements = [
        usage.input_tokens,
        usage.cache_read_tokens,
        usage.reasoning_tokens,
        usage.output_tokens,
        usage.duration,
    ];
    let malformed = measurements.iter().flatten().any(|row| row.0.is_none());
    let [input, cached_input, reasoning, output, duration] =
        measurements.map(|row| row.and_then(|row| row.0));
    let bad_cache = cached_input.zip(input).is_some_and(|(cached, input)| cached > input);
    let bad_reasoning = reasoning.zip(output)
        .is_some_and(|(reasoning, output)| reasoning > output);
    let counts = forge_provider_api::usage::TokenUsage {
        input,
        cached_input: cached_input.filter(|_| !bad_cache),
        reasoning: reasoning.filter(|_| !bad_reasoning),
        output,
    };
    (counts, duration, malformed || bad_cache || bad_reasoning)
}

/// Keep actor-scoped idles and parent-linked events out of root settlement.
pub(crate) fn child_event(event: &SessionEvent) -> bool {
    event.agent_id.is_some() || event.event_type.starts_with("subagent.")
        || fields::<Identity>(&event.data).parent_tool_call_id.is_some()
}

/// Allocate an opaque normalized item identity independently of reused native IDs.
fn allocated_item_id() -> ItemId {
    ItemId::new(uuid::Uuid::new_v4().to_string()).expect("UUID always names a nonempty item")
}

/// Attribute metadata to the original normalized turn.
fn turn_activity(address: TurnAddress, event: TurnMetadataEvent) -> AdapterActivity {
    AdapterActivity::Turn {
        thread_id: address.thread_id,
        turn_id: address.turn_id,
        event,
    }
}

#[derive(Deserialize)]
#[serde(tag = "kind", rename_all = "snake_case", rename_all_fields = "camelCase")]
enum SandboxDecision<'a> {
    AccessDenied {
        tool_call_id: Option<&'a str>,
        control: &'a str,
        denial_class: &'a str,
        denied_resource: Option<&'a str>,
    },
    BypassDecided { outcome: &'a str },
    PermissiveRetryDecided { outcome: &'a str },
    PolicyResolved { outcome: &'a str },
    #[serde(other)]
    Other,
}

fn turn_status(event: &SessionEvent) -> Option<Option<SanitizedMessage>> {
    use copilot_sdk::session_events::{
        AssistantIntentData, PermissionRecoveryStatus, SessionPermissionRecoveryData,
    };
    let text = match event.event_type.as_str() {
        "assistant.intent" => fields::<AssistantIntentData>(&event.data).intent,
        "assistant.turn_retry" => "Retrying API request...".into(),
        "assistant.service_tier_wait" => "Waiting for service tier...".into(),
        "session.permission_recovery" => {
            let recovery: SessionPermissionRecoveryData = fields(&event.data);
            match recovery.status {
                PermissionRecoveryStatus::Recovering => "Recovering tool permissions...".into(),
                PermissionRecoveryStatus::AwaitingApproval => "Waiting for tool approval...".into(),
                PermissionRecoveryStatus::Resolved | PermissionRecoveryStatus::Blocked => {
                    return Some(None);
                }
                _ => return None,
            }
        }
        _ => return None,
    };
    SanitizedMessage::new(text).ok().map(Some)
}

/// Admit a native operation with a stable item type.
fn tool_start(kind: NativeToolKind, descriptor: ToolDescriptor) -> ItemEvent {
    ItemEvent::Started(match kind {
        NativeToolKind::Command => ItemStart::CommandExecution(descriptor),
        NativeToolKind::FileChange => ItemStart::FileChange(descriptor),
        NativeToolKind::ToolCall => ItemStart::ToolCall(descriptor),
    })
}

/// Complete the originally admitted operation type without inventing absent snapshots.
fn tool_completion(kind: NativeToolKind, outcome: ToolOutcome) -> ItemEvent {
    let completion = ToolCompletion {
        outcome,
        descriptor: None,
        output: None,
        changes: Default::default(),
    };
    ItemEvent::Completed(match kind {
        NativeToolKind::Command => ItemCompletion::CommandExecution(completion),
        NativeToolKind::FileChange => ItemCompletion::FileChange(completion),
        NativeToolKind::ToolCall => ItemCompletion::ToolCall(completion),
    })
}

/// Explain why the decoder's event dispatch does not apply a native notification.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum UnmappedDisposition {
    /// Another retained adapter observer consumes this notification from the same stream.
    OwnedElsewhere,
    /// The pinned SDK defines this notification as presentation, catalog, or configuration
    /// metadata that has no normalized provider event.
    NoNormalizedMeaning,
    /// The notification may carry content, lifecycle, or interaction evidence that the adapter
    /// does not map, so it is reported rather than discarded.
    Unsupported,
}

/// Classify Copilot SDK 1.0.26 notifications that the main decoder dispatch does not map.
///
/// The prompt driver owns idle, abort, todo changes, and turn-boundary evidence; the terminal
/// observer owns background inventory; the SDK handle and turn evidence own input ancestry; the
/// retraction request owns history truncation; and the permission callback owns permission
/// requests. Unknown types remain `Unsupported`.
fn unmapped_disposition(event_type: &str) -> UnmappedDisposition {
    match event_type {
        "session.todos_changed"
        | "session.background_tasks_changed"
        | "user.message"
        | "system.message"
        | "permission.requested"
        | "permission.completed"
        // The SDK tool handler owns host tool execution; these notifications only announce
        // its start and the result the handler already returned.
        | "external_tool.requested"
        | "external_tool.completed"
        // The retraction request that truncates history owns the removed range; this
        // notification only echoes the result that request already returned.
        | "session.snapshot_rewind"
        | "pending_messages.modified" => UnmappedDisposition::OwnedElsewhere,
        "session.start"
        | "system.notification"
        | "session.resume"
        | "session.title_changed"
        | "session.model_change"
        | "session.mode_changed"
        | "session.mode_notice_delivered"
        | "session.plan_changed"
        | "session.tools_updated"
        | "session.skills_loaded"
        | "session.extensions_loaded"
        | "session.extensions.attachments_pushed"
        | "session.custom_agents_updated"
        | "session.mcp_servers_loaded"
        | "session.mcp_server_status_changed"
        | "session.mcp_server_tools_loaded"
        | "session.mcp_server_removed"
        | "session.mcp_server_needs_reconnect"
        | "session.workspace_file_changed"
        | "session.context_changed"
        | "session.usage_checkpoint"
        | "session.quota_observation"
        | "session.session_limits_changed"
        | "session.permissions_changed"
        | "session.managed_plugin_progress"
        | "session.managed_settings_resolved"
        | "session.remote_steerable_changed"
        | "session.auto_mode_resolved"
        | "session.usage_record"
        | "session.auto_tier_recommendation"
        | "session.indexed_search"
        | "session.completion_receipt"
        | "session.binary_asset"
        | "session.canvas.closed"
        | "session.canvas.opened"
        | "session.canvas.recorded"
        | "session.canvas.registry_changed"
        | "session.canvas.removed"
        | "session.canvas.unavailable"
        | "session.schedule_cancelled"
        | "session.schedule_created"
        | "session.schedule_rearmed"
        | "capabilities.changed"
        | "commands.changed"
        | "instruction.update"
        | "mcp.prompts.list_changed"
        | "mcp.resources.list_changed"
        | "mcp.tools.list_changed"
        | "mcp.headers_refresh_completed"
        | "mcp.oauth_completed"
        | "mcp.oauth_recovery_completed"
        | "hook.start"
        | "hook.progress"
        | "hook.end"
        | "skill.invoked"
        | "skill.invoked_ref"
        | "skill.context_delivered"
        | "skill.context_delivered_ref"
        | "tool_search.activated"
        | "subagent.selected"
        | "subagent.deselected"
        | "subagent.configured"
        | "ui.ephemeral_query"
        // The retained prompt owner settles on abort; a running turn's aborted idle follows it.
        | "abort"
        // An interrupted agent reports its terminal outcome through its aborted idle.
        | "agent.interrupted"
        // Prompt-cache accounting: the token counts it explains already arrive as usage.
        | "prompt_cache_break" => UnmappedDisposition::NoNormalizedMeaning,
        // `model.*` is the runtime's model-call telemetry; `assistant.*` and `session.error`
        // carry the same turns, content, usage, and failures that Forge normalizes.
        telemetry if telemetry.starts_with("model.") => UnmappedDisposition::NoNormalizedMeaning,
        _ => UnmappedDisposition::Unsupported,
    }
}

#[cfg(test)]
mod native_agent_replay_tests {
    use super::*;
    use forge_provider_api::{BindingId, InvocationScope};

    const CALL: &str = "call_search";

    /// Accept native call binding without a host callback.
    struct AcceptingCallbacks(Option<forge_provider_api::ProviderEventSink>);

    #[async_trait::async_trait]
    impl crate::provider::callbacks::NativeCallbackRouter for AcceptingCallbacks {
        async fn start_child(
            &self,
            scope: &InvocationScope,
            actor: &str,
            data: &copilot_sdk::session_events::SubagentStartedData,
            at: i64,
        ) -> Result<Option<forge_provider_runtime::agent::ObservedAgent>, ProviderError> {
            let Some(sink) = &self.0 else { return Ok(None) };
            forge_provider_runtime::agent::ObservedAgent::start(
                sink,
                scope,
                forge_provider_api::AgentId::new(actor).unwrap(),
                forge_provider_api::AgentDescription {
                    model: None,
                    reasoning_effort: None,
                    definition: forge_provider_api::AgentProfile::Known(data.agent_name.clone()),
                    nickname: None,
                    parent_agent_id: None,
                    delegation: None,
                    thread_id: None,
                    task: None,
                },
                at,
            ).await.map(Some)
        }
        async fn call_native(
            &self,
            _: &str,
            _: forge_provider_api::control::ToolCall,
        ) -> Result<forge_provider_api::control::ToolReply, ProviderError> {
            Ok(forge_provider_api::control::ToolReply::succeeded(
                String::new(),
            ))
        }
        async fn authorize_native(
            &self,
            _: &str,
            _: forge_provider_api::permissions::PermissionRequest,
        ) -> forge_provider_api::permissions::PermissionResponse {
            forge_provider_api::permissions::PermissionResponse::Cancelled
        }
        async fn before_tool_native(
            &self,
            _: crate::provider::callbacks::NativeToolIdentity<'_>,
        ) -> Result<(), ProviderError> {
            Ok(())
        }
        async fn bind_native_call(
            &self,
            _: &str,
            _: &InvocationScope,
        ) -> Result<(), ProviderError> {
            Ok(())
        }
        async fn release_native_call(&self, _: &str) {}
    }

    /// Build one native envelope with the identity, ancestry, and child scope Copilot records.
    fn native(
        id: &str,
        parent: &str,
        kind: &str,
        agent: Option<&str>,
        data: impl serde::Serialize,
    ) -> SessionEvent {
        crate::test_peer::event(
            id,
            Some(parent),
            agent,
            kind,
            "2026-11-19T16:54:46.860Z",
            data,
        )
    }

    #[tokio::test]
    async fn capture_failure_preserves_output_and_explains_missing_errors()
    -> crate::failure::Result<()> {
        let scope = InvocationScope::new(
            forge_provider_api::testing::root_thread("session"),
            "exchange",
        );
        let (owner, mut stream) =
            forge_provider_api::events::channel(BindingId::new("binding")?, scope.clone());
        let writer = owner.activity_writer();
        let mut decoder = CopilotEventDecoder::new(scope, ".".into());
        let mut output = forge_provider_api::completion::ProviderCompletion {
            provider_session_id: Some("native".try_into()?),
            ..Default::default()
        };
        let cause = "file/query.rs: declaration projection failed";
        let start = native(
            "start",
            "input",
            "assistant.turn_start",
            None,
            crate::test_peer::turn("0"),
        );
        decoder.decode(&start, &mut output, &writer).await?;
        for (call, body, message, expected) in [
            ("error-only", None, Some(cause), cause.to_owned()),
            (
                "both",
                Some("partial report"),
                Some(cause),
                format!("partial report\n{cause}"),
            ),
            ("duplicate", Some(cause), Some(cause), cause.to_owned()),
            ("no-reason", None, None, String::new()),
        ] {
            let request = crate::fixture::tool(
                call,
                "plan_capture_file",
                Some(crate::fixture::path("file/query.rs")),
            );
            decoder.request_tool("native", request, &writer).await?;
            let event = native(
                call,
                "start",
                "tool.execution_complete",
                None,
                crate::fixture::failed(call, "execution", message, Some(body)),
            );
            decoder.decode(&event, &mut output, &writer).await?;
            let mut text = String::new();
            let mut failure = None;
            while let Some(update) = stream.try_next()? {
                let forge_provider_api::ProviderEvent::Item { event, .. } = update.event else {
                    continue;
                };
                match event {
                    ItemEvent::Tool {
                        event: ToolItemEvent::Output(update),
                    } => match update {
                        TextUpdate::Replace(body) => text = body,
                        TextUpdate::Append(body) => text.push_str(&body),
                    },
                    ItemEvent::Completed(ItemCompletion::ToolCall(ToolCompletion {
                        outcome: ToolOutcome::Failed { diagnostic },
                        ..
                    })) => failure = Some(diagnostic),
                    _ => {}
                }
            }
            assert_eq!(text, expected, "{call}");
            let diagnostic = failure.expect("the tool must remain failed");
            assert_eq!(
                diagnostic
                    .message
                    .as_str()
                    .contains("without an error message"),
                message.is_none(),
                "{call}",
            );
        }
        Ok(())
    }

    #[tokio::test]
    async fn descriptor_updates_publish_normalized_arguments_once() -> crate::failure::Result<()> {
        let scope = InvocationScope::new(
            forge_provider_api::testing::root_thread("session"),
            "exchange",
        );
        let (owner, mut stream) =
            forge_provider_api::events::channel(BindingId::new("binding").unwrap(), scope.clone());
        let writer = owner.activity_writer();
        let mut decoder = CopilotEventDecoder::new(scope, ".".into());
        let mut output = forge_provider_api::completion::ProviderCompletion {
            provider_session_id: Some("native".try_into()?),
            ..Default::default()
        };
        let start = native(
            "root-start",
            "input",
            "assistant.turn_start",
            None,
            crate::test_peer::turn("0"),
        );
        decoder.decode(&start, &mut output, &writer).await?;
        while stream.try_next()?.is_some() {}

        let request = crate::fixture::tool(CALL, "custom_tool", None::<()>);
        decoder.request_tool("native", request, &writer).await?;
        let started = stream.try_next()?.expect("tool start");
        let forge_provider_api::ProviderEvent::Item {
            item_id,
            event: ItemEvent::Started(ItemStart::ToolCall(before)),
            ..
        } = started.event
        else {
            panic!("expected tool start");
        };
        assert!(before.arguments.value().is_null());

        let request = || {
            crate::fixture::tool(
                CALL,
                "custom_tool",
                Some(serde_json::to_string(&crate::fixture::query("new")).unwrap()),
            )
        };
        decoder.request_tool("native", request(), &writer).await?;
        let updated = stream.try_next()?.expect("descriptor update");
        let forge_provider_api::ProviderEvent::Item {
            item_id: updated_item,
            event:
                ItemEvent::Tool {
                    event: ToolItemEvent::DescriptorUpdated(descriptor),
                },
            ..
        } = updated.event
        else {
            panic!("expected descriptor update");
        };
        assert_eq!(updated_item, item_id);
        assert_eq!(
            descriptor.arguments.value(),
            &crate::test_peer::encode(crate::fixture::query("new"))
        );
        decoder.request_tool("native", request(), &writer).await?;
        assert!(stream.try_next()?.is_none());
        Ok(())
    }

    /// Preserve provider warning text and classify the final non-phased message in place.
    #[tokio::test]
    async fn warning_does_not_hide_unphased_answer() -> crate::failure::Result<()> {
        let scope = InvocationScope::new(forge_provider_api::testing::root_thread("loaf"), "order");
        let (owner, mut stream) =
            forge_provider_api::events::channel(BindingId::new("counter")?, scope.clone());
        let writer = owner.activity_writer();
        let mut decoder = CopilotEventDecoder::new(scope, ".".into());
        let mut output = forge_provider_api::completion::ProviderCompletion {
            provider_session_id: Some("bakery".try_into()?),
            ..Default::default()
        };
        for event in [
            native("open", "input", "assistant.turn_start", None, crate::test_peer::turn("0")),
            native("notice", "open", "session.warning", None,
                copilot_sdk::session_events::SessionWarningData {
                    message: "Ovens warming".into(), warning_type: "fixture".into(),
                    ..Default::default()
                }),
            native("answer", "notice", "assistant.message", None,
                crate::fixture::assistant("reply", "Bread is ready", &[])),
            native("done", "answer", "assistant.turn_end", None, crate::test_peer::turn("0")),
        ] {
            decoder.decode(&event, &mut output, &writer).await?;
        }
        decoder.finish_success(&writer).await?;
        let mut warnings = Vec::new();
        let mut messages = Vec::new();
        let mut answers = Vec::new();
        while let Some(envelope) = stream.try_next()? {
            match envelope.event {
                forge_provider_api::ProviderEvent::Provider {
                    event: forge_provider_api::ProviderConnectionEvent::Warning(warning),
                } => warnings.push(warning.message.as_str().to_owned()),
                forge_provider_api::ProviderEvent::Item {
                    item_id, event: ItemEvent::Started(ItemStart::AgentMessage(_)), ..
                } => messages.push(item_id),
                forge_provider_api::ProviderEvent::Item {
                    item_id, event: ItemEvent::Message {
                        event: MessageItemEvent::Classified(MessageClassification::Known(AgentMessageRole::Response)),
                    }, ..
                } => answers.push(item_id),
                _ => {}
            }
        }
        assert_eq!(warnings, ["Ovens warming"]);
        assert_eq!(messages.len(), 1);
        assert_eq!(answers, messages);
        Ok(())
    }

    /// Interleave a parent tool with a search agent's own turn and context event.
    fn search_subagent() -> Vec<SessionEvent> {
        use crate::{fixture, test_peer::turn};
        use copilot_sdk::session_events::{SessionUsageInfoData, SubagentCompletedData};
        let child = Some(CALL);
        vec![
            native(
                "root-start",
                "input",
                "assistant.turn_start",
                None,
                turn("0"),
            ),
            native(
                "root-request",
                "root-start",
                "assistant.message",
                None,
                fixture::assistant(
                    "root-message",
                    "",
                    &[("view", "call_view"), ("search_code_subagent", CALL)],
                ),
            ),
            native(
                "view-start",
                "root-request",
                "tool.execution_start",
                None,
                fixture::started("call_view", "view", Some(fixture::path("src/a.ts"))),
            ),
            native(
                "search-start",
                "view-start",
                "tool.execution_start",
                None,
                fixture::started(
                    CALL,
                    "search_code_subagent",
                    Some(fixture::query("placeholder")),
                ),
            ),
            native(
                "started",
                "search-start",
                "subagent.started",
                child,
                fixture::agent_start(CALL),
            ),
            native(
                "view-done",
                "started",
                "tool.execution_complete",
                None,
                fixture::completed("call_view", true),
            ),
            native(
                "child-prompt",
                "view-done",
                "user.message",
                child,
                fixture::user("Find placeholder code."),
            ),
            native(
                "child-start",
                "child-prompt",
                "assistant.turn_start",
                child,
                turn("0"),
            ),
            native(
                "child-context",
                "child-start",
                "session.usage_info",
                child,
                SessionUsageInfoData {
                    current_tokens: 4096,
                    token_limit: 128000,
                    ..Default::default()
                },
            ),
            native(
                "child-request",
                "child-context",
                "assistant.message",
                child,
                fixture::assistant("child-message", "", &[("grep", "call_grep")]),
            ),
            native(
                "grep-start",
                "child-request",
                "tool.execution_start",
                child,
                fixture::started("call_grep", "grep", None::<()>),
            ),
            native(
                "grep-done",
                "grep-start",
                "tool.execution_complete",
                child,
                fixture::completed("call_grep", true),
            ),
            native(
                "child-answer",
                "grep-done",
                "assistant.message",
                child,
                fixture::assistant("child-answer", "Placeholder findings.", &[]),
            ),
            native(
                "child-end",
                "child-answer",
                "assistant.turn_end",
                child,
                turn("0"),
            ),
            native(
                "completed",
                "child-end",
                "subagent.completed",
                child,
                SubagentCompletedData {
                    tool_call_id: CALL.into(),
                    agent_name: "search".into(),
                    agent_display_name: "Search".into(),
                    ..Default::default()
                },
            ),
            native(
                "search-done",
                "completed",
                "tool.execution_complete",
                None,
                fixture::completed(CALL, true),
            ),
        ]
    }

    /// Replay native envelopes through the decoder and collect published observations.
    async fn replay(
        events: impl IntoIterator<Item = SessionEvent>,
    ) -> crate::failure::Result<Vec<forge_provider_api::ProviderEvent>> {
        let scope = InvocationScope::new(
            forge_provider_api::testing::root_thread("session"),
            "exchange",
        );
        let (owner, mut stream) =
            forge_provider_api::events::channel(BindingId::new("binding").unwrap(), scope.clone());
        let writer = owner.activity_writer();
        let mut decoder = CopilotEventDecoder::new(scope, ".".into())
            .with_callbacks(std::sync::Arc::new(AcceptingCallbacks(None)));
        let mut output = forge_provider_api::completion::ProviderCompletion {
            provider_session_id: Some("native".try_into().unwrap()),
            ..Default::default()
        };
        for event in events {
            decoder
                .decode(&event, &mut output, &writer)
                .await
                .map_err(|error| {
                    crate::CopilotError::Rejected(format!(
                        "{} was refused: {error}",
                        event.event_type
                    ))
                })?;
        }
        let mut published = Vec::new();
        while let Some(envelope) = stream.try_next()? {
            published.push(envelope.event);
        }
        Ok(published)
    }

    /// A public foreground turn cannot observe which retired decoder claims an SDK event.
    /// Replaying the launch after collection must not open a second child transcript.
    #[tokio::test]
    async fn retained_child_recovers_task_linked_events_once() -> crate::failure::Result<()> {
        use copilot_sdk::session_events::{
            AssistantTurnStartData, SubagentCompletedData, SubagentStartedData,
        };
        let scope = InvocationScope::new(forge_provider_api::testing::root_thread("pier"), "survey");
        let child = scope.thread_id.child(&forge_provider_api::AgentId::new("gauge").unwrap()).unwrap();
        let (owner, mut stream) =
            forge_provider_api::events::channel(BindingId::new("harbour")?, scope.clone());
        let writer = owner.activity_writer();
        let mut decoder = CopilotEventDecoder::new(scope, ".".into())
            .with_callbacks(Arc::new(AcceptingCallbacks(Some(owner))));
        let mut output = forge_provider_api::completion::ProviderCompletion {
            provider_session_id: Some("buoy".try_into()?),
            ..Default::default()
        };
        let launch = native("launch", "request", "subagent.started", Some("gauge"),
            SubagentStartedData {
                tool_call_id: CALL.into(),
                agent_name: "tides".into(),
                interaction_id: Some("reading".into()),
                ..Default::default()
            });
        for event in [
            native("open", "input", "assistant.turn_start", None, crate::test_peer::turn("0")),
            native("request", "open", "tool.execution_start", None,
                crate::fixture::started(CALL, "task", None::<()>)),
            launch.clone(),
        ] {
            decoder.decode(&event, &mut output, &writer).await?;
        }
        let turn = |actor, call: &str| native("measure", "launch", "assistant.turn_start", actor,
            AssistantTurnStartData {
                parent_tool_call_id: Some(call.into()),
                turn_id: "0".into(),
                ..Default::default()
            });
        let terminal = |interaction: &str| native("done", "reply", "subagent.completed", None,
            SubagentCompletedData {
                tool_call_id: CALL.into(),
                interaction_id: Some(interaction.into()),
                agent_name: "tides".into(),
                ..Default::default()
            });
        assert!(!decoder.owns_event(&turn(Some("gauge"), "unrelated")));
        assert!(!decoder.owns_event(&turn(Some("other"), CALL)));
        assert!(!decoder.owns_event(&terminal("unrelated")));
        for event in [
            turn(None, CALL),
            native("fragment", "measure", "assistant.message_delta", Some("gauge"),
                copilot_sdk::session_events::AssistantMessageDeltaData {
                    message_id: "reading".into(),
                    delta_content: "High".into(),
                    ..Default::default()
                }),
        ] {
            assert!(decoder.owns_event(&event));
            decoder.decode(&event, &mut output, &writer).await?;
        }
        let page = |events: Vec<SessionEvent>, more| copilot_sdk::types::EventsReadResultWithMetadata {
            cursor: "older".into(),
            cursor_status: copilot_sdk::rpc::EventsCursorStatus::Ok,
            events: events.into_iter().map(|event| copilot_sdk::types::SessionEventWithMetadata {
                event, checkpoint: None,
            }).collect(),
            has_more: more,
        };
        let mut end = terminal("reading");
        end.agent_id = Some("gauge".into());
        let reply = |actor, text: &str| native("reply", "measure", "assistant.message", Some(actor),
            crate::fixture::assistant("reading", text, &[]));
        let retained = decoder.children.get_mut("gauge").unwrap();
        // Without the launch boundary even an identical message ID is insufficient.
        retained.recover_messages("gauge", "done", |_| async {
            Some(page(vec![reply("gauge", "Unrelated"), end.clone()], false))
        }).await?;
        let (launch_ref, end_ref) = (&launch, &end);
        retained.recover_messages("gauge", "done", |request: copilot_sdk::rpc::EventLogReadRequest| async move {
            assert_eq!(request.agent_ids.unwrap(), ["gauge"]);
            assert_eq!(request.direction, Some(copilot_sdk::rpc::EventsReadDirection::Backward));
            assert_eq!(request.include_ephemeral, Some(false));
            Some(if request.cursor.is_none() {
                page(vec![reply("other", "Wrong tide"), reply("gauge", "High tide"), end_ref.clone()], true)
            } else {
                assert_eq!(request.cursor.as_deref(), Some("older"));
                page(vec![launch_ref.clone()], false)
            })
        }).await?;
        let mut missing = launch.clone();
        missing.id.clear();
        decoder.decode(&missing, &mut output, &writer).await?;
        for event in [terminal("reading"), launch, terminal("reading"), terminal("changed")] {
            assert!(decoder.owns_event(&event));
            decoder.decode(&event, &mut output, &writer).await?;
        }
        let mut replies = Vec::new();
        let mut lifecycle = 0;
        let mut warnings = Vec::new();
        while let Some(envelope) = stream.try_next()? {
            match envelope.event {
                forge_provider_api::ProviderEvent::Provider {
                    event: forge_provider_api::ProviderConnectionEvent::Warning(warning), ..
                } => warnings.push(warning.message.as_str().to_owned()),
                forge_provider_api::ProviderEvent::Item {
                    thread_id, event: ItemEvent::Completed(ItemCompletion::AgentMessage(message)), ..
                } => {
                    assert_eq!(thread_id, child);
                    replies.push(message.text.to_string());
                }
                forge_provider_api::ProviderEvent::Agent { .. } => lifecycle += 1,
                _ => {}
            }
        }
        assert_eq!(replies, ["High tide"]);
        assert!(warnings.iter().any(|text| text.contains("omitted the child lifecycle event ID")));
        assert!(warnings.iter().any(|text| text.contains("replay changed a child lifecycle event")));
        assert_eq!(lifecycle, 2);
        Ok(())
    }

    #[tokio::test]
    async fn native_child_events_do_not_enter_the_root_stream() -> crate::failure::Result<()> {
        let published = replay(search_subagent()).await?;
        assert!(
            !published
                .iter()
                .any(|event| matches!(event, forge_provider_api::ProviderEvent::Agent { .. }))
        );
        assert!(
            published
                .iter()
                .any(|event| matches!(event, forge_provider_api::ProviderEvent::Item { .. }))
        );
        assert!(!published.iter().any(|event| matches!(
            event,
            forge_provider_api::ProviderEvent::Thread {
                event: forge_provider_api::ThreadEvent::ContextUsage(_),
                ..
            }
        )));
        Ok(())
    }

    /// The session's compaction monitor is the only publisher of root-thread compaction.
    ///
    /// An idle `/compact` reached both the monitor and the decoder that a finished turn leaves
    /// retained. The monitor published the attempt under its host identity and the decoder
    /// published it again under the native event identity, so the transcript drew two
    /// `Context compacted` rows for one compaction.
    #[tokio::test]
    async fn root_compaction_notifications_are_left_to_the_compaction_monitor()
    -> crate::failure::Result<()> {
        let published = replay([
            native(
                "compaction-start",
                "idle",
                "session.compaction_start",
                None,
                crate::test_peer::compaction_start(),
            ),
            native(
                "compaction-complete",
                "compaction-start",
                "session.compaction_complete",
                None,
                crate::test_peer::compaction_complete(),
            ),
        ])
        .await?;
        let compactions = published
            .iter()
            .filter(|event| {
                matches!(
                    event,
                    forge_provider_api::ProviderEvent::Thread {
                        event: ThreadEvent::CompactionUpdated { .. },
                        ..
                    }
                )
            })
            .count();
        assert_eq!(compactions, 0, "{published:?}");
        Ok(())
    }
}
