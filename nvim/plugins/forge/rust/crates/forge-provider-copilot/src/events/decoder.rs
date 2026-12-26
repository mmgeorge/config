mod child;
use child::NativeChild;
mod tools;
use tools::{ToolContext, ToolEvents};

use forge_provider_runtime::error::LockUnpoisoned;
use std::collections::{HashMap, HashSet};
use std::sync::Arc;

use crate::transport::wire::{Identity, Row, Text, ToolRequest, Usage, fields};
use copilot_sdk::SessionEvent;
use serde::Deserialize;
use sha2::{Digest, Sha256};
use std::hash::{Hash, Hasher};

use forge_provider_api::identity::{IdentityError, ModelCallId, UsageReportId};
use forge_provider_api::model::ModelId;
use forge_provider_api::turn::TurnOutcome;
use forge_provider_api::{
    AdapterActivity, AdapterActivityWriter, AgentMessageRole, AgentMessageStart, FinishedItem,
    InvocationScope, ItemEvent, ItemId, ItemStart, MessageClassification, MessageItemEvent,
    MessageOutcome, MessageSnapshot, ProviderError, ProviderErrorKind, ProviderSessionId,
    ReasoningKind, ReasoningStart, SanitizedMessage, TextUpdate, ThreadEvent, ToolItemEvent,
    TurnAddress, TurnMetadataEvent,
};

use crate::events::message_state::{CopilotMessageStore, CopilotPhase, CopilotPhaseMetadata};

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
    fn finished_message(&self, text: Arc<String>, outcome: MessageOutcome) -> AdapterActivity {
        let snapshot = MessageSnapshot { text, outcome };
        self.activity(ItemEvent::Completed(if self.reasoning {
            FinishedItem::Reasoning(snapshot)
        } else {
            FinishedItem::AgentMessage(snapshot)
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

pub(crate) struct CopilotEventDecoder {
    history: std::sync::Weak<copilot_sdk::session::Session>,
    child_models: crate::agent_settings::ChildModelEvidence,
    children: HashMap<String, NativeChild>,
    scope: InvocationScope,
    // The SDK session ID for root events or native agent ID for child events.
    native_source_id: ProviderSessionId,
    workspace: String,
    spill_directory: Option<std::sync::Arc<crate::file_change::SpillDirectory>>,
    started_source: Option<String>,
    turn: HashMap<String, NativeTurn>,
    message: CopilotMessageStore,
    unphased_answer: Option<ItemAddress>,
    reasoning: CopilotMessageStore,
    message_address: HashMap<(String, String), ItemAddress>,
    reasoning_address: HashMap<(String, String), ItemAddress>,
    tools: ToolEvents,
    event_digests: HashMap<String, ReplayDigest>,
    pending_todos: bool,
    settlement: Option<TurnOutcome>,
    pending_model: HashMap<String, ModelId>,
    callbacks: Option<std::sync::Arc<crate::provider::callbacks::CallbackRouter>>,
    reported_event_types: ReportedEventTypes,
    instructions:
        std::sync::Arc<std::sync::Mutex<forge_provider_runtime::instructions::InstructionTracker>>,
}

impl CopilotEventDecoder {
    /// Create a decoder for one native thread.
    pub(crate) fn new(
        scope: InvocationScope,
        native_source_id: ProviderSessionId,
        workspace: String,
    ) -> Self {
        Self {
            history: std::sync::Weak::new(),
            children: HashMap::new(),
            child_models: Default::default(),
            scope,
            native_source_id,
            workspace,
            spill_directory: None,
            started_source: None,
            turn: HashMap::new(),
            message: Default::default(),
            unphased_answer: None,
            reasoning: Default::default(),
            message_address: HashMap::new(),
            reasoning_address: HashMap::new(),
            tools: ToolEvents::default(),
            event_digests: HashMap::new(),
            pending_todos: false,
            settlement: None,
            pending_model: HashMap::new(),
            callbacks: None,
            reported_event_types: Default::default(),
            instructions: Default::default(),
        }
    }

    /// Retired decoders cannot keep their SDK session alive for history reads.
    pub(crate) fn with_history(
        mut self,
        session: std::sync::Weak<copilot_sdk::session::Session>,
    ) -> Self {
        self.history = session;
        self
    }

    /// Record child model use against the settings revision admitted for this turn.
    pub(crate) fn with_child_model_evidence(
        mut self,
        child_models: crate::agent_settings::ChildModelEvidence,
    ) -> Self {
        self.child_models = child_models;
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

    /// Keep exact callback routing alive with the retained decoder after the turn finishes.
    pub(crate) fn with_callbacks(
        mut self,
        callbacks: std::sync::Arc<crate::provider::callbacks::CallbackRouter>,
    ) -> Self {
        self.callbacks = Some(callbacks);
        self
    }

    /// Get exact native tool ownership after its item event is sent.
    pub(crate) fn callback_address(&self, event: &SessionEvent) -> Option<TurnAddress> {
        if !self.event_digests.contains_key(&event.id) {
            return None;
        }
        let call_id = fields::<Identity>(&event.data).tool_call_id?;
        self.tools.callback_address(call_id, &self.scope)
    }

    /// Match late events only against native identities already owned by this invocation.
    pub(crate) fn owns_event(&self, event: &SessionEvent) -> bool {
        if self.event_digests.contains_key(&event.id) {
            return true;
        }
        if child_event(event) {
            return if event.event_type == "subagent.started" {
                event.agent_id.is_some()
                    && fields::<Identity>(&event.data)
                        .tool_call_id
                        .is_some_and(|id| self.tools.has_call(id))
            } else {
                self.child_actor(event).is_some()
            };
        }
        let Some(thread) = self.started_source.as_ref() else {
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
            && self.tools.address(thread, id).is_some()
        {
            return true;
        }
        // Native background wakeups may reuse turnId; it cannot distinguish old output here.
        false
    }

    pub(crate) fn root_address(&self) -> Option<TurnAddress> {
        self.started_source
            .as_ref()
            .and_then(|thread| self.turn.get(thread))
            .map(|turn| turn.address.clone())
    }

    fn protocol(_message: impl Into<String>) -> ProviderError {
        ProviderError::from(
            forge_provider_api::error::ProviderOperationError::new(
                forge_provider_api::error::ProviderOperation::TurnStart,
                forge_provider_api::error::ProviderErrorKind::Protocol,
            )
            .at_phase(
                forge_provider_api::ProviderPhase::ReadingResult,
                forge_provider_api::FailureDisposition::Uncertain,
            ),
        )
    }

    fn address(&self, source: &str) -> Result<TurnAddress, ProviderError> {
        turn_address(&self.turn, source)
    }

    fn tools_for_source<'a>(
        &'a mut self,
        source: &'a str,
    ) -> (&'a mut ToolEvents, ToolContext<'a>) {
        let context = ToolContext {
            source,
            turns: &self.turn,
            settled_root: self.settlement.and(self.started_source.as_deref()),
            invocation_settled: self.settlement.is_some(),
            workspace: &self.workspace,
            spill_directory: self.spill_directory.as_deref(),
            callbacks: self.callbacks.as_deref(),
            instructions: &self.instructions,
        };
        (&mut self.tools, context)
    }

    /// Publish the point where Copilot consumed accepted steering input inside the running turn.
    ///
    /// Copilot can hold steering until the current model call ends, so the input's acknowledgement
    /// is not where the model read it. Only input consumed after the root turn started is
    /// published; the turn's own prompt precedes that start and is already the exchange prompt.
    pub(crate) async fn consumed_input(
        &mut self,
        event: &SessionEvent,
        submission_id: forge_provider_api::SubmissionId,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        let Some(thread) = self.started_source.clone() else {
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
                kind: forge_provider_api::ProviderWarningKind::NativeNotice {
                    category: ProviderErrorKind::Protocol,
                },
                severity: forge_provider_api::ProviderNoticeSeverity::Warning,
                message: SanitizedMessage::new(detail).expect("static diagnostic is nonempty"),
            },
        ))
        .await?;
        Ok(())
    }

    async fn event_warning(sink: &AdapterActivityWriter, detail: &'static str) {
        if let Err(error) = Self::diagnostic(sink, detail).await {
            tracing::debug!(%error, "Could not deliver Copilot event warning");
        }
    }

    /// Normalize a fixture event at its local receipt boundary.
    #[cfg(test)]
    pub(crate) async fn decode(
        &mut self,
        event: &SessionEvent,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        self.decode_at(event, forge_provider_runtime::error::now_ms(), sink)
            .await
    }

    /// Normalize one native event with its original SDK receipt timestamp.
    pub(crate) async fn decode_at(
        &mut self,
        event: &SessionEvent,
        received_at_ms: i64,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        if child_event(event) {
            return self.decode_child(event, received_at_ms, sink).await;
        }
        self.decode_addressed(event, received_at_ms, sink).await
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
        let terminal = matches!(
            event.event_type.as_str(),
            "subagent.completed" | "subagent.failed"
        );
        let (actor, child) = if let Some(actor) = &event.agent_id {
            self.children.get_key_value(actor)?
        } else {
            let parent = if terminal {
                link.tool_call_id?
            } else {
                link.parent_tool_call_id?
            };
            let mut matches = self
                .children
                .iter()
                .filter(|(_, child)| child.call == parent);
            let found = matches.next()?;
            if matches.next().is_some() {
                return None;
            }
            found
        };
        if link.parent_tool_call_id.is_some_and(|id| id != child.call)
            || (terminal
                && (link.tool_call_id != Some(child.call.as_str())
                    || link
                        .interaction_id
                        .zip(child.interaction.as_deref())
                        .is_some_and(|(a, b)| a != b)))
        {
            return None;
        }
        Some(actor)
    }

    /// Link child activity to a native launch and retain its actor on tool callbacks.
    async fn decode_child(
        &mut self,
        event: &SessionEvent,
        at: i64,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        use copilot_sdk::session_events::{SubagentCompletedData, SubagentStartedData};
        let Some(callbacks) = &self.callbacks else {
            return Ok(());
        };
        let lifecycle = matches!(
            event.event_type.as_str(),
            "subagent.started" | "subagent.completed" | "subagent.failed"
        );
        if lifecycle {
            if event.id.trim().is_empty() {
                return Self::diagnostic(
                    sink,
                    "Copilot omitted the child lifecycle event ID. Skipped the event.",
                )
                .await;
            }
            if let Some(previous) = self.event_digests.get(&event.id) {
                if previous != &ReplayDigest::event(event) {
                    return Self::diagnostic(
                        sink,
                        "Copilot replay changed a child lifecycle event. Kept the original event.",
                    )
                    .await;
                }
                return Ok(());
            }
        }
        if event.event_type == "subagent.started" {
            let Some(actor) = event.agent_id.as_deref().filter(|id| !id.trim().is_empty()) else {
                return Self::diagnostic(
                    sink,
                    "Copilot subagent.started omitted the agent ID. Skipped the launch.",
                )
                .await;
            };
            let data: SubagentStartedData = fields(&event.data);
            if self.children.contains_key(actor) {
                return Self::diagnostic(
                    sink,
                    "Copilot reused an active child agent ID. Kept the original launch.",
                )
                .await;
            }
            if data.tool_call_id.trim().is_empty() || !self.tools.has_call(&data.tool_call_id) {
                return Self::diagnostic(
                    sink,
                    "Copilot subagent.started had no matching tool call. Skipped the launch.",
                )
                .await;
            }
            let Some(agent) = callbacks.start_child(&self.scope, actor, &data, at).await? else {
                return Ok(());
            };
            let native_source_id = ProviderSessionId::try_from(actor)
                .map_err(|_| Self::protocol("invalid Copilot actor"))?;
            let mut decoder = Self::new(
                agent.address().scope.clone(),
                native_source_id,
                self.workspace.clone(),
            );
            decoder.spill_directory.clone_from(&self.spill_directory);
            self.event_digests
                .insert(event.id.clone(), ReplayDigest::event(event));
            self.children.insert(
                actor.to_owned(),
                NativeChild {
                    launch: event.id.clone(),
                    interaction: data.interaction_id,
                    role: data
                        .agent_type
                        .filter(|name| !name.is_empty())
                        .unwrap_or(data.agent_name),
                    configured: None,
                    call: data.tool_call_id,
                    agent,
                    decoder,
                },
            );
            return Ok(());
        }
        let Some(actor) = self.child_actor(event).map(str::to_owned) else {
            return Ok(());
        };
        let actor = actor.as_str();
        let child = self.children.get_mut(actor).expect("matched actor");
        let outcome = match event.event_type.as_str() {
            "subagent.configured" => {
                let data: copilot_sdk::session_events::SubagentConfiguredData = fields(&event.data);
                child
                    .decoder
                    .decode_addressed(event, at, child.agent.writer())
                    .await?;
                child.configured = Some(data);
                return Ok(());
            }
            "subagent.completed" => {
                let Ok(data) =
                    <SubagentCompletedData as serde::Deserialize>::deserialize(&event.data)
                else {
                    return Ok(());
                };
                // A task argument is only a request. Copilot identifies the actual
                // inference model separately and can override the configured choice.
                if let Some(model) = data.first_dispatched_model.or(data.model) {
                    let effort = child
                        .configured
                        .take()
                        .filter(|settings| settings.model == model)
                        .and_then(|settings| settings.reasoning_effort);
                    child.agent.confirm_model(&model, effort.as_deref());
                    self.child_models.record(&child.role, model, effort);
                }
                if data.cancelled == Some(true) {
                    TurnOutcome::Interrupted
                } else {
                    TurnOutcome::Completed {
                        stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
                    }
                }
            }
            "subagent.failed" => TurnOutcome::Failed {
                error: forge_provider_api::ProviderOperationError::new(
                    forge_provider_api::ProviderOperation::TurnStart,
                    ProviderErrorKind::Unknown,
                ),
                retry: forge_provider_api::turn::RetryDecision::NotAllowed,
            },
            "assistant.idle" | "session.idle" | "user.message" | "session.todos_changed" => {
                return Ok(());
            }
            _ => {
                child
                    .decoder
                    .decode_addressed(event, at, child.agent.writer())
                    .await?;
                if let Some(call) = fields::<Identity>(&event.data).tool_call_id {
                    match event.event_type.as_str() {
                        "tool.execution_start" => callbacks.bind_child_call(actor, call).await?,
                        "tool.execution_complete" => {
                            callbacks.release_owned_native_call(call, &self.scope).await
                        }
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
                child
                    .recover_messages(
                        actor,
                        &event.id,
                        |request: copilot_sdk::rpc::EventLogReadRequest| async move {
                            crate::transport::request::typed(
                                "session.eventLog.read",
                                session.rpc().event_log().read(request),
                            )
                            .await
                            .ok()
                        },
                    )
                    .await?;
            }
            // An observed task completion cannot certify missing message text.
            // Keep unmatched fragments partial without failing the parent's turn.
            child
                .decoder
                .interrupt_messages(child.agent.writer())
                .await?;
        }
        child
            .decoder
            .finish_native(outcome, child.agent.writer())
            .await?;
        let result =
            forge_provider_api::TurnResult::new(outcome, at, None, Vec::new(), Vec::new(), None)
                .map_err(|_| Self::protocol("invalid child completion"))?;
        callbacks.end_child(actor).await;
        let child = self.children.remove(actor).expect("matched actor");
        self.event_digests
            .insert(event.id.clone(), ReplayDigest::event(event));
        child.agent.collected(result, at).await
    }

    /// Apply a single event to the decoder that owns its thread.
    async fn decode_addressed(
        &mut self,
        event: &SessionEvent,
        received_at_ms: i64,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        let snapshot = ReplayDigest::event(event);
        if let Some(previous) = self.event_digests.get(&event.id) {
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
            self.event_digests.insert(event.id.clone(), snapshot);
            return Ok(());
        }
        let thread = self.native_source_id.as_str().to_owned();
        match event.event_type.as_str() {
            "session.warning" => {
                let warning: copilot_sdk::session_events::SessionWarningData = fields(&event.data);
                let category = match warning.warning_type.as_str() {
                    "policy" => ProviderErrorKind::Policy,
                    "subscription" => ProviderErrorKind::Quota,
                    _ => ProviderErrorKind::Unknown,
                };
                if let Ok(message) = SanitizedMessage::new(warning.message) {
                    sink.send_wait(AdapterActivity::Warning(
                        forge_provider_api::ProviderWarning {
                            scope: forge_provider_api::WarningScope::Thread {
                                thread_id: sink.scope().thread_id().clone(),
                            },
                            kind: forge_provider_api::ProviderWarningKind::NativeNotice {
                                category,
                            },
                            severity: forge_provider_api::ProviderNoticeSeverity::Warning,
                            message,
                        },
                    ))
                    .await?;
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
                    && let Some(address) = self.tools.address(&thread, &tool_call_id)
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
                                        &address.turn,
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
                    self.started_source = Some(thread.clone());
                    let address = TurnAddress {
                        scope: self.scope.clone(),
                        thread_id: self.scope.thread_id.clone(),
                        turn_id: self.scope.turn_id.clone(),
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
                let completed_at_ms = *turn.completed_at_ms.get_or_insert(received_at_ms);
                let address = turn.address.clone();
                Self::publish_call_end(event, address, received_at_ms, completed_at_ms, sink)
                    .await?;
            }
            "assistant.message_start" | "assistant.message_delta" | "assistant.message" => {
                self.message(event, &thread, sink).await?;
                #[derive(Default, serde::Deserialize)]
                #[serde(rename_all = "camelCase")]
                struct Requests {
                    tool_requests: Option<Vec<Row<ToolRequest>>>,
                }
                if event.event_type == "assistant.message" {
                    let requests = fields::<Requests>(&event.data)
                        .tool_requests
                        .unwrap_or_default();
                    if !requests.is_empty() {
                        self.unphased_answer = None;
                    }
                    let (tools, context) = self.tools_for_source(&thread);
                    for request in requests {
                        tools
                            .request(&context, request.0.unwrap_or_default(), sink)
                            .await?;
                    }
                }
            }
            "assistant.reasoning_delta" | "assistant.reasoning" => {
                self.reasoning(event, &thread, sink).await?;
            }
            "assistant.tool_call_delta" => self.tools.input_delta(&thread, event, sink).await?,
            "tool.execution_start"
            | "tool.execution_progress"
            | "tool.execution_complete"
            | "tool.shell_output" => {
                if event.event_type == "tool.execution_start" {
                    self.unphased_answer = None;
                }
                let (tools, context) = self.tools_for_source(&thread);
                tools.apply(event, &context, sink).await?;
            }
            "assistant.intent"
            | "assistant.turn_retry"
            | "assistant.service_tier_wait"
            | "session.permission_recovery" => {
                if let Some(status) = turn_status(event) {
                    self.publish_status(&thread, status, sink).await?;
                }
            }
            "assistant.server_tool_progress" => {
                self.server_tool_progress(&thread, event, sink).await?;
            }
            "sandbox.decision" => self.tools.sandbox_decision(&thread, event, sink).await?,
            // Native progress and root idle are consumed by the retained prompt owner.
            "assistant.streaming_delta" | "assistant.idle" => {}
            "session.idle" => {}
            "session.usage_info" => {
                let snapshot: Usage = fields(&event.data);
                if let Some(usage) =
                    snapshot
                        .current_tokens
                        .zip(snapshot.token_limit)
                        .and_then(|(used, size)| {
                            forge_provider_api::context::ContextUsage::reported(used, size)
                        })
                {
                    sink.send_wait(AdapterActivity::Thread {
                        thread_id: self.scope.thread_id.clone(),
                        event: ThreadEvent::ContextUsage(usage),
                    })
                    .await?;
                } else {
                    Self::event_warning(sink, "Copilot sent an invalid context usage snapshot. Kept the last known usage.").await;
                }
            }
            "assistant.usage" => {
                self.publish_usage(event, &thread, received_at_ms, sink)
                    .await?;
            }
            "abort" => {}
            // `SessionIntake` publishes root compactions before any turn decodes them: only it can
            // correlate a manual request with its notifications.
            "session.compaction_start"
            | "session.compaction_summarized"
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
        self.publish_model(event, &thread, received_at_ms, sink)
            .await?;
        self.event_digests.insert(event.id.clone(), snapshot);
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
        received_at_ms: i64,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        #[derive(Default, Deserialize)]
        struct Model {
            model: Option<Row<ModelId>>,
        }
        if matches!(
            event.event_type.as_str(),
            "assistant.turn_start"
                | "subagent.configured"
                | "assistant.turn_end"
                | "assistant.turn_retry"
                | "assistant.usage"
        ) && let Some(model) = fields::<Model>(&event.data).model
        {
            if let Some(model) = model.0 {
                self.pending_model.insert(thread.to_owned(), model);
            } else {
                Self::event_warning(
                    sink,
                    "Copilot sent an invalid model identity. Kept the last known model.",
                )
                .await;
            }
        }
        let Some(turn) = self.turn.get_mut(thread) else {
            return Ok(());
        };
        if let Some(model_id) = self.pending_model.remove(thread)
            && turn.model.as_ref() != Some(&model_id)
        {
            turn.writer
                .send_wait(turn_activity(
                    turn.address.clone(),
                    TurnMetadataEvent::ModelResolved(forge_provider_api::ResolvedModel {
                        model_id: model_id.clone(),
                        confirmed_at_ms: received_at_ms,
                    }),
                ))
                .await?;
            turn.model = Some(model_id);
        }
        Ok(())
    }

    async fn publish_call_end(
        event: &SessionEvent,
        address: TurnAddress,
        received_at_ms: i64,
        completed_at_ms: i64,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        let Ok(model_call_id) = model_call_id(event) else {
            Self::event_warning(
                sink,
                "Copilot sent an invalid model-call identity. Skipped the timing report.",
            )
            .await;
            return Ok(());
        };
        let report_id = UsageReportId::new(format!("copilot:call-end:{}", event.id))
            .expect("call-end report has a nonempty prefix");
        let report = forge_provider_api::TurnUsageReport::interval(
            report_id,
            model_call_id,
            received_at_ms,
            None,
            Some(completed_at_ms),
        )
        .expect("call-end report has a completion timestamp");
        sink.send_wait(turn_activity(address, TurnMetadataEvent::Usage(report)))
            .await?;
        Ok(())
    }

    async fn publish_usage(
        &self,
        event: &SessionEvent,
        thread: &str,
        received_at_ms: i64,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        let Ok(model_call_id) = model_call_id(event) else {
            Self::event_warning(
                sink,
                "Copilot sent an invalid model-call identity. Skipped the usage report.",
            )
            .await;
            return Ok(());
        };
        let (usage, duration, invalid_measurement) = call_measurements(fields(&event.data));
        let report_id = UsageReportId::new(
            model_call_id
                .as_ref()
                .map_or(event.id.as_str(), ModelCallId::as_str),
        )
        .expect("native call or event has a validated identity");
        let Ok(report) = forge_provider_api::TurnUsageReport::call(
            report_id,
            model_call_id,
            received_at_ms,
            Some(usage),
            duration,
        ) else {
            Self::event_warning(
                sink,
                "Copilot sent an invalid usage report. Kept the last known usage.",
            )
            .await;
            return Ok(());
        };
        if invalid_measurement {
            Self::event_warning(
                sink,
                "Copilot sent invalid usage measurements. Kept the other measurements.",
            )
            .await;
        }
        let Some(turn) = self.turn.get(thread) else {
            Self::event_warning(
                sink,
                "Copilot sent usage before turn start. Skipped the report.",
            )
            .await;
            return Ok(());
        };
        sink.send_wait(turn_activity(
            turn.address.clone(),
            TurnMetadataEvent::Usage(report),
        ))
        .await?;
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
            && let Some(address) = self.tools.active_address(thread, id)
        {
            sink.send_wait(address.activity(ItemEvent::Tool {
                event: ToolItemEvent::Output(TextUpdate::Append(format!("{text}\n"))),
            }))
            .await?;
            return Ok(());
        }
        let status = (progress.status != "completed")
            .then(|| SanitizedMessage::new(text).expect("progress text is nonempty"));
        self.publish_status(thread, status, sink).await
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
                Self::event_warning(
                    sink,
                    "Copilot sent a malformed message fragment. Skipped the fragment.",
                )
                .await;
                return Ok(());
            };
            Some(text)
        } else if event.event_type == "assistant.message" {
            Some(
                body.content
                    .ok_or_else(|| Self::protocol("Copilot message omitted text content"))?,
            )
        } else {
            None
        };
        let phase = CopilotPhaseMetadata::parse(body.phase);
        if let CopilotPhaseMetadata::Unknown(_) = &phase {
            Self::event_warning(
                sink,
                "Copilot sent an unknown assistant message phase. Ignored the phase.",
            )
            .await;
        }
        let key = (thread.into(), id.into());
        if (self.settlement.is_some() && self.started_source.as_deref() == Some(thread)
            || self.turn.get(thread).is_some_and(|turn| turn.settled))
            && !self.message_address.contains_key(&key)
        {
            return Err(Self::protocol("new turn message follows native completion"));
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
            .update(thread, id, phase, event.agent_id.is_none())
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
                && !text.trim().is_empty())
            .then(|| address.clone());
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
            sink.send_wait(
                address.finished_message(message.text.clone(), MessageOutcome::Completed),
            )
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
        let Some(text) = (if complete {
            body.content
        } else {
            body.delta_content
        }) else {
            Self::event_warning(
                sink,
                "Copilot sent malformed reasoning text. Skipped the observation.",
            )
            .await;
            return Ok(());
        };
        let key = (thread.into(), id.into());
        if (self.settlement.is_some() && self.started_source.as_deref() == Some(thread)
            || self.turn.get(thread).is_some_and(|turn| turn.settled))
            && !self.reasoning_address.contains_key(&key)
        {
            return Err(Self::protocol("new reasoning follows native completion"));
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
            .update(thread, id, CopilotPhaseMetadata::Missing, false)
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
            sink.send_wait(
                address.finished_message(message.text.clone(), MessageOutcome::Completed),
            )
            .await?;
        }
        Ok(())
    }

    /// Coalesce early notifications until the root turn can address the read.
    pub(crate) async fn todos_changed(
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

    pub(crate) async fn finish_success(
        &mut self,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        match self.settlement {
            Some(TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
            }) => return Ok(()),
            Some(_) => {
                return Err(Self::protocol(
                    "unsuccessful Copilot invocation cannot become successful",
                ));
            }
            None => {}
        }
        if self.tools.has_unfinished(&self.scope.thread_id) {
            return Err(Self::protocol(
                "Copilot became idle before completing a turn-bound tool",
            ));
        }
        if self
            .message
            .has_unfinished_text(self.started_source.as_deref())
        {
            Self::event_warning(
                sink,
                "Copilot became idle with incomplete message text. Kept the partial message.",
            )
            .await;
            self.interrupt_messages(sink).await?;
        }
        let thread = self
            .started_source
            .clone()
            .ok_or_else(|| Self::protocol("Copilot completed without a root conversation"))?;
        if self.reasoning.has_unfinished_text(Some(&thread)) {
            Self::event_warning(sink, "Copilot became idle with an incomplete reasoning summary. Kept the partial summary.").await;
            self.interrupt_reasoning(sink).await?;
        }
        // Non-phased models can finish with ordinary message text. Classify the original
        // item only after successful idle so a tool preamble never becomes the answer.
        if let Some(address) = self.unphased_answer.take() {
            sink.send_wait(address.activity(ItemEvent::Message {
                event: MessageItemEvent::Classified(MessageClassification::Known(
                    AgentMessageRole::Response,
                )),
            }))
            .await?;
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
            sink.send_wait(address.finished_message(text, MessageOutcome::Completed))
                .await?;
        }
        self.settlement = Some(TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
        });
        Ok(())
    }

    async fn interrupt_messages(
        &mut self,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        for (key, text) in self.message.interrupt_open(self.started_source.as_deref()) {
            let address = self
                .message_address
                .get(&key)
                .expect("published Copilot message has an address")
                .clone();
            sink.send_wait(address.finished_message(text, MessageOutcome::Interrupted))
                .await?;
        }
        Ok(())
    }

    async fn interrupt_reasoning(
        &mut self,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        for (key, text) in self
            .reasoning
            .interrupt_open(self.started_source.as_deref())
        {
            let address = self
                .reasoning_address
                .get(&key)
                .expect("published Copilot reasoning has an address")
                .clone();
            sink.send_wait(address.finished_message(text, MessageOutcome::Interrupted))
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
        self.tools.interrupt(&self.scope.thread_id, sink).await
    }

    /// Close turn-bound content before callback collection can delay its deadlines.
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
                stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
            } => self.finish_success(sink).await?,
            TurnOutcome::Completed {
                stop_reason:
                    forge_provider_api::turn::TurnEndReason::TokenLimit
                    | forge_provider_api::turn::TurnEndReason::RequestLimit
                    | forge_provider_api::turn::TurnEndReason::Refusal,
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
            .started_source
            .as_ref()
            .and_then(|thread| self.turn.get_mut(thread))
        {
            root.settled = true;
        }
        Ok(())
    }

    pub(crate) async fn finish_failure(
        &mut self,
        outcome: TurnOutcome,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        if self.settlement
            == Some(TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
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
    let bad_cache = cached_input
        .zip(input)
        .is_some_and(|(cached, input)| cached > input);
    let bad_reasoning = reasoning
        .zip(output)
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
    event.agent_id.is_some()
        || event.event_type.starts_with("subagent.")
        || fields::<Identity>(&event.data)
            .parent_tool_call_id
            .is_some()
}

fn turn_address(
    turns: &HashMap<String, NativeTurn>,
    source: &str,
) -> Result<TurnAddress, ProviderError> {
    turns
        .get(source)
        .map(|turn| turn.address.clone())
        .ok_or_else(|| {
            CopilotEventDecoder::protocol(format!(
                "Copilot event precedes turn admission for {source}"
            ))
        })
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

/// Explain why the decoder's event dispatch does not apply a native notification.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum UnmappedDisposition {
    /// Another adapter reader consumes this notification from the same stream.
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
/// terminal monitor owns background inventory; the SDK handle and turn evidence own input ancestry; the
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
mod native_agent_replay_tests;
