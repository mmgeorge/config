use std::collections::{HashMap, HashSet};
use std::sync::Arc;

use github_copilot_sdk::SessionEvent;
use serde_json::Value;

use forge_provider_api::progress::TurnProgress;
use forge_provider_api::turn::TurnOutcome;
use forge_provider_api::{
    AdapterActivity, AdapterActivityWriter, AgentMessageRole, AgentMessageStart,
    InspectableArguments, InvocationScope, ItemCompletion, ItemEvent, ItemId, ItemStart,
    MessageClassification, MessageCompletion, MessageItemEvent, MessageOutcome, ProviderError,
    ProviderFailureKind, ReasoningKind, ReasoningStart, SanitizedMessage, TextUpdate, ThreadEvent,
    ToolCompletion, ToolDescriptor, ToolDiagnostic, ToolInputUpdate, ToolItemEvent, ToolOutcome,
    TurnAddress, TurnMetadataEvent,
};

use super::message_state::{CopilotMessageStore, CopilotPhase, CopilotPhaseMetadata};
use super::tool_semantics::{NativeToolDescription, NativeToolKind};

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
    model: Option<String>,
    writer: AdapterActivityWriter,
    child: Option<super::child_turn::CopilotChildTurn>,
}

struct NativeTool {
    address: ItemAddress,
    kind: NativeToolKind,
    descriptor: ToolDescriptor,
    started: bool,
    finished: bool,
    output_sequence: Option<u64>,
    output_chunks: HashMap<u64, String>,
    final_native: Option<Value>,
    has_changes: bool,
}

/// Remember which unapplied notification types one binding has already warned about.
///
/// Every turn builds its own decoder, so the binding owns this memory and lends it to each one.
#[derive(Clone, Default)]
pub(crate) struct ReportedEventTypes(std::sync::Arc<std::sync::Mutex<HashSet<String>>>);

impl ReportedEventTypes {
    /// Record a notification type and report whether the binding had not recorded it before.
    fn insert(&self, event_type: &str) -> bool {
        self.0
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .insert(event_type.to_owned())
    }
}

pub struct CopilotEventDecoder {
    scope: InvocationScope,
    workspace: String,
    spill_directory: Option<std::sync::Arc<super::file_change::SpillDirectory>>,
    root_thread: Option<String>,
    turn: HashMap<String, NativeTurn>,
    message: CopilotMessageStore,
    reasoning: CopilotMessageStore,
    message_address: HashMap<(String, String), ItemAddress>,
    reasoning_address: HashMap<(String, String), ItemAddress>,
    tool: HashMap<(String, String), NativeTool>,
    pending_input: HashMap<(String, String), String>,
    compaction: HashMap<String, forge_provider_api::Compaction>,
    observed: HashMap<String, Value>,
    pending_checklist: Option<forge_provider_api::ProviderChecklistUpdate>,
    settlement: Option<TurnOutcome>,
    pending_model: HashMap<String, String>,
    children: HashMap<String, forge_provider_api::InvocationScope>,
    child_events: HashMap<String, forge_provider_api::InvocationScope>,
    /// Observed agent identity of each child thread this decoder minted.
    child_agents: HashMap<forge_provider_api::ThreadId, forge_provider_api::agent::AgentId>,
    /// Latest description of each child, republished when its active state changes.
    child_descriptions: HashMap<forge_provider_api::ThreadId, Arc<forge_provider_api::AgentDescription>>,
    /// Children Copilot runs in the background, which outlive the turn that started them.
    background_children: HashSet<InvocationScope>,
    /// Children whose terminal lifecycle this decoder has published.
    finished_children: HashSet<InvocationScope>,
    /// Synchronous children the delegating turn's abort ended before Copilot reported their end.
    ///
    /// Copilot reports such a child's cancellation only when its session shuts down, so the
    /// decoder ends the child itself and discards the child's later native events.
    interrupted_children: HashSet<InvocationScope>,
    callbacks: Option<std::sync::Arc<dyn super::provider::NativeCallbackRouter>>,
    turn_owner: Option<forge_provider_api::ProviderEventSink>,
    reported_event_types: ReportedEventTypes,
    instructions: std::sync::Arc<std::sync::Mutex<crate::instructions::InstructionTracker>>,
}

impl CopilotEventDecoder {
    pub fn new(scope: InvocationScope, workspace: String) -> Self {
        Self {
            scope,
            workspace,
            spill_directory: None,
            root_thread: None,
            turn: HashMap::new(),
            message: Default::default(),
            reasoning: Default::default(),
            message_address: HashMap::new(),
            reasoning_address: HashMap::new(),
            tool: HashMap::new(),
            pending_input: HashMap::new(),
            compaction: HashMap::new(),
            observed: HashMap::new(),
            pending_checklist: None,
            settlement: None,
            pending_model: HashMap::new(),
            callbacks: None,
            turn_owner: None,
            children: HashMap::new(),
            child_events: HashMap::new(),
            child_agents: HashMap::new(),
            child_descriptions: HashMap::new(),
            background_children: HashSet::new(),
            finished_children: HashSet::new(),
            interrupted_children: HashSet::new(),
            reported_event_types: Default::default(),
            instructions: Default::default(),
        }
    }

    /// Restrict spill recovery to the SDK client that owns these native events.
    pub(super) fn with_spill_directory(
        mut self,
        directory: Option<std::sync::Arc<super::file_change::SpillDirectory>>,
    ) -> Self {
        self.spill_directory = directory;
        self
    }

    /// Share startup discovery and per-turn read deduplication across this binding's decoders.
    pub(crate) fn with_instructions(
        mut self,
        instructions: std::sync::Arc<std::sync::Mutex<crate::instructions::InstructionTracker>>,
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
        callbacks: std::sync::Arc<dyn super::provider::NativeCallbackRouter>,
    ) -> Self {
        self.callbacks = Some(callbacks);
        self
    }

    /// Collect original child observations when this binding loses or closes its native reader.
    pub(crate) async fn close_children(&self) {
        for turn in self.turn.values() {
            if let Some(child) = &turn.child {
                child.close().await;
            }
        }
    }

    /// Retain the binding lifecycle authority for independently observed child response cycles.
    pub(crate) fn with_turn_owner(mut self, sink: forge_provider_api::ProviderEventSink) -> Self {
        self.turn_owner = Some(sink);
        self
    }

    /// Get exact native tool ownership only after its item and ancestry publications succeeded.
    pub(crate) fn callback_address(&self, event: &SessionEvent) -> Option<TurnAddress> {
        if !self.observed.contains_key(&event.id) {
            return None;
        }
        let call_id = event.data.get("toolCallId")?.as_str()?;
        let scope = self.child_events.get(&event.id).unwrap_or(&self.scope);
        self.tool
            .iter()
            .find(|((_, id), tool)| id == call_id && tool.address.turn.scope == *scope)
            .map(|(_, tool)| tool.address.turn.clone())
    }

    /// Match late events only against native identities already owned by this invocation.
    pub(crate) fn owns_event(&self, event: &SessionEvent) -> bool {
        if self.observed.contains_key(&event.id) {
            return true;
        }
        if event
            .agent_id
            .as_ref()
            .is_some_and(|child| self.children.contains_key(child))
        {
            return true;
        }
        if event
            .parent_id
            .as_ref()
            .is_some_and(|parent| self.child_events.contains_key(parent))
        {
            return true;
        }
        let Some(thread) = event.agent_id.as_ref().or(self.root_thread.as_ref()) else {
            return false;
        };
        if let Some(id) = event
            .data
            .get("messageId")
            .or_else(|| event.data.get("reasoningId"))
            .and_then(Value::as_str)
        {
            let key = (thread.clone(), id.to_owned());
            if self.message_address.contains_key(&key) || self.reasoning_address.contains_key(&key)
            {
                return true;
            }
        }
        if let Some(id) = event.data.get("toolCallId").and_then(Value::as_str)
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
        ProviderError::Failure(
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

    fn thread(
        &self,
        event: &SessionEvent,
        output: &impl TurnProgress,
    ) -> Result<String, ProviderError> {
        if let Some(native_child) = &event.agent_id {
            if let Some(scope) = self.children.get(native_child)
                && let Some((thread, _)) = self
                    .turn
                    .iter()
                    .find(|(_, turn)| &turn.address.scope == scope)
            {
                return Ok(thread.clone());
            }
            return Ok(native_child.clone());
        }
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
        let text = event
            .data
            .get("content")
            .and_then(Value::as_str)
            .ok_or_else(|| Self::protocol("Copilot user message omitted content"))?;
        let address = ItemAddress {
            turn: self.address(&thread)?,
            item_id: allocated_item_id(),
            reasoning: false,
        };
        sink.send_wait(
            address
                .clone()
                .activity(ItemEvent::Started(ItemStart::UserMessage(
                    forge_provider_api::UserMessageStart {
                        text: text.to_owned(),
                        submission_id: Some(submission_id),
                    },
                ))),
        )
        .await?;
        sink.send_wait(
            address.activity(ItemEvent::Completed(ItemCompletion::UserMessage(
                MessageCompletion {
                    text: Arc::new(text.to_owned()),
                    outcome: MessageOutcome::Completed,
                },
            ))),
        )
        .await?;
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
        &self,
        sink: &AdapterActivityWriter,
        kind: ProviderFailureKind,
    ) -> Result<(), ProviderError> {
        sink.send_wait(AdapterActivity::Warning(
            forge_provider_api::ProviderWarning {
                scope: forge_provider_api::WarningScope::Thread {
                    thread_id: sink.scope().thread_id().clone(),
                },
                kind: forge_provider_api::ProviderWarningKind::NativeNotice { category: kind },
                message: SanitizedMessage::new("Provider reported incomplete metadata")
                    .expect("static diagnostic is nonempty"),
            },
        ))
        .await?;
        Ok(())
    }

    /// Normalize a fixture observation at its local receipt boundary.
    #[cfg(test)]
    pub async fn decode(
        &mut self,
        event: &SessionEvent,
        output: &mut impl TurnProgress,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        self.decode_at(event, super::decode::timestamp_ms(), output, sink)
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
        let snapshot = serde_json::to_value(event)
            .map_err(|_| Self::protocol("native event could not be retained"))?;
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
        if event
            .agent_id
            .as_ref()
            .and_then(|child| self.children.get(child))
            .is_some_and(|scope| self.interrupted_children.contains(scope))
        {
            self.observed.insert(event.id.clone(), snapshot);
            return Ok(());
        }
        if event.event_type == "session.error" {
            let error_writer = if let Some(child) = &event.agent_id {
                let scope = self
                    .children
                    .get(child)
                    .ok_or_else(|| Self::protocol("session error refers to an unknown child"))?;
                sink.register_observed_turn(TurnAddress {
                    scope: scope.clone(),
                    thread_id: scope.thread_id.clone(),
                    turn_id: scope
                        .turn_id()
                        .map_err(|_| Self::protocol("invalid child turn"))?,
                })?
            } else {
                sink.clone()
            };
            error_writer
                .send_wait(super::error::session_error(
                    error_writer.scope().thread_id().clone(),
                    &event.data,
                ))
                .await?;
            self.observed.insert(event.id.clone(), snapshot);
            return Ok(());
        }
        if let Some(child) = &event.agent_id
            && !self.children.contains_key(child)
            && let Some(scope) = event
                .parent_id
                .as_ref()
                .and_then(|parent| self.child_events.get(parent))
                .cloned()
        {
            self.children.insert(child.clone(), scope);
        }
        let thread = self.thread(event, output)?;
        if matches!(
            event.event_type.as_str(),
            "assistant.turn_start"
                | "assistant.turn_end"
                | "assistant.turn_retry"
                | "assistant.usage"
        ) && let Some(model) = super::decode::string_field(&event.data, &["model"])
        {
            if model.trim().is_empty() {
                return Err(Self::protocol("Copilot confirmed an empty model"));
            }
            self.pending_model.insert(thread.clone(), model);
        }
        if event.agent_id.is_some()
            && !self.turn.contains_key(&thread)
            && matches!(
                event.event_type.as_str(),
                "assistant.turn_start"
                    | "assistant.message_start"
                    | "assistant.message_delta"
                    | "assistant.message"
                    | "assistant.reasoning_delta"
                    | "assistant.reasoning"
                    | "assistant.usage"
                    | "tool.execution_start"
            )
        {
            let scope = self
                .children
                .get(&thread)
                .ok_or_else(|| Self::protocol("child content has no observed delegation"))?
                .clone();
            let address = TurnAddress {
                thread_id: scope.thread_id.clone(),
                turn_id: scope
                    .turn_id()
                    .map_err(|_| Self::protocol("invalid child turn"))?,
                scope,
            };
            let writer = sink.register_observed_turn(address.clone())?;
            let resources = match &self.callbacks {
                Some(callbacks) => callbacks.native_child_resources(&address).await?,
                None => super::child_turn::ChildResources::new(),
            };
            let owner = self.turn_owner.clone().ok_or_else(|| {
                Self::protocol("child processing has no retained lifecycle owner")
            })?;
            let child = super::child_turn::CopilotChildTurn::new(
                owner,
                address.clone(),
                resources,
                self.callbacks.clone(),
            )?;
            child.observe(observed_at_ms).await?;
            self.publish_child_state(
                &address.scope,
                forge_provider_api::AgentActiveState::Running,
                sink,
            )
            .await?;
            let native_id = super::decode::string_field(&event.data, &["turnId"])
                .unwrap_or_else(|| event.id.clone());
            self.turn.insert(
                thread.clone(),
                NativeTurn {
                    address,
                    native_id,
                    completed_at_ms: None,
                    settled: false,
                    model: None,
                    writer,
                    child: Some(child),
                },
            );
        }
        let child_writer = self.turn.get(&thread).map(|turn| turn.writer.clone());
        let sink = child_writer.as_ref().unwrap_or(sink);
        match event.event_type.as_str() {
            "model.tool_execution" => {
                if event
                    .data
                    .pointer("/toolResult/resultType")
                    .and_then(Value::as_str)
                    == Some("success")
                    && let Some(tool_id) = event.data.get("toolCallId").and_then(Value::as_str)
                    && let Some(tool) = self.tool.get(&(thread.clone(), tool_id.to_owned()))
                    && !self.turn.get(&thread).is_some_and(|turn| turn.settled)
                {
                    let mut reads = Vec::new();
                    {
                        let mut tracker = self
                            .instructions
                            .lock()
                            .unwrap_or_else(std::sync::PoisonError::into_inner);
                        for message in event
                            .data
                            .pointer("/toolResult/newMessages")
                            .and_then(Value::as_array)
                            .into_iter()
                            .flatten()
                        {
                            if message.get("source").and_then(Value::as_str)
                                != Some("instruction-discovery")
                            {
                                continue;
                            }
                            if let Some(content) = message.get("content").and_then(Value::as_str) {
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
                let native_id = super::decode::string_field(&event.data, &["turnId"])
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
                    let address = if event.agent_id.is_none() {
                        self.root_thread = Some(thread.clone());
                        TurnAddress {
                            scope: self.scope.clone(),
                            thread_id: self.scope.thread_id.clone(),
                            turn_id: self.scope.turn_id().map_err(|_| {
                                Self::protocol("Copilot host turn identity is invalid")
                            })?,
                        }
                    } else {
                        let child = self.children.get(&thread).ok_or_else(|| {
                            Self::protocol("Copilot child content has no observed delegation")
                        })?;
                        TurnAddress {
                            scope: child.clone(),
                            thread_id: child.thread_id.clone(),
                            turn_id: child
                                .turn_id()
                                .map_err(|_| Self::protocol("invalid child turn"))?,
                        }
                    };
                    let writer = if event.agent_id.is_none() {
                        sink.clone()
                    } else {
                        sink.register_observed_turn(address.clone())?
                    };
                    self.turn.insert(
                        thread.clone(),
                        NativeTurn {
                            address,
                            native_id,
                            completed_at_ms: None,
                            settled: false,
                            model: None,
                            writer,
                            child: None,
                        },
                    );
                }
                if event.agent_id.is_none() {
                    let address = self.address(&thread)?;
                    let reads = self
                        .instructions
                        .lock()
                        .unwrap_or_else(std::sync::PoisonError::into_inner)
                        .initial(&address, &self.workspace);
                    for read in reads {
                        sink.send_wait(read).await?;
                    }
                }
                if event.agent_id.is_none()
                    && let Some(update) = self.pending_checklist.take()
                {
                    sink.send_wait(turn_activity(
                        self.address(&thread)?,
                        TurnMetadataEvent::ChecklistUpdated(update),
                    ))
                    .await?;
                }
            }
            "assistant.turn_end" => {
                if event.id.trim().is_empty() {
                    return Err(Self::protocol(
                        "Copilot model-call end omitted event identity",
                    ));
                }
                let report_id = forge_provider_api::identity::UsageReportId::new(format!(
                    "copilot:call-end:{}",
                    event.id
                ))
                .map_err(|_| {
                    Self::protocol("Copilot model-call end has an invalid report identity")
                })?;
                let model_call_id = match event.data.get("apiCallId") {
                    None | Some(Value::Null) => None,
                    Some(Value::String(id)) => Some(
                        forge_provider_api::identity::ModelCallId::new(id.clone())
                            .map_err(|_| Self::protocol("Copilot model-call identity is blank"))?,
                    ),
                    Some(
                        Value::Bool(_) | Value::Number(_) | Value::Array(_) | Value::Object(_),
                    ) => return Err(Self::protocol("Copilot model-call identity is malformed")),
                };
                let native_id = event.data.get("turnId").and_then(Value::as_str);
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
                let report = forge_provider_api::TurnUsageReport::interval(
                    report_id,
                    model_call_id,
                    observed_at_ms,
                    None,
                    Some(completed_at_ms),
                )
                .map_err(|_| {
                    Self::protocol("Copilot model-call end omitted its timing observation")
                })?;
                sink.send_wait(turn_activity(
                    turn.address.clone(),
                    TurnMetadataEvent::Usage(report),
                ))
                .await?;
            }
            "assistant.message_start" | "assistant.message_delta" | "assistant.message" => {
                self.message(event, &thread, sink).await?;
                if event.event_type == "assistant.message"
                    && let Some(requests) = event.data.get("toolRequests").and_then(Value::as_array)
                {
                    for request in requests {
                        self.request_tool(&thread, request, sink).await?;
                    }
                }
            }
            "assistant.reasoning_delta" | "assistant.reasoning" => {
                self.reasoning(event, &thread, sink).await?;
            }
            "assistant.tool_call_delta" => {
                let id = event
                    .data
                    .get("toolCallId")
                    .and_then(Value::as_str)
                    .ok_or_else(|| Self::protocol("Copilot tool input omitted toolCallId"))?;
                let text = event
                    .data
                    .get("inputDelta")
                    .and_then(Value::as_str)
                    .ok_or_else(|| Self::protocol("Copilot tool input omitted inputDelta"))?;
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
            }
            "tool.execution_start"
            | "tool.execution_partial_result"
            | "tool.execution_progress"
            | "tool.execution_complete"
            | "tool.shell_output" => {
                self.tool(event, &thread, output, sink).await?;
            }
            // Native progress and root idle are consumed by the retained prompt owner.
            "assistant.streaming_delta" | "assistant.idle" => {}
            "session.idle" => {}
            // A subagent reports its own context window under its `agentId`. Harness shows one
            // figure, the root conversation's, and the child writer may publish only the child's
            // thread, so a child report is dropped rather than readdressed to the root.
            "session.usage_info" if event.agent_id.is_some() => {}
            "session.usage_info" => {
                if let Some(usage) =
                    super::decode::unsigned_field(&event.data, &["currentTokens", "used"])
                        .zip(super::decode::unsigned_field(
                            &event.data,
                            &["tokenLimit", "size"],
                        ))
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
                }
            }
            "assistant.usage" => {
                let report_id = super::decode::string_field(&event.data, &["apiCallId"])
                    .unwrap_or_else(|| event.id.clone());
                let report_id = forge_provider_api::identity::UsageReportId::new(report_id)
                    .map_err(|_| Self::protocol("Copilot usage report has no identity"))?;
                let usage = forge_provider_api::usage::TokenUsage {
                    input: super::decode::unsigned_field(&event.data, &["inputTokens"]),
                    cached_input: super::decode::unsigned_field(&event.data, &["cacheReadTokens"]),
                    reasoning: super::decode::unsigned_field(&event.data, &["reasoningTokens"]),
                    output: super::decode::unsigned_field(&event.data, &["outputTokens"]),
                };
                let model_call_id = super::decode::string_field(&event.data, &["apiCallId"])
                    .map(forge_provider_api::ModelCallId::new)
                    .transpose()
                    .map_err(|_| Self::protocol("invalid model-call identity"))?;
                let report = forge_provider_api::TurnUsageReport::call(
                    report_id,
                    model_call_id,
                    observed_at_ms,
                    Some(usage),
                    super::decode::unsigned_field(&event.data, &["duration"]),
                )
                .map_err(|_| Self::protocol("Copilot usage report contains no measurement"))?;
                sink.send_wait(turn_activity(
                    self.address(&thread)?,
                    TurnMetadataEvent::Usage(report),
                ))
                .await?;
            }
            "subagent.started" | "subagent.completed" | "subagent.failed" => {
                self.agent(event, sink).await?;
            }
            "abort" if event.agent_id.is_none() => {
                self.interrupt_synchronous_children(observed_at_ms, sink)
                    .await?;
            }
            "session.compaction_start" | "session.compaction_complete"
                if event.agent_id.is_some() =>
            {
                self.child_compaction(event, &thread, sink).await?;
            }
            // The session's `CompactionMonitor` owns root-thread compaction: it is the reader
            // that correlates a manual request with its notifications. Decoding the same
            // notifications here, in a turn or a retained idle decoder, published each root
            // compaction a second time under its native identity.
            "session.compaction_start" | "session.compaction_complete" => {}
            other => match unmapped_disposition(other) {
                UnmappedDisposition::OwnedElsewhere | UnmappedDisposition::NoNormalizedMeaning => {}
                UnmappedDisposition::Unsupported => self.unsupported(other, sink).await?,
            },
        }
        if let Some(turn) = self.turn.get_mut(&thread)
            && let Some(model) = self.pending_model.remove(&thread)
            && turn.model.as_ref() != Some(&model)
        {
            let model_id = forge_provider_api::ModelId::new(model.clone())
                .map_err(|_| Self::protocol("invalid confirmed model"))?;
            turn.writer
                .send_wait(turn_activity(
                    turn.address.clone(),
                    TurnMetadataEvent::ModelResolved(forge_provider_api::ResolvedModel {
                        model_id,
                        observed_at_ms,
                    }),
                ))
                .await?;
            turn.model = Some(model);
        }
        if let Some(scope) = event
            .agent_id
            .as_ref()
            .and_then(|child| self.children.get(child))
        {
            self.child_events.insert(event.id.clone(), scope.clone());
        }
        self.observed.insert(event.id.clone(), snapshot);
        if let Some(callbacks) = &self.callbacks {
            if event.event_type == "subagent.started"
                && let Some(scope) = self.child_events.get(&event.id)
            {
                let native_agents = self
                    .children
                    .iter()
                    .filter(|(_, known)| *known == scope)
                    .map(|(native_agent, _)| native_agent.clone())
                    .collect::<Vec<_>>();
                callbacks
                    .observe_native_child(
                        &self.scope,
                        &native_agents,
                        TurnAddress {
                            thread_id: scope.thread_id.clone(),
                            turn_id: scope
                                .turn_id()
                                .map_err(|_| Self::protocol("invalid child turn"))?,
                            scope: scope.clone(),
                        },
                        false,
                    )
                    .await?;
            }
            if let Some(address) = self.callback_address(event)
                && let Some(call_id) = event.data.get("toolCallId").and_then(Value::as_str)
            {
                if event.event_type == "tool.execution_complete" {
                    callbacks
                        .release_owned_native_call(call_id, &address.scope)
                        .await;
                } else if address.scope == self.scope {
                    callbacks.bind_native_call(call_id, &self.scope).await?;
                } else {
                    callbacks
                        .bind_observed_native_call(call_id, &self.scope, address)
                        .await?;
                }
            }
        }
        if matches!(
            event.event_type.as_str(),
            "subagent.completed" | "subagent.failed"
        ) {
            self.finish_child(event, observed_at_ms).await?;
        }
        Ok(())
    }

    /// Seal one positively processing child from its own native terminal observation.
    async fn finish_child(
        &mut self,
        event: &SessionEvent,
        completed_at_ms: i64,
    ) -> Result<(), ProviderError> {
        let scope = self
            .child_events
            .get(&event.id)
            .cloned()
            .ok_or_else(|| Self::protocol("child terminal has no original ownership"))?;
        let outcome = if event.event_type == "subagent.failed" {
            TurnOutcome::Failed {
                error: forge_provider_api::ProviderFailure::new(
                    forge_provider_api::ProviderOperation::TurnStart,
                    super::error::session_failure_kind(&event.data),
                )
                .at_phase(
                    forge_provider_api::ProviderPhase::Observation,
                    forge_provider_api::FailureDisposition::Uncertain,
                ),
                retry: forge_provider_api::turn::RetryDecision::NotAllowed,
            }
        } else if event.data.get("cancelled").and_then(Value::as_bool) == Some(true) {
            TurnOutcome::Interrupted
        } else {
            TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
            }
        };
        self.settle_child(scope, outcome, completed_at_ms).await
    }

    /// End one child's turn with its outcome and release its callback authority.
    ///
    /// A child that never processed has no turn; its authority is released directly.
    async fn settle_child(
        &mut self,
        scope: InvocationScope,
        outcome: TurnOutcome,
        completed_at_ms: i64,
    ) -> Result<(), ProviderError> {
        let thread = self
            .turn
            .iter()
            .find(|(_, turn)| turn.address.scope == scope)
            .map(|(thread, _)| thread.clone());
        let Some(thread) = thread else {
            if let Some(callbacks) = &self.callbacks {
                callbacks
                    .observe_native_child(
                        &self.scope,
                        &[],
                        TurnAddress {
                            thread_id: scope.thread_id.clone(),
                            turn_id: scope
                                .turn_id()
                                .map_err(|_| Self::protocol("invalid child turn"))?,
                            scope,
                        },
                        true,
                    )
                    .await?;
            }
            return Ok(());
        };
        let writer = self
            .turn
            .get(&thread)
            .expect("original child turn remains retained")
            .writer
            .clone();
        if matches!(outcome, TurnOutcome::Completed { .. }) {
            if self.message.has_unfinished_text(Some(&thread))
                || self.reasoning.has_unfinished_text(Some(&thread))
                || self
                    .tool
                    .values()
                    .any(|tool| !tool.finished && tool.address.turn.scope == scope)
            {
                return Err(Self::protocol(
                    "native child ended before foreground item endings",
                ));
            }
        } else {
            for (key, text) in self.message.interrupt_open(Some(&thread)) {
                let address = self
                    .message_address
                    .get(&key)
                    .expect("child message has original item ownership");
                writer
                    .send_wait(address.completion(text, MessageOutcome::Interrupted))
                    .await?;
            }
            for (key, text) in self.reasoning.interrupt_open(Some(&thread)) {
                let address = self
                    .reasoning_address
                    .get(&key)
                    .expect("child reasoning has original item ownership");
                writer
                    .send_wait(address.completion(text, MessageOutcome::Interrupted))
                    .await?;
            }
            for tool in self
                .tool
                .values_mut()
                .filter(|tool| !tool.finished && tool.address.turn.scope == scope)
            {
                writer
                    .send_wait(
                        tool.address
                            .activity(tool_completion(tool.kind, ToolOutcome::Interrupted)),
                    )
                    .await?;
                tool.finished = true;
            }
        }
        let turn = self
            .turn
            .get_mut(&thread)
            .expect("original child turn remains retained");
        turn.settled = true;
        turn.child
            .as_ref()
            .ok_or_else(|| Self::protocol("child terminal lacks native driver"))?
            .complete(outcome, completed_at_ms)
            .await
    }

    /// Republish a live child's description with its new active state.
    async fn publish_child_state(
        &self,
        child: &InvocationScope,
        state: forge_provider_api::AgentActiveState,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        let (Some(agent_id), Some(agent)) = (
            self.child_agents.get(&child.thread_id),
            self.child_descriptions.get(&child.thread_id),
        ) else {
            return Ok(());
        };
        sink.send_wait(AdapterActivity::Agent {
            agent_id: agent_id.clone(),
            event: forge_provider_api::AgentEvent::Lifecycle {
                event: forge_provider_api::AgentLifecycleEvent::Updated {
                    agent: agent.clone(),
                    state,
                },
            },
        })
        .await?;
        Ok(())
    }

    /// End every live synchronous child when the delegating turn is aborted.
    ///
    /// A synchronous child runs inside its delegating tool call, so the abort that ends the
    /// root turn ends the child's work too. Copilot leaves the child's turn open and reports
    /// its cancellation only at session shutdown, so the decoder publishes the child's end at
    /// the abort and releases its callback authority, which refuses the child's later tools.
    async fn interrupt_synchronous_children(
        &mut self,
        observed_at_ms: i64,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        let mut live = self
            .children
            .values()
            .filter(|scope| {
                !self.background_children.contains(*scope)
                    && !self.finished_children.contains(*scope)
            })
            .cloned()
            .collect::<Vec<_>>();
        live.sort_by(|left, right| left.thread_id.as_str().cmp(right.thread_id.as_str()));
        live.dedup();
        for scope in live {
            let (Some(agent_id), Some(agent)) = (
                self.child_agents.get(&scope.thread_id).cloned(),
                self.child_descriptions.get(&scope.thread_id).cloned(),
            ) else {
                continue;
            };
            sink.send_wait(AdapterActivity::Agent {
                agent_id,
                event: forge_provider_api::AgentEvent::Lifecycle {
                    event: forge_provider_api::AgentLifecycleEvent::Finished {
                        agent,
                        outcome: forge_provider_api::AgentOutcome::Interrupted,
                    },
                },
            })
            .await?;
            self.finished_children.insert(scope.clone());
            self.interrupted_children.insert(scope.clone());
            self.settle_child(scope, TurnOutcome::Interrupted, observed_at_ms)
                .await?;
        }
        Ok(())
    }

    /// Register child ownership from explicit native delegation before admitting child content.
    async fn agent(
        &mut self,
        event: &SessionEvent,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        let native_id = event
            .agent_id
            .clone()
            .or_else(|| super::decode::string_field(&event.data, &["agentId", "toolCallId"]))
            .ok_or_else(|| Self::protocol("child lifecycle omitted identity"))?;
        let parent_native =
            super::decode::string_field(&event.data, &["parentId", "parentAgentId"]);
        let parent_scope = match parent_native.as_ref() {
            Some(parent) => self
                .children
                .get(parent)
                .ok_or_else(|| Self::protocol("child refers to an unknown parent"))?
                .clone(),
            None => self.scope.clone(),
        };
        if event.event_type == "subagent.started" && !self.children.contains_key(&native_id) {
            let agent_id =
                forge_provider_api::agent::AgentId::new(uuid::Uuid::new_v4().to_string())
                    .map_err(|_| Self::protocol("invalid child identity"))?;
            let owner = self
                .scope
                .thread_id
                .child(&agent_id)
                .map_err(|_| Self::protocol("invalid observed child owner"))?;
            self.child_agents.insert(owner.clone(), agent_id);
            self.children.insert(
                native_id.clone(),
                InvocationScope::new(owner, self.scope.exchange_id.clone()),
            );
        }
        let child = self
            .children
            .get(&native_id)
            .ok_or_else(|| Self::protocol("child end precedes observed delegation"))?
            .clone();
        if let Some(call_id) = super::decode::string_field(&event.data, &["toolCallId"]) {
            if self
                .children
                .get(&call_id)
                .is_some_and(|known| known != &child)
            {
                return Err(Self::protocol(
                    "child delegation alias conflicts with an existing child",
                ));
            }
            self.children.insert(call_id, child.clone());
        }
        self.child_events.insert(event.id.clone(), child.clone());
        let agent_id = self
            .child_agents
            .get(&child.thread_id)
            .cloned()
            .ok_or_else(|| Self::protocol("invalid child identity"))?;
        let parent_agent_id = if parent_scope == self.scope {
            None
        } else {
            Some(
                self.child_agents
                    .get(&parent_scope.thread_id)
                    .cloned()
                    .ok_or_else(|| Self::protocol("invalid parent agent"))?,
            )
        };
        let agent = Arc::new(forge_provider_api::AgentDescription {
            parent_agent_id,
            delegation: Some(forge_provider_api::AgentDelegation {
                parent_thread_id: parent_scope.thread_id.clone(),
                parent_turn_id: parent_scope
                    .turn_id()
                    .map_err(|_| Self::protocol("invalid parent turn"))?,
                parent_item_id: None,
            }),
            thread_id: Some(child.thread_id.clone()),
            definition: super::decode::string_field(&event.data, &["agentName"]),
            nickname: super::decode::string_field(
                &event.data,
                &["agentDisplayName", "displayName"],
            ),
            task: super::decode::string_field(&event.data, &["task", "prompt", "agentDescription"]),
        });
        if event.event_type == "subagent.started"
            && super::decode::string_field(&event.data, &["executionMode"]).as_deref()
                == Some("background")
        {
            self.background_children.insert(child.clone());
        }
        if event.event_type != "subagent.started" {
            self.finished_children.insert(child.clone());
        }
        self.child_descriptions
            .insert(child.thread_id.clone(), agent.clone());
        let lifecycle = match event.event_type.as_str() {
            "subagent.started" => forge_provider_api::AgentLifecycleEvent::Started {
                agent,
                state: forge_provider_api::AgentActiveState::Starting,
            },
            "subagent.completed" => forge_provider_api::AgentLifecycleEvent::Finished {
                agent,
                outcome: if event.data.get("cancelled").and_then(Value::as_bool) == Some(true) {
                    forge_provider_api::AgentOutcome::Interrupted
                } else {
                    forge_provider_api::AgentOutcome::Completed
                },
            },
            "subagent.failed" => forge_provider_api::AgentLifecycleEvent::Finished {
                agent,
                outcome: forge_provider_api::AgentOutcome::Failed(
                    forge_provider_api::ProviderFailure::new(
                        forge_provider_api::ProviderOperation::TurnStart,
                        super::error::session_failure_kind(&event.data),
                    )
                    .at_phase(
                        forge_provider_api::ProviderPhase::Observation,
                        forge_provider_api::FailureDisposition::Uncertain,
                    ),
                ),
            },
            _ => return Err(Self::protocol("unexpected child lifecycle")),
        };
        sink.send_wait(AdapterActivity::Agent {
            agent_id,
            event: forge_provider_api::AgentEvent::Lifecycle { event: lifecycle },
        })
        .await?;
        Ok(())
    }

    async fn message(
        &mut self,
        event: &SessionEvent,
        thread: &str,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        let id = event
            .data
            .get("messageId")
            .and_then(Value::as_str)
            .ok_or_else(|| Self::protocol("Copilot message omitted messageId"))?;
        let phase = CopilotPhaseMetadata::parse(event.data.get("phase").and_then(Value::as_str));
        if let CopilotPhaseMetadata::Unknown(_) = &phase {
            self.diagnostic(sink, ProviderFailureKind::Protocol).await?;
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
        if event.event_type == "assistant.message_start" {
            return Ok(());
        }
        let text = event
            .data
            .get(if event.event_type == "assistant.message_delta" {
                "deltaContent"
            } else {
                "content"
            })
            .and_then(Value::as_str)
            .ok_or_else(|| Self::protocol("Copilot message omitted text content"))?;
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
        let id = event
            .data
            .get("reasoningId")
            .and_then(Value::as_str)
            .ok_or_else(|| Self::protocol("Copilot reasoning omitted reasoningId"))?;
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
        let complete = event.event_type == "assistant.reasoning";
        let text = event
            .data
            .get(if complete { "content" } else { "deltaContent" })
            .and_then(Value::as_str)
            .ok_or_else(|| Self::protocol("Copilot reasoning omitted text content"))?;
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
        request: &Value,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        let id = super::decode::string_field(request, &["toolCallId", "id"])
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
        let name = super::decode::string_field(request, &["name", "toolName"])
            .ok_or_else(|| Self::protocol("Copilot tool request omitted tool name"))?;
        let arguments = request.get("arguments").cloned().unwrap_or(Value::Null);
        let file_tool = matches!(name.as_str(), "apply_patch" | "edit" | "create")
            || name == "str_replace_editor"
                && matches!(
                    arguments.get("command").and_then(Value::as_str),
                    Some("str_replace" | "create" | "insert" | "undo_edit")
                );
        let NativeToolDescription {
            name,
            title,
            semantics,
            arguments,
            kind,
        } = crate::copilot::tool_semantics::normalize_invocation(
            NativeToolDescription {
                semantics: Default::default(),
                kind: if file_tool {
                    NativeToolKind::FileChange
                } else {
                    NativeToolKind::ToolCall
                },
                title: crate::tool_display::call_title(&name, &arguments)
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
        let id = super::decode::string_field(&event.data, &["toolCallId", "id"])
            .ok_or_else(|| Self::protocol("Copilot tool event omitted identity"))?;
        let key = (thread.into(), id);
        if !self.tool.contains_key(&key) {
            self.request_tool(thread, &event.data, sink).await?;
        }
        let tool = self.tool.get_mut(&key).expect("tool request inserted");
        if event.event_type == "tool.shell_output" {
            let sequence = event
                .data
                .get("sequence")
                .and_then(Value::as_u64)
                .ok_or_else(|| Self::protocol("Copilot shell output omitted its sequence"))?;
            let chunk = event
                .data
                .get("text")
                .and_then(Value::as_str)
                .ok_or_else(|| Self::protocol("shell output omitted text"))?;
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
            let changes = super::decode::provider_change_set(&event.data);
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
        if complete && let Some(previous) = &tool.final_native {
            if previous != &event.data {
                return Err(Self::protocol(
                    "tool completion replay conflicts with retained result",
                ));
            }
            return Ok(());
        }
        let succeeded = if complete {
            event
                .data
                .get("success")
                .and_then(Value::as_bool)
                .ok_or_else(|| Self::protocol("Copilot tool result omitted success"))?
        } else {
            false
        };
        let text = if complete {
            event
                .data
                .pointer("/result/detailedContent")
                .or_else(|| event.data.pointer("/result/content"))
                .and_then(Value::as_str)
                .map(strip_ansi_escapes::strip_str)
        } else {
            super::decode::string_field(
                &event.data,
                &[
                    "partialOutput",
                    "progressMessage",
                    "text",
                    "output",
                    "chunk",
                ],
            )
        };
        let mut changes = super::decode::provider_change_set(&event.data);
        if complete
            && succeeded
            && changes.is_empty()
            && !tool.has_changes
            && tool.kind == NativeToolKind::FileChange
        {
            match super::file_change::from_result(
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
        let retain_streamed_output = complete
            && tool.output_sequence.is_some()
            && event.data.pointer("/result/detailedContent").is_none();
        let denial = super::decode::denial_reason(&event.data);
        let failure_message = if complete && !succeeded && denial.is_none() {
            event.data.pointer("/error/message")
                .and_then(Value::as_str)
                .map(strip_ansi_escapes::strip_str)
                .filter(|message| !message.trim().is_empty())
        } else {
            None
        };
        let final_output = text.as_deref().filter(|_| !retain_streamed_output);
        let additional_error = failure_message.as_deref().filter(|message| {
            !final_output.is_some_and(|output| output.contains(message))
        });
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
            } else {
                ToolOutcome::Failed {
                    diagnostic: ToolDiagnostic {
                        kind: super::error::tool_failure_kind(&event.data),
                        message: SanitizedMessage::new(if failure_message.is_some() {
                            "See the error in the tool output"
                        } else {
                            "Copilot reported failure without an error message"
                        })
                        .expect("static diagnostic is nonempty"),
                    },
                }
            };
            let activity = tool
                .address
                .clone()
                .activity(tool_completion(tool.kind, outcome));
            let reads = {
                let mut tracker = self
                    .instructions
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner);
                tracker.observe(
                    &tool.address.activity(tool_start(tool.kind, tool.descriptor.clone())),
                    &self.workspace,
                );
                tracker.observe(&activity, &self.workspace)
            };
            sink.send_wait(activity).await?;
            for read in reads {
                sink.send_wait(read).await?;
            }
            tool.finished = true;
            tool.final_native = Some(event.data.clone());
        }
        Ok(())
    }

    /// Publish a native subagent's compaction on that child's observed turn.
    async fn child_compaction(
        &mut self,
        event: &SessionEvent,
        thread: &str,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        let scope = self
            .children
            .get(thread)
            .ok_or_else(|| Self::protocol("compaction refers to an unknown child"))?;
        let thread_id = scope.thread_id.clone();
        let update = super::decode::decode_compaction(
            event,
            thread_id.as_str(),
            self.compaction.get(thread),
        )?;
        let writer = sink.register_observed_turn(TurnAddress {
            scope: scope.clone(),
            thread_id: thread_id.clone(),
            turn_id: scope
                .turn_id()
                .map_err(|_| Self::protocol("invalid child compaction owner"))?,
        })?;
        writer
            .send_wait(AdapterActivity::Thread {
                thread_id,
                event: ThreadEvent::compaction_updated(update.clone()),
            })
            .await?;
        self.compaction.insert(thread.into(), update);
        Ok(())
    }

    pub async fn publish_task_snapshot(
        &mut self,
        data: Value,
        scope_id: String,
        _output: &mut impl TurnProgress,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        let Some(update) = super::decode::checklist_update(&data, scope_id) else {
            return Ok(());
        };
        if let Some(address) = self
            .root_thread
            .as_deref()
            .and_then(|thread| self.turn.get(thread))
            .map(|turn| turn.address.clone())
        {
            sink.send_wait(turn_activity(
                address,
                TurnMetadataEvent::ChecklistUpdated(update),
            ))
            .await?;
        } else {
            self.pending_checklist = Some(update);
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
            .reasoning
            .has_unfinished_text(self.root_thread.as_deref())
        {
            return Err(Self::protocol(
                "Copilot became idle before completing streamed reasoning",
            ));
        }
        if self
            .message
            .has_unfinished_text(self.root_thread.as_deref())
        {
            return Err(Self::protocol(
                "Copilot became idle before completing streamed message text",
            ));
        }
        let thread = self
            .root_thread
            .clone()
            .ok_or_else(|| Self::protocol("Copilot completed without a root conversation"))?;
        if let Some((_id, text)) = self.message.fallback(&thread) {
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

    /// Interrupt unfinished content without inventing a native turn outcome.
    pub(super) async fn interrupt_content(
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
        for (key, text) in self.reasoning.interrupt_open(self.root_thread.as_deref()) {
            let address = self
                .reasoning_address
                .get(&key)
                .expect("published Copilot reasoning has an address")
                .clone();
            sink.send_wait(address.completion(text, MessageOutcome::Interrupted))
                .await?;
        }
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
    pub(super) async fn finish_native(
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
            TurnOutcome::Interrupted | TurnOutcome::Failed { .. } => {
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
/// The prompt driver owns idle, abort, checklist, and turn-boundary evidence; the terminal
/// observer owns background inventory; the SDK handle and turn evidence own input ancestry; the
/// retraction request owns history truncation; and the permission callback owns permission
/// requests. Unknown and interaction-bearing types such as `session.warning`,
/// `model.call_failure`, or `elicitation.requested` remain `Unsupported`.
fn unmapped_disposition(event_type: &str) -> UnmappedDisposition {
    match event_type {
        "session.todos_changed"
        | "session.background_tasks_changed"
        | "user.message"
        | "system.message"
        | "assistant.turn_retry"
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
        | "session.info"
        | "session.title_changed"
        | "session.model_change"
        | "session.model_deselected"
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
        | "session.managed_settings_enforced"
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
        | "assistant.intent"
        | "assistant.server_tool_progress"
        | "sandbox.decision"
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
mod disposition_tests {
    use super::*;

    #[test]
    fn system_notification_is_informational() {
        assert_eq!(
            unmapped_disposition("system.notification"),
            UnmappedDisposition::NoNormalizedMeaning
        );
    }

    /// Prompt-cache telemetry raises no warning, while interaction-bearing notices still do.
    #[test]
    fn prompt_cache_break_is_telemetry() {
        assert_eq!(
            unmapped_disposition("prompt_cache_break"),
            UnmappedDisposition::NoNormalizedMeaning
        );
        assert_eq!(
            unmapped_disposition("session.warning"),
            UnmappedDisposition::Unsupported
        );
    }
}

#[cfg(test)]
mod native_agent_replay_tests {
    use super::*;
    use forge_provider_api::{BindingId, InvocationScope};
    use serde_json::json;

    const CALL: &str = "call_search";

    /// Accept every callback binding, as the live router does for a registered child.
    struct AcceptingCallbacks;

    #[async_trait::async_trait]
    impl super::super::provider::NativeCallbackRouter for AcceptingCallbacks {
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
            _: super::super::provider::NativeToolIdentity<'_>,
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
        async fn bind_observed_native_call(
            &self,
            _: &str,
            _: &InvocationScope,
            _: TurnAddress,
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
        data: Value,
    ) -> SessionEvent {
        let mut envelope = json!({
            "id": id, "parentId": parent, "type": kind,
            "timestamp": "2026-11-19T16:54:46.860Z", "data": data,
        });
        if let Some(agent) = agent {
            envelope["agentId"] = json!(agent);
        }
        serde_json::from_value(envelope).expect("fixture envelope is a session event")
    }

    #[tokio::test]
    async fn capture_failure_preserves_output_and_explains_missing_errors() -> anyhow::Result<()> {
        let scope = InvocationScope::new(
            forge_provider_api::testing::root_thread("session"),
            "exchange",
        );
        let (owner, mut stream) =
            forge_provider_api::events::channel(BindingId::new("binding")?, scope.clone());
        let writer = owner.activity_writer();
        let mut decoder = CopilotEventDecoder::new(scope, ".".into()).with_turn_owner(owner);
        let mut output = forge_provider_api::completion::ProviderCompletion {
            provider_session_id: Some("native".try_into()?),
            ..Default::default()
        };
        let cause = "file/query.rs: declaration projection failed";
        let start = native("start", "input", "assistant.turn_start", None, json!({"turnId":"0"}));
        decoder.decode(&start, &mut output, &writer).await?;
        for (call, body, message, expected) in [
            ("error-only", None, Some(cause), cause.to_owned()),
            ("both", Some("partial report"), Some(cause), format!("partial report\n{cause}")),
            ("duplicate", Some(cause), Some(cause), cause.to_owned()),
            ("no-reason", None, None, String::new()),
        ] {
            let request = json!({"toolCallId":call,"name":"plan_capture_file","arguments":{"path":"file/query.rs"}});
            decoder.request_tool("native", &request, &writer).await?;
            let event = native(call, "start", "tool.execution_complete", None, json!({
                "toolCallId":call, "success":false, "result":{"content":body},
                "error":{"code":"execution","message":message}
            }));
            decoder.decode(&event, &mut output, &writer).await?;
            let mut text = String::new();
            let mut failure = None;
            while let Some(update) = stream.try_next()? {
                let forge_provider_api::ProviderEvent::Item { event, .. } = update.event else {
                    continue;
                };
                match event {
                    ItemEvent::Tool { event: ToolItemEvent::Output(update) } => match update {
                        TextUpdate::Replace(body) => text = body,
                        TextUpdate::Append(body) => text.push_str(&body),
                    },
                    ItemEvent::Completed(ItemCompletion::ToolCall(ToolCompletion {
                        outcome: ToolOutcome::Failed { diagnostic }, ..
                    })) => failure = Some(diagnostic),
                    _ => {}
                }
            }
            assert_eq!(text, expected, "{call}");
            let diagnostic = failure.expect("the tool must remain failed");
            assert_eq!(
                diagnostic.message.as_str().contains("without an error message"),
                message.is_none(),
                "{call}",
            );
        }
        Ok(())
    }

    #[tokio::test]
    async fn descriptor_updates_share_normalized_arguments_with_retained_tool() -> anyhow::Result<()> {
        use forge_provider_api::events::{EventDeliveryError, EventObserver};

        #[derive(Default)]
        struct DescriptorObserver(std::sync::Mutex<Option<InspectableArguments>>);

        impl EventObserver for DescriptorObserver {
            fn before_delivery(
                &self,
                event: &forge_provider_api::ProviderEvent,
            ) -> Result<(), EventDeliveryError> {
                if let forge_provider_api::ProviderEvent::Item {
                    event: ItemEvent::Tool {
                        event: ToolItemEvent::DescriptorUpdated(descriptor),
                    },
                    ..
                } = event
                {
                    *self.0.lock().unwrap() = Some(descriptor.arguments.clone());
                }
                Ok(())
            }
        }

        let scope = InvocationScope::new(
            forge_provider_api::testing::root_thread("session"),
            "exchange",
        );
        let (owner, mut stream) =
            forge_provider_api::events::channel(BindingId::new("binding").unwrap(), scope.clone());
        let observer = Arc::new(DescriptorObserver::default());
        let owner = owner.with_observer(observer.clone());
        let writer = owner.activity_writer();
        let mut decoder = CopilotEventDecoder::new(scope, ".".into()).with_turn_owner(owner);
        let mut output = forge_provider_api::completion::ProviderCompletion {
            provider_session_id: Some("native".try_into()?),
            ..Default::default()
        };
        let start = native(
            "root-start",
            "input",
            "assistant.turn_start",
            None,
            json!({"turnId":"0"}),
        );
        decoder.decode(&start, &mut output, &writer).await?;
        while stream.try_next()?.is_some() {}

        let request = json!({"toolCallId":CALL,"name":"custom_tool"});
        decoder.request_tool("native", &request, &writer).await?;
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

        let request = json!({"toolCallId":CALL,"name":"custom_tool","arguments":"{\"query\":\"new\"}"});
        decoder.request_tool("native", &request, &writer).await?;
        let updated = stream.try_next()?.expect("descriptor update");
        let forge_provider_api::ProviderEvent::Item {
            item_id: updated_item,
            event: ItemEvent::Tool { event: ToolItemEvent::DescriptorUpdated(descriptor) },
            ..
        } = updated.event
        else {
            panic!("expected descriptor update");
        };
        let retained = &decoder.tool[&("native".into(), CALL.into())].descriptor;
        assert_eq!(updated_item, item_id);
        assert_eq!(descriptor.arguments.value(), &json!({"query":"new"}));
        let published = observer.0.lock().unwrap().take().expect("pre-encoding descriptor");
        assert_eq!(descriptor.arguments, published);
        assert!(std::ptr::eq(published.value(), retained.arguments.value()));
        decoder.request_tool("native", &request, &writer).await?;
        assert!(stream.try_next()?.is_none());
        Ok(())
    }

    /// The order Copilot persisted for a built-in Search Subagent, with placeholder content.
    ///
    /// The delegating turn requests the subagent beside another call, and the subagent's own
    /// events carry `agentId` equal to that call's id. The child opens its turn only after its
    /// configuration, model change, hooks, prompt, and system message, runs a tool behind a
    /// permission request, and completes before the delegating call does.
    fn recorded_search_subagent() -> Vec<SessionEvent> {
        let child = Some(CALL);
        vec![
            native(
                "root-start",
                "input",
                "assistant.turn_start",
                None,
                json!({"turnId":"0"}),
            ),
            native(
                "root-request",
                "root-start",
                "assistant.message",
                None,
                json!({
                    "messageId":"root-message","content":"",
                    "toolRequests":[
                        {"toolCallId":"call_view","name":"view","arguments":{"path":"src/a.ts"}},
                        {"toolCallId":CALL,"name":"search_code_subagent","arguments":{"query":"placeholder"}},
                    ],
                }),
            ),
            native(
                "view-start",
                "root-request",
                "tool.execution_start",
                None,
                json!({"toolCallId":"call_view","toolName":"view","arguments":{"path":"src/a.ts"}}),
            ),
            native(
                "search-start",
                "view-start",
                "tool.execution_start",
                None,
                json!({"toolCallId":CALL,"toolName":"search_code_subagent","arguments":{"query":"placeholder"}}),
            ),
            native(
                "started",
                "search-start",
                "subagent.started",
                child,
                json!({
                    "toolCallId":CALL,"agentName":"search-subagent","agentDisplayName":"Search Subagent",
                    "agentDescription":"Placeholder description.","model":"copilot-search-a",
                }),
            ),
            native(
                "view-done",
                "started",
                "tool.execution_complete",
                None,
                json!({"toolCallId":"call_view","success":true,"result":{"content":"placeholder"}}),
            ),
            native(
                "configured",
                "view-done",
                "subagent.configured",
                child,
                json!({"model":"copilot-search-a","contextTier":"default","multiTurn":false}),
            ),
            native(
                "selected",
                "configured",
                "subagent.selected",
                child,
                json!({"agentName":"search-subagent","agentDisplayName":"Search Subagent"}),
            ),
            native(
                "child-model",
                "selected",
                "session.model_change",
                child,
                json!({"source":"agent","contextTier":"default","newModel":"copilot-search-a"}),
            ),
            native(
                "child-hook",
                "child-model",
                "hook.start",
                child,
                json!({"hookInvocationId":"hook","hookType":"userPromptSubmitted","input":{}}),
            ),
            native(
                "child-hook-end",
                "child-hook",
                "hook.end",
                child,
                json!({"hookInvocationId":"hook","hookType":"userPromptSubmitted","success":true}),
            ),
            native(
                "child-prompt",
                "child-hook-end",
                "user.message",
                child,
                json!({"content":"Find placeholder code."}),
            ),
            native(
                "child-system",
                "child-prompt",
                "system.message",
                child,
                json!({"content":"Placeholder system text."}),
            ),
            native(
                "child-start",
                "child-system",
                "assistant.turn_start",
                child,
                json!({"turnId":"0","parentToolCallId":CALL}),
            ),
            // Copilot reports the subagent's own context window with the subagent's `agentId`.
            native(
                "child-context",
                "child-start",
                "session.usage_info",
                child,
                json!({"currentTokens":4096,"tokenLimit":128000}),
            ),
            native(
                "child-request",
                "child-context",
                "assistant.message",
                child,
                json!({
                    "messageId":"child-message","content":"",
                    "toolRequests":[{"toolCallId":"call_grep","name":"grep","arguments":{"pattern":"placeholder"}}],
                }),
            ),
            native(
                "grep-start",
                "child-request",
                "tool.execution_start",
                child,
                json!({"toolCallId":"call_grep","toolName":"grep","arguments":{"pattern":"placeholder"}}),
            ),
            native(
                "grep-permission",
                "grep-start",
                "permission.requested",
                child,
                json!({"requestId":"permission","permissionRequest":{"kind":"read","toolCallId":"call_grep"}}),
            ),
            native(
                "grep-permitted",
                "grep-permission",
                "permission.completed",
                child,
                json!({"requestId":"permission","result":{"kind":"approved"}}),
            ),
            native(
                "grep-done",
                "grep-permitted",
                "tool.execution_complete",
                child,
                json!({"toolCallId":"call_grep","success":true,"result":{"content":"placeholder"}}),
            ),
            native(
                "child-answer",
                "grep-done",
                "assistant.message",
                child,
                json!({"messageId":"child-answer","content":"Placeholder findings."}),
            ),
            native(
                "child-end",
                "child-answer",
                "assistant.turn_end",
                child,
                json!({"turnId":"0"}),
            ),
            native(
                "completed",
                "child-end",
                "subagent.completed",
                child,
                json!({"toolCallId":CALL,"agentName":"search-subagent","agentDisplayName":"Search Subagent"}),
            ),
            native(
                "search-done",
                "completed",
                "tool.execution_complete",
                None,
                json!({"toolCallId":CALL,"success":true,"result":{"content":"Placeholder findings."}}),
            ),
        ]
    }

    /// Replaying a recorded Search Subagent through the real decoder and writers keeps the
    /// delegating turn alive: every child event is accepted under the child's own scope.
    ///
    /// The subagent's `session.usage_info` once went out on the child's writer addressed to the
    /// root thread, which the writer refused as an ownership conflict, failing the whole turn.
    #[tokio::test]
    async fn recorded_search_subagent_completes_under_its_own_scope() -> anyhow::Result<()> {
        let scope = InvocationScope::new(
            forge_provider_api::testing::root_thread("session"),
            "exchange",
        );
        let (owner, mut stream) =
            forge_provider_api::events::channel(BindingId::new("binding").unwrap(), scope.clone());
        let writer = owner.activity_writer();
        let mut decoder = CopilotEventDecoder::new(scope.clone(), ".".into())
            .with_callbacks(std::sync::Arc::new(AcceptingCallbacks))
            .with_turn_owner(owner.clone());
        let mut output = forge_provider_api::completion::ProviderCompletion {
            provider_session_id: Some("native".try_into().unwrap()),
            ..Default::default()
        };
        for event in recorded_search_subagent() {
            decoder
                .decode(&event, &mut output, &writer)
                .await
                .map_err(|error| anyhow::anyhow!("{} was refused: {error}", event.event_type))?;
        }
        let mut child_finished = false;
        while let Some(envelope) = stream.try_next()? {
            if let forge_provider_api::ProviderEvent::Agent {
                event:
                    forge_provider_api::AgentEvent::Lifecycle {
                        event: forge_provider_api::AgentLifecycleEvent::Finished { .. },
                    },
                ..
            } = &envelope.event
            {
                child_finished = true;
            }
        }
        assert!(child_finished, "the subagent never finished");
        assert!(
            output.metrics.context_usage.is_none(),
            "the subagent's context window replaced the root conversation's"
        );
        Ok(())
    }

    /// Decode the recorded events through a fresh decoder and return what it published.
    async fn replay(
        events: impl IntoIterator<Item = SessionEvent>,
    ) -> anyhow::Result<Vec<forge_provider_api::ProviderEvent>> {
        let scope = InvocationScope::new(
            forge_provider_api::testing::root_thread("session"),
            "exchange",
        );
        let (owner, mut stream) =
            forge_provider_api::events::channel(BindingId::new("binding").unwrap(), scope.clone());
        let writer = owner.activity_writer();
        let mut decoder = CopilotEventDecoder::new(scope, ".".into())
            .with_callbacks(std::sync::Arc::new(AcceptingCallbacks))
            .with_turn_owner(owner.clone());
        let mut output = forge_provider_api::completion::ProviderCompletion {
            provider_session_id: Some("native".try_into().unwrap()),
            ..Default::default()
        };
        for event in events {
            decoder
                .decode(&event, &mut output, &writer)
                .await
                .map_err(|error| anyhow::anyhow!("{} was refused: {error}", event.event_type))?;
        }
        let mut published = Vec::new();
        while let Some(envelope) = stream.try_next()? {
            published.push(envelope.event);
        }
        Ok(published)
    }

    /// Name each published subagent lifecycle by its kind and state.
    fn lifecycle(published: &[forge_provider_api::ProviderEvent]) -> Vec<String> {
        use forge_provider_api::AgentLifecycleEvent;
        published
            .iter()
            .filter_map(|event| match event {
                forge_provider_api::ProviderEvent::Agent {
                    event: forge_provider_api::AgentEvent::Lifecycle { event },
                    ..
                } => Some(match event {
                    AgentLifecycleEvent::Started { state, .. } => format!("started {state:?}"),
                    AgentLifecycleEvent::Updated { state, .. } => format!("updated {state:?}"),
                    AgentLifecycleEvent::Finished { outcome, .. } => {
                        format!("finished {outcome:?}")
                    }
                }),
                _ => None,
            })
            .collect()
    }

    /// A subagent reads `running` once its own turn starts, not `starting` until it ends.
    #[tokio::test]
    async fn recorded_search_subagent_runs_once_its_turn_starts() -> anyhow::Result<()> {
        let published = replay(recorded_search_subagent()).await?;
        assert_eq!(
            lifecycle(&published),
            ["started Starting", "updated Running", "finished Completed"]
        );
        Ok(())
    }

    /// Cancelling the delegating turn ends a synchronous subagent with it.
    ///
    /// Copilot's abort ends the root turn while the subagent's turn stays open, and reports the
    /// subagent's cancellation only when the session shuts down. Until then the subagent read
    /// `starting`, its clock kept counting, and its open tool stayed running.
    #[tokio::test]
    async fn root_abort_interrupts_a_running_synchronous_subagent() -> anyhow::Result<()> {
        let mut events = recorded_search_subagent()
            .into_iter()
            .take_while(|event| event.id != "grep-permission")
            .collect::<Vec<_>>();
        events.push(native(
            "abort",
            "grep-start",
            "abort",
            None,
            json!({"reason":"user_initiated"}),
        ));
        let published = replay(events.clone()).await?;
        assert_eq!(
            lifecycle(&published),
            [
                "started Starting",
                "updated Running",
                "finished Interrupted"
            ]
        );
        let grep_interrupted = published.iter().any(|event| {
            matches!(
                event,
                forge_provider_api::ProviderEvent::Item {
                    event: ItemEvent::Completed(ItemCompletion::ToolCall(ToolCompletion {
                        outcome: ToolOutcome::Interrupted,
                        ..
                    })),
                    ..
                }
            )
        });
        assert!(grep_interrupted, "the subagent's open tool kept running");
        // The cancellation Copilot reports at shutdown repeats the end the abort published.
        events.push(native(
            "late-completed",
            "abort",
            "subagent.completed",
            Some(CALL),
            json!({"toolCallId":CALL,"agentName":"search-subagent","cancelled":true}),
        ));
        assert_eq!(
            lifecycle(&replay(events).await?),
            [
                "started Starting",
                "updated Running",
                "finished Interrupted"
            ]
        );
        Ok(())
    }

    /// The session's compaction monitor is the only publisher of root-thread compaction.
    ///
    /// An idle `/compact` reached both the monitor and the decoder that a finished turn leaves
    /// retained. The monitor published the attempt under its host identity and the decoder
    /// published it again under the native event identity, so the transcript drew two
    /// `Context compacted` rows for one compaction.
    #[tokio::test]
    async fn root_compaction_notifications_are_left_to_the_compaction_monitor() -> anyhow::Result<()>
    {
        let published = replay([
            native(
                "compaction-start",
                "idle",
                "session.compaction_start",
                None,
                json!({"conversationTokens":649,"systemTokens":9196,"toolDefinitionsTokens":42201}),
            ),
            native(
                "compaction-complete",
                "compaction-start",
                "session.compaction_complete",
                None,
                json!({"success":true,"preCompactionTokens":52049,"postCompactionTokens":52024}),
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
