//! Track each child agent and its provider turns.
use crate::error::{Context, Result as HarnessResult, ensure};
use crate::session::provider::{EventScope, InvocationScope, NativeEventSource, ThreadScope, ThreadIdentity};
use crate::session::tools::lsp::HostFileChange;
use crate::session::{Exchange, ExchangeChange, ExchangeOpening, ExchangeOutcome, ExchangeState};
use forge_exchange::TerminalCompactionPolicy;
pub use forge_exchange::agent::AgentState;
use forge_exchange::agent::{ChildSummary, task_label};
use forge_history::{
    exchange::agent::AgentRecord,
    timeline::children::{AgentDestination, SavedChild, SavedChildTurn},
};
use forge_provider_api::agent::{AgentDescription, AgentEvent, AgentId, AgentLifecycleEvent, AgentProfile};
use forge_provider_api::turn::TurnOutcome;
use forge_provider_api::{
    BindingId, CompletedTurn, EventSequence, ExchangeId, ProviderEvent, ThreadId, TurnAddress, TurnEvent, TurnId,
};
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};
use std::collections::HashMap;

/// Track whether the original binding can still supply child events.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum AgentAvailability {
    /// The original binding can still supply child events.
    Available,
    /// Child events stopped. Keep the last reported lifecycle state.
    Unavailable,
}

/// Identify one child agent within its original connection generation.
#[derive(Clone, Debug, Deserialize, Eq, Hash, PartialEq, Serialize)]
pub struct AgentKey {
    binding_id: BindingId,
    agent_id: AgentId,
}
impl AgentKey {
    /// Qualify an opaque child ID by its original provider generation.
    pub(crate) fn new(binding_id: BindingId, agent_id: AgentId) -> Self {
        Self {
            binding_id,
            agent_id,
        }
    }

    /// Opaque history identity. A saved destination cannot be used as a binding.
    pub(crate) fn history_key(&self) -> super::ChildHistoryKey {
        let identity = serde_json::to_vec(self).expect("serializable child key");
        super::ChildHistoryKey(format!("{:x}", Sha256::digest(identity)))
    }

    /// Get the original connection generation.
    pub fn binding_id(&self) -> &BindingId {
        &self.binding_id
    }
    /// Get the native child's registered normalized identity.
    pub fn agent_id(&self) -> &AgentId {
        &self.agent_id
    }

    fn exchange_id(&self, turn_id: &TurnId) -> String {
        serde_json::to_string(&(self, turn_id))
            .expect("checked identity serialization is infallible")
    }
}

/// The child identity conflicts with its registered binding or parent.
#[derive(Debug, thiserror::Error)]
#[error("child identity conflicts with its registered binding or parent")]
pub(crate) struct AgentIdentityError;

crate::error::external_sources!(AgentIdentityError);

/// Record the child's metadata and latest event independently of its exchanges.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
struct AgentInfo {
    key: AgentKey,
    parent_scope: InvocationScope,
    parent_agent_id: Option<AgentId>,
    description: AgentDescription,
    thread_id: Option<ThreadId>,
    #[serde(rename = "owner")]
    thread_identity: Option<ThreadIdentity>,
    state: AgentState,
    availability: AgentAvailability,
    created_at_ms: i64,
    updated_at_ms: i64,
    #[serde(rename = "publication")]
    last_event: Option<AgentEventStamp>,
}

/// Keep a child agent's metadata and the exchange for each of its turns.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(try_from = "StoredAgent")]
pub struct Agent {
    #[serde(flatten)]
    info: AgentInfo,
    exchanges: Vec<Exchange>,
    #[serde(skip)]
    turn_positions: HashMap<TurnId, usize>,
    #[serde(skip)]
    history_key: super::ChildHistoryKey,
    #[serde(skip)]
    measurements: super::measurements::Measurements,
}

impl PartialEq for Agent {
    /// Compare published fields independently of lookup indexes and measurements.
    fn eq(&self, other: &Self) -> bool {
        let Self {
            info,
            exchanges,
            turn_positions: _,
            history_key: _,
            measurements: _,
        } = self;
        *info == other.info && *exchanges == other.exchanges
    }
}

impl Agent {
    /// Register a child from its parent's provider lifecycle event.
    pub(crate) fn registered(
        key: AgentKey,
        parent_scope: InvocationScope,
        event: &AgentEvent,
        now_ms: i64,
    ) -> HarnessResult<Self> {
        let AgentEvent::Lifecycle { event } = event else {
            crate::error::bail!("native child association preceded its lifecycle");
        };
        let (description, _) = lifecycle(event);
        let info = AgentInfo {
            key,
            parent_scope,
            parent_agent_id: description.parent_agent_id.clone(),
            description: description.clone(),
            thread_id: description.thread_id.clone(),
            thread_identity: None,
            state: AgentState::Unknown,
            availability: AgentAvailability::Available,
            created_at_ms: now_ms,
            updated_at_ms: now_ms,
            last_event: None,
        };
        Self::from_parts(info, Vec::new()).map_err(Into::into)
    }

    /// Restore a child from the selected exchange's saved rows without an active provider binding.
    pub(in crate::session) fn from_saved(
        saved: SavedChild,
        key: &super::ChildHistoryKey,
        exchange: &ExchangeId,
    ) -> HarnessResult<Self> {
        let info: AgentInfo = serde_json::from_str(&saved.identity_json)?;
        ensure!(info.key.history_key() == *key, "native child changed identity");

        let mut exchanges = Vec::with_capacity(saved.turns.len());
        let mut positions = HashMap::with_capacity(saved.turns.len());
        let mut terminal = Vec::with_capacity(saved.turns.len());
        for turn in saved.turns {
            let SavedChildTurn { id, address, started_at_ms, result_json, host_changes_json } = turn;
            let position = exchanges.len();
            let ordinal = u64::try_from(position)? + 1;
            exchanges.push(info.open_turn_exchange(address, ordinal, started_at_ms)?);
            positions.insert(id, position);
            terminal.push((result_json, host_changes_json));
        }
        restore_items(&mut exchanges, &positions, saved.messages, saved.tools)?;
        for (exchange, (result, host_changes)) in exchanges.iter_mut().zip(terminal) {
            restore_terminal(exchange, result.as_deref(), host_changes.as_deref())?;
        }

        let mut agent = Self::from_parts(info, exchanges)?;
        ensure!(
            &agent.parent_scope().exchange_id == exchange,
            "native child crossed its original invocation"
        );
        agent.retire();
        Ok(agent)
    }

    /// Borrow retained turns and encode child metadata for the parent transaction.
    pub(in crate::session) fn settlement_record<'a>(
        &'a self,
        summary: &'a ChildSummary,
        parent_key: Option<super::ChildHistoryKey>,
        origin_turn_id: i64,
    ) -> HarnessResult<AgentRecord<'a>> {
        Ok(AgentRecord {
            summary,
            parent_key,
            origin_turn_id,
            binding_id: self.key().binding_id(),
            native_id: self.key().agent_id(),
            thread_id: self.thread_id(),
            identity_json: serde_json::to_string(&self.info)?,
            description: self.description(),
            exchanges: self.exchanges(),
            updated_at_ms: self.updated_at_ms(),
        })
    }

    /// Apply an event in sequence to the matching child or its turn.
    pub(crate) fn update(
        &mut self,
        source: &NativeEventSource,
        scope: &EventScope,
        event: &ProviderEvent,
        now_ms: i64,
    ) -> HarnessResult<Option<ExchangeChange>> {
        ensure!(
            source.binding_id == self.info.key.binding_id,
            "native child binding mismatch"
        );
        // Stop freezes the displayed clock before collection. Keep accepting
        // ordered evidence from the original binding until the session state retires it.
        if let Some(last) = self.info.last_event
            && source.sequence <= last.sequence
        {
            return Ok(None);
        }
        let stamp = AgentEventStamp {
            sequence: source.sequence,
            event_at_ms: now_ms.max(self.info.updated_at_ms),
        };
        let change = match event {
            ProviderEvent::Provider { .. } => return Ok(None),
            _ if source.sequence.get() == 0 => return Err(AgentIdentityError.into()),
            ProviderEvent::Agent { agent_id, event } => {
                ensure!(
                    agent_id == self.key().agent_id()
                        && scope.invocation() == Some(self.parent_scope()),
                    "native lifecycle crosses parent identity"
                );
                let mut info = self.info.clone();
                info.refine(event)?;
                info.validate_identity()?;
                self.info = info;
                ExchangeChange::Unchanged
            }
            ProviderEvent::Thread { thread_id, .. } => {
                if let Some(thread) = self.info.new_thread_identity(thread_id, scope.thread_id())? {
                    self.info.thread_identity = Some(thread);
                }
                ExchangeChange::Unchanged
            }
            ProviderEvent::Turn {
                thread_id, turn_id, ..
            }
            | ProviderEvent::Item {
                thread_id, turn_id, ..
            } => {
                let new_thread = self.info.new_thread_identity(thread_id, scope.thread_id())?;
                let invocation = scope
                    .invocation()
                    .context("child turn requires an invocation")?;
                ensure!(
                    invocation.exchange_id == self.parent_scope().exchange_id
                        && invocation.turn_id == *turn_id,
                    "native child event crosses the registered turn"
                );
                let address = TurnAddress {
                    scope: invocation.clone(),
                    thread_id: thread_id.clone(),
                    turn_id: turn_id.clone(),
                };
                let change = self.update_turn(address, event, now_ms)?;
                if let Some(thread) = new_thread {
                    self.info.thread_identity = Some(thread);
                }
                change
            }
        };
        self.info.updated_at_ms = stamp.event_at_ms;
        self.info.last_event = Some(stamp);
        Ok(Some(change))
    }

    /// Freeze live clocks without fabricating a terminal native outcome.
    pub(crate) fn retire(&mut self) {
        if !matches!(self.info.state, AgentState::Finished(_))
            || self
                .exchanges
                .iter()
                .any(|exchange| !exchange.is_finished())
        {
            self.info.availability = AgentAvailability::Unavailable;
        }
    }

    /// Attach a host decision only to the invocation that actually requested it.
    pub(crate) fn record_approval(
        &mut self,
        scope: &EventScope,
        event: &crate::session::provider::HostEvent,
        now_ms: i64,
    ) -> HarnessResult<bool> {
        let crate::session::provider::HostEvent::PermissionApproval { event, .. } = event else {
            return Ok(false);
        };
        let Some(invocation) = scope.invocation() else {
            return Ok(false);
        };
        let Some(&position) = self.turn_positions.get(&invocation.turn_id) else {
            return Ok(false);
        };
        if !self.exchanges[position].has_invocation(invocation) {
            return Ok(false);
        }
        let Some(exchange) = self.exchange_at_mut(position) else {
            return Ok(false);
        };
        Ok(exchange.record_approval(scope, event, now_ms)?)
    }

    /// Record a host file change on its matching child turn for live display.
    pub(crate) fn record_file_change(&mut self, change: &HostFileChange) -> HarnessResult<()> {
        ensure!(
            self.parent_scope().exchange_id == change.scope.exchange_id,
            "native file change crosses exchange"
        );
        let thread_id = &change.scope.thread_id;
        let new_thread = self.info.new_thread_identity(thread_id, thread_id)?;
        if let Some(&position) = self.turn_positions.get(&change.scope.turn_id) {
            let matches = {
                let exchange = &self.exchanges[position];
                exchange.has_invocation(&change.scope)
                    && change.native_item_id.as_ref().is_none_or(|item| {
                        exchange
                            .turn
                            .iter()
                            .any(|turn| exchange.tool(turn.id(), item).is_some())
                    })
            };
            if matches {
                let mut display_change = change.clone();
                display_change.reservation = None;
                if let Some(exchange) = self.exchange_at_mut(position) {
                    exchange.record_host_file_change(&display_change)?;
                }
            }
        }
        if let Some(thread) = new_thread {
            self.info.thread_identity = Some(thread);
        }
        Ok(())
    }

    /// Borrow the child's exchanges and display metadata for inspection.
    pub(crate) fn view(&self) -> forge_transcript::agent::ChildView<'_> {
        forge_transcript::agent::ChildView {
            id: self.storage_id(),
            parent_exchange_id: &self.parent_scope().exchange_id,
            name: self.label(),
            model: self.model_label(),
            task: self.description().task.as_deref(),
            state: self.state(),
            unavailable_at_ms: (self.availability() == AgentAvailability::Unavailable)
                .then(|| self.last_event_at_ms()),
            exchanges: self.exchanges(),
        }
    }

    /// Use the native label only for presentation.
    pub(crate) fn label(&self) -> &str {
        [
            self.description().nickname.as_deref(),
            self.description().definition.as_deref(),
        ]
        .into_iter()
        .flatten()
        .find(|name| !name.trim().is_empty())
        .unwrap_or(self.key().agent_id().as_str())
    }

    /// Get the task label without the native root path prefix.
    pub(crate) fn task_label(&self) -> &str {
        task_label(self.label())
    }

    /// Prefer the child's most recent resolved turn over its launch metadata.
    pub(crate) fn model_label(&self) -> Option<String> {
        let model = self.measurements.totals(&self.exchanges).model;
        self.model_label_for(model.as_deref(), " ")
    }

    /// Format the model and any reported reasoning effort for that model.
    pub(crate) fn model_label_for(
        &self,
        resolved: Option<&str>,
        separator: &str,
    ) -> Option<String> {
        let description = self.description();
        let model = resolved.or(description.model.as_deref());
        let effort = description.reasoning_effort.as_deref().filter(|_| {
            description
                .model
                .as_deref()
                .is_none_or(|id| Some(id) == model)
        });
        let label = [model, effort]
            .into_iter()
            .flatten()
            .map(str::trim)
            .filter(|part| !part.is_empty())
            .collect::<Vec<_>>()
            .join(separator);
        (!label.is_empty()).then_some(label)
    }

    /// Get the exact original binding and agent identity.
    pub fn key(&self) -> &AgentKey {
        &self.info.key
    }
    /// Get the original trusted delegating invocation, including nested parent identity.
    pub fn parent_scope(&self) -> &InvocationScope {
        &self.info.parent_scope
    }
    /// Get the trusted native parent identity when supplied independently of turn metadata.
    pub fn parent_agent_id(&self) -> Option<&AgentId> {
        self.info.parent_agent_id.as_ref()
    }
    /// Get independently refined native description fields.
    pub fn description(&self) -> &AgentDescription {
        &self.info.description
    }
    /// Get the positively associated child conversation when available.
    pub fn thread_id(&self) -> Option<&ThreadId> {
        self.info.thread_id.as_ref()
    }
    /// Get the provider's latest reported agent state.
    pub fn state(&self) -> AgentState {
        self.info.state
    }
    /// Check whether the original binding still supplies child events.
    pub fn availability(&self) -> AgentAvailability {
        self.info.availability
    }
    /// Get independently owned child exchanges in admission order.
    pub fn exchanges(&self) -> &[Exchange] {
        &self.exchanges
    }

    /// Borrow a child exchange only when it owns the full turn address.
    pub(crate) fn exchange_for_turn(&self, turn: &TurnAddress) -> Option<&Exchange> {
        let &position = self.turn_positions.get(&turn.turn_id)?;
        let exchange = &self.exchanges[position];
        exchange.has_turn(turn).then_some(exchange)
    }

    fn exchange_at_mut(&mut self, position: usize) -> Option<&mut Exchange> {
        let exchange = self.exchanges.get_mut(position)?;
        self.measurements.mark(position);
        Some(exchange)
    }

    /// Assemble a complete child from one committed read snapshot.
    fn from_parts(
        info: AgentInfo,
        exchanges: Vec<Exchange>,
    ) -> Result<Self, AgentIdentityError> {
        info.validate()?;
        let turn_positions = index_saved_turns(&info, &exchanges)?;
        let history_key = info.key.history_key();
        Ok(Self {
            info,
            measurements: super::measurements::Measurements::new(exchanges.len()),
            exchanges,
            turn_positions,
            history_key,
        })
    }

    /// Select an ordinary append whose bytes cannot change parent status or totals.
    /// Late output can change the final activity timestamp.
    pub(crate) fn streaming_exchange(&self, change: &ExchangeChange) -> Option<&Exchange> {
        if self.availability() != AgentAvailability::Available
            || matches!(self.state(), AgentState::Finished(_))
        {
            return None;
        }
        match change {
            ExchangeChange::Message(edit) if edit.append_from.is_some() && !edit.layout_changed => {
                let exchange = self.exchange_for_turn(&edit.turn)?;
                edit.message(exchange)?.kind().is_assistant_prose().then_some(exchange)
            }
            ExchangeChange::Tool(crate::session::ToolEdit::Append(output)) => {
                self.exchange_for_turn(&output.call.turn)
            }
            _ => None,
        }
    }

    /// Summarize the child's latest reported status and work.
    pub(crate) fn summary(&self) -> ChildSummary {
        let measurements = self.measurements.totals(&self.exchanges);
        let state = match (self.availability(), self.state()) {
            (_, state @ AgentState::Finished(_)) => state,
            (AgentAvailability::Unavailable, _) => AgentState::Unknown,
            (_, state) => state,
        };
        ChildSummary {
            key: self.storage_id(),
            native_id: Some(self.key().agent_id().clone()),
            name: self.task_label().to_owned(),
            profile: self.description().definition.as_deref().map(str::to_owned),
            profile_pending: matches!(state, AgentState::Active(_))
                && self.description().definition.is_pending(),
            model: self.model_label_for(measurements.model.as_deref(), " · "),
            state,
            started: self.created_at_ms(),
            finished: matches!(state, AgentState::Finished(_))
                .then(|| self.last_event_at_ms()),
            totals: measurements.totals,
            line_counts: measurements.line_counts,
            has_plan_edits: measurements.has_plan_edits,
        }
    }

    /// Get the address and label used when selecting this child for inspection.
    pub(crate) fn destination(&self) -> AgentDestination {
        let state = self.state();
        AgentDestination {
            id: self.storage_id(),
            parent_exchange: self.parent_scope().exchange_id.as_str().to_owned(),
            nickname: self.label().to_owned(),
            state: if self.availability() == AgentAvailability::Unavailable
                && !matches!(state, AgentState::Finished(_))
            {
                "incomplete"
            } else {
                state.label()
            },
            created_at_ms: self.created_at_ms(),
        }
    }

    /// Get the first positive native association time.
    pub fn created_at_ms(&self) -> i64 {
        self.info.created_at_ms
    }
    /// Get the last provider event time, excluding later host updates.
    pub fn last_event_at_ms(&self) -> i64 {
        self.info.last_event_at_ms()
    }
    /// Get the latest child record timestamp.
    pub fn updated_at_ms(&self) -> i64 {
        self.info.updated_at_ms
    }
    /// Get a deterministic transport identity without concatenating or decoding IDs.
    pub fn storage_id(&self) -> String {
        self.history_key.0.clone()
    }

    /// Keep one independent display exchange for each positively identified native turn.
    fn update_turn(
        &mut self,
        address: TurnAddress,
        event: &ProviderEvent,
        now_ms: i64,
    ) -> HarnessResult<ExchangeChange> {
        let Some(&position) = self.turn_positions.get(&address.turn_id) else {
            return self.start_turn(address, event);
        };
        ensure!(
            self.exchanges[position].has_turn(&address),
            "native child turn changed ownership"
        );
        let exchange = &mut self.exchanges[position];
        let change = if let ProviderEvent::Turn {
            event: TurnEvent::Completed(completed),
            ..
        } = event
        {
            finish_child_exchange(exchange, &address, completed, now_ms)?
        } else {
            exchange.update(&address.scope.into(), event, now_ms, Vec::new())?
        };
        let path_change = match &change {
            ExchangeChange::Terminal(_) => true,
            ExchangeChange::Tool(crate::session::ToolEdit::Lifecycle(edit)) => exchange
                .tool_history_record(&edit.call)
                .is_some_and(|(_, tool, _)| tool.kind == "file_change"),
            ExchangeChange::Tool(crate::session::ToolEdit::FileChanges(_)) => true,
            _ => false,
        };
        if path_change {
            self.measurements.mark(position);
        } else if !matches!(change, ExchangeChange::Unchanged | ExchangeChange::Message(_)
            | ExchangeChange::Tool(crate::session::ToolEdit::Append(_)))
        {
            self.measurements.mark_metrics(position);
        }
        Ok(change)
    }

    fn start_turn(
        &mut self,
        address: TurnAddress,
        event: &ProviderEvent,
    ) -> HarnessResult<ExchangeChange> {
        let ProviderEvent::Turn {
            event: TurnEvent::Started(start),
            ..
        } = event
        else {
            crate::error::bail!("native child turn has no start");
        };
        let position = self.exchanges.len();
        let turn_id = address.turn_id.clone();
        let exchange = self.info.open_turn_exchange(
            address,
            u64::try_from(position)? + 1,
            start.started_at_ms,
        )?;
        self.turn_positions.insert(turn_id, position);
        self.measurements.mark(position);
        self.exchanges.push(exchange);
        Ok(ExchangeChange::Started {
            resumed_steering: false,
        })
    }
}

impl AgentInfo {
    /// Validate stored header facts before using them for an addressed mutation.
    fn validate(&self) -> Result<(), AgentIdentityError> {
        self.validate_identity()?;
        if self.last_event.as_ref().map_or(
            self.state != AgentState::Unknown,
            |event| event.sequence.get() == 0,
        ) {
            return Err(AgentIdentityError);
        }
        Ok(())
    }

    /// Get the provider timestamp used when child activity stops.
    fn last_event_at_ms(&self) -> i64 {
        self.last_event
            .as_ref()
            .map_or(self.created_at_ms, |event| event.event_at_ms)
    }

    /// Start a child exchange with the stored identity shared by live and saved turns.
    fn open_turn_exchange(
        &self,
        address: TurnAddress,
        ordinal: u64,
        started_at_ms: i64,
    ) -> HarnessResult<Exchange> {
        let id = self.key.exchange_id(&address.turn_id);
        let thread = address.scope.thread();
        let turn_id = format!("{id}:turn:1");
        let mut exchange = Exchange::retained_root(
            id,
            thread.session_id().to_string(),
            ordinal,
            String::new(),
            ExchangeOpening::NativeAgent,
            ExchangeState::Running,
            started_at_ms,
        )?;
        exchange.agent_id = thread.agent_id().to_string();
        // The invocation still names the parent exchange.
        exchange.turn.push(forge_exchange::turn::Turn::new(
            turn_id,
            address,
            started_at_ms,
        ));
        exchange.index_turns();
        Ok(exchange)
    }

    /// Check the registered thread ID and decode the identity on its first event.
    fn new_thread_identity(
        &self,
        thread_id: &ThreadId,
        scoped_thread_id: &ThreadId,
    ) -> HarnessResult<Option<ThreadIdentity>> {
        ensure!(
            self.thread_id.as_ref() == Some(thread_id) && scoped_thread_id == thread_id,
            "native child event crosses the registered thread"
        );
        if self.thread_identity.is_some() {
            return Ok(None);
        }

        let thread = ThreadIdentity::from_thread_id(thread_id)?;
        let parent = self.parent_scope.thread();
        if thread.thread_id() != *thread_id
            || thread.is_root()
            || thread.session_id() != parent.session_id()
            || thread == parent
        {
            return Err(AgentIdentityError.into());
        }
        Ok(Some(thread))
    }

    /// Merge newly reported metadata, keeping fields absent from the event.
    fn refine(&mut self, event: &AgentEvent) -> HarnessResult<()> {
        let thread = match event {
            AgentEvent::ThreadResolved { thread_id } => Some(thread_id),
            AgentEvent::Interaction(_) => None,
            AgentEvent::Lifecycle { event } => {
                let (agent, state) = lifecycle(event);
                if !matches!(self.state, AgentState::Finished(_)) {
                    self.state = state;
                }
                if let Some(parent) = &agent.parent_agent_id {
                    ensure!(
                        self.parent_agent_id.as_ref().is_none_or(|id| id == parent),
                        "native child parent changed"
                    );
                    self.parent_agent_id = Some(parent.clone());
                    self.description.parent_agent_id = Some(parent.clone());
                }
                if let Some(link) = &agent.delegation {
                    ensure!(
                        self.description.delegation.as_ref().is_none_or(|old| old
                            .parent_item_id
                            .is_none()
                            || link.parent_item_id.is_none()
                            || old.parent_item_id == link.parent_item_id),
                        "native child delegation changed"
                    );
                    if self.description.delegation.is_none() || link.parent_item_id.is_some() {
                        self.description.delegation = Some(link.clone());
                    }
                }
                if agent.model.is_some() {
                    self.description.model.clone_from(&agent.model);
                    self.description
                        .reasoning_effort
                        .clone_from(&agent.reasoning_effort);
                } else if agent.reasoning_effort.is_some() {
                    self.description
                        .reasoning_effort
                        .clone_from(&agent.reasoning_effort);
                }
                if agent.definition.as_deref().is_some() {
                    self.description.definition.clone_from(&agent.definition);
                } else if self.description.definition.is_pending()
                    && (matches!(self.state, AgentState::Finished(_))
                        || matches!(event, AgentLifecycleEvent::Updated { .. })
                            && agent.definition == AgentProfile::Unavailable)
                {
                    self.description.definition = AgentProfile::Unavailable;
                }
                if agent.nickname.is_some() {
                    self.description.nickname.clone_from(&agent.nickname);
                }
                if agent.task.is_some() {
                    self.description.task.clone_from(&agent.task);
                }
                agent.thread_id.as_ref()
            }
        };
        if let Some(thread) = thread {
            ensure!(
                self.thread_id.as_ref().is_none_or(|id| id == thread),
                "native child conversation changed"
            );
            self.thread_id.get_or_insert_with(|| thread.clone());
            self.description.thread_id.get_or_insert_with(|| thread.clone());
        }
        Ok(())
    }

    fn validate_identity(&self) -> Result<(), AgentIdentityError> {
        if self.parent_agent_id.as_ref() == Some(&self.key.agent_id) {
            return Err(AgentIdentityError);
        }
        if self
            .description
            .parent_agent_id
            .as_ref()
            .is_some_and(|parent| Some(parent) != self.parent_agent_id.as_ref())
        {
            return Err(AgentIdentityError);
        }
        if let Some(delegation) = &self.description.delegation
            && !self
                .parent_scope
                .matches_turn(&delegation.parent_thread_id, &delegation.parent_turn_id)
        {
            return Err(AgentIdentityError);
        }
        if self
            .description
            .thread_id
            .as_ref()
            .is_some_and(|thread| self.thread_id.as_ref() != Some(thread))
        {
            return Err(AgentIdentityError);
        }
        if let Some(thread) = &self.thread_identity {
            let parent = self.parent_scope.thread();
            if thread.session_id() != parent.session_id()
                || thread == &parent
                || self.thread_id.as_ref() != Some(&thread.thread_id())
            {
                return Err(AgentIdentityError);
            }
        }
        Ok(())
    }
}

/// Record the last applied provider event.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
struct AgentEventStamp {
    sequence: EventSequence,
    #[serde(rename = "observed_at_ms")]
    event_at_ms: i64,
}

#[derive(Deserialize)]
struct StoredAgent {
    #[serde(flatten)]
    info: AgentInfo,
    exchanges: Vec<Exchange>,
}
impl TryFrom<StoredAgent> for Agent {
    type Error = AgentIdentityError;
    /// Validate persisted ancestry and owned exchanges through the same domain contract.
    fn try_from(value: StoredAgent) -> Result<Self, Self::Error> {
        Self::from_parts(value.info, value.exchanges)
    }
}

fn restore_items(
    exchanges: &mut [Exchange],
    positions: &HashMap<i64, usize>,
    messages: Vec<forge_history::message::SavedMessageRow>,
    tools: Vec<forge_history::tool::runtime::SavedTool>,
) -> HarnessResult<()> {
    let mut messages = messages.into_iter().peekable();
    for tool in tools {
        // Both queries sort by display time and row ID. Messages come first on ties.
        while messages
            .peek()
            .is_some_and(|row| row.message.opened_at_ms() <= tool.display_at_ms)
        {
            let row = messages.next().expect("message was peeked");
            let position = positions.get(&row.turn_id).context("saved message has no child turn")?;
            exchanges[*position].restore_saved_message(0, row.message)?;
        }
        let position = positions.get(&tool.turn_id).context("saved tool has no child turn")?;
        if let Some(snapshot) = tool.snapshot {
            exchanges[*position].restore_saved_tool(
                0,
                &tool.item_id,
                snapshot.tool,
                snapshot.execution,
            )?;
        }
    }
    for row in messages {
        let position = positions.get(&row.turn_id).context("saved message has no child turn")?;
        exchanges[*position].restore_saved_message(0, row.message)?;
    }
    Ok(())
}

fn restore_terminal(
    exchange: &mut Exchange,
    result: Option<&str>,
    host_changes: Option<&str>,
) -> HarnessResult<()> {
    if let Some(json) = host_changes {
        let (approvals, files): (
            Vec<forge_exchange::approval::PermissionApprovalEvent>,
            Vec<forge_exchange::HostFileChange>,
        ) = serde_json::from_str(json)?;
        for event in approvals {
            exchange.retain_approval_terminal(&event)?;
        }
        for file in files {
            exchange.record_host_file_change(&file)?;
        }
    }
    if let Some(json) = result {
        let completed: CompletedTurn = serde_json::from_str(json)?;
        let address = exchange.turn[0].provider().clone();
        finish_child_exchange(exchange, &address, &completed, completed.result().completed_at_ms())?;
    }
    Ok(())
}

fn finish_child_exchange(
    exchange: &mut Exchange,
    address: &TurnAddress,
    completed: &CompletedTurn,
    now_ms: i64,
) -> HarnessResult<ExchangeChange> {
    let change = exchange.edit(&address.scope)?.apply_terminal(
        address,
        completed,
        now_ms,
        TerminalCompactionPolicy::Preserve,
        |_, _| Ok::<_, crate::HarnessError>(Some(Vec::new())),
    )?;
    let outcome = match completed.result().outcome() {
        TurnOutcome::Completed { .. } => ExchangeOutcome::Complete,
        TurnOutcome::Interrupted => ExchangeOutcome::Interrupted,
        TurnOutcome::Unknown => ExchangeOutcome::Unknown,
        TurnOutcome::Failed { .. } => ExchangeOutcome::Failed,
    };
    exchange.finish(outcome, completed.result().completed_at_ms())?;
    Ok(change)
}

/// Validate each saved exchange while building its turn index.
fn index_saved_turns(
    info: &AgentInfo,
    exchanges: &[Exchange],
) -> Result<HashMap<TurnId, usize>, AgentIdentityError> {
    let mut positions = HashMap::with_capacity(exchanges.len());
    if exchanges.is_empty() {
        return Ok(positions);
    }
    let Some(thread) = info.thread_identity.as_ref().filter(|_| info.last_event.is_some()) else {
        return Err(AgentIdentityError);
    };
    for (position, exchange) in exchanges.iter().enumerate() {
        let [turn] = exchange.turn.as_slice() else {
            return Err(AgentIdentityError);
        };
        let address = turn.provider();
        let ordinal = u64::try_from(position)
            .ok()
            .and_then(|position| position.checked_add(1));
        if Some(exchange.ordinal) != ordinal
            || exchange.opening != ExchangeOpening::NativeAgent
            || exchange.id != info.key.exchange_id(&address.turn_id)
            || exchange.session_id != thread.session_id().as_str()
            || exchange.agent_id != thread.agent_id().as_str()
            || info.thread_id.as_ref() != Some(&address.thread_id)
            || thread != &address.scope.thread()
            || address.scope.exchange_id != info.parent_scope.exchange_id
            || positions.insert(address.turn_id.clone(), position).is_some()
        {
            return Err(AgentIdentityError);
        }
    }
    Ok(positions)
}

/// Separate the native execution outcome from the child's conversation metadata.
fn lifecycle(event: &AgentLifecycleEvent) -> (&AgentDescription, AgentState) {
    match event {
        AgentLifecycleEvent::Started { agent, state }
        | AgentLifecycleEvent::Updated { agent, state } => {
            (agent, AgentState::Active(*state))
        }
        AgentLifecycleEvent::Finished { agent, outcome } => {
            (agent, AgentState::Finished(*outcome))
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use forge_provider_api::agent::AgentActiveState;
    use forge_provider_api::host_tools::ToolCallId;
    use forge_provider_api::turn::TurnStarted;
    use forge_provider_api::{ProviderChangeKind, ProviderChangeSet, ProviderFileChange};
    use std::sync::Arc;

    fn fixture_agent() -> (
        Agent,
        BindingId,
        AgentId,
        ThreadId,
        InvocationScope,
        ThreadIdentity,
    ) {
        let binding = BindingId::new("binding-alpha").expect("binding");
        let agent_id = AgentId::new("child-scout").expect("agent");
        let parent_thread = ThreadIdentity::root("session-orchard");
        let parent_scope = InvocationScope::new(parent_thread, "exchange-1");
        let child_thread =
            ThreadIdentity::new("session-orchard".into(), agent_id.clone()).expect("child thread");
        let thread_id = child_thread.thread_id();
        let description = AgentDescription {
            model: Some("model-a".to_owned()),
            reasoning_effort: None,
            parent_agent_id: None,
            delegation: None,
            thread_id: Some(thread_id.clone()),
            definition: AgentProfile::Known("explorer".to_owned()),
            nickname: Some("Scout".to_owned()),
            task: None,
        };
        let start_event = AgentEvent::Lifecycle {
            event: AgentLifecycleEvent::Started {
                agent: Arc::new(description),
                state: AgentActiveState::Running,
            },
        };
        let key = AgentKey::new(binding.clone(), agent_id.clone());
        let agent = Agent::registered(key, parent_scope.clone(), &start_event, 100)
            .expect("registered child");
        (
            agent,
            binding,
            agent_id,
            thread_id,
            parent_scope,
            child_thread,
        )
    }

    #[test]
    fn child_sequence_ignores_duplicates_and_out_of_order_without_hashing() {
        let (mut agent, binding, agent_id, thread_id, parent_scope, _) = fixture_agent();
        let started = ProviderEvent::Agent {
            agent_id: agent_id.clone(),
            event: AgentEvent::Lifecycle {
                event: AgentLifecycleEvent::Started {
                    agent: Arc::new(AgentDescription {
                        model: Some("model-a".to_owned()),
                        reasoning_effort: None,
                        parent_agent_id: None,
                        delegation: None,
                        thread_id: Some(thread_id.clone()),
                        definition: AgentProfile::Known("explorer".to_owned()),
                        nickname: Some("Scout".to_owned()),
                        task: None,
                    }),
                    state: AgentActiveState::Running,
                },
            },
        };
        let source_2 = NativeEventSource {
            binding_id: binding.clone(),
            sequence: EventSequence::new(2),
        };
        assert!(
            agent
                .update(&source_2, &parent_scope.clone().into(), &started, 200)
                .expect("first event")
                .is_some()
        );
        // Same sequence with a different payload is silently ignored (monotonic guard, no fingerprint check).
        let updated = ProviderEvent::Agent {
            agent_id: agent_id.clone(),
            event: AgentEvent::Lifecycle {
                event: AgentLifecycleEvent::Updated {
                    agent: Arc::new(AgentDescription {
                        model: Some("model-b".to_owned()),
                        reasoning_effort: None,
                        parent_agent_id: None,
                        delegation: None,
                        thread_id: Some(thread_id),
                        definition: AgentProfile::Unavailable,
                        nickname: Some("Scout-Renamed".to_owned()),
                        task: None,
                    }),
                    state: AgentActiveState::Waiting,
                },
            },
        };
        assert!(
            agent
                .update(&source_2, &parent_scope.clone().into(), &updated, 250)
                .expect("duplicate sequence ignored")
                .is_none()
        );
        // Earlier sequence is also ignored.
        let source_1 = NativeEventSource {
            binding_id: binding,
            sequence: EventSequence::new(1),
        };
        assert!(
            agent
                .update(&source_1, &parent_scope.into(), &updated, 260)
                .expect("stale sequence ignored")
                .is_none()
        );
        assert_eq!(agent.label(), "Scout");
        assert_eq!(
            agent.state(),
            AgentState::Active(AgentActiveState::Running)
        );
    }

    #[test]
    fn legacy_agent_json_with_fingerprint_and_pending_changes_deserializes() {
        let (mut agent, binding, agent_id, thread_id, parent_scope, _) = fixture_agent();
        let started = ProviderEvent::Agent {
            agent_id,
            event: AgentEvent::Lifecycle {
                event: AgentLifecycleEvent::Started {
                    agent: Arc::new(AgentDescription {
                        model: None,
                        reasoning_effort: None,
                        parent_agent_id: None,
                        delegation: None,
                        thread_id: Some(thread_id),
                        definition: AgentProfile::Unavailable,
                        nickname: Some("Scout".to_owned()),
                        task: None,
                    }),
                    state: AgentActiveState::Running,
                },
            },
        };
        agent
            .update(
                &NativeEventSource {
                    binding_id: binding,
                    sequence: EventSequence::new(1),
                },
                &parent_scope.into(),
                &started,
                150,
            )
            .expect("update");
        let mut value = serde_json::to_value(&agent).expect("serialize");
        value["publication"]["fingerprint"] = serde_json::json!(vec![0u8; 32]);
        value["pending_file_changes"] = serde_json::json!([]);
        let decoded: Agent = serde_json::from_value(value).expect("deserialize legacy");
        assert_eq!(decoded, agent);
    }

    #[test]
    fn wrong_parent_leaves_record_unchanged() {
        let (mut agent, binding, agent_id, thread_id, parent_scope, child_thread) = fixture_agent();
        let started = ProviderEvent::Agent {
            agent_id,
            event: AgentEvent::Lifecycle {
                event: AgentLifecycleEvent::Started {
                    agent: Arc::new(AgentDescription {
                        model: None,
                        reasoning_effort: None,
                        parent_agent_id: None,
                        delegation: None,
                        thread_id: Some(thread_id.clone()),
                        definition: AgentProfile::Unavailable,
                        nickname: Some("Scout".to_owned()),
                        task: None,
                    }),
                    state: AgentActiveState::Running,
                },
            },
        };
        agent
            .update(
                &NativeEventSource {
                    binding_id: binding.clone(),
                    sequence: EventSequence::new(1),
                },
                &parent_scope.into(),
                &started,
                150,
            )
            .expect("update");
        let before = agent.clone();
        // Wrong exchange_id on child turn must fail without mutating info or exchanges.
        let bad_scope = InvocationScope::new(child_thread, "exchange-other");
        let bad_turn = ProviderEvent::Turn {
            thread_id,
            turn_id: bad_scope.turn_id.clone(),
            event: TurnEvent::Started(TurnStarted {
                started_at_ms: 200,
                native_turn_id: None,
            }),
        };
        assert!(
            agent
                .update(
                    &NativeEventSource {
                        binding_id: binding,
                        sequence: EventSequence::new(2),
                    },
                    &bad_scope.into(),
                    &bad_turn,
                    200,
                )
                .is_err()
        );
        assert_eq!(agent, before);
        assert!(agent.exchanges().is_empty());
    }

    #[test]
    fn child_file_change_records_on_matching_turn_without_pending_queue() {
        let (mut agent, binding, agent_id, thread_id, parent_scope, child_thread) = fixture_agent();
        let started = ProviderEvent::Agent {
            agent_id,
            event: AgentEvent::Lifecycle {
                event: AgentLifecycleEvent::Started {
                    agent: Arc::new(AgentDescription {
                        model: None,
                        reasoning_effort: None,
                        parent_agent_id: None,
                        delegation: None,
                        thread_id: Some(thread_id.clone()),
                        definition: AgentProfile::Unavailable,
                        nickname: Some("Scout".to_owned()),
                        task: None,
                    }),
                    state: AgentActiveState::Running,
                },
            },
        };
        agent
            .update(
                &NativeEventSource {
                    binding_id: binding.clone(),
                    sequence: EventSequence::new(1),
                },
                &parent_scope.into(),
                &started,
                150,
            )
            .expect("update start");
        let child_scope = InvocationScope::new(child_thread, "exchange-1");
        let pre_turn_change = HostFileChange {
            reservation: None,
            scope: child_scope.clone(),
            call_id: ToolCallId::new("call-early").expect("call id"),
            native_item_id: None,
            changes: ProviderChangeSet::from(vec![ProviderFileChange {
                path: "notes.txt".to_owned(),
                move_path: None,
                kind: ProviderChangeKind::Update,
                diff: "@@ -1 +1 @@\n-a\n+b\n".to_owned(),
            }]),
        };
        agent
            .record_file_change(&pre_turn_change)
            .expect("pre-turn change accepted without pending queue");

        let turn_start = ProviderEvent::Turn {
            thread_id,
            turn_id: child_scope.turn_id.clone(),
            event: TurnEvent::Started(TurnStarted {
                started_at_ms: 200,
                native_turn_id: None,
            }),
        };
        agent
            .update(
                &NativeEventSource {
                    binding_id: binding,
                    sequence: EventSequence::new(2),
                },
                &child_scope.clone().into(),
                &turn_start,
                200,
            )
            .expect("turn start");
        let in_turn_change = HostFileChange {
            reservation: None,
            scope: child_scope,
            call_id: ToolCallId::new("call-live").expect("call id"),
            native_item_id: None,
            changes: ProviderChangeSet::from(vec![ProviderFileChange {
                path: "notes.txt".to_owned(),
                move_path: None,
                kind: ProviderChangeKind::Update,
                diff: "@@ -1 +1 @@\n-a\n+c\n".to_owned(),
            }]),
        };
        agent
            .record_file_change(&in_turn_change)
            .expect("in-turn change recorded");
        assert_eq!(agent.exchanges().len(), 1);
        assert_eq!(agent.exchanges()[0].host_file_changes, vec![in_turn_change]);
        let summary = agent.summary();
        assert_eq!(summary.totals.agent_file_changed_count, Some(1));
        assert_eq!(summary.line_counts, Some((1, 1)));
    }
}
