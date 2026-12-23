//! Retain native child evidence independently of managed tasks and root execution.
use crate::error::{Context, Result as HarnessResult, ensure};
use crate::session::provider::NativeEventSource;
use crate::session::provider::ScopeOwner;
use forge_provider_api::agent::{AgentEvent, AgentLifecycleEvent};
use forge_provider_api::{ProviderEvent, TurnAddress, TurnEvent};
use sha2::{Digest, Sha256};

use crate::session::provider::{EventScope, InvocationScope, ThreadOwner};
use crate::session::tools::lsp::HostFileChange;
use crate::session::{Exchange, ExchangeChange, ExchangeOpening};
use forge_provider_api::agent::{
    AgentActiveState, AgentDescription, AgentId, AgentOutcome, AgentProfile,
};
use forge_provider_api::{BindingId, EventSequence, ThreadId};
use serde::{Deserialize, Serialize};
use std::collections::HashMap;

/// Preserve a native child's observed state across provider events.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "kind", content = "value", rename_all = "snake_case")]
pub enum ObservedAgentState {
    /// No lifecycle summary accompanied the registered conversation metadata.
    NotObserved,
    /// Native evidence reports live work or a resumable wait.
    Active(AgentActiveState),
    /// Native evidence reports an end without certifying host-managed cleanup.
    Finished(AgentOutcome),
}

/// Preserve host observation availability independently of native execution outcome.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ObservedAgentAvailability {
    /// The original binding still supplies registered native observations.
    Available,
    /// Observation ended without replacing the last native lifecycle or terminal evidence.
    Unavailable,
}

/// Identify one observed native agent within its original connection generation.
#[derive(Clone, Debug, Deserialize, Eq, Hash, PartialEq, Serialize)]
pub struct ObservedAgentKey {
    binding_id: BindingId,
    agent_id: AgentId,
}
impl ObservedAgentKey {
    /// Qualify an opaque child ID by its original provider generation.
    pub(crate) fn new(binding_id: BindingId, agent_id: AgentId) -> Self {
        Self {
            binding_id,
            agent_id,
        }
    }

    /// Opaque history identity. A saved destination cannot be used as a binding.
    pub(crate) fn history_key(&self) -> String {
        let identity = serde_json::to_vec(self).expect("serializable child key");
        format!("{:x}", Sha256::digest(identity))
    }

    /// Get the original connection generation.
    pub fn binding_id(&self) -> &BindingId {
        &self.binding_id
    }
    /// Get the native child's registered normalized identity.
    pub fn agent_id(&self) -> &AgentId {
        &self.agent_id
    }

    pub(crate) fn exchange_id(&self, turn_id: &forge_provider_api::TurnId) -> String {
        serde_json::to_string(&(self, turn_id))
            .expect("checked identity serialization is infallible")
    }
}

/// Reject an invalid native-child snapshot.
#[derive(Debug, thiserror::Error)]
pub(crate) enum ObservedAgentError {
    /// The observation does not belong to its registered original agent and parent.
    #[error("observed native child ownership conflicts with its registered association")]
    Ownership,
}

/// Retain the child identity and replay boundary independently of its history.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(crate) struct ObservedAgentHead {
    key: ObservedAgentKey,
    parent_scope: InvocationScope,
    parent_agent_id: Option<AgentId>,
    description: AgentDescription,
    thread_id: Option<ThreadId>,
    owner: Option<ThreadOwner>,
    state: ObservedAgentState,
    availability: ObservedAgentAvailability,
    created_at_ms: i64,
    updated_at_ms: i64,
    publication: Option<ObservedPublication>,
}

/// Retain one observed child's ancestry, metadata, and independent native exchanges.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(try_from = "StoredObservedAgent")]
pub struct ObservedAgent {
    #[serde(flatten)]
    pub(crate) head: ObservedAgentHead,
    exchanges: Vec<Exchange>,
    #[serde(skip)]
    exchange_index: HashMap<String, usize>,
    #[serde(skip)]
    measurements: super::measurements::Measurements,
}

impl PartialEq for ObservedAgent {
    /// Compare published fields independently of resident state.
    fn eq(&self, other: &Self) -> bool {
        let Self {
            head,
            exchanges,
            exchange_index: _,
            measurements: _,
        } = self;
        *head == other.head && *exchanges == other.exchanges
    }
}

impl ObservedAgent {
    /// Start observation only from a registry-resolved parent lifecycle.
    pub(crate) fn registered(
        key: ObservedAgentKey,
        parent_scope: InvocationScope,
        event: &AgentEvent,
        now_ms: i64,
    ) -> HarnessResult<Self> {
        let AgentEvent::Lifecycle { event } = event else {
            crate::error::bail!("native child association preceded its lifecycle");
        };
        let (description, _) = lifecycle(event);
        let head = ObservedAgentHead {
            key,
            parent_scope,
            parent_agent_id: description.parent_agent_id.clone(),
            description: description.clone(),
            thread_id: description.thread_id.clone(),
            owner: None,
            state: ObservedAgentState::NotObserved,
            availability: ObservedAgentAvailability::Available,
            created_at_ms: now_ms,
            updated_at_ms: now_ms,
            publication: None,
        };
        Ok(Self::from_parts(head, Vec::new())?)
    }

    /// Apply one validated publication to the addressed native run without granting execution.
    pub(crate) fn observe(
        &mut self,
        source: &NativeEventSource,
        scope: &EventScope,
        event: &ProviderEvent,
        now_ms: i64,
    ) -> HarnessResult<Option<ExchangeChange>> {
        ensure!(
            source.binding_id == self.head.key.binding_id,
            "native child binding mismatch"
        );
        // Stop freezes the displayed clock before collection. Keep accepting
        // ordered evidence from the original binding until the session state retires it.
        if let Some(last) = self.head.publication
            && source.sequence <= last.sequence
        {
            return Ok(None);
        }
        let mut head = self.head.clone();
        head.updated_at_ms = now_ms.max(head.updated_at_ms);
        head.publication = Some(ObservedPublication {
            sequence: source.sequence,
            observed_at_ms: head.updated_at_ms,
        });
        let mut change = ExchangeChange::Unchanged;
        match event {
            ProviderEvent::Agent { agent_id, event } => {
                ensure!(
                    agent_id == head.key.agent_id()
                        && scope.invocation() == Some(&head.parent_scope),
                    "native lifecycle crosses parent identity"
                );
                head.refine(event)?;
                head.validate()?;
            }
            ProviderEvent::Thread { thread_id, .. } => {
                head.admit_owner(thread_id, scope)?;
            }
            ProviderEvent::Turn {
                thread_id, turn_id, ..
            }
            | ProviderEvent::Item {
                thread_id, turn_id, ..
            } => {
                head.admit_owner(thread_id, scope)?;
                let invocation = scope
                    .invocation()
                    .context("child turn requires an invocation")?;
                ensure!(
                    invocation.exchange_id == head.parent_scope.exchange_id
                        && invocation.turn_id()? == *turn_id,
                    "native child event crosses the registered turn"
                );
                let address = TurnAddress {
                    scope: invocation.clone(),
                    thread_id: thread_id.clone(),
                    turn_id: turn_id.clone(),
                };
                change = self.observe_turn(address, event, now_ms)?;
            }
            ProviderEvent::Provider { .. } => return Ok(None),
        }
        self.head = head;
        Ok(Some(change))
    }

    /// Freeze live clocks without fabricating a terminal native outcome.
    pub(crate) fn retire(&mut self) {
        if !matches!(self.head.state, ObservedAgentState::Finished(_))
            || self
                .exchanges
                .iter()
                .any(|exchange| !exchange.is_finished())
        {
            self.head.availability = ObservedAgentAvailability::Unavailable;
        }
    }

    /// Attach a host decision only to the invocation that actually requested it.
    pub(crate) fn observe_host(
        &mut self,
        scope: &EventScope,
        event: &crate::session::provider::HostEvent,
        now_ms: i64,
    ) -> HarnessResult<bool> {
        let Some(invocation) = scope.invocation() else {
            return Ok(false);
        };
        let id = self.head.exchange_id(&invocation.turn_id()?);
        let Some(&position) = self.exchange_index.get(&id) else {
            return Ok(false);
        };
        if !self.exchanges[position].has_invocation(invocation) {
            return Ok(false);
        }
        let Some(exchange) = self.exchange_at_mut(position) else {
            return Ok(false);
        };
        if let crate::session::provider::HostEvent::PermissionApproval { event, .. } = event {
            return Ok(exchange
                .commit_approval_observation(scope, event, now_ms, |_, _| {
                    Ok::<_, crate::HarnessError>(())
                })?
                .is_some());
        }
        Ok(false)
    }

    /// Record a host file change on its matching child turn for live display.
    pub(crate) fn observe_change(&mut self, change: &HostFileChange) -> HarnessResult<()> {
        ensure!(
            self.parent_scope().exchange_id == change.scope.exchange_id,
            "native file change crosses exchange"
        );
        let owner = change.scope.owner();
        let mut head = self.head.clone();
        head.admit_owner(&owner.thread_id(), &change.scope.clone().into())?;
        let id = head.exchange_id(&change.scope.turn_id()?);
        if let Some(&position) = self.exchange_index.get(&id) {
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
                    exchange.commit_host_file_change(&display_change, |_, _| {
                        Ok::<_, crate::HarnessError>(())
                    })?;
                }
            }
        }
        self.head = head;
        Ok(())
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

    /// Format the model and any observed reasoning effort for that model.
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
    pub fn key(&self) -> &ObservedAgentKey {
        &self.head.key
    }
    /// Get the original trusted delegating invocation, including nested parent identity.
    pub fn parent_scope(&self) -> &InvocationScope {
        &self.head.parent_scope
    }
    /// Get the trusted native parent identity when supplied independently of turn metadata.
    pub fn parent_agent_id(&self) -> Option<&AgentId> {
        self.head.parent_agent_id.as_ref()
    }
    /// Get independently refined native description fields.
    pub fn description(&self) -> &AgentDescription {
        &self.head.description
    }
    /// Get the positively associated child conversation when available.
    pub fn thread_id(&self) -> Option<&ThreadId> {
        self.head.thread_id.as_ref()
    }
    /// Get the child owner learned through registered native turn evidence.
    pub fn owner(&self) -> Option<&ThreadOwner> {
        self.head.owner.as_ref()
    }
    /// Get the native lifecycle summary independently of child turn completion.
    pub fn state(&self) -> ObservedAgentState {
        self.head.state
    }
    /// Get host observation availability without interpreting native lifecycle as a cleanup certificate.
    pub fn availability(&self) -> ObservedAgentAvailability {
        self.head.availability
    }
    /// Get independently owned child exchanges in admission order.
    pub fn exchanges(&self) -> &[Exchange] {
        &self.exchanges
    }

    pub(crate) fn exchange_at_mut(&mut self, position: usize) -> Option<&mut Exchange> {
        let exchange = self.exchanges.get_mut(position)?;
        self.measurements.mark(position);
        Some(exchange)
    }

    /// Assemble a complete child from one committed read snapshot.
    pub(crate) fn from_parts(
        head: ObservedAgentHead,
        exchanges: Vec<Exchange>,
    ) -> Result<Self, ObservedAgentError> {
        let exchange_index = exchanges
            .iter()
            .enumerate()
            .map(|(position, exchange)| (exchange.id.clone(), position))
            .collect();
        let observed = Self {
            head,
            measurements: super::measurements::Measurements::new(exchanges.len()),
            exchanges,
            exchange_index,
        };
        observed.validate()?;
        Ok(observed)
    }

    /// Mirror one incremental turn delta from the authoritative copy without cloning exchanges.
    pub(crate) fn mirror_change(
        &mut self,
        source: &ObservedAgent,
        turn_id: &forge_provider_api::TurnId,
        change: ExchangeChange,
    ) -> bool {
        use crate::session::ToolEdit;
        let Some(source_exchange) = source.observed_turn(turn_id) else {
            return false;
        };
        let Some(&position) = self.exchange_index.get(&source_exchange.id) else {
            return false;
        };
        let target = &mut self.exchanges[position];
        let mut path_change = false;
        let mut unchanged = false;
        let applied = match change {
            ExchangeChange::Unchanged => {
                unchanged = true;
                true
            }
            ExchangeChange::Metadata(edit) => target.project_turn_metadata(&edit),
            ExchangeChange::Usage(usage) => {
                target.project_usage(usage, source_exchange.metrics.observed_elapsed_ms)
            }
            ExchangeChange::Message(message) if message.input.is_none() => {
                let (address, item_id) = message.update.address();
                let Some(turn) = source_exchange.turn_by_address(address) else {
                    return false;
                };
                let Some(source_message) = turn.provider_message(item_id) else {
                    return false;
                };
                if target.project_message(&message.update, source_message) {
                    target
                        .metrics
                        .observe_elapsed(source_exchange.metrics.observed_elapsed_ms);
                    true
                } else {
                    false
                }
            }
            ExchangeChange::Tool(ToolEdit::Append(output)) => {
                let Some(turn) = target.turn_by_address(&output.call.turn) else {
                    return false;
                };
                let turn_id = turn.id().to_owned();
                if target.append_projected_tool_output(
                    &turn_id,
                    &output.call.item_id,
                    output.offset,
                    &output.delta,
                ) {
                    target
                        .metrics
                        .observe_elapsed(source_exchange.metrics.observed_elapsed_ms);
                    true
                } else {
                    false
                }
            }
            ExchangeChange::Tool(ToolEdit::Replace(output)) => {
                let Some((_, tool, _)) = source_exchange.tool_history_record(&output.call) else {
                    return false;
                };
                if target
                    .replace_projected_tool_output(&output.call, &tool.output)
                    .unwrap_or(false)
                {
                    target
                        .metrics
                        .observe_elapsed(source_exchange.metrics.observed_elapsed_ms);
                    true
                } else {
                    false
                }
            }
            ExchangeChange::Tool(ToolEdit::Lifecycle(update)) => {
                let applied = target
                    .project_tool_lifecycle(source_exchange, &update)
                    .unwrap_or(false);
                if applied {
                    path_change = target
                        .tool_history_record(&update.call)
                        .is_some_and(|(_, tool, _)| tool.kind == "file_change");
                }
                applied
            }
            ExchangeChange::Tool(ToolEdit::Metadata(update)) => {
                path_change = matches!(
                    update.change,
                    forge_exchange::turn::ToolMetadataChange::Changes(_)
                );
                target.project_tool_metadata(source_exchange, &update)
            }
            _ => false,
        };
        if !applied {
            return false;
        }
        self.head = source.head.clone();
        if path_change {
            self.measurements.mark(position);
        } else if !unchanged {
            self.measurements.mark_metrics(position);
        }
        true
    }

    /// Get the cached child measurements with the model and effort formatted for display.
    pub(super) fn summary_measurements(&self) -> super::measurements::ChildMeasurements {
        let mut summary = self.measurements.totals(&self.exchanges);
        summary.model = self.model_label_for(summary.model.as_deref(), " · ");
        summary
    }

    /// Get the first positive native association time.
    pub fn created_at_ms(&self) -> i64 {
        self.head.created_at_ms
    }
    /// Get the last native observation boundary without treating later host-only effects as native time.
    pub fn observation_boundary_ms(&self) -> i64 {
        self.head.observation_boundary_ms()
    }
    /// Get the latest consumed native observation time.
    pub fn updated_at_ms(&self) -> i64 {
        self.head.updated_at_ms
    }
    /// Get a deterministic transport identity without concatenating or decoding IDs.
    pub fn storage_id(&self) -> String {
        self.head.storage_id()
    }

    /// Address the original observation without allocating a managed child session.
    pub(crate) fn history_key(&self) -> String {
        self.storage_id()
    }

    /// Resolve the affected turn without walking earlier child turns.
    pub(crate) fn observed_turn(&self, id: &forge_provider_api::TurnId) -> Option<&Exchange> {
        self.exchange_index
            .get(&self.head.exchange_id(id))
            .map(|&index| &self.exchanges[index])
    }

    /// Keep one independent display exchange for each positively identified native turn.
    fn observe_turn(
        &mut self,
        address: TurnAddress,
        event: &ProviderEvent,
        now_ms: i64,
    ) -> HarnessResult<ExchangeChange> {
        let id = self.head.exchange_id(&address.turn_id);
        if !self.exchange_index.contains_key(&id) {
            let ProviderEvent::Turn {
                event: TurnEvent::Started(start),
                ..
            } = event
            else {
                crate::error::bail!("native child turn has no start");
            };
            let owner = address.scope.owner();
            let mut exchange = Exchange::retained_root(
                id.clone(),
                owner.session_id().to_string(),
                u64::try_from(self.exchanges.len())? + 1,
                String::new(),
                ExchangeOpening::NativeAgent,
                crate::session::ExchangeState::Running,
                start.started_at_ms,
            )?;
            exchange.agent_id = owner.agent_id().to_string();
            // A native turn retains the parent's exchange ID in its invocation.
            exchange.turn.push(forge_exchange::turn::Turn::new(
                format!("{id}:turn:1"),
                address,
                start.started_at_ms,
            ));
            exchange.index_turns();
            self.exchange_index.insert(id, self.exchanges.len());
            self.measurements.mark(self.exchanges.len());
            self.exchanges.push(exchange);
            return Ok(ExchangeChange::Started {
                resumed_steering: false,
            });
        }
        let &position = self
            .exchange_index
            .get(&id)
            .context("native child turn missing")?;
        ensure!(
            self.exchanges[position].has_turn(&address),
            "native child turn changed ownership"
        );
        let exchange = &mut self.exchanges[position];
        let change =
            exchange.observe_provider_evidence(&address.scope.into(), event, now_ms, Vec::new())?;
        if let ProviderEvent::Turn {
            event: TurnEvent::Completed(completed),
            ..
        } = event
        {
            use crate::session::ExchangeOutcome;
            use forge_provider_api::turn::TurnOutcome;
            let outcome = match completed.result().outcome() {
                TurnOutcome::Completed { .. } => ExchangeOutcome::Complete,
                TurnOutcome::Interrupted => ExchangeOutcome::Interrupted,
                TurnOutcome::Unknown => ExchangeOutcome::Unknown,
                TurnOutcome::Failed { .. } => ExchangeOutcome::Failed,
            };
            exchange.finish(outcome, completed.result().completed_at_ms())?;
        }
        let path_change = match &change {
            ExchangeChange::Terminal(_) => true,
            ExchangeChange::Tool(crate::session::ToolEdit::Lifecycle(edit)) => exchange
                .tool_history_record(&edit.call)
                .is_some_and(|(_, tool, _)| tool.kind == "file_change"),
            ExchangeChange::Tool(crate::session::ToolEdit::Metadata(edit)) => matches!(
                edit.change,
                forge_exchange::turn::ToolMetadataChange::Changes(_)
            ),
            _ => false,
        };
        if path_change {
            self.measurements.mark(position);
        } else if !matches!(change, ExchangeChange::Unchanged) {
            self.measurements.mark_metrics(position);
        }
        Ok(change)
    }

    /// Validate decoded records before rendering their owned contents.
    fn validate(&self) -> Result<(), ObservedAgentError> {
        self.head.validate()?;
        if self.head.publication.is_none() && !self.exchanges.is_empty() {
            return Err(ObservedAgentError::Ownership);
        }
        let mut turns = std::collections::HashSet::new();
        for (index, exchange) in self.exchanges.iter().enumerate() {
            let Some(turn) = exchange.turn.first().filter(|_| exchange.turn.len() == 1) else {
                return Err(ObservedAgentError::Ownership);
            };
            let expected_id = self.head.exchange_id(&turn.provider().turn_id);
            if !turns.insert(turn.provider().turn_id.clone())
                || exchange.id != expected_id
                || u64::try_from(index)
                    .ok()
                    .and_then(|index| index.checked_add(1))
                    != Some(exchange.ordinal)
            {
                return Err(ObservedAgentError::Ownership);
            }
        }
        for exchange in self.exchanges.iter() {
            if exchange.opening != ExchangeOpening::NativeAgent
                || exchange.session_id != self.head.parent_scope.owner().session_id().as_str()
                || self
                    .head
                    .owner
                    .as_ref()
                    .is_none_or(|owner| exchange.agent_id != owner.agent_id().as_str())
                || exchange.turn.iter().any(|turn| {
                    self.head.thread_id.as_ref() != Some(&turn.provider().thread_id)
                        || self.head.owner.as_ref() != Some(&turn.provider().scope.owner())
                        || turn.provider().scope.exchange_id != self.head.parent_scope.exchange_id
                })
            {
                return Err(ObservedAgentError::Ownership);
            }
        }
        Ok(())
    }
}

impl ObservedAgentHead {
    /// Validate stored header facts before using them for an addressed mutation.
    pub(crate) fn validate(&self) -> Result<(), ObservedAgentError> {
        self.validate_identity()?;
        if self.publication.as_ref().map_or(
            self.state != ObservedAgentState::NotObserved,
            |publication| publication.sequence.get() == 0,
        ) {
            return Err(ObservedAgentError::Ownership);
        }
        Ok(())
    }

    /// Get the stable timeline identity of this binding-qualified child.
    pub(crate) fn storage_id(&self) -> String {
        self.key.history_key()
    }

    /// Get the last native publication time used to freeze observation clocks.
    pub(crate) fn observation_boundary_ms(&self) -> i64 {
        self.publication
            .as_ref()
            .map_or(self.created_at_ms, |publication| publication.observed_at_ms)
    }

    pub(crate) fn exchange_id(&self, turn_id: &forge_provider_api::TurnId) -> String {
        self.key.exchange_id(turn_id)
    }

    /// Bind a child owner only after its own thread has been associated.
    fn admit_owner(&mut self, thread: &ThreadId, scope: &EventScope) -> HarnessResult<()> {
        let owner = scope.owner();
        ensure!(
            !owner.is_root()
                && self.thread_id.as_ref() == Some(thread)
                && owner.thread_id() == *thread
                && self
                    .owner
                    .as_ref()
                    .is_none_or(|original| original == &owner),
            "native child thread ownership mismatch"
        );
        self.owner = Some(owner);
        self.validate()?;
        Ok(())
    }

    /// Merge observed metadata without losing values omitted from later events.
    fn refine(&mut self, event: &AgentEvent) -> HarnessResult<()> {
        let thread = match event {
            AgentEvent::ConversationResolved { thread_id } => Some(thread_id),
            AgentEvent::Interaction(_) => None,
            AgentEvent::Lifecycle { event } => {
                let (agent, state) = lifecycle(event);
                if !matches!(self.state, ObservedAgentState::Finished(_)) {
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
                    && (matches!(self.state, ObservedAgentState::Finished(_))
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
            self.thread_id = Some(thread.clone());
            self.description.thread_id = Some(thread.clone());
        }
        Ok(())
    }

    fn validate_identity(&self) -> Result<(), ObservedAgentError> {
        if self.parent_agent_id.as_ref() == Some(&self.key.agent_id) {
            return Err(ObservedAgentError::Ownership);
        }
        if self
            .description
            .parent_agent_id
            .as_ref()
            .is_some_and(|parent| Some(parent) != self.parent_agent_id.as_ref())
        {
            return Err(ObservedAgentError::Ownership);
        }
        if let Some(delegation) = &self.description.delegation
            && (delegation.parent_thread_id != self.parent_scope.owner().thread_id()
                || delegation.parent_turn_id
                    != self
                        .parent_scope
                        .turn_id()
                        .map_err(|_| ObservedAgentError::Ownership)?)
        {
            return Err(ObservedAgentError::Ownership);
        }
        if self
            .description
            .thread_id
            .as_ref()
            .is_some_and(|thread| self.thread_id.as_ref() != Some(thread))
        {
            return Err(ObservedAgentError::Ownership);
        }
        if let Some(owner) = &self.owner
            && (owner.session_id() != self.parent_scope.owner().session_id()
                || owner == &self.parent_scope.owner()
                || self.thread_id.as_ref() != Some(&owner.thread_id()))
        {
            return Err(ObservedAgentError::Ownership);
        }
        Ok(())
    }
}

/// Record the last consumed native sequence and observation timestamp.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
struct ObservedPublication {
    sequence: EventSequence,
    observed_at_ms: i64,
}

#[derive(Deserialize)]
struct StoredObservedAgent {
    #[serde(flatten)]
    head: ObservedAgentHead,
    exchanges: Vec<Exchange>,
}
impl TryFrom<StoredObservedAgent> for ObservedAgent {
    type Error = ObservedAgentError;
    /// Validate persisted ancestry and owned exchanges through the same domain contract.
    fn try_from(value: StoredObservedAgent) -> Result<Self, Self::Error> {
        Self::from_parts(value.head, value.exchanges)
    }
}

/// Strip the native root path prefix from a task label.
pub(crate) fn task_label(label: &str) -> &str {
    let label = label.trim();
    label.strip_prefix("/root/").unwrap_or(label)
}

/// Separate the native execution outcome from the child's conversation metadata.
fn lifecycle(event: &AgentLifecycleEvent) -> (&AgentDescription, ObservedAgentState) {
    match event {
        AgentLifecycleEvent::Started { agent, state }
        | AgentLifecycleEvent::Updated { agent, state } => {
            (agent, ObservedAgentState::Active(*state))
        }
        AgentLifecycleEvent::Finished { agent, outcome } => {
            (agent, ObservedAgentState::Finished(*outcome))
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use forge_provider_api::control::ToolCallId;
    use forge_provider_api::turn::TurnStarted;
    use forge_provider_api::{ProviderChangeKind, ProviderChangeSet, ProviderFileChange, TurnId};
    use std::sync::Arc;

    fn fixture_agent() -> (
        ObservedAgent,
        BindingId,
        AgentId,
        ThreadId,
        InvocationScope,
        ThreadOwner,
    ) {
        let binding = BindingId::new("binding-alpha").expect("binding");
        let agent_id = AgentId::new("child-scout").expect("agent");
        let parent_owner = ThreadOwner::root("session-orchard");
        let parent_scope = InvocationScope::new(parent_owner, "exchange-1");
        let child_owner =
            ThreadOwner::new("session-orchard".into(), agent_id.clone()).expect("child owner");
        let thread_id = child_owner.thread_id();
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
        let key = ObservedAgentKey::new(binding.clone(), agent_id.clone());
        let agent = ObservedAgent::registered(key, parent_scope.clone(), &start_event, 100)
            .expect("registered child");
        (
            agent,
            binding,
            agent_id,
            thread_id,
            parent_scope,
            child_owner,
        )
    }

    #[test]
    fn observed_sequence_guard_ignores_duplicates_and_out_of_order_without_hashing() {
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
                .observe(&source_2, &parent_scope.clone().into(), &started, 200)
                .expect("first observation")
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
                .observe(&source_2, &parent_scope.clone().into(), &updated, 250)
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
                .observe(&source_1, &parent_scope.into(), &updated, 260)
                .expect("stale sequence ignored")
                .is_none()
        );
        assert_eq!(agent.label(), "Scout");
        assert_eq!(
            agent.state(),
            ObservedAgentState::Active(AgentActiveState::Running)
        );
    }

    #[test]
    fn observed_legacy_json_with_fingerprint_and_pending_changes_deserializes() {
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
            .observe(
                &NativeEventSource {
                    binding_id: binding,
                    sequence: EventSequence::new(1),
                },
                &parent_scope.into(),
                &started,
                150,
            )
            .expect("observe");
        let mut value = serde_json::to_value(&agent).expect("serialize");
        value["publication"]["fingerprint"] = serde_json::json!(vec![0u8; 32]);
        value["pending_file_changes"] = serde_json::json!([]);
        let decoded: ObservedAgent = serde_json::from_value(value).expect("deserialize legacy");
        assert_eq!(decoded, agent);
    }

    #[test]
    fn observed_ownership_error_leaves_record_unchanged() {
        let (mut agent, binding, agent_id, thread_id, parent_scope, child_owner) = fixture_agent();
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
            .observe(
                &NativeEventSource {
                    binding_id: binding.clone(),
                    sequence: EventSequence::new(1),
                },
                &parent_scope.into(),
                &started,
                150,
            )
            .expect("observe");
        let before = agent.clone();
        // Wrong exchange_id on child turn must fail without mutating head or exchanges.
        let bad_scope = InvocationScope::new(child_owner, "exchange-other");
        let turn_id = bad_scope.turn_id().expect("turn id");
        let bad_turn = ProviderEvent::Turn {
            thread_id,
            turn_id,
            event: TurnEvent::Started(TurnStarted {
                started_at_ms: 200,
                native_turn_id: None,
            }),
        };
        assert!(
            agent
                .observe(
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
    fn observed_file_change_records_on_matching_turn_without_pending_queue() {
        let (mut agent, binding, agent_id, thread_id, parent_scope, child_owner) = fixture_agent();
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
            .observe(
                &NativeEventSource {
                    binding_id: binding.clone(),
                    sequence: EventSequence::new(1),
                },
                &parent_scope.into(),
                &started,
                150,
            )
            .expect("observe start");
        let child_scope = InvocationScope::new(child_owner, "exchange-1");
        let turn_id: TurnId = child_scope.turn_id().expect("turn id");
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
            .observe_change(&pre_turn_change)
            .expect("pre-turn change accepted without pending queue");

        let turn_start = ProviderEvent::Turn {
            thread_id,
            turn_id,
            event: TurnEvent::Started(TurnStarted {
                started_at_ms: 200,
                native_turn_id: None,
            }),
        };
        agent
            .observe(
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
            .observe_change(&in_turn_change)
            .expect("in-turn change recorded");
        assert_eq!(agent.exchanges().len(), 1);
        assert_eq!(agent.exchanges()[0].host_file_changes, vec![in_turn_change]);
        let summary = crate::session::agents::summary::ChildSummary::observed(&agent);
        assert_eq!(summary.totals.agent_file_changed_count, Some(1));
        assert_eq!(summary.line_counts, Some((1, 1)));
    }
}

/// A picker destination without an assignment, prompt or managed execution identity.
#[derive(Clone, Debug, Serialize)]
pub struct ObservedTimeline {
    pub(crate) id: String,
    pub(crate) parent_exchange: String,
    pub(crate) nickname: String,
    pub(crate) state: &'static str,
    pub(crate) created_at_ms: i64,
}

impl From<&crate::session::agents::ObservedAgent> for ObservedTimeline {
    fn from(agent: &crate::session::agents::ObservedAgent) -> Self {
        Self {
            id: agent.history_key(),
            parent_exchange: agent.parent_scope().exchange_id.as_str().to_owned(),
            nickname: agent.label().to_owned(),
            state: if agent.availability()
                == crate::session::agents::ObservedAgentAvailability::Unavailable
                && !matches!(
                    agent.state(),
                    crate::session::agents::ObservedAgentState::Finished(_)
                ) {
                "incomplete"
            } else {
                agent.state().label()
            },
            created_at_ms: agent.created_at_ms(),
        }
    }
}

impl ObservedAgentState {
    pub(crate) fn label(self) -> &'static str {
        use crate::session::agents::ObservedAgentState;
        use forge_provider_api::agent::{AgentActiveState, AgentOutcome};

        match self {
            ObservedAgentState::NotObserved => "observed",
            ObservedAgentState::Active(AgentActiveState::Starting) => "starting",
            ObservedAgentState::Active(AgentActiveState::Running) => "running",
            ObservedAgentState::Active(AgentActiveState::Waiting) => "waiting",
            ObservedAgentState::Finished(AgentOutcome::Completed) => "completed",
            ObservedAgentState::Finished(AgentOutcome::Failed(_)) => "failed",
            ObservedAgentState::Finished(AgentOutcome::Interrupted) => "cancelled",
            ObservedAgentState::Finished(AgentOutcome::Closed) => "closed",
            ObservedAgentState::Finished(AgentOutcome::Unknown) => "unknown",
        }
    }
}
