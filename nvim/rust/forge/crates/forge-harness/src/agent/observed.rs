//! Retain native child evidence independently of managed tasks and root execution.
use crate::error::{Context, Result as HarnessResult, ensure};
use crate::provider::NativeEventSource;
use crate::provider::ScopeOwner;
use forge_provider_api::agent::{AgentEvent, AgentLifecycleEvent};
use forge_provider_api::{ProviderEvent, TurnAddress, TurnEvent};
use sha2::{Digest, Sha256};

use crate::exchange::{Exchange, ExchangeChange, ExchangeOpening};
use crate::provider::{EventScope, InvocationScope, ThreadOwner};
use crate::tools::lsp::HostFileChange;
use forge_provider_api::agent::{AgentActiveState, AgentDescription, AgentId, AgentOutcome};
use forge_provider_api::{BindingId, EventSequence, ThreadId};
use serde::{Deserialize, Serialize};
use std::collections::HashMap;
use std::sync::Arc;

/// Preserve a native child's observed state without creating a managed AgentTask.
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
    exchanges: Vec<Arc<Exchange>>,
    #[serde(skip)]
    exchange_index: Arc<HashMap<String, usize>>,
    #[serde(skip)]
    measurements: super::measurements::Measurements,
    #[serde(flatten)]
    pub(crate) history: Arc<ObservedAgentHistory>,
}

impl PartialEq for ObservedAgent {
    /// Compare published fields independently of resident state.
    fn eq(&self, other: &Self) -> bool {
        let Self {
            head,
            exchanges,
            exchange_index: _,
            measurements: _,
            history,
        } = self;
        *head == other.head && *exchanges == other.exchanges && *history == other.history
    }
}

/// Retain committed host effects that have no confirmed native turn or item yet.
#[derive(Clone, Debug, Default, Deserialize, Serialize, PartialEq)]
pub(crate) struct ObservedAgentHistory {
    #[serde(default)]
    pending_file_changes: Vec<HostFileChange>,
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
        Ok(Self::from_parts(
            head,
            Vec::new(),
            ObservedAgentHistory::default(),
        )?)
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
        // ordered evidence from the original binding until the broker retires it.
        let fingerprint: [u8; 32] = Sha256::digest(serde_json::to_vec(&(scope, event))?).into();
        if let Some(last) = self.head.publication
            && source.sequence <= last.sequence
        {
            ensure!(
                source.sequence != last.sequence || fingerprint == last.fingerprint,
                "conflicting native child replay"
            );
            return Ok(None);
        }
        let mut head = self.head.clone();
        head.updated_at_ms = now_ms.max(head.updated_at_ms);
        head.publication = Some(ObservedPublication {
            sequence: source.sequence,
            fingerprint,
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
        if !self.history.pending_file_changes.is_empty() {
            for file in std::mem::take(&mut Arc::make_mut(&mut self.history).pending_file_changes) {
                self.observe_change(&file)?;
            }
        }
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
        event: &crate::provider::HostEvent,
        now_ms: i64,
    ) -> HarnessResult<bool> {
        let Some(invocation) = scope.invocation() else {
            return Ok(false);
        };
        let id = self.head.exchange_id(&invocation.turn_id()?);
        let Some(exchange) = self
            .exchange_mut(&id)
            .filter(|exchange| exchange.has_invocation(invocation))
        else {
            return Ok(false);
        };
        if let crate::provider::HostEvent::PermissionApproval { event, .. } = event {
            return Ok(exchange
                .commit_approval_observation(scope, event, now_ms, |_, _| {
                    Ok::<_, crate::HarnessError>(())
                })?
                .is_some());
        }
        Ok(false)
    }

    /// Preserve a committed file change even when its native tool has not arrived yet.
    pub(crate) fn observe_change(&mut self, change: &HostFileChange) -> HarnessResult<()> {
        let owner = change.scope.owner();
        self.head
            .admit_owner(&owner.thread_id(), &change.scope.clone().into())?;
        ensure!(
            self.parent_scope().exchange_id == change.scope.exchange_id,
            "native file change crosses exchange"
        );
        let id = self.head.exchange_id(&change.scope.turn_id()?);
        if let Some(exchange) = self
            .exchange_mut(&id)
            .filter(|exchange| exchange.has_invocation(&change.scope))
            && change.native_item_id.as_ref().is_none_or(|item| {
                exchange
                    .turn
                    .iter()
                    .any(|turn| exchange.tool(turn.id(), item).is_some())
            })
        {
            exchange.commit_host_file_change(change, |_, _| Ok::<_, crate::HarnessError>(()))?;
        } else if !self.history.pending_file_changes.contains(change) {
            Arc::make_mut(&mut self.history)
                .pending_file_changes
                .push(change.clone());
        }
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

    /// Prefer the child's most recent resolved turn over its launch metadata.
    pub(crate) fn model_label(&self) -> Option<String> {
        let (_, _, model) = self.measurements.totals(&self.exchanges);
        self.model_label_for(model.as_deref())
    }

    fn model_label_for(&self, resolved: Option<&str>) -> Option<String> {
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
            .join(" ");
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
    pub fn exchanges(&self) -> &[Arc<Exchange>] {
        &self.exchanges
    }

    pub(crate) fn exchange_mut(&mut self, id: &str) -> Option<&mut Exchange> {
        let &position = self.exchange_index.get(id)?;
        self.exchange_at_mut(position)
    }

    pub(crate) fn exchange_at_mut(&mut self, position: usize) -> Option<&mut Exchange> {
        let exchange = self.exchanges.get_mut(position)?;
        self.measurements.mark(position);
        Some(Arc::make_mut(exchange))
    }

    /// Assemble a complete child from one committed read snapshot.
    pub(crate) fn from_parts(
        head: ObservedAgentHead,
        exchanges: Vec<Exchange>,
        history: ObservedAgentHistory,
    ) -> Result<Self, ObservedAgentError> {
        let exchange_index = exchanges
            .iter()
            .enumerate()
            .map(|(position, exchange)| (exchange.id.clone(), position))
            .collect();
        let observed = Self {
            head,
            measurements: super::measurements::Measurements::new(exchanges.len()),
            exchanges: exchanges.into_iter().map(Arc::new).collect(),
            exchange_index: Arc::new(exchange_index),
            history: Arc::new(history),
        };
        observed.validate()?;
        Ok(observed)
    }
    /// Get committed host effects whose native transcript admission has not yet arrived.
    pub(crate) fn pending_file_changes(&self) -> &[crate::tools::lsp::HostFileChange] {
        &self.history.pending_file_changes
    }

    /// Check native and committed host changes, including effects awaiting a turn.
    pub(crate) fn has_plan_edits(&self) -> bool {
        self.summary_measurements().1
    }

    /// Obtain the incrementally maintained child totals, plan-edit flag and model label.
    pub(crate) fn summary_measurements(
        &self,
    ) -> (forge_exchange::agent::AgentTotals, bool, Option<String>) {
        let (totals, has_plan_edits, model) = self.measurements.totals(&self.exchanges);
        (
            totals,
            has_plan_edits
                || self.pending_file_changes().iter().any(|effect| {
                    effect
                        .changes
                        .files()
                        .iter()
                        .any(forge_exchange::change::authoring_change)
                }),
            self.model_label_for(model.as_deref()),
        )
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
            .map(|&index| self.exchanges[index].as_ref())
    }
    /// Replace an existing timeline snapshot only when its registered child ownership remains unchanged.
    pub(crate) fn replace_exchange(
        &mut self,
        mut replacement: Exchange,
        questions: &mut Option<crate::question::QuestionRows>,
    ) -> Result<Option<bool>, ObservedAgentError> {
        let Some(current) = self.exchange_mut(&replacement.id) else {
            return Ok(None);
        };
        if current.ordinal != replacement.ordinal
            || current.opening != replacement.opening
            || current.session_id != replacement.session_id
            || current.agent_id != replacement.agent_id
            || current
                .turn
                .iter()
                .map(|turn| turn.provider())
                .ne(replacement.turn.iter().map(|turn| turn.provider()))
        {
            return Err(ObservedAgentError::Ownership);
        }
        if let Some(questions) = questions.take() {
            questions.apply(&mut replacement);
        }
        if *current == replacement {
            current.metrics.user_wait_resume = replacement.metrics.user_wait_resume;
            return Ok(Some(false));
        }
        *current = replacement;
        Ok(Some(true))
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
                crate::exchange::ExchangeState::Running,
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
            Arc::make_mut(&mut self.exchange_index).insert(id, self.exchanges.len());
            self.measurements.mark(self.exchanges.len());
            self.exchanges.push(Arc::new(exchange));
            return Ok(ExchangeChange::Started {
                resumed_steering: false,
            });
        }
        let &position = self
            .exchange_index
            .get(&id)
            .context("native child turn missing")?;
        let exchange = Arc::make_mut(&mut self.exchanges[position]);
        ensure!(
            exchange.has_turn(&address),
            "native child turn changed ownership"
        );
        let change =
            exchange.observe_provider_evidence(&address.scope.into(), event, now_ms, Vec::new())?;
        if let ProviderEvent::Turn {
            event: TurnEvent::Completed(completed),
            ..
        } = event
        {
            use crate::exchange::ExchangeOutcome;
            use forge_provider_api::turn::TurnOutcome;
            let outcome = match completed.result().outcome() {
                TurnOutcome::Completed { .. } => ExchangeOutcome::Complete,
                TurnOutcome::Interrupted => ExchangeOutcome::Interrupted,
                TurnOutcome::Failed { .. } => ExchangeOutcome::Failed,
            };
            exchange.finish(outcome, completed.result().completed_at_ms())?;
        }
        let path_change = match &change {
            ExchangeChange::Terminal(_) => true,
            ExchangeChange::Tool(crate::exchange::ToolEdit::Lifecycle(edit)) => exchange
                .tool_history_record(&edit.call)
                .is_some_and(|(_, tool, _)| tool.kind == "file_change"),
            ExchangeChange::Tool(crate::exchange::ToolEdit::Metadata(edit)) => matches!(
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
        if self.history.pending_file_changes.iter().any(|effect| {
            self.head.owner.as_ref() != Some(&effect.scope.owner())
                || effect.scope.exchange_id != self.head.parent_scope.exchange_id
        }) {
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
                if agent.definition.is_some() {
                    self.description.definition.clone_from(&agent.definition);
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

/// Bind replay identity to the exact typed contents published at one native sequence.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
struct ObservedPublication {
    sequence: EventSequence,
    fingerprint: [u8; 32],
    observed_at_ms: i64,
}

#[derive(Deserialize)]
struct StoredObservedAgent {
    #[serde(flatten)]
    head: ObservedAgentHead,
    exchanges: Vec<Exchange>,
    #[serde(flatten)]
    history: ObservedAgentHistory,
}
impl TryFrom<StoredObservedAgent> for ObservedAgent {
    type Error = ObservedAgentError;
    /// Validate persisted ancestry and owned exchanges through the same domain contract.
    fn try_from(value: StoredObservedAgent) -> Result<Self, Self::Error> {
        Self::from_parts(value.head, value.exchanges, value.history)
    }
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
