//! Persist provider-observed children without granting managed task authority.
use crate::provider::ScopeOwner;

use crate::exchange::{Exchange, ExchangeOpening, ExchangeOutcome};
use crate::provider::events::NativeEventSource;
use crate::provider::{
    EventScope, InvocationScope, ObservedAgentAssociation, ThreadOwner, TurnAddress,
};
use forge_provider_api::agent::{
    AgentActiveState, AgentDescription, AgentEvent, AgentId, AgentLifecycleEvent, AgentOutcome,
};
use forge_provider_api::{
    BindingId, EventSequence, ProviderEvent, ThreadEvent, ThreadId, TurnEvent,
};
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};
use std::collections::HashMap;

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
    /// Create a generation-scoped identity from already checked components.
    pub(crate) fn new(binding_id: BindingId, agent_id: AgentId) -> Self {
        Self {
            binding_id,
            agent_id,
        }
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

/// Reject unproved ownership, conflicting lifecycle evidence, or source-order regression.
#[derive(Debug, thiserror::Error)]
pub(crate) enum ObservedAgentError {
    /// The observation does not belong to its registered original agent and parent.
    #[error("observed native child ownership conflicts with its registered association")]
    Ownership,
    /// A terminal lifecycle summary cannot be rewritten or implicitly restarted.
    #[error("observed native child lifecycle conflicts with its retained outcome")]
    Lifecycle,
    /// The ordered publisher cannot regress its binding sequence.
    #[error("observed native child publication sequence regressed from {previous} to {received}")]
    Sequence { previous: u64, received: u64 },
    /// A child item or accounting event arrived without its own admitted start.
    #[error("observed native child event has no admitted turn")]
    MissingTurn,
    /// Existing exchange reducers rejected contradictory native contents.
    #[error("observed native child exchange rejected an observation")]
    Exchange(#[source] anyhow::Error),
    /// Typed observation serialization could not establish a replay fingerprint.
    #[error("observed native child replay contents could not be encoded")]
    Encoding(#[source] serde_json::Error),
}

/// Identify the record admitted by a checked native publication.
pub(crate) enum ObservedNativeEvent {
    /// The native cursor already contains this publication.
    Replay,
    /// Record thread evidence without opening a turn.
    Thread(ObservedThreadEvent),
    /// Reduce against the exact observed child exchange.
    Turn(ObservedTurnTarget),
}

/// Address one child exchange by its binding-qualified identity and original turn.
pub(crate) struct ObservedTurnTarget {
    /// Stable exchange identifier derived from child generation and native turn.
    pub(crate) id: String,
    /// Native turn under the child conversation and original invocation.
    pub(crate) address: TurnAddress,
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
/// Fallible mutations consume the transaction's loaded record. A rejected mutation drops it
/// and leaves the committed history in storage.
#[derive(Debug, Deserialize, Serialize)]
#[serde(try_from = "StoredObservedAgent")]
pub struct ObservedAgent {
    #[serde(flatten)]
    head: ObservedAgentHead,
    exchanges: Vec<Exchange>,
    #[serde(skip)]
    exchange_index: HashMap<String, usize>,
    #[serde(flatten)]
    history: ObservedAgentHistory,
}

/// Keep ancillary observations distinct from the frequently written child head.
#[derive(Debug, Default, Deserialize, Serialize)]
pub(crate) struct ObservedAgentHistory {
    #[serde(default)]
    thread_events: Vec<ObservedThreadEvent>,
    #[serde(default)]
    host_events: Vec<ObservedHostEvent>,
    pending_file_changes: Vec<crate::tools::lsp::HostFileChange>,
}
impl ObservedAgent {
    /// Borrow the bounded child record for an addressed write.
    pub(crate) fn head(&self) -> &ObservedAgentHead {
        &self.head
    }

    /// Borrow ancillary evidence independently of the child's turns.
    pub(crate) fn history(&self) -> &ObservedAgentHistory {
        &self.history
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
    /// Freeze host display observation without fabricating native terminal evidence or timestamps.
    pub(crate) fn mark_unavailable(&mut self) -> bool {
        let has_unfinished_exchange = self
            .exchanges
            .iter()
            .any(|exchange| !exchange.is_finished());
        if !self.head.mark_unavailable(has_unfinished_exchange) {
            return false;
        }
        let boundary = self.observation_boundary_ms();
        for exchange in &mut self.exchanges {
            exchange.pause(boundary);
        }
        true
    }
    /// End a live child whose delegating exchange the user cancelled.
    ///
    /// The provider may report such a child's end late, only at shutdown, or as a completion
    /// it reached before the stop arrived, so the host records the interruption at the cancel:
    /// each open child turn ends interrupted at `now_ms` and the lifecycle reads finished.
    /// A child that already finished, lost observation, or never reported activity keeps its
    /// state.
    pub(crate) fn interrupt_for_cancelled_parent(
        mut self,
        now_ms: i64,
    ) -> Result<Option<Self>, ObservedAgentError> {
        if self.head.availability == ObservedAgentAvailability::Unavailable
            || !matches!(self.head.state, ObservedAgentState::Active(_))
        {
            return Ok(None);
        }
        for exchange in self
            .exchanges
            .iter_mut()
            .filter(|exchange| !exchange.is_finished())
        {
            exchange
                .finish(ExchangeOutcome::Interrupted, now_ms)
                .map_err(ObservedAgentError::Exchange)?;
        }
        self.head.state = ObservedAgentState::Finished(AgentOutcome::Interrupted);
        self.head.updated_at_ms = now_ms;
        self.validate()?;
        Ok(Some(self))
    }
    /// Get independently owned child exchanges in admission order.
    pub fn exchanges(&self) -> &[Exchange] {
        &self.exchanges
    }

    pub(crate) fn exchange_mut(&mut self, id: &str) -> Option<&mut Exchange> {
        self.exchange_index
            .get(id)
            .map(|&index| &mut self.exchanges[index])
    }

    pub(crate) fn exchange_at_mut(&mut self, position: usize) -> Option<&mut Exchange> {
        self.exchanges.get_mut(position)
    }

    /// Check that a scoped publication starts at the retained child boundary.
    pub(crate) fn projected_boundary_matches(&self, head: &ObservedAgentHead) -> bool {
        &self.head == head
    }

    /// Advance the heading after its scoped contents have committed to presentation.
    pub(crate) fn update_projected_head(&mut self, head: &ObservedAgentHead) {
        debug_assert_eq!(self.head.key, head.key);
        self.head = head.clone();
    }

    pub(crate) fn update_projected_history(&mut self, history: ObservedAgentHistory) {
        self.history.pending_file_changes = history.pending_file_changes;
    }

    pub(crate) fn host_event_count(&self) -> usize {
        self.history.host_events.len()
    }

    pub(crate) fn project_host_event(&mut self, event: ObservedHostEvent) {
        self.history.push_host_event(event);
    }

    pub(crate) fn can_project_thread_event(
        &self,
        head: &ObservedAgentHead,
        event: &ObservedThreadEvent,
    ) -> bool {
        head.publication
            .as_ref()
            .is_some_and(|publication| publication.sequence == event.sequence)
            && self
                .history
                .thread_events
                .last()
                .is_none_or(|prior| prior.sequence < event.sequence)
    }

    pub(crate) fn project_thread_event(&mut self, event: ObservedThreadEvent) {
        self.history.push_thread(event);
    }

    pub(crate) fn projected_history_matches(
        &self,
        previous: [u8; 32],
    ) -> Result<bool, ObservedAgentError> {
        Ok(self.history.fingerprint()? == previous)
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
            exchanges,
            exchange_index,
            history,
        };
        observed.validate()?;
        Ok(observed)
    }
    /// Get committed host effects whose native transcript admission has not yet arrived.
    pub(crate) fn pending_file_changes(&self) -> &[crate::tools::lsp::HostFileChange] {
        &self.history.pending_file_changes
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
    /// Validate generation-scoped native ancestry without inventing an unresolved parent.
    pub(crate) fn hierarchy<'agent>(
        agents: impl IntoIterator<Item = &'agent Self>,
    ) -> Result<Vec<Option<usize>>, ObservedAgentError> {
        ObservedAgentHead::hierarchy(agents.into_iter().map(|agent| &agent.head))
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
        if crate::codec::to_value(&*current).map_err(ObservedAgentError::Encoding)?
            == crate::codec::to_value(&replacement).map_err(ObservedAgentError::Encoding)?
        {
            current.output_store = replacement.output_store;
            current.metrics.user_wait_resume = replacement.metrics.user_wait_resume;
            return Ok(Some(false));
        }
        *current = replacement;
        Ok(Some(true))
    }

    /// Validate loaded records before their contents can enter host routing or rendering.
    fn validate(&self) -> Result<(), ObservedAgentError> {
        self.head.validate()?;
        if (self.head.publication.is_none() && !self.exchanges.is_empty())
            || self.history.thread_events.iter().any(|event| {
                self.head
                    .publication
                    .as_ref()
                    .is_none_or(|publication| event.sequence > publication.sequence)
            })
            || self
                .history
                .thread_events
                .windows(2)
                .any(|events| events[0].sequence >= events[1].sequence)
            || self.history.host_events.iter().any(|event| {
                self.head.owner.as_ref() != Some(&event.scope.owner())
                    || event.scope.invocation().is_some_and(|scope| {
                        scope.exchange_id != self.head.parent_scope.exchange_id
                    })
            })
        {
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
        for exchange in &self.exchanges {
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
    /// Get the exact original binding and agent identity.
    pub(crate) fn key(&self) -> &ObservedAgentKey {
        &self.key
    }

    /// Get the registry-proven parent invocation.
    pub(crate) fn parent_scope(&self) -> &InvocationScope {
        &self.parent_scope
    }

    /// Get the registry-proven native parent, when available.
    pub(crate) fn parent_agent_id(&self) -> Option<&AgentId> {
        self.parent_agent_id.as_ref()
    }

    /// Get the bound child conversation owner.
    pub(crate) fn owner(&self) -> Option<&ThreadOwner> {
        self.owner.as_ref()
    }

    /// Get the provider's retained description.
    pub(crate) fn description(&self) -> &AgentDescription {
        &self.description
    }

    /// Get the identified child conversation, when known.
    pub(crate) fn thread_id(&self) -> Option<&ThreadId> {
        self.thread_id.as_ref()
    }

    /// Get the provider's latest child lifecycle evidence.
    pub(crate) fn state(&self) -> ObservedAgentState {
        self.state
    }

    /// Get host observation availability.
    pub(crate) fn availability(&self) -> ObservedAgentAvailability {
        self.availability
    }

    /// Freeze observation unless it already ended or the child is wholly finished.
    pub(crate) fn mark_unavailable(&mut self, has_unfinished_exchange: bool) -> bool {
        if self.availability == ObservedAgentAvailability::Unavailable
            || matches!(self.state, ObservedAgentState::Finished(_)) && !has_unfinished_exchange
        {
            return false;
        }
        self.availability = ObservedAgentAvailability::Unavailable;
        true
    }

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

    /// Get the latest accepted effect time.
    pub(crate) fn updated_at_ms(&self) -> i64 {
        self.updated_at_ms
    }

    /// Get the stable timeline identity of this binding-qualified child.
    pub(crate) fn storage_id(&self) -> String {
        serde_json::to_string(&self.key).expect("checked identity serialization is infallible")
    }

    /// Detect a lifecycle edit that affects the child heading or its frozen history clock.
    pub(crate) fn presentation_changed_from(&self, previous: &Self) -> bool {
        self.description != previous.description
            || self.state != previous.state
            || self.availability != previous.availability
            || self.created_at_ms != previous.created_at_ms
            || (self.availability == ObservedAgentAvailability::Unavailable
                && self.observation_boundary_ms() != previous.observation_boundary_ms())
    }

    fn observation_boundary_ms(&self) -> i64 {
        self.publication
            .as_ref()
            .map_or(self.created_at_ms, |publication| publication.observed_at_ms)
    }

    /// Apply lifecycle metadata under the exact bridge proof without creating native turn evidence.
    pub(crate) fn observe_agent(
        &mut self,
        association: &ObservedAgentAssociation,
        source: &NativeEventSource,
        event: &AgentEvent,
        now_ms: i64,
    ) -> Result<bool, ObservedAgentError> {
        if !self.admit_observation(association, source, &("agent", event), now_ms)? {
            return Ok(false);
        }
        match event {
            AgentEvent::ConversationResolved { thread_id } => {
                retain_identity(&mut self.thread_id, thread_id)?;
                retain_identity(&mut self.description.thread_id, thread_id)?;
            }
            AgentEvent::Lifecycle { event } => {
                let (description, state) = match event {
                    AgentLifecycleEvent::Started { agent, state }
                    | AgentLifecycleEvent::Updated { agent, state } => {
                        (agent, ObservedAgentState::Active(*state))
                    }
                    AgentLifecycleEvent::Finished { agent, outcome } => {
                        (agent, ObservedAgentState::Finished(*outcome))
                    }
                };
                if let ObservedAgentState::Finished(previous) = self.state
                    && state != ObservedAgentState::Finished(previous)
                {
                    return Err(ObservedAgentError::Lifecycle);
                }
                self.refine_description(description)?;
                self.state = state;
            }
        }
        self.updated_at_ms = now_ms;
        self.validate()?;
        Ok(true)
    }
    /// Admit or replay one event before opening its exact history record.
    pub(crate) fn admit_native_event(
        &mut self,
        association: &ObservedAgentAssociation,
        source: &NativeEventSource,
        scope: &EventScope,
        event: &ProviderEvent,
        now_ms: i64,
    ) -> Result<ObservedNativeEvent, ObservedAgentError> {
        if !self.admit_observation(association, source, &("native", scope, event), now_ms)? {
            return Ok(ObservedNativeEvent::Replay);
        }
        let target = match event {
            ProviderEvent::Thread { thread_id, event } => {
                if self.thread_id.as_ref() != Some(thread_id)
                    || self.owner.as_ref() != Some(&scope.owner())
                {
                    return Err(ObservedAgentError::Ownership);
                }
                ObservedNativeEvent::Thread(ObservedThreadEvent {
                    sequence: source.sequence,
                    event: event.clone(),
                })
            }
            ProviderEvent::Turn {
                thread_id, turn_id, ..
            }
            | ProviderEvent::Item {
                thread_id, turn_id, ..
            } => {
                let original = association.turn().ok_or(ObservedAgentError::Ownership)?;
                if scope.invocation() != Some(original)
                    || self.thread_id.as_ref() != Some(thread_id)
                    || original
                        .turn_id()
                        .map_err(|_| ObservedAgentError::Ownership)?
                        != *turn_id
                {
                    return Err(ObservedAgentError::Ownership);
                }
                ObservedNativeEvent::Turn(ObservedTurnTarget {
                    id: self.exchange_id(turn_id),
                    address: TurnAddress {
                        scope: original.clone(),
                        thread_id: thread_id.clone(),
                        turn_id: turn_id.clone(),
                    },
                })
            }
            ProviderEvent::Provider { .. } | ProviderEvent::Agent { .. } => {
                return Err(ObservedAgentError::Ownership);
            }
        };
        self.updated_at_ms = now_ms;
        Ok(target)
    }

    pub(crate) fn exchange_id(&self, turn_id: &forge_provider_api::TurnId) -> String {
        self.key.exchange_id(turn_id)
    }

    pub(crate) fn admit_host_scope(
        &mut self,
        association: &ObservedAgentAssociation,
        scope: &EventScope,
        now_ms: i64,
    ) -> Result<(), ObservedAgentError> {
        self.associate(association)?;
        if self.owner.as_ref() != Some(&scope.owner())
            || scope
                .invocation()
                .is_some_and(|invocation| association.turn() != Some(invocation))
        {
            return Err(ObservedAgentError::Ownership);
        }
        self.updated_at_ms = now_ms;
        Ok(())
    }

    /// Validate native ancestry using child headers alone.
    pub(crate) fn hierarchy<'agent>(
        agents: impl IntoIterator<Item = &'agent Self>,
    ) -> Result<Vec<Option<usize>>, ObservedAgentError> {
        let agents: Vec<_> = agents.into_iter().collect();
        let mut identities = std::collections::HashSet::new();
        let mut parent = Vec::new();
        for (index, child) in agents.iter().enumerate() {
            if !identities.insert(&child.key) {
                return Err(ObservedAgentError::Ownership);
            }
            let candidates: Vec<_> = agents
                .iter()
                .enumerate()
                .filter(|(other, candidate)| {
                    *other != index
                        && candidate.key.binding_id == child.key.binding_id
                        && child.parent_agent_id.as_ref().map_or_else(
                            || candidate.owner.as_ref() == Some(&child.parent_scope.owner()),
                            |parent| &candidate.key.agent_id == parent,
                        )
                })
                .map(|(index, _)| index)
                .collect();
            if candidates.len() > 1 {
                return Err(ObservedAgentError::Ownership);
            }
            parent.push(candidates.first().copied());
        }
        for index in 0..agents.len() {
            let mut path = std::collections::HashSet::new();
            let mut next = Some(index);
            while let Some(index) = next {
                if !path.insert(index) {
                    return Err(ObservedAgentError::Ownership);
                }
                next = parent[index];
            }
        }
        Ok(parent)
    }

    /// Create an unobserved child exclusively from the bridge's trusted registration proof.
    pub(crate) fn registered(
        association: &ObservedAgentAssociation,
        now_ms: i64,
    ) -> Result<Self, ObservedAgentError> {
        let agent = Self {
            key: ObservedAgentKey::new(
                association.binding_id().clone(),
                association.agent_id().clone(),
            ),
            parent_scope: association.parent().clone(),
            parent_agent_id: association.parent_agent_id().cloned(),
            description: AgentDescription {
                parent_agent_id: None,
                delegation: None,
                thread_id: None,
                definition: None,
                nickname: None,
                task: None,
            },
            thread_id: association.thread_id().cloned(),
            owner: association.owner().cloned(),
            state: ObservedAgentState::NotObserved,
            availability: ObservedAgentAvailability::Available,
            created_at_ms: now_ms,
            updated_at_ms: now_ms,
            publication: None,
        };
        agent.validate_identity()?;
        Ok(agent)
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

    /// Merge only registry-confirmed identity refinements while retaining the original parent.
    fn associate(
        &mut self,
        association: &ObservedAgentAssociation,
    ) -> Result<(), ObservedAgentError> {
        if self.key.binding_id != *association.binding_id()
            || self.key.agent_id != *association.agent_id()
            || self.parent_scope != *association.parent()
        {
            return Err(ObservedAgentError::Ownership);
        }
        if let Some(parent) = association.parent_agent_id() {
            retain_identity(&mut self.parent_agent_id, parent)?;
        }
        if let Some(thread) = association.thread_id() {
            retain_identity(&mut self.thread_id, thread)?;
        }
        if let Some(owner) = association.owner() {
            retain_identity(&mut self.owner, owner)?;
        }
        self.validate_identity()
    }

    /// Validate replay against the offered identity without committing metadata on a duplicate.
    fn admit_observation(
        &mut self,
        association: &ObservedAgentAssociation,
        source: &NativeEventSource,
        event: &impl Serialize,
        observed_at_ms: i64,
    ) -> Result<bool, ObservedAgentError> {
        let retained = (
            self.parent_agent_id.clone(),
            self.thread_id.clone(),
            self.owner.clone(),
        );
        self.associate(association)?;
        let changed = self.admit_source(source, fingerprint(event)?, observed_at_ms)?;
        if !changed {
            (self.parent_agent_id, self.thread_id, self.owner) = retained;
        }
        Ok(changed)
    }
    /// Consume one position from the authoritative ordered native publisher.
    fn admit_source(
        &mut self,
        source: &NativeEventSource,
        fingerprint: [u8; 32],
        observed_at_ms: i64,
    ) -> Result<bool, ObservedAgentError> {
        if source.binding_id != self.key.binding_id || source.sequence.get() == 0 {
            return Err(ObservedAgentError::Ownership);
        }
        if let Some(previous) = &self.publication {
            let regressed = || ObservedAgentError::Sequence {
                previous: previous.sequence.get(),
                received: source.sequence.get(),
            };
            if source.sequence < previous.sequence {
                return Err(regressed());
            }
            if source.sequence == previous.sequence {
                if fingerprint != previous.fingerprint {
                    return Err(regressed());
                }
                return Ok(false);
            }
        }
        self.publication = Some(ObservedPublication {
            sequence: source.sequence,
            fingerprint,
            observed_at_ms,
        });
        Ok(true)
    }

    /// Retain independently arriving relationships and replace only positively supplied display fields.
    fn refine_description(
        &mut self,
        description: &AgentDescription,
    ) -> Result<(), ObservedAgentError> {
        if let Some(parent) = &description.parent_agent_id {
            retain_identity(&mut self.description.parent_agent_id, parent)?;
        }
        if let Some(delegation) = &description.delegation {
            retain_identity(&mut self.description.delegation, delegation)?;
        }
        if let Some(thread) = &description.thread_id {
            retain_identity(&mut self.description.thread_id, thread)?;
            retain_identity(&mut self.thread_id, thread)?;
        }
        if let Some(definition) = &description.definition {
            self.description.definition = Some(definition.clone());
        }
        if let Some(nickname) = &description.nickname {
            self.description.nickname = Some(nickname.clone());
        }
        if let Some(task) = &description.task {
            self.description.task = Some(task.clone());
        }
        self.validate_identity()
    }
}

impl ObservedTurnTarget {
    /// Establish the first exchange owned by this native child turn.
    pub(crate) fn admit(
        &self,
        ordinal: u64,
        head: &ObservedAgentHead,
        host_events: &[ObservedHostEvent],
        event: &ProviderEvent,
    ) -> Result<Exchange, ObservedAgentError> {
        if head.availability == ObservedAgentAvailability::Unavailable {
            return Err(ObservedAgentError::Ownership);
        }
        let ProviderEvent::Turn {
            event: TurnEvent::Started(started),
            ..
        } = event
        else {
            return Err(ObservedAgentError::MissingTurn);
        };
        let mut exchange = Exchange::observed(
            self.id.clone(),
            ordinal,
            self.address.clone(),
            started.started_at_ms,
        )
        .map_err(ObservedAgentError::Exchange)?;
        for host in host_events {
            if host.scope.invocation() == Some(&self.address.scope) {
                apply_observed_host(&mut exchange, &host.scope, &host.event, host.observed_at_ms)?;
            }
        }
        Ok(exchange)
    }

    /// Apply evidence to this exchange and report whether it or pending host effects changed.
    pub(crate) fn reduce(
        &self,
        exchange: &mut Exchange,
        history: &mut ObservedAgentHistory,
        event: &ProviderEvent,
        now_ms: i64,
    ) -> Result<bool, ObservedAgentError> {
        if exchange.id != self.id || !exchange.has_turn(&self.address) {
            return Err(ObservedAgentError::Ownership);
        }
        let scope = EventScope::Invocation {
            invocation: self.address.scope.clone(),
        };
        let mut changed = exchange
            .observe_provider_event(&scope, event, now_ms)
            .map_err(ObservedAgentError::Exchange)?;
        if let ProviderEvent::Turn {
            event: TurnEvent::Completed(completed),
            ..
        } = event
        {
            changed |= !exchange.is_finished() || exchange.provider_retry.is_some();
            let outcome = ExchangeOutcome::for_native_turn_outcome(completed.result().outcome());
            exchange
                .finish(outcome, completed.result().completed_at_ms())
                .map_err(ObservedAgentError::Exchange)?;
        }
        let pending = history.pending_file_change_count();
        history.flush_turn_effects(exchange, &self.address.scope)?;
        Ok(changed || history.pending_file_change_count() != pending)
    }
}

impl ObservedAgentHistory {
    /// Borrow the only mutable ancillary records. Sealed observations own separate rows.
    pub(crate) fn pending_history(&self) -> impl Serialize + '_ {
        #[derive(Serialize)]
        struct PendingHistory<'a> {
            pending_file_changes: &'a [crate::tools::lsp::HostFileChange],
        }
        PendingHistory {
            pending_file_changes: &self.pending_file_changes,
        }
    }
    /// Compare decoded ancillary observations independently of JSON object order.
    pub(crate) fn fingerprint(&self) -> Result<[u8; 32], ObservedAgentError> {
        let mut value =
            crate::codec::to_value(self.pending_history()).map_err(ObservedAgentError::Encoding)?;
        value.sort_all_objects();
        fingerprint(&value)
    }

    pub(crate) fn pending_file_changes(&self) -> &[crate::tools::lsp::HostFileChange] {
        &self.pending_file_changes
    }

    /// Append an accepted thread observation independently of turn history.
    pub(crate) fn push_thread(&mut self, event: ObservedThreadEvent) {
        self.thread_events.push(event);
    }

    /// Get the number of host file changes still awaiting native source ownership.
    pub(crate) fn pending_file_change_count(&self) -> usize {
        self.pending_file_changes.len()
    }

    pub(crate) fn push_host_event(&mut self, event: ObservedHostEvent) {
        self.host_events.push(event);
    }

    pub(crate) fn retain_file_change(
        &mut self,
        effect: &crate::tools::lsp::HostFileChange,
    ) -> Result<(), ObservedAgentError> {
        if let Some(previous) = self
            .pending_file_changes
            .iter_mut()
            .find(|previous| previous.scope == effect.scope && previous.call_id == effect.call_id)
        {
            if previous.changes != effect.changes
                || previous
                    .native_item_id
                    .as_ref()
                    .zip(effect.native_item_id.as_ref())
                    .is_some_and(|(old, new)| old != new)
            {
                return Err(ObservedAgentError::Ownership);
            }
            if previous.native_item_id.is_none() {
                previous.native_item_id = effect.native_item_id.clone();
            }
        } else {
            self.pending_file_changes.push(effect.clone());
        }
        Ok(())
    }

    pub(crate) fn flush_file_changes(
        &mut self,
        scope: &InvocationScope,
        mut apply: impl FnMut(&crate::tools::lsp::HostFileChange) -> Result<bool, ObservedAgentError>,
    ) -> Result<(), ObservedAgentError> {
        let mut pending = Vec::new();
        for effect in self.pending_file_changes.drain(..) {
            if &effect.scope != scope || !apply(&effect)? {
                pending.push(effect);
            }
        }
        self.pending_file_changes = pending;
        Ok(())
    }

    pub(crate) fn could_apply_file_change_to(
        &self,
        invocation: &InvocationScope,
        item: &forge_provider_api::ItemId,
    ) -> bool {
        self.pending_file_changes.iter().any(|effect| {
            &effect.scope == invocation
                && effect
                    .native_item_id
                    .as_ref()
                    .is_none_or(|owner| owner == item)
        })
    }

    fn flush_turn_effects(
        &mut self,
        exchange: &mut Exchange,
        scope: &InvocationScope,
    ) -> Result<(), ObservedAgentError> {
        self.flush_file_changes(scope, |effect| {
            if effect_matches_exchange(effect, exchange) {
                exchange
                    .record_host_file_change(effect)
                    .map_err(ObservedAgentError::Exchange)?;
                Ok(true)
            } else {
                Ok(false)
            }
        })
    }
}

/// Bind replay identity to the exact typed contents published at one native sequence.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
struct ObservedPublication {
    sequence: EventSequence,
    fingerprint: [u8; 32],
    observed_at_ms: i64,
}

/// Retain host-policy history without granting adapter publication or managed task authority.
#[derive(Debug, Deserialize, Serialize)]
pub(crate) struct ObservedHostEvent {
    pub(crate) scope: EventScope,
    pub(crate) event: crate::provider::HostEvent,
    pub(crate) observed_at_ms: i64,
}

/// Retain thread-level observations separately from canonical child-turn completion.
#[derive(Debug, Deserialize, Serialize)]
pub(crate) struct ObservedThreadEvent {
    sequence: EventSequence,
    event: ThreadEvent,
}

impl ObservedThreadEvent {
    pub(crate) fn sequence(&self) -> EventSequence {
        self.sequence
    }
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

/// Retain one identity refinement without erasing or silently replacing known ownership.
fn retain_identity<T: Clone + Eq>(
    retained: &mut Option<T>,
    incoming: &T,
) -> Result<(), ObservedAgentError> {
    if retained
        .as_ref()
        .is_some_and(|retained| retained != incoming)
    {
        return Err(ObservedAgentError::Ownership);
    }
    *retained = Some(incoming.clone());
    Ok(())
}

fn effect_matches_exchange(
    effect: &crate::tools::lsp::HostFileChange,
    exchange: &Exchange,
) -> bool {
    exchange.turn.iter().any(|turn| {
        turn.provider().scope == effect.scope
            && effect
                .native_item_id
                .as_ref()
                .is_none_or(|item| exchange.tool(turn.id(), item).is_some())
    })
}

/// Apply permission waiting and committed host history to the exact registered child exchange.
pub(crate) fn apply_observed_host(
    exchange: &mut Exchange,
    scope: &EventScope,
    event: &crate::provider::HostEvent,
    now_ms: i64,
) -> Result<(), ObservedAgentError> {
    if let crate::provider::HostEvent::PermissionApproval { event, .. } = event {
        let (request_id, pending) = match event {
            crate::provider::PermissionApprovalEvent::Requested(request) => {
                (&request.request_id, true)
            }
            crate::provider::PermissionApprovalEvent::Resolved(resolution) => {
                (&resolution.request_id, false)
            }
            crate::provider::PermissionApprovalEvent::Cancelled(cancellation) => {
                (&cancellation.request_id, false)
            }
        };
        exchange.observe_blocker(
            format!("approval:observed:{}", request_id.as_str()),
            pending,
            now_ms,
        );
    }
    exchange
        .observe_host_event(scope, event, now_ms)
        .map_err(ObservedAgentError::Exchange)?;
    Ok(())
}

/// Compare typed replay contents without retaining a second native payload or dispatching on JSON.
fn fingerprint(value: &impl Serialize) -> Result<[u8; 32], ObservedAgentError> {
    let encoded = serde_json::to_vec(value).map_err(ObservedAgentError::Encoding)?;
    Ok(Sha256::digest(encoded).into())
}
