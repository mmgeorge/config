//! Decode and project the native-child shape used by existing timeline and snapshot payloads.
use crate::provider::ScopeOwner;

use crate::exchange::{Exchange, ExchangeOpening};
use crate::provider::{EventScope, InvocationScope, ThreadOwner};
use crate::tools::lsp::HostFileChange;
use forge_provider_api::agent::{AgentActiveState, AgentDescription, AgentId, AgentOutcome};
use forge_provider_api::{BindingId, EventSequence, ThreadEvent, ThreadId};
use serde::{Deserialize, Serialize};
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
    head: ObservedAgentHead,
    exchanges: Vec<Exchange>,
    #[serde(skip)]
    exchange_index: HashMap<String, usize>,
    #[serde(flatten)]
    history: ObservedAgentHistory,
}

impl PartialEq for ObservedAgent {
    /// Compare published fields independently of resident state.
    fn eq(&self, other: &Self) -> bool {
        let Self {
            head,
            exchanges,
            exchange_index: _,
            history,
        } = self;
        *head == other.head && *exchanges == other.exchanges && *history == other.history
    }
}

/// Keep ancillary observations distinct from the child header in decoded payloads.
#[derive(Clone, Debug, Default, Deserialize, Serialize, PartialEq)]
pub(crate) struct ObservedAgentHistory {
    #[serde(default)]
    thread_events: Vec<ObservedThreadEvent>,
    #[serde(default)]
    host_events: Vec<ObservedHostEvent>,
    pending_file_changes: Vec<HostFileChange>,
}

impl ObservedAgent {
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

    pub(crate) fn exchange_mut(&mut self, id: &str) -> Option<&mut Exchange> {
        self.exchange_index
            .get(id)
            .map(|&index| &mut self.exchanges[index])
    }

    pub(crate) fn exchange_at_mut(&mut self, position: usize) -> Option<&mut Exchange> {
        self.exchanges.get_mut(position)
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

    /// Validate decoded records before rendering their owned contents.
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
        serde_json::to_string(&self.key).expect("checked identity serialization is infallible")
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

/// Retain host-policy history without granting adapter publication or managed task authority.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
pub(crate) struct ObservedHostEvent {
    pub(crate) scope: EventScope,
    pub(crate) event: crate::provider::HostEvent,
    pub(crate) observed_at_ms: i64,
}

/// Retain thread-level observations separately from canonical child-turn completion.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct ObservedThreadEvent {
    sequence: EventSequence,
    event: ThreadEvent,
}

impl PartialEq for ObservedThreadEvent {
    /// The provider's live error explanation is absent from published history.
    fn eq(&self, other: &Self) -> bool {
        self.sequence == other.sequence
            && match (&self.event, &other.event) {
                (
                    ThreadEvent::Error { error: left, .. },
                    ThreadEvent::Error { error: right, .. },
                ) => left == right,
                (ThreadEvent::IdentityResolved(left), ThreadEvent::IdentityResolved(right)) => {
                    left == right
                }
                (ThreadEvent::ContextUsage(left), ThreadEvent::ContextUsage(right)) => {
                    left == right
                }
                (ThreadEvent::TerminalsUpdated(left), ThreadEvent::TerminalsUpdated(right)) => {
                    left == right
                }
                (
                    ThreadEvent::CompactionUpdated {
                        turn_id,
                        compaction,
                    },
                    ThreadEvent::CompactionUpdated {
                        turn_id: other_turn,
                        compaction: other_compaction,
                    },
                ) => turn_id == other_turn && compaction == other_compaction,
                _ => false,
            }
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
