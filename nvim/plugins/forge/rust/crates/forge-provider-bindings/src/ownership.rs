//! Resolve normalized identities to their immutable host invocation before delivery.
use forge_provider_api::agent::{AgentEvent, AgentId, AgentLifecycleEvent};
use forge_provider_api::events::EventDeliveryError;
use forge_provider_api::{
    BindingId, EventScope, InvocationScope, ItemId, ProviderEvent, ThreadId, TurnEvent, TurnId,
};
use forge_thread_identity::{ScopeOwner, ThreadOwner};
use std::collections::HashMap;

/// Distinguish retained provenance from a generation still authorized to mutate session metadata.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum NativeBindingStatus {
    Active,
    RetiredKnown,
}

/// Prove one observed native child belongs to its original registered delegation and generation.
#[derive(Clone, Debug)]
pub struct ObservedAgentAssociation {
    binding_id: BindingId,
    turn: InvocationScope,
}
impl ObservedAgentAssociation {
    /// Get the exact original native binding generation.
    pub fn binding_id(&self) -> &BindingId {
        &self.binding_id
    }
    /// Get only the explicitly requested registered child invocation; never select current work.
    pub fn turn(&self) -> &InvocationScope {
        &self.turn
    }
}

/// Retain ownership throughout preparation, foreground completion, and late observations.
pub struct OwnershipRegistry {
    binding: BindingId,
    retired: bool,
    operations: std::sync::Arc<super::operation::OperationRegistry>,
    owner: ThreadOwner,
    threads: HashMap<ThreadId, EventScope>,
    turns: HashMap<TurnId, RegisteredTurn>,
    child_owners: HashMap<ThreadId, ThreadOwner>,
    items: HashMap<(TurnId, ItemId), RegisteredItem>,
    agents: HashMap<AgentId, EventScope>,
    agent_threads: HashMap<AgentId, ThreadId>,
    parent_agents: HashMap<AgentId, AgentId>,
    retired_agents: std::collections::HashSet<AgentId>,
}
impl OwnershipRegistry {
    /// Create the ownership boundary for one native binding generation.
    pub(crate) fn new(
        binding: BindingId,
        owner: ThreadOwner,
        operations: std::sync::Arc<super::operation::OperationRegistry>,
    ) -> Self {
        let mut threads = HashMap::new();
        threads.insert(
            owner.thread_id(),
            EventScope::Binding {
                thread_id: forge_provider_api::ThreadId::from(owner.clone()),
            },
        );
        Self {
            binding,
            retired: false,
            operations,
            owner,
            threads,
            turns: HashMap::new(),
            child_owners: HashMap::new(),
            items: HashMap::new(),
            agents: HashMap::new(),
            agent_threads: HashMap::new(),
            parent_agents: HashMap::new(),
            retired_agents: Default::default(),
        }
    }
    /// Mark the original native generation unavailable for mutable session metadata.
    pub fn retire(&mut self) {
        self.retired = true;
    }
    /// Validate original owner and thread before permitting mutable session metadata.
    pub fn source_status(
        &self,
        owner: &ThreadOwner,
        thread: Option<&ThreadId>,
    ) -> Result<NativeBindingStatus, EventDeliveryError> {
        if owner != &self.owner || thread.is_some_and(|id| id != &owner.thread_id()) {
            return Err(conflict());
        }
        Ok(if self.retired {
            NativeBindingStatus::RetiredKnown
        } else {
            NativeBindingStatus::Active
        })
    }
    /// Resolve one child by its exact registered thread and original turn.
    pub fn observed_child(
        &self,
        thread: &ThreadId,
        turn: &TurnId,
    ) -> Result<ObservedAgentAssociation, EventDeliveryError> {
        let agent = self
            .agent_threads
            .iter()
            .find_map(|(agent, original)| (original == thread).then_some(agent))
            .ok_or_else(|| conflict())?;
        self.agents
            .get(agent)
            .and_then(EventScope::invocation)
            .ok_or_else(|| conflict())?;
        let original = self.turns.get(turn).ok_or_else(|| conflict())?;
        if thread != &original.thread_id {
            return Err(conflict());
        }
        Ok(ObservedAgentAssociation {
            binding_id: self.binding.clone(),
            turn: original.scope.clone(),
        })
    }

    /// Require an unbroken chain of live turns back to the original root invocation.
    /// Historical ownership is enough for display, but cannot authorize a new callback.
    pub fn live_child(
        &self,
        parent: &InvocationScope,
        child: &forge_provider_api::TurnAddress,
    ) -> Result<ObservedAgentAssociation, EventDeliveryError> {
        if self.retired
            || parent.owner() != self.owner
            || child.scope.owner().thread_id() != child.thread_id
            || child.scope.turn_id().map_err(|_| conflict())? != child.turn_id
        {
            return Err(conflict());
        }
        let proof = self.observed_child(&child.thread_id, &child.turn_id)?;
        if proof.turn() != &child.scope {
            return Err(conflict());
        }
        let mut scope = &child.scope;
        let mut seen = std::collections::HashSet::new();
        loop {
            let id = scope.turn_id().map_err(|_| conflict())?;
            let turn = self.turns.get(&id).ok_or_else(|| conflict())?;
            if turn.completed || &turn.scope != scope || !seen.insert(id) {
                return Err(conflict());
            }
            if scope == parent {
                return Ok(proof);
            }
            let agent = self
                .agent_threads
                .iter()
                .find_map(|(agent, thread)| (thread == &turn.thread_id).then_some(agent))
                .ok_or_else(|| conflict())?;
            if self.retired_agents.contains(agent) {
                return Err(conflict());
            }
            scope = self
                .agents
                .get(agent)
                .and_then(EventScope::invocation)
                .ok_or_else(|| conflict())?;
        }
    }

    /// Register an invocation before the adapter may dispatch native work.
    pub fn register_turn(&mut self, scope: InvocationScope) -> Result<(), EventDeliveryError> {
        if scope.owner() != self.owner {
            return Err(conflict());
        }
        let turn_id = scope.turn_id().map_err(|_| conflict())?;
        let thread_id = scope.owner().thread_id();
        if let Some(existing) = self.turns.get(&turn_id) {
            if existing.completed {
                return Err(conflict());
            }
            if existing.thread_id == thread_id && existing.scope == scope {
                return Ok(());
            }
            return Err(conflict());
        }
        self.turns.insert(
            turn_id,
            RegisteredTurn {
                thread_id,
                scope,
                completed: false,
            },
        );
        Ok(())
    }
    /// Learn a child conversation owner only from its immutable native registration.
    pub fn learn_thread_owner(
        &mut self,
        thread: &ThreadId,
        owner: ThreadOwner,
    ) -> Result<(), EventDeliveryError> {
        if thread == &self.owner.thread_id() {
            return if owner == self.owner {
                Ok(())
            } else {
                Err(conflict())
            };
        }
        if !self
            .agent_threads
            .values()
            .any(|original| original == thread)
            || owner.thread_id() != *thread
            || owner.session_id() != self.owner.session_id()
            || self
                .child_owners
                .get(thread)
                .is_some_and(|original| original != &owner)
        {
            return Err(conflict());
        }
        self.child_owners.insert(thread.clone(), owner);
        Ok(())
    }

    /// Admit an adapter-registered child turn only after its trusted parent association is known.
    pub fn admit_observed(
        &mut self,
        address: forge_provider_api::TurnAddress,
    ) -> Result<(), EventDeliveryError> {
        if let Some(existing) = self.turns.get(&address.turn_id) {
            if existing.thread_id == address.thread_id && existing.scope == address.scope {
                return Ok(());
            }
            return Err(conflict());
        }
        let original = self
            .threads
            .get(&address.thread_id)
            .and_then(EventScope::invocation)
            .ok_or_else(|| conflict())?;
        if address.thread_id != address.scope.owner().thread_id()
            || address.thread_id == self.owner.thread_id()
            || address.scope.owner().session_id() != self.owner.session_id()
            || address.scope.exchange_id != original.exchange_id
            || address.scope.turn_id().map_err(|_| conflict())? != address.turn_id
        {
            return Err(conflict());
        }
        if self
            .child_owners
            .get(&address.thread_id)
            .is_some_and(|owner| owner != &address.scope.owner())
        {
            return Err(conflict());
        }
        self.child_owners
            .insert(address.thread_id.clone(), address.scope.owner().clone());
        self.turns.insert(
            address.turn_id,
            RegisteredTurn {
                thread_id: address.thread_id,
                scope: address.scope,
                completed: false,
            },
        );
        Ok(())
    }
    /// Validate generation and all relationships before admitting this observation.
    pub fn resolve(
        &mut self,
        binding: &BindingId,
        event: &ProviderEvent,
    ) -> Result<EventScope, EventDeliveryError> {
        if binding != &self.binding {
            return Err(conflict());
        }
        match event {
            ProviderEvent::Provider {
                event: forge_provider_api::ProviderConnectionEvent::Warning(warning),
            } => self.warning_scope(&warning.scope),
            ProviderEvent::Provider {
                event:
                    forge_provider_api::ProviderConnectionEvent::CapabilitiesChanged(_)
                    | forge_provider_api::ProviderConnectionEvent::Unavailable(_),
            } => Ok(EventScope::Binding {
                thread_id: forge_provider_api::ThreadId::from(self.owner.clone()),
            }),
            ProviderEvent::Thread {
                thread_id,
                event:
                    forge_provider_api::ThreadEvent::CompactionUpdated {
                        turn_id: Some(turn_id),
                        ..
                    },
            } => {
                let turn = self.turns.get(turn_id).ok_or_else(conflict)?;
                if &turn.thread_id != thread_id {
                    return Err(conflict());
                }
                Ok(turn.scope.clone().into())
            }
            ProviderEvent::Thread { thread_id, .. } => {
                if thread_id == &self.owner.thread_id() {
                    return Ok(EventScope::Binding {
                        thread_id: forge_provider_api::ThreadId::from(self.owner.clone()),
                    });
                }
                self.child_owners
                    .get(thread_id)
                    .cloned()
                    .map(|owner| EventScope::Binding {
                        thread_id: owner.thread_id(),
                    })
                    .ok_or_else(|| conflict())
            }
            ProviderEvent::Turn {
                thread_id,
                turn_id,
                event,
            } => {
                let turn = self.turns.get_mut(turn_id).ok_or_else(|| conflict())?;
                if &turn.thread_id != thread_id {
                    return Err(conflict());
                }
                match event {
                    TurnEvent::Completed(_) => turn.completed = true,
                    TurnEvent::Started(_) if turn.completed => return Err(conflict()),
                    TurnEvent::Started(_)
                    | TurnEvent::Error { .. }
                    | TurnEvent::Status(_)
                    | TurnEvent::TodosChanged
                    | TurnEvent::InstructionRead(_)
                    | TurnEvent::Usage(_)
                    | TurnEvent::ModelResolved(_) => {}
                }
                Ok(turn.scope.clone().into())
            }
            ProviderEvent::Item {
                thread_id,
                turn_id,
                item_id,
                event,
            } => {
                let turn = self.turns.get(turn_id).ok_or_else(|| conflict())?;
                if &turn.thread_id != thread_id {
                    return Err(conflict());
                }
                let kind = item_kind(event);
                let expected_message = matches!(
                    event,
                    forge_provider_api::message::ItemEvent::Message { .. }
                );
                let expected_tool =
                    matches!(event, forge_provider_api::message::ItemEvent::Tool { .. });
                let address = (turn_id.clone(), item_id.clone());
                if let Some(item) = self.items.get_mut(&address) {
                    if kind.is_some_and(|kind| kind != item.kind) {
                        return Err(conflict());
                    }
                    if (expected_message
                        && !matches!(
                            item.kind,
                            ItemKind::UserMessage | ItemKind::AgentMessage | ItemKind::Reasoning
                        ))
                        || (expected_tool
                            && !matches!(
                                item.kind,
                                ItemKind::CommandExecution
                                    | ItemKind::FileChange
                                    | ItemKind::ToolCall
                            ))
                    {
                        return Err(conflict());
                    }
                    if turn.completed && !item.background {
                        return Err(conflict());
                    }
                    match event {
                        forge_provider_api::message::ItemEvent::Tool {
                            event: forge_provider_api::tool::ToolItemEvent::Backgrounded,
                        } => item.background = true,
                        forge_provider_api::message::ItemEvent::Started(_)
                        | forge_provider_api::message::ItemEvent::Message { .. }
                        | forge_provider_api::message::ItemEvent::Tool { .. }
                        | forge_provider_api::message::ItemEvent::Completed(_) => {}
                    }
                } else {
                    if turn.completed {
                        return Err(conflict());
                    }
                    let forge_provider_api::message::ItemEvent::Started(_) = event else {
                        return Err(conflict());
                    };
                    self.items.insert(
                        address,
                        RegisteredItem {
                            kind: kind.expect("started items always define their immutable type"),
                            background: false,
                        },
                    );
                }
                Ok(turn.scope.clone().into())
            }
            ProviderEvent::Agent { agent_id, event } => self.resolve_agent(agent_id, event),
        }
    }
    /// Validate warning identities without weakening them to connection scope.
    fn warning_scope(
        &self,
        scope: &forge_provider_api::WarningScope,
    ) -> Result<EventScope, EventDeliveryError> {
        use forge_provider_api::WarningScope;
        match scope {
            WarningScope::Provider => Ok(EventScope::Binding {
                thread_id: forge_provider_api::ThreadId::from(self.owner.clone()),
            }),
            WarningScope::Thread { thread_id } => {
                if thread_id == &self.owner.thread_id() {
                    return Ok(EventScope::Binding {
                        thread_id: forge_provider_api::ThreadId::from(self.owner.clone()),
                    });
                }
                self.child_owners
                    .get(thread_id)
                    .cloned()
                    .map(|owner| EventScope::Binding {
                        thread_id: owner.thread_id(),
                    })
                    .ok_or_else(|| conflict())
            }
            WarningScope::Turn { thread_id, turn_id } => {
                let turn = self.turns.get(turn_id).ok_or_else(|| conflict())?;
                if &turn.thread_id != thread_id {
                    return Err(conflict());
                }
                Ok(turn.scope.clone().into())
            }
            WarningScope::Item {
                thread_id,
                turn_id,
                item_id,
            } => {
                let turn = self.turns.get(turn_id).ok_or_else(|| conflict())?;
                if &turn.thread_id != thread_id
                    || !self.items.contains_key(&(turn_id.clone(), item_id.clone()))
                {
                    return Err(conflict());
                }
                Ok(turn.scope.clone().into())
            }
            WarningScope::Agent { agent_id } => {
                self.agents.get(agent_id).cloned().ok_or_else(|| conflict())
            }
            WarningScope::Operation { operation_id } => {
                self.operations
                    .resolve(operation_id, &self.binding, &self.owner)
            }
        }
    }
    /// Establish child association only from a known delegating turn or recorded agent.
    fn resolve_agent(
        &mut self,
        agent_id: &AgentId,
        event: &AgentEvent,
    ) -> Result<EventScope, EventDeliveryError> {
        match event {
            AgentEvent::Interaction(interaction) => {
                let turn = self
                    .turns
                    .get(&interaction.turn_id)
                    .ok_or_else(|| conflict())?;
                if turn.thread_id != interaction.thread_id {
                    return Err(conflict());
                }
                Ok(turn.scope.clone().into())
            }
            AgentEvent::Lifecycle { event } => {
                let agent = match event {
                    AgentLifecycleEvent::Started { agent, .. }
                    | AgentLifecycleEvent::Updated { agent, .. }
                    | AgentLifecycleEvent::Finished { agent, .. } => agent,
                };
                let scope = if let Some(delegation) = &agent.delegation {
                    let turn = self
                        .turns
                        .get(&delegation.parent_turn_id)
                        .ok_or_else(|| conflict())?;
                    if turn.thread_id != delegation.parent_thread_id {
                        return Err(conflict());
                    }
                    if let Some(item_id) = &delegation.parent_item_id
                        && !self
                            .items
                            .contains_key(&(delegation.parent_turn_id.clone(), item_id.clone()))
                    {
                        return Err(conflict());
                    }
                    EventScope::from(turn.scope.clone())
                } else {
                    self.agents
                        .get(agent_id)
                        .cloned()
                        .or_else(|| {
                            agent
                                .parent_agent_id
                                .as_ref()
                                .and_then(|parent| self.agents.get(parent).cloned())
                        })
                        .ok_or_else(|| conflict())?
                };
                if let Some(parent_id) = &agent.parent_agent_id {
                    let mut ancestor = Some(parent_id.clone());
                    let mut visited = std::collections::HashSet::new();
                    while let Some(parent) = ancestor {
                        if &parent == agent_id || !visited.insert(parent.clone()) {
                            return Err(conflict());
                        }
                        ancestor = self.parent_agents.get(&parent).cloned();
                    }
                    if self
                        .parent_agents
                        .get(agent_id)
                        .is_some_and(|original| original != parent_id)
                    {
                        return Err(conflict());
                    }
                    if parent_id != self.owner.agent_id() {
                        let parent = self.agents.get(parent_id).ok_or_else(|| conflict())?;
                        if parent.owner().session_id() != scope.owner().session_id() {
                            return Err(conflict());
                        }
                        if let Some(delegation) = &agent.delegation
                            && self.agent_threads.get(parent_id)
                                != Some(&delegation.parent_thread_id)
                        {
                            return Err(conflict());
                        }
                    } else if agent.delegation.as_ref().is_some_and(|delegation| {
                        delegation.parent_thread_id != self.owner.thread_id()
                    }) {
                        return Err(conflict());
                    }
                }
                if self
                    .agents
                    .get(agent_id)
                    .is_some_and(|existing| existing != &scope)
                {
                    return Err(conflict());
                }
                if let Some(thread_id) = &agent.thread_id {
                    if self
                        .agent_threads
                        .get(agent_id)
                        .is_some_and(|original| original != thread_id)
                        || self
                            .agent_threads
                            .iter()
                            .any(|(other, original)| other != agent_id && original == thread_id)
                    {
                        return Err(conflict());
                    }
                    if self
                        .threads
                        .get(thread_id)
                        .is_some_and(|existing| existing != &scope)
                    {
                        return Err(conflict());
                    }
                }
                if matches!(event, AgentLifecycleEvent::Started { .. })
                    && self.retired_agents.contains(agent_id)
                {
                    return Err(conflict());
                }
                if matches!(event, AgentLifecycleEvent::Finished { .. }) {
                    self.retired_agents.insert(agent_id.clone());
                }
                if let Some(parent) = &agent.parent_agent_id {
                    self.parent_agents.insert(agent_id.clone(), parent.clone());
                }
                self.agents.insert(agent_id.clone(), scope.clone());
                if let Some(thread_id) = &agent.thread_id {
                    self.threads.insert(thread_id.clone(), scope.clone());
                    self.agent_threads
                        .insert(agent_id.clone(), thread_id.clone());
                }
                Ok(scope)
            }
            AgentEvent::ConversationResolved { thread_id } => {
                if self
                    .agent_threads
                    .get(agent_id)
                    .is_some_and(|original| original != thread_id)
                    || self
                        .agent_threads
                        .iter()
                        .any(|(other, original)| other != agent_id && original == thread_id)
                {
                    return Err(conflict());
                }
                let scope = self
                    .agents
                    .get(agent_id)
                    .cloned()
                    .ok_or_else(|| conflict())?;
                if self
                    .threads
                    .get(thread_id)
                    .is_some_and(|existing| existing != &scope)
                {
                    return Err(conflict());
                }
                self.threads.insert(thread_id.clone(), scope.clone());
                self.agent_threads
                    .insert(agent_id.clone(), thread_id.clone());
                Ok(scope)
            }
        }
    }
}
struct RegisteredTurn {
    thread_id: ThreadId,
    scope: InvocationScope,
    completed: bool,
}
struct RegisteredItem {
    kind: ItemKind,
    background: bool,
}
#[derive(Clone, Copy, Eq, PartialEq)]
enum ItemKind {
    UserMessage,
    AgentMessage,
    Reasoning,
    CommandExecution,
    FileChange,
    ToolCall,
}
/// Read the immutable item kind from admission or final snapshots.
fn item_kind(event: &forge_provider_api::message::ItemEvent) -> Option<ItemKind> {
    use forge_provider_api::message::{ItemCompletion, ItemEvent, ItemStart};
    match event {
        ItemEvent::Started(start) => Some(match start {
            ItemStart::UserMessage(_) => ItemKind::UserMessage,
            ItemStart::AgentMessage(_) => ItemKind::AgentMessage,
            ItemStart::Reasoning(_) => ItemKind::Reasoning,
            ItemStart::CommandExecution(_) => ItemKind::CommandExecution,
            ItemStart::FileChange(_) => ItemKind::FileChange,
            ItemStart::ToolCall(_) => ItemKind::ToolCall,
        }),
        ItemEvent::Completed(completion) => Some(match completion {
            ItemCompletion::UserMessage(_) => ItemKind::UserMessage,
            ItemCompletion::AgentMessage(_) => ItemKind::AgentMessage,
            ItemCompletion::Reasoning(_) => ItemKind::Reasoning,
            ItemCompletion::CommandExecution(_) => ItemKind::CommandExecution,
            ItemCompletion::FileChange(_) => ItemKind::FileChange,
            ItemCompletion::ToolCall(_) => ItemKind::ToolCall,
        }),
        ItemEvent::Message { .. } | ItemEvent::Tool { .. } => None,
    }
}
/// Reject foreign or stale associations without reassigning their ownership.
#[track_caller]
fn conflict() -> EventDeliveryError {
    EventDeliveryError::Execution(forge_provider_api::ExecutionFault::ownership_conflict())
}
