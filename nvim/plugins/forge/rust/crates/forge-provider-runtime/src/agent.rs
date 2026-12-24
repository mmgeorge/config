//! Publish an independently observed child on the original provider stream.

use forge_provider_api::{
    AdapterActivity, AdapterActivityWriter, AgentActiveState, AgentDelegation, AgentDescription,
    AgentEvent, AgentId, AgentLifecycleEvent, AgentOutcome, AgentProfile, InvocationScope, ItemEvent,
    ItemId, ProviderError, ProviderEventSink, TurnAddress, TurnPublisher, TurnResult,
    turn::TurnOutcome,
};
use std::sync::Arc;

/// One native execution. The adapter retains it through collection, even when
/// the parent receives a handle before the child finishes.
pub struct AgentPublisher {
    id: AgentId,
    description: Arc<AgentDescription>,
    address: TurnAddress,
    writer: AdapterActivityWriter,
    publisher: TurnPublisher,
}

impl AgentPublisher {
    /// Publish the parent link before the first child turn or item.
    pub async fn start(
        sink: &ProviderEventSink,
        parent: &InvocationScope,
        id: AgentId,
        mut description: AgentDescription,
        started_at_ms: i64,
    ) -> Result<Self, ProviderError> {
        let conflict =
            || ProviderError::Execution(forge_provider_api::ExecutionError::ownership_conflict());
        let thread_id = parent.thread_id.child(&id).map_err(|_| conflict())?;
        if thread_id == parent.thread_id {
            return Err(conflict());
        }
        let scope = InvocationScope::new(thread_id.clone(), parent.exchange_id.clone());
        let address = TurnAddress {
            thread_id: thread_id.clone(),
            turn_id: scope.turn_id.clone(),
            scope,
        };
        let delegation = description.delegation.get_or_insert_with(|| AgentDelegation {
            parent_thread_id: parent.thread_id.clone(),
            parent_turn_id: parent.turn_id.clone(),
            parent_item_id: None,
        });
        if delegation.parent_thread_id != parent.thread_id || delegation.parent_turn_id != parent.turn_id {
            return Err(conflict());
        }
        description.thread_id = Some(thread_id);
        let description = Arc::new(description);
        let publisher = sink.child_turn_publisher(address.clone())?;
        let writer = sink.activity_writer().register_child_turn(address.clone())?;
        let agent = Self { id, description, address, writer, publisher };
        agent.lifecycle(AgentLifecycleEvent::Started {
            agent: agent.description.clone(),
            state: AgentActiveState::Running,
        }).await?;
        agent.publisher.start_handle().publish_started(started_at_ms).await?;
        Ok(agent)
    }

    /// Address child callbacks independently of the active root and siblings.
    pub fn address(&self) -> &TurnAddress {
        &self.address
    }

    /// Attach dispatch evidence that arrived after the start notification.
    pub fn confirm_model(&mut self, model: &str, effort: Option<&str>) {
        let description = Arc::make_mut(&mut self.description);
        description.model = Some(model.to_owned());
        description.reasoning_effort = effort.map(str::to_owned);
    }

    /// Publish the result of resolving a pending profile.
    pub async fn resolve_profile(&mut self, role: Option<String>) -> Result<(), ProviderError> {
        if !self.description.definition.is_pending() {
            return Ok(());
        }
        let mut agent = (*self.description).clone();
        agent.definition = role.into();
        let agent = Arc::new(agent);
        self.lifecycle(AgentLifecycleEvent::Updated {
            agent: agent.clone(),
            state: AgentActiveState::Running,
        })
        .await?;
        self.description = agent;
        Ok(())
    }

    /// Publish display metadata changes for the running child. Omitted fields
    /// retain their values and explicit clears remove the previous value.
    pub async fn update_metadata(
        &mut self,
        nickname: Option<Option<String>>,
        task: Option<Option<String>>,
    ) -> Result<(), ProviderError> {
        let nickname = nickname.filter(|value| value != &self.description.nickname);
        let task = task.filter(|value| value != &self.description.task);
        if nickname.is_none() && task.is_none() {
            return Ok(());
        }
        let description = Arc::make_mut(&mut self.description);
        if let Some(nickname) = nickname {
            description.nickname = nickname;
        }
        if let Some(task) = task {
            description.task = task;
        }
        self.lifecycle(AgentLifecycleEvent::Updated {
            agent: self.description.clone(),
            state: AgentActiveState::Running,
        })
        .await
    }

    /// Send activity under this turn's registered identity.
    pub fn writer(&self) -> &AdapterActivityWriter {
        &self.writer
    }

    /// Preserve native item IDs within the child turn.
    pub async fn item(&self, item_id: ItemId, event: ItemEvent) -> Result<(), ProviderError> {
        self.writer.send_wait(AdapterActivity::Item {
            thread_id: self.address.thread_id.clone(),
            turn_id: self.address.turn_id.clone(),
            item_id,
            event,
        }).await?;
        Ok(())
    }

    /// Publish the collected turn result before the final child lifecycle event.
    pub async fn collected(
        mut self,
        result: TurnResult,
        collected_at_ms: i64,
    ) -> Result<(), ProviderError> {
        let outcome = match result.outcome() {
            TurnOutcome::Completed { .. } => AgentOutcome::Completed,
            TurnOutcome::Unknown => AgentOutcome::Unknown,
            TurnOutcome::Interrupted => AgentOutcome::Interrupted,
            TurnOutcome::Failed { error, .. } => AgentOutcome::Failed(error),
        };
        if self.description.definition.is_pending() {
            Arc::make_mut(&mut self.description).definition = AgentProfile::Unavailable;
        }
        self.publisher.completed(result, collected_at_ms).await?;
        self.writer.send_wait(AdapterActivity::Agent {
            agent_id: self.id,
            event: AgentEvent::Lifecycle {
                event: AgentLifecycleEvent::Finished { agent: self.description, outcome },
            },
        }).await?;
        Ok(())
    }

    async fn lifecycle(&self, event: AgentLifecycleEvent) -> Result<(), ProviderError> {
        self.writer.send_wait(AdapterActivity::Agent {
            agent_id: self.id.clone(),
            event: AgentEvent::Lifecycle { event },
        }).await?;
        Ok(())
    }
}
