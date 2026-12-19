use forge_provider_api::{
    AgentDescription, AgentEvent, AgentId, AgentLifecycleEvent, AgentOutcome, BindingId,
    InvocationScope, ItemEvent, ItemId, ItemStart, ProviderEvent, TurnEvent, TurnResult, events,
    testing::root_thread, turn::TurnOutcome,
};
use forge_provider_runtime::agent::ObservedAgent;

/// Siblings may use identical local item IDs without sharing completion.
#[tokio::test]
async fn native_siblings_keep_item_ownership_and_independent_collection() {
    let parent = InvocationScope::new(root_thread("orchard"), "harvest");
    let (sink, mut stream) = events::channel(BindingId::new("orchard").unwrap(), parent.clone());
    let mut runs = Vec::new();
    for name in ["north", "south"] {
        let description = AgentDescription {
            model: None,
            reasoning_effort: None,
            definition: None, nickname: Some(name.into()), task: None,
            parent_agent_id: None, delegation: None, thread_id: None,
        };
        let agent = ObservedAgent::start(
            &sink, &parent, AgentId::new(name).unwrap(), description, 1,
        ).await.unwrap();
        assert!(matches!(stream.recv().await.unwrap().unwrap().event,
            ProviderEvent::Agent { event: AgentEvent::Lifecycle {
                event: AgentLifecycleEvent::Started { agent, .. },
            }, .. } if agent.delegation.as_ref().unwrap().parent_turn_id == parent.turn_id));
        assert!(matches!(stream.recv().await.unwrap().unwrap().event,
            ProviderEvent::Turn { event: TurnEvent::Started(_), thread_id, .. }
            if thread_id == agent.address().thread_id));
        agent.item(ItemId::new("count").unwrap(), ItemEvent::Started(ItemStart::ToolCall(
            forge_provider_api::ToolDescriptor {
                name: "count".into(), title: name.into(),
                arguments: forge_provider_api::InspectableArguments::empty(), semantics: Default::default(),
            },
        ))).await.unwrap();
        assert!(matches!(stream.recv().await.unwrap().unwrap().event,
            ProviderEvent::Item { turn_id, .. } if turn_id == agent.address().turn_id));
        runs.push(agent);
    }
    while let Some(agent) = runs.pop() {
        let address = agent.address().clone();
        let result = TurnResult::new(TurnOutcome::Interrupted, 3, None, vec![], vec![], None).unwrap();
        agent.collected(result, 4).await.unwrap();
        assert!(matches!(stream.recv().await.unwrap().unwrap().event,
            ProviderEvent::Turn { event: TurnEvent::Completed(_), turn_id, .. } if turn_id == address.turn_id));
        assert!(matches!(stream.recv().await.unwrap().unwrap().event,
            ProviderEvent::Agent { event: AgentEvent::Lifecycle {
                event: AgentLifecycleEvent::Finished { outcome: AgentOutcome::Interrupted, .. },
            }, .. }));
    }
}
