use forge_provider_api::{
    AdapterActivity, AgentDescription, AgentEvent, AgentId, AgentLifecycleEvent, AgentOutcome,
    AgentProfile, BindingId, InvocationScope, ItemEvent, ItemId, ItemStart, ProviderEvent,
    TurnEvent, TurnResult, events, testing::root_thread, turn::TurnOutcome,
};
use forge_provider_runtime::agent::AgentPublisher;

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
            definition: AgentProfile::Pending,
            nickname: Some(name.into()),
            task: None,
            parent_agent_id: None,
            delegation: None,
            thread_id: None,
        };
        let agent =
            AgentPublisher::start(&sink, &parent, AgentId::new(name).unwrap(), description, 1)
                .await
                .unwrap();
        assert!(matches!(stream.recv().await.unwrap().unwrap().event,
            ProviderEvent::Agent { event: AgentEvent::Lifecycle {
                event: AgentLifecycleEvent::Started { agent, .. },
            }, .. } if agent.delegation.as_ref().unwrap().parent_turn_id == parent.turn_id));
        assert!(matches!(stream.recv().await.unwrap().unwrap().event,
            ProviderEvent::Turn { event: TurnEvent::Started(_), thread_id, .. }
            if thread_id == agent.address().thread_id));
        agent
            .writer()
            .send_wait(AdapterActivity::Item {
                thread_id: agent.address().thread_id.clone(),
                turn_id: agent.address().turn_id.clone(),
                item_id: ItemId::new("count").unwrap(),
                event: ItemEvent::Started(ItemStart::ToolCall(
                    forge_provider_api::ToolDescriptor {
                        name: "count".into(),
                        title: name.into(),
                        arguments: forge_provider_api::InspectableArguments::empty(),
                        semantics: Default::default(),
                    },
                )),
            })
            .await
            .unwrap();
        assert!(matches!(stream.recv().await.unwrap().unwrap().event,
            ProviderEvent::Item { turn_id, .. } if turn_id == agent.address().turn_id));
        runs.push(agent);
    }
    while let Some(agent) = runs.pop() {
        let address = agent.address().clone();
        let result =
            TurnResult::new(TurnOutcome::Interrupted, 3, None, vec![], vec![], None).unwrap();
        agent.collected(result, 4).await.unwrap();
        assert!(matches!(stream.recv().await.unwrap().unwrap().event,
            ProviderEvent::Turn { event: TurnEvent::Completed(_), turn_id, .. } if turn_id == address.turn_id));
        assert!(matches!(stream.recv().await.unwrap().unwrap().event,
            ProviderEvent::Agent { event: AgentEvent::Lifecycle {
                event: AgentLifecycleEvent::Finished { agent, outcome: AgentOutcome::Interrupted },
            }, .. } if agent.definition == AgentProfile::Unavailable));
    }
}

#[tokio::test]
async fn pending_agent_profile_is_published_after_resolution() {
    let parent = InvocationScope::new(root_thread("orchard"), "harvest");
    let (sink, mut stream) = events::channel(BindingId::new("orchard").unwrap(), parent.clone());
    let description = AgentDescription {
        model: None,
        reasoning_effort: None,
        definition: AgentProfile::Pending,
        nickname: None,
        task: None,
        parent_agent_id: None,
        delegation: None,
        thread_id: None,
    };
    let id = AgentId::new("north").unwrap();
    let mut agent = AgentPublisher::start(&sink, &parent, id.clone(), description, 1)
        .await
        .unwrap();
    let started = stream.recv().await.unwrap().unwrap().event;
    assert!(
        matches!(started, ProviderEvent::Agent { event: AgentEvent::Lifecycle {
        event: AgentLifecycleEvent::Started { agent, .. },
    }, .. } if agent.definition.is_pending())
    );
    let _turn = stream.recv().await.unwrap().unwrap();

    agent
        .resolve_profile(Some("surveyor".into()))
        .await
        .unwrap();
    let update = stream.recv().await.unwrap().unwrap().event;
    assert!(
        matches!(update, ProviderEvent::Agent { agent_id, event: AgentEvent::Lifecycle {
        event: AgentLifecycleEvent::Updated { agent, .. },
    }, .. } if agent_id == id && agent.definition.as_deref() == Some("surveyor"))
    );
}
