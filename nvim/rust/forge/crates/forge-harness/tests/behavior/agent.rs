use forge_harness::agent::{
    ActivityRequest, AgentCoordinator, AgentInstruction, AgentToolScope, ListAgents,
    SpawnAgentRequest, ToolOutputRequest,
};
use forge_harness::provider::ThreadOwner;
use serde_json::to_value;

fn activity(limit: Option<usize>) -> ActivityRequest {
    ActivityRequest {
        target: "child".into(),
        limit,
    }
}

fn output(limit: usize) -> ToolOutputRequest {
    ToolOutputRequest {
        call_ref: "foreign".into(),
        offset: 0,
        limit,
    }
}

fn spawn() -> SpawnAgentRequest {
    SpawnAgentRequest {
        profile: Some("worker".into()),
        text: "task".into(),
        access: None,
    }
}

/// Reject invalid tool requests before they can reach the agent coordinator.
#[test]
fn only_the_owning_root_can_open_an_agent_tool_scope() {
    let coordinator = AgentCoordinator::new("session".into());
    let child = ThreadOwner::new(
        "session".into(),
        forge_provider_api::AgentId::new("child").unwrap(),
    )
    .unwrap();
    for owner in [child, ThreadOwner::root("foreign")] {
        assert!(AgentToolScope::new(owner, "parent".into(), coordinator.clone()).is_err());
    }
}

#[tokio::test]
async fn agent_tools_reject_invalid_limits_and_forged_owners_before_dispatch() {
    let coordinator = AgentCoordinator::new("session".into());
    coordinator.set_enabled(true);
    let (scope, _lease) = AgentToolScope::new(
        ThreadOwner::root("session"),
        "parent".into(),
        coordinator.clone(),
    )
    .unwrap();
    assert!(scope.available());
    #[derive(serde::Serialize)]
    struct ForgedSpawn {
        #[serde(flatten)]
        request: SpawnAgentRequest,
        execution_owner: ThreadOwner,
    }
    let forged = ForgedSpawn {
        request: spawn(),
        execution_owner: ThreadOwner::root("foreign"),
    };
    for (tool, arguments) in [
        ("agent_activity", to_value(activity(Some(0))).unwrap()),
        ("agent_activity", to_value(activity(Some(21))).unwrap()),
        ("agent_tool_output", to_value(output(0)).unwrap()),
        ("agent_tool_output", to_value(output(32001)).unwrap()),
        ("agent_spawn", to_value(forged).unwrap()),
    ] {
        assert!(
            scope.invoke(tool, &arguments).await.is_err(),
            "{tool} accepted {arguments}"
        );
    }
    assert!(coordinator.try_receive().is_none());
}

#[tokio::test]
async fn reenabling_tools_restores_only_a_live_turn() {
    let coordinator = AgentCoordinator::new("session".into());
    let (scope, lease) = AgentToolScope::new(
        ThreadOwner::root("session"),
        "parent".into(),
        coordinator.clone(),
    )
    .unwrap();
    for (tool, arguments) in [
        ("agent_list", to_value(ListAgents::default()).unwrap()),
        ("agent_activity", to_value(activity(None)).unwrap()),
        ("agent_tool_output", to_value(output(8000)).unwrap()),
    ] {
        assert!(scope.invoke(tool, arguments).await.is_err(), "{tool}");
    }
    assert!(coordinator.try_receive().is_none());
    coordinator.set_enabled(true);
    assert!(scope.available());
    coordinator.set_enabled(false);
    assert!(!scope.available());
    assert!(
        scope
            .invoke("agent_spawn", to_value(spawn()).unwrap())
            .await
            .is_err()
    );
    assert!(
        scope
            .invoke(
                "agent_followup",
                to_value(AgentInstruction {
                    target: "worker-1".into(),
                    message: "task".into()
                })
                .unwrap()
            )
            .await
            .is_err()
    );
    assert!(coordinator.try_receive().is_none());
    coordinator.set_enabled(true);
    assert!(scope.available());
    drop(lease);
    assert!(!scope.available());
    assert!(
        scope
            .invoke("agent_list", to_value(ListAgents::default()).unwrap())
            .await
            .is_err()
    );
    assert!(coordinator.try_receive().is_none());
}
