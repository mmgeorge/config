use forge_harness::agent::{AgentCoordinator, AgentToolScope};
use forge_harness::provider::ThreadOwner;
use serde_json::json;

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
    for (tool, arguments) in [
        ("agent_activity", json!({"target":"child","limit":0})),
        ("agent_activity", json!({"target":"child","limit":21})),
        ("agent_tool_output", json!({"call_ref":"foreign","limit":0})),
        (
            "agent_tool_output",
            json!({"call_ref":"foreign","limit":32001}),
        ),
        (
            "agent_spawn",
            json!({"profile":"worker","text":"task","execution_owner":{"session_id":"foreign"}}),
        ),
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
        ("agent_list", json!({})),
        ("agent_activity", json!({"target":"child"})),
        ("agent_tool_output", json!({"call_ref":"foreign"})),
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
            .invoke("agent_spawn", json!({"profile":"worker","text":"task"}))
            .await
            .is_err()
    );
    assert!(
        scope
            .invoke(
                "agent_followup",
                json!({"target":"worker-1","message":"task"})
            )
            .await
            .is_err()
    );
    assert!(coordinator.try_receive().is_none());
    coordinator.set_enabled(true);
    assert!(scope.available());
    drop(lease);
    assert!(!scope.available());
    assert!(scope.invoke("agent_list", json!({})).await.is_err());
    assert!(coordinator.try_receive().is_none());
}
