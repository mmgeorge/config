use forge_harness::agent::{AgentCoordinator, AgentToolScope};
use forge_harness::provider::ThreadOwner;
use serde_json::json;

/// Reject invalid tool requests before they can reach the agent coordinator.
#[tokio::test]
async fn tool_authority_rejects_children_foreign_roots_disabled_and_expired_turns() {
    let coordinator = AgentCoordinator::new("session".into());
    let child = ThreadOwner::new(
        "session".into(),
        forge_provider_api::AgentId::new("child").unwrap(),
    )
    .expect("registered session and agent identities are nonempty");
    assert!(AgentToolScope::new(child, "parent".into(), coordinator.clone()).is_err());
    assert!(
        AgentToolScope::new(
            ThreadOwner::root("foreign"),
            "parent".into(),
            coordinator.clone()
        )
        .is_err()
    );
    let (scope, lease) = AgentToolScope::new(
        ThreadOwner::root("session"),
        "parent".into(),
        coordinator.clone(),
    )
    .unwrap();
    assert!(scope.invoke("agent_list", json!({})).await.is_err());
    assert!(
        scope
            .invoke("agent_activity", json!({"target":"child"}))
            .await
            .is_err()
    );
    assert!(
        scope
            .invoke("agent_tool_output", json!({"call_ref":"foreign"}))
            .await
            .is_err()
    );
    assert!(coordinator.try_receive().is_none());
    coordinator.set_enabled(true);
    assert!(scope.available());
    for limit in [0, 21] {
        assert!(
            scope
                .invoke("agent_activity", json!({"target":"child","limit":limit}))
                .await
                .is_err()
        );
    }
    for limit in [0, 32001] {
        assert!(
            scope
                .invoke(
                    "agent_tool_output",
                    json!({"call_ref":"foreign","limit":limit})
                )
                .await
                .is_err()
        );
    }
    assert!(
        scope
            .invoke(
                "agent_spawn",
                json!({"profile":"worker","text":"task","execution_owner":{"session_id":"foreign"}})
            )
            .await
            .is_err()
    );
    assert!(coordinator.try_receive().is_none());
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
    assert!(
        scope.available(),
        "reenabling must restore the same live root scope"
    );
    drop(lease);
    assert!(!scope.available());
    assert!(scope.invoke("agent_list", json!({})).await.is_err());
    assert!(coordinator.try_receive().is_none());
}
