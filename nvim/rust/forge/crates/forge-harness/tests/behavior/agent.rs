use forge_harness::agent::{
    ActivityRequest, AgentCoordinator, AgentInstruction, AgentToolScope, ListAgents,
    SpawnAgentRequest, ToolOutputRequest,
};
use forge_harness::provider::ThreadOwner;
use forge_provider_api::control::{ToolCall, ToolCallId};

fn call(name: &str, arguments: impl serde::Serialize) -> ToolCall {
    ToolCall::new(ToolCallId::new(name).unwrap(), name, arguments).unwrap()
}

async fn assert_rejected(scope: &AgentToolScope, call: ToolCall) {
    assert!(
        scope
            .invoke(&call.name, call.arguments.as_ref())
            .await
            .is_err(),
        "{} accepted {:?}",
        call.name,
        call.arguments
    );
}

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
    for request in [
        call("agent_activity", activity(Some(0))),
        call("agent_activity", activity(Some(21))),
        call("agent_tool_output", output(0)),
        call("agent_tool_output", output(32001)),
        call("agent_spawn", forged),
    ] {
        assert_rejected(&scope, request).await;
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
    for request in [
        call("agent_list", ListAgents::default()),
        call("agent_activity", activity(None)),
        call("agent_tool_output", output(8000)),
    ] {
        assert_rejected(&scope, request).await;
    }
    assert!(coordinator.try_receive().is_none());
    coordinator.set_enabled(true);
    assert!(scope.available());
    coordinator.set_enabled(false);
    assert!(!scope.available());
    assert_rejected(&scope, call("agent_spawn", spawn())).await;
    assert_rejected(
        &scope,
        call(
            "agent_followup",
            AgentInstruction {
                target: "worker-1".into(),
                message: "task".into(),
            },
        ),
    )
    .await;
    assert!(coordinator.try_receive().is_none());
    coordinator.set_enabled(true);
    assert!(scope.available());
    drop(lease);
    assert!(!scope.available());
    assert_rejected(&scope, call("agent_list", ListAgents::default())).await;
    assert!(coordinator.try_receive().is_none());
}
