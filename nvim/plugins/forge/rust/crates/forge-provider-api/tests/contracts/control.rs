use async_trait::async_trait;
use forge_provider_api::ProviderError;
use forge_provider_api::control::{ProviderTools, ToolCall, ToolCallId};

/// Unsupported observed-child execution must not reuse the root tool authority.
#[tokio::test]
async fn observed_child_tools_deny_by_default_without_calling_root() {
    struct RootTools;
    #[async_trait]
    impl ProviderTools for RootTools {
        async fn call(
            &self,
            _: &forge_provider_api::InvocationScope,
            _: ToolCall,
        ) -> Result<String, ProviderError> {
            panic!("observed child execution must never fall back to root execution")
        }
    }
    let parent = forge_provider_api::InvocationScope::new(
        forge_provider_api::testing::root_thread("session"),
        "parent",
    );
    let child_scope = forge_provider_api::InvocationScope::new(
        parent
            .thread_id
            .child(&forge_provider_api::AgentId::new("child").unwrap())
            .unwrap(),
        "child-turn",
    );
    let child = forge_provider_api::TurnAddress {
        thread_id: child_scope.thread_id.clone(),
        turn_id: child_scope.turn_id().unwrap(),
        scope: child_scope,
    };
    let result = RootTools
        .call_observed_child(
            &parent,
            &child,
            ToolCall {
                item_id: None,
                id: ToolCallId::new("child-call").unwrap(),
                name: "host_tool".into(),
                arguments: forge_provider_api::InspectableArguments::empty()
                    .into_value()
                    .into(),
            },
        )
        .await;
    assert!(matches!(result, Err(ProviderError::Failure { failure, .. })
        if failure.kind() == forge_provider_api::ProviderFailureKind::Authorization));
}
