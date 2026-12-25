use super::{ToolDefinition, ToolError, ToolResult};
use async_trait::async_trait;
use forge_provider_api::InvocationScope;
use forge_provider_api::host_tools::{ProviderTools, ToolCall, ToolReply};
use std::sync::{Arc, Mutex, Weak};

/// The typed host boundary served by the private MCP endpoint.
#[async_trait]
pub(crate) trait McpEndpoint: Send + Sync {
    async fn definitions(&self) -> Vec<ToolDefinition>;
    async fn call(&self, call: ToolCall) -> ToolResult<ToolReply>;
}

/// Route one binding's stable HTTP endpoint to the invocation active at admission.
pub(crate) struct BindingTools {
    definitions: Vec<ToolDefinition>,
    /// The shortened catalog served in place of `definitions`, for a provider that drops large
    /// definitions.
    compact: Option<Vec<ToolDefinition>>,
    active: Mutex<Option<BindingTarget>>,
}

struct BindingTarget {
    scope: InvocationScope,
    invocation: Weak<dyn ProviderTools>,
}

impl BindingTools {
    /// Create an idle endpoint with the binding's stable tool catalog.
    ///
    /// `compact` serves shortened definitions for the large tools and answers a contract
    /// request for one of them with its full definition.
    pub(crate) fn new(definitions: Vec<ToolDefinition>, compact: bool) -> Self {
        Self {
            compact: compact.then(|| forge_tools::compact::compact_definitions(&definitions)),
            definitions,
            active: Mutex::new(None),
        }
    }

    /// Install the fully prepared invocation before its native prompt is sent.
    pub(crate) fn bind(&self, scope: &InvocationScope, invocation: Arc<dyn ProviderTools>) {
        let target = BindingTarget {
            scope: scope.clone(),
            invocation: Arc::downgrade(&invocation),
        };
        *self
            .active
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner) = Some(target);
    }

    /// Revoke the exact target, including when a retry has reused the invocation scope.
    pub(crate) fn unbind(&self, invocation: &dyn ProviderTools) {
        let mut active = self
            .active
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if active
            .as_ref()
            .is_some_and(|target| std::ptr::addr_eq(target.invocation.as_ptr(), invocation))
        {
            *active = None;
        }
    }
}

#[async_trait]
impl McpEndpoint for BindingTools {
    async fn definitions(&self) -> Vec<ToolDefinition> {
        self.compact.as_ref().unwrap_or(&self.definitions).clone()
    }

    async fn call(&self, call: ToolCall) -> ToolResult<ToolReply> {
        // A contract request reads a definition and runs nothing, so it needs no invocation.
        if self.compact.is_some()
            && let Some(definition) = self
                .definitions
                .iter()
                .find(|definition| definition.name == call.name)
            && call.arguments.is_object()
            && let Ok(query) = forge_tools::decode_arguments(call.arguments.as_ref())
            && forge_tools::compact::requests_contract(definition, query)
        {
            return Ok(ToolReply::succeeded(forge_tools::compact::contract(definition)));
        }
        let (scope, invocation) = self
            .active
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .as_ref()
            .and_then(|target| {
                target
                    .invocation
                    .upgrade()
                    .map(|invocation| (target.scope.clone(), invocation))
            })
            .ok_or_else(|| {
                ToolError::MissingState("No Forge invocation accepts tool calls".into())
            })?;
        invocation
            .call_http_reply(&scope, call)
            .await
            .map_err(|error| ToolError::Operation(Box::new(error)))
    }
}

#[cfg(test)]
mod binding_tests {
    use super::*;
    use forge_provider_api::host_tools::ToolCallId;

    struct FixedReply(ToolReply);

    #[async_trait]
    impl ProviderTools for FixedReply {
        async fn call(
            &self,
            _: &crate::session::provider::InvocationScope,
            _: ToolCall,
        ) -> Result<String, forge_provider_api::ProviderError> {
            Ok(self.0.text.clone())
        }

        async fn call_reply(
            &self,
            _: &crate::session::provider::InvocationScope,
            _: ToolCall,
        ) -> Result<ToolReply, forge_provider_api::ProviderError> {
            Ok(self.0.clone())
        }
    }

    /// Keep one URL while the bound tool authority changes and retires.
    #[tokio::test]
    async fn binding_routes_only_to_the_installed_invocation() {
        let endpoint = BindingTools::new(Vec::new(), false);
        let call = || {
            ToolCall::new(
                ToolCallId::new("fixture-call").unwrap(),
                "fixture",
                crate::session::tools::mcp::Empty {},
            )
            .unwrap()
        };
        assert!(endpoint.call(call()).await.is_err());

        let scope = forge_provider_api::InvocationScope::new(
            forge_provider_api::testing::root_thread("binding-owner"),
            "fixture-turn",
        );
        let original: Arc<dyn ProviderTools> =
            Arc::new(FixedReply(ToolReply::succeeded("original")));
        endpoint.bind(&scope, original.clone());
        assert_eq!(endpoint.call(call()).await.unwrap(), ToolReply::succeeded("original"));

        let successor: Arc<dyn ProviderTools> =
            Arc::new(FixedReply(ToolReply::failed("successor")));
        endpoint.bind(&scope, successor.clone());
        endpoint.unbind(original.as_ref());
        let successor_reply = endpoint.call(call()).await.unwrap();
        assert_eq!(successor_reply, ToolReply::failed("successor"));
        endpoint.unbind(successor.as_ref());
        assert!(endpoint.call(call()).await.is_err());
    }
}
