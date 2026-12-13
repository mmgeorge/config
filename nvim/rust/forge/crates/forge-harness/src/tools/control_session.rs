use super::{
    ControlToolDefinition, ControlToolExecutor, ControlToolInvocation, ControlTurnContext,
    ToolError, ToolResult,
};
use crate::provider::{HarnessEventSink, HostEvent, ProviderCompletion};
use async_trait::async_trait;
use forge_provider_api::control::{ToolCall, ToolOutcome};
use serde::Serialize;
use std::sync::{Arc, Mutex as StdMutex};
use tokio::sync::{Mutex, Notify, RwLock};

/// The typed host boundary served by the private MCP endpoint.
#[async_trait]
pub(crate) trait ControlEndpoint: Send + Sync {
    async fn definitions(&self) -> Vec<ControlToolDefinition>;
    async fn call(&self, call: ToolCall) -> ToolResult<ControlReply>;
}

/// Route one binding's stable HTTP endpoint to the invocation active at admission.
pub(crate) struct BindingControl {
    definitions: Vec<ControlToolDefinition>,
    /// The shortened catalog served in place of `definitions`, for a provider that drops large
    /// definitions.
    compact: Option<Vec<ControlToolDefinition>>,
    active: StdMutex<Option<std::sync::Weak<ControlSession>>>,
}

impl BindingControl {
    /// Create an idle endpoint with the binding's stable tool catalog.
    ///
    /// `compact` serves shortened definitions for the large tools and answers a contract
    /// request for one of them with its full definition.
    pub(crate) fn new(definitions: Vec<ControlToolDefinition>, compact: bool) -> Self {
        Self {
            compact: compact.then(|| forge_tools::compact::compact_definitions(&definitions)),
            definitions,
            active: StdMutex::new(None),
        }
    }

    /// Install the fully prepared invocation before its native prompt is sent.
    pub(crate) fn bind(&self, invocation: &Arc<ControlSession>) {
        *self
            .active
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner) = Some(Arc::downgrade(invocation));
    }

    /// Revoke the exact target, including when a retry has reused the invocation scope.
    pub(crate) fn unbind(&self, invocation: &Arc<ControlSession>) {
        let mut active = self
            .active
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if active
            .as_ref()
            .is_some_and(|target| target.ptr_eq(&Arc::downgrade(invocation)))
        {
            *active = None;
        }
    }
}

#[async_trait]
impl ControlEndpoint for BindingControl {
    async fn definitions(&self) -> Vec<ControlToolDefinition> {
        self.compact.as_ref().unwrap_or(&self.definitions).clone()
    }

    async fn call(&self, call: ToolCall) -> ToolResult<ControlReply> {
        // A contract request reads a definition and runs nothing, so it needs no invocation.
        if self.compact.is_some()
            && let Some(definition) = self
                .definitions
                .iter()
                .find(|definition| definition.name == call.name)
            && forge_tools::compact::requests_contract(definition, &call.arguments)
        {
            return Ok(ControlReply {
                message: forge_tools::compact::contract(definition),
                outcome: ToolOutcome::Succeeded,
            });
        }
        let invocation = self
            .active
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .as_ref()
            .and_then(std::sync::Weak::upgrade)
            .ok_or_else(|| {
                ToolError::MissingState("No Forge invocation accepts tool calls".into())
            })?;
        invocation.call(call).await
    }
}

/// Retain the host tool outcome alongside the existing MCP text payload.
#[derive(Clone, Debug, Serialize)]
pub(crate) struct ControlReply {
    /// Carry the tool's model-visible message.
    pub(crate) message: String,
    /// Carry the outcome for the native MCP error field.
    #[serde(skip)]
    pub(crate) outcome: ToolOutcome,
}

struct ActiveControl {
    authoring_directory: Option<std::path::PathBuf>,
    executor: Arc<ControlToolExecutor>,
    sink: HarnessEventSink,
    tools: std::collections::HashSet<String>,
    output: Mutex<ProviderCompletion>,
}

#[derive(Default)]
struct ControlState {
    accepting: bool,
    active: Option<Arc<ActiveControl>>,
    pending_calls: usize,
}

/// Owns Harness tool execution and effects independently of native provider events.
#[derive(Default)]
pub(crate) struct ControlSession {
    definitions: RwLock<Vec<ControlToolDefinition>>,
    state: StdMutex<ControlState>,
    changed: Notify,
    host: StdMutex<Option<HostDelegate>>,
}

#[derive(Clone)]
struct HostDelegate {
    scope: crate::provider::InvocationScope,
    tools: std::sync::Weak<dyn forge_provider_api::control::ProviderTools>,
}

struct PendingControlCall<'session> {
    session: &'session ControlSession,
}

impl Drop for PendingControlCall<'_> {
    fn drop(&mut self) {
        let mut state = self
            .session
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        state.pending_calls -= 1;
        drop(state);
        self.session.changed.notify_waiters();
    }
}

impl ControlSession {
    /// Get whether the current executor retained a physical mutation collection failure.
    pub(crate) fn mutation_failed(&self) -> bool {
        self.state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .active
            .as_ref()
            .is_some_and(|active| active.executor.mutation_failed())
    }

    pub(crate) fn new(definitions: Vec<ControlToolDefinition>) -> Self {
        Self {
            definitions: RwLock::new(definitions),
            state: StdMutex::new(ControlState::default()),
            changed: Notify::new(),
            host: StdMutex::new(None),
        }
    }

    /// Route native MCP calls through the same scoped commit and replay boundary as direct callbacks.
    pub(crate) fn bind_host(
        &self,
        scope: crate::provider::InvocationScope,
        tools: std::sync::Weak<dyn forge_provider_api::control::ProviderTools>,
    ) {
        *self
            .host
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner) =
            Some(HostDelegate { scope, tools });
    }

    pub(crate) async fn begin(&self, mut context: ControlTurnContext, sink: HarnessEventSink) {
        context.question_invocation = sink.invocation_scope().ok().cloned();
        self.close().await;
        self.host
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .take();
        let active = Arc::new(ActiveControl {
            authoring_directory: context
                .plan_authoring
                .as_ref()
                .map(|authoring| authoring.directory()),
            executor: Arc::new(ControlToolExecutor::new(context)),
            sink,
            tools: self
                .definitions
                .read()
                .await
                .iter()
                .map(|tool| tool.name.to_owned())
                .collect(),
            output: Mutex::new(ProviderCompletion::default()),
        });
        let mut state = self
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        state.active = Some(active);
        state.accepting = true;
    }

    pub(crate) async fn take_output(&self) -> ProviderCompletion {
        let active = self
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .active
            .clone();
        match active {
            Some(active) => std::mem::take(&mut *active.output.lock().await),
            None => ProviderCompletion::default(),
        }
    }

    /// Revoke admission without waiting for an in-flight tool.
    pub(crate) fn cancel_admission(&self) -> Option<Arc<ControlToolExecutor>> {
        let active = {
            let mut state = self
                .state
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            state.accepting = false;
            state.active.clone()
        };
        let executor = active.map(|active| active.executor.clone());
        if let Some(executor) = &executor {
            executor.cancel();
        }
        executor
    }

    pub(crate) async fn cancel(&self) -> Option<Arc<ControlToolExecutor>> {
        self.cancel_admission()
    }

    pub(crate) async fn close(&self) {
        if let Some(executor) = self.cancel().await {
            executor.close().await;
        }
        self.wait_for_calls().await;
    }

    /// Collect normal foreground effects without turning completion into tool cancellation.
    pub(crate) async fn finish(&self) {
        let active = {
            let mut state = self
                .state
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            state.accepting = false;
            state.active.clone()
        };
        let executor = active.map(|active| active.executor.clone());
        if let Some(executor) = executor {
            executor.finish().await;
        }
        self.wait_for_calls().await;
    }

    async fn wait_for_calls(&self) {
        loop {
            let changed = self.changed.notified();
            tokio::pin!(changed);
            changed.as_mut().enable();
            if self
                .state
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .pending_calls
                == 0
            {
                return;
            }
            changed.await;
        }
    }

    fn admit_call(&self, name: &str) -> ToolResult<(Arc<ActiveControl>, PendingControlCall<'_>)> {
        let mut state = self.state.lock().map_err(|_| {
            ToolError::MissingState("Tool is unavailable in the active invocation".into())
        })?;
        if !state.accepting {
            return Err(ToolError::MissingState(
                "Tool is unavailable in the active invocation".into(),
            ));
        }
        let active = state
            .active
            .as_ref()
            .filter(|active| active.tools.contains(name))
            .cloned()
            .ok_or_else(|| ToolError::MissingState(crate::tools::unavailable_tool_reason(name)))?;
        state.pending_calls = state.pending_calls.checked_add(1).ok_or_else(|| {
            ToolError::MissingState("Tool is unavailable in the active invocation".into())
        })?;
        Ok((active, PendingControlCall { session: self }))
    }
}

#[async_trait]
impl ControlEndpoint for ControlSession {
    async fn definitions(&self) -> Vec<ControlToolDefinition> {
        self.definitions.read().await.clone()
    }

    async fn call(&self, call: ToolCall) -> ToolResult<ControlReply> {
        let host = self
            .host
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone();
        if let Some(host) = host {
            let tools = host
                .tools
                .upgrade()
                .ok_or_else(|| ToolError::MissingState("Host invocation has retired".into()))?;
            let reply = tools
                .call_http_reply(&host.scope, call)
                .await
                .map_err(|error| ToolError::Operation(Box::new(error)))?;
            return Ok(ControlReply {
                message: reply.text,
                outcome: reply.outcome,
            });
        }
        let (active, _pending) = self.admit_call(&call.name)?;
        let executor = active.executor.clone();
        let sink = active.sink.clone();
        let name = call.name.clone();
        let invocation = ControlToolInvocation {
            call_id: Some(call.id),
            item_id: call.item_id,
            task_permit: None,
            name: call.name,
            arguments: call.arguments,
        };
        let outcome = executor.execute(invocation).await?;
        let result = match outcome.result {
            Ok(result) => result,
            Err(error) => {
                let failure = super::control_tool_failure_text(
                    &name,
                    &error,
                    outcome.plan_document.as_ref(),
                    active.authoring_directory.as_deref(),
                );
                sink.send_host(HostEvent::Failure {
                    failure: forge_provider_api::ProviderFailure::new(
                        forge_provider_api::ProviderOperation::TurnStart,
                        forge_provider_api::ProviderFailureKind::Rejected,
                    ),
                    message: forge_provider_api::SanitizedMessage::new(
                        "Host tool execution failed",
                    )
                    .expect("static diagnostic is nonempty"),
                })
                .await
                .map_err(|error| ToolError::Operation(Box::new(error)))?;
                return Err(ToolError::Rejected(failure));
            }
        };
        if let Some(invocation) = result.invocation {
            super::apply_invocation(&invocation, &mut *active.output.lock().await)?;
        }
        Ok(ControlReply {
            message: result.message,
            outcome: ToolOutcome::Succeeded,
        })
    }
}

#[cfg(test)]
mod binding_tests {
    use super::*;
    use forge_provider_api::control::{ProviderTools, ToolCallId, ToolReply};

    struct FixedDispatch(ToolReply);

    #[async_trait]
    impl ProviderTools for FixedDispatch {
        async fn call(
            &self,
            _: &crate::provider::InvocationScope,
            _: ToolCall,
        ) -> Result<String, forge_provider_api::ProviderError> {
            Ok(self.0.text.clone())
        }

        async fn call_reply(
            &self,
            _: &crate::provider::InvocationScope,
            _: ToolCall,
        ) -> Result<ToolReply, forge_provider_api::ProviderError> {
            Ok(self.0.clone())
        }
    }

    /// A compact binding serves shortened definitions and answers a contract request for a
    /// shortened tool with its full definition, with no invocation installed.
    #[tokio::test]
    async fn a_compact_binding_answers_a_contract_request() {
        let definitions = crate::tools::ControlToolRegistry.definition_list();
        let full = definitions
            .iter()
            .find(|definition| definition.name == "check_run")
            .unwrap()
            .clone();
        let endpoint = BindingControl::new(definitions.clone(), true);
        let served = endpoint.definitions().await;
        let shortened = served
            .iter()
            .find(|definition| definition.name == "check_run")
            .unwrap();
        assert!(shortened.description.len() < full.description.len());
        let reply = endpoint
            .call(ToolCall {
                item_id: None,
                id: ToolCallId::new("fixture-call").unwrap(),
                name: "check_run".into(),
                arguments: serde_json::json!({"contract": true}).into(),
            })
            .await
            .unwrap();
        assert_eq!(reply.outcome, ToolOutcome::Succeeded);
        assert!(reply.message.contains(full.description));
        // A binding that does not compact serves the catalog unchanged and runs the call.
        let plain = BindingControl::new(definitions.clone(), false);
        assert_eq!(plain.definitions().await, definitions);
        assert!(
            plain
                .call(ToolCall {
                    item_id: None,
                    id: ToolCallId::new("fixture-call").unwrap(),
                    name: "check_run".into(),
                    arguments: serde_json::json!({"contract": true}).into(),
                })
                .await
                .is_err()
        );
    }

    /// Keep one URL while the bound tool authority changes and retires.
    #[tokio::test]
    async fn binding_routes_only_to_the_installed_invocation() {
        let endpoint = BindingControl::new(Vec::new(), false);
        let call = || ToolCall {
            item_id: None,
            id: ToolCallId::new("fixture-call").unwrap(),
            name: "fixture".into(),
            arguments: serde_json::json!({}).into(),
        };
        assert!(endpoint.call(call()).await.is_err());

        let scope = forge_provider_api::InvocationScope::new(
            forge_provider_api::testing::root_thread("binding-owner"),
            "fixture-turn",
        );
        let original = Arc::new(ControlSession::new(Vec::new()));
        let original_tools: Arc<dyn ProviderTools> =
            Arc::new(FixedDispatch(ToolReply::succeeded("original")));
        original.bind_host(scope.clone(), Arc::downgrade(&original_tools));
        endpoint.bind(&original);
        assert_eq!(endpoint.call(call()).await.unwrap().message, "original");

        let successor = Arc::new(ControlSession::new(Vec::new()));
        let successor_tools: Arc<dyn ProviderTools> =
            Arc::new(FixedDispatch(ToolReply::failed("successor")));
        successor.bind_host(scope, Arc::downgrade(&successor_tools));
        endpoint.bind(&successor);
        endpoint.unbind(&original);
        let successor_reply = endpoint.call(call()).await.unwrap();
        assert_eq!(successor_reply.message, "successor");
        assert_eq!(successor_reply.outcome, ToolOutcome::Failed);
        endpoint.unbind(&successor);
        assert!(endpoint.call(call()).await.is_err());
    }
}
