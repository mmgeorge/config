use crate::permission_input::{normalize_permission_payload, provider_path, provider_shell};
use forge_provider_api::access::DirectoryOperation;
use forge_provider_api::permissions::{PermissionRequest, PermissionTarget};
use serde_json::Value;

/// Normalize one Copilot SDK permission callback into the Harness permission model.
pub fn permission_from_copilot(
    id: String,
    kind: &str,
    params: Value,
    _workspace: &str,
) -> PermissionRequest {
    // Notifications wrap the same request that older RPC calls sent directly.
    let params = params.get("permissionRequest").cloned().unwrap_or(params);
    let kind = params.get("kind").and_then(Value::as_str).unwrap_or(kind);
    let target_list = match kind {
        "shell" => vec![
            params
                .get("fullCommandText")
                .or_else(|| params.get("command"))
                .or_else(|| params.get("fullCommand"))
                .or_else(|| params.get("full_command"))
                .and_then(Value::as_str)
                .filter(|command| !command.trim().is_empty())
                .map_or(PermissionTarget::Unknown, |command| {
                    PermissionTarget::Command {
                        command: command.to_owned(),
                        shell: provider_shell(&params),
                    }
                }),
        ],
        "write" => vec![provider_path(&params).map_or(
            PermissionTarget::UnknownFile {
                operation: DirectoryOperation::Write,
            },
            |path| PermissionTarget::Write { path },
        )],
        "read" => vec![provider_path(&params).map_or(
            PermissionTarget::UnknownFile {
                operation: DirectoryOperation::Read,
            },
            |path| PermissionTarget::Read { path },
        )],
        "url" => vec![
            params
                .get("url")
                .or_else(|| params.get("target"))
                .and_then(Value::as_str)
                .filter(|target| !target.trim().is_empty())
                .map_or(PermissionTarget::Unknown, |target| {
                    PermissionTarget::Network {
                        target: target.to_owned(),
                    }
                }),
        ],
        "mcp" => vec![match (
            params.get("serverName").and_then(Value::as_str),
            params
                .get("toolName")
                .or_else(|| params.get("tool_name"))
                .or_else(|| params.get("name"))
                .and_then(Value::as_str),
        ) {
            (Some(server), Some(tool)) if !server.trim().is_empty() && !tool.trim().is_empty() => {
                PermissionTarget::Mcp {
                    target: format!("{server}/{tool}"),
                }
            }
            _ => PermissionTarget::Unknown,
        }],
        "custom-tool" | "hook" => vec![
            params
                .get("toolName")
                .and_then(Value::as_str)
                .filter(|name| !name.trim().is_empty())
                .map_or(PermissionTarget::Unknown, |name| {
                    if kind == "custom-tool" {
                        // Harness verifies this candidate against the invocation's host catalog.
                        PermissionTarget::HostTool {
                            name: name.to_owned(),
                        }
                    } else {
                        PermissionTarget::Tool {
                            target: name.to_owned(),
                        }
                    }
                }),
        ],
        _ => normalize_permission_payload(&params),
    };
    PermissionRequest {
        id,
        provider: forge_provider_api::ProviderId::new("copilot")
            .expect("registered Copilot identity"),
        // The callback router resolves the gated tool item from the request's native call.
        subject: forge_provider_api::permissions::PermissionSubject::Unattached,
        reason: None,
        target_list,
    }
}

use super::provider::NativeToolIdentity;
use async_trait::async_trait;
use forge_provider_api::permissions::PermissionResponse;
use github_copilot_sdk::handler::{PermissionHandler, PermissionResult};
use github_copilot_sdk::hooks::{HookActor, HookEvent, HookOutput, PreToolUseOutput, SessionHooks};
use github_copilot_sdk::{PermissionRequestData, PermissionRequestKind, RequestId, SessionId};
use std::sync::Arc;

/// Bind native permission callbacks to the host's authorization policy.
pub fn handler(
    context: Arc<dyn super::provider::NativeCallbackRouter>,
) -> Arc<dyn PermissionHandler> {
    Arc::new(Callback { context })
}

/// Keep a helper permission wait interruptible after its main invocation is cancelled or closed.
pub(super) fn shell_handler(
    context: Arc<dyn super::provider::NativeCallbackRouter>,
    cancellation: tokio::sync::watch::Receiver<()>,
) -> Arc<dyn PermissionHandler> {
    Arc::new(ShellPermission {
        callback: Callback { context },
        cancellation,
    })
}

struct ShellPermission {
    callback: Callback,
    cancellation: tokio::sync::watch::Receiver<()>,
}

#[async_trait]
impl PermissionHandler for ShellPermission {
    /// Reject cancellation while retaining the native request's exact tool identity.
    async fn handle(
        &self,
        session_id: SessionId,
        request_id: RequestId,
        data: PermissionRequestData,
    ) -> PermissionResult {
        let mut cancellation = self.cancellation.clone();
        cancellation.borrow_and_update();
        tokio::select! {
            biased;
            _ = cancellation.changed() => PermissionResult::reject(None),
            result = self.callback.handle(session_id, request_id, data) => result,
        }
    }
}

/// Bind native pre-tool hooks to the host's checkpoint barrier.
pub fn checkpoint_hooks(
    context: Arc<dyn super::provider::NativeCallbackRouter>,
) -> Arc<dyn SessionHooks> {
    Arc::new(Callback { context })
}

struct Callback {
    context: Arc<dyn super::provider::NativeCallbackRouter>,
}

#[async_trait]
impl SessionHooks for Callback {
    /// Apply the root barrier only to a hook from this binding's native root session.
    async fn on_hook_with_actor(&self, event: HookEvent, actor: HookActor) -> HookOutput {
        let HookEvent::PreToolUse { input, ctx } = event else {
            return self.on_hook(event).await;
        };
        if actor.agent_id().is_some()
            || input.session_id != ctx.session_id.as_str()
            || self
                .context
                .before_tool_native(NativeToolIdentity::RootHook)
                .await
                .is_err()
        {
            HookOutput::PreToolUse(PreToolUseOutput {
                permission_decision: Some("deny".into()),
                permission_decision_reason: Some(HOST_BARRIER_DENIAL.into()),
                modified_args: None,
                additional_context: None,
                suppress_output: None,
            })
        } else {
            HookOutput::None
        }
    }
}

/// Explain a pre-tool denial to the model and name Harness as the actor that refused it.
pub(super) const HOST_BARRIER_DENIAL: &str =
    "Harness refused this operation before it ran because its turn is no longer admitted";

#[async_trait]
impl PermissionHandler for Callback {
    async fn handle(
        &self,
        _session_id: SessionId,
        request_id: RequestId,
        data: PermissionRequestData,
    ) -> PermissionResult {
        let kind = permission_kind(data.kind);
        let tool_call_id = data.tool_call_id.clone();
        let params = serde_json::to_value(data).unwrap_or(Value::Null);
        let request = permission_from_copilot(request_id.to_string(), kind, params, "");
        let Some(tool_call_id) = tool_call_id.as_deref() else {
            return PermissionResult::reject(None);
        };
        if self
            .context
            .before_tool_native(NativeToolIdentity::Call(tool_call_id))
            .await
            .is_err()
        {
            return PermissionResult::reject(None);
        }
        let response = self.context.authorize_native(tool_call_id, request).await;
        if self
            .context
            .before_shell_native(tool_call_id)
            .await
            .is_err()
        {
            return PermissionResult::reject(None);
        }
        match response {
            PermissionResponse::Allow => PermissionResult::approve_once(),
            PermissionResponse::Deny { reason } => PermissionResult::reject(reason),
            PermissionResponse::Cancelled => PermissionResult::reject(None),
        }
    }
}
fn permission_kind(kind: Option<PermissionRequestKind>) -> &'static str {
    match kind {
        Some(PermissionRequestKind::Shell) => "shell",
        Some(PermissionRequestKind::Write) => "write",
        Some(PermissionRequestKind::Read) => "read",
        Some(PermissionRequestKind::Url) => "url",
        Some(PermissionRequestKind::Mcp) => "mcp",
        Some(PermissionRequestKind::CustomTool) => "custom-tool",
        Some(PermissionRequestKind::Memory) => "memory",
        Some(PermissionRequestKind::Hook) => "hook",
        Some(PermissionRequestKind::Unknown) | None => "unknown",
        _ => "unknown",
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    struct PermissionPolicy {
        response: PermissionResponse,
        barrier_open: bool,
    }

    #[async_trait]
    impl super::super::provider::NativeCallbackRouter for PermissionPolicy {
        /// Verify the native callback's identity and normalized request at the host boundary.
        async fn authorize_native(
            &self,
            _call_id: &str,
            request: PermissionRequest,
        ) -> PermissionResponse {
            assert!(
                self.barrier_open,
                "closed barrier must prevent authorization"
            );
            assert_eq!(request.id, "request");
            assert_eq!(
                request.target_list,
                vec![PermissionTarget::Write {
                    path: "file.rs".into()
                }]
            );
            self.response.clone()
        }

        async fn call_native(
            &self,
            _: &str,
            _: forge_provider_api::control::ToolCall,
        ) -> Result<forge_provider_api::control::ToolReply, forge_provider_api::ProviderError>
        {
            Err(forge_provider_api::ProviderError::Cancelled)
        }

        async fn before_tool_native(
            &self,
            _: NativeToolIdentity<'_>,
        ) -> Result<(), forge_provider_api::ProviderError> {
            if self.barrier_open {
                Ok(())
            } else {
                Err(forge_provider_api::ProviderError::Cancelled)
            }
        }

        async fn bind_native_call(
            &self,
            _: &str,
            _: &forge_provider_api::InvocationScope,
        ) -> Result<(), forge_provider_api::ProviderError> {
            Ok(())
        }

        async fn release_native_call(&self, _: &str) {}
    }

    /// Preserve host authorization and denial feedback in the SDK response.
    #[tokio::test]
    async fn callback_maps_host_decisions_without_losing_feedback() {
        for (response, expected) in [
            (PermissionResponse::Allow, json!({"kind":"approve-once"})),
            (
                PermissionResponse::Deny {
                    reason: Some("Policy denied this write.".into()),
                },
                json!({"kind":"reject","feedback":"Policy denied this write."}),
            ),
            (
                PermissionResponse::Deny { reason: None },
                json!({"kind":"reject"}),
            ),
            (PermissionResponse::Cancelled, json!({"kind":"reject"})),
        ] {
            let callback = handler(Arc::new(PermissionPolicy {
                response,
                barrier_open: true,
            }));
            let result = callback
                .handle(
                    SessionId::new("native"),
                    RequestId::new("request"),
                    serde_json::from_value(
                        json!({"kind":"write","path":"file.rs","toolCallId":"tool"}),
                    )
                    .unwrap(),
                )
                .await;
            let PermissionResult::Decision { decision, .. } = result else {
                panic!("native callback omitted its decision");
            };
            assert_eq!(serde_json::to_value(decision).unwrap(), expected);
        }
    }

    /// Enforce the host barrier for tools that do not require an authorization prompt.
    #[tokio::test]
    async fn pre_tool_hook_enforces_host_barrier() {
        for barrier_open in [true, false] {
            let callback = checkpoint_hooks(Arc::new(PermissionPolicy {
                response: PermissionResponse::Allow,
                barrier_open,
            }));
            let result = callback
                .on_hook_with_actor(
                    HookEvent::PreToolUse {
                        input: serde_json::from_value(json!({
                            "sessionId":"native", "timestamp":0.0, "cwd":".",
                            "toolName":"read", "toolArgs":{}
                        }))
                        .unwrap(),
                        ctx: github_copilot_sdk::hooks::HookContext {
                            session_id: SessionId::new("native"),
                        },
                    },
                    HookActor::default(),
                )
                .await;
            if barrier_open {
                assert!(matches!(result, HookOutput::None));
            } else {
                let HookOutput::PreToolUse(output) = result else {
                    panic!("closed barrier omitted its pre-tool decision");
                };
                assert_eq!(output.permission_decision.as_deref(), Some("deny"));
            }
        }
    }
}
