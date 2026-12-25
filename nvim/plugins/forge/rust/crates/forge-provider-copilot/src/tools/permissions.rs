use forge_provider_api::access::DirectoryOperation;
use forge_provider_api::permissions::{PermissionRequest, PermissionTarget};
use forge_provider_runtime::permission_input::PermissionInput;

#[derive(Default, serde::Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct Notification<'a> {
    #[serde(borrow, deserialize_with = "crate::transport::wire::present")]
    permission_request: Option<crate::transport::wire::Row<Permission<'a>>>,
}

#[derive(Default, serde::Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct Permission<'a> {
    #[serde(flatten)]
    input: PermissionInput,
    #[serde(borrow, deserialize_with = "crate::transport::wire::optional")]
    kind: Option<&'a str>,
    #[serde(borrow, deserialize_with = "crate::transport::wire::optional")]
    server_name: Option<&'a str>,
    #[serde(borrow, deserialize_with = "crate::transport::wire::present")]
    full_command_text: Option<crate::transport::wire::TextField<'a>>,
    #[serde(borrow, deserialize_with = "crate::transport::wire::present")]
    command: Option<crate::transport::wire::TextField<'a>>,
    #[serde(borrow, deserialize_with = "crate::transport::wire::present")]
    full_command: Option<crate::transport::wire::TextField<'a>>,
    #[serde(
        rename = "full_command",
        borrow,
        deserialize_with = "crate::transport::wire::present"
    )]
    legacy_command: Option<crate::transport::wire::TextField<'a>>,
    #[serde(borrow, deserialize_with = "crate::transport::wire::present")]
    url: Option<crate::transport::wire::TextField<'a>>,
    #[serde(borrow, deserialize_with = "crate::transport::wire::present")]
    target: Option<crate::transport::wire::TextField<'a>>,
    #[serde(borrow, deserialize_with = "crate::transport::wire::present")]
    tool_name: Option<crate::transport::wire::TextField<'a>>,
    #[serde(
        rename = "tool_name",
        borrow,
        deserialize_with = "crate::transport::wire::present"
    )]
    legacy_tool_name: Option<crate::transport::wire::TextField<'a>>,
    #[serde(borrow, deserialize_with = "crate::transport::wire::present")]
    name: Option<crate::transport::wire::TextField<'a>>,
}

/// Normalize one Copilot SDK permission callback into the Harness permission model.
fn permission_from_copilot(
    id: String,
    kind: &str,
    data: &PermissionRequestData,
) -> PermissionRequest {
    // SDK notifications wrap the same permission body that older calls passed directly.
    let notification = crate::transport::wire::fields::<Notification>(&data.extra);
    let request = match notification.permission_request {
        Some(body) => body.0.unwrap_or_default(),
        None => crate::transport::wire::fields(&data.extra),
    };
    let kind = request.kind.unwrap_or(kind);
    let target_list = match kind {
        "shell" => vec![
            request
                .full_command_text
                .or(request.command)
                .or(request.full_command)
                .or(request.legacy_command)
                .and_then(|field| field.0)
                .filter(|command| !command.trim().is_empty())
                .map_or(PermissionTarget::Unknown, |command| {
                    PermissionTarget::Command {
                        command: command.to_owned(),
                        shell: request.input.shell(),
                    }
                }),
        ],
        "write" => vec![request.input.path().map_or(
            PermissionTarget::UnknownFile {
                operation: DirectoryOperation::Write,
            },
            |path| PermissionTarget::Write { path },
        )],
        "read" => vec![request.input.path().map_or(
            PermissionTarget::UnknownFile {
                operation: DirectoryOperation::Read,
            },
            |path| PermissionTarget::Read { path },
        )],
        "url" => vec![
            request
                .url
                .or(request.target)
                .and_then(|field| field.0)
                .filter(|target| !target.trim().is_empty())
                .map_or(PermissionTarget::Unknown, |target| {
                    PermissionTarget::Network {
                        target: target.to_owned(),
                    }
                }),
        ],
        "mcp" => vec![match (
            request.server_name,
            request
                .tool_name
                .or(request.legacy_tool_name)
                .or(request.name)
                .and_then(|field| field.0),
        ) {
            (Some(server), Some(tool)) if !server.trim().is_empty() && !tool.trim().is_empty() => {
                PermissionTarget::Mcp {
                    target: format!("{server}/{tool}"),
                }
            }
            _ => PermissionTarget::Unknown,
        }],
        "custom-tool" | "hook" => vec![
            request
                .tool_name
                .and_then(|field| field.0)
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
        _ => request.input.targets(),
    };
    PermissionRequest {
        id,
        provider: crate::REGISTRATION.identity(),
        // The callback router resolves the gated tool item from the request's native call.
        subject: forge_provider_api::permissions::PermissionSubject::Unattached,
        reason: None,
        target_list,
    }
}

use crate::provider::callbacks::NativeToolIdentity;
use async_trait::async_trait;
use forge_provider_api::permissions::PermissionResponse;
use copilot_sdk::handler::{PermissionHandler, PermissionResult};
use copilot_sdk::hooks::{HookActor, HookEvent, HookOutput, PreToolUseOutput, SessionHooks};
use copilot_sdk::{PermissionRequestData, PermissionRequestKind, RequestId, SessionId};
use std::sync::Arc;

/// Bind native permission callbacks to the host's authorization policy.
pub fn handler(
    context: Arc<dyn crate::provider::callbacks::NativeCallbackRouter>,
) -> Arc<dyn PermissionHandler> {
    Arc::new(Callback { context })
}

/// Keep a helper permission wait interruptible after its main invocation is cancelled or closed.
pub(crate) fn shell_handler(
    context: Arc<dyn crate::provider::callbacks::NativeCallbackRouter>,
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
    context: Arc<dyn crate::provider::callbacks::NativeCallbackRouter>,
) -> Arc<dyn SessionHooks> {
    Arc::new(Callback { context })
}

struct Callback {
    context: Arc<dyn crate::provider::callbacks::NativeCallbackRouter>,
}

#[async_trait]
impl SessionHooks for Callback {
    /// Bind tool admission to the SDK actor before any root permission lookup.
    async fn on_hook_with_actor(&self, event: HookEvent, actor: HookActor) -> HookOutput {
        let HookEvent::PreToolUse { input, ctx } = event else {
            return self.on_hook(event).await;
        };
        let allowed = match actor.agent_id() {
            Some(id) => !id.is_empty() && self.context.before_child(id).await.is_ok(),
            None if input.session_id != ctx.session_id.as_str() || actor.parent_agent_id().is_some() => false,
            None => self.context.before_tool_native(NativeToolIdentity::RootHook).await.is_ok(),
        };
        if !allowed {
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
pub(crate) const HOST_BARRIER_DENIAL: &str =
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
        let request = permission_from_copilot(request_id.to_string(), kind, &data);
        let Some(tool_call_id) = tool_call_id.as_deref() else {
            return PermissionResult::reject(None);
        };
        // SDK 2.0.16 preserves the request data in extra, but not the event envelope.
        // Never fall back to the root decision for an explicitly attributed request.
        #[derive(Default, serde::Deserialize)]
        #[serde(default, rename_all = "camelCase")]
        struct Actor<'a> {
            agent_id: Option<&'a str>,
        }
        if let Some(actor) = crate::transport::wire::fields::<Actor>(&data.extra).agent_id {
            if actor.is_empty() || self.context.before_child(actor).await.is_err() {
                return PermissionResult::reject(None);
            }
            return match self.context.authorize_child(actor, request).await {
                PermissionResponse::Allow if self.context.before_child(actor).await.is_ok() => PermissionResult::approve_once(),
                PermissionResponse::Deny { reason } => PermissionResult::reject(reason),
                PermissionResponse::Cancelled | PermissionResponse::Allow => PermissionResult::reject(None),
            };
        }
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

    struct PermissionPolicy {
        response: PermissionResponse,
        barrier_open: bool,
    }

    #[async_trait]
    impl crate::provider::callbacks::NativeCallbackRouter for PermissionPolicy {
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
            _: forge_provider_api::host_tools::ToolCall,
        ) -> Result<forge_provider_api::host_tools::ToolReply, forge_provider_api::ProviderError>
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
            (
                PermissionResponse::Allow,
                crate::fixture::Decision::ApproveOnce {},
            ),
            (
                PermissionResponse::Deny {
                    reason: Some("Policy denied this write.".into()),
                },
                crate::fixture::Decision::Reject {
                    feedback: Some("Policy denied this write.".into()),
                },
            ),
            (
                PermissionResponse::Deny { reason: None },
                crate::fixture::Decision::Reject { feedback: None },
            ),
            (
                PermissionResponse::Cancelled,
                crate::fixture::Decision::Reject { feedback: None },
            ),
        ] {
            let callback = handler(Arc::new(PermissionPolicy {
                response,
                barrier_open: true,
            }));
            let result = callback
                .handle(
                    SessionId::new("native"),
                    RequestId::new("request"),
                    serde_json::from_value({
                        #[derive(serde::Serialize)]
                        #[serde(rename_all = "camelCase")]
                        struct WriteRequest<'a> {
                            kind: &'a str,
                            path: &'a str,
                            tool_call_id: &'a str,
                        }
                        crate::test_peer::encode(WriteRequest {
                            kind: "write",
                            path: "file.rs",
                            tool_call_id: "tool",
                        })
                    })
                    .unwrap(),
                )
                .await;
            let PermissionResult::Decision { decision, .. } = result else {
                panic!("native callback omitted its decision");
            };
            assert_eq!(crate::fixture::Decision::from_sdk(decision), expected);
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
                        input: crate::fixture::hook("native", "read", crate::test_peer::Empty {}),
                        ctx: copilot_sdk::hooks::HookContext {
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
