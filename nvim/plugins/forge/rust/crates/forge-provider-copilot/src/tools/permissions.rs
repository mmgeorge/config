use forge_provider_api::access::DirectoryOperation;
use forge_provider_api::permissions::{PermissionRequest, PermissionTarget};

#[derive(Default, serde::Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct Notification<'a> {
    #[serde(borrow, deserialize_with = "crate::transport::wire::present")]
    permission_request: Option<crate::transport::wire::Row<Permission<'a>>>,
}

#[derive(Default, serde::Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct Permission<'a> {
    #[serde(borrow, deserialize_with = "crate::transport::wire::optional")]
    kind: Option<&'a str>,
    #[serde(borrow, deserialize_with = "crate::transport::wire::optional")]
    server_name: Option<&'a str>,
    #[serde(borrow, deserialize_with = "crate::transport::wire::optional")]
    full_command_text: Option<&'a str>,
    #[serde(borrow, deserialize_with = "crate::transport::wire::optional")]
    url: Option<&'a str>,
    #[serde(borrow, deserialize_with = "crate::transport::wire::optional")]
    tool_name: Option<&'a str>,
    #[serde(borrow, deserialize_with = "crate::transport::wire::optional")]
    path: Option<&'a str>,
    #[serde(borrow, deserialize_with = "crate::transport::wire::optional")]
    file_name: Option<&'a str>,
    #[serde(deserialize_with = "crate::transport::wire::optional")]
    request_sandbox_bypass: Option<bool>,
    #[serde(deserialize_with = "crate::transport::wire::optional")]
    request_sandbox_permissive: Option<bool>,
    #[serde(borrow, deserialize_with = "crate::transport::wire::optional")]
    request_sandbox_bypass_reason: Option<&'a str>,
}

impl Permission<'_> {
    /// Get the file one read or write names, which the SDK reports as `path` or `fileName`.
    fn file(&self) -> Option<String> {
        let path = self.path.or(self.file_name)?;
        (!path.trim().is_empty()).then(|| path.to_owned())
    }

    /// Get the sandbox exemption that approving this request grants.
    ///
    /// The exemption is its own target, so a saved rule for the operation cannot grant it. It names
    /// the kind and operation first, so a saved rule for reading a file cannot exempt a write to it
    /// and a trailing `*` in a command never reads as the rule's wildcard.
    /// `sandboxPathGrant` needs no target: Copilot applies it only through
    /// `session.sandbox.grantPathForRequest`, which Forge never calls.
    fn sandbox_exemption(&self, kind: &str) -> Option<PermissionTarget> {
        if self.request_sandbox_bypass != Some(true) {
            return None;
        }
        // A permissive retry stays in the sandbox, so calling it a bypass would overstate it.
        let exemption = if self.request_sandbox_permissive == Some(true) {
            "with relaxed Copilot sandbox limits"
        } else {
            "outside the Copilot sandbox"
        };
        let operation = self
            .full_command_text
            .or(self.url)
            .or(self.path)
            .or(self.file_name)
            .unwrap_or("an unnamed operation");
        Some(PermissionTarget::Tool {
            target: format!("{kind} {operation} ({exemption})"),
        })
    }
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
    let mut target_list = match kind {
        "shell" => vec![
            request
                .full_command_text
                .filter(|command| !command.trim().is_empty())
                .map_or(PermissionTarget::Unknown, |command| {
                    PermissionTarget::Command {
                        command: command.to_owned(),
                        shell: None,
                    }
                }),
        ],
        "write" => vec![request.file().map_or(
            PermissionTarget::UnknownFile {
                operation: DirectoryOperation::Write,
            },
            |path| PermissionTarget::Write { path },
        )],
        "read" => vec![request.file().map_or(
            PermissionTarget::UnknownFile {
                operation: DirectoryOperation::Read,
            },
            |path| PermissionTarget::Read { path },
        )],
        "url" => vec![
            request
                .url
                .filter(|target| !target.trim().is_empty())
                .map_or(PermissionTarget::Unknown, |target| {
                    PermissionTarget::Network {
                        target: target.to_owned(),
                    }
                }),
        ],
        "mcp" => vec![match (request.server_name, request.tool_name) {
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
        _ => vec![PermissionTarget::Unknown],
    };
    let exemption = request.sandbox_exemption(kind);
    let reason = exemption
        .as_ref()
        .and(request.request_sandbox_bypass_reason)
        .map(str::to_owned);
    target_list.extend(exemption);
    PermissionRequest {
        id,
        provider: crate::REGISTRATION.identity(),
        // The callback router resolves the gated tool item from the request's native call.
        subject: forge_provider_api::permissions::PermissionSubject::Unattached,
        reason,
        target_list,
    }
}

use crate::provider::callbacks::{CallbackRouter, NativeToolIdentity};
use async_trait::async_trait;
use copilot_sdk::handler::{PermissionHandler, PermissionResult};
use copilot_sdk::hooks::{HookActor, HookEvent, HookOutput, PreToolUseOutput, SessionHooks};
use copilot_sdk::{PermissionRequestData, PermissionRequestKind, RequestId, SessionId};
use forge_provider_api::permissions::PermissionResponse;
use std::sync::{Arc, Weak};

/// Bind native permission callbacks to the host's authorization policy.
pub(crate) fn handler(router: Arc<CallbackRouter>) -> Arc<dyn PermissionHandler> {
    Arc::new(Callback::Model(router))
}

/// Keep a helper permission wait interruptible after its main invocation is cancelled or closed.
pub(crate) fn shell_handler(
    router: Weak<CallbackRouter>,
    cancellation: tokio::sync::watch::Receiver<()>,
) -> Arc<dyn PermissionHandler> {
    Arc::new(ShellPermission {
        callback: Callback::ShellHelper(router),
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
pub(crate) fn checkpoint_hooks(router: Arc<CallbackRouter>) -> Arc<dyn SessionHooks> {
    Arc::new(Callback::Model(router))
}

/// Apply the same barrier to a helper session without keeping its binding alive.
pub(crate) fn shell_checkpoint_hooks(router: Weak<CallbackRouter>) -> Arc<dyn SessionHooks> {
    Arc::new(Callback::ShellHelper(router))
}

/// Reach the router that authorizes one native session.
enum Callback {
    /// The model session of a binding.
    Model(Arc<CallbackRouter>),
    /// A shell helper session, which the router owns and which therefore cannot own the router.
    ShellHelper(Weak<CallbackRouter>),
}

impl Callback {
    /// Get the router while its binding lives.
    fn router(&self) -> Option<Arc<CallbackRouter>> {
        match self {
            Self::Model(router) => Some(router.clone()),
            Self::ShellHelper(router) => router.upgrade(),
        }
    }

    /// Get the router for a callback that names a child, which a helper session never runs.
    fn child_router(&self) -> Option<Arc<CallbackRouter>> {
        match self {
            Self::Model(router) => Some(router.clone()),
            Self::ShellHelper(_) => None,
        }
    }

    /// Check whether the host admits a native tool before it runs.
    async fn admits_tool(&self, input_session: &str, session: &str, actor: &HookActor) -> bool {
        if let Some(id) = actor.agent_id() {
            let Some(router) = self.child_router() else {
                return false;
            };
            return !id.is_empty() && router.before_child(id).await.is_ok();
        }
        if input_session != session || actor.parent_agent_id().is_some() {
            return false;
        }
        let Some(router) = self.router() else {
            return false;
        };
        router
            .before_tool_native(NativeToolIdentity::RootHook)
            .await
            .is_ok()
    }

    /// Decide a request that names a child under that child's own scope.
    async fn decide_child(&self, actor: &str, request: PermissionRequest) -> PermissionResult {
        let Some(router) = self.child_router() else {
            return PermissionResult::reject(None);
        };
        if actor.is_empty() || router.before_child(actor).await.is_err() {
            return PermissionResult::reject(None);
        }
        match router.authorize_child(actor, request).await {
            PermissionResponse::Allow if router.before_child(actor).await.is_ok() => {
                PermissionResult::approve_once()
            }
            PermissionResponse::Deny { reason } => PermissionResult::reject(reason),
            PermissionResponse::Cancelled | PermissionResponse::Allow => {
                PermissionResult::reject(None)
            }
        }
    }
}

#[async_trait]
impl SessionHooks for Callback {
    /// Bind tool admission to the SDK actor before any root permission lookup.
    async fn on_hook_with_actor(&self, event: HookEvent, actor: HookActor) -> HookOutput {
        let HookEvent::PreToolUse { input, ctx } = event else {
            return self.on_hook(event).await;
        };
        if !self
            .admits_tool(&input.session_id, ctx.session_id.as_str(), &actor)
            .await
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
            return self.decide_child(actor, request).await;
        }
        let Some(router) = self.router() else {
            return PermissionResult::reject(None);
        };
        if router
            .before_tool_native(NativeToolIdentity::Call(tool_call_id))
            .await
            .is_err()
        {
            return PermissionResult::reject(None);
        }
        let response = router.authorize_native(tool_call_id, request).await;
        if router.before_shell_native(tool_call_id).await.is_err() {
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
    use forge_provider_api::permissions::ProviderPermissions;
    use forge_provider_api::{InvocationScope, ProviderError};

    struct PermissionPolicy {
        response: PermissionResponse,
        barrier_open: bool,
    }

    #[derive(Default)]
    struct RecordingPolicy(std::sync::Mutex<Vec<PermissionRequest>>);

    #[async_trait]
    impl ProviderPermissions for RecordingPolicy {
        async fn authorize(
            &self,
            _: &InvocationScope,
            request: PermissionRequest,
        ) -> PermissionResponse {
            self.0.lock().unwrap().push(request);
            PermissionResponse::Allow
        }

        async fn before_tool(&self, _: &InvocationScope) -> Result<(), ProviderError> {
            Ok(())
        }
    }

    #[async_trait]
    impl ProviderPermissions for PermissionPolicy {
        async fn authorize(
            &self,
            _: &InvocationScope,
            request: PermissionRequest,
        ) -> PermissionResponse {
            assert_eq!(request.id, "request");
            assert_eq!(
                request.target_list,
                vec![PermissionTarget::Write {
                    path: "file.rs".into()
                }]
            );
            self.response.clone()
        }

        async fn before_tool(&self, _: &InvocationScope) -> Result<(), ProviderError> {
            if self.barrier_open {
                Ok(())
            } else {
                Err(ProviderError::Cancelled)
            }
        }
    }

    /// Route the native call `tool` to an invocation with the given policy.
    async fn router(policy: PermissionPolicy) -> Arc<CallbackRouter> {
        let scope =
            InvocationScope::new(forge_provider_api::testing::root_thread("policy"), "turn");
        let router =
            crate::provider::callbacks::test_router::open(&scope, Arc::new(policy), None).await;
        router.bind_native_call("tool", &scope).await.unwrap();
        router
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
            let callback = handler(
                router(PermissionPolicy {
                    response,
                    barrier_open: true,
                })
                .await,
            );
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

    /// Name a requested sandbox exemption beside the operation that an approval would run.
    #[tokio::test]
    async fn sandbox_exemption_is_a_separate_target_with_its_cause() {
        #[derive(serde::Serialize)]
        #[serde(rename_all = "camelCase")]
        struct PathGrant {
            access: &'static str,
            path: &'static str,
        }
        #[derive(serde::Serialize)]
        #[serde(rename_all = "camelCase")]
        struct ShellRequest {
            kind: &'static str,
            full_command_text: &'static str,
            tool_call_id: &'static str,
            request_sandbox_bypass: bool,
            request_sandbox_permissive: bool,
            request_sandbox_bypass_reason: &'static str,
            sandbox_path_grant: PathGrant,
        }
        let command = PermissionTarget::Command {
            command: "bake bread".into(),
            shell: None,
        };
        for (bypass, permissive, exemption) in [
            (false, false, None),
            (
                true,
                false,
                Some("shell bake bread (outside the Copilot sandbox)"),
            ),
            (
                true,
                true,
                Some("shell bake bread (with relaxed Copilot sandbox limits)"),
            ),
        ] {
            let policy = Arc::new(RecordingPolicy::default());
            let scope =
                InvocationScope::new(forge_provider_api::testing::root_thread("sandbox"), "turn");
            let router =
                crate::provider::callbacks::test_router::open(&scope, policy.clone(), None).await;
            router.bind_native_call("tool", &scope).await.unwrap();
            let data = serde_json::from_value(crate::test_peer::encode(ShellRequest {
                kind: "shell",
                full_command_text: "bake bread",
                tool_call_id: "tool",
                request_sandbox_bypass: bypass,
                request_sandbox_permissive: permissive,
                request_sandbox_bypass_reason: "The oven is read-only.",
                sandbox_path_grant: PathGrant {
                    access: "readWrite",
                    path: "/kitchen/oven",
                },
            }))
            .unwrap();
            handler(router)
                .handle(SessionId::new("native"), RequestId::new("request"), data)
                .await;

            let requests = policy.0.lock().unwrap();
            let [request] = requests.as_slice() else {
                panic!("expected one permission request: {requests:?}");
            };
            let mut targets = vec![command.clone()];
            targets.extend(exemption.map(|target| PermissionTarget::Tool {
                target: target.into(),
            }));
            assert_eq!(request.target_list, targets);
            assert_eq!(
                request.reason.as_deref(),
                exemption.map(|_| "The oven is read-only.")
            );
        }
    }

    /// The private SDK callback must distinguish the exemptions even when both file
    /// operations already have permission. A shared target would reuse a saved read grant.
    #[tokio::test]
    async fn a_sandbox_read_exemption_cannot_authorize_a_write_to_the_same_file() {
        #[derive(serde::Serialize)]
        #[serde(rename_all = "camelCase")]
        struct FileRequest {
            kind: &'static str,
            file_name: &'static str,
            tool_call_id: &'static str,
            request_sandbox_bypass: bool,
        }

        let policy = Arc::new(RecordingPolicy::default());
        let scope = InvocationScope::new(forge_provider_api::testing::root_thread("atlas"), "turn");
        let router =
            crate::provider::callbacks::test_router::open(&scope, policy.clone(), None).await;
        for kind in ["read", "write"] {
            router.bind_native_call(kind, &scope).await.unwrap();
            let data = serde_json::from_value(crate::test_peer::encode(FileRequest {
                kind,
                file_name: "atlas.csv",
                tool_call_id: kind,
                request_sandbox_bypass: true,
            }))
            .unwrap();
            handler(router.clone())
                .handle(SessionId::new("native"), RequestId::new(kind), data)
                .await;
        }
        let requests = policy.0.lock().unwrap();
        let [read, write] = requests.as_slice() else {
            panic!("expected both file requests: {requests:?}");
        };
        assert_eq!(
            read.target_list,
            [
                PermissionTarget::Read {
                    path: "atlas.csv".into()
                },
                PermissionTarget::Tool {
                    target: "read atlas.csv (outside the Copilot sandbox)".into()
                },
            ]
        );
        assert_eq!(
            write.target_list,
            [
                PermissionTarget::Write {
                    path: "atlas.csv".into()
                },
                PermissionTarget::Tool {
                    target: "write atlas.csv (outside the Copilot sandbox)".into()
                },
            ]
        );
    }

    /// Enforce the host barrier for tools that do not require an authorization prompt.
    #[tokio::test]
    async fn pre_tool_hook_enforces_host_barrier() {
        for barrier_open in [true, false] {
            let callback = checkpoint_hooks(
                router(PermissionPolicy {
                    response: PermissionResponse::Allow,
                    barrier_open,
                })
                .await,
            );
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
