//! Answer native tool and permission requests under their active invocation.

use super::session::CodexBinding;
use super::turn::NoticeParameters;
use crate::error::failure;
use crate::events::normalization::protocol_error;
use crate::transport::protocol::{CallbackId, NativeMessage};
use forge_provider_api::error::{ProviderFailureKind, ProviderOperation};
use forge_provider_api::permissions::{
    PermissionRequest, PermissionResponse, PermissionSubject, PermissionTarget,
};
use forge_provider_api::session::PromptRequest;
use forge_provider_api::{
    AdapterActivity, AdapterActivityWriter, InvocationScope, ProviderError, ProviderFailure,
    ProviderNoticeSeverity, ProviderWarning, ProviderWarningKind, SanitizedMessage, WarningScope,
};
use serde::Deserialize;
use std::collections::BTreeMap;
use std::sync::Arc;

/// Name the host tool item a native callback gates.
async fn callback_subject(
    normalization: &tokio::sync::Mutex<crate::events::normalization::CodexNormalization>,
    scope: &forge_provider_api::InvocationScope,
    native_item_id: Option<&str>,
) -> Result<PermissionSubject, ProviderError> {
    let Some(native_item_id) = native_item_id else {
        return Ok(PermissionSubject::Unattached);
    };
    let turn_id = scope.turn_id().map_err(|source| {
        protocol_error("Codex callback has no valid invocation turn").with_source(source)
    })?;
    Ok(normalization
        .lock()
        .await
        .tool_item_id(&turn_id, native_item_id)
        .map_or(PermissionSubject::Unattached, PermissionSubject::Tool))
}

pub(super) async fn handle_native_request(
    session: &CodexBinding,
    request: &Arc<PromptRequest>,
    message: NativeMessage,
    child: Option<&super::children::Child>,
) -> Result<(), ProviderError> {
    let id = message.id.clone().ok_or_else(|| {
        failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol).with_source(
            crate::error::CodexError::ProtocolInvariant(
                "native callback request omitted its JSON-RPC identity",
            ),
        )
    })?;
    let method = message.method.as_str();
    let Ok(address) = crate::events::decode::NativeAddress::deserialize(&message.params) else {
        return session.rpc.lock().await.reject_request(&id).await;
    };
    if session.is_fenced() || session.isolated {
        return session.rpc.lock().await.reject_request(&id).await;
    }
    let normalization = child.map_or(&session.normalization, |child| &child.normalization);
    let child_writer = child.map(|child| child.agent.writer());
    let child = child.map(|child| child.agent.address());
    let scope = child.map_or(&request.scope, |address| &address.scope);
    if normalization
        .lock()
        .await
        .validate_callback(&address, scope)
        .is_err()
    {
        return session.rpc.lock().await.reject_request(&id).await;
    }
    if let Some(reason) = interactive_rejection(&message) {
        return reject_interaction(session, child_writer, scope, &id, reason).await;
    }
    let response = match method {
        "item/tool/call" => {
            let request_call = crate::events::decode::DynamicToolCall::deserialize(message.params)
                .map_err(|source| {
                    protocol_error("Codex dynamic tool request has invalid callId, tool or arguments").with_source(source)
                })?;
            let mut call = crate::events::decode::dynamic_tool_call(request_call);
            let name = call.name.as_str();
            if !request.tools.iter().any(|tool| tool.name == name) {
                // Codex registers its catalog once per thread, so the model can see tools this
                // invocation rejects; the host explains which toolset or task enables them.
                crate::events::decode::dynamic_tool_response(
                    request.provider_tools.unavailable_reason(name),
                    false,
                )
            } else if let Some(child) = child {
                // The child endpoint enforces its own tool catalog and approval scope.
                if let PermissionSubject::Tool(item) =
                    callback_subject(normalization, scope, Some(call.id.as_str())).await?
                {
                    call.item_id = Some(item);
                }
                session.normalization.lock().await.replay_sensitive = true;
                match request
                    .provider_tools
                    .call_observed_child_reply(&request.scope, child, call)
                    .await
                {
                    Ok(reply) => {
                        let success = !reply.is_failure();
                        crate::events::decode::dynamic_tool_response(reply.text, success)
                    }
                    Err(_) => crate::events::decode::dynamic_tool_response(
                        "The requested tool is unavailable to this child.".into(),
                        false,
                    ),
                }
            } else {
                let admission = request.permissions.before_tool(&request.scope).await;
                // A stop revokes the host callback before the native turn can report its terminal.
                if matches!(&admission, Err(ProviderError::Cancelled)) {
                    return session.rpc.lock().await.reject_request(&id).await;
                }
                admission?;
                let permission = PermissionRequest {
                    id: uuid::Uuid::new_v4().to_string(),
                    provider: crate::REGISTRATION.identity(),
                    subject: callback_subject(normalization, scope, Some(call.id.as_str())).await?,
                    reason: None,
                    target_list: vec![PermissionTarget::HostTool {
                        name: name.to_owned(),
                    }],
                };
                if let PermissionSubject::Tool(item) = &permission.subject {
                    call.item_id = Some(item.clone());
                }
                let authorization = request
                    .permissions
                    .authorize(&request.scope, permission)
                    .await;
                match authorization {
                    PermissionResponse::Allow => {
                        if session.is_fenced() {
                            return session.rpc.lock().await.reject_request(&id).await;
                        }
                        session.normalization.lock().await.replay_sensitive = true;
                        let result = request
                            .provider_tools
                            .call_reply(&request.scope, call)
                            .await;
                        match result {
                            // A refused host call reports `success: false` with its reason, so
                            // Codex and the timeline show a failed call rather than a success.
                            Ok(reply) => {
                                let success = !reply.is_failure();
                                crate::events::decode::dynamic_tool_response(reply.text, success)
                            }
                            Err(error) => {
                                let cleanup_errors = session
                                    .active
                                    .lock()
                                    .await
                                    .as_ref()
                                    .map(|active| active.cleanup_errors.clone());
                                tracing::trace!(
                                    target: "forge::record",
                                    event_name = "adapter.callback.cleanup_failure",
                                    provider = "codex",
                                    session_id = scope.thread_id.host_parts().ok()
                                        .map(|(session, _)| session).as_deref(),
                                    binding_id = session.binding.id.as_str(),
                                    thread_id = scope.thread_id.as_str(),
                                    exchange_id = scope.exchange_id.as_str(),
                                    turn_id = scope.turn_id.as_str(),
                                    method,
                                    stage = if cleanup_errors.is_some() { "turn_collection" }
                                        else { "binding_close" },
                                    kind = error.primary_failure()
                                        .map(|failure| tracing::field::debug(failure.kind())),
                                    outcome = if error.is_clean_cancellation() { "cancelled" }
                                        else { "failed" },
                                );
                                if let Some(cleanup_errors) = cleanup_errors {
                                    cleanup_errors.lock().await.push(error);
                                } else {
                                    let mut retained = session.close_failure.lock().await;
                                    let previous = retained.take();
                                    *retained = Some(match previous {
                                        Some(primary) => ProviderError::Combined {
                                            primary: Box::new(primary),
                                            secondary: vec![error],
                                        },
                                        None => error,
                                    });
                                }
                                crate::events::decode::dynamic_tool_response(
                                    "The requested tool could not be completed.".into(),
                                    false,
                                )
                            }
                        }
                    }
                    PermissionResponse::Deny { reason } => {
                        crate::events::decode::dynamic_tool_response(
                            reason.unwrap_or_else(|| "The requested tool was denied.".into()),
                            false,
                        )
                    }
                    PermissionResponse::Cancelled => crate::events::decode::dynamic_tool_response(
                        "The requested tool was cancelled.".into(),
                        false,
                    ),
                }
            }
        }
        "item/commandExecution/requestApproval"
        | "item/fileChange/requestApproval"
        | "item/permissions/requestApproval"
        | "mcpServer/elicitation/request" => {
            let params = NoticeParameters::deserialize(&message.params).map_err(|source| {
                protocol_error("Codex approval request has an invalid item address").with_source(source)
            })?;
            let subject = callback_subject(normalization, scope, params.item_id).await?;
            let prepared = session
                .approval_context
                .prepare(&message, subject)
                .map_err(|source| {
                    protocol_error("Codex approval request failed subject or target validation").with_source(source)
                })?;
            let decision = match child {
                Some(child) => request
                    .permissions
                    .authorize_observed_child(&request.scope, child, prepared.request.clone())
                    .await,
                None => request.permissions.authorize(scope, prepared.request.clone()).await,
            };
            if session.is_fenced() {
                return session.rpc.lock().await.reject_request(&id).await;
            }
            // Codex reports the item declined after both `decline` and `cancel`, and its decline
            // reply carries no reason, so the declined item would otherwise report a generic
            // denial to the user, also for an approval that a stop of the turn cancelled.
            let refusal = match &decision {
                PermissionResponse::Deny {
                    reason: Some(reason),
                } => forge_provider_api::SanitizedMessage::new(reason.as_str())
                    .ok()
                    .map(|reason| crate::events::normalization::ApprovalRefusal::Denied { reason }),
                PermissionResponse::Cancelled => {
                    Some(crate::events::normalization::ApprovalRefusal::Cancelled)
                }
                PermissionResponse::Allow | PermissionResponse::Deny { reason: None } => None,
            };
            if let Some(refusal) = refusal
                && let Some(native_item_id) = params.item_id
                && let Ok(turn_id) = scope.turn_id()
            {
                normalization.lock().await.approval_refusal_record(
                    &turn_id,
                    native_item_id,
                    refusal,
                );
            }
            prepared.validate().map_err(|source| {
                ProviderError::from(
                    ProviderFailure::new(
                        ProviderOperation::TurnStart,
                        ProviderFailureKind::ResourceConflict,
                    )
                    .at_phase(
                        forge_provider_api::ProviderPhase::Observation,
                        forge_provider_api::FailureDisposition::Uncertain,
                    ),
                )
                .with_source(source)
            })?;
            // Codex turns a decline into "rejected by user" for the model, so a Harness policy
            // refusal would read as the user's and its permitted route would never reach the
            // model. A developer message queued into the running turn carries the real answer.
            if let PermissionResponse::Deny {
                reason: Some(reason),
            } = &decision
                && child.is_none()
                && let Some(thread) = params
                    .thread_id
                    .and_then(|thread| forge_provider_api::ProviderSessionId::try_from(thread).ok())
            {
                let rpc = session.rpc.lock().await;
                // Best effort: the declined item still shows the reason to the user, and a
                // runtime that refuses the message must not turn the decline into a failure.
                let _ = session
                    .turn_context
                    .lock()
                    .await
                    .deliver(&rpc, &thread, &[declined_call_note(reason)], || {})
                    .await;
            }
            crate::tools::approval::codex_response(&message, &decision).map_err(|source| {
                protocol_error("Codex approval decision could not be encoded for the request").with_source(source)
            })?
        }
        _ => {
            return Err(protocol_error("Codex requested an unsupported callback method"));
        }
    };
    if session.is_fenced() {
        return session.rpc.lock().await.reject_request(&id).await;
    }
    session.rpc.lock().await.respond(&id, response).await
}

async fn reject_interaction(
    session: &CodexBinding,
    child_writer: Option<&AdapterActivityWriter>,
    scope: &InvocationScope,
    id: &CallbackId,
    reason: &'static str,
) -> Result<(), ProviderError> {
    session.rpc.lock().await.reject_request(id).await?;
    let turn_id = scope.turn_id().map_err(|source| {
        protocol_error("Codex callback has no valid invocation turn").with_source(source)
    })?;
    let writer = child_writer.cloned().unwrap_or_else(|| session.sink.activity_writer());
    writer.send_wait(AdapterActivity::Warning(ProviderWarning {
        severity: ProviderNoticeSeverity::Error,
        scope: WarningScope::Turn { thread_id: scope.thread_id.clone(), turn_id },
        kind: ProviderWarningKind::NativeNotice { category: ProviderFailureKind::Rejected },
        message: SanitizedMessage::new(reason).expect("static warning is nonempty"),
    })).await?;
    Ok(())
}

fn interactive_rejection(message: &NativeMessage) -> Option<&'static str> {
    match message.method.as_str() {
        "item/tool/requestUserInput" => {
            Some("Codex requested user input. Forge does not support this kind of prompt.")
        }
        "mcpServer/elicitation/request"
            if !Elicitation::deserialize(&message.params).is_ok_and(|request| request.approval_only()) =>
        {
            Some("Codex requested MCP user input. Forge supports approval-only requests.")
        }
        _ => None,
    }
}

#[derive(Deserialize)]
#[serde(tag = "mode", rename_all = "camelCase", rename_all_fields = "camelCase")]
enum Elicitation {
    Form { requested_schema: ElicitationSchema },
    #[serde(other)]
    Other,
}

impl Elicitation {
    /// Recognize the empty form Codex uses to authorize an MCP tool call.
    fn approval_only(&self) -> bool {
        matches!(self, Self::Form { requested_schema }
            if requested_schema.kind == "object" && requested_schema.properties.is_empty()
                && requested_schema.required.as_ref().is_none_or(Vec::is_empty))
    }
}

#[derive(Deserialize)]
struct ElicitationSchema {
    #[serde(rename = "type")]
    kind: String,
    properties: BTreeMap<String, serde::de::IgnoredAny>,
    required: Option<Vec<String>>,
}

/// Explain a declined approval to the model, which Codex tells only that the user rejected it.
fn declined_call_note(reason: &str) -> String {
    format!(
        "Codex reports the tool call it just declined as \"rejected by user\". Harness answered that approval request, and this is its answer: {reason}"
    )
}
