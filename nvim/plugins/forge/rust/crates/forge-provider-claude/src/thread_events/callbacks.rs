//! Answer Claude permission, host tool, and hook callbacks.

use super::ThreadEvents;
use super::frames::decode::item;
use crate::tools::targets::{self, HOST_TOOL_SERVER};
use crate::transport::wire::content::ToolInput;
use crate::transport::wire::control::{
    AgentHookOutput, CanUseTool, ControlReply, HookEvent, HookReply, InboundControl,
    InboundControlRequest, PermissionDecision,
};
use forge_provider_api::permissions::{PermissionRequest, PermissionResponse, PermissionSubject};
use forge_provider_api::{
    ItemEvent, ProviderError, ProviderErrorKind, ProviderNoticeSeverity, ToolItemEvent,
    TurnAddress, host_tools,
};
use forge_provider_runtime::error::{LockUnpoisoned, now_ms};
use std::sync::Arc;
use tokio_util::sync::CancellationToken;

/// Answer permission, SDK tool, and hook requests from the CLI.
pub(super) async fn reply(
    events: &ThreadEvents,
    request: InboundControlRequest,
    cancelled: CancellationToken,
) -> Result<ControlReply, String> {
    match request.request {
        InboundControl::CanUseTool(permission)
            if permission.requires_user_interaction == Some(true) =>
        {
            let message = "Forge does not support Claude interactive tool prompts";
            interactive_rejection(events, message).await?;
            Ok(ControlReply::Permission(PermissionDecision::Deny {
                message: message.into(),
                interrupt: false,
                tool_use_id: permission.tool_use_id,
            }))
        }
        InboundControl::CanUseTool(permission) => {
            let tool_use_id = permission.tool_use_id.clone();
            let decision = match authorize(events, *permission, cancelled).await {
                Ok(Some(decision)) => decision,
                Ok(None) => PermissionDecision::Deny {
                    message: "Forge could not resolve this permission request".into(),
                    interrupt: true,
                    tool_use_id,
                },
                Err(error) => {
                    events.invalidate_binding(error).await;
                    PermissionDecision::Deny {
                        message: "Forge could not resolve this permission request".into(),
                        interrupt: true,
                        tool_use_id,
                    }
                }
            };
            Ok(ControlReply::Permission(decision))
        }
        InboundControl::McpMessage {
            server_name,
            message,
        } if server_name == HOST_TOOL_SERVER => Ok(ControlReply::Mcp(
            host_tool(events, message.unwrap_or_default()).await,
        )),
        InboundControl::McpMessage { server_name, .. } => Err(format!(
            "Forge serves no SDK MCP server named {server_name}"
        )),
        InboundControl::HookCallback { callback_id, input } => {
            let _callback = events.gate.begin_callback().await;
            if callback_id.as_deref() == Some("forge-agent") {
                let decoder = events.decoder.lock().await;
                let output = if let Some(HookEvent::PreToolUse {
                    tool_name,
                    tool_use_id,
                    agent_id: None,
                    tool_input,
                }) = input
                    && events.gate.is_admitting()
                    && decoder.native_agents
                    && tool_name == "Agent"
                    && !tool_input.run_in_background
                    && tool_input.team_name.is_none()
                    && decoder.caller(Some(&tool_use_id), "Agent", None).is_some()
                {
                    let name = tool_input
                        .subagent_type
                        .as_deref()
                        .unwrap_or("general-purpose");
                    decoder
                        .agent_overrides
                        .get(name)
                        .and_then(|preference| AgentHookOutput::apply(tool_input, preference))
                } else {
                    Some(AgentHookOutput::deny(
                        "Only verified foreground agents are available.",
                    ))
                };
                return Ok(ControlReply::Hook(HookReply {
                    r#continue: true,
                    output,
                }));
            }
            if callback_id.as_deref() == Some("forge-instructions")
                && let Some(HookEvent::InstructionsLoaded {
                    file_path,
                    prompt_id,
                }) = input
            {
                let authority = events
                    .gate
                    .active
                    .read()
                    .await
                    .as_ref()
                    .filter(|active| {
                        !active.revocation.is_cancelled() && active.commands.contains(&prompt_id)
                    })
                    .map(|active| (active.address.clone(), active.sink.activity_writer()));
                if let Some((address, writer)) = authority {
                    if let Err(error) = events.record_native_start(now_ms()).await {
                        events.invalidate_binding(error.clone()).await;
                        return Err(error.to_string());
                    }
                    let workspace = events.instruction_workspace.read().await.clone();
                    let read = events
                        .instructions
                        .lock()
                        .await
                        .read(&address, &file_path, &workspace);
                    if let Some(read) = read
                        && let Err(error) = writer.send_wait(read).await
                    {
                        let error = ProviderError::from(error);
                        events.invalidate_binding(error.clone()).await;
                        return Err(error.to_string());
                    }
                }
            }
            Ok(ControlReply::Hook(HookReply {
                r#continue: true,
                output: None,
            }))
        }
        InboundControl::Other { subtype } => {
            let message = format!("Unsupported Claude control request: {subtype}");
            interactive_rejection(events, &message).await?;
            Err(message)
        }
    }
}

async fn interactive_rejection(events: &ThreadEvents, message: &str) -> Result<(), String> {
    events
        .native_notice(
            message,
            ProviderNoticeSeverity::Error,
            ProviderErrorKind::Rejected,
        )
        .await
        .map_err(|error| error.to_string())
}

/// Resolve one `can_use_tool` request through Harness permission policy.
async fn authorize(
    events: &ThreadEvents,
    permission: CanUseTool,
    cancelled: CancellationToken,
) -> Result<Option<PermissionDecision>, ProviderError> {
    let tool_use_id = permission.tool_use_id.clone();
    let cancel = || PermissionDecision::Deny {
        message: "The permission request was cancelled".into(),
        interrupt: true,
        tool_use_id: tool_use_id.clone(),
    };
    if !events.gate.is_admitting() {
        return Ok(Some(cancel()));
    }
    let (address, permissions, generation, revocation) = {
        let active = events.gate.active.read().await;
        let Some(active) = active.as_ref() else {
            return Ok(None);
        };
        let Some(permissions) = active.permissions.as_ref() else {
            return Ok(None);
        };
        (
            active.address.clone(),
            permissions.clone(),
            active.generation.clone(),
            active.revocation.clone(),
        )
    };
    let _callback = events.gate.begin_callback().await;
    let authorizing = async {
        events.record_native_start(now_ms()).await?;
        let caller = events.decoder.lock().await.caller(
            Some(&tool_use_id),
            targets::display_name(&permission.tool_name),
            permission.agent_id.as_deref(),
        );
        let Some((child, item_id)) = caller else {
            return Ok(Some(PermissionDecision::Deny {
                message: "Claude tool request has no verified caller".to_owned(),
                interrupt: false,
                tool_use_id: tool_use_id.clone(),
            }));
        };
        let subject = item_id.map_or(PermissionSubject::Unattached, PermissionSubject::Tool);
        let request = PermissionRequest {
            id: uuid::Uuid::new_v4().to_string(),
            provider: crate::REGISTRATION.identity(),
            subject,
            reason: permission.decision_reason.or(permission.description),
            target_list: targets::permission_targets(
                &permission.tool_name,
                &ToolInput::read(&permission.input),
                permission.blocked_path.as_deref(),
            ),
        };
        let response = if let Some(child) = &child {
            permissions
                .authorize_child_tool(&address.scope, child, request)
                .await
        } else {
            permissions.authorize(&address.scope, request).await
        };
        let current = events
            .gate
            .active
            .read()
            .await
            .as_ref()
            .is_some_and(|current| {
                Arc::ptr_eq(&current.generation, &generation) && !current.revocation.is_cancelled()
            });
        if !current || !events.gate.is_admitting() {
            return Ok(Some(cancel()));
        }
        let decision = match response {
            PermissionResponse::Allow => {
                if child.is_none() {
                    tool_execution_started(events, &address, &tool_use_id).await?;
                }
                PermissionDecision::Allow {
                    updated_input: permission.input,
                    tool_use_id: tool_use_id.clone(),
                }
            }
            PermissionResponse::Deny { reason } => {
                let message = reason.unwrap_or_else(|| "Forge denied this tool call".to_owned());
                let mut decoder = events.decoder.lock().await;
                let owner = match child {
                    Some(child) => decoder
                        .children
                        .values_mut()
                        .find(|run| run.agent.address() == &child)
                        .map(|run| &mut run.decoder),
                    None => Some(&mut *decoder),
                };
                if let Some(tool) = owner.and_then(|owner| owner.tools.get_mut(&tool_use_id)) {
                    tool.denied = Some(message.clone());
                }
                PermissionDecision::Deny {
                    message,
                    interrupt: false,
                    tool_use_id: tool_use_id.clone(),
                }
            }
            PermissionResponse::Cancelled => cancel(),
        };
        Ok(Some(decision))
    };
    tokio::select! {
        biased;
        _ = events.gate.admission_closed() => Ok(Some(cancel())),
        _ = revocation.cancelled() => Ok(Some(cancel())),
        _ = cancelled.cancelled() => Ok(Some(cancel())),
        decision = authorizing => decision,
    }
}

/// Publish a tool's execution start once its permission was granted.
async fn tool_execution_started(
    events: &ThreadEvents,
    address: &TurnAddress,
    tool_use_id: &str,
) -> Result<(), ProviderError> {
    let item_id = {
        let mut decoder = events.decoder.lock().await;
        match decoder.tools.get_mut(tool_use_id) {
            Some(tool) if !tool.started => {
                tool.started = true;
                Some(tool.item_id.clone())
            }
            _ => None,
        }
    };
    if let Some(item_id) = item_id {
        events
            .emit(item(
                address,
                &item_id,
                ItemEvent::Tool {
                    event: ToolItemEvent::ExecutionStarted,
                },
            ))
            .await?;
    }
    Ok(())
}

/// Answer one MCP message for the Harness host tool server.
async fn host_tool(
    events: &ThreadEvents,
    message: crate::tools::Request,
) -> crate::tools::Envelope {
    let tools = events.host_tools.lock_unpoisoned().clone();
    match crate::tools::handle(message, &tools) {
        crate::tools::HostToolMessage::Immediate(response) => response,
        crate::tools::HostToolMessage::Call { id, call } => {
            let outcome = call_host_tool(events, &tools, call).await;
            crate::tools::call_result(id, outcome)
        }
    }
}

async fn call_host_tool(
    events: &ThreadEvents,
    tools: &[host_tools::ToolDefinition],
    call: crate::tools::Call,
) -> Result<String, String> {
    let name = call.name();
    if !tools.iter().any(|tool| tool.name == name) {
        return Err(format!("Tool {name} is not available in this turn"));
    }
    let (scope, provider_tools, revocation) = {
        let active = events.gate.active.read().await;
        let active = active
            .as_ref()
            .ok_or_else(|| "No Forge turn is active".to_owned())?;
        let provider_tools = active
            .provider_tools
            .as_ref()
            .cloned()
            .ok_or_else(|| "The Forge turn no longer accepts tool calls".to_owned())?;
        (
            active.address.scope.clone(),
            provider_tools,
            active.revocation.clone(),
        )
    };
    let _callback = events.gate.begin_callback().await;
    let (child, item_id) = events
        .decoder
        .lock()
        .await
        .caller(call.tool_use_id(), name, None)
        .ok_or_else(|| "Claude SDK tool has no verified caller".to_owned())?;
    let call = call.into_invocation(item_id)?;
    tokio::select! {
        biased;
        _ = revocation.cancelled() => Err("The Forge turn ended".to_owned()),
        outcome = async {
            match child {
                Some(child) => provider_tools.call_child_tool(&scope, &child, call).await,
                None => provider_tools.call(&scope, call).await,
            }
        } => {
            host_tool_result(outcome)
        }
    }
}

/// Map a Harness tool reply to the MCP call outcome, where `Err` becomes an `isError` result.
///
/// A refused or failed call answers with its reason as text; reporting it as a success made the
/// CLI, and the timeline after it, count the call as successful.
fn host_tool_result(
    outcome: Result<host_tools::ToolReply, ProviderError>,
) -> Result<String, String> {
    match outcome {
        Ok(reply) if reply.is_failure() => Err(reply.text),
        Ok(reply) => Ok(reply.text),
        Err(error) => Err(error.to_string()),
    }
}

#[cfg(test)]
mod tests {
    use super::host_tool_result;

    /// A Harness tool that refused or failed is an MCP error result carrying its reason, so the
    /// CLI records a failed call; an answered call stays a success.
    #[test]
    fn refused_and_failed_calls_are_native_failures_with_their_reason() {
        use forge_provider_api::host_tools::ToolReply;
        assert_eq!(
            host_tool_result(Ok(ToolReply::failed(
                "plan_complete failed with 1 error: task changed"
            ))),
            Err("plan_complete failed with 1 error: task changed".to_owned())
        );
        assert!(host_tool_result(Err(forge_provider_api::ProviderError::Cancelled)).is_err());
        assert_eq!(
            host_tool_result(Ok(ToolReply::succeeded("text"))),
            Ok("text".to_owned())
        );
    }
}
