//! Correlate Claude foreground Agent calls with their forwarded messages and SDK callbacks.

use super::decode::{append_text, complete_blocks, complete_text, finish_tool, remember_input};
use crate::thread_events::{ThreadEvents, TurnDecoder, TurnProgress, finish_items};
use crate::transport::wire::{
    content::{ContentBlock, ToolResultBlock, ToolUseBlock, Usage, UserContent},
    stdout::{
        AssistantFrame, StreamDelta, StreamEvent, StreamEventFrame, TaskFrame, ToolUseResult,
        UserFrame,
    },
};
use forge_provider_api::{
    AdapterActivity, AgentDelegation, AgentDescription, AgentId, ModelId, ProviderError,
    ProviderErrorKind, ResolvedModel, TurnMetadataEvent, TurnResult, TurnUsageReport,
    identity::UsageReportId,
    turn::{TurnEndReason, TurnOutcome},
    usage::TokenUsage,
};
use forge_provider_runtime::{
    agent::AgentPublisher,
    error::{now_ms, provider_failure},
};
use serde::Deserialize;

/// Preserve the assignment on the parent tool until Claude identifies its execution.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(in crate::thread_events) struct Assignment {
    subagent_type: Option<String>,
    description: Option<String>,
    #[serde(skip)]
    collected: bool,
}

impl Assignment {
    /// Decode only the public role and description from the tool's arbitrary input.
    pub(super) fn read(tool: &ToolUseBlock) -> Option<Self> {
        (tool.name == "Agent").then(|| Self::deserialize(&tool.input).unwrap_or_default())
    }
}

/// Own the child decoder until an exact terminal result or process collection.
pub(in crate::thread_events) struct Child {
    pub(in crate::thread_events) agent: AgentPublisher,
    pub(in crate::thread_events) native_id: Option<String>,
    pub(in crate::thread_events) decoder: TurnDecoder,
    task_id: Option<String>,
}

/// Register a task only if it names an actual Agent call in this invocation.
pub(super) async fn task_started(
    events: &ThreadEvents,
    task: &TaskFrame,
) -> Result<bool, ProviderError> {
    let Some(parent) = task.tool_use_id.as_deref() else {
        return Ok(false);
    };
    register(events, parent, None, Some(&task.task_id)).await
}

/// Forward child deltas under the same identity as complete assistant blocks.
pub(super) async fn stream(
    events: &ThreadEvents,
    frame: StreamEventFrame,
) -> Result<(), ProviderError> {
    let Some(parent) =
        stream_parent(events, frame.parent_tool_use_id, frame.agent_id.as_deref()).await
    else {
        return Ok(());
    };
    if !register(events, &parent, frame.agent_id.as_deref(), None).await? {
        return Ok(());
    }
    let mut root = events.decoder.lock().await;
    let Some(child) = root.children.get_mut(&parent) else {
        return Ok(());
    };
    let address = child.agent.address();
    let decoder = &mut child.decoder;
    let events = match frame.event {
        StreamEvent::MessageStart { message_id, .. } => {
            decoder.current_api_message = Some(message_id);
            Vec::new()
        }
        StreamEvent::ContentBlockDelta { index, delta } => {
            let Some(message) = decoder.current_api_message.clone() else {
                return Ok(());
            };
            match delta {
                StreamDelta::Text(text) => {
                    append_text(decoder, address, &message, index, false, text)?
                }
                StreamDelta::Thinking(text) => {
                    append_text(decoder, address, &message, index, true, text)?
                }
                StreamDelta::InputJson(text) => {
                    remember_input(decoder, message, index, text);
                    Vec::new()
                }
            }
        }
        _ => Vec::new(),
    };
    let writer = child.agent.writer().clone();
    drop(root);
    for event in events {
        writer.send_wait(event).await?;
    }
    Ok(())
}

async fn stream_parent(
    events: &ThreadEvents,
    parent: Option<String>,
    agent_id: Option<&str>,
) -> Option<String> {
    if parent.is_some() {
        return parent;
    }
    let agent_id = agent_id?;
    let root = events.decoder.lock().await;
    let mut matches = root
        .children
        .iter()
        .filter(|(_, child)| child.native_id.as_deref() == Some(agent_id));
    let (Some((parent, _)), None) = (matches.next(), matches.next()) else {
        return None;
    };
    Some(parent.clone())
}

/// Reconcile complete assistant blocks against any earlier streamed deltas.
pub(super) async fn assistant(
    events: &ThreadEvents,
    frame: AssistantFrame,
) -> Result<(), ProviderError> {
    let Some(parent) = frame.parent_tool_use_id else {
        return Ok(());
    };
    if !register(events, &parent, frame.agent_id.as_deref(), None).await? {
        return Ok(());
    }
    let mut root = events.decoder.lock().await;
    let mut ambiguous = false;
    for block in &frame.message.content {
        if let ContentBlock::ToolUse(tool) = block
            && (root.tools.contains_key(&tool.id) || !root.child_calls.insert(tool.id.clone()))
        {
            root.ambiguous_calls.insert(tool.id.clone());
            ambiguous = true;
        }
    }
    if ambiguous {
        drop(root);
        return events.notice("Claude reused a tool call ID in a child message. Skipped the message and blocked callbacks for the ambiguous ID.").await;
    }
    if let Some(model) = frame.message.model.as_deref()
        && let Some(role) = root
            .tools
            .get(&parent)
            .and_then(|tool| tool.delegation.as_ref())
    {
        let name = role
            .subagent_type
            .as_deref()
            .unwrap_or("general-purpose")
            .to_owned();
        if let Some(family) = root
            .agent_overrides
            .get(&name)
            .and_then(|entry| entry.model.clone())
        {
            if crate::transport::usage::model_matches_family(model, &family) {
                root.applied_agent_settings.entry(name).or_default().model = Some(family);
            } else {
                root.applied_agent_settings.remove(&name);
            }
        }
    }
    let Some(child) = root.children.get_mut(&parent) else {
        drop(root);
        return events.notice("Claude child message arrived after its Agent call was collected. Skipped the message.").await;
    };
    let address = child.agent.address();
    let decoder = &mut child.decoder;
    let mut events = Vec::new();
    if !decoder.model_resolved
        && let Some(model_id) = frame.message.model.and_then(|id| ModelId::new(id).ok())
    {
        decoder.model_resolved = true;
        events.push(AdapterActivity::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: TurnMetadataEvent::ModelResolved(ResolvedModel {
                model_id,
                confirmed_at_ms: now_ms(),
            }),
        });
    }
    events.extend(complete_blocks(
        decoder,
        address,
        &frame.message.id,
        frame.message.content,
    )?);
    let writer = child.agent.writer().clone();
    drop(root);
    for event in events {
        writer.send_wait(event).await?;
    }
    Ok(())
}

/// Pair child tool results with the decoder that admitted their tool-use blocks.
pub(super) async fn user(events: &ThreadEvents, frame: UserFrame) -> Result<(), ProviderError> {
    let (Some(parent), UserContent::Blocks(blocks)) =
        (frame.parent_tool_use_id, frame.message.content)
    else {
        return Ok(());
    };
    let mut root = events.decoder.lock().await;
    let Some(child) = root.children.get_mut(&parent) else {
        return Ok(());
    };
    if let Some(id) = frame.agent_id
        && child.native_id.as_ref().is_some_and(|native| *native != id)
    {
        drop(root);
        return events.notice("Claude child tool result named a different agent for the same Agent call. Skipped the result.").await;
    }
    let mut events = Vec::new();
    for block in blocks {
        if let ContentBlock::ToolResult(result) = block {
            events.extend(finish_tool(
                &mut child.decoder,
                child.agent.address(),
                TurnProgress::Running,
                result,
                frame.tool_use_result.as_ref(),
            ));
        }
    }
    let writer = child.agent.writer().clone();
    drop(root);
    for event in events {
        writer.send_wait(event).await?;
    }
    Ok(())
}

/// A launch acknowledgement is not evidence that a writer has stopped.
pub(super) async fn tool_result(
    events: &ThreadEvents,
    block: &ToolResultBlock,
    result: Option<&ToolUseResult>,
) -> Result<(), ProviderError> {
    let Some(ToolUseResult::Agent {
        status,
        agent_id,
        content,
        usage,
        total_duration_ms,
    }) = result
    else {
        return Ok(());
    };
    let parent = &block.tool_use_id;
    if !agent_id.trim().is_empty() && register(events, parent, Some(agent_id), None).await? {
        let answer = content.as_deref().filter(|_| block.is_error != Some(true));
        collect(
            events,
            parent,
            status,
            usage.as_ref(),
            *total_duration_ms,
            answer,
        )
        .await?;
    }
    Ok(())
}

/// A task notification must identify the same task and parent call.
pub(super) async fn notification(
    events: &ThreadEvents,
    task: TaskFrame,
) -> Result<(), ProviderError> {
    let root = events.decoder.lock().await;
    let mut matches = root.children.iter().filter_map(|(parent, child)| {
        (child.task_id.as_ref() == Some(&task.task_id)
            && task.tool_use_id.as_ref().is_none_or(|id| id == parent))
        .then(|| parent.clone())
    });
    let (Some(parent), None) = (matches.next(), matches.next()) else {
        return Ok(());
    };
    drop(root);
    if let Some(status) = task.status {
        collect(events, &parent, &status, None, None, None).await?;
    }
    Ok(())
}

/// Update a task's associated child without admitting an unverified child.
pub(super) async fn progress(events: &ThreadEvents, task: TaskFrame) -> Result<(), ProviderError> {
    let Some(description) = task
        .summary
        .or(task.description)
        .or_else(|| task.patch.and_then(|patch| patch.description))
    else {
        return Ok(());
    };
    let mut root = events.decoder.lock().await;
    let mut children = root.children.iter_mut().filter(|(parent, child)| {
        child.task_id.as_ref() == Some(&task.task_id)
            && task.tool_use_id.as_ref().is_none_or(|id| id == *parent)
    });
    if let (Some((_, child)), None) = (children.next(), children.next()) {
        child
            .agent
            .update_metadata(None, Some(Some(description)))
            .await?;
    }
    Ok(())
}

/// Collect only running children whose native IDs the CLI explicitly stopped.
pub(super) async fn killed(
    events: &ThreadEvents,
    agent_ids: &[String],
) -> Result<(), ProviderError> {
    let parents = events
        .decoder
        .lock()
        .await
        .children
        .iter()
        .filter(|(_, child)| {
            child
                .native_id
                .as_ref()
                .is_some_and(|id| agent_ids.contains(id))
        })
        .map(|(parent, _)| parent.clone())
        .collect::<Vec<_>>();
    for parent in parents {
        collect(events, &parent, "stopped", None, None, None).await?;
    }
    Ok(())
}

/// Route progress to a verified child tool rather than guessing from the current child.
pub(super) async fn tool_progress(
    events: &ThreadEvents,
    id: &str,
    text: &str,
) -> Result<(), ProviderError> {
    let mut root = events.decoder.lock().await;
    if root.ambiguous_calls.contains(id) {
        return Ok(());
    }
    let Some(child) = root
        .children
        .values_mut()
        .find(|child| child.decoder.tools.contains_key(id))
    else {
        return Ok(());
    };
    let event = super::decode::tool_progress(&mut child.decoder, child.agent.address(), id, text);
    let writer = child.agent.writer().clone();
    drop(root);
    if let Some(event) = event {
        writer.send_wait(event).await?;
    }
    Ok(())
}

/// Bind later agent and task identifiers only to their original parent tool.
async fn register(
    events: &ThreadEvents,
    parent: &str,
    id: Option<&str>,
    task: Option<&str>,
) -> Result<bool, ProviderError> {
    let guard = events.gate.active.read().await;
    let Some(active) = guard.as_ref() else {
        return Ok(false);
    };
    let mut root = events.decoder.lock().await;
    if !root.native_agents {
        return Ok(false);
    }
    if let Some(child) = root.children.get_mut(parent) {
        let reason = if child
            .native_id
            .as_deref()
            .zip(id)
            .is_some_and(|(old, new)| old != new)
        {
            Some(
                "Claude reported a different agent ID for an existing Agent call. Skipped the conflicting event.",
            )
        } else if child
            .task_id
            .as_deref()
            .zip(task)
            .is_some_and(|(old, new)| old != new)
        {
            Some(
                "Claude reported a different task ID for an existing Agent call. Skipped the conflicting event.",
            )
        } else {
            None
        };
        if let Some(reason) = reason {
            drop(root);
            drop(guard);
            events.notice(reason).await?;
            return Ok(false);
        }
        if let Some(id) = id {
            child.native_id.get_or_insert_with(|| id.to_owned());
        }
        if let Some(task) = task {
            child.task_id.get_or_insert_with(|| task.to_owned());
        }
        return Ok(true);
    }
    let Some(tool) = root.tools.get(parent) else {
        return Ok(false);
    };
    let Some(role) = &tool.delegation else {
        return Ok(false);
    };
    if role.collected || tool.finished || tool.denied.is_some() {
        return Ok(false);
    }
    if active.permissions.is_none() {
        return Err(conflict());
    }
    let scope = &active.address.scope;
    let agent = AgentPublisher::start(
        &active.sink,
        scope,
        AgentId::new(uuid::Uuid::new_v4().to_string()).map_err(|_| conflict())?,
        AgentDescription {
            model: None,
            reasoning_effort: None,
            parent_agent_id: None,
            delegation: Some(AgentDelegation {
                parent_thread_id: scope.thread_id.clone(),
                parent_turn_id: scope.turn_id.clone(),
                parent_item_id: Some(tool.item_id.clone()),
            }),
            thread_id: None,
            definition: role.subagent_type.clone().into(),
            nickname: None,
            task: role.description.clone(),
        },
        now_ms(),
    )
    .await?;
    root.children.insert(
        parent.to_owned(),
        Child {
            agent,
            native_id: id.map(str::to_owned),
            task_id: task.map(str::to_owned),
            decoder: TurnDecoder::default(),
        },
    );
    Ok(true)
}

/// Publish one terminal result with only the accounting supplied by Claude.
async fn collect(
    events: &ThreadEvents,
    parent: &str,
    status: &str,
    usage: Option<&Usage>,
    duration: Option<u64>,
    answer: Option<&[ContentBlock]>,
) -> Result<(), ProviderError> {
    let outcome = match status {
        "completed" => TurnOutcome::Completed {
            stop_reason: TurnEndReason::Normal,
        },
        "failed" => TurnOutcome::uncertain_failure(),
        "stopped" => TurnOutcome::Interrupted,
        _ => return Ok(()),
    };
    let mut root = events.decoder.lock().await;
    let Some(mut child) = root.children.remove(parent) else {
        return Ok(());
    };
    root.tools
        .get_mut(parent)
        .and_then(|tool| tool.delegation.as_mut())
        .ok_or_else(conflict)?
        .collected = true;
    drop(root);
    let now = now_ms();
    // A tool call classifies preceding prose as commentary. Only pending text can
    // already contain the forwarded answer. The outer tool output includes CLI annotations.
    if status == "completed"
        && let Some(blocks) = answer
        && !child
            .decoder
            .messages
            .iter()
            .any(|message| !message.reasoning && message.role.is_none())
    {
        let text = blocks
            .iter()
            .filter_map(|block| match block {
                ContentBlock::Text(part) => Some(part.text.as_str()),
                _ => None,
            })
            .collect::<Vec<_>>()
            .join("\n");
        if !text.trim().is_empty() {
            let index = child
                .decoder
                .assistant_blocks
                .get(parent)
                .copied()
                .unwrap_or_default();
            for event in complete_text(
                &mut child.decoder,
                child.agent.address(),
                parent,
                index,
                false,
                text,
            )? {
                child.agent.writer().send_wait(event).await?;
            }
        }
    }
    for event in finish_items(
        &mut child.decoder,
        child.agent.address(),
        status == "completed",
    ) {
        child.agent.writer().send_wait(event).await?;
    }
    let mut reports = Vec::new();
    if let Some(usage) = usage.filter(|usage| !usage.is_empty()) {
        reports.push(
            TurnUsageReport::call(
                UsageReportId::new(parent.to_owned()).map_err(|_| conflict())?,
                None,
                now,
                Some(TokenUsage {
                    input: usage.total_input(),
                    cached_input: usage.cache_read_input_tokens,
                    reasoning: None,
                    output: usage.output_tokens,
                }),
                duration,
            )
            .map_err(|_| conflict())?,
        );
    }
    let result = TurnResult::new(outcome, now, duration, Vec::new(), reports, None)
        .map_err(|_| conflict())?;
    child.agent.collected(result, now).await
}

/// Fail closed on ambiguous child ownership.
fn conflict() -> ProviderError {
    provider_failure(ProviderErrorKind::Protocol)
}
