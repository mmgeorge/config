//! Normalize native tool lifecycle updates and reconcile terminal replays.

use super::{
    ApprovalRefusal, CodexNormalization, ItemPart, NativeItem, NativeItemKind, NativeItemLifetime,
    Result, item_event, observation_warning, protocol_error,
};
use crate::events::decode::{NativeItemData, NativeToolKind, normalize_tool_activity};
use crate::transport::protocol::NativeMessage;
use forge_provider_api::{
    AdapterActivity, FinishedItem, ItemEvent, ItemStart, ProviderErrorKind, SanitizedMessage,
    TextUpdate, ToolDiagnostic, ToolItemEvent, ToolOutcome, ToolStatus, TurnAddress,
};

/// Apply native tool descriptors, output and authoritative results in wire order.
pub(super) fn update(
    state: &mut CodexNormalization,
    message: &NativeMessage,
    item_data: &NativeItemData<'_>,
    address: &TurnAddress,
    workspace: &str,
    events: &mut Vec<AdapterActivity>,
) -> Result<()> {
    let method = message.method.as_str();
    let snapshot =
        normalize_tool_activity(method, message, workspace)?.ok_or_else(|| {
            protocol_error("native tool lifecycle event could not be normalized")
        })?;
    if snapshot.output_delta && snapshot.output.is_none() {
        events.push(observation_warning(
            address,
            "Codex tool output delta has missing or invalid text. Skipped the output.",
        ));
        if snapshot.status.is_none()
            && !snapshot.descriptor.arguments_supplied
            && snapshot.change.is_empty()
        {
            return Ok(());
        }
    }
    // Replayed snapshots must derive the same outcome signature, so the answer stays.
    let declined_outcome = match state
        .approval_refusals
        .get(&(address.turn_id.clone(), snapshot.id.clone()))
    {
        Some(ApprovalRefusal::Denied { reason }) => ToolOutcome::Denied {
            reason: reason.clone(),
        },
        Some(ApprovalRefusal::Cancelled) => ToolOutcome::Cancelled,
        None => ToolOutcome::Denied {
            reason: SanitizedMessage::new("Provider denied this tool call")
                .expect("static text"),
        },
    };
    let key = (address.turn_id.clone(), snapshot.id, ItemPart::Tool);
    let first = !state.items.contains_key(&key);
    let turn_finished = state.terminal.contains_key(&address.turn_id);
    if first && turn_finished {
        return Err(
            protocol_error("native tool started after its turn had completed").into(),
        );
    }
    let item = state.items.entry(key).or_insert_with(|| NativeItem::new(NativeItemKind::Tool(snapshot.kind)));
    let started = method == "item/started";
    if started && snapshot.kind == NativeToolKind::Command {
        start_command(item, item_data, snapshot.status)?;
    }
    if !matches!(item.kind, NativeItemKind::Tool(kind) if snapshot.kind == kind) {
        return Err(
            protocol_error("native tool item changed its admitted tool kind").into(),
        );
    }
    if item.has_synthetic_finish() {
        // Codex keeps a process alive after `turn/interrupt`, so its output and
        // final status can arrive after Forge closed the item as interrupted.
        // The turn is settled; this late activity belongs to no observer.
        return Ok(());
    }
    // Resolve terminal replay evidence before moving the incoming payloads.
    let descriptor = crate::tools::semantics::normalize_descriptor(
        snapshot.descriptor,
        snapshot.kind,
        workspace,
        item.descriptor.as_ref(),
    );
    let effective = descriptor
        .as_ref()
        .or(item.descriptor.as_ref())
        .expect("an admitted tool has a descriptor");
    let outcome = tool_outcome(snapshot.status, declined_outcome);
    let terminal_result = outcome
        .map(|outcome| {
            let signature = serde_json::to_string(&(
                &outcome,
                effective,
                &snapshot.output,
                &snapshot.change,
            ))?;
            Ok::<_, serde_json::Error>((outcome, signature))
        })
        .transpose()?;
    if item.completed.is_some() {
        return check_replay(
            item, address, turn_finished, method == "item/completed",
            !snapshot.change.is_empty(), terminal_result, events,
        );
    }
    if let Some(descriptor) = descriptor {
        item.descriptor = Some(descriptor.clone());
        let event = if first {
            ItemEvent::Started(match snapshot.kind {
                NativeToolKind::Command => ItemStart::CommandExecution(descriptor),
                NativeToolKind::FileChange => ItemStart::FileChange(descriptor),
                NativeToolKind::ToolCall => ItemStart::ToolCall(descriptor),
            })
        } else {
            ItemEvent::Tool {
                event: forge_provider_api::tool::ToolItemEvent::DescriptorUpdated(
                    descriptor,
                ),
            }
        };
        events.push(item_event(address, &item.id, event));
    }
    state.replay_sensitive = true;
    if snapshot.status == Some(ToolStatus::Running) && started {
        events.push(item_event(
            address,
            &item.id,
            ItemEvent::Tool {
                event: forge_provider_api::tool::ToolItemEvent::ExecutionStarted,
            },
        ));
    }
    let final_output = terminal_result.as_ref().and(snapshot.output.as_ref()).cloned();
    if let Some(text) = snapshot.output {
        events.push(item_event(
            address,
            &item.id,
            ItemEvent::Tool {
                event: forge_provider_api::tool::ToolItemEvent::Output(
                    if snapshot.output_delta {
                        TextUpdate::Append(text)
                    } else {
                        TextUpdate::Replace(text)
                    },
                ),
            },
        ));
    }
    if !snapshot.change.is_empty() {
        item.changes = snapshot.change.clone();
        events.push(item_event(
            address,
            &item.id,
            ItemEvent::Tool {
                event: forge_provider_api::tool::ToolItemEvent::Changes(snapshot.change),
            },
        ));
    }
    if let Some((outcome, signature)) = terminal_result {
        let descriptor = item.descriptor.clone();
        item.tool_outcome = Some(outcome.clone());
        let event = finish_tool(address, item, outcome, descriptor, final_output);
        item.completed = Some(signature);
        events.push(event);
    }
    Ok(())
}

/// Record the tool outcome with its final descriptor, output, and file changes.
pub(super) fn finish_tool(
    address: &TurnAddress,
    item: &mut NativeItem,
    outcome: ToolOutcome,
    descriptor: Option<forge_provider_api::tool::ToolDescriptor>,
    output: Option<String>,
) -> AdapterActivity {
    let snapshot = forge_provider_api::tool::ToolSnapshot {
        outcome,
        descriptor,
        output,
        changes: std::mem::take(&mut item.changes),
    };
    item.completed = Some(String::new());
    let snapshot = match item.kind {
        NativeItemKind::Tool(NativeToolKind::Command) => {
            FinishedItem::CommandExecution(snapshot)
        }
        NativeItemKind::Tool(NativeToolKind::FileChange) => FinishedItem::FileChange(snapshot),
        NativeItemKind::Tool(NativeToolKind::ToolCall) => FinishedItem::ToolCall(snapshot),
        NativeItemKind::UserMessage
        | NativeItemKind::AgentMessage(_)
        | NativeItemKind::Reasoning => {
            unreachable!("tool completion only applies to tool items")
        }
    };
    item_event(address, &item.id, ItemEvent::Completed(snapshot))
}

fn start_command(
    item: &mut NativeItem,
    item_data: &NativeItemData<'_>,
    status: Option<ToolStatus>,
) -> Result<()> {
    if status == Some(ToolStatus::Running)
        && item_data.source.text() == Some("unifiedExecStartup")
    {
        let process_id = item_data
            .process_id
            .text()
            .filter(|id| !id.is_empty())
            .ok_or_else(|| {
                protocol_error("unified exec startup omitted its process identity")
            })?;
        match &item.lifetime {
            NativeItemLifetime::UnifiedExec {
                process_id: retained,
            } if retained != process_id => {
                return Err(protocol_error(
                    "unified exec process identity changed after admission",
                )
                .into());
            }
            NativeItemLifetime::Foreground => {
                item.lifetime = NativeItemLifetime::UnifiedExec {
                    process_id: process_id.to_owned(),
                }
            }
            NativeItemLifetime::UnifiedExec { .. }
            | NativeItemLifetime::Background
            | NativeItemLifetime::NativeExited
            | NativeItemLifetime::UnobservableProcess => {}
        }
    }
    if item_data.process_id.text().is_some_and(|id| !id.is_empty())
        && item_data.source.text().is_none_or(|source| {
            !matches!(
                source,
                "agent" | "userShell" | "unifiedExecStartup" | "unifiedExecInteraction"
            )
        })
    {
        item.lifetime = NativeItemLifetime::UnobservableProcess;
    }
    Ok(())
}

fn tool_outcome(status: Option<ToolStatus>, declined: ToolOutcome) -> Option<ToolOutcome> {
    match status {
        Some(ToolStatus::Succeeded) => Some(ToolOutcome::Succeeded),
        Some(ToolStatus::Cancelled) => Some(ToolOutcome::Cancelled),
        Some(ToolStatus::Interrupted) => Some(ToolOutcome::Interrupted),
        Some(ToolStatus::Failed) => Some(ToolOutcome::Failed {
            diagnostic: ToolDiagnostic {
                kind: ProviderErrorKind::Unknown,
                message: SanitizedMessage::new("Provider tool failed")
                    .expect("static text"),
            },
        }),
        Some(ToolStatus::Denied) => Some(declined),
        Some(ToolStatus::Unknown) => Some(ToolOutcome::Unknown),
        Some(ToolStatus::Running) | None => None,
    }
}

fn check_replay(
    item: &mut NativeItem,
    address: &TurnAddress,
    turn_finished: bool,
    completed: bool,
    has_changes: bool,
    terminal_result: Option<(ToolOutcome, String)>,
    events: &mut Vec<AdapterActivity>,
) -> Result<()> {
    let previous = item.completed.as_ref().expect("tool previously finished");
    if completed
        && terminal_result.as_ref().is_some_and(|(_, signature)| signature == previous)
    {
        return Ok(());
    }
    if let Some((outcome, _)) = terminal_result
        && completed
        && !has_changes
    {
        tracing::warn!("Codex reported conflicting tool completion data");
        if !turn_finished
            && item.tool_outcome.as_ref().is_some_and(|previous| {
                previous != &outcome
                    && !matches!(previous, ToolOutcome::Unknown | ToolOutcome::Denied { .. } | ToolOutcome::Cancelled)
            })
            && !matches!(outcome, ToolOutcome::Denied { .. } | ToolOutcome::Cancelled)
        {
            item.tool_outcome = Some(ToolOutcome::Unknown);
            events.push(item_event(address, &item.id, ItemEvent::Tool {
                event: ToolItemEvent::OutcomeUnconfirmed,
            }));
        }
        return Ok(());
    }
    Err(protocol_error("native tool completion conflicts with its previously observed effects").into())
}
