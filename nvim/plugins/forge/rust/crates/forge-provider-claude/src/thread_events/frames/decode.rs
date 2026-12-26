//! Convert streamed blocks and tool results into Forge activities.

use crate::thread_events::{
    MessageItem, MessageUsage, OutputCount, ToolItem, TurnDecoder, TurnProgress,
};
use crate::tools::targets::{self, ToolKind};
use crate::transport::wire::content::{
    ContentBlock, ToolInput, ToolResultBlock, ToolUseBlock, Usage,
};
use crate::transport::wire::stdout::{ResultFrame, ToolUseResult};
use forge_provider_api::tool::TextUpdate;
use forge_provider_api::{
    AdapterActivity, AgentMessageRole, AgentMessageStart, FailureDisposition, FinishedItem,
    InspectableArguments, ItemEvent, ItemId, ItemStart, MessageClassification, MessageItemEvent,
    ProviderChangeSet, ProviderError, ProviderErrorKind, ProviderOperation, ProviderOperationError,
    ProviderPhase, ReasoningKind, ReasoningStart, SanitizedMessage, ToolDescriptor, ToolItemEvent,
    ToolOutcome, ToolSnapshot, TurnAddress, tool, turn,
};
use forge_provider_runtime::error::provider_failure;
use forge_provider_runtime::tool_display::file_change;

/// Append streamed text to its block's item, creating the item at its first nonempty delta.
pub(in crate::thread_events) fn append_text(
    decoder: &mut TurnDecoder,
    address: &TurnAddress,
    message_id: &str,
    index: u64,
    reasoning: bool,
    text: String,
) -> Result<Vec<AdapterActivity>, ProviderError> {
    if text.is_empty() {
        return Ok(Vec::new());
    }
    if let Some(message) = decoder
        .messages
        .iter_mut()
        .find(|message| message.api_message_id == message_id && message.block_index == index)
    {
        message.text.push_str(&text);
        return Ok(vec![item(
            address,
            &message.item_id,
            ItemEvent::Message {
                event: MessageItemEvent::Delta(text),
            },
        )]);
    }
    let item_id = ItemId::new(uuid::Uuid::new_v4().to_string())
        .map_err(|error| provider_failure(ProviderErrorKind::Protocol).with_source(error))?;
    decoder.messages.push(MessageItem {
        item_id: item_id.clone(),
        api_message_id: message_id.to_owned(),
        block_index: index,
        reasoning,
        text: text.clone(),
        role: None,
    });
    let start = if reasoning {
        ItemStart::Reasoning(ReasoningStart {
            text,
            kind: ReasoningKind::Summary,
        })
    } else {
        ItemStart::AgentMessage(AgentMessageStart {
            text: text.into(),
            classification: MessageClassification::Unclassified,
        })
    };
    Ok(vec![item(address, &item_id, ItemEvent::Started(start))])
}

/// Apply one frame's usage report to its API message, keeping messages in arrival order.
pub(super) fn record_message_usage(
    decoder: &mut TurnDecoder,
    message_id: &str,
    usage: &Usage,
    count: OutputCount,
) {
    let output_final = count == OutputCount::Final;
    match decoder
        .message_usage
        .iter_mut()
        .find(|message| message.message_id == message_id)
    {
        // A provisional report never replaces the final count of the same message.
        Some(retained) if retained.output_final && !output_final => {}
        Some(retained) => {
            retained.usage.update(usage);
            retained.output_final |= output_final;
        }
        None => decoder.message_usage.push(MessageUsage {
            message_id: message_id.to_owned(),
            usage: *usage,
            output_final,
        }),
    }
}

/// Reconcile streamed blocks with the complete blocks of an `assistant` frame.
///
/// The CLI sends one block per frame, so the decoder counts block indexes across the frames of
/// `message_id`.
pub(super) fn complete_blocks(
    decoder: &mut TurnDecoder,
    address: &TurnAddress,
    message_id: &str,
    blocks: Vec<ContentBlock>,
) -> Result<Vec<AdapterActivity>, ProviderError> {
    let mut events = Vec::new();
    for block in blocks {
        let next_index = decoder
            .assistant_blocks
            .entry(message_id.to_owned())
            .or_default();
        let index = *next_index;
        *next_index += 1;
        let block_events = match block {
            ContentBlock::Text(block) => {
                complete_text(decoder, address, message_id, index, false, block.text)?
            }
            ContentBlock::Thinking(block) => {
                complete_text(decoder, address, message_id, index, true, block.thinking)?
            }
            ContentBlock::ToolUse(tool) => {
                // Every earlier prose block precedes this tool call.
                events.extend(classify_pending(
                    decoder,
                    address,
                    AgentMessageRole::Commentary,
                ));
                start_tool(decoder, address, message_id, index, tool)?
            }
            ContentBlock::ToolResult(_) | ContentBlock::Other => Vec::new(),
        };
        events.extend(block_events);
    }
    Ok(events)
}

/// Reconcile streamed text with the authoritative text from the `assistant` frame.
pub(in crate::thread_events) fn complete_text(
    decoder: &mut TurnDecoder,
    address: &TurnAddress,
    message_id: &str,
    index: u64,
    reasoning: bool,
    complete: String,
) -> Result<Vec<AdapterActivity>, ProviderError> {
    let existing = decoder
        .messages
        .iter_mut()
        .find(|message| message.api_message_id == message_id && message.block_index == index);
    match existing {
        Some(message) => {
            if complete.len() > message.text.len() && complete.starts_with(&message.text) {
                let suffix = complete[message.text.len()..].to_owned();
                message.text = complete;
                Ok(vec![item(
                    address,
                    &message.item_id,
                    ItemEvent::Message {
                        event: MessageItemEvent::Delta(suffix),
                    },
                )])
            } else {
                // A lost or reordered delta cannot corrupt the completed item.
                message.text = complete;
                Ok(Vec::new())
            }
        }
        None => append_text(decoder, address, message_id, index, reasoning, complete),
    }
}

/// Classify every unclassified prose item of the turn.
///
/// `Commentary` marks prose that preceded a tool call. `Response` runs when the turn ends,
/// completed or not: the last unclassified prose item is the answer and earlier ones are
/// commentary.
pub(in crate::thread_events) fn classify_pending(
    decoder: &mut TurnDecoder,
    address: &TurnAddress,
    role: AgentMessageRole,
) -> Vec<AdapterActivity> {
    let pending = decoder
        .messages
        .iter()
        .enumerate()
        .filter(|(_, message)| !message.reasoning && message.role.is_none())
        .map(|(position, _)| position)
        .collect::<Vec<_>>();
    let last = pending.last().copied();
    pending
        .into_iter()
        .map(|position| {
            let message = &mut decoder.messages[position];
            let assigned = if role == AgentMessageRole::Response && Some(position) != last {
                AgentMessageRole::Commentary
            } else {
                role
            };
            message.role = Some(assigned);
            item(
                address,
                &message.item_id,
                ItemEvent::Message {
                    event: MessageItemEvent::Classified(MessageClassification::Known(assigned)),
                },
            )
        })
        .collect()
}

/// Publish a tool item when its complete `tool_use` block arrives.
fn start_tool(
    decoder: &mut TurnDecoder,
    address: &TurnAddress,
    message: &str,
    index: u64,
    tool: ToolUseBlock,
) -> Result<Vec<AdapterActivity>, ProviderError> {
    let inputs = decoder.partial_inputs.remove(&(message.to_owned(), index));
    if decoder.tools.contains_key(&tool.id) {
        return Ok(Vec::new());
    }
    let kind = targets::tool_kind(&tool.name);
    let delegation = super::children::Assignment::read(&tool);
    let name = targets::display_name(&tool.name);
    let (title, semantics) = targets::builtin_semantics(&tool.name, &ToolInput::read(&tool.input))
        .unwrap_or_else(|| {
            (
                forge_provider_runtime::tool_display::call_title(name, &tool.input)
                    .unwrap_or_else(|| tool.name.clone()),
                tool::ToolSemantics::Other,
            )
        });
    let descriptor = ToolDescriptor {
        name: name.to_owned(),
        title,
        semantics,
        arguments: InspectableArguments::new(tool.input),
    };
    let item_id = ItemId::new(uuid::Uuid::new_v4().to_string())
        .map_err(|error| provider_failure(ProviderErrorKind::Protocol).with_source(error))?;
    let start = match kind {
        ToolKind::Command => ItemStart::CommandExecution(descriptor.clone()),
        ToolKind::FileChange => ItemStart::FileChange(descriptor.clone()),
        ToolKind::ToolCall => ItemStart::ToolCall(descriptor.clone()),
    };
    decoder.tool_order.push(tool.id.clone());
    decoder.tools.insert(
        tool.id,
        ToolItem {
            item_id: item_id.clone(),
            kind,
            descriptor,
            started: false,
            finished: false,
            denied: None,
            progress_output: String::new(),
            delegation,
        },
    );
    let mut events = vec![item(address, &item_id, ItemEvent::Started(start))];
    for input in inputs.into_iter().flatten() {
        events.push(item(
            address,
            &item_id,
            ItemEvent::Tool {
                event: ToolItemEvent::Input(TextUpdate::Append(input)),
            },
        ));
    }
    Ok(events)
}

/// Hold streamed input until the complete block supplies the authoritative tool call.
pub(super) fn remember_input(
    decoder: &mut TurnDecoder,
    message: String,
    index: u64,
    input: String,
) {
    if !input.is_empty() {
        decoder
            .partial_inputs
            .entry((message, index))
            .or_default()
            .push(input);
    }
}

/// Forward progress or a later summary on a tool belonging to the active turn.
pub(super) fn tool_progress(
    decoder: &mut TurnDecoder,
    address: &TurnAddress,
    id: &str,
    text: &str,
) -> Option<AdapterActivity> {
    let tool = decoder.tools.get_mut(id)?;
    if text.is_empty() {
        return None;
    }
    let line = format!("{text}\n");
    if !tool.finished {
        tool.progress_output.push_str(&line);
    }
    Some(item(
        address,
        &tool.item_id,
        ItemEvent::Tool {
            event: ToolItemEvent::Output(TextUpdate::Append(line)),
        },
    ))
}

/// Complete a tool item from its `tool_result`, returning whether it changed the workspace.
pub(super) fn finish_tool(
    decoder: &mut TurnDecoder,
    address: &TurnAddress,
    turn_progress: TurnProgress,
    result: ToolResultBlock,
    tool_use_result: Option<&ToolUseResult>,
) -> Vec<AdapterActivity> {
    let Some(tool) = decoder.tools.get_mut(&result.tool_use_id) else {
        return Vec::new();
    };
    if tool.finished {
        return Vec::new();
    }
    tool.finished = true;
    let mut events = Vec::new();
    let failed = result.is_error == Some(true);
    let output = result.into_text();
    let result_output = if tool.kind == ToolKind::Command {
        without_cwd_reset(output)
    } else {
        output
    };
    let mut output = std::mem::take(&mut tool.progress_output);
    output.push_str(&result_output);
    let outcome = if let Some(reason) = tool.denied.clone() {
        ToolOutcome::Denied {
            reason: SanitizedMessage::new(reason).unwrap_or_else(|_| {
                SanitizedMessage::new("Tool execution was denied")
                    .expect("static denial is nonempty")
            }),
        }
    } else if failed && turn_progress == TurnProgress::Interrupting {
        // The CLI closes each running tool with an error result when the client interrupts the
        // turn. That result reports the interruption, not a failure of the tool.
        ToolOutcome::Interrupted
    } else if failed {
        ToolOutcome::Failed {
            diagnostic: tool::ToolDiagnostic {
                kind: ProviderErrorKind::Unknown,
                message: SanitizedMessage::new("Claude Code tool execution failed")
                    .expect("static diagnostic is nonempty"),
            },
        }
    } else {
        ToolOutcome::Succeeded
    };
    let executed = matches!(outcome, ToolOutcome::Succeeded | ToolOutcome::Failed { .. });
    if executed && !tool.started {
        tool.started = true;
        events.push(item(
            address,
            &tool.item_id,
            ItemEvent::Tool {
                event: ToolItemEvent::ExecutionStarted,
            },
        ));
    }
    let changes = if tool.kind == ToolKind::FileChange && !failed && tool.denied.is_none() {
        tool_use_result.map(file_changes).unwrap_or_default()
    } else {
        Default::default()
    };
    if !changes.is_empty() {
        events.push(item(
            address,
            &tool.item_id,
            ItemEvent::Tool {
                event: ToolItemEvent::Changes(changes.clone()),
            },
        ));
    }
    events.push(item(
        address,
        &tool.item_id,
        ItemEvent::Completed(finished_tool(
            tool.kind,
            ToolSnapshot {
                outcome,
                descriptor: Some(tool.descriptor.clone()),
                output: (!output.is_empty()).then_some(output),
                changes,
            },
        )),
    ));
    events
}

/// Remove the footer the CLI appends after a shell command changes directory.
///
/// Claude Code restores its working directory after every shell call and reports that in the
/// command's stderr. The line describes the CLI's own bookkeeping, not command output.
pub(in crate::thread_events) fn without_cwd_reset(mut output: String) -> String {
    match output.rsplit_once('\n') {
        Some((body, footer)) if footer.starts_with("Shell cwd was reset to ") => {
            output.truncate(body.len());
        }
        None if output.starts_with("Shell cwd was reset to ") => output.clear(),
        _ => {}
    }
    output
}

/// Convert a `Write` or `Edit` result into a unified diff.
fn file_changes(result: &ToolUseResult) -> ProviderChangeSet {
    use std::borrow::Cow;
    let (path, before, after) = match result {
        ToolUseResult::Write {
            file_path,
            original_file,
            content,
        } => (
            file_path.as_str(),
            original_file.as_deref(),
            Cow::Borrowed(content.as_str()),
        ),
        ToolUseResult::Edit {
            file_path,
            original_file,
            old_string,
            new_string,
            replace_all,
        } => {
            let updated = if *replace_all == Some(true) {
                original_file.replace(old_string, new_string)
            } else {
                original_file.replacen(old_string, new_string, 1)
            };
            (
                file_path.as_str(),
                Some(original_file.as_str()),
                Cow::Owned(updated),
            )
        }
        ToolUseResult::Agent { .. } | ToolUseResult::Other(_) => {
            return ProviderChangeSet::default();
        }
    };
    if path.is_empty() {
        return ProviderChangeSet::default();
    }
    let deadline = std::time::Instant::now() + std::time::Duration::from_millis(250);
    ProviderChangeSet::from(vec![file_change(path, before, &after, false, deadline)])
}

/// Map a CLI result to the Forge turn outcome.
pub(super) fn result_outcome(result: &ResultFrame) -> turn::TurnOutcome {
    use turn::{RetryDecision, TurnEndReason, TurnOutcome};
    let failed = |kind: ProviderErrorKind, retry: RetryDecision| TurnOutcome::Failed {
        error: ProviderOperationError::new(ProviderOperation::TurnStart, kind)
            .at_phase(ProviderPhase::ReadingResult, FailureDisposition::Unchanged),
        retry,
    };
    match result.subtype.as_str() {
        "success" if result.is_error => match result.api_error_status {
            Some(401 | 403) => failed(ProviderErrorKind::Authentication, RetryDecision::NotAllowed),
            Some(429) => failed(
                ProviderErrorKind::RateLimited,
                RetryDecision::Allowed { retry_after: None },
            ),
            Some(400 | 404) => failed(ProviderErrorKind::Rejected, RetryDecision::NotAllowed),
            Some(_) => failed(
                ProviderErrorKind::Runtime,
                RetryDecision::Allowed { retry_after: None },
            ),
            None => failed(ProviderErrorKind::Unknown, RetryDecision::NotAllowed),
        },
        "success" => TurnOutcome::Completed {
            stop_reason: match result.stop_reason.as_deref() {
                Some("max_tokens" | "model_context_window_exceeded") => TurnEndReason::TokenLimit,
                Some("refusal") => TurnEndReason::Refusal,
                _ if result.terminal_reason.as_deref() == Some("prompt_too_long") => {
                    TurnEndReason::TokenLimit
                }
                _ => TurnEndReason::Normal,
            },
        },
        "error_max_turns" | "error_max_budget_usd" => TurnOutcome::Completed {
            stop_reason: TurnEndReason::RequestLimit,
        },
        "error_during_execution" | "error_max_structured_output_retries" => failed(
            match result.terminal_reason.as_deref() {
                Some("prompt_too_long" | "blocking_limit") => ProviderErrorKind::ContextLimit,
                _ => ProviderErrorKind::Runtime,
            },
            RetryDecision::NotAllowed,
        ),
        _ if result.is_error => failed(ProviderErrorKind::Unknown, RetryDecision::NotAllowed),
        _ => TurnOutcome::Unknown,
    }
}

pub(in crate::thread_events) fn finished_tool(
    kind: ToolKind,
    snapshot: ToolSnapshot,
) -> FinishedItem {
    match kind {
        ToolKind::Command => FinishedItem::CommandExecution(snapshot),
        ToolKind::FileChange => FinishedItem::FileChange(snapshot),
        ToolKind::ToolCall => FinishedItem::ToolCall(snapshot),
    }
}

pub(in crate::thread_events) fn item(
    address: &TurnAddress,
    item_id: &ItemId,
    event: ItemEvent,
) -> AdapterActivity {
    AdapterActivity::Item {
        thread_id: address.thread_id.clone(),
        turn_id: address.turn_id.clone(),
        item_id: item_id.clone(),
        event,
    }
}
