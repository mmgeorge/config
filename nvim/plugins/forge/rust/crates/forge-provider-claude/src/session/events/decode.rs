//! Convert streamed blocks, tool results, and compaction metadata into Forge activities.

use crate::session::{MessageItem, MessageUsage, OutputCount, ToolItem, TurnDecoder, TurnProgress};
use crate::tools::targets::{self, ToolKind};
use crate::transport::wire::content::{ToolInput, ToolResultBlock, ToolUseBlock, Usage};
use crate::transport::wire::stdout::{CompactMetadata, ResultFrame, StatusFrame, ToolUseResult};
use forge_provider_api::{
    AdapterActivity, AgentMessageRole, AgentMessageStart, Compaction, CompactionState,
    FailureDisposition, InspectableArguments, ItemCompletion, ItemEvent, ItemId, ItemStart,
    MessageClassification, MessageItemEvent, ProviderChangeKind, ProviderChangeSet, ProviderError,
    ProviderFailure, ProviderFailureKind, ProviderFileChange, ProviderOperation, ProviderPhase,
    ReasoningKind, ReasoningStart, SanitizedMessage, ToolCompletion, ToolDescriptor, ToolItemEvent,
    ToolOutcome, TurnAddress, tool, turn,
};
use forge_provider_api::tool::{TextUpdate, ToolInputUpdate};
use forge_provider_runtime::error::{now_ms, provider_failure};

/// Append streamed text to its block's item, creating the item at its first nonempty delta.
pub(in crate::session) fn append_text(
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
        .map_err(|error| provider_failure(ProviderFailureKind::Protocol).with_source(error))?;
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

/// Reconcile streamed text with the authoritative text from the `assistant` frame.
pub(in crate::session) fn complete_text(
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
/// `Some(Commentary)` marks prose that preceded a tool call. `Some(Response)` runs when the turn
/// ends, completed or not: the last unclassified prose item is the answer and earlier ones are
/// commentary.
pub(in crate::session) fn classify_pending(
    decoder: &mut TurnDecoder,
    address: &TurnAddress,
    role: Option<AgentMessageRole>,
) -> Vec<AdapterActivity> {
    let Some(role) = role else {
        return Vec::new();
    };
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
pub(super) fn start_tool(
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
        .map_err(|error| provider_failure(ProviderFailureKind::Protocol).with_source(error))?;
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
                event: ToolItemEvent::Input(ToolInputUpdate::Text(TextUpdate::Append(input))),
            },
        ));
    }
    Ok(events)
}

/// Hold streamed input until the complete block supplies the authoritative tool call.
pub(super) fn remember_input(decoder: &mut TurnDecoder, message: String, index: u64, input: String) {
    if !input.is_empty() {
        decoder.partial_inputs.entry((message, index)).or_default().push(input);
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
    Some(item(address, &tool.item_id, ItemEvent::Tool {
        event: ToolItemEvent::Output(TextUpdate::Append(line)),
    }))
}

/// Complete a tool item from its `tool_result`, returning whether it changed the workspace.
pub(super) fn finish_tool(
    decoder: &mut TurnDecoder,
    address: &TurnAddress,
    turn_progress: TurnProgress,
    result: ToolResultBlock,
    tool_use_result: Option<&ToolUseResult>,
) -> (Vec<AdapterActivity>, bool) {
    let Some(tool) = decoder.tools.get_mut(&result.tool_use_id) else {
        return (Vec::new(), false);
    };
    if tool.finished {
        return (Vec::new(), false);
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
                kind: ProviderFailureKind::Unknown,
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
    let changed = !changes.is_empty();
    if changed {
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
        ItemEvent::Completed(tool_completion(
            tool.kind,
            ToolCompletion {
                outcome,
                descriptor: Some(tool.descriptor.clone()),
                output: (!output.is_empty()).then_some(output),
                changes,
            },
        )),
    ));
    (events, changed)
}

/// Remove the footer the CLI appends after a shell command changes directory.
///
/// Claude Code restores its working directory after every shell call and reports that in the
/// command's stderr. The line describes the CLI's own bookkeeping, not command output.
pub(in crate::session) fn without_cwd_reset(mut output: String) -> String {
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
        ToolUseResult::Agent { .. } | ToolUseResult::Other(_) => return ProviderChangeSet::default(),
    };
    if path.is_empty() {
        return ProviderChangeSet::default();
    }
    let kind = if before.is_none() {
        ProviderChangeKind::Add
    } else {
        ProviderChangeKind::Update
    };
    let deadline = std::time::Instant::now() + std::time::Duration::from_millis(250);
    let diff = similar::TextDiff::configure()
        .deadline(deadline)
        .diff_lines(before.unwrap_or_default(), after.as_ref())
        .unified_diff()
        .context_radius(3)
        .header(if before.is_none() { "/dev/null" } else { path }, path)
        .to_string();
    ProviderChangeSet::from(vec![ProviderFileChange {
        path: path.into(),
        move_path: None,
        kind,
        diff,
    }])
}

/// Apply a compaction `status` frame to a record, reporting whether the record changed.
pub(in crate::session) fn apply_compaction_status(
    compaction: &mut Compaction,
    status: &StatusFrame,
) -> bool {
    if let Some(metadata) = &status.compact_metadata {
        apply_compact_metadata(compaction, metadata);
        if let (Some(before), Some(after)) = (metadata.pre_tokens, metadata.post_tokens) {
            compaction.result.context_tokens_before = Some(before);
            compaction.result.context_tokens_after = Some(after);
        }
    }
    match (status.status.as_deref(), status.compact_result.as_deref()) {
        (_, Some("success")) if compaction.state == CompactionState::Running => {
            compaction.state = CompactionState::Completed;
            compaction.completed_at_ms = Some(now_ms());
            true
        }
        (_, Some(_)) if compaction.state == CompactionState::Running => {
            compaction.state = CompactionState::Failed;
            compaction.completed_at_ms = Some(now_ms());
            compaction.result.error = Some(
                ProviderFailure::new(
                    ProviderOperation::ThreadCompact,
                    ProviderFailureKind::Unknown,
                )
                .at_phase(ProviderPhase::Observation, FailureDisposition::Unchanged),
            );
            compaction.result.provider_explanation = status
                .compact_error
                .as_deref()
                .and_then(compaction_explanation);
            true
        }
        _ => status.status.as_deref() == Some("compacting") || status.compact_metadata.is_some(),
    }
}

/// Record a `compact_boundary`'s token accounting and trigger on a compaction.
pub(in crate::session) fn apply_compact_metadata(
    compaction: &mut Compaction,
    metadata: &CompactMetadata,
) {
    let result = &mut compaction.result;
    result.pre_compaction_tokens = metadata.pre_tokens;
    result.post_compaction_tokens = metadata.post_tokens;
    result.tokens_removed = metadata
        .pre_tokens
        .zip(metadata.post_tokens)
        .and_then(|(before, after)| before.checked_sub(after));
    compaction.manual = metadata.trigger.as_deref() != Some("auto");
}

/// Keep the CLI's words about a compaction as display text.
///
/// The transcript stores a local command's output inside `<local-command-stdout>` tags; only the
/// text between them is the CLI's answer.
pub(super) fn compaction_explanation(text: &str) -> Option<forge_provider_api::SanitizedMessage> {
    let text = text.trim();
    let text = text
        .strip_prefix("<local-command-stdout>")
        .and_then(|inner| inner.strip_suffix("</local-command-stdout>"))
        .unwrap_or(text);
    forge_provider_api::SanitizedMessage::new(text.trim()).ok()
}

/// Map a CLI result to the Forge turn outcome.
pub(super) fn result_outcome(result: &ResultFrame) -> turn::TurnOutcome {
    use turn::{RetryDecision, TurnCompletionReason, TurnOutcome};
    let failed = |kind: ProviderFailureKind, retry: RetryDecision| TurnOutcome::Failed {
        error: ProviderFailure::new(ProviderOperation::TurnStart, kind)
            .at_phase(ProviderPhase::Observation, FailureDisposition::Unchanged),
        retry,
    };
    match result.subtype.as_str() {
        "success" if result.is_error => match result.api_error_status {
            Some(401 | 403) => failed(
                ProviderFailureKind::Authentication,
                RetryDecision::NotAllowed,
            ),
            Some(429) => failed(
                ProviderFailureKind::RateLimited,
                RetryDecision::Allowed { retry_after: None },
            ),
            Some(400 | 404) => failed(ProviderFailureKind::Rejected, RetryDecision::NotAllowed),
            Some(_) => failed(
                ProviderFailureKind::Runtime,
                RetryDecision::Allowed { retry_after: None },
            ),
            None => failed(ProviderFailureKind::Unknown, RetryDecision::NotAllowed),
        },
        "success" => TurnOutcome::Completed {
            stop_reason: match result.stop_reason.as_deref() {
                Some("max_tokens" | "model_context_window_exceeded") => {
                    TurnCompletionReason::TokenLimit
                }
                Some("refusal") => TurnCompletionReason::Refusal,
                _ if result.terminal_reason.as_deref() == Some("prompt_too_long") => {
                    TurnCompletionReason::TokenLimit
                }
                _ => TurnCompletionReason::Normal,
            },
        },
        "error_max_turns" | "error_max_budget_usd" => TurnOutcome::Completed {
            stop_reason: TurnCompletionReason::RequestLimit,
        },
        "error_during_execution" | "error_max_structured_output_retries" => failed(
            match result.terminal_reason.as_deref() {
                Some("prompt_too_long" | "blocking_limit") => ProviderFailureKind::ContextLimit,
                _ => ProviderFailureKind::Runtime,
            },
            RetryDecision::NotAllowed,
        ),
        _ if result.is_error => failed(ProviderFailureKind::Unknown, RetryDecision::NotAllowed),
        _ => TurnOutcome::Unknown,
    }
}

pub(in crate::session) fn tool_completion(
    kind: ToolKind,
    completion: ToolCompletion,
) -> ItemCompletion {
    match kind {
        ToolKind::Command => ItemCompletion::CommandExecution(completion),
        ToolKind::FileChange => ItemCompletion::FileChange(completion),
        ToolKind::ToolCall => ItemCompletion::ToolCall(completion),
    }
}

pub(in crate::session) fn item(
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
