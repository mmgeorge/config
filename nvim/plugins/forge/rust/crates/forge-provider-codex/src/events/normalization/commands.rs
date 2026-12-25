//! Track native unified-exec processes across foreground and background work.

use super::{
    CodexNormalization, ItemPart, NativeItemKind, NativeItemLifetime, Result, item_event,
    invalid_event_warning, protocol_error,
};
use crate::events::decode::{NativeAddress, NativeItemData, NativeToolKind, first_identity};
use forge_provider_api::{
    AdapterActivity, ItemEvent, TextUpdate, ToolInputUpdate, ToolItemEvent, TurnAddress,
};

/// Distinguish native unified-exec yield evidence from exit and unsupported output shapes.
enum NativeExecReply<'a> {
    Yielded { process_id: &'a str },
    Exited,
    Unknown,
}

/// Capture background or exit evidence from native unified-exec replies.
pub(super) fn raw_response(
    state: &mut CodexNormalization,
    item_data: &NativeItemData<'_>,
    address: &TurnAddress,
    events: &mut Vec<AdapterActivity>,
) -> Result<()> {
    let raw = item_data;
    if matches!(
        raw.kind.text(),
        Some("function_call_output" | "custom_tool_call_output")
    ) {
        let Some(call) = raw.call_id.text().filter(|call| !call.is_empty()) else {
            events.push(invalid_event_warning(
                address,
                "Codex raw command output has no call ID. Skipped the output.",
            ));
            return Ok(());
        };
        if let Some(item) =
            state.items
                .get_mut(&(address.turn_id.clone(), call.to_owned(), ItemPart::Tool))
            && item.completed.is_none()
            && let NativeItemLifetime::UnifiedExec { process_id } = &item.lifetime
        {
            let Some(output) = raw.output.text() else {
                events.push(invalid_event_warning(
                    address,
                    "Codex raw command output has no text. Kept the command state.",
                ));
                return Ok(());
            };
            match native_exec_reply(output, address, events)? {
                NativeExecReply::Yielded {
                    process_id: reported_id,
                } => {
                    if process_id != reported_id {
                        return Err(protocol_error("command output process identity conflicts with its admitted process").into());
                    }
                    events.push(item.background(address));
                }
                NativeExecReply::Exited => item.lifetime = NativeItemLifetime::NativeExited,
                NativeExecReply::Unknown => {}
            }
        }
    }
    Ok(())
}

/// Capture native terminal input and background evidence for the exact command.
pub(super) fn terminal_input(
    state: &mut CodexNormalization,
    params: &NativeAddress<'_>,
    address: &TurnAddress,
    events: &mut Vec<AdapterActivity>,
) -> Result<()> {
    let native = first_identity([params.item_key, params.item_id]).ok_or_else(|| {
        protocol_error("terminal interaction omitted its native item identity")
    })?;
    let process = first_identity([params.process, params.process_id])
        .filter(|id| !id.is_empty())
        .ok_or_else(|| {
            protocol_error("terminal interaction omitted its process identity")
        })?;
    let stdin = params
        .stdin
        .text()
        .ok_or_else(|| protocol_error("terminal interaction omitted its stdin payload"))?;
    let item = state
        .items
        .get_mut(&(address.turn_id.clone(), native, ItemPart::Tool))
        .ok_or_else(|| {
            protocol_error("terminal interaction references an unadmitted command")
        })?;
    if item.has_synthetic_finish()
        && matches!(item.kind, NativeItemKind::Tool(NativeToolKind::Command))
    {
        return Ok(());
    }
    if !matches!(item.kind, NativeItemKind::Tool(NativeToolKind::Command))
        || item.completed.is_some()
    {
        return Err(protocol_error(
            "terminal interaction targets a non-command or completed command",
        )
        .into());
    }
    if let NativeItemLifetime::UnifiedExec { process_id } = &item.lifetime
        && process_id != &process
    {
        return Err(protocol_error(
            "terminal interaction process identity conflicts with its admitted process",
        )
        .into());
    }
    // In pinned process_manager::write_stdin, empty stdin emits TerminalInteraction
    // only while its response retains process_id; nonempty stdin also emits on exit.
    if !stdin.is_empty() {
        events.push(item_event(
            address,
            &item.id,
            ItemEvent::Tool {
                event: ToolItemEvent::Input(ToolInputUpdate::Text(TextUpdate::Append(stdin.to_owned()))),
            },
        ));
    } else if item.lifetime != NativeItemLifetime::Background {
        events.push(item.background(address));
    }
    Ok(())
}

/// Parse only the pinned native generated header, never command output after its Output delimiter.
fn native_exec_reply<'a>(
    output: &'a str,
    address: &TurnAddress,
    events: &mut Vec<AdapterActivity>,
) -> Result<NativeExecReply<'a>> {
    let Some((header, _)) = output.split_once("\nOutput:\n") else {
        return Ok(NativeExecReply::Unknown);
    };
    let mut lines = header.lines().peekable();
    if lines
        .peek()
        .is_some_and(|line| line.starts_with("Chunk ID: "))
    {
        lines.next();
    }
    let Some(wall_time) = lines
        .next()
        .and_then(|line| line.strip_prefix("Wall time: "))
        .and_then(|value| value.strip_suffix(" seconds"))
    else {
        return Ok(NativeExecReply::Unknown);
    };
    if !wall_time
        .parse::<f64>()
        .is_ok_and(|value| value.is_finite() && value >= 0.0)
    {
        return Ok(NativeExecReply::Unknown);
    }
    let mut process = None;
    let mut exited = false;
    for line in lines {
        if let Some(id) = line.strip_prefix("Process running with session ID ") {
            if id.is_empty()
                || !id.bytes().all(|byte| byte.is_ascii_digit())
                || process.replace(id).is_some()
            {
                return Err(protocol_error(
                    "unified exec output contains duplicate or malformed process identity",
                )
                .into());
            }
        } else if let Some(code) = line.strip_prefix("Process exited with code ") {
            if exited || code.parse::<i32>().is_err() {
                return Err(protocol_error(
                    "unified exec output contains an invalid or duplicate exit status",
                )
                .into());
            }
            exited = true;
        } else if let Some(count) = line.strip_prefix("Original token count: ") {
            if count.parse::<u64>().is_err() {
                events.push(invalid_event_warning(
                    address,
                    "Codex command output has an invalid original token count. Ignored the count.",
                ));
            }
        } else {
            return Ok(NativeExecReply::Unknown);
        }
    }
    Ok(match process {
        Some(process_id) => NativeExecReply::Yielded { process_id },
        None if exited => NativeExecReply::Exited,
        None => NativeExecReply::Unknown,
    })
}
