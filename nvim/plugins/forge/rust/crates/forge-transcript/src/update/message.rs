//! Update displayed prose in a live exchange.
use forge_buffer::identity::{BlockId, TargetId};
use forge_buffer::width::WidthProfile;
use forge_exchange::Exchange;

use super::TranscriptEdits;
use crate::Transcript;
use crate::entry_document::TranscriptChange;
use crate::error::{Context, Result};
use crate::message::RenderedTail;
use crate::streaming::StreamEdit;

/// Apply an append to a displayed message. Report false when the caller must render the entry.
pub(super) fn update_message<'a>(
    open: &mut Transcript,
    exchange: &'a Exchange,
    change: &forge_exchange::MessageChange,
    width: &WidthProfile,
    edits: &mut TranscriptEdits<'a, '_>,
) -> Result<bool> {
    let turn = exchange
        .turn_by_address(&change.turn)
        .context("message turn is missing")?;
    let message = turn
        .provider_message(&change.item_id)
        .context("message is missing")?;
    if !message.kind().is_assistant_prose() {
        return Ok(message.kind() != forge_exchange::turn::MessageKind::User);
    }
    let entry_id = exchange.id.as_str();
    let id = BlockId(format!("{}:content:{}", turn.id(), message.id()));
    let streaming = message.state() == forge_exchange::turn::MessageState::Streaming;
    if streaming
        && !change.layout_changed
        && let Some(offset) = change.append_from
        && let Some(edit) =
            edit_fragments(open, entry_id, &id, message.text(), Some(offset), width)?
    {
        edits.changed.push(edit);
        return Ok(true);
    }
    let has_stream = open
        .entry
        .get(entry_id)
        .is_some_and(|entry| entry.streams.contains(&id));
    if !has_stream && !change.layout_changed && open.transcript.document.block(&id).is_some() {
        edit_message(
            open,
            entry_id,
            id,
            message,
            change.append_from,
            width,
            &mut edits.changed,
        )?;
        return Ok(true);
    }
    if streaming {
        edits.starts.push((entry_id.to_owned(), id, message.text()));
    }
    Ok(false)
}

/// Start or advance the displayed fragments and register any replacement resources.
pub(super) fn edit_fragments(
    open: &mut Transcript,
    entry_id: &str,
    id: &BlockId,
    source: &str,
    append_from: Option<usize>,
    width: &WidthProfile,
) -> Result<Option<TranscriptChange>> {
    let Some(entry) = open.entry.get_mut(entry_id) else {
        return Ok(None);
    };
    let edit = match append_from {
        Some(offset) => entry.streams.extend(
            &open.transcript,
            id,
            source,
            offset,
            width,
            &mut open.excerpts,
        )?,
        None => entry
            .streams
            .begin(&open.transcript, id, source, width, &mut open.excerpts)?,
    };
    let (change, retired, retired_syntax, links, suggestions, syntax) = match edit {
        None => return Ok(None),
        Some(StreamEdit::Block(change)) => return Ok(Some(change)),
        Some(StreamEdit::Fragments {
            change,
            retired,
            retired_syntax,
            links,
            suggestions,
            syntax,
        }) => (change, retired, retired_syntax, links, suggestions, syntax),
    };
    for target in retired {
        entry.target.remove(&target);
        open.action.remove(&target);
    }
    entry.syntax.remove(&retired_syntax);
    open.syntax.remove(&retired_syntax);
    open.highlight_state.remove(&retired_syntax);
    for (target, action) in crate::render::markdown_actions(links, suggestions) {
        entry.target.insert(target.clone());
        open.action.insert(target, action);
    }
    for job in syntax {
        let target = job.target.clone();
        entry.syntax.insert(target.clone());
        open.syntax.insert(target, job);
    }
    Ok(Some(change))
}

fn edit_message(
    open: &mut Transcript,
    entry_id: &str,
    block_id: BlockId,
    message: &forge_exchange::turn::Message,
    append_from: Option<usize>,
    width: &WidthProfile,
    changed: &mut Vec<TranscriptChange>,
) -> Result<()> {
    let previous = open
        .transcript
        .document
        .block(&block_id)
        .context("streamed message block is missing")?;
    if let Some(offset) = append_from
        && let Some(tail) = open
            .entry
            .get_mut(entry_id)
            .and_then(|entry| entry.streams.tail_mut(&block_id))
    {
        match tail.append(previous, message.text(), offset, width)? {
            crate::message::TailEdit::Replace(block) => {
                changed.push(TranscriptChange::Block { block });
                return Ok(());
            }
            crate::message::TailEdit::Unchanged => return Ok(()),
            crate::message::TailEdit::Reparse => {}
        }
    }
    let mut reparsed = None;
    if let Some(offset) = append_from
        && let Some(tail) = open
            .entry
            .get(entry_id)
            .and_then(|entry| entry.streams.tail(&block_id))
        && let Some((suffix, next_tail)) = tail.reparse(previous, message.text(), offset, width)?
    {
        let start_row = suffix.start_row;
        reparsed =
            crate::render::message_suffix_block(previous, suffix, width)?.map(|mut replacement| {
                replacement.message_tail = Some(next_tail);
                (replacement, start_row)
            });
    }
    let (mut replacement, retained_prefix) = if let Some(reparsed) = reparsed {
        reparsed
    } else {
        (
            crate::render::message_block(
                previous,
                message.text(),
                message.kind() == forge_exchange::turn::MessageKind::User,
                width,
                &open.excerpts,
            )?,
            0,
        )
    };
    if !open.unsettled_exchange.iter().any(|id| id == entry_id) {
        crate::message::settle(&mut replacement.block);
    }
    let previous_targets = previous
        .metadata
        .target
        .iter()
        .filter(|target| target.range.start.row >= retained_prefix)
        .map(|target| target.id.clone())
        .collect::<Vec<_>>();
    for target in &previous_targets {
        open.action.remove(target);
        open.highlight_state.remove(target);
    }
    let syntax_target = TargetId(format!("{}:markdown-syntax", block_id.0));
    open.syntax.remove(&syntax_target);
    open.highlight_state.remove(&syntax_target);
    if let Some(entry) = open.entry.get_mut(entry_id) {
        let tail = replacement
            .message_tail
            .take()
            .map(|tail| RenderedTail::capture(&replacement.block, width, tail));
        entry.streams.set_tail(block_id.clone(), tail);
        entry
            .target
            .retain(|target| !previous_targets.contains(target));
        entry.target.extend(replacement.action.keys().cloned());
        entry.syntax.retain(|target| target != &syntax_target);
        entry.syntax.extend(replacement.syntax.keys().cloned());
        entry.response.retain(|response| response != &block_id);
        if replacement
            .block
            .metadata
            .node
            .as_ref()
            .is_some_and(|node| {
                node.kind == forge_buffer::node::NodeKind::Message
                    && node.lifecycle == forge_buffer::node::NodeLifecycle::Live
            })
        {
            entry.response.push(replacement.block.id.clone());
        }
    }
    open.action.extend(replacement.action);
    open.syntax.extend(replacement.syntax);
    changed.push(TranscriptChange::Block {
        block: (replacement.block).into(),
    });
    Ok(())
}
