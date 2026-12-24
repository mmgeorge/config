//! Update retained prose or append a first reply to a live exchange.
use forge_buffer::identity::{BlockId, TargetId};
use forge_buffer::width::WidthProfile;
use forge_exchange::Exchange;

use super::TranscriptEdits;
use crate::entry::EntryState;
use crate::entry_document::{EntryDocument, TranscriptChange};
use crate::error::{Context, Result};
use crate::message::RenderedTail;
use crate::streaming::StreamEdit;
use crate::Transcript;

/// Apply an append or start a stream. A changed layout needs a fresh entry.
pub(super) fn update_message<'a>(
    open: &mut Transcript,
    exchange: &'a Exchange,
    change: &forge_exchange::MessageChange,
    width: &WidthProfile,
    edits: &mut TranscriptEdits<'a, '_>,
) -> Result<bool> {
    let turn = exchange.turn_by_address(&change.turn).context("message turn is missing")?;
    let message = turn.provider_message(&change.item_id).context("message is missing")?;
    if !message.kind().is_assistant_prose() {
        return Ok(message.kind() != forge_exchange::turn::MessageKind::User);
    }
    let entry_id = exchange.id.as_str();
    let id = BlockId(format!("{}:content:{}", turn.id(), message.id()));
    let streaming = message.state() == forge_exchange::turn::MessageState::Streaming;
    if streaming
        && !change.layout_changed
        && let Some(offset) = change.append_from
        && let Some(edit) = edit_fragments(open, entry_id, &id, message.text(), Some(offset), width)?
    {
        edits.changed.push(edit);
        return Ok(true);
    }
    let has_stream = open.entry.get(entry_id).is_some_and(|entry| entry.streams.contains(&id));
    if !has_stream && !change.layout_changed && open.transcript.document.block(&id).is_some() {
        edit_message(open, entry_id, id, message, change.append_from, width, &mut edits.changed)?;
        return Ok(true);
    }
    let appended = if !has_stream && change.layout_changed {
        append_first_reply(open, exchange, &change.turn, &id.0, width)?
    } else {
        None
    };
    if streaming {
        edits.starts.push((entry_id.to_owned(), id, message.text()));
    }
    if let Some(changes) = appended {
        edits.changed.extend(changes);
        return Ok(true);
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
        && let Some((suffix, next_tail)) =
            tail.reparse(previous, message.text(), offset, width)?
    {
        let start_row = suffix.start_row;
        reparsed = crate::render::message_suffix_block(previous, suffix, width)?.map(
            |mut replacement| {
                replacement.message_tail = Some(next_tail);
                (replacement, start_row)
            },
        );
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
        let tail = replacement.message_tail.take()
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

fn append_first_reply(
    open: &mut Transcript,
    exchange: &Exchange,
    address: &forge_provider_api::TurnAddress,
    block_id: &str,
    width: &WidthProfile,
) -> Result<Option<Vec<TranscriptChange>>> {
    let entry_id = exchange.id.as_str();
    if exchange.turn.len() != 1 {
        return Ok(None);
    }
    let Some(turn) = exchange.turn.last().filter(|turn| {
        turn.provider() == address && turn.state() == forge_exchange::turn::TurnState::Running
    }) else {
        return Ok(None);
    };
    let Some(node) = exchange
        .node_list.iter()
        .next_back()
        .filter(|node| node.id() == block_id)
    else {
        return Ok(None);
    };
    if !crate::exchange_layout::streams_output(exchange) || !exchange.displays_node(node) {
        return Ok(None);
    }
    let Some(response) = exchange
        .message_for_node(node)
        .filter(|message| message.kind().is_assistant_prose() && message.has_visible_text)
    else {
        return Ok(None);
    };
    let role = crate::exchange_layout::output_role(exchange, node, response);
    let Some(entry) = open.entry.get_mut(entry_id) else {
        return Ok(None);
    };
    let Some(tail) = entry.response_tail.as_ref().filter(|tail| {
        tail.section_id == entry_id && tail.turn_id.as_deref() == Some(turn.id())
    }) else {
        return Ok(None);
    };
    let id = forge_buffer::identity::BlockId(node.id().to_owned());
    let settles_activity = entry
        .activity
        .exchange
        .get(entry_id)
        .is_some_and(|heading| heading.has_clock_sensitive_fold());
    let settlement = if settles_activity {
        let Some(settlement) =
            response_activity_to_settle(&open.transcript, entry, entry_id)?
        else {
            return Ok(None);
        };
        Some(settlement)
    } else {
        None
    };
    let rendered = crate::render::response_tail_block(
        &id,
        entry_id,
        response.text(),
        role,
        tail.order,
        width,
        &open.excerpts,
    )?;
    let mut changes = Vec::new();
    if let Some((thought, group)) = settlement {
        entry
            .activity
            .tool_group
            .get_mut(&group.id.0)
            .expect("checked tool group")
            .settle_current();
        entry
            .activity
            .exchange
            .get_mut(entry_id)
            .expect("checked activity heading")
            .settle_current_activity();
        changes.extend([thought, group].map(|block| TranscriptChange::Block {
            block: Box::new(block),
        }));
    }
    entry.response_tail = None;
    entry.activity_tail = None;
    if let Some(heading) = entry.activity.exchange.get_mut(entry_id) {
        heading.output = Some(block_id.to_owned());
        heading.next_order += 1;
    }
    let unsettled = open.unsettled_exchange.contains(&exchange.id);
    if unsettled && matches!(role, crate::render::MarkdownRole::Response) {
        entry.response.push(id.clone());
    }
    let mut block = rendered.block;
    if !unsettled {
        crate::message::settle(&mut block);
    }
    if let Some(tail) = rendered.message_tail {
        entry.streams.set_tail(id, Some(RenderedTail::capture(&block, width, tail)));
    }
    entry.target.extend(rendered.action.keys().cloned());
    entry.syntax.extend(rendered.syntax.keys().cloned());
    open.action.extend(rendered.action);
    open.syntax.extend(rendered.syntax);
    changes.push(TranscriptChange::AppendBlock {
        entry_id: entry_id.to_owned(),
        block: Box::new(block),
    });
    Ok(Some(changes))
}

/// Certify the single completed Tools branch whose current Thought closes when the answer starts.
fn response_activity_to_settle(
    transcript: &EntryDocument,
    entry: &EntryState,
    entry_id: &str,
) -> Result<
    Option<(
        forge_buffer::block::BufferBlock,
        forge_buffer::block::BufferBlock,
    )>,
> {
    use forge_buffer::{
        identity::BlockId,
        node::{NodeDisplay, NodeKind, NodeLifecycle},
    };

    if entry
        .activity_tail
        .as_ref()
        .is_none_or(|tail| tail.section_id != entry_id || tail.next_order != 1)
    {
        return Ok(None);
    }
    let document = &transcript.document;
    let summary = BlockId(format!("{entry_id}:summary"));
    let Some(position) = document.block_index(&summary) else {
        return Ok(None);
    };
    let Some(heading) = document.block(&summary) else {
        return Ok(None);
    };
    let Some(root) = heading
        .metadata
        .node
        .as_ref()
        .filter(|node| node.kind == NodeKind::Exchange && node.parent.is_none())
    else {
        return Ok(None);
    };
    let Some(activity_fold) = heading.metadata.fold.iter().find(|fold| fold.id == root.id) else {
        return Ok(None);
    };
    if !transcript.is_entry_tail(entry_id, &activity_fold.end.block)
        || document
            .block_index(&activity_fold.end.block)
            .is_none_or(|end| end <= position + 2)
    {
        return Ok(None);
    }
    let mut child = document.blocks(document.revision(), position + 1..position + 3)?;
    let Some(thought) = child.next().cloned() else {
        return Ok(None);
    };
    let Some(group) = child.next().cloned() else {
        return Ok(None);
    };
    let (mut thought, mut group) = (thought, group);
    let Some(thought_node) = thought.metadata.node.as_mut().filter(|node| {
        node.kind == NodeKind::Thought
            && node.parent.as_ref() == Some(&root.id)
            && node.lifecycle == NodeLifecycle::Live
    }) else {
        return Ok(None);
    };
    let Some(group_node) = group.metadata.node.as_mut().filter(|node| {
        node.kind == NodeKind::ToolGroup
            && node.parent.as_ref() == Some(&thought_node.id)
            && node.lifecycle == NodeLifecycle::Live
    }) else {
        return Ok(None);
    };
    if [&summary, &thought.id, &group.id]
        .into_iter()
        .any(|id| transcript.entry_for_block(id) != Some(entry_id))
        || entry
            .activity
            .tool_group
            .get(&group.id.0)
            .is_none_or(|group| !group.can_settle_current())
        || group
            .metadata
            .fold
            .iter()
            .all(|fold| fold.id != group_node.id || fold.end != activity_fold.end)
    {
        return Ok(None);
    }
    let Some(thought_fold) = thought
        .metadata
        .fold
        .iter_mut()
        .find(|fold| fold.id == thought_node.id && fold.end == activity_fold.end)
    else {
        return Ok(None);
    };
    thought_fold.closed = true;
    thought_node.default_display = NodeDisplay::Heading;
    thought_node.lifecycle = NodeLifecycle::Settled;
    thought_node.resolve(None);
    group_node.lifecycle = NodeLifecycle::Settled;
    Ok(Some((thought, group)))
}
