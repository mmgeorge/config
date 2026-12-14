//! Project one live message as an immutable prefix and an editable Markdown tail.

use super::{BlockId, OpenSession, TargetId, TranscriptChange, WidthProfile};
use crate::buffer::message::TailEdit;
use crate::buffer::projection;
use crate::error::{Context, Result};
use forge_markdown::markdown::stream::{MarkdownStream, MarkdownUpdate};
use forge_session_view::streaming::{self, fragment};
use forge_transcript::message::MarkdownRole;
/// Keep prose-only responses on the existing paragraph and preview path.
/// A fence needs independent ownership so later prose can leave its captures intact.
pub(super) fn begin(
    open: &mut OpenSession,
    owner: &str,
    id: &BlockId,
    source: &str,
    width: &WidthProfile,
) -> Result<Option<TranscriptChange>> {
    if !source.contains("```") && !source.contains("~~~") {
        return Ok(None);
    }
    let Some(update) = MarkdownStream::default().update(source, 0) else {
        return Ok(None);
    };
    if !update.has_fence {
        return Ok(None);
    }
    replace(open, owner, id, source, update, width)
}

/// Preserve completed siblings and advance only the block receiving bytes.
pub(super) fn extend(
    open: &mut OpenSession,
    owner: &str,
    id: &BlockId,
    source: &str,
    append: &crate::exchange::MessageAppend,
    width: &WidthProfile,
) -> Result<Option<TranscriptChange>> {
    if source.get(append.offset..) != Some(append.text.as_str()) {
        return Ok(None);
    }
    let Some(entry) = open.view.entry.get_mut(owner) else {
        return Ok(None);
    };
    let Some(stream) = entry.streams.get_mut(id) else {
        if append.text.contains(['`', '~']) {
            return begin(open, owner, id, source, width);
        }
        return Ok(None);
    };
    let active = fragment(id, stream.start());
    let previous = open
        .view
        .transcript
        .document
        .block(&active)
        .context("missing Markdown tail")?;
    if let Some(next) = stream.append_prose(source, append.offset)
        && let Some(tail) = entry.message_tail.get_mut(&active)
        && let TailEdit::Replace(block) = tail.append_at(previous, append, stream.start(), width)?
    {
        *stream = next;
        return Ok(Some(TranscriptChange::Block { block }));
    }
    if let Some((next, block)) = stream.extend_code(source, append.offset, previous)? {
        *stream = next;
        return Ok(Some(TranscriptChange::Block {
            block: Box::new(block),
        }));
    }
    let Some(update) = stream.update(source, append.offset) else {
        return Ok(None);
    };
    replace(open, owner, id, source, update, width)
}

/// Replace the former tail and publish any newly sealed siblings in the same document edit.
fn replace(
    open: &mut OpenSession,
    owner: &str,
    id: &BlockId,
    source: &str,
    update: MarkdownUpdate,
    width: &WidthProfile,
) -> Result<Option<TranscriptChange>> {
    let mut actions = Vec::new();
    let mut syntax = Vec::new();
    let mut tail = None;
    let Some(change) = streaming::replace(
        &open.view.transcript,
        owner,
        id,
        source,
        &update,
        |base, text, indent, offset, last| {
            let part = base.id.clone();
            open.excerpts.register_fragment(&part, id);
            let mut rendered = projection::reproject_message(
                &base,
                text,
                Some(MarkdownRole::Message),
                indent,
                width,
                &open.excerpts,
            )
            .map_err(|error| {
                forge_session_view::SessionViewError::Callback(Box::new(error))
            })?;
            set_origin(&mut rendered, offset);
            if last {
                tail = rendered.message_tail.take().map(|tail| {
                    (
                        part,
                        projection::RenderedTail::capture(&rendered.block, width, tail),
                    )
                });
            }
            if !last || !update.stream.open_fence() {
                syntax.extend(rendered.syntax);
            }
            actions.extend(rendered.action);
            Ok(rendered.block)
        },
    )?
    else {
        return Ok(None);
    };
    let anchor = fragment(id, update.ranges[0].start);
    let previous = open
        .view
        .transcript
        .document
        .block(&anchor)
        .context("missing Markdown fragment")?;
    let entry = open
        .view
        .entry
        .get_mut(owner)
        .context("missing message owner")?;
    for target in &previous.metadata.target {
        entry.target.remove(&target.id);
        open.action.remove(&target.id);
    }
    let old = TargetId(format!("{}:markdown-syntax", anchor.0));
    entry.syntax.remove(&old);
    open.syntax.remove(&old);
    open.syntax_done.remove(&old);
    open.syntax_in_flight.remove(&old);
    entry.message_tail.remove(&anchor);
    if let Some((part, tail)) = tail {
        entry.message_tail.insert(part, tail);
    }
    for (target, action) in actions {
        entry.target.insert(target.clone());
        open.action.insert(target, action);
    }
    for (target, job) in syntax {
        entry.syntax.insert(target.clone());
        open.syntax.insert(target, job);
    }
    entry.streams.insert(id.clone(), update.stream);
    Ok(Some(change))
}
/// Keep selection coordinates relative to the authored message after asynchronous layout.
pub(super) fn set_origin(rendered: &mut projection::ProjectedMessage, offset: usize) {
    for job in rendered.syntax.values_mut() {
        job.origin = offset;
    }
    for segment in &mut rendered.block.metadata.markdown_segment {
        segment.source.start += offset;
        segment.source.end += offset;
        segment.cell = segment.cell.map(|cell| cell + offset);
    }
}
