use std::collections::HashMap;

use crate::error::{Context, Result};
use forge_buffer::block::{BufferBlock, ContentLayout};
use forge_buffer::identity::{BlockId, TargetId};
use forge_buffer::width::{LayoutWidth, WidthProfile};
use forge_markdown::markdown::MarkdownLinkKind;

use super::{TimelineRenderer, TranscriptAction, TranscriptRenderer};
use forge_session_view::source_excerpt::MessageProjection;

pub(crate) use forge_transcript::message::MarkdownRole;

/// A rendered message and the resources associated with its block.
pub(in crate::buffer) struct ProjectedMessage {
    pub block: BufferBlock,
    pub action: HashMap<TargetId, TranscriptAction>,
    pub syntax: HashMap<TargetId, crate::buffer::syntax::MarkdownSyntax>,
    pub message_tail: Option<crate::buffer::message::MessageTail>,
}

/// Reuse the existing message's placement for a text-only update.
pub(in crate::buffer) fn message_block(
    previous: &BufferBlock,
    text: &str,
    user: bool,
    width: &WidthProfile,
    excerpts: &crate::buffer::source_excerpt::ExcerptCache,
) -> Result<ProjectedMessage> {
    let role = (!user).then(|| {
        match previous
            .metadata
            .layout
            .as_ref()
            .and_then(|layout| layout.marker.as_ref())
        {
            Some(marker) if marker.capture == "ForgeHarnessResponse" => MarkdownRole::Response,
            Some(_) => MarkdownRole::Commentary,
            None => MarkdownRole::Message,
        }
    });
    let indent = previous
        .metadata
        .layout
        .as_ref()
        .map_or(2, |layout| layout.indent);
    reproject_message(previous, text, role, indent, width, excerpts)
}

/// Render a replacement at the existing node and repair its local fold endpoint.
pub(in crate::buffer) fn reproject_message(
    previous: &BufferBlock,
    text: &str,
    role: Option<MarkdownRole>,
    indent: usize,
    width: &WidthProfile,
    excerpts: &crate::buffer::source_excerpt::ExcerptCache,
) -> Result<ProjectedMessage> {
    let mut projected = render_message(&previous.id, text, role, indent, width, excerpts)?;
    let block = &mut projected.block;
    forge_transcript::message::replace(previous, block, width)?;
    Ok(projected)
}

/// Reuse the response prefix before the first paragraph affected by a source dependency.
pub(in crate::buffer) fn message_suffix_block(
    previous: &BufferBlock,
    replacement: forge_markdown::markdown::MarkdownSuffixReplacement,
    width: &WidthProfile,
) -> Result<Option<ProjectedMessage>> {
    let Some((next, links)) =
        forge_transcript::message::replace_suffix(previous, replacement, width)?
    else {
        return Ok(None);
    };
    let action = links.into_iter().map(link_action).collect();
    Ok(Some(ProjectedMessage {
        block: next,
        action,
        syntax: HashMap::new(),
        message_tail: None,
    }))
}

/// Render the first commentary or response in the exchange's vacant tail slot.
pub(in crate::buffer) fn response_tail_block(
    id: &BlockId,
    section_id: &str,
    text: &str,
    role: MarkdownRole,
    order: usize,
    width: &WidthProfile,
    excerpts: &crate::buffer::source_excerpt::ExcerptCache,
) -> Result<ProjectedMessage> {
    let mut projected = render_message(id, text, Some(role), 2, width, excerpts)?;
    let block = &mut projected.block;
    if matches!(role, MarkdownRole::Commentary) {
        super::mark_progress(block)?;
    }
    if let Some(node) = &mut block.metadata.node {
        node.order = order;
        block.metadata.content_node = Some(node.id.clone());
    }
    block.metadata.transcript_exchange = Some(section_id.to_owned());
    TranscriptRenderer::resolve_marker(block)?;
    crate::buffer::layout::materialize(block)?;
    crate::buffer::message::prepare(block, width)?;
    Ok(projected)
}

/// Render a new or reclassified leaf at its parent's content indent.
pub(in crate::buffer) fn activity_message_block(
    id: &BlockId,
    heading: &BufferBlock,
    message: &crate::turn::Message,
    order: usize,
    width: &WidthProfile,
    excerpts: &crate::buffer::source_excerpt::ExcerptCache,
) -> Result<ProjectedMessage> {
    let role = MarkdownRole::activity(message, true);
    let parent = heading
        .metadata
        .node
        .as_ref()
        .context("activity heading has no node")?;
    let indent = heading
        .metadata
        .layout
        .as_ref()
        .map_or(2, |layout| layout.indent)
        + 2;
    let mut projected = render_message(id, message.text(), Some(role), indent, width, excerpts)?;
    let block = &mut projected.block;
    let layout = block.metadata.layout.get_or_insert(ContentLayout {
        indent,
        marker: None,
        source_indent: 0,
    });
    layout.indent = indent;
    if let Some(node) = &mut block.metadata.node {
        node.parent = Some(parent.id.clone());
        node.order = order;
        block.metadata.content_node = Some(node.id.clone());
    }
    block
        .metadata
        .transcript_exchange
        .clone_from(&heading.metadata.transcript_exchange);
    TranscriptRenderer::resolve_marker(block)?;
    crate::buffer::layout::materialize(block)?;
    crate::buffer::message::prepare(block, width)?;
    Ok(projected)
}

/// Render one message independently of its surrounding entry.
pub(super) fn render_message(
    id: &BlockId,
    text: &str,
    role: Option<MarkdownRole>,
    indent: usize,
    width: &WidthProfile,
    excerpts: &crate::buffer::source_excerpt::ExcerptCache,
) -> Result<ProjectedMessage> {
    let content_width = LayoutWidth::from(width).inset(indent.saturating_sub(2));
    let mut action = HashMap::new();
    let mut syntax = HashMap::new();
    let (block, message_tail) = if let Some(role) = role {
        let rendered = excerpts.render(&id.0, text, role, content_width, 2, None)?;
        collect_resources(rendered, &mut action, &mut syntax)
    } else {
        (
            TranscriptRenderer::new(content_width)?.prompt(id.clone(), text)?,
            None,
        )
    };
    Ok(ProjectedMessage {
        message_tail,
        block,
        action,
        syntax,
    })
}

/// Attach one rendered message to its enclosing timeline.
pub(super) fn markdown_block(
    timeline: &mut TimelineRenderer<'_>,
    id: &str,
    text: &str,
    role: MarkdownRole,
) -> Result<BufferBlock> {
    let mut rendered = timeline.excerpts.render(
        id,
        text,
        role,
        timeline.content_width(),
        timeline.margin.0.get() + 2,
        timeline.suggestion_target.take(),
    )?;
    if let Some(target) = rendered.target.take() {
        timeline
            .suggestion
            .insert(rendered.block.id.clone(), target);
    }
    let (block, tail) = collect_resources(rendered, &mut timeline.action, &mut timeline.syntax);
    if let Some(tail) = tail {
        timeline.message_tail.insert(block.id.clone(), tail);
    }
    Ok(block)
}

/// Bind rendered links and edits to Harness actions and queue any unresolved syntax.
fn collect_resources(
    rendered: MessageProjection,
    action: &mut HashMap<TargetId, TranscriptAction>,
    syntax: &mut HashMap<TargetId, crate::buffer::syntax::MarkdownSyntax>,
) -> (BufferBlock, Option<crate::buffer::message::MessageTail>) {
    if let Some(job) = rendered.syntax {
        syntax.insert(job.target.clone(), job);
    }
    action.extend(rendered.link.into_iter().map(link_action));
    if let Some(suggestion) = rendered.suggestion {
        action.insert(
            suggestion.target,
            TranscriptAction::Suggestion {
                edit: suggestion.edit,
            },
        );
    }
    (rendered.block, rendered.tail)
}

/// Resolve link actions consistently across full and suffix-only Markdown renders.
fn link_action(link: forge_markdown::markdown::MarkdownLink) -> (TargetId, TranscriptAction) {
    let action = match link.kind {
        MarkdownLinkKind::SourceLine { prefix } => TranscriptAction::SourceLine {
            url: link.destination,
            prefix,
        },
        MarkdownLinkKind::Inline | MarkdownLinkKind::CodeFence => TranscriptAction::Url {
            url: link.destination,
            column: None,
        },
    };
    (link.target, action)
}
