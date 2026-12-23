use std::collections::HashMap;

use crate::error::Result;
use forge_buffer::block::BufferBlock;
use forge_buffer::identity::{BlockId, TargetId};
use forge_buffer::width::{LayoutWidth, WidthProfile};
use forge_markdown::markdown::MarkdownLinkKind;

use super::{TimelineRenderer, TranscriptAction, TranscriptRenderer};
use forge_timeline::source_excerpt::MessageProjection;

pub(crate) use forge_transcript::message::MarkdownRole;

/// A rendered message and the resources associated with its block.
pub(in crate::session::presentation) struct ProjectedMessage {
    pub block: BufferBlock,
    pub action: HashMap<TargetId, TranscriptAction>,
    pub syntax: HashMap<TargetId, crate::session::presentation::syntax::MarkdownSyntax>,
    pub message_tail: Option<crate::session::presentation::message::MessageTail>,
}

/// Reuse the existing message's placement for a text-only update.
pub(in crate::session::presentation) fn message_block(
    previous: &BufferBlock,
    text: &str,
    user: bool,
    width: &WidthProfile,
    excerpts: &crate::session::presentation::source_excerpt::ExcerptCache,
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
pub(in crate::session::presentation) fn reproject_message(
    previous: &BufferBlock,
    text: &str,
    role: Option<MarkdownRole>,
    indent: usize,
    width: &WidthProfile,
    excerpts: &crate::session::presentation::source_excerpt::ExcerptCache,
) -> Result<ProjectedMessage> {
    Ok(excerpts
        .reproject(previous, text, role, indent, width)?
        .into())
}

impl From<MessageProjection> for ProjectedMessage {
    fn from(rendered: MessageProjection) -> Self {
        let mut action = HashMap::new();
        let mut syntax = HashMap::new();
        let (block, message_tail) = collect_resources(rendered, &mut action, &mut syntax);
        Self {
            block,
            action,
            syntax,
            message_tail,
        }
    }
}

/// Reuse the response prefix before the first paragraph affected by a source dependency.
pub(in crate::session::presentation) fn message_suffix_block(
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
pub(in crate::session::presentation) fn response_tail_block(
    id: &BlockId,
    section_id: &str,
    text: &str,
    role: MarkdownRole,
    order: usize,
    width: &WidthProfile,
    excerpts: &crate::session::presentation::source_excerpt::ExcerptCache,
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
    crate::session::presentation::layout::materialize(block)?;
    crate::session::presentation::message::prepare(block, width)?;
    Ok(projected)
}

/// Render one message independently of its surrounding entry.
pub(super) fn render_message(
    id: &BlockId,
    text: &str,
    role: Option<MarkdownRole>,
    indent: usize,
    width: &WidthProfile,
    excerpts: &crate::session::presentation::source_excerpt::ExcerptCache,
) -> Result<ProjectedMessage> {
    let content_width = LayoutWidth::from(width).inset(indent.saturating_sub(2));
    if let Some(role) = role {
        return Ok(excerpts
            .render(&id.0, text, role, content_width, 2, None)?
            .into());
    }
    Ok(ProjectedMessage {
        block: TranscriptRenderer::new(content_width)?.prompt(id.clone(), text)?,
        action: HashMap::new(),
        syntax: HashMap::new(),
        message_tail: None,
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
    syntax: &mut HashMap<TargetId, crate::session::presentation::syntax::MarkdownSyntax>,
) -> (
    BufferBlock,
    Option<crate::session::presentation::message::MessageTail>,
) {
    if let Some(job) = rendered.syntax {
        syntax.insert(job.target.clone(), job);
    }
    action.extend(markdown_actions(rendered.link, rendered.suggestion));
    (rendered.block, rendered.tail)
}

pub(in crate::session::presentation) fn markdown_actions(
    links: impl IntoIterator<Item = forge_markdown::markdown::MarkdownLink>,
    suggestions: impl IntoIterator<Item = forge_markdown::suggestion::RenderedSuggestion>,
) -> impl Iterator<Item = (TargetId, TranscriptAction)> {
    links
        .into_iter()
        .map(link_action)
        .chain(suggestions.into_iter().map(|suggestion| {
            (
                suggestion.target,
                TranscriptAction::Suggestion {
                    edit: suggestion.edit,
                },
            )
        }))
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
