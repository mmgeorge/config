use crate::blocks;
use std::collections::HashMap;

use crate::error::Result;
use forge_buffer::block::BufferBlock;
use forge_buffer::identity::{BlockId, TargetId};
use forge_buffer::width::{LayoutWidth, WidthProfile};
use forge_markdown::markdown::MarkdownLinkKind;

use super::TranscriptAction;
use crate::source_excerpt::{ExcerptCache, MarkdownSyntax, MessageBlock, SuggestionSource};
use crate::message::MessageTail;
use crate::rows::mark_progress;

pub use crate::message::MarkdownRole;

/// A rendered message and the resources associated with its block.
pub struct RenderedMessage {
    pub block: BufferBlock,
    pub action: HashMap<TargetId, TranscriptAction>,
    pub syntax: HashMap<TargetId, MarkdownSyntax>,
    pub message_tail: Option<MessageTail>,
    pub(crate) suggestion_source: Option<Box<SuggestionSource>>,
}

/// Reuse the existing message's placement for a text-only update.
pub fn message_block(
    previous: &BufferBlock,
    text: &str,
    user: bool,
    width: &WidthProfile,
    excerpts: &ExcerptCache,
) -> Result<RenderedMessage> {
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
    replace_message_block(previous, text, role, indent, width, excerpts)
}

/// Render a replacement at the existing node and repair its local fold endpoint.
pub fn replace_message_block(
    previous: &BufferBlock,
    text: &str,
    role: Option<MarkdownRole>,
    indent: usize,
    width: &WidthProfile,
    excerpts: &ExcerptCache,
) -> Result<RenderedMessage> {
    Ok(excerpts
        .render_message(previous, text, role, indent, width, None)?
        .into())
}

impl From<MessageBlock> for RenderedMessage {
    fn from(mut rendered: MessageBlock) -> Self {
        let mut action = HashMap::new();
        let mut syntax = HashMap::new();
        let suggestion_source = rendered.suggestion_source.take();
        let (block, message_tail) = collect_resources(rendered, &mut action, &mut syntax);
        Self {
            block,
            action,
            syntax,
            message_tail,
            suggestion_source,
        }
    }
}

/// Reuse the response prefix before the first paragraph affected by a source dependency.
pub fn message_suffix_block(
    previous: &BufferBlock,
    replacement: forge_markdown::markdown::MarkdownSuffixReplacement,
    width: &WidthProfile,
) -> Result<Option<RenderedMessage>> {
    let Some((next, links)) =
        crate::message::replace_suffix(previous, replacement, width)?
    else {
        return Ok(None);
    };
    let action = links.into_iter().map(link_action).collect();
    Ok(Some(RenderedMessage {
        block: next,
        action,
        syntax: HashMap::new(),
        message_tail: None,
        suggestion_source: None,
    }))
}

/// Render the first commentary or response in the exchange's vacant tail slot.
pub fn response_tail_block(
    id: &BlockId,
    section_id: &str,
    text: &str,
    role: MarkdownRole,
    order: usize,
    width: &WidthProfile,
    excerpts: &ExcerptCache,
) -> Result<RenderedMessage> {
    let mut rendered = render_message(id, text, Some(role), 2, width, excerpts)?;
    let block = &mut rendered.block;
    if matches!(role, MarkdownRole::Commentary) {
        mark_progress(block)?;
    }
    if let Some(node) = &mut block.metadata.node {
        node.order = order;
        block.metadata.content_node = Some(node.id.clone());
    }
    block.metadata.transcript_exchange = Some(section_id.to_owned());
    crate::rows::finalize(block, width)?;
    Ok(rendered)
}

/// Render one message independently of its surrounding entry.
pub(super) fn render_message(
    id: &BlockId,
    text: &str,
    role: Option<MarkdownRole>,
    indent: usize,
    width: &WidthProfile,
    excerpts: &ExcerptCache,
) -> Result<RenderedMessage> {
    let content_width = LayoutWidth::from(width).inset(indent.saturating_sub(2));
    if let Some(role) = role {
        return Ok(excerpts
            .render(&id.0, text, role, content_width, 2, None)?
            .into());
    }
    Ok(RenderedMessage {
        block: blocks::prompt(id.clone(), text)?,
        action: HashMap::new(),
        syntax: HashMap::new(),
        message_tail: None,
        suggestion_source: None,
    })
}

/// Bind rendered links and edits to transcript actions and retain any unresolved syntax.
fn collect_resources(
    rendered: MessageBlock,
    action: &mut HashMap<TargetId, TranscriptAction>,
    syntax: &mut HashMap<TargetId, MarkdownSyntax>,
) -> (
    BufferBlock,
    Option<MessageTail>,
) {
    if let Some(job) = rendered.syntax {
        syntax.insert(job.target.clone(), job);
    }
    action.extend(markdown_actions(rendered.link, rendered.suggestion));
    (rendered.block, rendered.tail)
}

/// Bind Markdown links and suggestions to editor action targets.
pub fn markdown_actions(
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
