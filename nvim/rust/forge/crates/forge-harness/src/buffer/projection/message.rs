use std::collections::HashMap;
use std::sync::Arc;

use anyhow::{Context, Result};
use forge_buffer::block::{BufferBlock, ContentLayout, TextChunk, TextPosition, TextRange};
use forge_buffer::identity::{BlockId, FoldId, TargetId};
use forge_buffer::markdown::MarkdownLinkKind;
use forge_buffer::node::{NodeDisplay, NodeKind, NodeLifecycle, NodeState};
use forge_buffer::width::{LayoutWidth, WidthProfile};

use super::{HeadingDisplay, RenderMargin, TimelineRenderer, TranscriptAction, TranscriptRenderer};

/// Choose the Markdown treatment before measuring the prose.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum MarkdownRole {
    Response,
    Commentary,
    Message,
    Detail,
    Comment,
}

impl MarkdownRole {
    /// Keep provisional and ungrouped final prose plain until the exchange places it.
    pub(super) fn activity(message: &crate::turn::Message, grouped: bool) -> Self {
        if message.role().is_none()
            || (!grouped && message.delivery() == crate::turn::MessageDelivery::Final)
        {
            Self::Message
        } else {
            Self::Commentary
        }
    }
}

/// A rendered message and the resources associated with its block.
pub(in crate::buffer) struct ProjectedMessage {
    pub block: BufferBlock,
    pub action: HashMap<TargetId, TranscriptAction>,
    pub syntax: HashMap<TargetId, crate::buffer::syntax::MarkdownSyntax>,
    pub message_tail: Option<crate::buffer::message::MessageTail>,
}

/// A Markdown continuation certified against the last block published at this width.
pub(in crate::buffer) struct RenderedTail {
    id: BlockId,
    layout: Option<ContentLayout>,
    width: WidthProfile,
    text: forge_buffer::text::BufferText,
    tail: crate::buffer::message::MessageTail,
}

impl RenderedTail {
    /// Bind the source boundary to the materialized block, including its role marker.
    pub(in crate::buffer) fn capture(
        block: &BufferBlock,
        width: &WidthProfile,
        tail: crate::buffer::message::MessageTail,
    ) -> Self {
        Self {
            id: block.id.clone(),
            layout: block.metadata.layout.clone(),
            width: width.clone(),
            text: block.text.clone(),
            tail,
        }
    }

    /// Advance the prefix only after a matching append. A mismatch requires a full redraw.
    pub(in crate::buffer) fn append_at(
        &mut self,
        previous: &BufferBlock,
        append: &crate::exchange::MessageAppend,
        offset: usize,
        width: &WidthProfile,
    ) -> Result<crate::buffer::message::TailEdit> {
        use crate::buffer::message::TailEdit;
        if !self.matches(previous, width) {
            return Ok(TailEdit::Reparse);
        }
        let change = if offset == 0 {
            self.tail.append(previous, append, width)?
        } else {
            self.tail.append_at(previous, append, offset, width)?
        };
        if let TailEdit::Replace(block) = &change {
            self.text.clone_from(&block.text);
        }
        Ok(change)
    }

    /// Retain sealed Markdown rows while all display and source dependencies still match.
    pub(in crate::buffer) fn reparse(
        &self,
        previous: &BufferBlock,
        source: &str,
        append: &crate::exchange::MessageAppend,
        width: &WidthProfile,
    ) -> Result<Option<(ProjectedMessage, usize)>> {
        if !self.matches(previous, width) {
            return Ok(None);
        }
        let Some((suffix, next_tail)) = self.tail.resolve_source(previous, source, append, width)? else {
            return Ok(None);
        };
        let start_row = suffix.start_row;
        Ok(message_suffix_block(previous, suffix, width)?.map(|mut replacement| {
            replacement.message_tail = Some(next_tail);
            (replacement, start_row)
        }))
    }

    /// Check the visible predecessor independently of the timeline's source offset.
    fn matches(&self, previous: &BufferBlock, width: &WidthProfile) -> bool {
        self.id == previous.id && self.layout == previous.metadata.layout
            && self.width == *width && self.text == previous.text
    }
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
    block.metadata.layout = previous.metadata.layout.clone();
    if let Some(layout) = &mut block.metadata.layout {
        layout.source_indent = 0;
    }
    crate::buffer::layout::materialize(block)?;
    block.metadata.node = previous.metadata.node.clone();
    block
        .metadata
        .transcript_exchange
        .clone_from(&previous.metadata.transcript_exchange);
    block.metadata.content_node = previous.metadata.content_node.clone();
    if previous
        .metadata
        .node
        .as_ref()
        .is_some_and(|node| node.kind == NodeKind::Thought)
    {
        block.metadata.fold = previous.metadata.fold.clone();
        for fold in &mut block.metadata.fold {
            if fold.end.block == previous.id {
                fold.end.position = TextPosition {
                    row: block.text.row_count(),
                    column: 0,
                };
            }
        }
    }
    crate::buffer::message::prepare(block, width)?;
    Ok(projected)
}

/// Reuse the response prefix before the first paragraph affected by a source dependency.
pub(in crate::buffer) fn message_suffix_block(
    previous: &BufferBlock,
    replacement: forge_buffer::markdown::MarkdownSuffixReplacement,
    width: &WidthProfile,
) -> Result<Option<ProjectedMessage>> {
    let cut = TextPosition {
        row: replacement.start_row,
        column: 0,
    };
    let metadata = &previous.metadata;
    if cut.row >= previous.text.row_count()
        || !metadata.visible_decoration.is_empty()
        || !metadata.source_highlight.is_empty()
        || !metadata.source_overlay.is_empty()
        || !metadata.conceal.is_empty()
        || metadata
            .target
            .iter()
            .any(|target| target.range.start < cut && target.range.end > cut)
        || metadata
            .decoration
            .iter()
            .any(|span| span.range.start < cut && span.range.end > cut)
    {
        return Ok(None);
    }
    let suffix = replacement.suffix;
    let mut block = suffix.block;
    block.metadata.markdown = metadata.markdown;
    block.metadata.layout = metadata.layout.clone();
    if let Some(layout) = &mut block.metadata.layout {
        layout.source_indent = 0;
    }
    crate::buffer::layout::materialize(&mut block)?;
    let mut next = previous.clone();
    next.text = previous.text.replace_tail(cut.row, block.text)?;
    let shift = |range: &mut TextRange| {
        range.start.row += cut.row;
        range.end.row += cut.row;
    };
    next.metadata
        .target
        .retain(|target| target.range.end <= cut);
    next.metadata
        .target
        .extend(block.metadata.target.into_iter().map(|mut target| {
            shift(&mut target.range);
            target
        }));
    next.metadata
        .decoration
        .retain(|span| span.range.end <= cut);
    next.metadata
        .decoration
        .extend(block.metadata.decoration.into_iter().map(|mut span| {
            shift(&mut span.range);
            span
        }));
    next.metadata
        .decoration
        .sort_by_key(|span| (span.range.start, span.range.end, span.priority));
    next.metadata
        .markdown_segment
        .retain(|item| item.display.end <= cut);
    next.metadata
        .markdown_segment
        .extend(block.metadata.markdown_segment.into_iter().map(|mut item| {
            shift(&mut item.display);
            item
        }));
    crate::buffer::message::prepare(&mut next, width)?;
    let action = suffix.link.into_iter().map(link_action).collect();
    Ok(Some(ProjectedMessage {
        block: next,
        action,
        syntax: HashMap::new(),
        message_tail: None,
    }))
}

/// Render the first response directly in the exchange's tail slot.
pub(in crate::buffer) fn response_tail_block(
    id: &BlockId,
    section_id: &str,
    text: &str,
    order: usize,
    width: &WidthProfile,
    excerpts: &crate::buffer::source_excerpt::ExcerptCache,
) -> Result<ProjectedMessage> {
    let mut projected = render_message(id, text, Some(MarkdownRole::Response), 2, width, excerpts)?;
    let block = &mut projected.block;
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
    let mut display = crate::buffer::identity::DisplayRegistry::default();
    let mut renderer = TimelineRenderer {
        excerpts,
        workspace_error: None,
        display: display.project(id.0.clone()),
        width: content_width,
        margin: RenderMargin::default(),
        now_ms: 0,
        block: Vec::new(),
        prompt: Vec::new(),
        action: HashMap::new(),
        tool: HashMap::new(),
        tool_groups: HashMap::new(),
        exchange_headings: HashMap::new(),
        message_tail: HashMap::new(),
        response_tail: None,
        activity_tail: None,
        syntax: HashMap::new(),
        leading_separator: false,
        heading_display: HeadingDisplay::default(),
        expansion: &HashMap::new(),
        tool_limit: &HashMap::new(),
        suggestion_target: None,
        suggestion: HashMap::new(),
    };
    let block = if let Some(role) = role {
        markdown_block(&mut renderer, &id.0, text, role)?
    } else {
        TranscriptRenderer::new(renderer.content_width())?.prompt(id.clone(), text)?
    };
    Ok(ProjectedMessage {
        message_tail: renderer.message_tail.remove(&block.id),
        block,
        action: renderer.action,
        syntax: renderer.syntax,
    })
}

/// Resolve prose layout, source dependencies, navigation and append eligibility together.
pub(super) fn markdown_block(timeline: &mut TimelineRenderer<'_>, id: &str, text: &str, role: MarkdownRole) -> Result<BufferBlock> {
    let mut width = timeline.content_width();
    let comment = matches!(role, MarkdownRole::Comment);
    if comment {
        width = width.inset(2);
    }
    let block_id = BlockId(id.into());
    let math = timeline.excerpts.math.get(&block_id);
    let renderer = TranscriptRenderer::new(width)?.with_math(math);
    let mut rendered = match role {
        MarkdownRole::Response => renderer.response(block_id, text)?,
        MarkdownRole::Commentary => renderer.commentary(block_id, text)?,
        MarkdownRole::Message => {
            let mut rendered = renderer.render_markdown(block_id, text)?;
            rendered.block.metadata.markdown = true;
            rendered
        }
        MarkdownRole::Detail | MarkdownRole::Comment => match math {
            Some(math) => forge_buffer::markdown::MarkdownRenderer::render_with_math(
                block_id, text, width, math,
            )?,
            None => forge_buffer::markdown::MarkdownRenderer::render(block_id, text, width)?,
        },
    };
    let suggestion_target = timeline
        .suggestion_target
        .take()
        .or_else(|| timeline.excerpts.suggestion.get(&rendered.block.id).cloned());
    if let Some(target) = suggestion_target {
        let key = rendered.block.id.clone();
        let extent = timeline.excerpts.suggestion_extent.get(&key).copied().unwrap_or(1);
        let retained = timeline.excerpts.suggestion_stream.lock().unwrap().get(&key).cloned();
        if let Some(stream) = forge_diff::view::suggestion::project(
            &mut rendered, &target, retained.as_ref(), extent,
        )? && (extent > 1 || !rendered.block.metadata.section.is_empty()) {
            timeline.excerpts.suggestion_stream.lock().unwrap().insert(key, stream);
        }
        timeline.suggestion.insert(rendered.block.id.clone(), target);
    }
    crate::buffer::source_excerpt::project(&mut rendered, timeline.excerpts)?;
    let metadata = &mut rendered.block.metadata;
    metadata
        .decoration
        .sort_by_key(|span| (span.range.start, span.range.end, span.priority));
    if matches!(
        role,
        MarkdownRole::Response | MarkdownRole::Commentary | MarkdownRole::Message
    ) && let Some(tail) = crate::buffer::message::MessageTail::record_projection(
        text,
        !matches!(role, MarkdownRole::Message),
        rendered
            .source_tail
            .filter(|_| rendered.code.is_empty() && rendered.math.is_empty()),
    ) {
        timeline.message_tail.insert(rendered.block.id.clone(), tail);
    }
    if comment {
        rendered.block.metadata.layout = Some(ContentLayout {
            indent: 4,
            marker: Some(TextChunk {
                text: "◦".into(),
                capture: "Normal".into(),
            }),
            source_indent: 0,
        });
    }
    let mut pending = Vec::new();
    for code in rendered.code {
        let Some(source) = crate::buffer::syntax::MarkdownCodeSource::capture(&code) else {
            continue;
        };
        if let Some(captures) = timeline.excerpts.code.get(&source) {
            captures.apply(&mut rendered.block.metadata, &code);
        } else {
            pending.push(code);
        }
    }
    rendered.code = pending;
    let math: Vec<_> = rendered
        .math
        .into_iter()
        .filter(|formula| math.is_none_or(|output| !output.contains_key(&formula.expression)))
        .collect();
    let paged = rendered.suggestion.is_some() && !rendered.block.metadata.section.is_empty();
    if paged || !rendered.code.is_empty() || !rendered.linked_fence.is_empty() || !math.is_empty() {
        let target = TargetId(format!("{id}:markdown-syntax"));
        timeline.syntax.insert(
            target.clone(),
            crate::buffer::syntax::MarkdownSyntax {
                origin: 0,
                target,
                block: rendered.block.id.clone(),
                text: rendered.block.text.clone(),
                code: Arc::new(rendered.code),
                message: (paged || !rendered.linked_fence.is_empty() || !math.is_empty())
                    .then(|| Arc::from(text)),
                linked_fence: Arc::new(rendered.linked_fence),
                math: Arc::new(math),
                role,
                indent: timeline.margin.0.get() + 2,
                columns: width.columns(),
            },
        );
    }
    let mut node = NodeState::new(
        FoldId(id.into()),
        if matches!(role, MarkdownRole::Commentary) {
            NodeKind::Thought
        } else {
            NodeKind::Message
        },
        NodeDisplay::Full,
    );
    if matches!(role, MarkdownRole::Response) {
        node.lifecycle = NodeLifecycle::Live;
    }
    rendered.block.metadata.node = Some(node);
    timeline.action.extend(rendered.link.into_iter().map(link_action));
    if let Some(suggestion) = rendered.suggestion {
        timeline.action.insert(
            suggestion.target,
            TranscriptAction::Suggestion {
                edit: suggestion.edit,
            },
        );
    }
    Ok(rendered.block)
}

/// Resolve link actions consistently across full and suffix-only Markdown renders.
fn link_action(link: forge_buffer::markdown::MarkdownLink) -> (TargetId, TranscriptAction) {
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
