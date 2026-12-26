//! Retain verified source context, captures and suggestion pages across message reflow.
use std::collections::HashMap;
use std::sync::{Arc, Mutex};
use std::time::Instant;
use std::{ops::Range, path::Path};

use crate::error::{Context, Result};
use crate::message::{MarkdownRole, MessageTail};
use forge_buffer::block::BufferBlock;
use forge_buffer::block::{
    BlockMetadata, Decoration, DiffGap, GapExpansion, Gutter, TargetRange, TextPosition, TextRange,
};
use forge_buffer::identity::{BlockId, TargetId};
use forge_buffer::text::BufferText;
use forge_buffer::width::{LayoutWidth, WidthProfile};
use forge_diff_view::blocks::{GapExtent, append_gap_row, append_syntax_row, line_number};
use forge_diff_view::code::{CodeCaptures, MarkdownCodeSource};
use forge_diff_view::view::suggestion::{self, Preview, SuggestionPages};
use forge_markdown::markdown::{LinkedCodeFence, MarkdownLink, MarkdownLinkKind, RenderedMarkdown};
use forge_markdown::markdown::{LinkedDiffFence, MarkdownCode, MarkdownCodeRow, MarkdownFormula};
use forge_markdown::suggestion::{RenderedSuggestion, SuggestionTarget};
use forge_syntax::source::{Representation, SourceVersion};
use forge_syntax::syntax::{HighlightedSource, ParseRequest, SourceAnalysis, SyntaxLanguage};
use forge_syntax::workers::WorkPriority;

/// Text selected from the owning exchange's comparison, or a local diagnostic.
pub type LinkedDiffMap = HashMap<LinkedDiffFence, std::result::Result<String, String>>;

/// Enrichment retained for each block in an open transcript.
#[derive(Default)]
pub struct ExcerptCache {
    /// Reuse captures across message settlement, role changes, and layout reflow.
    pub code: HashMap<MarkdownCodeSource, CodeCaptures>,
    message_by_fragment: HashMap<BlockId, BlockId>,
    fence: HashMap<BlockId, HashMap<LinkedCodeFence, Option<ExcerptContext>>>,
    gap_extent: HashMap<BlockId, HashMap<String, GapExtent>>,
    pub math: HashMap<BlockId, HashMap<String, String>>,
    pub linked_diff: HashMap<BlockId, LinkedDiffMap>,
    suggestion: HashMap<BlockId, Box<SuggestionSource>>,
}

impl ExcerptCache {
    /// Track the message that will replace a streaming fragment at settlement.
    pub(crate) fn register_fragment(&mut self, fragment: &BlockId, message: &BlockId) {
        if fragment != message {
            self.message_by_fragment
                .insert(fragment.clone(), message.clone());
        }
    }

    /// Retain the verified excerpt independently of its position in a Markdown fragment.
    pub fn remember(
        &mut self,
        block: &BlockId,
        mut fence: LinkedCodeFence,
        context: Option<ExcerptContext>,
    ) {
        let message = self.message_by_fragment.get(block).unwrap_or(block);
        fence.first_row = 0;
        self.fence
            .entry(message.clone())
            .or_default()
            .insert(fence, context);
    }

    /// Reveal source from one edge of a published excerpt gap and return its prior extent.
    pub fn expand_source_gap(
        &mut self,
        block: &BlockId,
        gap: &DiffGap,
        request: &GapExpansion,
    ) -> Result<Option<GapExtent>> {
        if !gap.id.starts_with("excerpt:") {
            return Ok(None);
        }
        let extent = self.gap_extent.entry(block.clone()).or_default();
        let prior = extent.get(&gap.id).copied().unwrap_or_default();
        let mut next = prior;
        next.expand(gap, request)?;
        extent.insert(gap.id.clone(), next);
        Ok(Some(prior))
    }

    /// Restore the revealed extent after a failed transcript replacement.
    pub(crate) fn restore_source_gap(&mut self, block: &BlockId, gap: &str, prior: GapExtent) {
        if let Some(extent) = self.gap_extent.get_mut(block) {
            if prior == GapExtent::default() {
                extent.remove(gap);
            } else {
                extent.insert(gap.to_owned(), prior);
            }
        }
    }
}

/// Captured source and the intervals shown around a verified excerpt.
pub struct ExcerptContext {
    source: SourceVersion,
    line_start: Vec<usize>,
    syntax: Option<HighlightedSource>,
    before: Vec<ExcerptPart>,
    after: Vec<ExcerptPart>,
}

enum ExcerptPart {
    Visible {
        rows: Range<usize>,
        end_column: Option<usize>,
    },
    Hidden(Range<usize>),
}

enum ContextRow {
    Line {
        source: usize,
        end_column: Option<usize>,
    },
    Gap(DiffGap),
}

impl ExcerptContext {
    fn rows(
        &self,
        parts: &[ExcerptPart],
        id: &str,
        expanded: Option<&HashMap<String, GapExtent>>,
    ) -> Vec<ContextRow> {
        let mut output = Vec::new();
        for (index, part) in parts.iter().enumerate() {
            match part {
                ExcerptPart::Visible { rows, end_column } => {
                    output.extend(rows.clone().map(|source| ContextRow::Line {
                        source,
                        end_column: if source + 1 == rows.end {
                            *end_column
                        } else {
                            None
                        },
                    }));
                }
                ExcerptPart::Hidden(rows) => {
                    let id = format!("{id}:{index}");
                    let extent = expanded
                        .and_then(|map| map.get(&id))
                        .copied()
                        .unwrap_or_default();
                    let start = rows.start + extent.down.min(rows.len());
                    let end = rows.end.saturating_sub(extent.up).max(start);
                    output.extend((rows.start..start).map(context_line));
                    if start < end {
                        output.push(ContextRow::Gap(DiffGap {
                            row: 0,
                            id,
                            remaining: end - start,
                            up: true,
                            down: true,
                        }));
                    }
                    output.extend((end..rows.end).map(context_line));
                }
            }
        }
        output
    }

    fn line(&self, row: usize) -> &str {
        let bytes = self.line_start[row]..self.line_start[row + 1];
        self.source.text()[bytes]
            .lines()
            .next()
            .expect("captured source row")
    }
}

fn context_line(source: usize) -> ContextRow {
    ContextRow::Line {
        source,
        end_column: None,
    }
}

/// Insert resolved source rows and gap controls while retaining unresolved fences for enrichment.
fn insert_excerpts(
    rendered: &mut RenderedMarkdown,
    cache: &ExcerptCache,
) -> crate::error::Result<()> {
    let block = &rendered.block.id;
    let message = cache.message_by_fragment.get(block).unwrap_or(block);
    let Some(resolved) = cache.fence.get(message) else {
        return Ok(());
    };
    let mut insertions = std::collections::BTreeMap::new();
    let mut authored = HashMap::new();
    let mut headers = std::collections::HashSet::new();
    let mut ordinal = 0;
    let expanded = cache.gap_extent.get(block);
    rendered.linked_fence.retain(|fence| {
        ordinal += 1;
        let mut key = fence.clone();
        key.first_row = 0;
        let Some(context) = resolved.get(&key) else {
            return true;
        };
        if let Some(context) = context {
            if let Some(header) = fence.first_row.checked_sub(1) {
                headers.insert(header);
            }
            let width = context.line_start.len().saturating_sub(1).to_string().len();
            let prefix = rendered
                .block
                .text
                .row(fence.first_row)
                .and_then(|row| row.strip_suffix(fence.text.lines().next().unwrap_or("")))
                .unwrap_or("")
                .to_owned();
            for (offset, line) in fence.text.lines().enumerate() {
                let row = fence.first_row + offset;
                if let Some(prefix) = rendered
                    .block
                    .text
                    .row(row)
                    .and_then(|text| text.strip_suffix(line))
                {
                    authored.insert(
                        row,
                        (
                            fence.path.clone(),
                            fence.source.start + offset,
                            prefix.len(),
                            width,
                        ),
                    );
                }
            }
            for (row, added, side) in [
                (fence.first_row, &context.before, "before"),
                (
                    fence.first_row + fence.source.len(),
                    &context.after,
                    "after",
                ),
            ] {
                if !added.is_empty() {
                    let rows = context.rows(added, &format!("excerpt:{ordinal}:{side}"), expanded);
                    insertions.insert(
                        row,
                        (fence.path.clone(), prefix.clone(), width, context, rows),
                    );
                }
            }
        }
        false
    });
    if insertions.is_empty() && authored.is_empty() {
        return Ok(());
    }
    let block = &mut rendered.block;
    let mut rows = Vec::new();
    let mut original_row = Vec::new();
    let mut targets = Vec::new();
    let mut presentation = BlockMetadata::default();
    let mut source_link = |row: usize, path: &str, source: usize, prefix: usize| {
        let destination = format!("{path}#L{}", source + 1);
        let target = TargetId(format!("{}:source:{row}:{destination}", block.id.0));
        targets.push(TargetRange {
            id: target.clone(),
            range: TextRange {
                start: TextPosition { row, column: 0 },
                end: TextPosition {
                    row: row + 1,
                    column: 0,
                },
            },
        });
        rendered.link.push(MarkdownLink {
            target,
            destination,
            kind: MarkdownLinkKind::SourceLine { prefix },
        });
    };
    for (index, text) in block.text.rows().map(Some).chain([None]).enumerate() {
        if let Some((path, prefix, width, context, additions)) = insertions.get(&index) {
            for addition in additions {
                let row = rows.len();
                match addition {
                    ContextRow::Gap(gap) => {
                        rows.push(prefix.clone());
                        let mut gap = gap.clone();
                        gap.row = row;
                        append_gap_row(&mut presentation, gap, *width, prefix.len())?;
                        // An enclosing code background can span the inserted gap.
                        presentation
                            .decoration
                            .last_mut()
                            .expect("gap background")
                            .priority += 1;
                    }
                    ContextRow::Line { source, end_column } => {
                        let line = context.line(*source);
                        let line = &line[..end_column.unwrap_or(line.len())];
                        rows.push(format!("{prefix}{line}"));
                        append_context_line(
                            &mut presentation,
                            context,
                            row,
                            *source,
                            line,
                            prefix.len(),
                            *width,
                        )?;
                        source_link(row, path, *source, prefix.len());
                    }
                }
            }
        }
        original_row.push(rows.len());
        let Some(text) = text else { break };
        if let Some((path, source, prefix, width)) = authored.get(&index) {
            source_link(rows.len(), path, *source, *prefix);
            append_line_number(&mut presentation, rows.len(), *prefix, *source, *width);
        }
        rows.push(text.to_owned());
    }
    let translate = |range: &mut TextRange| {
        range.start.row = original_row[range.start.row];
        range.end.row = original_row[range.end.row];
    };
    for gutter in &mut block.metadata.gutter {
        gutter.position.row = original_row[gutter.position.row];
    }
    for gap in &mut block.metadata.gaps {
        gap.row = original_row[gap.row];
    }
    for row in &mut block.metadata.preview_rows {
        *row = original_row[*row];
    }
    for fold in &mut block.metadata.fold {
        fold.start.row = original_row[fold.start.row];
        if fold.end.block == block.id {
            fold.end.position.row = original_row[fold.end.position.row];
        }
    }
    if let Some(preview) = &mut rendered.suggestion {
        preview.rows = original_row[preview.rows.start]..original_row[preview.rows.end];
    }
    for target in &mut block.metadata.target {
        let header = headers.contains(&target.range.start.row)
            && rendered.link.iter().any(|link| {
                link.target == target.id && matches!(link.kind, MarkdownLinkKind::CodeFence)
            });
        translate(&mut target.range);
        if header {
            target.range.end = TextPosition {
                row: target.range.start.row + 1,
                column: 0,
            };
        }
    }
    for span in &mut block.metadata.decoration {
        translate(&mut span.range);
    }
    for segment in &mut block.metadata.markdown_segment {
        translate(&mut segment.display);
    }
    for span in &mut block.metadata.visible_decoration {
        translate(&mut span.range);
    }
    for item in &mut rendered.source {
        item.output = original_row[item.output.start]..original_row[item.output.end];
    }
    for code in &mut rendered.code {
        for item in &mut code.row {
            item.position.row = original_row[item.position.row];
        }
    }
    // The specific context line wins over its enclosing fence's destination.
    targets.append(&mut block.metadata.target);
    block.metadata.target = targets;
    block.metadata.gutter.extend(presentation.gutter);
    block.metadata.decoration.extend(presentation.decoration);
    block
        .metadata
        .visible_decoration
        .extend(presentation.visible_decoration);
    block.metadata.gaps.extend(presentation.gaps);
    block.text = BufferText::from_rows(rows)?;
    Ok(())
}

fn append_context_line(
    metadata: &mut BlockMetadata,
    context: &ExcerptContext,
    row: usize,
    source: usize,
    text: &str,
    prefix: usize,
    width: usize,
) -> Result<()> {
    append_line_number(metadata, row, prefix, source, width);
    metadata.decoration.push(Decoration {
        range: TextRange {
            start: TextPosition { row, column: 0 },
            end: TextPosition {
                row: row + 1,
                column: 0,
            },
        },
        capture: "ForgeMarkdownCode".into(),
        priority: 90,
    });
    if let Some(syntax) = &context.syntax {
        let first = metadata.visible_decoration.len();
        append_syntax_row(metadata, syntax, source, row, text)?;
        for span in &mut metadata.visible_decoration[first..] {
            span.range.start.column += prefix;
            span.range.end.column += prefix;
            span.priority = span.priority.saturating_add(20);
        }
    }
    Ok(())
}

fn append_line_number(
    metadata: &mut BlockMetadata,
    row: usize,
    column: usize,
    source: usize,
    width: usize,
) {
    let mut chunk: Vec<_> = line_number(
        Some(source + 1),
        width,
        "ForgeContextLineNr",
        "ForgeMarkdownCode",
    )
    .into();
    chunk[1].text.push_str("  ");
    metadata.gutter.push(Gutter {
        placement: Default::default(),
        position: TextPosition { row, column },
        chunk,
        priority: 100,
    });
}

/// Load the source intervals around an excerpt and keep the verified source for later expansion.
pub async fn declaration_context(
    path: &Path,
    source: String,
    fence: &LinkedCodeFence,
    engine: &Arc<SourceAnalysis>,
    deadline: Instant,
) -> Result<Option<ExcerptContext>> {
    let source = SourceVersion::new(source.into_bytes(), Representation::Raw)?;
    let syntax = if let Some(language) = path.to_str().and_then(SyntaxLanguage::for_path) {
        Some(HighlightedSource::scoped(
            engine
                .parse(ParseRequest {
                    source: source.clone(),
                    language,
                    priority: WorkPriority::Visible,
                    deadline: Some(deadline),
                })
                .await?,
        ))
    } else {
        None
    };
    let source = match &syntax {
        Some(syntax) => syntax.source().clone(),
        None => source,
    };
    let mut line_start = vec![0];
    let mut end = 0;
    for line in source.text().split_inclusive('\n') {
        end += line.len();
        line_start.push(end);
    }
    let (before, after) = excerpt_parts(syntax.as_ref(), &fence.source);
    Ok(Some(ExcerptContext {
        source,
        line_start,
        syntax,
        before,
        after,
    }))
}

fn excerpt_parts(
    syntax: Option<&HighlightedSource>,
    excerpt: &Range<usize>,
) -> (Vec<ExcerptPart>, Vec<ExcerptPart>) {
    let scope = syntax.and_then(|syntax| {
        syntax
            .outline()
            .scope
            .iter()
            .filter(|scope| scope.extent.start <= excerpt.start && excerpt.end <= scope.extent.end)
            .min_by_key(|scope| scope.extent.len())
            .cloned()
    });
    let mut before = Vec::new();
    let mut after = Vec::new();
    if let Some(scope) = scope {
        let signature_end = scope.signature.end.min(excerpt.start);
        if scope.signature.start < signature_end {
            before.push(ExcerptPart::Visible {
                rows: scope.signature.start..signature_end,
                end_column: (signature_end == scope.signature.end)
                    .then_some(scope.signature_end_column),
            });
            if signature_end < excerpt.start {
                before.push(ExcerptPart::Hidden(signature_end..excerpt.start));
            }
        }
        if let Some(closing) = scope.closing.filter(|&row| row >= excerpt.end) {
            if excerpt.end < closing {
                after.push(ExcerptPart::Hidden(excerpt.end..closing));
            }
            after.push(ExcerptPart::Visible {
                rows: closing..closing + 1,
                end_column: None,
            });
        }
    }
    (before, after)
}

/// Retain literal fenced source and its exact rendered positions for stale-result checks.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct MarkdownSyntax {
    /// Recheck a suggestion only when the corresponding source snapshot changes.
    pub suggestion: Option<Arc<RenderedSuggestion>>,
    pub buffer: Option<Arc<str>>,
    pub applied: bool,
    pub refresh: u64,
    /// Authored byte position of this fragment in the owning message.
    pub origin: usize,
    pub target: TargetId,
    pub block: BlockId,
    pub text: BufferText,
    pub code: Arc<Vec<MarkdownCode>>,
    pub linked_fence: Arc<Vec<LinkedCodeFence>>,
    pub linked_diff: Arc<Vec<LinkedDiffFence>>,
    pub message: Option<Arc<str>>,
    pub math: Arc<Vec<MarkdownFormula>>,
    pub role: MarkdownRole,
    /// Original parent margin, including the transcript's reserved marker column.
    pub indent: usize,
    /// Effective layout width used to render the pending result.
    pub(crate) columns: usize,
}

/// The resources a single message contributes to an open transcript.
pub struct MessageBlock {
    pub block: BufferBlock,
    pub link: Vec<MarkdownLink>,
    pub syntax: Option<MarkdownSyntax>,
    pub tail: Option<MessageTail>,
    pub suggestion: Option<RenderedSuggestion>,
    /// Newly resolved comparison to install with the rendered block.
    pub suggestion_source: Option<Box<SuggestionSource>>,
}

impl MessageBlock {
    /// Relate a newly rendered fragment's source ranges to its full authored message.
    pub fn at_message_offset(mut self, offset: usize) -> Self {
        if let Some(job) = &mut self.syntax {
            job.origin = offset;
        }
        for segment in &mut self.block.metadata.markdown_segment {
            segment.source.start += offset;
            segment.source.end += offset;
            segment.cell = segment.cell.map(|cell| cell + offset);
        }
        self
    }
}

/// The captured source, validated comparison and loaded pages owned by a reply.
pub struct SuggestionSource {
    target: SuggestionTarget,
    extent: usize,
    pages: Mutex<Option<SuggestionPages>>,
    preview: Option<(Arc<RenderedSuggestion>, Preview)>,
}

impl SuggestionSource {
    fn new(target: SuggestionTarget) -> Self {
        Self {
            target,
            extent: 1,
            pages: Mutex::new(None),
            preview: None,
        }
    }

    fn render(&self, message: &mut RenderedMarkdown) -> Result<Option<Arc<RenderedSuggestion>>> {
        let retained = self.pages.lock().unwrap().clone();
        let pages = match (&self.preview, retained.as_ref()) {
            (Some((_, preview)), None) => preview.render(message, &self.target, self.extent)?,
            _ => suggestion::embed_preview(message, &self.target, retained.as_ref(), self.extent)?,
        };
        if let Some(pages) = pages
            && (self.extent > 1 || !message.block.metadata.section.is_empty())
        {
            *self.pages.lock().unwrap() = Some(pages);
        }
        Ok(self
            .preview
            .as_ref()
            .map(|(edit, _)| Arc::clone(edit))
            .or_else(|| message.suggestion.clone().map(Arc::new)))
    }
}

impl ExcerptCache {
    /// Reflow one message at the previous block's layout and node position.
    pub fn render_message(
        &self,
        previous: &BufferBlock,
        text: &str,
        role: Option<MarkdownRole>,
        indent: usize,
        width: &WidthProfile,
        suggestion_prompt: Option<&str>,
    ) -> Result<MessageBlock> {
        let content_width = LayoutWidth::from(width).inset(indent.saturating_sub(2));
        let mut rendered = if let Some(role) = role {
            self.render(
                &previous.id.0,
                text,
                role,
                content_width,
                2,
                suggestion_prompt,
            )?
        } else {
            let block = crate::blocks::prompt(previous.id.clone(), text)?;
            MessageBlock {
                block,
                link: Vec::new(),
                syntax: None,
                tail: None,
                suggestion: None,
                suggestion_source: None,
            }
        };
        crate::message::replace(previous, &mut rendered.block, width)?;
        Ok(rendered)
    }

    /// Install a validated comparison without retaining stale pages.
    pub fn preview_set(
        &mut self,
        block: BlockId,
        suggestion: Arc<RenderedSuggestion>,
        preview: Preview,
    ) {
        if let Some(source) = self.suggestion.get_mut(&block) {
            *source.pages.get_mut().unwrap() = None;
            source.preview = Some((suggestion, preview));
        }
    }

    /// Keep newly resolved sources and reuse validated pages for the same target.
    pub fn retain_suggestions(
        &mut self,
        sources: impl IntoIterator<Item = (BlockId, Box<SuggestionSource>)>,
    ) {
        for (block, source) in sources {
            if self
                .suggestion
                .get(&block)
                .is_none_or(|old| old.target != source.target)
            {
                self.suggestion.insert(block, source);
            }
        }
    }

    pub(crate) fn has_suggestion(&self, block: &BlockId) -> bool {
        self.suggestion.contains_key(block)
    }

    /// Release a comparison whose complete source is no longer visible.
    pub(crate) fn retire_suggestion(&mut self, block: &BlockId) {
        self.suggestion.remove(block);
    }

    /// Advance the retained preview and return the extent to restore if installation fails.
    pub(crate) fn advance_suggestion(&mut self, block: &BlockId, revision: u64) -> Result<usize> {
        let extent = usize::try_from(revision)?
            .checked_add(1)
            .context("suggestion extent overflow")?;
        let source = self
            .suggestion
            .get_mut(block)
            .context("missing suggestion source")?;
        Ok(std::mem::replace(&mut source.extent, extent))
    }

    pub(crate) fn restore_suggestion(&mut self, block: &BlockId, extent: usize) {
        if let Some(source) = self.suggestion.get_mut(block) {
            source.extent = extent;
            *source.pages.get_mut().unwrap() = None;
        }
    }

    /// Reuse the same suggestion pages and source enrichment during full and standalone renders.
    pub fn render(
        &self,
        id: &str,
        text: &str,
        role: MarkdownRole,
        mut width: LayoutWidth<'_>,
        indent: usize,
        suggestion_prompt: Option<&str>,
    ) -> Result<MessageBlock> {
        let comment = matches!(role, MarkdownRole::Comment);
        if comment {
            width = width.inset(2);
        }
        let block_id = BlockId(id.into());
        let math = self.math.get(&block_id);
        let mut rendered = crate::message::render(block_id, text, role, width, math)?;
        if role == MarkdownRole::Response {
            if let Some(resolved) = self.linked_diff.get(&rendered.block.id) {
                embed_comparisons(&mut rendered, resolved, width)?;
            }
        } else {
            rendered.linked_diff.clear();
        }
        let mut suggestion_source = None;
        let mut suggestion = None;
        if !rendered.suggestion_fence.is_empty() {
            let retained = self.suggestion.get(&rendered.block.id);
            if retained.is_none()
                && let Some(prompt) = suggestion_prompt
                && let Some(target) = SuggestionTarget::resolve(prompt, None)
            {
                suggestion_source = Some(Box::new(SuggestionSource::new(target)));
            }
            if let Some(source) = retained.or(suggestion_source.as_ref()) {
                suggestion = source.render(&mut rendered)?;
            }
        }
        insert_excerpts(&mut rendered, self)?;
        crate::message::assign_role(&mut rendered, id, role);
        let metadata = &mut rendered.block.metadata;
        metadata
            .decoration
            .sort_by_key(|span| (span.range.start, span.range.end, span.priority));
        let tail = if matches!(
            role,
            MarkdownRole::Response | MarkdownRole::Commentary | MarkdownRole::Message
        ) {
            MessageTail::from_rendered(
                text,
                !matches!(role, MarkdownRole::Message),
                rendered
                    .source_tail
                    .filter(|_| rendered.code.is_empty() && rendered.math.is_empty()),
            )
        } else {
            None
        };
        let mut pending = Vec::new();
        for code in rendered.code {
            let Some(source) = MarkdownCodeSource::capture(&code) else {
                continue;
            };
            if let Some(captures) = self.code.get(&source) {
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
        let paged = suggestion.is_some()
            || (rendered.suggestion.is_some() && !rendered.block.metadata.section.is_empty());
        let excerpt = rendered
            .block
            .metadata
            .gaps
            .iter()
            .any(|gap| gap.id.starts_with("excerpt:"));
        let syntax = if paged
            || excerpt
            || !rendered.linked_diff.is_empty()
            || !rendered.code.is_empty()
            || !rendered.linked_fence.is_empty()
            || !math.is_empty()
        {
            let target = TargetId(format!("{id}:markdown-syntax"));
            Some(MarkdownSyntax {
                suggestion,
                buffer: None,
                applied: false,
                refresh: 0,
                origin: 0,
                target,
                block: rendered.block.id.clone(),
                text: rendered.block.text.clone(),
                code: Arc::new(rendered.code),
                message: (paged
                    || excerpt
                    || !rendered.linked_fence.is_empty()
                    || !rendered.linked_diff.is_empty()
                    || !math.is_empty())
                .then(|| Arc::from(text)),
                linked_fence: Arc::new(rendered.linked_fence),
                linked_diff: Arc::new(rendered.linked_diff),
                math: Arc::new(math),
                role,
                indent,
                columns: width.columns(),
            })
        } else {
            None
        };
        Ok(MessageBlock {
            block: rendered.block,
            link: rendered.link,
            syntax,
            tail,
            suggestion: rendered.suggestion,
            suggestion_source,
        })
    }
}

/// Insert captured text as literal rows so repository contents cannot author Markdown.
fn embed_comparisons(
    rendered: &mut RenderedMarkdown,
    resolved: &LinkedDiffMap,
    width: LayoutWidth<'_>,
) -> Result<()> {
    let mut inserted = false;
    for fence in std::mem::take(&mut rendered.linked_diff).into_iter().rev() {
        let Some(result) = resolved.get(&fence) else {
            rendered.linked_diff.push(fence);
            continue;
        };
        let row = fence.row;
        let mut heading = format!("Linked diff · {}@", fence.path);
        if let Some(base) = &fence.base {
            heading.push_str(base);
            heading.push_str("..");
        }
        heading.push_str(&fence.head);
        if let Some(lines) = &fence.lines {
            heading.push_str(&format!("#L{}-L{}", lines.start + 1, lines.end));
        }
        let mut rows = vec![heading];
        match result {
            Ok(text) => rows.extend(text.lines().map(str::to_owned)),
            Err(reason) => rows.push(format!("Diff unavailable · {reason}")),
        }
        let language = SyntaxLanguage::for_path(&fence.path).map_or_else(
            || "diff".to_owned(),
            |language| format!("diff:{}", language.name()),
        );
        let code = MarkdownCode {
            language,
            row: rows
                .iter()
                .enumerate()
                .skip(1)
                .map(|(index, text)| MarkdownCodeRow {
                    position: TextPosition {
                        row: row + index,
                        column: 0,
                    },
                    text: text.clone(),
                })
                .collect(),
        };
        forge_markdown::suggestion::replace_rows(rendered, row..row + 1, rows)?;
        rendered.block.metadata.decoration.push(Decoration {
            range: TextRange {
                start: TextPosition { row, column: 0 },
                end: TextPosition {
                    row,
                    column: rendered
                        .block
                        .text
                        .row_byte_count(row)
                        .context("missing comparison heading")?,
                },
            },
            capture: "ForgeMarkdownCodeInfo".into(),
            priority: 110,
        });
        if result.is_ok() {
            forge_diff_view::view::illustration::embed(rendered, code)?;
        }
        inserted = true;
    }
    rendered.linked_diff.reverse();
    if inserted {
        rendered
            .code
            .sort_by_key(|code| code.row.first().map(|row| row.position.row));
        rendered.block.metadata.preview_rows = crate::blocks::signed_rows(rendered, width)?;
    }
    Ok(())
}
