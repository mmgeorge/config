//! Retain verified source context, captures and suggestion pages across message reflow.
use std::collections::HashMap;
use std::path::Path;
use std::sync::Arc;
use std::time::Instant;

use crate::error::{Context, Result};
use forge_buffer::block::BufferBlock;
use forge_buffer::block::{BlockMetadata, Decoration, TargetRange, TextPosition, TextRange};
use forge_buffer::identity::{BlockId, TargetId};
use forge_buffer::text::BufferText;
use forge_buffer::width::LayoutWidth;
use forge_diff_view::code::{CodeCaptures, MarkdownCodeSource};
use forge_diff_view::view::suggestion::Preview;
use forge_markdown::markdown::{LinkedCodeFence, MarkdownLink, MarkdownLinkKind, RenderedMarkdown};
use forge_markdown::markdown::{LinkedDiffFence, MarkdownCode, MarkdownCodeRow, MarkdownFormula};
use forge_markdown::suggestion::{RenderedSuggestion, SuggestionTarget};
use forge_syntax::source::{Representation, SourceVersion};
use forge_syntax::syntax::{ParseRequest, SourceAnalysis, SyntaxLanguage};
use forge_syntax::workers::WorkPriority;
use forge_transcript::message::{MarkdownRole, MessageTail};

/// Text selected from the owning exchange's comparison, or a local diagnostic.
pub type LinkedDiffMap = HashMap<LinkedDiffFence, std::result::Result<String, String>>;

/// Enrichment retained for each block in an open transcript.
#[derive(Default)]
pub struct ExcerptCache {
    /// Reuse captures across message settlement, role changes, and layout reflow.
    pub code: HashMap<MarkdownCodeSource, CodeCaptures>,
    fragment_owner: HashMap<BlockId, BlockId>,
    fence: HashMap<BlockId, HashMap<LinkedCodeFence, Option<ExcerptContext>>>,
    failure: HashMap<BlockId, HashMap<LinkedCodeFence, Arc<dyn std::error::Error + Send + Sync>>>,
    pub math: HashMap<BlockId, HashMap<String, String>>,
    pub linked_diff: HashMap<BlockId, LinkedDiffMap>,
    /// Suggestion targets for settled response blocks, resolved from the prompt
    /// of the exchange that owns each response.
    suggestion_extent: HashMap<BlockId, usize>,
    suggestion_stream:
        std::sync::Mutex<HashMap<BlockId, forge_diff_view::view::suggestion::SuggestionPages>>,
    suggestion: HashMap<BlockId, Arc<forge_markdown::suggestion::SuggestionTarget>>,
    preview: HashMap<BlockId, (Arc<RenderedSuggestion>, Preview)>,
}

impl ExcerptCache {
    /// Track the message that will replace a streaming fragment at settlement.
    pub fn register_fragment(&mut self, fragment: &BlockId, message: &BlockId) {
        if fragment != message {
            self.fragment_owner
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
        let owner = self.fragment_owner.get(block).unwrap_or(block);
        fence.first_row = 0;
        self.fence
            .entry(owner.clone())
            .or_default()
            .insert(fence.clone(), context);
        if let Some(failures) = self.failure.get_mut(owner) {
            failures.remove(&fence);
        }
    }

    /// Retain a failed optional enrichment while the renderer uses its ordinary fallback.
    pub fn remember_failure(
        &mut self,
        block: &BlockId,
        mut fence: LinkedCodeFence,
        failure: impl std::error::Error + Send + Sync + 'static,
    ) {
        let owner = self.fragment_owner.get(block).unwrap_or(block);
        fence.first_row = 0;
        self.failure
            .entry(owner.clone())
            .or_default()
            .insert(fence, Arc::new(failure));
    }

    /// Inspect a retained error for optional excerpt enrichment.
    pub fn failure(
        &self,
        block: &BlockId,
        fence: &LinkedCodeFence,
    ) -> Option<&(dyn std::error::Error + Send + Sync + 'static)> {
        let owner = self.fragment_owner.get(block).unwrap_or(block);
        let mut fence = fence.clone();
        fence.first_row = 0;
        self.failure
            .get(owner)?
            .get(&fence)
            .map(|failure| failure.as_ref())
    }
}

#[derive(Default)]
pub struct ExcerptContext {
    before: Vec<ContextRow>,
    after: Vec<ContextRow>,
}

struct ContextRow {
    text: String,
    source: Option<usize>,
    decoration: Vec<Decoration>,
}

/// Insert resolved context before layout, so the fence's ordinary border, syntax and selection
/// cover the whole excerpt. Keep unresolved fences for the asynchronous syntax queue.
fn project(rendered: &mut RenderedMarkdown, cache: &ExcerptCache) -> crate::error::Result<()> {
    let block = &rendered.block.id;
    let owner = cache.fragment_owner.get(block).unwrap_or(block);
    let Some(resolved) = cache.fence.get(owner) else {
        return Ok(());
    };
    let mut insertions = std::collections::BTreeMap::new();
    let mut authored = HashMap::new();
    rendered.linked_fence.retain(|fence| {
        let mut key = fence.clone();
        key.first_row = 0;
        let Some(context) = resolved.get(&key) else {
            return true;
        };
        if let Some(context) = context {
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
                        ),
                    );
                }
            }
            for (row, added) in [
                (fence.first_row, &context.before),
                (fence.first_row + fence.source.len(), &context.after),
            ] {
                if !added.is_empty() {
                    insertions.insert(row, (fence.path.clone(), prefix.clone(), added));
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
    let mut background = Vec::new();
    let mut captures = Vec::new();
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
    for (index, text) in block.text.rows().enumerate() {
        if let Some((path, prefix, additions)) = insertions.get(&index) {
            for addition in *additions {
                let row = rows.len();
                rows.push(format!("{prefix}{}", addition.text));
                background.push(Decoration {
                    range: TextRange {
                        start: TextPosition { row, column: 0 },
                        end: TextPosition {
                            row: row + 1,
                            column: 0,
                        },
                    },
                    capture: "RenderMarkdownCode".into(),
                    priority: 90,
                });
                if let Some(source) = addition.source {
                    source_link(row, path, source, prefix.len());
                }
                for mut span in addition.decoration.iter().cloned() {
                    span.range.start.row = row;
                    span.range.end.row = row;
                    span.range.start.column += prefix.len();
                    span.range.end.column += prefix.len();
                    captures.push(span);
                }
            }
        }
        original_row.push(rows.len());
        if let Some((path, source, prefix)) = authored.get(&index) {
            source_link(rows.len(), path, *source, *prefix);
        }
        rows.push(text.to_owned());
    }
    original_row.push(rows.len());
    let translate = |range: &mut TextRange| {
        range.start.row = original_row[range.start.row];
        range.end.row = original_row[range.end.row];
    };
    for gutter in &mut block.metadata.gutter {
        gutter.position.row = original_row[gutter.position.row];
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
        translate(&mut target.range);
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
    block.metadata.decoration.extend(background);
    block.metadata.visible_decoration.extend(captures);
    block.text = BufferText::from_rows(rows)?;
    Ok(())
}

/// Exact row navigation also works in files without a supported enclosing declaration.
pub async fn declaration_context(
    path: &Path,
    source: String,
    fence: &LinkedCodeFence,
    engine: &Arc<SourceAnalysis>,
    deadline: Instant,
) -> Result<Option<ExcerptContext>> {
    let Some(path_text) = path.to_str() else {
        return Ok(None);
    };
    let Some(language) = SyntaxLanguage::for_path(path_text) else {
        return Ok(None);
    };
    let source = SourceVersion::new(source.into_bytes(), Representation::Raw)?;
    let syntax = forge_syntax::syntax::HighlightedSource::scoped(
        engine
            .parse(ParseRequest {
                source,
                language,
                priority: WorkPriority::Visible,
                deadline: Some(deadline),
            })
            .await?,
    );
    let outline = syntax.outline();
    let scope = outline
        .scope
        .iter()
        .filter(|scope| {
            scope.extent.start <= fence.source.start && fence.source.end <= scope.extent.end
        })
        .min_by_key(|scope| scope.extent.len());
    let Some(scope) = scope else {
        return Ok(None);
    };
    let lines: Vec<_> = syntax.source().text().lines().collect();
    let body_indent = fence
        .text
        .lines()
        .find(|line| !line.trim().is_empty())
        .unwrap_or("")
        .chars()
        .take_while(|indent| matches!(indent, ' ' | '\t'))
        .collect::<String>();
    let omitted = format!("{body_indent}...");
    let omission = || ContextRow {
        text: omitted.clone(),
        source: None,
        decoration: vec![Decoration {
            range: TextRange {
                start: TextPosition {
                    row: 0,
                    column: body_indent.len(),
                },
                end: TextPosition {
                    row: 0,
                    column: omitted.len(),
                },
            },
            capture: "Comment".into(),
            priority: 150,
        }],
    };
    let source_row = |row: usize, text: &str| -> Result<ContextRow> {
        let mut metadata = BlockMetadata::default();
        forge_diff_view::projection::append_syntax_row(&mut metadata, &syntax, row, 0, text)?;
        for span in &mut metadata.visible_decoration {
            span.priority = span.priority.saturating_add(20);
        }
        Ok(ContextRow {
            text: text.into(),
            source: Some(row),
            decoration: metadata.visible_decoration,
        })
    };

    let mut before = Vec::new();
    for (row, &line) in lines
        .iter()
        .enumerate()
        .take(scope.signature.end.min(fence.source.start))
        .skip(scope.signature.start)
    {
        let line = if row + 1 == scope.signature.end {
            &line[..scope.signature_end_column]
        } else {
            line
        };
        before.push(source_row(row, line)?);
    }
    if scope.signature.end < fence.source.start {
        before.push(omission());
    }

    let mut after = Vec::new();
    if fence.source.end < scope.closing.unwrap_or(scope.extent.end) {
        after.push(omission());
    }
    if let Some(closing) = scope.closing.filter(|closing| *closing >= fence.source.end) {
        after.push(source_row(closing, lines[closing])?);
    }

    Ok(Some(ExcerptContext { before, after }))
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
    /// Effective layout width used to project the pending result.
    pub columns: usize,
}

/// The resources a single message contributes to an open transcript.
pub struct MessageProjection {
    pub block: BufferBlock,
    pub link: Vec<MarkdownLink>,
    pub syntax: Option<MarkdownSyntax>,
    pub tail: Option<MessageTail>,
    pub suggestion: Option<RenderedSuggestion>,
    pub target: Option<Arc<SuggestionTarget>>,
}

impl ExcerptCache {
    /// Install a validated comparison without retaining stale pages.
    pub fn preview_set(&mut self, block: BlockId, suggestion: Arc<RenderedSuggestion>, preview: Preview) {
        self.suggestion_stream.lock().unwrap().remove(&block);
        self.preview.insert(block, (suggestion, preview));
    }

    pub fn retain_suggestions(
        &mut self,
        targets: impl IntoIterator<Item = (BlockId, Arc<SuggestionTarget>)>,
    ) {
        self.suggestion.extend(targets);
    }

    pub fn has_suggestion(&self, block: &BlockId) -> bool {
        self.suggestion.contains_key(block)
    }

    /// Advance the retained preview and return the extent to restore if installation fails.
    pub fn advance_suggestion(&mut self, block: &BlockId, revision: u64) -> Result<usize> {
        let extent = usize::try_from(revision)?
            .checked_add(1)
            .context("suggestion extent overflow")?;
        Ok(self
            .suggestion_extent
            .insert(block.clone(), extent)
            .unwrap_or(1))
    }

    pub fn restore_suggestion(&mut self, block: &BlockId, extent: usize) {
        self.suggestion_extent.insert(block.clone(), extent);
        self.suggestion_stream.lock().unwrap().remove(block);
    }

    /// Reuse the same suggestion pages and source enrichment during full and standalone renders.
    pub fn render(
        &self,
        id: &str,
        text: &str,
        role: MarkdownRole,
        mut width: LayoutWidth<'_>,
        indent: usize,
        target: Option<Arc<SuggestionTarget>>,
    ) -> Result<MessageProjection> {
        let comment = matches!(role, MarkdownRole::Comment);
        if comment {
            width = width.inset(2);
        }
        let block_id = BlockId(id.into());
        let math = self.math.get(&block_id);
        let mut rendered = forge_transcript::message::render(block_id, text, role, width, math)?;
        if role == MarkdownRole::Response {
            if let Some(resolved) = self.linked_diff.get(&rendered.block.id) {
                embed_comparisons(&mut rendered, resolved, width)?;
            }
        } else {
            rendered.linked_diff.clear();
        }
        let suggestion_target = target.or_else(|| self.suggestion.get(&rendered.block.id).cloned());
        let mut suggestion = None;
        if let Some(target) = &suggestion_target {
            let key = rendered.block.id.clone();
            let extent = self.suggestion_extent.get(&key).copied().unwrap_or(1);
            let retained = self.suggestion_stream.lock().unwrap().get(&key).cloned();
            let preview = self.preview.get(&key);
            let stream = match (preview, retained.as_ref()) {
                (Some((_, preview)), None) => preview.render(&mut rendered, target, extent)?,
                _ => forge_diff_view::view::suggestion::project(&mut rendered, target, retained.as_ref(), extent)?,
            };
            suggestion = preview.map(|(edit, _)| edit.clone())
                .or_else(|| rendered.suggestion.clone().map(Arc::new));
            if let Some(stream) = stream && (extent > 1 || !rendered.block.metadata.section.is_empty()) {
                self.suggestion_stream.lock().unwrap().insert(key, stream);
            }
        }
        project(&mut rendered, self)?;
        forge_transcript::message::assign_role(&mut rendered, id, role);
        let metadata = &mut rendered.block.metadata;
        metadata
            .decoration
            .sort_by_key(|span| (span.range.start, span.range.end, span.priority));
        let tail = if matches!(
            role,
            MarkdownRole::Response | MarkdownRole::Commentary | MarkdownRole::Message
        ) {
            MessageTail::record_projection(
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
        let paged = suggestion.is_some() || (rendered.suggestion.is_some() && !rendered.block.metadata.section.is_empty());
        let syntax = if paged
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
        Ok(MessageProjection {
            block: rendered.block,
            link: rendered.link,
            syntax,
            tail,
            suggestion: rendered.suggestion,
            target: suggestion_target,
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
            capture: "RenderMarkdownCodeInfo".into(),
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
        rendered.block.metadata.preview_rows =
            forge_transcript::message::signed_rows(rendered, width)?;
    }
    Ok(())
}
