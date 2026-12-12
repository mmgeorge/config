use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::time::Instant;

use forge_buffer::block::{BlockMetadata, Decoration, TargetRange, TextPosition, TextRange};
use forge_buffer::identity::{BlockId, TargetId};
use forge_buffer::markdown::{LinkedCodeFence, MarkdownLink, MarkdownLinkKind, RenderedMarkdown};
use forge_buffer::text::BufferText;
use forge_diff::source::{Representation, SourceVersion};
use forge_diff::syntax::{SourceAnalysis, SyntaxLanguage, ParseRequest};
use forge_diff::workers::WorkPriority;

/// Enrichment retained for each block in an open transcript.
#[derive(Default)]
pub(super) struct ExcerptCache {
    /// Reuse captures across message settlement, role changes, and layout reflow.
    pub(super) code: HashMap<super::syntax::MarkdownCodeSource, super::syntax::CodeCaptures>,
    fragment_owner: HashMap<BlockId, BlockId>,
    fence: HashMap<BlockId, HashMap<LinkedCodeFence, Option<ExcerptContext>>>,
    pub(super) math: HashMap<BlockId, HashMap<String, String>>,
    /// Suggestion targets for settled response blocks, resolved from the prompt
    /// of the exchange that owns each response.
    pub(super) suggestion_extent: HashMap<BlockId, usize>,
    pub(super) suggestion_stream: std::sync::Mutex<HashMap<BlockId, forge_diff::view::suggestion::SuggestionPages>>,
    pub(super) suggestion: HashMap<BlockId, Arc<forge_buffer::suggestion::SuggestionTarget>>,
}

impl ExcerptCache {
    /// Track the message that will replace a streaming fragment at settlement.
    pub(super) fn register_fragment(&mut self, fragment: &BlockId, message: &BlockId) {
        if fragment != message {
            self.fragment_owner.insert(fragment.clone(), message.clone());
        }
    }

    /// Retain the verified excerpt independently of its position in a Markdown fragment.
    pub(super) fn remember(
        &mut self,
        block: &BlockId,
        mut fence: LinkedCodeFence,
        context: Option<ExcerptContext>,
    ) {
        let owner = self.fragment_owner.get(block).unwrap_or(block);
        fence.first_row = 0;
        self.fence.entry(owner.clone()).or_default().insert(fence, context);
    }
}

#[derive(Default)]
pub(crate) struct ExcerptContext {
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
pub(super) fn project(rendered: &mut RenderedMarkdown, cache: &ExcerptCache) -> anyhow::Result<()> {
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

/// Obtain declaration boundaries and source captures for an exact workspace excerpt.
pub(super) async fn context(
    workspace: &Path,
    fence: &LinkedCodeFence,
    engine: &Arc<SourceAnalysis>,
    deadline: Instant,
) -> Option<ExcerptContext> {
    let path = workspace_source(workspace, &fence.path).await?;
    let source = tokio::fs::read_to_string(&path).await.ok()?;
    let lines: Vec<_> = source.lines().collect();
    let excerpt = lines.get(fence.source.clone())?;
    if !excerpt.iter().copied().eq(fence.text.lines()) {
        return None;
    }
    Some(
        declaration_context(&path, source, fence, engine, deadline)
            .await
            .unwrap_or_default(),
    )
}

/// Exact row navigation also works in files without a supported enclosing declaration.
async fn declaration_context(
    path: &Path,
    source: String,
    fence: &LinkedCodeFence,
    engine: &Arc<SourceAnalysis>,
    deadline: Instant,
) -> Option<ExcerptContext> {
    let language = SyntaxLanguage::for_path(path.to_str()?)?;
    let source = SourceVersion::new(source.into_bytes(), Representation::Raw).ok()?;
    let syntax = engine
        .analyze(ParseRequest {
            source,
            language,
            priority: WorkPriority::Visible,
            deadline: Some(deadline),
        })
        .await
        .ok()?;
    let outline = syntax.outline();
    let scope = outline
        .scope
        .iter()
        .filter(|scope| {
            scope.extent.start <= fence.source.start && fence.source.end <= scope.extent.end
        })
        .min_by_key(|scope| scope.extent.len())?;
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
    let source_row = |row: usize, text: &str| {
        let mut metadata = BlockMetadata::default();
        forge_diff::projection::append_syntax_row(&mut metadata, &syntax, row, 0, text).ok()?;
        for span in &mut metadata.visible_decoration {
            span.priority = span.priority.saturating_add(20);
        }
        Some(ContextRow {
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

    Some(ExcerptContext { before, after })
}

/// Resolve an encoded relative path to a regular file contained by the session workspace.
async fn workspace_source(workspace: &Path, path: &str) -> Option<PathBuf> {
    let mut decoded = Vec::with_capacity(path.len());
    let mut encoded = path.as_bytes().iter().copied();
    while let Some(byte) = encoded.next() {
        if byte == b'%' {
            let mut byte = [0];
            hex::decode_to_slice([encoded.next()?, encoded.next()?], &mut byte).ok()?;
            decoded.push(byte[0]);
        } else {
            decoded.push(byte);
        }
    }
    let relative = forge_git::RepositoryPath::new(decoded).ok()?;
    let relative = forge_git::resolve_argument(&relative).ok()?;
    let root = tokio::fs::canonicalize(workspace).await.ok()?;
    let file = tokio::fs::canonicalize(root.join(relative)).await.ok()?;
    (file.starts_with(&root) && tokio::fs::metadata(&file).await.ok()?.is_file()).then_some(file)
}
