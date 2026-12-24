use std::collections::HashMap;
use std::sync::Arc;

use forge_buffer::block::{BlockAnchor, BlockMetadata, BufferBlock, DeferredSection, TextPosition};
use forge_buffer::identity::{BlockId, FoldId};
use forge_buffer::node::{NodeDisplay, NodeKind};
use forge_buffer::text::BufferText;
use forge_buffer::width::WidthProfile;

use crate::entry_document::{TranscriptEntry, TranscriptSource};
use crate::error::{Context, Result};

use super::PAGE_BYTES;

/// Byte and row limits for an open fold.
#[derive(Clone, Copy)]
pub(super) struct PageQuota<Width = Arc<WidthProfile>> {
    /// Maximum bytes for the visible body.
    pub(super) bytes: usize,
    /// Maximum rows for the visible body.
    pub(super) rows: usize,
    /// Width for counting wrapped rows.
    pub(super) width: Option<Width>,
}

#[derive(Clone, Copy)]
struct SectionSource<'source> {
    blocks: &'source [&'source BufferBlock],
    revision: u64,
    intent: &'source HashMap<String, bool>,
    quota: &'source HashMap<String, PageQuota>,
    position: &'source HashMap<&'source BlockId, usize>,
}

impl<Width> PageQuota<Width> {
    /// Cap the page by bytes regardless of row count.
    pub(super) fn bytes(bytes: usize) -> Self {
        Self {
            bytes,
            rows: usize::MAX,
            width: None,
        }
    }
}

impl PageQuota {
    fn budget(&self) -> PageQuota<&WidthProfile> {
        PageQuota {
            bytes: self.bytes,
            rows: self.rows,
            width: self.width.as_deref(),
        }
    }
}

impl PageQuota<&WidthProfile> {
    fn consume(&mut self, blocks: &[BufferBlock]) -> Result<()> {
        for block in blocks {
            self.bytes = self.bytes.saturating_sub(block.text.byte_count());
            if let Some(width) = &self.width {
                for row in block.text.rows() {
                    let cells = width.cells(row, 0)?;
                    self.rows = self
                        .rows
                        .saturating_sub(cells.div_ceil(width.columns).max(1));
                }
            } else {
                self.rows = self.rows.saturating_sub(block.text.row_count());
            }
        }
        Ok(())
    }

    fn exhausted(&self) -> bool {
        self.bytes == 0 || self.rows == 0
    }
}

/// Render a collapsed preview.
pub fn preview(entry: TranscriptEntry) -> Result<TranscriptEntry> {
    preview_with_intent(entry, &HashMap::new())
}

/// Render a preview using the supplied fold choices.
pub fn preview_with_intent(
    entry: TranscriptEntry,
    intent: &HashMap<String, bool>,
) -> Result<TranscriptEntry> {
    render_entry(
        &TranscriptSource {
            id: &entry.id,
            block: entry.block.iter().collect(),
        },
        0,
        intent,
        &HashMap::new(),
    )
}

/// Render a saved section after its page was read from history.
pub fn saved_detail(
    entry: TranscriptEntry,
    intent: &HashMap<String, bool>,
) -> Result<TranscriptEntry> {
    let quota = intent
        .keys()
        .map(|id| (id.clone(), PageQuota::bytes(usize::MAX)))
        .collect();
    render_entry(
        &TranscriptSource {
            id: &entry.id,
            block: entry.block.iter().collect(),
        },
        0,
        intent,
        &quota,
    )
}

/// Render one entry using the view's expanded folds and page sizes.
pub(super) fn render_entry(
    entry: &TranscriptSource<'_>,
    revision: u64,
    intent: &HashMap<String, bool>,
    quota: &HashMap<String, PageQuota>,
) -> Result<TranscriptEntry> {
    Ok(TranscriptEntry {
        id: entry.id.to_owned(),
        block: render_blocks(&entry.block, revision, intent, quota)?,
    })
}

/// Render a branch or whole entry into visible blocks.
pub(super) fn render_blocks(
    blocks: &[&BufferBlock],
    revision: u64,
    intent: &HashMap<String, bool>,
    quota: &HashMap<String, PageQuota>,
) -> Result<Vec<BufferBlock>> {
    let position: HashMap<_, _> = blocks
        .iter()
        .enumerate()
        .map(|(index, block)| (&block.id, index))
        .collect();
    let mut output = Vec::new();
    render(
        SectionSource {
            blocks,
            revision,
            intent,
            quota,
            position: &position,
        },
        0,
        blocks.len(),
        &mut output,
        PageQuota::bytes(usize::MAX),
        false,
        None,
    )?;
    Ok(output)
}

fn render(
    context: SectionSource<'_>,
    mut cursor: usize,
    end: usize,
    output: &mut Vec<BufferBlock>,
    mut budget: PageQuota<&WidthProfile>,
    within_file: bool,
    parent_file: Option<&str>,
) -> Result<bool> {
    let SectionSource {
        blocks: source,
        revision,
        intent,
        quota,
        position,
    } = context;
    while cursor < end {
        if budget.exhausted() && source[cursor].text.row_count() > 0 {
            return Ok(true);
        }
        let source_block = source[cursor];
        if let Some(node) = &source_block.metadata.node
            && (node.kind == NodeKind::Message
                && (node.more || !source_block.metadata.fold.is_empty())
                || node.kind == NodeKind::Group
                    && source_block.metadata.fold.first().is_some_and(|fold| {
                        fold.heading_start.is_some() && fold.end.block == source_block.id
                    }))
        {
            let id = &node.id.0;
            let mut block = crate::message::preview(source_block, node, intent.get(id).copied())?;
            forge_buffer::region::apply_child_folds(&mut block, |child| intent.get(child).copied())?;
            let more = node.more
                && block
                    .metadata
                    .node
                    .as_ref()
                    .is_some_and(|node| node.display == NodeDisplay::Full);
            let boundary = more
                .then(|| deferred_body(source_block, &node.id, revision))
                .transpose()?;
            if more {
                let published = block
                    .metadata
                    .node
                    .as_mut()
                    .context("message lost its node")?;
                published.loaded_rows = block.text.row_count();
                published.loaded_bytes = block.text.byte_count();
                if let Some(fold) = block
                    .metadata
                    .fold
                    .iter_mut()
                    .find(|fold| fold.id == node.id)
                {
                    let boundary = boundary
                        .as_ref()
                        .expect("deferred message has a visible boundary");
                    fold.end = BlockAnchor {
                        block: boundary.id.clone(),
                        position: TextPosition {
                            row: boundary.text.row_count(),
                            column: 0,
                        },
                    };
                }
            }
            budget.consume(std::slice::from_ref(&block))?;
            output.push(block);
            output.extend(boundary);
            cursor += 1;
            continue;
        }
        let selected = source_block
            .metadata
            .fold
            .iter()
            .filter_map(|fold| {
                position
                    .get(&fold.end.block)
                    .copied()
                    .map(|last| (last + 1, fold))
            })
            .filter(|(last, _)| *last <= end && *last > cursor + 1)
            .max_by_key(|(last, _)| *last);
        if let Some((after, original)) = selected {
            let id = &original.id.0;
            let file = original.expand_children;
            let expanded = intent.get(id).copied().unwrap_or_else(|| {
                parent_file.is_some_and(|file| intent.get(file) == Some(&true)) || !original.closed
            });
            let heading = output.len();
            let mut block = source_block.clone();
            block.metadata.fold.clear();
            output.push(block);
            let mut remaining = budget;
            remaining.consume(&output[heading..])?;
            let child_budget = if within_file {
                remaining
            } else {
                quota.get(id).map(PageQuota::budget).unwrap_or_else(|| {
                    let mut budget = PageQuota::bytes(PAGE_BYTES);
                    if source_block
                        .metadata
                        .node
                        .as_ref()
                        .is_some_and(|node| node.kind == NodeKind::Tool)
                    {
                        budget.rows = 48;
                    }
                    budget
                })
            };
            let more = expanded
                && (render(
                    context,
                    cursor + 1,
                    after,
                    output,
                    child_budget,
                    within_file || file,
                    if file { Some(id.as_str()) } else { parent_file },
                )? || source_block
                    .metadata
                    .node
                    .as_ref()
                    .is_some_and(|node| node.more));
            let boundary = more && !within_file;
            if boundary {
                output.push(deferred_body(source_block, &original.id, revision)?);
            }
            let last = output[heading + 1..].last().unwrap_or(&output[heading]);
            let mut fold = original.clone();
            fold.end = BlockAnchor {
                block: last.id.clone(),
                position: TextPosition {
                    row: last.text.row_count(),
                    column: 0,
                },
            };
            fold.closed = !expanded;
            if !expanded && let Some(suffix) = fold.collapsed_suffix.take() {
                let mut row = output[heading]
                    .text
                    .rows()
                    .map(str::to_owned)
                    .collect::<Vec<_>>();
                row[fold.start.row].push_str(&suffix);
                output[heading].text = BufferText::from_rows(row)?;
            }
            if original.collapsed_suffix.is_some()
                || output[heading + 1..]
                    .iter()
                    .any(|block| block.text.row_count() > 0)
            {
                output[heading].metadata.fold.push(fold);
            }
            let loaded_rows = output[heading + 1..]
                .iter()
                .map(|block| block.text.row_count())
                .sum();
            let loaded_bytes = output[heading + 1..]
                .iter()
                .map(|block| block.text.byte_count())
                .sum();
            if let Some(node) = &mut output[heading].metadata.node {
                node.resolve(intent.get(id).copied());
                if expanded && node.display == NodeDisplay::Heading {
                    node.display = NodeDisplay::Full;
                }
                node.loaded_rows = loaded_rows;
                node.loaded_bytes = loaded_bytes;
                node.more = more;
                node.content_revision = revision;
            }
            output[heading].metadata.section.push(DeferredSection {
                id: original.id.clone(),
                revision,
                open: expanded,
                more: false,
            });
            if !within_file {
                budget.consume(&output[heading..heading + 1])?;
            } else {
                budget.consume(&output[heading..])?;
            }
            cursor = after;
            if more && within_file {
                return Ok(true);
            }
        } else {
            let block = prefix(source_block, &budget)?;
            let truncated = block.text != source_block.text;
            budget.consume(std::slice::from_ref(&block))?;
            output.push(block);
            if truncated {
                return Ok(true);
            }
            cursor += 1;
        }
    }
    Ok(false)
}

fn deferred_body(source: &BufferBlock, id: &FoldId, revision: u64) -> Result<BufferBlock> {
    Ok(BufferBlock {
        id: BlockId(format!("{}:deferred-body", id.0)),
        text: BufferText::from_rows(["  More content available"])?,
        metadata: BlockMetadata {
            transcript_exchange: source.metadata.transcript_exchange.clone(),
            content_node: Some(id.clone()),
            section: vec![DeferredSection {
                id: id.clone(),
                revision,
                open: true,
                more: true,
            }],
            ..Default::default()
        },
    })
}

fn prefix(source: &BufferBlock, budget: &PageQuota<&WidthProfile>) -> Result<BufferBlock> {
    if source.text.row_count() == 0 {
        return Ok(source.clone());
    }
    if budget.width.is_none()
        && source.text.byte_count() <= budget.bytes
        && source.text.row_count() <= budget.rows
    {
        return Ok(source.clone());
    }
    let mut rows = Vec::new();
    let mut remaining = budget.bytes;
    let mut remaining_rows = budget.rows;
    let mut last_column = 0;
    for row in source.text.rows() {
        if remaining == 0 || remaining_rows == 0 {
            break;
        }
        let mut end = row.len().min(remaining.saturating_sub(1));
        while !row.is_char_boundary(end) {
            end -= 1;
        }
        if let Some(width) = &budget.width {
            let cells = width.cells(&row[..end], 0)?;
            remaining_rows = remaining_rows.saturating_sub(cells.div_ceil(width.columns).max(1));
        } else {
            remaining_rows = remaining_rows.saturating_sub(1);
        }
        rows.push(&row[..end]);
        last_column = end;
        remaining = remaining.saturating_sub(end + 1);
        if end != row.len() {
            break;
        }
    }
    if rows.is_empty() {
        rows.push("");
    }
    let complete_row = source.text.row(rows.len() - 1) == rows.last().copied();
    if rows.len() == source.text.row_count() && complete_row {
        return Ok(source.clone());
    }
    let end = if complete_row {
        TextPosition {
            row: rows.len(),
            column: 0,
        }
    } else {
        TextPosition {
            row: rows.len() - 1,
            column: last_column,
        }
    };
    let metadata = &source.metadata;
    Ok(BufferBlock {
        id: source.id.clone(),
        text: BufferText::from_rows(&rows)?,
        metadata: BlockMetadata {
            import_row: metadata.import_row,
            type_row: metadata.type_row,
            markdown_segment: metadata
                .markdown_segment
                .iter()
                .filter_map(|item| item.clipped(Some(end)))
                .collect(),
            thought: metadata
                .thought
                .iter()
                .filter(|range| range.end <= end)
                .cloned()
                .collect(),
            prompt_input_id: metadata.prompt_input_id.clone(),
            prompt_preview: metadata.prompt_preview.clone(),
            preview_rows: Vec::new(),
            change_scope: metadata.change_scope.clone(),
            transcript_exchange: metadata.transcript_exchange.clone(),
            exchange_opened_at_ms: metadata.exchange_opened_at_ms,
            diff_question_anchor: metadata.diff_question_anchor.clone(),
            diff_question_file: metadata.diff_question_file.clone(),
            source_anchor: metadata.source_anchor.clone(),
            source_lines: metadata
                .source_lines
                .iter()
                .filter(|line| line.row < end.row)
                .cloned()
                .collect(),
            extraction_target: metadata.extraction_target.clone(),
            replacement_target: metadata.replacement_target.clone(),
            status: metadata
                .status
                .as_ref()
                .filter(|status| status.row < rows.len())
                .cloned(),
            node: metadata.node.clone(),
            content_node: metadata.content_node.clone(),
            section: metadata.section.clone(),
            collapse: metadata.collapse.clone(),
            layout: metadata.layout.clone(),
            marker_highlight: metadata.marker_highlight.clone(),
            markdown: metadata.markdown,
            target: metadata
                .target
                .iter()
                .filter(|item| item.range.end <= end)
                .cloned()
                .collect(),
            decoration: metadata
                .decoration
                .iter()
                .filter(|item| item.range.end <= end)
                .cloned()
                .collect(),
            visible_decoration: metadata
                .visible_decoration
                .iter()
                .filter(|item| item.range.end <= end)
                .cloned()
                .collect(),
            source_highlight: metadata
                .source_highlight
                .iter()
                .filter(|item| item.range.end <= end)
                .cloned()
                .collect(),
            conceal: metadata
                .conceal
                .iter()
                .filter(|item| item.range.end <= end)
                .cloned()
                .collect(),
            source_overlay: metadata
                .source_overlay
                .iter()
                .filter(|item| item.range.end <= end)
                .cloned()
                .collect(),
            editable_region: metadata
                .editable_region
                .iter()
                .filter(|item| item.range.end <= end)
                .cloned()
                .collect(),
            fold: metadata
                .fold
                .iter()
                .filter(|item| item.end.block == source.id && item.end.position <= end)
                .cloned()
                .collect(),
            gaps: metadata
                .gaps
                .iter()
                .filter(|gap| gap.row < rows.len())
                .cloned()
                .collect(),
            clocks: metadata
                .clocks
                .iter()
                .filter(|clock| {
                    clock.row < rows.len()
                        && TextPosition {
                            row: clock.row,
                            column: clock.column,
                        } <= end
                })
                .cloned()
                .collect(),
            gutter: metadata
                .gutter
                .iter()
                .filter(|item| item.position.row < rows.len() && item.position <= end)
                .cloned()
                .collect(),
        },
    })
}
