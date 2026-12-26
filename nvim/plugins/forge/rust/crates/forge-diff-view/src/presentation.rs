pub mod file_review;
pub mod patch_syntax;

use forge_buffer::ContractError;
use forge_buffer::block::{
    BlockAnchor, BlockMetadata, BufferBlock, ContentLayout, Decoration, FoldRange, TextChunk,
    TextPosition, TextRange,
};
use forge_buffer::identity::{BlockId, FoldId};
use forge_buffer::text::BufferText;

use crate::file_header::FileChange;
use forge_diff::patch::PatchHunk;
use forge_diff::{DisplayHunk, DisplayRow, RowKind};

use forge_syntax::syntax::HighlightedSource;

/// Reference highlighting for a commit in Status or a pull request header.
#[derive(Clone, Copy)]
pub enum CommitRole {
    /// Local branch or pull request source branch.
    Head,
    /// Fetch or push tracking reference.
    Remote,
}

/// Authored commit data for one reference row, independent of the navigation target.
pub struct CommitSummary<'source> {
    /// Full object ID retained by the caller for navigation.
    pub oid: &'source str,
    /// Display name of the local, remote or pull request branch.
    pub reference: &'source str,
    /// First line of the commit message.
    pub subject: &'source str,
    /// Role of the reference in its surrounding document.
    pub role: CommitRole,
}

impl CommitSummary<'_> {
    /// Render the Status summary with extra spaces after the reference to align adjacent rows.
    /// Keep the existing 100-character preview and clip at a UTF-8 boundary.
    pub fn chunks(&self, padding: usize) -> Vec<TextChunk> {
        let reference_capture = match self.role {
            CommitRole::Head => "ForgeStatusBranch",
            CommitRole::Remote => "ForgeStatusRemote",
        };
        let short = self.oid.get(..7).unwrap_or(self.oid);
        let spacing = " ".repeat(padding.min(100) + 1);
        let parts = [
            (short, "ForgeStatusObjectId"),
            (" ", "ForgeStatusPR"),
            (self.reference, reference_capture),
            (spacing.as_str(), "ForgeStatusPR"),
            (self.subject, "ForgeStatusPR"),
        ];
        let truncated = parts
            .iter()
            .flat_map(|(text, _)| text.chars())
            .nth(100)
            .is_some();
        let mut remaining = if truncated { 99 } else { 100 };
        let mut chunks = Vec::with_capacity(parts.len() + usize::from(truncated));
        for (text, capture) in parts {
            if remaining == 0 {
                break;
            }
            let prefix = text.chars().take(remaining).collect::<String>();
            if !prefix.is_empty() {
                remaining -= prefix.chars().count();
                chunks.push(TextChunk {
                    text: prefix,
                    capture: capture.into(),
                });
            }
        }
        if truncated {
            chunks.push(TextChunk {
                text: "…".into(),
                capture: "ForgeStatusPR".into(),
            });
        }
        chunks
    }
}

/// Render a review heading as a full status-header row, including its trailing cells.
pub fn title_block(identity: String, title: &str) -> Result<BufferBlock, ContractError> {
    let text = BufferText::from_rows([title])?;
    Ok(BufferBlock {
        id: BlockId(identity),
        text,
        metadata: BlockMetadata {
            decoration: vec![Decoration {
                range: TextRange {
                    start: TextPosition { row: 0, column: 0 },
                    end: TextPosition { row: 1, column: 0 },
                },
                capture: if title == "Loading..." {
                    "ForgeLoading"
                } else {
                    "ForgeStatusHeader"
                }
                .into(),
                priority: 100,
            }],
            ..BlockMetadata::default()
        },
    })
}

#[derive(Clone, Default)]
/// Source-preserving layout applied to every emitted block.
pub struct PresentationOptions {
    /// Existing buffer layout, including the consumer's nesting and marker column.
    pub layout: Option<ContentLayout>,
    /// Additional inline margin before source gutters, bounded to 4096 cells.
    pub indent: usize,
}

#[derive(Clone, Copy, Default)]
/// Expansion policy attached to a file or hunk heading.
pub struct FoldPolicy {
    /// Initial collapsed state before the owning view records an explicit choice.
    pub closed: bool,
    /// Whether closing this fold also closes its descendants.
    pub collapse_children: bool,
    /// Whether opening this fold also opens its descendants.
    pub expand_children: bool,
}

/// Declaration fold positions in a prepared block sequence. The body content belongs to its view.
pub struct DeclarationFoldLayout {
    pub id: FoldId,
    pub heading: usize,
    pub opening: usize,
    pub closing: usize,
    pub closed: bool,
    pub summary: String,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
/// Change styling shared by source rows and semantic diff summaries.
pub enum RowChange {
    /// An unchanged row without a change marker or background.
    Context,
    /// A new row with an addition marker and background.
    Added,
    /// A modified row with the shared orange marker and background.
    Modified,
    /// A removed row with a deletion marker and background.
    Removed,
}

impl RowChange {
    /// Returns the marker, row background, gutter foreground, and emphasis captures.
    pub(crate) fn style(self) -> (&'static str, &'static str, &'static str, &'static str) {
        match self {
            Self::Context => (
                " ",
                "ForgeContextBg",
                "ForgeContextLineNr",
                "ForgeContextBg",
            ),
            Self::Added => ("+", "ForgeAddBg", "ForgeAddLineNr", "ForgeInlineAddBg"),
            Self::Modified => (
                "~",
                "ForgeModifyBg",
                "ForgeModifyLineNr",
                "ForgeModifyRange",
            ),
            Self::Removed => (
                "-",
                "ForgeDeleteBg",
                "ForgeDeleteLineNr",
                "ForgeInlineDeleteBg",
            ),
        }
    }
}

impl From<RowKind> for RowChange {
    fn from(kind: RowKind) -> Self {
        match kind {
            RowKind::Added => Self::Added,
            RowKind::Removed => Self::Removed,
            RowKind::Context => Self::Context,
        }
    }
}

#[derive(Clone)]
/// Shared presentation retaining only the current streamed group and layout options.
pub struct DiffPresenter {
    options: PresentationOptions,
    current_group: Option<usize>,
    hide_delimiter_changes: bool,
}

pub(crate) struct SignatureContext<'a> {
    pub diff: &'a forge_diff::cache::AnalysisHandle,
    pub(crate) syntax: Option<&'a HighlightedSource>,
    pub(crate) original: Option<&'a std::ops::Range<usize>>,
    pub(crate) selection: Option<&'a crate::source_filter::EditSelection>,
    pub(crate) options: crate::view::DiffViewOptions,
    pub(crate) inline: bool,
}

impl DiffPresenter {
    /// Attach a declaration fold without changing source text or consumer action targets.
    ///
    /// Invalid positions return an error before mutation. A one-block declaration or an
    /// already installed identity returns false. Endpoints include the complete closing block.
    pub fn declaration_fold(
        block: &mut [BufferBlock],
        layout: DeclarationFoldLayout,
    ) -> Result<bool, ContractError> {
        if layout.heading > layout.opening
            || layout.opening > layout.closing
            || layout.closing >= block.len()
        {
            return Err(ContractError("declaration fold positions are inconsistent"));
        }
        if layout.opening == layout.closing
            || block[layout.opening]
                .metadata
                .fold
                .iter()
                .any(|fold| fold.id == layout.id)
        {
            return Ok(false);
        }
        let end = BlockAnchor {
            block: block[layout.closing].id.clone(),
            position: TextPosition {
                row: block[layout.closing].text.row_count(),
                column: 0,
            },
        };
        let heading_start = Some(BlockAnchor {
            block: block[layout.heading].id.clone(),
            position: TextPosition { row: 0, column: 0 },
        });
        block[layout.opening].metadata.fold.push(FoldRange {
            id: layout.id,
            start: TextPosition { row: 0, column: 0 },
            end,
            heading_start,
            collapsed_suffix: Some(layout.summary),
            closed: layout.closed,
            collapse_children: false,
            expand_children: false,
            heading_marker: false,
        });
        Ok(true)
    }

    /// Retains layout options without allocating document identities or action targets.
    pub fn new(options: PresentationOptions) -> Self {
        Self {
            options,
            current_group: None,
            hide_delimiter_changes: false,
        }
    }

    pub(crate) fn hide_delimiter_changes(mut self, hide: bool) -> Self {
        self.hide_delimiter_changes = hide;
        self
    }

    /// Emits a streamed group heading once across consecutive pages.
    /// Failed formatting leaves the previous group unchanged.
    pub(crate) fn begin_hunk(
        &mut self,
        index: usize,
        id: BlockId,
        group: &DisplayHunk,
    ) -> Result<Option<BufferBlock>, ContractError> {
        if self.current_group == Some(index) {
            return Ok(None);
        }
        let block = self.hunk(id, group.counts)?;
        self.current_group = Some(index);
        Ok(Some(block))
    }

    /// Formats a file heading using the shared change labels and statistics.
    pub fn file(
        &self,
        id: BlockId,
        change: FileChange,
        path: &str,
        counts: Option<(u64, u64)>,
    ) -> Result<BufferBlock, ContractError> {
        use crate::file_header::FileSummary;
        let summary = counts.map_or(FileSummary::None, |(added, deleted)| FileSummary::Lines {
            added,
            deleted,
        });
        self.heading(id, change.header(path, summary))
    }

    /// Fit a file heading to the available cells while preserving the path tail and counts.
    pub fn fitted_file(
        &self,
        width: forge_buffer::width::LayoutWidth<'_>,
        id: BlockId,
        change: FileChange,
        path: &str,
        counts: Option<(u64, u64)>,
    ) -> Result<BufferBlock, ContractError> {
        let suffix = counts.map_or_else(Vec::new, |(added, deleted)| {
            crate::file_header::line_count_suffix(added, deleted).into()
        });
        self.heading(id, change.fitted_header(width, path, suffix)?)
    }

    /// Render a semantic diff row with optional one-based old/new declaration lines.
    pub fn summary(
        &self,
        id: BlockId,
        text: &str,
        change: RowChange,
        lines: [Option<u32>; 2],
        line_width: usize,
    ) -> Result<BufferBlock, ContractError> {
        let mut block = BufferBlock {
            id,
            text: BufferText::from_rows([text])?,
            metadata: Default::default(),
        };
        block.metadata.layout = self.options.layout.clone();
        let columns = summary_columns(
            change,
            lines.map(|line| line.map(|line| line as usize)),
            line_width,
        );
        crate::blocks::append_change_row(
            &mut block.metadata,
            0,
            change,
            columns,
            self.options.indent,
        )?;
        Ok(block)
    }

    /// Render exact signature fragments with a declaration marker and native syntax colors.
    ///
    /// Body-only revisions add no token emphasis. Missing syntax retains usable text.
    /// Foreign syntax returns a contract error before producing a block.
    pub(crate) fn declaration_signature(
        &self,
        id: BlockId,
        signature: &crate::source_view::DeclarationSignature,
        context: SignatureContext<'_>,
    ) -> Result<BufferBlock, ContractError> {
        let SignatureContext {
            diff,
            syntax,
            original,
            selection,
            options,
            inline,
        } = context;
        if syntax.is_some_and(|syntax| syntax.source_identity() != signature.source_identity) {
            return Err(ContractError(
                "declaration signature syntax belongs to another source",
            ));
        }
        let mut block = BufferBlock {
            id,
            text: BufferText::from_rows(signature.text.lines())?,
            metadata: Default::default(),
        };
        block.metadata.layout = self.options.layout.clone();
        let name_line = match signature.origin.side {
            forge_syntax::source::SourceSide::Old => signature.old_line,
            forge_syntax::source::SourceSide::New => signature.new_line,
        };
        for (row, text) in signature.text.lines().enumerate() {
            let source_line = signature.origin.line + row;
            let marker = name_line == Some(source_line + 1);
            let old_side = signature.origin.side == forge_syntax::source::SourceSide::Old;
            let range = |h: &forge_diff::RawHunk| {
                if old_side {
                    h.old_lines.clone()
                } else {
                    h.new_lines.clone()
                }
            };
            let index = diff
                .hunks()
                .partition_point(|h| range(h).end <= source_line);
            let changed = diff
                .hunks()
                .get(index)
                .is_some_and(|h| range(h).contains(&source_line));
            let visible =
                selection.is_none_or(|edits| edits.admits(signature.origin.side, source_line));
            // A collapsed signature can synthesize a suffix or omit part of a
            // line. Only original, complete rows can reuse source byte offsets.
            let pair = if changed
                && !old_side
                && let Some(extent) = original
                && syntax.and_then(|s| s.source_row(source_line)) == Some(text)
            {
                signature_pair(diff, index, source_line, options).filter(|pair| {
                    extent.contains(&pair.old)
                        && (!marker || signature.old_line == Some(pair.old + 1))
                })
            } else {
                None
            };
            let change = if marker {
                signature.change
            } else if !visible {
                RowChange::Context
            } else if pair.is_some() {
                RowChange::Modified
            } else if changed && old_side {
                RowChange::Removed
            } else if changed {
                RowChange::Added
            } else {
                RowChange::Context
            };
            let lines = if marker {
                [signature.old_line, signature.new_line]
            } else if let Some(pair) = &pair {
                [Some(pair.old + 1), Some(source_line + 1)]
            } else if old_side {
                [
                    Some(source_line + 1),
                    (!changed).then(|| diff.opposite_line(source_line, signature.origin.side) + 1),
                ]
            } else {
                [
                    (!changed).then(|| diff.opposite_line(source_line, signature.origin.side) + 1),
                    Some(source_line + 1),
                ]
            };
            crate::blocks::append_change_row(
                &mut block.metadata,
                row,
                change,
                summary_columns(change, lines, 3),
                self.options.indent,
            )?;
            if inline
                && visible
                && let Some(pair) = pair
            {
                crate::blocks::append_inline(
                    &mut block.metadata,
                    row,
                    text,
                    pair.removed,
                    pair.added,
                    RowChange::Added.style().3,
                    false,
                )?;
            }
            if let Some(syntax) = syntax {
                crate::blocks::append_syntax_fragment(
                    &mut block.metadata,
                    syntax,
                    forge_syntax::syntax::SyntaxPoint {
                        row: source_line,
                        column: if row == 0 {
                            signature.origin.byte_column
                        } else {
                            0
                        },
                    },
                    row,
                    text,
                )?;
            }
        }
        Ok(block)
    }

    /// Format a rendered hunk heading from changed lines only.
    pub fn hunk(
        &self,
        id: BlockId,
        (added, removed): (u64, u64),
    ) -> Result<BufferBlock, ContractError> {
        let first = (format!("+{added}"), "ForgeAddRange");
        let second = (format!("-{removed}"), "ForgeDeleteRange");
        let mut block = self.heading(
            id,
            vec![TextChunk {
                text: format!("@@ {} {}", first.0, second.0),
                capture: "ForgeHunkHeader".into(),
            }],
        )?;
        let mut column = "@@ ".len();
        for (text, capture) in [first, second] {
            block.metadata.decoration.push(Decoration {
                range: TextRange {
                    start: TextPosition { row: 0, column },
                    end: TextPosition {
                        row: 0,
                        column: column + text.len(),
                    },
                },
                capture: capture.into(),
                priority: 110,
            });
            column += text.len() + 1;
        }
        Ok(block)
    }

    /// Builds at most 256 source rows with unchanged coordinates and shared syntax and gutters.
    pub fn rows(
        &self,
        id: BlockId,
        rows: &[DisplayRow],
        group: &DisplayHunk,
        old: Option<&HighlightedSource>,
        new: Option<&HighlightedSource>,
    ) -> Result<BufferBlock, ContractError> {
        self.batch(id, rows, |_| Some(group), old, new)
    }

    /// Presents one source row with a semantic change category and its original coordinates.
    pub fn row(
        &self,
        id: BlockId,
        row: &DisplayRow,
        group: &DisplayHunk,
        change: RowChange,
    ) -> Result<BufferBlock, ContractError> {
        self.row_with_syntax(id, row, group, Some(change), None, None)
    }

    /// Render a source row with its syntax colors. An explicit category shows
    /// the row as that side of a split instead of inferring inline emphasis.
    pub(crate) fn row_with_syntax(
        &self,
        id: BlockId,
        row: &DisplayRow,
        group: &DisplayHunk,
        change: Option<RowChange>,
        old: Option<&HighlightedSource>,
        new: Option<&HighlightedSource>,
    ) -> Result<BufferBlock, ContractError> {
        let mut block = BufferBlock {
            id,
            text: BufferText::from_rows([&row.text])?,
            metadata: Default::default(),
        };
        block.metadata.layout = self.options.layout.clone();
        crate::blocks::append_display_row(
            &mut block.metadata,
            0,
            row,
            group,
            crate::blocks::RowSyntax {
                hide_delimiter_changes: self.hide_delimiter_changes,
                old,
                new,
            },
            change,
            self.options.indent,
        )?;
        Ok(block)
    }

    /// Render a page that may cross group boundaries without losing gutter widths.
    pub(crate) fn batch<'group>(
        &self,
        id: BlockId,
        rows: &[DisplayRow],
        group: impl Fn(usize) -> Option<&'group DisplayHunk>,
        old: Option<&HighlightedSource>,
        new: Option<&HighlightedSource>,
    ) -> Result<BufferBlock, ContractError> {
        let mut block = BufferBlock {
            id,
            text: BufferText::from_rows(rows.iter().map(|row| row.text.as_str()))?,
            metadata: Default::default(),
        };
        block.metadata.layout = self.options.layout.clone();
        for (index, row) in rows.iter().enumerate() {
            let group =
                group(row.group_index).ok_or(ContractError("diff display group is missing"))?;
            crate::blocks::append_display_row(
                &mut block.metadata,
                index,
                row,
                group,
                crate::blocks::RowSyntax {
                    old,
                    new,
                    hide_delimiter_changes: self.hide_delimiter_changes,
                },
                None,
                self.options.indent,
            )?;
        }
        Ok(block)
    }

    /// Attaches an exclusive fold endpoint without changing caller-owned identities.
    pub fn fold(header: &mut BufferBlock, id: FoldId, end: BlockAnchor, policy: FoldPolicy) {
        crate::blocks::fold_header(header, id, end, policy.closed, policy.collapse_children);
        header.metadata.fold[0].expand_children = policy.expand_children;
    }

    /// Present a heading with caller-supplied statistics using the current diff layout.
    pub fn heading(
        &self,
        id: BlockId,
        chunks: Vec<TextChunk>,
    ) -> Result<BufferBlock, ContractError> {
        let mut block = crate::blocks::header(id, chunks, self.options.indent)?;
        block.metadata.layout = self.options.layout.clone();
        Ok(block)
    }
}

/// Combine matched patch rows while preserving context, source coordinates, and raw counts.
pub fn patch_rows(hunk: &PatchHunk<'_>) -> (DisplayHunk, Vec<DisplayRow>) {
    let emphasis = hunk.comparisons();
    let mut group = DisplayHunk::context(hunk.old_lines.clone(), hunk.new_lines.clone());
    let rows = hunk
        .row
        .iter()
        .zip(emphasis)
        .filter_map(|(row, comparison)| {
            match row.kind() {
                RowKind::Added => group.counts.0 += 1,
                RowKind::Removed => group.counts.1 += 1,
                RowKind::Context => (),
            }
            if row.kind() == RowKind::Removed && comparison.inline.is_some() {
                return None;
            }
            Some(DisplayRow {
                group_index: 0,
                text: row.text.trim_end_matches('\r').into(),
                source: forge_diff::DisplaySource::Diff(row.coordinates()),
                raw_id: None,
                comparison,
            })
        })
        .collect();
    (group, rows)
}

/// Counts changed rows without counting unchanged context or structural omissions.
pub fn counts<'row>(rows: impl IntoIterator<Item = &'row DisplayRow>) -> (u64, u64) {
    rows.into_iter()
        .fold((0, 0), |(added, removed), row| match row.kind() {
            RowKind::Added => (added + 1, removed),
            RowKind::Removed => (added, removed + 1),
            RowKind::Context => (added, removed),
        })
}

struct SignaturePair<'a> {
    old: usize,
    removed: &'a [forge_diff::InlineRemoval],
    added: &'a [std::ops::Range<usize>],
}

/// Read the engine's accepted row pair. Never infer a partner from a
/// replacement hunk's position or reuse a cross-line expression as a field.
fn signature_pair(
    diff: &forge_diff::cache::AnalysisHandle,
    index: usize,
    line: usize,
    options: crate::view::DiffViewOptions,
) -> Option<SignaturePair<'_>> {
    let hunk = diff.hunks().get(index)?;
    let offset = line.checked_sub(hunk.new_lines.start)?;
    let hide_renames =
        options.hide_rename_references && options.visibility == forge_diff::DiffVisibility::All;
    if options.tree_sitter_diff
        && let Some(rows) = diff.structural_rows(index, hide_renames)
    {
        let row = rows.get(hunk.old_lines.len() + offset)?;
        let old = row.counterpart?;
        let removed = row.inline.as_deref()?;
        if removed
            .iter()
            .any(|part| part.old_line.is_some_and(|source| source != old))
        {
            return None;
        }
        return Some(SignaturePair {
            old,
            removed,
            added: &row.spans,
        });
    }
    let replacement = diff.replacement(index)?;
    let pair = replacement.pairs.iter().find(|pair| pair.new == offset)?;
    let old = hunk.old_lines.start + pair.old;
    match &replacement.emphasis {
        forge_diff::IntralineResult::Emphasis { new, .. } => Some(SignaturePair {
            old,
            removed: replacement.removal.get(offset)?,
            added: new.get(offset)?,
        }),
        forge_diff::IntralineResult::LineStyle(_) => Some(SignaturePair {
            old,
            removed: &[],
            added: &[],
        }),
    }
}

pub(crate) fn summary_columns(
    change: RowChange,
    lines: [Option<usize>; 2],
    line_width: usize,
) -> Vec<TextChunk> {
    let (_, background, number, _) = change.style();
    let width = line_width.max(3).max(
        lines
            .iter()
            .flatten()
            .map(|line| line.to_string().len())
            .max()
            .unwrap_or(0),
    );
    let mut columns = Vec::new();
    for line in lines {
        columns.push(TextChunk {
            text: format!(
                "{:>width$}",
                line.map(|line| line.to_string()).unwrap_or_default()
            ),
            capture: number.into(),
        });
        columns.push(TextChunk {
            text: "  ".into(),
            capture: background.into(),
        });
    }
    columns
}
