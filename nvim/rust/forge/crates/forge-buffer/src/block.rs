//! Block-relative metadata never encodes a feature's file or hunk model.

use serde::{Deserialize, Serialize};

use crate::ContractError;
use crate::identity::{BlockId, EditSequence, FoldId, RegionId, RegionRevision, TargetId};
use crate::text::BufferText;

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Serialize, Deserialize)]
pub struct TextPosition {
    pub row: usize,
    pub column: usize,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct TextRange {
    pub start: TextPosition,
    pub end: TextPosition,
}

/// Locate displayed text within the authored Markdown, including wrapped table cells.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct MarkdownSegment {
    /// Half-open byte range on one physical display row.
    pub display: TextRange,
    /// Half-open byte offsets in authored Markdown.
    pub source: std::ops::Range<usize>,
    /// Authored start of the owning table cell, when present.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub cell: Option<usize>,
    /// Whitespace removed by the wrap immediately preceding this segment.
    #[serde(default, skip_serializing_if = "String::is_empty")]
    pub join: String,
}

impl MarkdownSegment {
    /// Clip this segment to a visible prefix of its block.
    pub fn clipped(&self, end: Option<TextPosition>) -> Option<Self> {
        let mut result = self.clone();
        if let Some(end) = end {
            if end <= self.display.start {
                return None;
            }
            if end < self.display.end {
                result.display.end = end;
                if self.source.len() == self.display.end.column - self.display.start.column {
                    result.source.end = self.source.start + end.column - self.display.start.column;
                }
            }
        }
        Some(result)
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct TargetRange {
    pub id: TargetId,
    pub range: TextRange,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct Decoration {
    pub range: TextRange,
    pub capture: String,
    pub priority: u16,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct Conceal {
    pub range: TextRange,
    pub replacement: String,
    pub line: bool,
    pub priority: u16,
}

/// Displays source adornment outside the cursor row without changing source coordinates.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct SourceOverlay {
    pub range: TextRange,
    pub text: String,
    pub capture: String,
    pub priority: u16,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct EditableRegion {
    pub id: RegionId,
    pub revision: RegionRevision,
    #[serde(default)]
    pub sequence: EditSequence,
    pub range: TextRange,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct BlockAnchor {
    pub block: BlockId,
    pub position: TextPosition,
}

/// Source-relative navigation bounds survive replacement of a presentation's block identities.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct SourceAnchor {
    /// Stable comparison scope that prevents navigation into another file or excerpt.
    pub owner: String,
    /// Zero-based, half-open lines represented from the comparison's previous source.
    pub before: Option<std::ops::Range<usize>>,
    /// Zero-based, half-open lines represented from the comparison's successor source.
    pub after: Option<std::ops::Range<usize>>,
}

/// Locate one complete source line at the end of a generated physical row.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct SourceLine {
    /// Zero-based row in the owning block.
    pub row: usize,
    /// Original file path on the selected side of the comparison.
    pub path: String,
    /// One-based destination line.
    pub line: usize,
    /// UTF-8 bytes after removing layout padding and patch prefixes.
    pub bytes: usize,
    /// Require one of these adjacent lines to match for an ambiguous target.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub context: Option<Vec<SourceNeighbor>>,
}

/// Preserve one distinctive neighbor for navigation in a changed file.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct SourceNeighbor {
    /// One-based destination line.
    pub line: usize,
    /// Original text excluding the line terminator.
    pub text: String,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
/// Identifies a projected container whose body can be hidden independently of native folds.
pub struct Collapse {
    /// Stable identity shared by the container's heading and body rows.
    pub id: FoldId,
    /// Whether the projection currently hides the body.
    pub closed: bool,
    /// Source row retained when the body is collapsed.
    pub opening: BlockAnchor,
}

/// Declares a half-open native fold from its owning block to an exact endpoint block.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct FoldRange {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    /// Appends a compact body marker to the native fold summary without replacing source text.
    pub collapsed_suffix: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    /// First heading row that can toggle this fold while leaving the heading visible.
    pub heading_start: Option<BlockAnchor>,
    pub id: FoldId,
    pub start: TextPosition,
    pub end: BlockAnchor,
    pub closed: bool,
    #[serde(default)]
    /// Close descendant folds when this heading is explicitly opened.
    pub collapse_children: bool,
    #[serde(default)]
    /// Open descendant folds when this heading is explicitly opened.
    pub expand_children: bool,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    /// Show a ▸ or ▾ open-state marker immediately before the heading row's text.
    pub heading_marker: bool,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct TextChunk {
    pub text: String,
    pub capture: String,
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
/// Controls how a gutter occupies space in the view.
pub enum GutterPlacement {
    #[default]
    Inline,
    Sign,
    /// Draw over padding already present in the buffer row.
    Overlay,
}

/// Address an expandable interval of unchanged source in this block.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct DiffGap {
    /// Zero-based row within the block.
    pub row: usize,
    /// Stable identity of the original interval in the comparison.
    pub id: String,
    /// Number of lines that remain hidden.
    pub remaining: usize,
    /// Allow context to grow upward from the lower edge.
    pub up: bool,
    /// Allow context to grow downward from the upper edge.
    pub down: bool,
}

/// Request a batch of context from one end of a displayed gap.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct GapExpansion {
    /// Identity from the displayed gap.
    pub id: String,
    /// Expected remaining count at dispatch.
    pub remaining: usize,
    /// Edge from which to reveal context.
    pub direction: GapDirection,
}

/// Specify which way the visible code grows.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum GapDirection {
    /// Grow upward from the lower edge.
    Up,
    /// Grow downward from the upper edge.
    Down,
}

/// Positions a marker relative to a physical source row.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct Gutter {
    #[serde(default)]
    pub placement: GutterPlacement,
    pub position: TextPosition,
    pub chunk: Vec<TextChunk>,
    pub priority: u16,
}

#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize, Deserialize)]
/// Resolves the content column independently of an optional leading marker.
pub struct ContentLayout {
    /// Content column measured from the window's left edge, including its reserved marker column.
    pub indent: usize,
    /// Optional marker occupying the final two cells before content.
    pub marker: Option<TextChunk>,
    #[serde(default)]
    /// Projection-owned indentation already present in the physical text.
    pub source_indent: usize,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
/// Describes a demand-loaded body attached to a native fold heading.
pub struct DeferredSection {
    pub id: FoldId,
    pub revision: u64,
    pub open: bool,
    pub more: bool,
}

#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
/// Status decoration committed with its text and row location.
pub struct StatusPresentation {
    pub row: usize,
    pub animated: bool,
    pub hint: Option<StatusHint>,
    /// The finished exchange's queued successor is about to start, so the editor treats the
    /// settlement as a hand-off rather than the end of the session's work.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub handoff: bool,
    /// The interrupted exchange has not settled yet. Its children and other rows leave one by
    /// one while it stops, so the editor keeps the status area at least as tall as it already is
    /// until the stop settles and the status ends, and the transcript above it moves only once.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub stopping: bool,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum StatusHint {
    Working,
    Question,
    Review,
    Permission,
}

fn is_zero_u64(value: &u64) -> bool {
    *value == 0
}

/// Live elapsed-time or countdown clock rendered locally in the editor without mutating text.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct LiveClock {
    /// Zero-based physical row within this block.
    pub row: usize,
    /// UTF-8 byte column within `row` where the clock text is inserted inline.
    pub column: usize,
    /// Unix milliseconds when the running segment started.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub started_at_ms: Option<i64>,
    /// Accumulated elapsed milliseconds prior to `started_at_ms`.
    #[serde(default, skip_serializing_if = "is_zero_u64")]
    pub base_elapsed_ms: u64,
    /// Unix milliseconds deadline for a countdown clock (for example provider retry).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub countdown_to_ms: Option<i64>,
    /// Literal prefix rendered immediately before the formatted duration.
    #[serde(default, skip_serializing_if = "String::is_empty")]
    pub prefix: String,
    /// Literal suffix rendered immediately after the formatted duration.
    #[serde(default, skip_serializing_if = "String::is_empty")]
    pub suffix: String,
    /// Optional right-aligned cell width for the formatted duration.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub width: Option<u8>,
    /// Highlight capture for the rendered clock text.
    pub capture: String,
}

#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct BlockMetadata {
    /// Physical source rows selected for a noncontiguous fold preview before publication.
    pub preview_rows: Vec<usize>,
    /// Hide this semantic source row when the document's imports are hidden.
    pub import_row: bool,
    /// Source row within a type alias or interface declaration.
    pub type_row: bool,
    /// Markdown mappings in physical display order.
    pub markdown_segment: Vec<MarkdownSegment>,
    /// Styled thought ranges before the editor positions status hints.
    pub thought: Vec<TextRange>,
    /// Change selection independent of this block's comment and navigation targets.
    pub change_scope: Option<crate::change::ChangeScope>,
    /// Submitted message whose local timeline preview this prompt replaces.
    pub prompt_input_id: Option<String>,
    /// Folded text of an expanded opening prompt, for windows scrolled past its first row.
    pub prompt_preview: Option<String>,
    /// Top-level exchange whose transcript contains this block.
    pub transcript_exchange: Option<String>,
    /// Unix milliseconds on the opening block only, for the editor's local time label.
    pub exchange_opened_at_ms: Option<i64>,
    /// Identity of a changed diff row, independent of display and index placement.
    pub diff_question_anchor: Option<String>,
    /// Identity of the complete file diff, stored on the first body block.
    pub diff_question_file: Option<String>,
    /// Navigation evidence independent of executable targets and current display rows.
    pub source_anchor: Option<SourceAnchor>,
    /// Source locations that require a line match before opening a worktree file.
    pub source_lines: Vec<SourceLine>,
    /// Jump between an extracted call and its helper, independent of edit targets.
    pub extraction_target: Option<BlockAnchor>,
    /// Combined row selected by the split or refold command on either side.
    pub replacement_target: Option<BlockId>,
    pub status: Option<StatusPresentation>,
    /// Node state is published atomically with this heading's materialized text.
    pub node: Option<crate::node::NodeState>,
    /// Immediate node owning this content block, including non-heading output chunks.
    pub content_node: Option<FoldId>,
    pub section: Vec<DeferredSection>,
    /// Enclosing projected containers ordered from innermost to outermost.
    pub collapse: Vec<Collapse>,
    pub layout: Option<ContentLayout>,
    /// Override the visible marker highlight while retaining its semantic capture.
    pub marker_highlight: Option<String>,
    /// This block contains generated Markdown presentation rather than attached source rows.
    pub markdown: bool,
    pub target: Vec<TargetRange>,
    pub decoration: Vec<Decoration>,
    pub visible_decoration: Vec<Decoration>,
    pub source_highlight: Vec<Decoration>,
    pub conceal: Vec<Conceal>,
    pub source_overlay: Vec<SourceOverlay>,
    pub editable_region: Vec<EditableRegion>,
    pub fold: Vec<FoldRange>,
    pub gutter: Vec<Gutter>,
    /// Expandable source intervals indexed by their block-relative control row.
    pub gaps: Vec<DiffGap>,
    /// Live elapsed-time or countdown clocks rendered locally in the editor.
    pub clocks: Vec<LiveClock>,
}

type CompactDecoration = (usize, usize, usize, usize, usize, u16);

#[derive(Deserialize)]
#[serde(untagged)]
enum WireVisibleDecoration {
    Compact(CompactDecoration),
    Full(Decoration),
}

#[derive(Serialize)]
struct BlockMetadataWire<'a> {
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    import_row: bool,
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    type_row: bool,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    markdown_segment: &'a Vec<MarkdownSegment>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    thought: &'a Vec<TextRange>,
    #[serde(skip_serializing_if = "Option::is_none")]
    change_scope: &'a Option<crate::change::ChangeScope>,
    #[serde(skip_serializing_if = "Option::is_none")]
    prompt_input_id: &'a Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    prompt_preview: &'a Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    transcript_exchange: &'a Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    exchange_opened_at_ms: &'a Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    diff_question_anchor: &'a Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    diff_question_file: &'a Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    source_anchor: &'a Option<SourceAnchor>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    source_lines: &'a Vec<SourceLine>,
    #[serde(skip_serializing_if = "Option::is_none")]
    extraction_target: &'a Option<BlockAnchor>,
    #[serde(skip_serializing_if = "Option::is_none")]
    replacement_target: &'a Option<BlockId>,
    #[serde(skip_serializing_if = "Option::is_none")]
    status: &'a Option<StatusPresentation>,
    #[serde(skip_serializing_if = "Option::is_none")]
    node: &'a Option<crate::node::NodeState>,
    #[serde(skip_serializing_if = "Option::is_none")]
    content_node: &'a Option<FoldId>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    section: &'a Vec<DeferredSection>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    collapse: &'a Vec<Collapse>,
    #[serde(skip_serializing_if = "Option::is_none")]
    layout: &'a Option<ContentLayout>,
    #[serde(skip_serializing_if = "Option::is_none")]
    marker_highlight: &'a Option<String>,
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    markdown: bool,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    target: &'a Vec<TargetRange>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    decoration: &'a Vec<Decoration>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    capture_table: Vec<&'a str>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    visible_decoration: Vec<CompactDecoration>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    source_highlight: &'a Vec<Decoration>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    conceal: &'a Vec<Conceal>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    source_overlay: &'a Vec<SourceOverlay>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    editable_region: &'a Vec<EditableRegion>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    fold: &'a Vec<FoldRange>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    gutter: &'a Vec<Gutter>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    gaps: &'a Vec<DiffGap>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    clocks: &'a Vec<LiveClock>,
}

#[derive(Deserialize)]
struct BlockMetadataWireOwned {
    #[serde(default)]
    import_row: bool,
    #[serde(default)]
    type_row: bool,
    #[serde(default)]
    markdown_segment: Vec<MarkdownSegment>,
    #[serde(default)]
    thought: Vec<TextRange>,
    #[serde(default)]
    change_scope: Option<crate::change::ChangeScope>,
    #[serde(default)]
    prompt_input_id: Option<String>,
    #[serde(default)]
    prompt_preview: Option<String>,
    #[serde(default)]
    transcript_exchange: Option<String>,
    #[serde(default)]
    exchange_opened_at_ms: Option<i64>,
    #[serde(default)]
    diff_question_anchor: Option<String>,
    #[serde(default)]
    diff_question_file: Option<String>,
    #[serde(default)]
    source_anchor: Option<SourceAnchor>,
    #[serde(default)]
    source_lines: Vec<SourceLine>,
    #[serde(default)]
    extraction_target: Option<BlockAnchor>,
    #[serde(default)]
    replacement_target: Option<BlockId>,
    #[serde(default)]
    status: Option<StatusPresentation>,
    #[serde(default)]
    node: Option<crate::node::NodeState>,
    #[serde(default)]
    content_node: Option<FoldId>,
    #[serde(default)]
    section: Vec<DeferredSection>,
    #[serde(default)]
    collapse: Vec<Collapse>,
    #[serde(default)]
    layout: Option<ContentLayout>,
    #[serde(default)]
    marker_highlight: Option<String>,
    #[serde(default)]
    markdown: bool,
    #[serde(default)]
    target: Vec<TargetRange>,
    #[serde(default)]
    decoration: Vec<Decoration>,
    #[serde(default)]
    capture_table: Vec<String>,
    #[serde(default)]
    visible_decoration: Vec<WireVisibleDecoration>,
    #[serde(default)]
    source_highlight: Vec<Decoration>,
    #[serde(default)]
    conceal: Vec<Conceal>,
    #[serde(default)]
    source_overlay: Vec<SourceOverlay>,
    #[serde(default)]
    editable_region: Vec<EditableRegion>,
    #[serde(default)]
    fold: Vec<FoldRange>,
    #[serde(default)]
    gutter: Vec<Gutter>,
    #[serde(default)]
    gaps: Vec<DiffGap>,
    #[serde(default)]
    clocks: Vec<LiveClock>,
}

impl Serialize for BlockMetadata {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        let mut capture_table: Vec<&str> = Vec::new();
        let mut visible_decoration: Vec<CompactDecoration> =
            Vec::with_capacity(self.visible_decoration.len());
        for span in &self.visible_decoration {
            let capture_id = match capture_table.iter().position(|&c| c == span.capture.as_str()) {
                Some(index) => index,
                None => {
                    let index = capture_table.len();
                    capture_table.push(span.capture.as_str());
                    index
                }
            };
            visible_decoration.push((
                span.range.start.row,
                span.range.start.column,
                span.range.end.row,
                span.range.end.column,
                capture_id,
                span.priority,
            ));
        }
        let wire = BlockMetadataWire {
            import_row: self.import_row,
            type_row: self.type_row,
            markdown_segment: &self.markdown_segment,
            thought: &self.thought,
            change_scope: &self.change_scope,
            prompt_input_id: &self.prompt_input_id,
            prompt_preview: &self.prompt_preview,
            transcript_exchange: &self.transcript_exchange,
            exchange_opened_at_ms: &self.exchange_opened_at_ms,
            diff_question_anchor: &self.diff_question_anchor,
            diff_question_file: &self.diff_question_file,
            source_anchor: &self.source_anchor,
            source_lines: &self.source_lines,
            extraction_target: &self.extraction_target,
            replacement_target: &self.replacement_target,
            status: &self.status,
            node: &self.node,
            content_node: &self.content_node,
            section: &self.section,
            collapse: &self.collapse,
            layout: &self.layout,
            marker_highlight: &self.marker_highlight,
            markdown: self.markdown,
            target: &self.target,
            decoration: &self.decoration,
            capture_table,
            visible_decoration,
            source_highlight: &self.source_highlight,
            conceal: &self.conceal,
            source_overlay: &self.source_overlay,
            editable_region: &self.editable_region,
            fold: &self.fold,
            gutter: &self.gutter,
            gaps: &self.gaps,
            clocks: &self.clocks,
        };
        wire.serialize(serializer)
    }
}

impl<'de> Deserialize<'de> for BlockMetadata {
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        let wire = BlockMetadataWireOwned::deserialize(deserializer)?;
        let mut visible_decoration = Vec::with_capacity(wire.visible_decoration.len());
        for item in wire.visible_decoration {
            match item {
                WireVisibleDecoration::Full(decoration) => visible_decoration.push(decoration),
                WireVisibleDecoration::Compact((
                    start_row,
                    start_col,
                    end_row,
                    end_col,
                    capture_id,
                    priority,
                )) => {
                    let capture = wire
                        .capture_table
                        .get(capture_id)
                        .ok_or_else(|| {
                            serde::de::Error::custom(format!(
                                "visible_decoration capture_id {capture_id} out of bounds"
                            ))
                        })?
                        .clone();
                    visible_decoration.push(Decoration {
                        range: TextRange {
                            start: TextPosition {
                                row: start_row,
                                column: start_col,
                            },
                            end: TextPosition {
                                row: end_row,
                                column: end_col,
                            },
                        },
                        capture,
                        priority,
                    });
                }
            }
        }
        Ok(Self {
            preview_rows: Vec::new(),
            import_row: wire.import_row,
            type_row: wire.type_row,
            markdown_segment: wire.markdown_segment,
            thought: wire.thought,
            change_scope: wire.change_scope,
            prompt_input_id: wire.prompt_input_id,
            prompt_preview: wire.prompt_preview,
            transcript_exchange: wire.transcript_exchange,
            exchange_opened_at_ms: wire.exchange_opened_at_ms,
            diff_question_anchor: wire.diff_question_anchor,
            diff_question_file: wire.diff_question_file,
            source_anchor: wire.source_anchor,
            source_lines: wire.source_lines,
            extraction_target: wire.extraction_target,
            replacement_target: wire.replacement_target,
            status: wire.status,
            node: wire.node,
            content_node: wire.content_node,
            section: wire.section,
            collapse: wire.collapse,
            layout: wire.layout,
            marker_highlight: wire.marker_highlight,
            markdown: wire.markdown,
            target: wire.target,
            decoration: wire.decoration,
            visible_decoration,
            source_highlight: wire.source_highlight,
            conceal: wire.conceal,
            source_overlay: wire.source_overlay,
            editable_region: wire.editable_region,
            fold: wire.fold,
            gutter: wire.gutter,
            gaps: wire.gaps,
            clocks: wire.clocks,
        })
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct BufferBlock {
    pub id: BlockId,
    pub text: BufferText,
    pub metadata: BlockMetadata,
}

impl BlockMetadata {
    /// Charge retained vector storage and nested strings without serializing metadata.
    fn allocated_bytes(&self) -> usize {
        use std::mem::size_of;
        self.preview_rows.capacity() * size_of::<usize>()
            + self.prompt_input_id.as_ref().map_or(0, String::capacity)
            + self.prompt_preview.as_ref().map_or(0, String::capacity)
            + self.marker_highlight.as_ref().map_or(0, String::capacity)
            + self
                .transcript_exchange
                .as_ref()
                .map_or(0, String::capacity)
            + self
                .content_node
                .as_ref()
                .map_or(0, |node| node.0.capacity())
            + self
                .source_anchor
                .as_ref()
                .map_or(0, |anchor| anchor.owner.capacity())
            + self.source_lines.capacity() * size_of::<SourceLine>()
            + self.source_lines.iter().map(|line| {
                line.path.capacity() + line.context.as_ref().map_or(0, |context| {
                    context.capacity() * size_of::<SourceNeighbor>()
                        + context.iter().map(|neighbor| neighbor.text.capacity()).sum::<usize>()
                })
            }).sum::<usize>()
            + self.node.as_ref().map_or(0, |node| {
                node.id.0.capacity() + node.parent.as_ref().map_or(0, |parent| parent.0.capacity())
            })
            + self.section.capacity() * size_of::<DeferredSection>()
            + self
                .section
                .iter()
                .map(|section| section.id.0.capacity())
                .sum::<usize>()
            + self.target.capacity() * size_of::<TargetRange>()
            + self.thought.capacity() * size_of::<TextRange>()
            + self.markdown_segment.capacity() * size_of::<MarkdownSegment>()
            + self
                .markdown_segment
                .iter()
                .map(|segment| segment.join.capacity())
                .sum::<usize>()
            + self.collapse.capacity() * size_of::<Collapse>()
            + self
                .collapse
                .iter()
                .map(|collapse| collapse.id.0.capacity() + collapse.opening.block.0.capacity())
                .sum::<usize>()
            + self
                .layout
                .as_ref()
                .and_then(|layout| layout.marker.as_ref())
                .map_or(0, |marker| {
                    marker.text.capacity() + marker.capture.capacity()
                })
            + self.decoration.capacity() * size_of::<Decoration>()
            + self.visible_decoration.capacity() * size_of::<Decoration>()
            + self.source_highlight.capacity() * size_of::<Decoration>()
            + self.conceal.capacity() * size_of::<Conceal>()
            + self.source_overlay.capacity() * size_of::<SourceOverlay>()
            + self.editable_region.capacity() * size_of::<EditableRegion>()
            + self.fold.capacity() * size_of::<FoldRange>()
            + self.gutter.capacity() * size_of::<Gutter>()
            + self.gaps.capacity() * size_of::<DiffGap>()
            + self.gaps.iter().map(|gap| gap.id.capacity()).sum::<usize>()
            + self.clocks.capacity() * size_of::<LiveClock>()
            + self
                .clocks
                .iter()
                .map(|clock| {
                    clock.prefix.capacity() + clock.suffix.capacity() + clock.capture.capacity()
                })
                .sum::<usize>()
            + self
                .target
                .iter()
                .map(|target| target.id.0.capacity())
                .sum::<usize>()
            + self
                .decoration
                .iter()
                .chain(&self.visible_decoration)
                .chain(&self.source_highlight)
                .map(|span| span.capture.capacity())
                .sum::<usize>()
            + self
                .conceal
                .iter()
                .map(|conceal| conceal.replacement.capacity())
                .sum::<usize>()
            + self
                .source_overlay
                .iter()
                .map(|overlay| overlay.text.capacity() + overlay.capture.capacity())
                .sum::<usize>()
            + self
                .editable_region
                .iter()
                .map(|region| region.id.0.capacity())
                .sum::<usize>()
            + self
                .fold
                .iter()
                .map(|fold| {
                    fold.id.0.capacity()
                        + fold.end.block.0.capacity()
                        + fold.collapsed_suffix.as_ref().map_or(0, String::capacity)
                })
                .sum::<usize>()
            + self
                .gutter
                .iter()
                .map(|gutter| {
                    gutter.chunk.capacity() * size_of::<TextChunk>()
                        + gutter
                            .chunk
                            .iter()
                            .map(|chunk| chunk.text.capacity() + chunk.capture.capacity())
                            .sum::<usize>()
                })
                .sum::<usize>()
    }
}

impl TextRange {
    pub fn validate(&self, text: &BufferText) -> Result<(), ContractError> {
        if self.start > self.end {
            return Err(ContractError("range is reversed"));
        }
        for position in [self.start, self.end] {
            if position.row == text.row_count() && position.column == 0 {
                continue;
            }
            let boundary = text
                .row_boundary(position.row, position.column)
                .ok_or(ContractError("range row is outside block"))?;
            if !boundary {
                return Err(ContractError("range column is outside row or splits UTF-8"));
            }
        }
        Ok(())
    }
}

impl BufferBlock {
    /// Charge one retained block and every allocation it owns, excluding allocator bookkeeping.
    pub fn retained_bytes(&self) -> usize {
        std::mem::size_of::<Self>()
            + self.id.0.capacity()
            + self.text.allocated_bytes()
            + self.metadata.allocated_bytes()
    }

    pub fn validate(&self) -> Result<(), ContractError> {
        for line in &self.metadata.source_lines {
            if line.line == 0
                || line.path.is_empty()
                || self.text.row(line.row).is_none_or(|text| {
                    line.bytes > text.len() || !text.is_char_boundary(text.len() - line.bytes)
                })
                || line.context.iter().flatten().any(|neighbor| {
                    neighbor.line == 0 || neighbor.line.abs_diff(line.line) != 1
                })
            {
                return Err(ContractError("invalid source line navigation target"));
            }
        }
        if let Some(anchor) = &self.metadata.source_anchor
            && (anchor.owner.is_empty()
                || anchor.before.is_none() && anchor.after.is_none()
                || anchor
                    .before
                    .iter()
                    .chain(&anchor.after)
                    .any(|range| range.start >= range.end))
        {
            return Err(ContractError(
                "source navigation requires an owner and nonempty line bounds",
            ));
        }
        if self
            .metadata
            .status
            .as_ref()
            .is_some_and(|status| status.row >= self.text.row_count())
        {
            return Err(ContractError("status requires a physical row"));
        }
        if let Some(layout) = &self.metadata.layout {
            if layout.indent < 2 || layout.source_indent > layout.indent - 2 {
                return Err(ContractError(
                    "content indent must contain at least two cells",
                ));
            }
            if let Some(marker) = &layout.marker
                && (marker.text.chars().count() != 1
                    || marker.text.chars().any(char::is_control)
                    || marker.capture.is_empty())
            {
                return Err(ContractError(
                    "content marker requires one printable character and a capture",
                ));
            }
        }
        if self
            .metadata
            .marker_highlight
            .as_ref()
            .is_some_and(|capture| {
                capture.is_empty()
                    || self
                        .metadata
                        .layout
                        .as_ref()
                        .is_none_or(|layout| layout.marker.is_none())
            })
        {
            return Err(ContractError(
                "marker highlight requires an existing marker and a capture",
            ));
        }
        self.id.validate()?;
        if let Some(node) = &self.metadata.content_node {
            node.validate()?;
        }
        if let Some(node) = &self.metadata.node {
            node.id.validate()?;
            if let Some(parent) = &node.parent {
                parent.validate()?;
            }
            if node.generation > crate::MAX_COUNTER
                || node.content_revision > crate::MAX_COUNTER
                || node.order as u64 > crate::MAX_COUNTER
                || node.loaded_rows as u64 > crate::MAX_COUNTER
                || node.loaded_bytes as u64 > crate::MAX_COUNTER
            {
                return Err(ContractError(
                    "node revision exceeds the exact counter range",
                ));
            }
        }
        for section in &self.metadata.section {
            section.id.validate()?;
            if section.revision > crate::MAX_COUNTER {
                return Err(ContractError(
                    "section revision exceeds the exact counter range",
                ));
            }
        }
        for collapse in &self.metadata.collapse {
            collapse.id.validate()?;
            collapse.opening.block.validate()?;
        }
        for target in &self.metadata.target {
            target.id.validate()?;
            target.range.validate(&self.text)?;
        }
        let mut previous = TextPosition { row: 0, column: 0 };
        for segment in &self.metadata.markdown_segment {
            segment.display.validate(&self.text)?;
            if segment.display.start < previous
                || segment.display.start >= segment.display.end
                || segment.display.start.row != segment.display.end.row
                || segment.display.end.row >= self.text.row_count()
                || segment.source.start > segment.source.end
                || !segment.join.chars().all(char::is_whitespace)
            {
                return Err(ContractError("invalid Markdown projection segment"));
            }
            previous = segment.display.end;
        }
        for range in &self.metadata.thought {
            range.validate(&self.text)?;
        }
        for decoration in self
            .metadata
            .decoration
            .iter()
            .chain(&self.metadata.visible_decoration)
            .chain(&self.metadata.source_highlight)
        {
            decoration.range.validate(&self.text)?;
            if decoration.capture.is_empty() {
                return Err(ContractError("capture name must not be empty"));
            }
        }
        for conceal in &self.metadata.conceal {
            conceal.range.validate(&self.text)?;
            if conceal.replacement.chars().count() > 1
                || conceal.replacement.chars().any(char::is_control)
            {
                return Err(ContractError(
                    "conceal replacement must be empty or one printable character",
                ));
            }
        }
        for overlay in &self.metadata.source_overlay {
            overlay.range.validate(&self.text)?;
            if overlay.range.start.row != overlay.range.end.row
                || overlay.range.start.row >= self.text.row_count()
                || overlay.text.is_empty()
                || overlay.text.chars().any(char::is_control)
                || overlay.capture.is_empty()
            {
                return Err(ContractError(
                    "source overlay requires a physical row range and printable text",
                ));
            }
        }
        for (index, region) in self.metadata.editable_region.iter().enumerate() {
            region.id.validate()?;
            region.revision.validate()?;
            region.sequence.validate()?;
            region.range.validate(&self.text)?;
            for previous in &self.metadata.editable_region[..index] {
                if region.id == previous.id
                    || (region.range.start < previous.range.end
                        && previous.range.start < region.range.end)
                {
                    return Err(ContractError("editable regions overlap or repeat identity"));
                }
            }
        }
        for fold in &self.metadata.fold {
            fold.id.validate()?;
            if fold
                .collapsed_suffix
                .as_ref()
                .is_some_and(|suffix| suffix.chars().any(char::is_control))
            {
                return Err(ContractError("fold summary suffix requires printable text"));
            }
            fold.end.block.validate()?;
            TextRange {
                start: fold.start,
                end: fold.start,
            }
            .validate(&self.text)?;
        }
        let mut gap_rows = std::collections::HashSet::new();
        let mut gap_ids = std::collections::HashSet::new();
        for gap in &self.metadata.gaps {
            if gap.row >= self.text.row_count()
                || gap.remaining == 0
                || !(gap.up || gap.down)
                || gap.id.is_empty()
                || gap.id.chars().any(char::is_control)
                || !gap_rows.insert(gap.row)
                || !gap_ids.insert(&gap.id)
            {
                return Err(ContractError("invalid or duplicate diff gap"));
            }
        }
        for gutter in &self.metadata.gutter {
            TextRange {
                start: gutter.position,
                end: gutter.position,
            }
            .validate(&self.text)?;
            if gutter.position.row == self.text.row_count() {
                return Err(ContractError("gutter requires a physical row"));
            }
            for chunk in &gutter.chunk {
                if chunk.text.contains(['\n', '\0']) || chunk.capture.is_empty() {
                    return Err(ContractError("gutter chunk has invalid text or capture"));
                }
            }
        }
        for clock in &self.metadata.clocks {
            let position = TextPosition {
                row: clock.row,
                column: clock.column,
            };
            TextRange {
                start: position,
                end: position,
            }
            .validate(&self.text)?;
            if clock.row >= self.text.row_count()
                || (clock.started_at_ms.is_none() && clock.countdown_to_ms.is_none())
                || clock.prefix.chars().any(char::is_control)
                || clock.suffix.chars().any(char::is_control)
                || clock.width.is_some_and(|width| width == 0 || width > 32)
                || clock.capture.is_empty()
            {
                return Err(ContractError("invalid live clock metadata"));
            }
        }
        Ok(())
    }

    pub fn target_at(&self, position: TextPosition) -> Option<&TargetId> {
        self.metadata
            .target
            .iter()
            .find(|target| target.range.start <= position && position < target.range.end)
            .map(|target| &target.id)
    }
}
