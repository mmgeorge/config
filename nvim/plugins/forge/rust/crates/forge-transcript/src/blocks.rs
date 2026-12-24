use std::collections::HashMap;

use crate::error::Result;
use forge_buffer::block::{
    BlockMetadata, BufferBlock, Conceal, ContentLayout, Decoration, FoldRange, LiveClock,
    TargetRange, TextChunk, TextPosition, TextRange,
};
use forge_buffer::identity::{BlockId, FoldId, TargetId};
use forge_buffer::node::{NodeDisplay, NodeKind, NodeState};
use forge_buffer::text::BufferText;
use forge_buffer::width::LayoutWidth;
use forge_markdown::markdown::{MarkdownRenderer, RenderedMarkdown};

use super::duration::tool_duration;
use super::tool_output::{ToolOutputPreview, ToolOutputView};

/// Limit response previews to three display rows.
pub(crate) const RESPONSE_LINES: usize = 3;

/// Recognize source icons that occupy the shared transcript marker column.
const HEADING_MARKERS: [&str; 4] = ["▸", "◇", "●", "≡"];

/// Captures a tool heading's presentation independently of its output body.
#[derive(Clone, Copy)]
pub struct ToolHeading<'call> {
    pub kind: &'call str,
    pub shell: Option<&'call str>,
    pub elapsed_ms: Option<u64>,
    /// Live clock `(started_at_ms, base_elapsed_ms)` when the call ticks locally in the editor.
    pub live_clock: Option<(i64, u64)>,
    /// Typed lifecycle that selects the row marker; display strings never decide it.
    pub state: forge_exchange::turn::ToolState,
    pub title: &'call str,
    pub expanded: bool,
}

impl<'call> ToolHeading<'call> {
    /// Describe a retained call at one instant on its own clock.
    pub fn of(
        call: &'call forge_exchange::turn::ToolCall,
        now: forge_exchange::turn::ToolInstant,
        expanded: bool,
    ) -> Self {
        Self {
            kind: &call.kind,
            shell: call.command_shell.as_deref(),
            elapsed_ms: call.elapsed_ms(now),
            live_clock: None,
            state: call.state(),
            title: &call.title,
            expanded,
        }
    }

    /// Attach a local live clock when this running call's exchange clock is ticking.
    pub fn with_live_clock(mut self, now_ms: i64, ticking: bool) -> Self {
        if ticking
            && self.state == forge_exchange::turn::ToolState::Running
            && let Some(elapsed_ms) = self.elapsed_ms
        {
            self.live_clock = Some((now_ms, elapsed_ms));
        }
        self
    }
}

/// Build the independent command heading without retaining an output body.
pub fn tool_header<'width>(
    width: impl Into<LayoutWidth<'width>>,
    id: BlockId,
    target: TargetId,
    heading: ToolHeading<'_>,
) -> Result<BufferBlock> {
    let empty = ToolOutputPreview {
        row: Vec::new(),
        hidden_rows: 0,
        total_rows: 0,
    };
    let mut block = tool_preview(width, id, target, heading, &empty)?;
    let rows = block
        .metadata
        .decoration
        .iter()
        .find(|span| span.capture == "ForgeHarnessOutput")
        .map_or(block.text.row_count(), |span| span.range.start.row);
    block.text = BufferText::from_rows(block.text.slice(0..rows)?)?;
    block
        .metadata
        .decoration
        .retain(|span| span.capture != "ForgeHarnessOutput");
    block.metadata.target[0].range.end.row = rows;
    Ok(block)
}

/// Project one stable output chunk only while its individual tool is expanded.
pub fn tool_body<'width>(
    width: impl Into<LayoutWidth<'width>>,
    call_id: &super::identity::DisplayId,
    output: &ToolOutputView,
    expanded: bool,
    chunk: usize,
) -> Result<BufferBlock> {
    let profile = width.into();
    profile.validate()?;
    let id = if chunk == 0 {
        format!("{call_id}:preview")
    } else {
        format!("{call_id}:output:{chunk}")
    };
    if expanded && output.is_check_log() {
        let source: Vec<_> = output
            .inline_chunk(chunk)?
            .into_iter()
            .map(str::to_owned)
            .collect();
        let rows = if source.is_empty() {
            vec!["└  no output".into()]
        } else {
            source
                .iter()
                .enumerate()
                .map(|(index, text)| {
                    let prefix = if index == 0 { "└  " } else { "   " };
                    format!("{prefix}{text}")
                })
                .collect()
        };
        let mut block = output_block(BlockId(id), rows)?;
        let structured_rows = output.structured_rows().min(source.len());
        if structured_rows > 0 {
            let mut decorations = super::tool_output::json_decorations(&source[..structured_rows], 0, 3);
            for decoration in &mut decorations {
                if decoration.range.start.row == 0 {
                    decoration.range.start.column += "└".len() - 1;
                }
                if decoration.range.end.row == 0 {
                    decoration.range.end.column += "└".len() - 1;
                }
            }
            block.metadata.decoration.extend(decorations);
        }
        return Ok(block);
    }
    let rows = if expanded {
        let source = output.inline_chunk(chunk)?;
        let mut rows = if chunk == 0 {
            output.header().map_or(Ok(Vec::new()), |(header, _)| {
                tool_source_rows(profile, &header.kind, &header.title)
            })?
        } else {
            Vec::new()
        };
        if source.is_empty() && chunk == 0 {
            rows.extend(tool_body_rows(profile, "no output", rows.is_empty())?);
        } else {
            for (index, text) in source.into_iter().enumerate() {
                let branch = rows.is_empty() && chunk == 0 && index == 0;
                rows.extend(tool_body_rows(profile, text, branch)?);
            }
        }
        rows
    } else {
        Vec::new()
    };
    output_block(BlockId(id), rows)
}

/// Close an expanded tool body with how the call ended, when it did not succeed.
pub fn tool_hidden<'width>(
    width: impl Into<LayoutWidth<'width>>,
    call_id: &super::identity::DisplayId,
    output: &ToolOutputView,
    expanded: bool,
) -> Result<BufferBlock> {
    let profile = width.into();
    profile.validate()?;
    let rows = match output.outcome().filter(|_| expanded) {
        Some(outcome) => tool_body_rows(profile, outcome, false)?,
        None => Vec::new(),
    };
    output_block(BlockId(format!("{call_id}:hidden")), rows)
}

fn output_block(id: BlockId, rows: Vec<String>) -> Result<BufferBlock> {
    let text = BufferText::from_rows(rows)?;
    let call =
        id.0.strip_suffix(":preview")
            .or_else(|| id.0.split_once(":output:").map(|(call, _)| call))
            .or_else(|| id.0.strip_suffix(":hidden"));
    let content_node = call.map(|call| forge_buffer::identity::FoldId(format!("{call}:tool")));
    let mut block = BufferBlock {
        id,
        text,
        metadata: BlockMetadata {
            content_node,
            ..Default::default()
        },
    };
    if block.text.row_count() > 0 {
        let range = TextRange {
            start: TextPosition { row: 0, column: 0 },
            end: TextPosition {
                row: block.text.row_count(),
                column: 0,
            },
        };
        block.metadata.target.push(TargetRange {
            id: TargetId(format!("{}:tool", block.id.0)),
            range: range.clone(),
        });
        block.metadata.decoration.push(Decoration {
            range,
            capture: "ForgeHarnessOutput".into(),
            priority: 100,
        });
    }
    Ok(block)
}
/// Refresh an existing tool heading while preserving its presentation identity.
pub fn refresh_tool_heading<'width>(
    width: impl Into<LayoutWidth<'width>>,
    previous: &BufferBlock,
    heading: ToolHeading<'_>,
) -> Result<BufferBlock> {
    let mut block = tool_header(
        width,
        previous.id.clone(),
        previous.metadata.target[0].id.clone(),
        heading,
    )?;
    block.metadata.layout = previous.metadata.layout.clone();
    block.metadata.fold = previous.metadata.fold.clone();
    block.metadata.node = previous.metadata.node.clone();
    block.metadata.content_node = previous.metadata.content_node.clone();
    block.metadata.transcript_exchange = previous.metadata.transcript_exchange.clone();
    for fold in &mut block.metadata.fold {
        if fold.end.block == block.id && fold.end.position.row == previous.text.row_count() {
            fold.end.position.row = block.text.row_count();
        }
    }
    Ok(block)
}

/// Render user input with the default access style.
pub fn prompt(id: BlockId, source: &str) -> Result<BufferBlock> {
    prompt_with_access(id, source, None)
}

/// Style the prompt by its dispatch policy while keeping its navigation marker.
pub fn prompt_with_access(
    id: BlockId,
    source: &str,
    access_label: Option<&str>,
) -> Result<BufferBlock> {
    input_row(id, source, "ForgeHarnessPrompt", access_label)
}

/// Render user input that reached the provider without a report that the model read it.
///
/// The row keeps prompt styling, but its marker uses `ForgeHarnessUnconfirmedPrompt`, which
/// links to the prompt highlight, because the editor's response reveal anchors on
/// `ForgeHarnessPrompt` markers as the input that started the reply being read.
pub fn unconfirmed_prompt(id: BlockId, source: &str) -> Result<BufferBlock> {
    unconfirmed_prompt_with_access(id, source, None)
}

/// Apply the receiving turn's prompt color to an unconfirmed input.
pub fn unconfirmed_prompt_with_access(
    id: BlockId,
    source: &str,
    access_label: Option<&str>,
) -> Result<BufferBlock> {
    input_row(id, source, "ForgeHarnessUnconfirmedPrompt", access_label)
}

fn input_row(
    id: BlockId,
    source: &str,
    marker: &str,
    access_label: Option<&str>,
) -> Result<BufferBlock> {
    // The concealed marker moves into the sign column, which indents every display row.
    let line = format!("● {source}");
    id.validate()?;
    let mut block = BufferBlock {
        id,
        text: BufferText::from_rows(line.split('\n'))?,
        metadata: BlockMetadata::default(),
    };
    let highlight = if matches!(access_label, Some("r" | "rx")) {
        block.metadata.marker_highlight = Some("ForgeHarnessReadOnlyPrompt".into());
        "ForgeHarnessReadOnlyPrompt"
    } else {
        "ForgeHarnessPrompt"
    };
    block.metadata.decoration.push(Decoration {
        range: TextRange {
            start: TextPosition { row: 0, column: 0 },
            end: TextPosition {
                row: block.text.row_count(),
                column: 0,
            },
        },
        capture: highlight.into(),
        priority: 100,
    });
    heading_marker(&mut block, marker);
    block.metadata.node = Some(forge_buffer::node::NodeState::new(
        forge_buffer::identity::FoldId(block.id.0.clone()),
        forge_buffer::node::NodeKind::Message,
        forge_buffer::node::NodeDisplay::Preview,
    ));
    Ok(block)
}

/// Render a Markdown response with its response marker.
pub fn response<'width>(
    width: impl Into<LayoutWidth<'width>>,
    id: BlockId,
    source: &str,
    math: Option<&HashMap<String, String>>,
) -> Result<RenderedMarkdown> {
    let profile = width.into();
    let mut rendered = render_markdown(profile, id, source.trim_end_matches(['\r', '\n']), math)?;
    forge_diff_view::view::illustration::render_fences(&mut rendered)?;
    rendered.block.metadata.preview_rows = signed_rows(&rendered, profile)?;
    rendered.block.metadata.markdown = true;
    rendered.block.metadata.layout = Some(ContentLayout {
        indent: 2,
        marker: Some(TextChunk {
            text: "●".into(),
            capture: "ForgeHarnessResponse".into(),
        }),
        source_indent: 0,
    });
    Ok(rendered)
}

/// Choose changes within a single parsed fence, ignoring unified diff file headers.
pub(crate) fn signed_rows(rendered: &RenderedMarkdown, width: LayoutWidth<'_>) -> Result<Vec<usize>> {
    for fence in &rendered.code {
        if !matches!(fence.language.as_str(), "diff" | "text")
            && !fence.language.starts_with("diff:")
        {
            continue;
        }
        let mut selected = Vec::new();
        let mut remaining = RESPONSE_LINES;
        let mut first_sign = None;
        let mut in_hunk = false;
        for row in &fence.row {
            let text = if in_hunk {
                row.text.as_str()
            } else {
                row.text.trim_start()
            };
            if text.starts_with("@@ ") {
                in_hunk = true;
                continue;
            }
            if !in_hunk && (text.starts_with("--- ") || text.starts_with("+++ ")) {
                continue;
            }
            let Some(sign @ ('+' | '-' | '~')) = text.chars().next() else {
                continue;
            };
            if sign == '~' && fence.language == "text" {
                continue;
            }
            if first_sign == Some(sign) {
                continue;
            }
            let index = row.position.row;
            let measured = width.wrapped_row_preview(&rendered.block.text, index, 0, remaining)?;
            if !measured.more {
                selected.push(index);
                remaining -= measured.rows;
            }
            if first_sign.is_some() || remaining == 0 {
                break;
            }
            first_sign = Some(sign);
        }
        if !selected.is_empty() {
            return Ok(selected);
        }
    }
    Ok(Vec::new())
}

/// Render a Markdown commentary row with its commentary marker.
pub fn commentary<'width>(
    width: impl Into<LayoutWidth<'width>>,
    id: BlockId,
    source: &str,
    math: Option<&HashMap<String, String>>,
) -> Result<RenderedMarkdown> {
    let profile = width.into();
    let mut rendered = render_markdown(profile, id, source.trim_end_matches(['\r', '\n']), math)?;
    let block = &mut rendered.block;
    block.metadata.markdown = true;
    block.metadata.layout = Some(ContentLayout {
        indent: 2,
        source_indent: 0,
        marker: Some(TextChunk {
            text: "○".into(),
            capture: "ForgeHarnessCommentary".into(),
        }),
    });
    block.metadata.decoration.push(Decoration {
        range: TextRange {
            start: TextPosition { row: 0, column: 0 },
            end: TextPosition {
                row: block.text.row_count(),
                column: 0,
            },
        },
        capture: "ForgeHarnessCommentary".into(),
        priority: 50,
    });
    Ok(rendered)
}

/// Render transcript Markdown with optional precomputed math substitutions.
pub fn render_markdown<'width>(
    width: impl Into<LayoutWidth<'width>>,
    id: BlockId,
    source: &str,
    math: Option<&HashMap<String, String>>,
) -> Result<RenderedMarkdown> {
    let profile = width.into();
    Ok(match math {
        Some(math) => MarkdownRenderer::render_transcript_with_math(id, source, profile, math)?,
        None => MarkdownRenderer::render_transcript(id, source, profile)?,
    })
}

/// Wrap a literal row under the specified indent.
pub fn literal<'width>(
    width: impl Into<LayoutWidth<'width>>,
    id: BlockId,
    source: &str,
    indent: usize,
) -> Result<BufferBlock> {
    let profile = width.into();
    profile.validate()?;
    id.validate()?;
    let block = BufferBlock {
        id,
        text: BufferText::from_rows(
            profile.wrap_plain(source, indent.min(profile.columns() - 1))?,
        )?,
        metadata: BlockMetadata::default(),
    };
    Ok(block)
}

/// Mark the boundary between inherited history and the fork's own messages.
pub fn fork_divider<'width>(
    width: impl Into<LayoutWidth<'width>>,
    id: BlockId,
    parent: &str,
    age: &str,
) -> Result<BufferBlock> {
    let width = width.into();
    let parent = parent.replace(['\t', '\r', '\n'], " ");
    let suffix = format!(" · {age}");
    let fixed = width.cells("─ Forked from  ─", 0)?;
    let with_age = fixed + width.cells(&suffix, 0)?;
    let label = if width.columns() > with_age {
        let name = width.inset(with_age).clip_plain(&parent, "…")?;
        format!("Forked from {name}{suffix}")
    } else {
        width.clip_plain(&format!("Forked from {parent}"), "…")?
    };
    let spare = width.columns() - width.cells(&label, 0)?;
    let rule = width.cells("─", 0)?.max(1);
    let line = if spare >= 2 * rule + 2 {
        let count = (spare - 2) / rule;
        let left = "─".repeat(count / 2);
        let right = "─".repeat(count - count / 2);
        format!("{left} {label} {right}")
    } else {
        label
    };
    let mut block = literal(width, id, &line, 0)?;
    append_decoration(&mut block, 0, 0, line.len(), "ForgeMuted");
    Ok(block)
}

/// Render the visible heading of a notice, with wrapped rows aligned under its label.
pub fn notice_heading<'width>(
    width: impl Into<LayoutWidth<'width>>,
    id: BlockId,
    label: &str,
) -> Result<BufferBlock> {
    let mut block = literal(width, id, &format!("◇ {label}"), 2)?;
    heading_marker(&mut block, "ForgeText");
    Ok(block)
}

/// Present the action before the reason without changing the recorded continuation.
pub fn continuation_heading(reason: &str) -> &str {
    match reason {
        "The planning exchange ended without submitting a plan" => {
            "Continuing plan: The previous exchange ended without submitting a plan"
        }
        "The active task requires another exchange" => "Continuing goal",
        "The accepted plan requires another execution phase" => {
            "Continuing execution: The accepted plan requires another phase"
        }
        "The task was resumed" => "Task resumed",
        "The selected workflow was continued" => "Continuing selected workflow",
        _ => reason,
    }
}

/// Move a heading glyph into the marker column.
pub fn heading_marker(block: &mut BufferBlock, capture: &str) {
    if let Some(marker) = block.text.row(0).and_then(|row| {
        HEADING_MARKERS
            .iter()
            .copied()
            .find(|marker| row.starts_with(&format!("{marker} ")))
    }) {
        block.metadata.layout = Some(ContentLayout {
            indent: 2,
            source_indent: 0,
            marker: Some(TextChunk {
                text: marker.into(),
                capture: capture.into(),
            }),
        });
        block.metadata.conceal.push(Conceal {
            range: TextRange {
                start: TextPosition { row: 0, column: 0 },
                end: TextPosition {
                    row: 0,
                    column: marker.len() + 1,
                },
            },
            replacement: String::new(),
            line: false,
            priority: 100,
        });
    }
}

/// Apply prompt styling to a saved question answer heading or discussion row.
pub fn question_prompt(block: &mut BufferBlock) {
    heading_marker(block, "ForgeHarnessPrompt");
    block.metadata.decoration.push(Decoration {
        range: TextRange {
            start: TextPosition { row: 0, column: 0 },
            end: TextPosition {
                row: block.text.row_count(),
                column: 0,
            },
        },
        capture: "ForgeHarnessPrompt".into(),
        priority: 100,
    });
}

/// Preserve read icons, tool dots and diff hunk labels on expandable rows.
pub fn fold_marker(block: &mut BufferBlock) {
    let layout = block.metadata.layout.get_or_insert(ContentLayout {
        indent: 2,
        source_indent: 0,
        marker: None,
    });
    fold_layout_marker(&block.text, layout);
}

/// Select the marker used by the folded layout.
pub fn fold_layout_marker(text: &forge_buffer::text::BufferText, layout: &mut ContentLayout) {
    if layout
        .marker
        .as_ref()
        .is_some_and(|marker| marker.text == "≡")
    {
        return;
    }
    let mut heading = text
        .row_fragments(0)
        .into_iter()
        .flatten()
        .flat_map(str::chars)
        .skip_while(|character| character.is_whitespace());
    let first = heading.next();
    if first == Some('•') || (first == Some('@') && heading.next() == Some('@')) {
        return;
    }
    let capture = layout
        .marker
        .as_ref()
        .map_or("ForgeText", |marker| marker.capture.as_str())
        .to_owned();
    layout.marker = Some(TextChunk {
        text: "▸".into(),
        capture,
    });
}

/// Gives wrapped events a closed fold while retaining their complete source and actions.
///
/// The fold starts after `heading_rows`, which stay visible: one row for an event whose whole
/// text may fold behind its first line, or every wrapped row of a heading that must stay whole.
/// Add a fold for a multiline event that can collapse.
pub fn prepare_event(block: &mut BufferBlock, heading_rows: usize) {
    if block.text.row_count() <= heading_rows.max(1)
        || block.metadata.node.is_some()
        || !block.metadata.fold.is_empty()
        || block
            .metadata
            .layout
            .as_ref()
            .and_then(|layout| layout.marker.as_ref())
            .is_none_or(|marker| !matches!(marker.text.as_str(), "◇" | "≡"))
    {
        return;
    }
    let identity = FoldId(block.id.0.clone());
    block.metadata.fold.push(FoldRange::within_block(
        block,
        identity.clone(),
        TextPosition {
            row: heading_rows.max(1),
            column: 0,
        },
        true,
    ));
    block.metadata.node = Some(NodeState::new(
        identity,
        NodeKind::Group,
        NodeDisplay::Heading,
    ));
    fold_marker(block);
}

/// Synchronize the source glyph with the fold marker without shifting byte coordinates.
pub fn resolve_marker(block: &mut BufferBlock) -> Result<()> {
    let Some(marker) = block
        .metadata
        .layout
        .as_mut()
        .and_then(|layout| layout.marker.as_mut())
    else {
        return Ok(());
    };
    if marker.text == "▸" && block.metadata.fold.is_empty() {
        marker.text = "◇".into();
    }
    let Some(first) = block.text.row(0) else {
        return Ok(());
    };
    if let Some(source_marker) = HEADING_MARKERS
        .iter()
        .find(|prefix| first.starts_with(&format!("{prefix} ")))
        && !first.starts_with(&marker.text)
    {
        let mut rows = block
            .text
            .wire_rows()
            .iter()
            .map(|row| (*row).to_owned())
            .collect::<Vec<_>>();
        rows[0].replace_range(..source_marker.len(), &marker.text);
        block.text = BufferText::from_rows(rows)?;
    }
    Ok(())
}

/// Render a call's elapsed time and output without changing its saved title or output.
pub fn tool_preview<'width>(
    width: impl Into<LayoutWidth<'width>>,
    id: BlockId,
    target: TargetId,
    heading: ToolHeading<'_>,
    output: &ToolOutputPreview<'_>,
) -> Result<BufferBlock> {
    let profile = width.into();
    profile.validate()?;
    let ToolHeading {
        shell,
        kind,
        elapsed_ms,
        live_clock,
        state,
        title,
        expanded,
    } = heading;
    id.validate()?;
    target.validate()?;
    let status = match state {
        forge_exchange::turn::ToolState::Interrupted => " · Interrupted",
        forge_exchange::turn::ToolState::Unknown => " · Unknown",
        _ => "",
    };
    let mut row = vec![tool_heading(
        profile,
        kind,
        title,
        elapsed_ms,
        live_clock.is_some(),
        shell,
        status,
    )?];
    let title_rows = row.len();
    if expanded {
        row.extend(tool_source_rows(profile, kind, title)?);
    }
    row.extend(tool_output_rows(profile, output, expanded)?);
    let text = BufferText::from_rows(row)?;
    let range = TextRange {
        start: TextPosition { row: 0, column: 0 },
        end: TextPosition {
            row: text.row_count(),
            column: 0,
        },
    };
    range.validate(&text)?;
    let mut clocks = Vec::new();
    if let Some((started_at_ms, base_elapsed_ms)) = live_clock
        && let Some(first_row) = text.row(0)
    {
        if kind == "check" {
            clocks.push(LiveClock {
                row: 0,
                column: first_row.len(),
                started_at_ms: Some(started_at_ms),
                base_elapsed_ms,
                countdown_to_ms: None,
                prefix: " · ".into(),
                suffix: String::new(),
                width: None,
                capture: "ForgeText".into(),
            });
        } else if let Some(index) = first_row.find("• ") {
            clocks.push(LiveClock {
                row: 0,
                column: index + "• ".len(),
                started_at_ms: Some(started_at_ms),
                base_elapsed_ms,
                countdown_to_ms: None,
                prefix: String::new(),
                suffix: " ".into(),
                width: Some(5),
                capture: "ForgeText".into(),
            });
        }
    }
    let mut block = BufferBlock {
        id,
        text,
        metadata: BlockMetadata {
            target: vec![TargetRange { id: target, range }],
            clocks,
            ..BlockMetadata::default()
        },
    };
    decorate_tool_heading(&mut block, title_rows, kind, state, live_clock.is_some());
    heading_marker(&mut block, "ForgeText");
    if block.text.row_count() > title_rows {
        block.metadata.decoration.push(Decoration {
            range: TextRange {
                start: TextPosition {
                    row: title_rows,
                    column: 0,
                },
                end: TextPosition {
                    row: block.text.row_count(),
                    column: 0,
                },
            },
            capture: "ForgeHarnessOutput".into(),
            priority: 100,
        });
    }
    Ok(block)
}

fn tool_output_rows(
    profile: LayoutWidth<'_>,
    output: &ToolOutputPreview<'_>,
    expanded: bool,
) -> Result<Vec<String>> {
    if expanded {
        let mut row = Vec::new();
        for (index, text) in output.row.iter().enumerate() {
            row.extend(tool_body_rows(profile, text, index == 0)?);
        }
        if row.is_empty() {
            row.extend(tool_body_rows(profile, "no output", true)?);
        }
        return Ok(row);
    }
    Ok(Vec::new())
}

/// Wraps body content before adding its marker so long tokens cannot strand the marker.
fn tool_body_rows(profile: LayoutWidth<'_>, text: &str, branch: bool) -> Result<Vec<String>> {
    let margin = 3.min(profile.columns() - 1);
    Ok(profile
        .inset(margin)
        .wrap_plain(text, 0)?
        .into_iter()
        .enumerate()
        .map(|(index, text)| {
            let prefix = if branch && index == 0 && margin == 3 {
                "└  ".into()
            } else {
                " ".repeat(margin)
            };
            format!("{prefix}{text}")
        })
        .collect())
}

/// Name a call as its row does: a command by its summary or unwrapped source, without the
/// provider's shell wrapper, and any other call by its title, on one line.
pub fn tool_display_title(kind: &str, title: &str, shell: Option<&str>) -> String {
    let display = matches!(kind, "command" | "check").then(|| {
        forge_shell::command::display_command(
            title,
            shell
                .map(forge_shell::shell::CommandShell::from_executable)
                .unwrap_or_default(),
        )
    });
    let summary = if kind == "command" {
        display.as_ref().and_then(|display| display.summary())
    } else {
        None
    };
    let title = summary.as_deref().unwrap_or_else(|| {
        display
            .as_ref()
            .map_or(title, |display| display.source.as_str())
    });
    title.split_whitespace().collect::<Vec<_>>().join(" ")
}

/// Formats a bounded display title without changing the retained provider call.
///
/// A shell command's title is the command itself, so a command that never executed, such as a
/// denied one, names its tool where the duration column shows `—`; without the name the column
/// read as an empty gap before the dash.
fn tool_heading(
    profile: LayoutWidth<'_>,
    kind: &str,
    title: &str,
    elapsed_ms: Option<u64>,
    live_clock: bool,
    shell: Option<&str>,
    status: &str,
) -> Result<String> {
    let profile = if live_clock {
        profile.inset(7.min(profile.columns().saturating_sub(4)))
    } else {
        profile
    };
    let status_width = profile.cells(status, 0)?;
    let (profile, status) = if status_width <= profile.columns().saturating_sub(4) {
        (profile.inset(status_width), status)
    } else {
        (profile, "")
    };
    let normalized = tool_display_title(kind, title, shell);
    let full = if live_clock {
        if kind == "check" {
            format!("▸ {normalized}")
        } else {
            format!("• {normalized}")
        }
    } else {
        let duration = tool_duration(elapsed_ms);
        if kind == "check" && elapsed_ms.is_none() {
            format!("▸ {normalized}")
        } else if kind == "check" {
            format!("▸ {normalized} · {}", duration.trim())
        } else if kind == "command" && elapsed_ms.is_none() {
            format!("• Shell {} {normalized}", duration.trim())
        } else {
            format!("• {duration} {normalized}")
        }
    };
    if profile.cells(&full, 0)? <= profile.columns() {
        return Ok(full + status);
    }
    let mut prefix = String::new();
    let mut closing = Vec::new();
    let mut quoted = false;
    let mut escaped = false;
    let mut best = "…".to_owned();
    for character in full.chars() {
        prefix.push(character);
        if kind == "tool_call" {
            if quoted {
                if escaped {
                    escaped = false;
                } else if character == '\\' {
                    escaped = true;
                } else if character == '"' {
                    quoted = false;
                }
            } else {
                match character {
                    '"' => quoted = true,
                    '(' => closing.push(')'),
                    '{' => closing.push('}'),
                    '[' => closing.push(']'),
                    ')' | '}' | ']' => {
                        closing.pop();
                    }
                    _ => {}
                }
            }
        }
        if escaped {
            continue;
        }
        let suffix: String = closing.iter().rev().collect();
        let candidate = format!("{prefix}…{}{suffix}", if quoted { "\"" } else { "" });
        if profile.cells(&candidate, 0)? > profile.columns() {
            break;
        }
        best = candidate;
    }
    Ok(best + status)
}

fn tool_source_rows(profile: LayoutWidth<'_>, kind: &str, title: &str) -> Result<Vec<String>> {
    if kind == "tool_call" && title.contains('(') {
        return tool_body_rows(profile, &format!("Call: {title}"), true);
    }
    if kind != "command" {
        return Ok(Vec::new());
    }
    let display =
        forge_shell::command::display_command(title, forge_shell::shell::CommandShell::default());
    if display.summary().is_none() {
        return Ok(Vec::new());
    }
    tool_body_rows(profile, &format!("Command: {title}"), true)
}

/// Color the row marker by the call's outcome; a stopped call is neither a success nor a failure.
fn decorate_tool_heading(
    block: &mut BufferBlock,
    title_rows: usize,
    kind: &str,
    state: forge_exchange::turn::ToolState,
    has_live_clock: bool,
) {
    use forge_exchange::turn::ToolState;
    if let Some(column) = block.text.row(0).and_then(|text| text.find('•')) {
        block.metadata.decoration.push(Decoration {
            range: TextRange {
                start: TextPosition { row: 0, column },
                end: TextPosition {
                    row: 0,
                    column: column + '•'.len_utf8(),
                },
            },
            capture: match state {
                ToolState::Denied => "ForgeHarnessToolDenied",
                ToolState::Failed => "ForgeHarnessToolFailure",
                ToolState::Cancelled => "ForgeHarnessToolCancelled",
                ToolState::Interrupted | ToolState::Unknown => "ForgeHarnessToolInterrupted",
                ToolState::Running | ToolState::Completed => "ForgeHarnessToolSuccess",
            }
            .into(),
            priority: 100,
        });
    }
    match kind {
        "command" => decorate_command(block, title_rows, has_live_clock),
        "tool_call" => decorate_tool_call(block, title_rows, has_live_clock),
        _ => {}
    }
}

/// Skips the padded duration column so timing text never receives command or MCP styling.
fn tool_content_start(text: &str, has_live_clock: bool) -> usize {
    if has_live_clock {
        return text.find("• ").map_or(0, |index| index + "• ".len());
    }
    let after_bullet = text.split_once("• ").map(|(_, tail)| tail).unwrap_or("");
    let title = after_bullet
        .trim_start()
        .split_once(char::is_whitespace)
        .map(|(_, title)| title.trim_start())
        .unwrap_or("");
    text.len() - title.len()
}

fn decorate_command(block: &mut BufferBlock, title_rows: usize, has_live_clock: bool) {
    let mut expects_command = true;
    for row in 0..title_rows {
        let Some(text) = block.text.row(row).map(str::to_owned) else {
            continue;
        };
        let content_start = if row == 0 {
            tool_content_start(&text, has_live_clock)
        } else {
            text.len() - text.trim_start().len()
        };
        for (start, token) in whitespace_tokens(&text[content_start..]) {
            let capture = if expects_command {
                "ForgeHarnessCommand"
            } else if token.starts_with('-') {
                "ForgeHarnessOption"
            } else {
                "ForgeHarnessArgument"
            };
            let start = content_start + start;
            block.metadata.decoration.push(Decoration {
                range: TextRange {
                    start: TextPosition { row, column: start },
                    end: TextPosition {
                        row,
                        column: start + token.len(),
                    },
                },
                capture: capture.into(),
                priority: 110,
            });
            expects_command = matches!(token, "|" | ";" | "&&");
        }
    }
}

fn decorate_tool_call(block: &mut BufferBlock, title_rows: usize, has_live_clock: bool) {
    let mut in_arguments = false;
    for row in 0..title_rows {
        let Some(text) = block.text.row(row).map(str::to_owned) else {
            continue;
        };
        let content_start = if row == 0 {
            tool_content_start(&text, has_live_clock)
        } else {
            text.len() - text.trim_start().len()
        };
        let content = &text[content_start..];
        let open = content.find('(');
        let close = content.rfind(')');
        if !in_arguments {
            let name_end = open.unwrap_or(content.len());
            if name_end > 0 {
                append_decoration(
                    block,
                    row,
                    content_start,
                    content_start + name_end,
                    "ForgeHarnessMcpName",
                );
            }
            if let Some(open) = open {
                in_arguments = true;
                let argument_start = open + 1;
                let argument_end = close.unwrap_or(content.len());
                if argument_end > argument_start {
                    append_decoration(
                        block,
                        row,
                        content_start + argument_start,
                        content_start + argument_end,
                        "ForgeHarnessMcpArguments",
                    );
                }
            }
        } else {
            let argument_end = close.unwrap_or(content.len());
            if argument_end > 0 {
                append_decoration(
                    block,
                    row,
                    content_start,
                    content_start + argument_end,
                    "ForgeHarnessMcpArguments",
                );
            }
        }
        if close.is_some() {
            in_arguments = false;
        }
    }
}

fn whitespace_tokens(text: &str) -> Vec<(usize, &str)> {
    let mut token = Vec::new();
    let mut start = None;
    for (column, character) in text.char_indices() {
        if character.is_whitespace() {
            if let Some(start) = start.take() {
                token.push((start, &text[start..column]));
            }
        } else if start.is_none() {
            start = Some(column);
        }
    }
    if let Some(start) = start {
        token.push((start, &text[start..]));
    }
    token
}

fn append_decoration(block: &mut BufferBlock, row: usize, start: usize, end: usize, capture: &str) {
    block.metadata.decoration.push(Decoration {
        range: TextRange {
            start: TextPosition { row, column: start },
            end: TextPosition { row, column: end },
        },
        capture: capture.into(),
        priority: 110,
    });
}
