use crate::error::Result;
use forge_buffer::block::{BufferBlock, Decoration, TextPosition, TextRange};
use forge_buffer::identity::BlockId;
use forge_buffer::text::BufferText;
use forge_buffer::width::WidthProfile;
use std::borrow::Cow;
pub struct StagingRow<'source> {
    pub text: Cow<'source, str>,
    pub failed: bool,
}

/// Build one replacement so a failed layout cannot publish a partial staging section.
pub fn render<'source>(
    id: &str,
    width: &WidthProfile,
    paused: Option<&str>,
    active: impl Iterator<Item = StagingRow<'source>>,
    queue: impl Iterator<Item = StagingRow<'source>>,
    replies: impl Iterator<Item = StagingRow<'source>>,
) -> Result<Option<BufferBlock>> {
    let mut rows = Vec::new();
    let mut decoration = Vec::new();
    append_section(
        &mut rows,
        "Steering active turn",
        active,
        width,
        false,
        &mut decoration,
    )?;
    append_section(
        &mut rows,
        &queue_heading(paused),
        queue,
        width,
        true,
        &mut decoration,
    )?;
    append_section(
        &mut rows,
        "Question replies",
        replies,
        width,
        false,
        &mut decoration,
    )?;
    if rows.is_empty() {
        return Ok(None);
    }
    let mut block = BufferBlock {
        id: BlockId(id.into()),
        text: BufferText::from_rows(rows)?,
        metadata: Default::default(),
    };
    block.metadata.decoration.push(Decoration {
        range: row_range(0, block.text.row_count()),
        capture: "ForgeStatusHint".into(),
        priority: 100,
    });
    block.metadata.decoration.extend(decoration);
    Ok(Some(block))
}
fn queue_heading(paused: Option<&str>) -> Cow<'_, str> {
    match paused {
        None => Cow::Borrowed("Queued follow-up inputs"),
        Some("") => Cow::Borrowed("Queued follow-up inputs · paused"),
        Some(hint) => Cow::Owned(format!("Queued follow-up inputs · paused · {hint}")),
    }
}

fn append_section<'source>(
    rows: &mut Vec<String>,
    label: &str,
    values: impl Iterator<Item = StagingRow<'source>>,
    width: &WidthProfile,
    preview: bool,
    decoration: &mut Vec<Decoration>,
) -> Result<()> {
    let mut values = values.peekable();
    if values.peek().is_none() {
        return Ok(());
    }
    if !rows.is_empty() {
        rows.push(String::new());
    }
    rows.extend(width.wrap_plain(label, 0)?);
    for value in values {
        let start = rows.len();
        if preview {
            let first = value.text.split(['\r', '\n']).next().unwrap_or_default();
            rows.push(width.clip_plain(&format!("• {first}"), "…")?);
        } else {
            rows.extend(width.wrap_plain(
                &format!("• {}", value.text),
                2.min(width.columns.saturating_sub(1)),
            )?);
        }
        if value.failed {
            decoration.push(Decoration {
                range: row_range(start, rows.len()),
                capture: "ForgeDiagnosticError".into(),
                priority: 110,
            });
        }
    }
    Ok(())
}

fn row_range(start: usize, end: usize) -> TextRange {
    TextRange {
        start: TextPosition {
            row: start,
            column: 0,
        },
        end: TextPosition {
            row: end,
            column: 0,
        },
    }
}
