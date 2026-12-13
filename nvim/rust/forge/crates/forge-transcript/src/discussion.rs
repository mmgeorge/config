use anyhow::Result;
use forge_buffer::block::{BufferBlock, TextPosition, TextRange};
use forge_buffer::identity::BlockId;
use forge_buffer::width::WidthProfile;
use forge_markdown::markdown::MarkdownRenderer;

/// Project the thought shown in any live review answer card.
pub fn answer_thought(owner: &str, summary: Option<&str>) -> Result<Option<BufferBlock>> {
    let Some(summary) = summary else {
        return Ok(None);
    };
    let Some(mut rendered) = MarkdownRenderer::styled_sentence(
        BlockId(format!("{owner}:thought")),
        summary,
        &WidthProfile::default(),
    )?
    else {
        return Ok(None);
    };
    let row = rendered
        .block
        .text
        .row(0)
        .expect("styled sentence has one row");
    rendered.block.metadata.thought.push(TextRange {
        start: TextPosition { row: 0, column: 0 },
        end: TextPosition {
            row: 0,
            column: row.len(),
        },
    });
    Ok(Some(rendered.block))
}

#[cfg(test)]
mod tests {
    use super::*;
    use anyhow::Context;

    #[test]
    fn answer_thought_keeps_markdown_styling() -> Result<()> {
        let thought = answer_thought("question", Some("Checking **界** now. More work follows."))?
            .context("missing thought block")?;
        let row = "Checking 界 now.";
        assert_eq!(thought.id, BlockId("question:thought".into()));
        assert_eq!(thought.text.wire_rows(), [row]);
        assert_eq!(
            thought.metadata.thought,
            [TextRange {
                start: TextPosition { row: 0, column: 0 },
                end: TextPosition {
                    row: 0,
                    column: row.len(),
                },
            }]
        );
        assert!(thought.metadata.decoration.iter().any(|decoration| {
            decoration.capture == "@markup.strong.markdown_inline"
                && &row[decoration.range.start.column..decoration.range.end.column] == "界"
        }));

        assert!(answer_thought("question", None)?.is_none());
        Ok(())
    }
}
