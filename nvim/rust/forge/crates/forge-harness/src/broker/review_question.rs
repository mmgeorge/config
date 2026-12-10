use super::*;
use forge_buffer::block::{BufferBlock, TextPosition, TextRange};
use forge_buffer::identity::BlockId;
use forge_buffer::markdown::MarkdownRenderer;
use forge_buffer::width::WidthProfile;

/// Active execution clock and tool counts displayed by inline answer cards.
#[derive(Clone, Debug, Eq, PartialEq, serde::Serialize)]
pub(crate) struct CommentAnswerActivity {
    pub(super) elapsed_ms: u64,
    pub(super) running_since_ms: Option<i64>,
    successful_tools: usize,
    total_tools: usize,
}

impl CommentAnswerActivity {
    /// Capture the exchange's active clock and tool counts without reading tool output.
    pub(crate) fn from_exchange(exchange: &crate::exchange::Exchange) -> Self {
        Self {
            elapsed_ms: exchange.duration_ms(),
            running_since_ms: exchange.execution_started_at_ms(),
            successful_tools: exchange.tool_counter.completed,
            total_tools: exchange.tool_counter.total,
        }
    }
}

/// Project the thought shown in any live review answer card.
pub(super) fn answer_thought(owner: &str, summary: Option<&str>) -> Result<Option<BufferBlock>> {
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

impl HarnessBroker {
    /// Record accepted prompt-cache measurements in the discussion fork's diagnostic log.
    pub(super) fn record_discussion_model_usage(
        &self,
        exchange_id: &str,
        mutation: &crate::exchange::UsageMutation,
    ) {
        if self.session.purpose != crate::session::SessionPurpose::InlineDiscussion {
            return;
        }
        let (sequence, previous, report) = mutation.record();
        let Some(usage) = report.usage() else {
            return;
        };
        if previous
            .and_then(|report| report.usage().as_ref())
            .is_some_and(|previous| {
                previous.input == usage.input && previous.cached_input == usage.cached_input
            })
        {
            return;
        }
        self.trace.record_info(
            &self.session.id,
            "discussion.model_usage",
            &json!({
                "exchange_id": exchange_id,
                "turn_id": mutation.address().turn_id,
                "sequence": sequence,
                "input_tokens": usage.input,
                "cached_input_tokens": usage.cached_input,
                "cached": usage.cached_input.map(|tokens| tokens > 0),
                "duration_ms": report.reported_duration_ms(),
            }),
        );
    }
}

#[cfg(test)]
mod tests {
    use super::*;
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
