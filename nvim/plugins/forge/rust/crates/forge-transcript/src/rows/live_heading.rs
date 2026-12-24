use forge_buffer::block::{BufferBlock, LiveClock};
use forge_buffer::identity::BlockId;
use forge_buffer::width::{LayoutWidth, WidthProfile};
use forge_exchange::{
    Exchange, ExchangeActivity, ExchangeClock, ExchangeCollection,
    ExchangeState, ToolClock,
};
use forge_provider_api::CompactionState;

use crate::error::Result;
use crate::heading::{
    self, HeadingDisplay, HeadingFiles, HeadingMeasurements, compose_heading,
    exchange_lifecycle_label, heading_width, history_prefix,
};
use crate::blocks;

/// Activity label and optional compaction interval retained until the section changes.
pub struct HeadingActivity {
    activity: &'static str,
    compaction: Option<(i64, Option<i64>)>,
}

impl HeadingActivity {
    /// Sample the current activity and compaction label for this section.
    pub fn for_exchange(exchange: &Exchange) -> Self {
        let complete = exchange.is_finished();
        let status = exchange.activity();
        let paused = status == ExchangeActivity::Paused;
        let mut compaction = None;
        let activity = if let Some(overdue) = exchange
            .collection
            .and_then(ExchangeCollection::overdue_label)
        {
            overdue
        } else if exchange.collection.is_some() {
            // The turn is still being collected, which the reader is not shown: a cancelled
            // exchange already reads as cancelled, and a turn stopped to run again as thinking.
            if exchange.cancellation_requested {
                "Cancelled"
            } else {
                "Thinking"
            }
        } else if let Some(label) =
            exchange_lifecycle_label(exchange.state(), exchange.finalization_outcome())
        {
            label
        } else if status == ExchangeActivity::AwaitingApproval {
            "Waiting for your approval"
        } else if status == ExchangeActivity::AwaitingInput {
            "Waiting for your answer"
        } else if status == ExchangeActivity::WaitingForAgent {
            "Working"
        } else if let Some((started_at_ms, completed_at_ms)) = heading_compaction(exchange, status) {
            // A compaction stops the turn it interrupts, so the exchange has no live execution and
            // reads as paused; the status row names the compaction and counts it from its start,
            // and so does the heading, until the stopped turn runs again.
            compaction = Some((started_at_ms, completed_at_ms));
            "Compacting"
        } else if complete {
            "Thought"
        } else if paused {
            "Paused"
        } else {
            "Thinking"
        };
        Self {
            activity,
            compaction,
        }
    }

    /// Draw the exchange heading with measurements and editor clock metadata.
    pub fn render(
        &self,
        exchange: &Exchange,
        id: &str,
        now_ms: i64,
        width: LayoutWidth<'_>,
        heading_display: HeadingDisplay,
    ) -> Result<BufferBlock> {
        let clock = exchange.tool_clock();
        let finished = exchange.is_finished();
        let mut measurements = live_measurements(exchange, &clock, now_ms);
        let capture = if finished {
            "ForgeHarnessThought"
        } else {
            "ForgeHarnessThinking"
        };
        let exchange_live_clock = match self.compaction {
            Some((start, None)) => Some((start, 0u64)),
            Some((_, Some(_))) => None,
            None if clock.running => match clock.clock {
                ExchangeClock::Running {
                    elapsed_ms,
                    started_at_ms,
                } => Some((started_at_ms, elapsed_ms)),
                ExchangeClock::Paused { .. } => None,
            },
            None => None,
        };
        let mut clocks = Vec::new();
        let prefix = if let Some((started_at_ms, base_elapsed_ms)) = exchange_live_clock {
            let text = format!(
                "● {}{}",
                history_prefix(exchange.disposition()),
                self.activity
            );
            clocks.push((
                text.len(),
                LiveClock {
                    row: 0,
                    column: 0,
                    started_at_ms: Some(started_at_ms),
                    base_elapsed_ms,
                    countdown_to_ms: None,
                    prefix: " ".into(),
                    suffix: String::new(),
                    width: None,
                    capture: capture.into(),
                },
            ));
            text
        } else {
            let duration = self.compaction.map_or_else(
                || {
                    measurements
                        .elapsed_ms
                        .expect("live clock has elapsed time")
                },
                |(start, end)| end.unwrap_or(now_ms).saturating_sub(start).max(0) as u64,
            ) / 1000;
            format!(
                "● {}{} {}",
                history_prefix(exchange.disposition()),
                self.activity,
                crate::duration::elapsed_label(duration)
            )
        };
        let tool_clock_ticks = exchange.tool_counter.running > 0 && clock.is_ticking();
        if tool_clock_ticks && let Some(tool_elapsed_ms) = measurements.tool_duration_ms {
            measurements.tool_duration_ms = None;
            if let Some(tool_label) = heading::tool_count_label(measurements.tools, None) {
                let offset = prefix.len() + " │ ".len() + tool_label.len();
                clocks.push((
                    offset,
                    LiveClock {
                        row: 0,
                        column: 0,
                        started_at_ms: Some(now_ms),
                        base_elapsed_ms: tool_elapsed_ms,
                        countdown_to_ms: None,
                        prefix: " · ".into(),
                        suffix: String::new(),
                        width: None,
                        capture: capture.into(),
                    },
                ));
            }
        }
        let heading = compose_heading(
            prefix,
            &measurements,
            HeadingFiles::None,
            heading_display,
            exchange
                .finalization_error.as_deref()
                .filter(|_| exchange.state() != ExchangeState::Failed),
        );
        let id = BlockId(format!("{id}:summary"));
        let mut block = heading.render(width, id, finished)?;
        if matches!(
            exchange.state(),
            ExchangeState::Interrupted | ExchangeState::Unknown
        ) && let Some(marker) = block
            .metadata
            .layout
            .as_mut()
            .and_then(|layout| layout.marker.as_mut())
        {
            marker.capture = "ForgeHarnessToolInterrupted".into();
        }
        if !clocks.is_empty() {
            let continuation_indent = 2.min(width.columns().saturating_sub(1));
            let rows = block.text.wire_rows();
            for (offset, mut clock) in clocks {
                let (row, column) = map_wrapped_heading_offset(&rows, continuation_indent, offset);
                clock.row = row;
                clock.column = column;
                block.metadata.clocks.push(clock);
            }
        }
        Ok(block)
    }

    /// Replace a retained heading while preserving its layout, fold and actions.
    pub fn refresh(
        &self,
        exchange: &Exchange,
        previous: &BufferBlock,
        width: &WidthProfile,
        now_ms: i64,
        heading_display: HeadingDisplay,
    ) -> Result<BufferBlock> {
        let mut block = self.render(
            exchange,
            &exchange.id,
            now_ms,
            heading_width(width, previous),
            heading_display,
        )?;
        let decoration = std::mem::take(&mut block.metadata.decoration);
        let clocks = std::mem::take(&mut block.metadata.clocks);
        let marker = block.metadata.layout.and_then(|layout| layout.marker);
        block.metadata = previous.metadata.clone();
        block.metadata.decoration = decoration;
        block.metadata.clocks = clocks;
        if let Some(layout) = &mut block.metadata.layout {
            layout.marker = marker;
        }
        if !block.metadata.fold.is_empty() {
            blocks::fold_marker(&mut block);
        }
        blocks::resolve_marker(&mut block)?;
        Ok(block)
    }
}

/// Sample the section clock and tool intervals at the same instant.
pub fn live_measurements(
    exchange: &Exchange,
    clock: &ToolClock,
    now_ms: i64,
) -> HeadingMeasurements {
    let (context_before, context_after) = exchange.context_endpoints();
    let mut usage = exchange.usage();
    usage.output = exchange.metrics.reported_output_tokens;
    let (output_tokens, estimated_model_active_ms) = exchange.model_throughput_measurement();
    HeadingMeasurements {
        elapsed_ms: Some(clock.elapsed(now_ms)),
        tools: exchange.tool_counter.into(),
        tool_duration_ms: exchange
            .tool_duration_index()
            .elapsed(clock.instant(now_ms)),
        usage,
        output_tokens,
        estimated_model_active_ms,
        context_before,
        context_after,
    }
}

fn map_wrapped_heading_offset(
    rows: &[&str],
    continuation_indent: usize,
    byte_offset: usize,
) -> (usize, usize) {
    let mut consumed = 0;
    for (row_index, row) in rows.iter().enumerate() {
        let indent = if row_index == 0 {
            0
        } else {
            continuation_indent.min(row.len())
        };
        let row_bytes = row.len().saturating_sub(indent);
        if byte_offset <= consumed + row_bytes {
            let column = indent + (byte_offset - consumed);
            if row.is_char_boundary(column) {
                return (row_index, column);
            }
        }
        consumed += row_bytes;
    }
    let last = rows.len().saturating_sub(1);
    (last, rows.get(last).map_or(0, |row| row.len()))
}

/// Find the compaction that holds the exchange heading, as its start and, once it has ended,
/// its end.
///
/// A running compaction holds it, as it holds the status row. A manual compaction that stopped
/// the turn and has completed keeps holding it while the exchange waits, paused, for that turn
/// to run again; the first turn started after the compaction began releases it.
fn heading_compaction(
    exchange: &Exchange,
    status: ExchangeActivity,
) -> Option<(i64, Option<i64>)> {
    if let ExchangeActivity::Compacting { started_at_ms } = status {
        return Some((started_at_ms, None));
    }
    if status != ExchangeActivity::Paused {
        return None;
    }
    if let Some(started_at_ms) = exchange.compaction_started_at_ms() {
        return Some((started_at_ms, None));
    }
    exchange.compactions().rev().find_map(|compaction| {
        let started_at_ms = compaction.started_at_ms?;
        (compaction.manual
            && compaction.state == CompactionState::Completed
            && exchange
                .turn
                .iter()
                .all(|turn| turn.started_at_ms() < started_at_ms))
        .then_some((started_at_ms, compaction.completed_at_ms))
    })
}
