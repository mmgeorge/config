//! Measure occupied time and refresh headings for retained groups of calls.

use std::collections::HashMap;

use anyhow::Result;
use forge_buffer::{block::BufferBlock, identity::FoldId, node::NodeKind, width::WidthProfile};

use crate::{
    heading::{heading_width, tool_tally_label},
    tool::ToolOutputView,
    transcript::TranscriptRenderer,
};

/// Retain the tally and occupied time for one visible Tools group.
pub struct ToolGroupSummary {
    counter: forge_exchange::ToolCounter,
    intervals: forge_exchange::tool_duration::ToolDurationIndex,
    current: bool,
    live: bool,
}

impl ToolGroupSummary {
    pub fn new(group: &forge_exchange::ThoughtGroup<'_>) -> Self {
        Self::of_calls(
            group.call.iter().map(|call| call.tool),
            group.current,
            group.live,
        )
    }

    fn of_calls<'tool>(
        calls: impl IntoIterator<Item = &'tool forge_exchange::turn::ToolCall>,
        current: bool,
        live: bool,
    ) -> Self {
        use forge_exchange::tool_duration::ToolInterval;
        let mut intervals = forge_exchange::tool_duration::ToolDurationIndex::default();
        let mut counter = forge_exchange::ToolCounter::default();
        for call in calls {
            counter.add(forge_exchange::ToolCounter::contribution(call));
            intervals.replace(None, ToolInterval::of(call));
        }
        Self {
            counter,
            intervals,
            current,
            live,
        }
    }

    /// Keep the group in its existing place while its own or its parent fold stays live.
    pub fn replace(
        &mut self,
        before: &forge_exchange::turn::ToolCall,
        after: &forge_exchange::turn::ToolCall,
        executing: bool,
    ) -> bool {
        use forge_exchange::{ToolCounter, tool_duration::ToolInterval};
        let mut counter = self.counter;
        counter.replace(
            ToolCounter::contribution(before),
            ToolCounter::contribution(after),
        );
        if self.live != (self.current || (executing && counter.running > 0)) {
            return false;
        }
        self.counter = counter;
        self.intervals
            .replace(ToolInterval::of(before), ToolInterval::of(after));
        true
    }

    /// Check whether an admission preserves the visible group's lifecycle.
    pub fn accepts_append(&self) -> bool {
        self.live
    }

    pub fn can_settle_current(&self) -> bool {
        self.current && self.live && self.counter.running == 0
    }

    pub fn settle_current(&mut self) {
        debug_assert!(self.can_settle_current());
        self.current = false;
        self.live = false;
    }

    /// Admit one call into the current live group.
    pub fn append(&mut self, tool: &forge_exchange::turn::ToolCall) {
        use forge_exchange::{ToolCounter, tool_duration::ToolInterval};
        debug_assert!(self.accepts_append());
        self.counter.add(ToolCounter::contribution(tool));
        self.intervals.replace(None, ToolInterval::of(tool));
    }

    /// Measure the union of active tool intervals at the supplied clock reading.
    pub fn elapsed(&self, now: forge_exchange::turn::ToolInstant) -> Option<u64> {
        self.intervals.elapsed(now)
    }

    pub fn label(&self, now: forge_exchange::turn::ToolInstant) -> String {
        format!(
            "▸ Tools · {}",
            tool_tally_label(self.counter.into(), self.elapsed(now), "")
        )
    }

    pub fn refresh(
        &self,
        previous: &BufferBlock,
        width: &WidthProfile,
        now: forge_exchange::turn::ToolInstant,
    ) -> Result<BufferBlock> {
        refresh_tool_group_heading(previous, width, &self.label(now))
    }
}

/// Refresh Tools headings from the materialized calls under their original fold.
pub fn refresh_retained_tool_labels<'tool>(
    blocks: &mut [BufferBlock],
    width: &WidthProfile,
    output: impl Fn(crate::identity::DisplayId) -> Option<&'tool ToolOutputView>,
) -> Result<()> {
    let mut calls = HashMap::<FoldId, Vec<&forge_exchange::turn::ToolCall>>::new();
    for block in blocks.iter() {
        let Some(node) = block
            .metadata
            .node
            .as_ref()
            .filter(|node| node.kind == NodeKind::Tool)
        else {
            continue;
        };
        if let Some(group) = &node.parent
            && let Some((call, _)) = crate::identity::DisplayId::from_node(&node.id.0)
                .and_then(&output)
                .and_then(ToolOutputView::header)
        {
            calls.entry(group.clone()).or_default().push(call);
        }
    }
    for block in blocks {
        let Some(node) = block
            .metadata
            .node
            .as_ref()
            .filter(|node| node.kind == NodeKind::ToolGroup)
        else {
            continue;
        };
        let Some(group) = calls.remove(&node.id) else {
            continue;
        };
        let summary = ToolGroupSummary::of_calls(group, false, false);
        let mut replacement =
            summary.refresh(block, width, forge_exchange::turn::ToolInstant::wall(0))?;
        if let Some(fold) = replacement.metadata.fold.first_mut() {
            fold.start.row = replacement.text.row_count();
        }
        *block = replacement;
    }
    Ok(())
}

/// Replace a group label at its original position and extend decorations to its new height.
pub fn refresh_tool_group_heading(
    previous: &BufferBlock,
    width: &WidthProfile,
    label: &str,
) -> Result<BufferBlock> {
    let profile = heading_width(width, previous);
    let mut block = TranscriptRenderer::new(profile)?.literal(previous.id.clone(), label, 2)?;
    block.metadata = previous.metadata.clone();
    for span in &mut block.metadata.decoration {
        if span.range.end.row == previous.text.row_count() {
            span.range.end.row = block.text.row_count();
        }
    }
    TranscriptRenderer::resolve_marker(&mut block)?;
    Ok(block)
}

#[cfg(test)]
mod tests {
    use super::ToolGroupSummary;

    /// Render a group's tool count and occupied execution time without counting overlaps twice.
    fn tool_group_label<'tool>(
        calls: impl IntoIterator<Item = &'tool forge_exchange::turn::ToolCall>,
        now: forge_exchange::turn::ToolInstant,
    ) -> String {
        ToolGroupSummary::of_calls(calls, false, false).label(now)
    }

    /// A call that never executed shows no duration on its row or in its group, on every
    /// provider.
    ///
    /// Codex announces a command as running before it asks to run it, so a denied Codex call
    /// carried an interval (`0.1s`) while the same denial on Claude Code, which never starts the
    /// call, showed `—`.
    #[test]
    fn denied_calls_have_no_duration() {
        use forge_exchange::turn::{ToolCall, ToolInstant, ToolState};
        let denied = ToolCall::projection(
            "denied".into(),
            "command".into(),
            "sleep 4sec".into(),
            ToolState::Denied,
            Some(0),
            Some(92),
        );
        assert_eq!(denied.elapsed_ms(ToolInstant::wall(1_000)), None);
        assert_eq!(
            tool_group_label([&denied], ToolInstant::wall(1_000)),
            "▸ Tools · 0/1 · (1 denied)",
        );
    }

    /// Count concurrent and sequential tool intervals without charging overlaps or idle gaps.
    #[test]
    fn tool_group_duration_counts_occupied_time_once() {
        use forge_exchange::turn::{ToolCall, ToolInstant, ToolState};

        for (intervals, expected) in [
            (vec![(0, 1_000), (0, 2_000), (0, 3_000)], "3s"),
            (vec![(0, 1_000), (1_000, 2_000), (2_000, 3_000)], "3s"),
            (vec![(0, 1_000), (3_000, 4_000)], "2s"),
            (vec![(2_000, 4_000), (0, 3_000), (1_000, 2_000)], "4s"),
        ] {
            let calls: Vec<_> = intervals
                .into_iter()
                .enumerate()
                .map(|(id, (start, end))| {
                    ToolCall::projection(
                        id.to_string(),
                        "command".into(),
                        "Inspect".into(),
                        ToolState::Completed,
                        Some(start),
                        Some(end),
                    )
                })
                .collect();
            assert_eq!(
                tool_group_label(&calls, ToolInstant::wall(10_000),),
                format!("▸ Tools · {0}/{0} · {expected}", calls.len()),
            );
        }
    }

    #[test]
    fn tool_group_summary_distinguishes_failed_and_denied() {
        use forge_exchange::turn::{ToolCall, ToolInstant, ToolState};
        let calls: Vec<_> = [ToolState::Completed, ToolState::Failed, ToolState::Denied]
            .into_iter()
            .enumerate()
            .map(|(index, state)| {
                ToolCall::projection(
                    index.to_string(),
                    "command".into(),
                    "Inspect".into(),
                    state,
                    None,
                    None,
                )
            })
            .collect();
        assert_eq!(
            tool_group_label(&calls, ToolInstant::wall(0)),
            "▸ Tools · 1/3 · (1 denied)",
        );
        assert!(calls[1].failed);
        assert_eq!(calls[2].state(), ToolState::Denied);
        assert!(!calls[0].failed);
    }

    /// Freeze completed intervals and measure live overlap on the approval-paused clock.
    #[test]
    fn tool_group_duration_uses_active_clock_for_live_and_completed_calls() {
        use forge_exchange::turn::{ToolCall, ToolInstant, ToolState};

        let mut completed = ToolCall::projection(
            "completed".into(),
            "command".into(),
            "Inspect".into(),
            ToolState::Completed,
            Some(1_000),
            Some(10_000),
        );
        completed.started_active_ms = Some(0);
        completed.completed_active_ms = Some(1_000);
        let mut running = ToolCall::projection(
            "running".into(),
            "command".into(),
            "Inspect".into(),
            ToolState::Running,
            Some(1_500),
            None,
        );
        running.started_active_ms = Some(500);
        let calls = [completed, running];
        assert_eq!(
            tool_group_label(
                &calls,
                ToolInstant {
                    wall_ms: 20_000,
                    active_ms: Some(2_000),
                },
            ),
            "▸ Tools · 1/2 · 2s",
        );
    }

    /// Use one wall clock for mixed records without adding failure labels.
    #[test]
    fn tool_group_duration_handles_wall_fallback_and_missing_endpoints() {
        use forge_exchange::turn::{ToolCall, ToolInstant, ToolState};

        let mut active = ToolCall::projection(
            "active".into(),
            "command".into(),
            "Inspect".into(),
            ToolState::Completed,
            Some(1_000),
            Some(3_000),
        );
        active.started_active_ms = Some(0);
        active.completed_active_ms = Some(100);
        let wall = ToolCall::projection(
            "wall".into(),
            "command".into(),
            "Inspect".into(),
            ToolState::Failed,
            Some(2_000),
            Some(4_000),
        );
        let mut calls = [active, wall];
        let now = ToolInstant {
            wall_ms: 10_000,
            active_ms: Some(5_000),
        };
        assert_eq!(tool_group_label(&calls, now), "▸ Tools · 1/2 · 3s",);
        calls[1].started_at_ms = None;
        assert_eq!(tool_group_label(&calls, now), "▸ Tools · 1/2 · 100ms",);
    }

    /// Announcing a tool cannot erase elapsed execution from the rest of its group.
    #[test]
    fn tool_group_duration_survives_unstarted_calls() {
        use forge_exchange::turn::{ToolCall, ToolInstant, ToolState};
        let finished = ToolCall::projection(
            "finished".into(),
            "tool".into(),
            "Inspect".into(),
            ToolState::Completed,
            Some(100),
            Some(1_100),
        );
        let waiting = ToolCall::projection(
            "waiting".into(),
            "tool".into(),
            "Inspect".into(),
            ToolState::Running,
            None,
            None,
        );
        assert_eq!(
            tool_group_label([&finished, &waiting], ToolInstant::wall(2_000)),
            "▸ Tools · 1/2 · 1s"
        );
        assert_eq!(
            tool_group_label([&waiting], ToolInstant::wall(2_000)),
            "▸ Tools · 0/1"
        );
    }
}
