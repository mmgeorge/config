//! Measure occupied time and refresh headings for retained groups of calls.

use crate::blocks;
use std::collections::HashMap;

use crate::error::Result;
use forge_buffer::{
    block::{BufferBlock, LiveClock},
    identity::FoldId,
    node::NodeKind,
    width::WidthProfile,
};

use crate::{
    heading::{heading_width, tool_tally_label},
    tool_output::ToolOutputView,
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

    /// Return the static heading text and an optional live duration clock when a call in this
    /// group is actively ticking.
    pub fn label_and_clock(
        &self,
        now: forge_exchange::turn::ToolInstant,
        ticking: bool,
    ) -> (String, Option<(i64, u64)>) {
        if ticking
            && self.counter.running > 0
            && let Some(elapsed_ms) = self.elapsed(now)
        {
            return (
                format!(
                    "▸ Tools · {}",
                    tool_tally_label(self.counter.into(), None, "")
                ),
                Some((now.wall_ms, elapsed_ms)),
            );
        }
        (self.label(now), None)
    }

    pub fn refresh(
        &self,
        previous: &BufferBlock,
        width: &WidthProfile,
        now: forge_exchange::turn::ToolInstant,
    ) -> Result<BufferBlock> {
        self.refresh_with_clock(previous, width, now, false)
    }

    pub fn refresh_with_clock(
        &self,
        previous: &BufferBlock,
        width: &WidthProfile,
        now: forge_exchange::turn::ToolInstant,
        ticking: bool,
    ) -> Result<BufferBlock> {
        let (label, clock) = self.label_and_clock(now, ticking);
        let mut block = refresh_tool_group_heading(previous, width, &label)?;
        attach_group_clock(&mut block, clock);
        Ok(block)
    }
}

/// Attach or clear the live duration clock at the end of a rendered Tools group heading.
pub fn attach_group_clock(block: &mut BufferBlock, clock: Option<(i64, u64)>) {
    block.metadata.clocks.clear();
    if let Some((started_at_ms, base_elapsed_ms)) = clock
        && block.text.row_count() > 0
    {
        let row = block.text.row_count() - 1;
        let column = block.text.row(row).map_or(0, str::len);
        block.metadata.clocks.push(LiveClock {
            row,
            column,
            started_at_ms: Some(started_at_ms),
            base_elapsed_ms,
            countdown_to_ms: None,
            prefix: " · ".into(),
            suffix: String::new(),
            width: None,
            capture: "ForgeText".into(),
        });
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
    let mut block = blocks::literal(profile, previous.id.clone(), label, 2)?;
    block.metadata = previous.metadata.clone();
    block.metadata.clocks.clear();
    for span in &mut block.metadata.decoration {
        if span.range.end.row == previous.text.row_count() {
            span.range.end.row = block.text.row_count();
        }
    }
    blocks::resolve_marker(&mut block)?;
    Ok(block)
}
