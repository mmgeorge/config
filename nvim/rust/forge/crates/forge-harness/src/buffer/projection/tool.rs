use std::collections::HashMap;

use anyhow::{Context, Result};
use forge_buffer::block::BufferBlock;
use forge_buffer::identity::{BlockId, FoldId, TargetId};
use forge_buffer::node::{NodeKind, NodeLifecycle};
use forge_buffer::width::WidthProfile;

use crate::exchange::{ConversationSection, Exchange, ExchangeNode};

use super::{
    ExchangeHeading, HeadingDisplay, RenderMargin, TimelineRenderer, ToolOutputView,
    TranscriptAction, TranscriptRenderer, activity_heading_with_child, heading::tool_tally_label,
    heading_width, refresh_tool_group_heading,
};

/// Parent of a newly visible group.
pub(in crate::buffer) enum FirstToolGroup<'section, 'tool> {
    EmptyActivity(&'section ExchangeNode),
    Commentary(crate::exchange::ThoughtCall<'tool>),
}

/// Rendered call and the output retained for fold expansion.
pub(in crate::buffer) struct ProjectedToolAppend {
    pub block: Vec<BufferBlock>,
    pub action: HashMap<TargetId, TranscriptAction>,
    pub call: crate::buffer::identity::DisplayId,
    pub output: ToolOutputView,
}

/// A bounded activity subtree that fills an exchange section's empty tail.
pub(in crate::buffer) struct ProjectedToolGroup {
    pub branch: ProjectedToolAppend,
    pub group_id: String,
    pub group: ToolGroupSummary,
    pub heading: Option<ExchangeHeading>,
}


/// Retain the tally and occupied time for one visible Tools group.
pub(in crate::buffer) struct ToolGroupSummary {
    counter: crate::exchange::ToolCounter,
    pub(super) intervals: crate::exchange::tool_duration::ToolDurationIndex,
    current: bool,
    live: bool,
}

impl ToolGroupSummary {
    fn new(group: &crate::exchange::ThoughtGroup<'_>) -> Self {
        Self::of_calls(
            group.call.iter().map(|call| call.tool),
            group.current,
            group.live,
        )
    }

    fn of_calls<'tool>(
        calls: impl IntoIterator<Item = &'tool crate::turn::ToolCall>,
        current: bool,
        live: bool,
    ) -> Self {
        use crate::exchange::tool_duration::ToolInterval;
        let mut intervals = crate::exchange::tool_duration::ToolDurationIndex::default();
        let mut counter = crate::exchange::ToolCounter::default();
        for call in calls {
            counter.add(crate::exchange::ToolCounter::contribution(call));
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
    pub(in crate::buffer) fn replace(
        &mut self,
        before: &crate::turn::ToolCall,
        after: &crate::turn::ToolCall,
        executing: bool,
    ) -> bool {
        use crate::exchange::{ToolCounter, tool_duration::ToolInterval};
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
    pub(in crate::buffer) fn accepts_append(&self) -> bool {
        self.live
    }

    pub(in crate::buffer) fn can_settle_current(&self) -> bool {
        self.current && self.live && self.counter.running == 0
    }

    pub(in crate::buffer) fn settle_current(&mut self) {
        debug_assert!(self.can_settle_current());
        self.current = false;
        self.live = false;
    }

    /// Admit one call into the current live group.
    pub(in crate::buffer) fn append(&mut self, tool: &crate::turn::ToolCall) {
        use crate::exchange::{ToolCounter, tool_duration::ToolInterval};
        debug_assert!(self.accepts_append());
        self.counter.add(ToolCounter::contribution(tool));
        self.intervals.replace(None, ToolInterval::of(tool));
    }

    fn label(&self, now: crate::turn::ToolInstant) -> String {
        format!(
            "▸ Tools · {}",
            tool_tally_label(self.counter.into(), self.intervals.elapsed(now), "")
        )
    }

    pub(in crate::buffer) fn refresh(
        &self,
        previous: &BufferBlock,
        width: &WidthProfile,
        now: crate::turn::ToolInstant,
    ) -> Result<BufferBlock> {
        refresh_tool_group_heading(previous, width, &self.label(now))
    }
}

/// Render output pages for one fold without changing its document or expansion choice.
pub(in crate::buffer) struct InlineOutput<'a> {
    renderer: TranscriptRenderer<'a>,
    previous: &'a BufferBlock,
    call_id: crate::buffer::identity::DisplayId,
    source: &'a ToolOutputView,
    expanded: bool,
    chunks: usize,
}

impl<'a> InlineOutput<'a> {
    /// Measure only the visible prefix. Closing a tool never loads another page.
    pub(in crate::buffer) fn new(
        width: &'a WidthProfile,
        previous: &'a BufferBlock,
        call_id: crate::buffer::identity::DisplayId,
        source: &'a ToolOutputView,
        expanded: bool,
        limit: usize,
    ) -> Result<Self> {
        Ok(Self {
            renderer: TranscriptRenderer::new(heading_width(width, previous))?,
            previous,
            call_id,
            source,
            expanded,
            chunks: if expanded { source.inline_prefix_chunks(limit)? } else { 1 },
        })
    }

    /// Get the end of the visible chunk range.
    pub(in crate::buffer) fn chunks(&self) -> usize {
        self.chunks
    }

    /// Locate a preview or continuation in the retained document.
    pub(in crate::buffer) fn identity(&self, chunk: usize) -> BlockId {
        let call_id = self.call_id;
        BlockId(if chunk == 0 {
            format!("{call_id}:preview")
        } else {
            format!("{call_id}:output:{chunk}")
        })
    }

    /// Rebuild an expanded or collapsed heading under its original fold.
    pub(in crate::buffer) fn heading(&self, now_ms: i64) -> Result<BufferBlock> {
        let (call, captured) = self.source.header().context("inline tool heading source is missing")?;
        let instant = crate::turn::ToolInstant { wall_ms: now_ms, active_ms: captured.active_ms };
        let mut heading = self.renderer.tool_header(
            self.previous.id.clone(),
            self.previous.metadata.target[0].id.clone(),
            output_heading(call, self.source, instant, self.expanded),
        )?;
        heading.metadata.layout.clone_from(&self.previous.metadata.layout);
        heading.metadata.fold.clone_from(&self.previous.metadata.fold);
        heading.metadata.node.clone_from(&self.previous.metadata.node);
        heading.metadata.transcript_exchange.clone_from(&self.previous.metadata.transcript_exchange);
        if let Some(node) = &mut heading.metadata.node {
            node.more = self.expanded && self.chunks < self.source.inline_chunks()?;
            node.resolve(Some(self.expanded));
        }
        Ok(heading)
    }

    /// Refresh only the paging indicator after an output append.
    pub(in crate::buffer) fn paging_change(&self) -> Result<Option<BufferBlock>> {
        let more = self.chunks < self.source.inline_chunks()?;
        if self.previous.metadata.node.as_ref().is_none_or(|node| node.more == more) {
            return Ok(None);
        }
        let mut heading = self.previous.clone();
        if let Some(node) = &mut heading.metadata.node {
            node.more = more;
        }
        Ok(Some(heading))
    }

    /// Render one requested chunk at the heading's indent without its marker.
    pub(in crate::buffer) fn body(&self, chunk: usize) -> Result<BufferBlock> {
        let mut block = if self.collapsed_check() {
            placeholder(self.identity(chunk))
        } else {
            self.renderer.tool_body(&self.call_id, self.source, self.expanded, chunk)?
        };
        block.metadata.layout = self.body_layout();
        Ok(block)
    }

    /// Render the hidden-row count under its fixed end anchor.
    pub(in crate::buffer) fn hidden(&self) -> Result<BufferBlock> {
        let mut block = if self.collapsed_check() {
            placeholder(BlockId(format!("{}:hidden", self.call_id)))
        } else {
            self.renderer.tool_hidden(&self.call_id, self.source, self.expanded)?
        };
        block.metadata.layout = self.body_layout();
        Ok(block)
    }

    /// Keep check logs unloaded until the reader opens them.
    fn collapsed_check(&self) -> bool {
        !self.expanded && self.source.header().is_some_and(|(call, _)| call.kind == "check")
    }

    /// Preserve indentation without duplicating the header marker.
    fn body_layout(&self) -> Option<forge_buffer::block::ContentLayout> {
        self.previous.metadata.layout.clone().map(|mut layout| {
            layout.marker = None;
            layout
        })
    }
}

/// Refresh a call's lifecycle and marker without disturbing an open body.
pub(in crate::buffer) fn refresh_call(
    previous: &BufferBlock,
    width: &WidthProfile,
    call: &crate::turn::ToolCall,
    output: &ToolOutputView,
    instant: crate::turn::ToolInstant,
) -> Result<BufferBlock> {
    let expanded = previous.metadata.node.as_ref().is_some_and(|node| node.expansion == Some(true));
    let heading = output_heading(call, output, instant, expanded);
    let mut tool = TranscriptRenderer::new(heading_width(width, previous))?
        .refresh_tool_heading(previous, heading)?;
    if let Some(node) = &mut tool.metadata.node {
        node.lifecycle = lifecycle(call);
    }
    TranscriptRenderer::resolve_marker(&mut tool)?;
    Ok(tool)
}

/// Distinguish unfinished calls from those with a terminal outcome.
pub(super) fn lifecycle(call: &crate::turn::ToolCall) -> NodeLifecycle {
    if call.state() == crate::turn::ToolState::Running {
        NodeLifecycle::Live
    } else {
        NodeLifecycle::Settled
    }
}

/// Refresh Tools headings from the materialized calls under their original fold.
pub(super) fn refresh_retained_tool_labels<'tool>(
    blocks: &mut [BufferBlock],
    width: &WidthProfile,
    output: impl Fn(crate::buffer::identity::DisplayId) -> Option<&'tool ToolOutputView>,
) -> Result<()> {
    let mut calls = HashMap::<FoldId, Vec<&crate::turn::ToolCall>>::new();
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
            && let Some((call, _)) = crate::buffer::identity::DisplayId::from_node(&node.id.0)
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
        let mut replacement = summary.refresh(block, width, crate::turn::ToolInstant::wall(0))?;
        if let Some(fold) = replacement.metadata.fold.first_mut() {
            fold.start.row = replacement.text.row_count();
        }
        *block = replacement;
    }
    Ok(())
}

/// Render one admitted call in a retained Tools group.
#[allow(clippy::too_many_arguments)]
pub(in crate::buffer) fn tool_append_blocks(
    section: ConversationSection<'_>,
    call: &crate::exchange::ThoughtCall<'_>,
    owner: &str,
    group: &str,
    previous: &BufferBlock,
    width: &WidthProfile,
    now_ms: i64,
    display: &mut crate::buffer::identity::DisplayRegistry,
) -> Result<ProjectedToolAppend> {
    let exchange = section.exchange;
    let excerpts = crate::buffer::source_excerpt::ExcerptCache::default();
    let profile = heading_width(width, previous);
    let mut renderer = TimelineRenderer {
        excerpts: &excerpts,
        workspace_error: None,
        display: display.project(owner.to_owned()),
        width: profile,
        margin: RenderMargin::default(),
        now_ms,
        block: Vec::new(),
        prompt: Vec::new(),
        action: HashMap::new(),
        tool: HashMap::new(),
        tool_groups: HashMap::new(),
        exchange_headings: HashMap::new(),
        message_tail: HashMap::new(),
        response_tail: None,
        activity_tail: None,
        syntax: HashMap::new(),
        leading_separator: false,
        heading_display: HeadingDisplay::default(),
        expansion: &HashMap::new(),
        tool_limit: &HashMap::new(),
        suggestion_target: None,
        suggestion: HashMap::new(),
    };
    let instant = section.tool_clock().instant(now_ms);
    let (id, _) = render_call(&mut renderer, call, None, group, exchange, instant)?;
    let node_id = format!("{id}:tool");
    let node = renderer.fold(0, &node_id, true, NodeKind::Tool);
    node.lifecycle = NodeLifecycle::Live;
    node.resolve(None);
    let indent = previous
        .metadata
        .layout
        .as_ref()
        .map_or(2, |layout| layout.indent);
    let mut block = renderer
        .block
        .into_iter()
        .map(|mut block| {
            block.layout.indent += indent.saturating_sub(2);
            let heading_rows = block.heading_rows;
            let mut block = block.into_block();
            TranscriptRenderer::prepare_event(&mut block, heading_rows);
            block
        })
        .collect::<Vec<_>>();
    crate::buffer::nodes::link(&mut block);
    let previous_node = previous
        .metadata
        .node
        .as_ref()
        .context("tool predecessor has no node")?;
    let node = block[0]
        .metadata
        .node
        .as_mut()
        .context("admitted tool has no node")?;
    node.parent = previous_node.parent.clone();
    node.order = previous_node.order + 1;
    for block in &mut block {
        block
            .metadata
            .transcript_exchange
            .clone_from(&previous.metadata.transcript_exchange);
        TranscriptRenderer::resolve_marker(block)?;
    }
    let output = renderer
        .tool
        .remove(&id)
        .context("admitted tool output was not retained")?;
    Ok(ProjectedToolAppend {
        block,
        action: renderer.action,
        call: id,
        output,
    })
}

/// Render the first ordinary call under a retained activity or commentary heading.
#[allow(clippy::too_many_arguments)]
pub(in crate::buffer) fn first_tool_group(
    section: ConversationSection<'_>,
    placement: FirstToolGroup<'_, '_>,
    owner: &str,
    previous: &BufferBlock,
    width: &WidthProfile,
    now_ms: i64,
    heading_display: HeadingDisplay,
    display: &mut crate::buffer::identity::DisplayRegistry,
) -> Result<Option<ProjectedToolGroup>> {
    let mut profile = heading_width(width, previous);
    let commentary = matches!(&placement, FirstToolGroup::Commentary(_));
    let indent = previous
        .metadata
        .layout
        .as_ref()
        .map_or(2, |layout| layout.indent);
    if commentary {
        profile = profile.inset(2);
    }
    let excerpts = crate::buffer::source_excerpt::ExcerptCache::default();
    let mut renderer = TimelineRenderer {
        excerpts: &excerpts,
        workspace_error: None,
        display: display.project(owner.to_owned()),
        width: profile,
        margin: RenderMargin::default(),
        now_ms,
        block: Vec::new(),
        prompt: Vec::new(),
        action: HashMap::new(),
        tool: HashMap::new(),
        tool_groups: HashMap::new(),
        exchange_headings: HashMap::new(),
        message_tail: HashMap::new(),
        response_tail: None,
        activity_tail: None,
        syntax: HashMap::new(),
        leading_separator: false,
        heading_display,
        expansion: &HashMap::new(),
        tool_limit: &HashMap::new(),
        suggestion_target: None,
        suggestion: HashMap::new(),
    };
    match placement {
        FirstToolGroup::EmptyActivity(node) => {
            let mut content = section.content(&[node], true)?;
            if !content.take_checks(section.turns().into_iter()).is_empty() {
                return Ok(None);
            }
            let fold = renderer.begin_exchange_activity(section)?;
            renderer.content(section, &HashMap::new(), 0, content, None)?;
            renderer.finish_exchange_activity(section, fold);
            renderer.offset_layout(0, indent.saturating_sub(2) / 2);
        }
        FirstToolGroup::Commentary(call) => {
            render_group(&mut renderer,
                &crate::exchange::ThoughtGroup {
                    call: vec![call],
                    live: true,
                    current: true,
                },
                section,
            )?;
            renderer.offset_layout(0, indent / 2);
        }
    }
    let (Some((group_id, group)), Some((call, output))) = (
        renderer.tool_groups.into_iter().next(),
        renderer.tool.into_iter().next(),
    ) else {
        return Ok(None);
    };
    let section_id = section.id();
    let heading = renderer.exchange_headings.remove(section_id.as_ref());
    let mut block = renderer
        .block
        .into_iter()
        .map(|block| {
            let heading_rows = block.heading_rows;
            let mut block = block.into_block();
            TranscriptRenderer::prepare_event(&mut block, heading_rows);
            block
        })
        .collect::<Vec<_>>();
    crate::buffer::nodes::link(&mut block);
    let previous_node = previous
        .metadata
        .node
        .as_ref()
        .context("activity heading has no node")?;
    let root = block[0]
        .metadata
        .node
        .as_mut()
        .context("first tool group has no activity node")?;
    if commentary {
        root.parent = Some(previous_node.id.clone());
    } else {
        root.parent.clone_from(&previous_node.parent);
        root.order = previous_node.order;
    }
    for block in &mut block {
        block
            .metadata
            .transcript_exchange
            .clone_from(&previous.metadata.transcript_exchange);
        TranscriptRenderer::resolve_marker(block)?;
        crate::buffer::layout::materialize(block)?;
        crate::buffer::message::prepare(block, width)?;
    }
    if commentary {
        let last = block
            .last()
            .context("first commentary tool group is empty")?;
        let mut heading = activity_heading_with_child(previous, last)?;
        heading
            .metadata
            .node
            .as_mut()
            .expect("checked thought node")
            .lifecycle = NodeLifecycle::Live;
        block.insert(0, heading);
    }
    Ok(Some(ProjectedToolGroup {
        branch: ProjectedToolAppend {
            block,
            action: renderer.action,
            call,
            output,
        },
        group_id,
        group,
        heading,
    }))
}

/// Project the group's summary, visible calls and nested folds in source order.
pub(super) fn render_group(
    timeline: &mut TimelineRenderer<'_>,
    group: &crate::exchange::ThoughtGroup<'_>,
    section: ConversationSection<'_>,
) -> Result<()> {
    let Some(first) = group.call.first() else {
        return Ok(());
    };
    let start = timeline.block.len();
    let settled = !group.live;
    if group.live
        && let Some(heading) = timeline.exchange_headings.get_mut(section.id().as_ref())
    {
        heading.clock_sensitive_fold = true;
    }
    let lifecycle = if settled {
        NodeLifecycle::Settled
    } else {
        NodeLifecycle::Live
    };
    let group_id = format!("{}:tools", first.id);
    let summary = ToolGroupSummary::new(group);
    let instant = section.tool_clock().instant(timeline.now_ms);
    timeline.literal(&group_id, &summary.label(instant), None)?;
    for call in &group.call {
        let tool_start = timeline.block.len();
        let (call_id, more) = render_call(timeline, call, None, &group_id, section.exchange, instant)?;
        let node_id = format!("{call_id}:tool");
        let expansion = timeline.expansion.get(&node_id).copied();
        let node = timeline.fold(tool_start, &node_id, true, NodeKind::Tool);
        node.lifecycle = self::lifecycle(call.tool);
        if expansion == Some(true) {
            node.more = more;
        }
        node.resolve(expansion);
    }
    let expansion = timeline.expansion.get(&group_id).copied();
    let node = timeline.fold(start, &group_id, true, NodeKind::ToolGroup);
    node.lifecycle = lifecycle;
    node.resolve(expansion);
    timeline.tool_groups.insert(group_id, summary);
    Ok(())
}

/// Retain output on every call and materialize it only for an open fold.
pub(super) fn render_call(
    timeline: &mut TimelineRenderer<'_>,
    call: &crate::exchange::ThoughtCall<'_>,
    scope: Option<&str>,
    group: &str,
    exchange: &Exchange,
    instant: crate::turn::ToolInstant,
) -> Result<(crate::buffer::identity::DisplayId, bool)> {
    let tool = call.tool;
    let display = timeline.display.tool(
        crate::turn::ToolAddress {
            turn: call.turn.provider().clone(),
            item_id: forge_provider_api::ItemId::new(tool.id.clone())
                .expect("retained tool has a validated item identity"),
        },
        scope,
    );
    let call_id = display;
    let outcome = crate::buffer::tool_outcome::outcome_line(exchange, call);
    let timed_out = crate::buffer::tool_outcome::timed_out(exchange, call).is_some();
    let mut output = if tool.state() == crate::turn::ToolState::Denied {
        ToolOutputView::new(call_id, outcome.as_deref().unwrap_or("Permission denied"))
    } else {
        ToolOutputView::from_stream(call_id, tool.output.clone())
    };
    output.heading(tool, instant);
    // A denial already shows its reason as the body; any other unsuccessful end keeps its
    // output and states how the call ended beneath it. The provider reports a call its
    // deadline stopped as interrupted; Harness knows it failed.
    output.conclude(
        outcome.filter(|_| tool.state() != crate::turn::ToolState::Denied),
        timed_out.then_some(crate::turn::ToolState::Failed),
    );
    output.group = group.to_owned();
    let id = format!("{call_id}:tool");
    let target = TargetId(id.clone());
    let width = timeline.content_width();
    let renderer = TranscriptRenderer::new(width)?;
    let choice = timeline.expansion.get(&format!("{call_id}:tool")).copied();
    let expanded = !group.is_empty() && choice == Some(true);
    let heading = output_heading(tool, &output, instant, expanded);
    let block = renderer.tool_header(BlockId(id), target.clone(), heading)?;
    timeline.action
        .insert(target, TranscriptAction::Tool { call_id });
    timeline.push(block)?;
    if expanded {
        let limit = timeline
            .tool_limit
            .get(&format!("{call_id}:tool"))
            .copied()
            .unwrap_or(crate::buffer::tool::INITIAL_INLINE_BYTES);
        for chunk in 0..output.inline_prefix_chunks(limit)? {
            let block = renderer.tool_body(&call_id, &output, expanded, chunk)?;
            for target in &block.metadata.target {
                timeline.action
                    .insert(target.id.clone(), TranscriptAction::Tool { call_id });
            }
            timeline.push(block)?;
        }
        let hidden = renderer.tool_hidden(&call_id, &output, expanded)?;
        for target in &hidden.metadata.target {
            timeline.action
                .insert(target.id.clone(), TranscriptAction::Tool { call_id });
        }
        timeline.push(hidden)?;
    } else {
        for suffix in ["preview", "hidden"] {
            timeline.push(placeholder(BlockId(format!("{call_id}:{suffix}"))))?;
        }
    }
    let limit = timeline
        .tool_limit
        .get(&format!("{call_id}:tool"))
        .copied()
        .unwrap_or(crate::buffer::tool::INITIAL_INLINE_BYTES);
    let more = if choice == Some(true) {
        output.inline_prefix_chunks(limit)? < output.inline_chunks()?
    } else {
        false
    };
    timeline.tool.insert(call_id, output);
    Ok((call_id, more))
}

/// Preserve the host's outcome marker when the provider reports a different outcome.
fn output_heading<'call>(
    call: &'call crate::turn::ToolCall,
    output: &ToolOutputView,
    instant: crate::turn::ToolInstant,
    expanded: bool,
) -> crate::buffer::transcript::ToolHeading<'call> {
    let mut heading = crate::buffer::transcript::ToolHeading::of(call, instant, expanded);
    if let Some(state) = output.heading_state() {
        heading.state = state;
    }
    heading
}

/// Reserve an address for a body that has not been requested.
fn placeholder(id: BlockId) -> BufferBlock {
    BufferBlock { id, text: Default::default(), metadata: Default::default() }
}

/// Render a group's tool count and occupied execution time without counting overlaps twice.
#[cfg(test)]
pub(super) fn tool_group_label<'tool>(
    calls: impl IntoIterator<Item = &'tool crate::turn::ToolCall>,
    now: crate::turn::ToolInstant,
) -> String {
    ToolGroupSummary::of_calls(calls, false, false).label(now)
}
