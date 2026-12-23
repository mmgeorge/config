use std::collections::HashMap;

use crate::error::{Context, Result};
use forge_buffer::block::BufferBlock;
use forge_buffer::identity::{BlockId, TargetId};
use forge_buffer::node::{NodeKind, NodeLifecycle};
use forge_buffer::width::WidthProfile;

use crate::session::{ConversationSection, Exchange, ExchangeNode};
use forge_transcript::inline::{lifecycle, output_heading, placeholder};
pub(in crate::session::presentation) use forge_transcript::tool_group::ToolGroupSummary;

use super::{
    ExchangeHeading, HeadingDisplay, RenderMargin, TimelineRenderer, ToolOutputView,
    TranscriptAction, TranscriptRenderer, activity_heading_with_child, heading_width,
};

/// Parent of a newly visible group.
pub(in crate::session::presentation) enum FirstToolGroup<'section, 'tool> {
    EmptyActivity(&'section ExchangeNode),
    Commentary(crate::session::ThoughtCall<'tool>),
}

/// Rendered call and the output retained for fold expansion.
pub(in crate::session::presentation) struct ProjectedToolAppend {
    pub block: Vec<BufferBlock>,
    pub action: HashMap<TargetId, TranscriptAction>,
    pub call: crate::session::presentation::identity::DisplayId,
    pub output: ToolOutputView,
}

/// A bounded activity subtree that fills an exchange section's empty tail.
pub(in crate::session::presentation) struct ProjectedToolGroup {
    pub branch: ProjectedToolAppend,
    pub group_id: String,
    pub group: ToolGroupSummary,
    pub heading: Option<ExchangeHeading>,
}

fn section_clock_ticks(section: ConversationSection<'_>) -> bool {
    let clock = section.tool_clock();
    !section.is_finished() && clock.running && clock.clock.started_at_ms().is_some()
}

/// Render one admitted call in a retained Tools group.
#[allow(clippy::too_many_arguments)]
pub(in crate::session::presentation) fn tool_append_blocks(
    section: ConversationSection<'_>,
    call: &crate::session::ThoughtCall<'_>,
    owner: &str,
    group: &str,
    previous: &BufferBlock,
    width: &WidthProfile,
    now_ms: i64,
    display: &mut crate::session::presentation::identity::DisplayRegistry,
) -> Result<ProjectedToolAppend> {
    let exchange = section.exchange;
    let excerpts = crate::session::presentation::source_excerpt::ExcerptCache::default();
    let profile = heading_width(width, previous);
    let mut renderer = TimelineRenderer {
        excerpts: &excerpts,
        workspace_error: None,
        check_source_root: None,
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
    let ticking = section_clock_ticks(section);
    let (id, _) = render_call(&mut renderer, call, None, group, exchange, instant, ticking)?;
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
            block.layout_mut().indent += indent.saturating_sub(2);
            let heading_rows = block.heading_rows;
            let mut block = block.into_block();
            TranscriptRenderer::prepare_event(&mut block, heading_rows);
            block
        })
        .collect::<Vec<_>>();
    crate::session::presentation::nodes::link(&mut block);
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
pub(in crate::session::presentation) fn first_tool_group(
    section: ConversationSection<'_>,
    placement: FirstToolGroup<'_, '_>,
    owner: &str,
    previous: &BufferBlock,
    width: &WidthProfile,
    now_ms: i64,
    heading_display: HeadingDisplay,
    display: &mut crate::session::presentation::identity::DisplayRegistry,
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
    let excerpts = crate::session::presentation::source_excerpt::ExcerptCache::default();
    let mut renderer = TimelineRenderer {
        excerpts: &excerpts,
        workspace_error: None,
        check_source_root: None,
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
            let fold = renderer.begin_exchange_activity(section, None)?;
            let parts = super::activity::ordered(&section.exchange.id, &content, &[], &[]);
            renderer.content(section, 0, &content, None, parts)?;
            renderer.finish_exchange_activity(section, fold);
            renderer.offset_layout(0, indent.saturating_sub(2) / 2);
        }
        FirstToolGroup::Commentary(call) => {
            render_group(
                &mut renderer,
                &crate::session::ThoughtGroup {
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
    crate::session::presentation::nodes::link(&mut block);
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
        crate::session::presentation::layout::materialize(block)?;
        crate::session::presentation::message::prepare(block, width)?;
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
    group: &crate::session::ThoughtGroup<'_>,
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
    let ticking = section_clock_ticks(section);
    let instant = section.tool_clock().instant(timeline.now_ms);
    let (group_label, group_clock) = summary.label_and_clock(instant, ticking);
    timeline.literal(&group_id, &group_label, None)?;
    if group_clock.is_some()
        && let Some(block) = timeline.block.last_mut()
    {
        forge_transcript::tool_group::attach_group_clock(&mut block.content, group_clock);
    }
    for call in &group.call {
        let tool_start = timeline.block.len();
        let (call_id, more) = render_call(
            timeline,
            call,
            None,
            &group_id,
            section.exchange,
            instant,
            ticking,
        )?;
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
    call: &crate::session::ThoughtCall<'_>,
    scope: Option<&str>,
    group: &str,
    exchange: &Exchange,
    instant: forge_exchange::turn::ToolInstant,
    ticking: bool,
) -> Result<(crate::session::presentation::identity::DisplayId, bool)> {
    let tool = call.tool;
    let display = timeline.display.tool(
        forge_exchange::turn::ToolAddress {
            turn: call.turn.provider().clone(),
            item_id: forge_provider_api::ItemId::new(tool.id.clone())
                .expect("retained tool has a validated item identity"),
        },
        scope,
    );
    let call_id = display;
    let outcome = crate::session::presentation::tool_outcome::outcome_line(exchange, call);
    let timed_out = crate::session::presentation::tool_outcome::timed_out(exchange, call).is_some();
    let mut output = if tool.state() == forge_exchange::turn::ToolState::Denied {
        ToolOutputView::new(call_id, outcome.as_deref().unwrap_or("Permission denied"))
    } else {
        ToolOutputView::from_stream(call_id, tool.output.clone())
    };
    output.heading(tool, instant);
    // A denial already shows its reason as the body; any other unsuccessful end keeps its
    // output and states how the call ended beneath it. The provider reports a call its
    // deadline stopped as interrupted; Harness knows it failed.
    output.conclude(
        outcome.filter(|_| tool.state() != forge_exchange::turn::ToolState::Denied),
        timed_out.then_some(forge_exchange::turn::ToolState::Failed),
    );
    output.group = group.to_owned();
    let id = format!("{call_id}:tool");
    let target = TargetId(id.clone());
    let width = timeline.content_width();
    let renderer = TranscriptRenderer::new(width)?;
    let choice = timeline.expansion.get(&format!("{call_id}:tool")).copied();
    let expanded = !group.is_empty() && choice == Some(true);
    let heading =
        output_heading(tool, &output, instant, expanded).with_live_clock(instant.wall_ms, ticking);
    let block = renderer.tool_header(BlockId(id), target.clone(), heading)?;
    timeline
        .action
        .insert(target, TranscriptAction::Tool { call_id });
    timeline.push(block)?;
    if expanded {
        let limit = timeline
            .tool_limit
            .get(&format!("{call_id}:tool"))
            .copied()
            .unwrap_or(crate::session::presentation::tool::INITIAL_INLINE_BYTES);
        for chunk in 0..output.inline_prefix_chunks(limit)? {
            let block = renderer.tool_body(&call_id, &output, expanded, chunk)?;
            for target in &block.metadata.target {
                timeline
                    .action
                    .insert(target.id.clone(), TranscriptAction::Tool { call_id });
            }
            timeline.push(block)?;
        }
        let hidden = renderer.tool_hidden(&call_id, &output, expanded)?;
        for target in &hidden.metadata.target {
            timeline
                .action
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
        .unwrap_or(crate::session::presentation::tool::INITIAL_INLINE_BYTES);
    let more = if choice == Some(true) {
        output.inline_prefix_chunks(limit)? < output.inline_chunks()?
    } else {
        false
    };
    timeline.tool.insert(call_id, output);
    Ok((call_id, more))
}
