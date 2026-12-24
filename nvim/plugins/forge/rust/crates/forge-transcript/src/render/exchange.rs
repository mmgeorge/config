use std::collections::HashMap;

use forge_buffer::block::BufferBlock;
use forge_buffer::identity::BlockId;
use forge_buffer::node::NodeLifecycle;
use forge_buffer::width::WidthProfile;
use forge_exchange::{EntryPart, Exchange, ExchangeNode, ExchangeState};

use crate::agent::summary::ChildSummary;
use crate::blocks;
use crate::error::{Context, Result};
use crate::event::turn_stop_notice;
use crate::exchange_layout::{ExchangeLayout, output_role, streams_output};
use crate::question::{QuestionGroup, QuestionHistory};
use crate::heading::{HeadingDisplay, heading_width};
use crate::rows::activity_heading_with_child;
use crate::tool_group::ToolGroupSummary;
use crate::tool_outcome;

use super::{
    EntryRenderer, ExchangeHeading, MarkdownRole, activity, agent_summary, checks::check_group,
    mark_progress, tool::{self, RenderedToolAppend}, workspace,
};

mod content;

use content::{content_nodes, question_group, render_content};

/// Parent of a newly visible group.
pub(crate) enum FirstToolGroup<'section, 'tool> {
    EmptyActivity(&'section ExchangeNode),
    Commentary(forge_exchange::ThoughtCall<'tool>),
}

/// A bounded activity subtree that fills an exchange section's empty tail.
pub(crate) struct RenderedToolGroup {
    pub branch: RenderedToolAppend,
    pub group_id: String,
    pub group: ToolGroupSummary,
    pub heading: Option<ExchangeHeading>,
}

/// Draw the exchange in display order and retain its append points when they are visible.
pub(super) fn render_exchange(
    renderer: &mut EntryRenderer<'_>,
    exchange: &Exchange,
    agent_summaries: &[ChildSummary],
    depth: usize,
) -> Result<()> {
    let top_level = depth == 0;
    let mut layout = ExchangeLayout::new(exchange, depth)?;
    render_opening(renderer, exchange, &layout, top_level)?;

    let split = layout.output.filter(|_| !layout.live.is_empty()).map_or(
        agent_summaries.len(),
        |(_, message)| {
            agent_summaries.partition_point(|child| child.started < message.opened_at_ms())
        },
    );
    let (earlier, live) = agent_summaries.split_at(split);
    if !agent_summaries.is_empty() || !exchange.is_settled_output_free_task_notice() {
        let parts = activity::ordered(&exchange.id, &layout.thinking, agent_summaries, earlier);
        render_activity(
            renderer,
            exchange,
            &layout.thinking,
            Some(&layout.questions),
            layout.output.map(|(node, _)| node.id()),
            parts,
        )?;
        if top_level && layout.output.is_none() && questions_empty(&layout.questions) {
            renderer.activity_tail = Some(exchange.id.clone());
        }
    }
    render_results(renderer, exchange, &layout, agent_summaries)?;

    let response_position = renderer.blocks.len();
    render_output(
        renderer,
        exchange,
        &mut layout,
        top_level,
        agent_summaries,
        live,
    )?;
    content_nodes(renderer, exchange, &layout.conclusion, Some(&layout.questions))?;
    render_notices(renderer, exchange)?;
    if top_level
        && response_position == renderer.blocks.len()
        && questions_empty(&layout.questions)
    {
        renderer.response_tail = Some(exchange.id.clone());
    }
    Ok(())
}

fn render_opening(
    renderer: &mut EntryRenderer<'_>,
    exchange: &Exchange,
    layout: &ExchangeLayout<'_>,
    top_level: bool,
) -> Result<()> {
    use forge_exchange::ExchangeOpening;

    let id = &exchange.id;
    if top_level && renderer.leading_separator {
        renderer.literal(&format!("{id}:separator"), "", None)?;
    }
    content_nodes(renderer, exchange, &layout.opening, Some(&layout.questions))?;
    match &exchange.opening {
        ExchangeOpening::User { content } => {
            let prompt_id = format!("{id}:prompt");
            if let Some(group) = QuestionGroup::from_content(&prompt_id, content) {
                return question_group(renderer, &group, exchange);
            }
            let text = content.label();
            if text.is_empty() {
                return Ok(());
            }
            let access_label = exchange
                .turn
                .first()
                .and_then(|turn| turn.access_label())
                .or(exchange.opening_access_label.as_deref());
            let mut prompt = blocks::prompt_with_access(BlockId(prompt_id), &text, access_label)?;
            prompt.metadata.prompt_input_id = exchange.input_message_id.clone();
            renderer.prompt.push(prompt.id.clone());
            renderer.blocks.push(prompt);
            Ok(())
        }
        ExchangeOpening::TaskStarted { start } => {
            renderer.task_notice(&format!("{id}:start"), &start.heading(), &exchange.prompt)
        }
        ExchangeOpening::TaskContinuation { reason } => {
            if let Some(request) = layout.opening.iter().find(|node| {
                matches!(
                    node, ExchangeNode::PlanEvent { event } if matches!(
                        &event.content, forge_plan::PlanEventContent::Lifecycle { lifecycle, .. }
                        if lifecycle.kind == forge_plan::PlanLifecycleKind::ChangesRequested
                    )
                )
            }) {
                // Reuse the decision row as the prompt for this continuation.
                renderer.prompt.push(BlockId(request.id().to_owned()));
                return Ok(());
            }
            renderer.task_notice(
                &format!("{id}:origin"),
                blocks::continuation_heading(reason),
                &exchange.prompt,
            )
        }
        ExchangeOpening::NativeAgent => Ok(()),
    }
}

/// Draw the activity fold for a full entry or its first streamed tool.
fn render_activity<'exchange>(
    renderer: &mut EntryRenderer<'_>,
    exchange: &'exchange Exchange,
    content: &forge_exchange::ExchangeContentView<'exchange>,
    questions: Option<&QuestionHistory<'exchange>>,
    output: Option<&str>,
    parts: Vec<activity::Part<'_, 'exchange>>,
) -> Result<()> {
    let id = &exchange.id;
    let mut facts = ExchangeHeading::for_exchange(exchange);
    facts.output = output.map(str::to_owned);
    let heading = facts.activity.render(
        exchange,
        id,
        renderer.now_ms,
        renderer.blocks.content_width(),
        renderer.heading_display,
    )?;
    renderer.exchange_headings.insert(id.clone(), facts);
    renderer.blocks.push(heading);

    let fold = renderer.blocks.begin_section(2);
    render_content(renderer, exchange, content, questions, parts)?;
    renderer
        .blocks
        .finish_exchange(fold, &format!("{id}:exchange"), exchange.is_finished());
    Ok(())
}

fn render_results(
    renderer: &mut EntryRenderer<'_>,
    exchange: &Exchange,
    layout: &ExchangeLayout<'_>,
    agent_summaries: &[ChildSummary],
) -> Result<()> {
    content_nodes(renderer, exchange, &layout.steering, Some(&layout.questions))?;
    workspace::host_file_change_records(renderer, exchange.host_file_changes.iter())?;
    agent_summary::render(renderer, &exchange.id, agent_summaries)?;
    let identity = format!("{}:results", exchange.id);
    if exchange.state() == ExchangeState::Failed
        && let Some(diagnostic) = exchange.finalization_error.as_deref()
    {
        renderer.literal(&format!("{identity}:failure"), diagnostic, None)?;
    }
    workspace::workspace_changes(renderer, exchange)?;
    check_group(renderer, &identity, layout.checks.iter().copied())?;
    content_nodes(renderer, exchange, &layout.results, Some(&layout.questions))
}

fn render_output(
    renderer: &mut EntryRenderer<'_>,
    exchange: &Exchange,
    layout: &mut ExchangeLayout<'_>,
    top_level: bool,
    agent_summaries: &[ChildSummary],
    live: &[ChildSummary],
) -> Result<()> {
    let position = renderer.blocks.len();
    let grouped = matches!(layout.live.first(), Some(EntryPart::Commentary(index))
        if layout.output.is_some_and(|(node, _)| layout.thinking.commentary[*index].id == node.id()));
    if !grouped && let Some((node, response)) = layout.output {
        let role = output_role(exchange, node, response);
        let prompt = (role == MarkdownRole::Response
            && response.state() != forge_exchange::turn::MessageState::Streaming)
            .then_some(exchange.prompt.as_str());
        renderer.markdown_reply(node.id(), response.text(), role, prompt)?;
        if role == MarkdownRole::Commentary && top_level && streams_output(exchange) {
            mark_progress(renderer.blocks.block_mut(position))?;
        }
    }
    if layout.live.is_empty() {
        return Ok(());
    }
    layout.thinking.part = std::mem::take(&mut layout.live);
    let parts = activity::ordered(&exchange.id, &layout.thinking, agent_summaries, live);
    render_content(
        renderer,
        exchange,
        &layout.thinking,
        Some(&layout.questions),
        parts,
    )?;
    if grouped {
        mark_progress(renderer.blocks.block_mut(position))?;
    }
    Ok(())
}

fn render_notices(renderer: &mut EntryRenderer<'_>, exchange: &Exchange) -> Result<()> {
    use forge_exchange::turn::{TurnOutcome, TurnState};

    let id = &exchange.id;
    for (index, record) in exchange.tool_timeout.iter().enumerate() {
        renderer.literal(
            &format!("{id}:tool-timeout:{index}"),
            &tool_outcome::timeout_notice(exchange, record),
            None,
        )?;
    }
    for turn in &exchange.turn {
        for (index, error) in turn.errors().iter().enumerate() {
            renderer.literal(
                &format!("{id}:turn:{}:error:{index}", turn.id()),
                &format!("Provider turn error: {error}"),
                None,
            )?;
        }
        if let TurnState::Finished {
            outcome: TurnOutcome::Completed { stop_reason },
        } = turn.state()
            && let Some(notice) = turn_stop_notice(stop_reason)
        {
            renderer.literal(&format!("{id}:turn:{}:stop-reason", turn.id()), notice, None)?;
        }
    }
    Ok(())
}

fn questions_empty(questions: &QuestionHistory<'_>) -> bool {
    questions.group.is_empty() && questions.nested.is_empty()
}

/// Render the first ordinary call under a retained activity or commentary heading.
#[allow(clippy::too_many_arguments)]
pub(crate) fn first_tool_group(
    exchange: &Exchange,
    placement: FirstToolGroup<'_, '_>,
    entry_id: &str,
    previous: &BufferBlock,
    width: &WidthProfile,
    now_ms: i64,
    heading_display: HeadingDisplay,
    display: &mut crate::identity::DisplayRegistry,
) -> Result<Option<RenderedToolGroup>> {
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
    let excerpts = crate::source_excerpt::ExcerptCache::default();
    let expansion = HashMap::new();
    let tool_limit = HashMap::new();
    let mut renderer = EntryRenderer::new(
        display.for_entry(entry_id.to_owned()),
        profile,
        now_ms,
        super::RenderOptions {
            excerpts: &excerpts,
            leading_separator: false,
            heading_display,
        },
        &expansion,
        &tool_limit,
    );
    match placement {
        FirstToolGroup::EmptyActivity(node) => {
            let mut content = exchange.content(&[node], true)?;
            if !content.take_checks(exchange.turn.iter()).is_empty() {
                return Ok(None);
            }
            let parts = activity::ordered(&exchange.id, &content, &[], &[]);
            render_activity(&mut renderer, exchange, &content, None, None, parts)?;
            renderer.blocks.offset_layout(0, indent.saturating_sub(2) / 2 * 2);
        }
        FirstToolGroup::Commentary(call) => {
            tool::render_group(
                &mut renderer,
                &forge_exchange::ThoughtGroup {
                    call: vec![call],
                    live: true,
                    current: true,
                },
                exchange,
            )?;
            renderer.blocks.offset_layout(0, indent / 2 * 2);
        }
    }
    let mut block = renderer.blocks.take();
    renderer.take_markdown();
    let (Some((group_id, group)), Some((call, output))) = (
        renderer.tool_groups.into_iter().next(),
        renderer.tool.into_iter().next(),
    ) else {
        return Ok(None);
    };
    let heading = renderer.exchange_headings.remove(exchange.id.as_str());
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
        crate::rows::finalize(block, width)?;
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
    Ok(Some(RenderedToolGroup {
        branch: RenderedToolAppend {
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
