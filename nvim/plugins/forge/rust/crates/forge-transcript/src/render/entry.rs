use std::collections::HashMap;

use forge_buffer::node::NodeLifecycle;
use forge_buffer::width::WidthProfile;
use forge_exchange::Exchange;
use forge_exchange::checks::model::CheckRun;
use forge_exchange::timeline::{SessionEventRecord, TimelineEntry, order::DisplayOrder};

use crate::action::TranscriptAction;
use crate::agent::{ChildView, child_heading, summary::ChildSummary};
use crate::entry_document::TranscriptEntry;
use crate::error::Result;
use crate::heading::HeadingDisplay;
use crate::identity::DisplayRegistry;
use crate::message::RenderedTail;
use crate::rows::finalize;
use crate::source_excerpt::ExcerptCache;

use super::{
    EntryRenderer, MarkdownRole, RenderedEntry, checks::check_group, exchange::render_exchange,
};

/// Borrow the source records for one entry in a transcript.
#[derive(Clone, Copy)]
pub enum EntrySource<'source> {
    Exchange {
        id: &'source str,
        exchange: &'source Exchange,
        summaries: &'source [ChildSummary],
        order: Option<DisplayOrder>,
    },
    Notice {
        id: &'source str,
        event: &'source SessionEventRecord,
        order: Option<DisplayOrder>,
    },
    Checks {
        id: &'source str,
        run: &'source CheckRun,
        order: Option<DisplayOrder>,
    },
    /// A partial or unavailable child opened via SelectAgent.
    Child(&'source ChildView<'source>),
    /// Feedback loaded when the revision notice is expanded in saved history.
    SavedReview {
        identity: &'source str,
        exchange_id: &'source str,
        plan_id: &'source str,
        revision: u32,
        detail: &'source forge_history::notice::PlanReviewDetail,
    },
    /// The body of an expanded execution report in saved history.
    SavedReport {
        identity: &'source str,
        exchange_id: &'source str,
        report: &'source forge_plan::implementation_report::ImplementationReport,
    },
    /// One settled Checks fold with its authenticated result records.
    SavedCheckGroup {
        exchange_id: &'source str,
        identity: &'source str,
        runs: &'source [CheckRun],
    },
}

/// Settings for drawing entry separators, linked excerpts, and heading metrics.
pub(crate) struct RenderOptions<'a> {
    /// Output shown at submission for steers in the current exchange.
    pub(crate) excerpts: &'a ExcerptCache,
    pub(crate) leading_separator: bool,
    pub(crate) heading_display: HeadingDisplay,
}

impl<'source> EntrySource<'source> {
    /// Render a single exchange outside the root timeline.
    pub fn standalone(exchange: &'source Exchange) -> Self {
        Self::Exchange {
            id: &exchange.id,
            exchange,
            summaries: &[],
            order: None,
        }
    }

    fn id(self) -> &'source str {
        match self {
            Self::Exchange { id, .. } | Self::Notice { id, .. } | Self::Checks { id, .. } => id,
            Self::Child(agent) => &agent.id,
            Self::SavedReview { identity, .. }
            | Self::SavedReport { identity, .. }
            | Self::SavedCheckGroup { identity, .. } => identity,
        }
    }

    fn exchange_id(self) -> Option<&'source str> {
        match self {
            Self::Exchange { exchange, .. } => Some(&exchange.id),
            Self::Child(agent) => Some(agent.parent_exchange_id.as_str()),
            Self::SavedReview { exchange_id, .. }
            | Self::SavedReport { exchange_id, .. }
            | Self::SavedCheckGroup { exchange_id, .. } => Some(exchange_id),
            Self::Notice { .. } | Self::Checks { .. } => None,
        }
    }

    fn display_order(self) -> Option<DisplayOrder> {
        match self {
            Self::Exchange { order, .. }
            | Self::Notice { order, .. }
            | Self::Checks { order, .. } => order,
            Self::Child(_)
            | Self::SavedReview { .. }
            | Self::SavedReport { .. }
            | Self::SavedCheckGroup { .. } => None,
        }
    }
}

impl<'a> From<&'a TimelineEntry> for EntrySource<'a> {
    fn from(entry: &'a TimelineEntry) -> Self {
        let order = entry.display_order();
        match entry {
            TimelineEntry::Exchange {
                id,
                exchange,
                agent_summaries,
                ..
            } => Self::Exchange {
                id,
                exchange,
                summaries: agent_summaries,
                order,
            },
            TimelineEntry::SessionEvent { id, event, .. } => Self::Notice { id, event, order },
            TimelineEntry::Checks { id, run, .. } => Self::Checks { id, run, order },
        }
    }
}

/// Render one entry, rendering elapsed labels against the caller's presentation time.
pub fn render<'source>(
    entry: impl Into<EntrySource<'source>>,
    width: &WidthProfile,
    now_ms: i64,
    leading_separator: bool,
    expansion: &HashMap<String, bool>,
    tool_limit: &HashMap<String, usize>,
    display: &mut DisplayRegistry,
) -> Result<RenderedEntry> {
    render_with_options(
        entry.into(),
        width,
        now_ms,
        RenderOptions {
            excerpts: &Default::default(),
            leading_separator,
            heading_display: HeadingDisplay::default(),
        },
        expansion,
        tool_limit,
        display,
    )
}

/// Draw one entry and retain its targets, streaming tails, and heading facts.
pub(crate) fn render_with_options(
    entry: EntrySource<'_>,
    width: &WidthProfile,
    now_ms: i64,
    options: RenderOptions<'_>,
    expansion: &HashMap<String, bool>,
    tool_limit: &HashMap<String, usize>,
    display: &mut DisplayRegistry,
) -> Result<RenderedEntry> {
    let mut renderer = EntryRenderer::new(
        display.for_entry(entry.id().to_owned()),
        width.into(),
        now_ms,
        options,
        expansion,
        tool_limit,
    );
    render_rows(&mut renderer, entry)?;
    if renderer.blocks.is_empty() {
        renderer.literal(&format!("{}:empty", entry.id()), "", None)?;
    }
    finish_entry(renderer, entry, width)
}

fn render_rows(renderer: &mut EntryRenderer<'_>, entry: EntrySource<'_>) -> Result<()> {
    match entry {
        EntrySource::Exchange {
            exchange,
            summaries,
            ..
        } => render_exchange(renderer, exchange, summaries, 0),
        EntrySource::Notice { event, .. } => renderer.session_event(event),
        EntrySource::Checks { run, .. } => super::checks::render_run(renderer, run, true, None),
        EntrySource::Child(agent) => render_child(renderer, agent),
        EntrySource::SavedReview {
            identity,
            plan_id,
            revision,
            detail,
            ..
        } => {
            renderer.blocks.enter_indent(2);
            if let Some(comment) = &detail.overall_comment {
                renderer.blocks.markdown(
                    &format!("{identity}:comment"),
                    comment,
                    MarkdownRole::Detail,
                )?;
            }
            super::review::review_comments(renderer, identity, plan_id, revision, &detail.annotation)?;
            renderer.blocks.offset_layout(0, 2);
            renderer.blocks.leave_indent(2);
            Ok(())
        }
        EntrySource::SavedReport {
            identity, report, ..
        } => {
            super::implementation_report::report_body(
                &mut renderer.blocks,
                &format!("{identity}:report"),
                report,
            )?;
            renderer.blocks.offset_layout(0, 4);
            Ok(())
        }
        EntrySource::SavedCheckGroup { identity, runs, .. } => {
            check_group(renderer, identity, runs.iter())
        }
    }
}

fn finish_entry(
    mut renderer: EntryRenderer<'_>,
    entry: EntrySource<'_>,
    width: &WidthProfile,
) -> Result<RenderedEntry> {
    let mut blocks = renderer.blocks.take();
    let mut markdown = renderer.take_markdown();
    let exchange = match entry {
        EntrySource::Exchange { exchange, .. } => Some(exchange),
        _ => None,
    };
    let exchange_id = entry.exchange_id();
    let mut opened_at_ms = exchange.map(|exchange| exchange.created_at_ms);
    let mut message_tail = HashMap::with_capacity(markdown.tails.len());
    for block in &mut blocks {
        if opened_at_ms.is_some() && !block.id.0.ends_with(":separator") {
            block.metadata.exchange_opened_at_ms = opened_at_ms.take();
        }
        if block.metadata.transcript_exchange.is_none() {
            block.metadata.transcript_exchange = exchange_id.map(str::to_owned);
        }
        finalize(block, width)?;
        if let Some(tail) = markdown.tails.remove(&block.id) {
            message_tail.insert(block.id.clone(), RenderedTail::capture(block, width, tail));
        }
    }
    Ok(RenderedEntry {
        fork: None,
        source_session: None,
        order: entry.display_order(),
        workspace_error: renderer.workspace_error,
        entry: TranscriptEntry {
            id: entry.id().to_owned(),
            block: blocks,
        },
        action: renderer.action,
        prompt: renderer.prompt,
        tool: renderer.tool,
        text_body: HashMap::new(),
        tool_groups: renderer.tool_groups,
        exchange_headings: renderer.exchange_headings,
        message_tail,
        syntax: markdown.syntax,
        suggestion: markdown.suggestion_sources,
    })
}

/// Freeze unavailable native-child display clocks without assuming a provider outcome.
fn render_child(renderer: &mut EntryRenderer<'_>, agent: &ChildView<'_>) -> Result<()> {
    let original_now = renderer.now_ms;
    if let Some(boundary) = agent.unavailable_at_ms {
        renderer.now_ms = boundary;
    }
    let rendered = stacker::maybe_grow(64 * 1024, 1024 * 1024, || {
        render_child_content(renderer, agent)
    });
    renderer.now_ms = original_now;
    rendered
}

/// Present native child history without managed-agent action or task controls.
fn render_child_content(renderer: &mut EntryRenderer<'_>, agent: &ChildView<'_>) -> Result<()> {
    use forge_exchange::agent::AgentState;
    use forge_provider_api::agent::AgentOutcome;
    let id = &agent.id;
    let state = agent.state.label();
    let unavailable = agent.unavailable_at_ms.is_some();
    renderer.literal(
        id,
        &child_heading(
            agent.name,
            agent.model.as_deref(),
            if unavailable {
                "observation unavailable"
            } else {
                state
            },
        ),
        Some(TranscriptAction::AgentExchange {
            session_id: agent.id.clone(),
            exchange_id: agent.parent_exchange_id.as_str().to_owned(),
        }),
    )?;
    let section = renderer.blocks.begin_section(2);
    if unavailable {
        renderer.literal(
            &format!("{id}:last-state"),
            &format!("Last native state: {state}"),
            None,
        )?;
    }
    if agent.exchanges.is_empty() && (unavailable || matches!(agent.state, AgentState::Finished(_)))
    {
        renderer.literal(
            &format!("{id}:partial"),
            "The provider supplied no child turn detail.",
            None,
        )?;
    }
    if let Some(task) = agent.task.filter(|task| !task.trim().is_empty()) {
        renderer
            .blocks
            .markdown(&format!("{id}:task"), task, MarkdownRole::Detail)?;
    }
    if let AgentState::Finished(AgentOutcome::Failed(failure)) = agent.state {
        renderer.literal(&format!("{id}:failure"), &failure.to_string(), None)?;
    }
    for exchange in agent.exchanges {
        render_exchange(renderer, exchange, &[], 1)?;
    }
    let finished = unavailable || matches!(agent.state, AgentState::Finished(_));
    let node = renderer.blocks.finish_section(section, id, finished);
    node.lifecycle = if finished {
        NodeLifecycle::Settled
    } else {
        NodeLifecycle::Live
    };
    Ok(())
}
