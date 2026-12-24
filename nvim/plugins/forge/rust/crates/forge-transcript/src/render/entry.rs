use std::collections::{BTreeMap, HashMap};

use forge_buffer::identity::FoldId;
use forge_buffer::node::NodeLifecycle;
use forge_buffer::width::WidthProfile;
use forge_exchange::Exchange;
use forge_exchange::checks::model::CheckRun;
use forge_exchange::timeline::{SessionEventRecord, TimelineEntry, order::DisplayOrder};
use forge_plan::SemanticProgress;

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
    ActivityTail, EntryRenderer, MarkdownRole, RenderedEntry, ResponseTail, checks::check_group,
    exchange::render_exchange,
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
    /// The body of an expanded execution report in indexed history.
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
    /// Active declaration comparison rendered outside chronological timeline entries.
    Comparison {
        id: &'source str,
        execution_id: &'source str,
        progress: &'source SemanticProgress,
    },
}

/// Settings for drawing entry separators, linked excerpts, and heading metrics.
pub struct RenderOptions<'a> {
    /// Output shown at submission for steers in the current exchange.
    pub excerpts: &'a ExcerptCache,
    pub leading_separator: bool,
    pub heading_display: HeadingDisplay,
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
            Self::Exchange { id, .. }
            | Self::Notice { id, .. }
            | Self::Checks { id, .. }
            | Self::Comparison { id, .. } => id,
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
            Self::Notice { .. } | Self::Checks { .. } | Self::Comparison { .. } => None,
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
            | Self::SavedCheckGroup { .. }
            | Self::Comparison { .. } => None,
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
pub fn render_with_options(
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
        EntrySource::Checks { run, .. } => renderer.checks(run, true, None),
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
            renderer.review_comments(identity, plan_id, revision, &detail.annotation)?;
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
        EntrySource::Comparison {
            id,
            execution_id,
            progress,
        } => declaration_comparison(renderer, id, execution_id, progress),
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
    let activity_parent = renderer
        .activity_tail
        .as_ref()
        .map(|id| FoldId(format!("{id}:exchange")));
    let mut next_order = 0;
    let mut next_activity_order = 0;
    let mut message_tail = HashMap::with_capacity(markdown.tails.len());
    for block in &mut blocks {
        if opened_at_ms.is_some() && !block.id.0.ends_with(":separator") {
            block.metadata.exchange_opened_at_ms = opened_at_ms.take();
        }
        if let Some(node) = &block.metadata.node {
            match &node.parent {
                None => next_order = node.order + 1,
                Some(parent) if activity_parent.as_ref() == Some(parent) => {
                    next_activity_order = node.order + 1;
                }
                Some(_) => {}
            }
        }
        if block.metadata.transcript_exchange.is_none() {
            block.metadata.transcript_exchange = exchange_id.map(str::to_owned);
        }
        finalize(block, width)?;
        if let Some(tail) = markdown.tails.remove(&block.id) {
            message_tail.insert(block.id.clone(), RenderedTail::capture(block, width, tail));
        }
    }
    if let Some(exchange) = exchange
        && let Some(heading) = renderer.exchange_headings.get_mut(&exchange.id)
    {
        heading.next_order = next_order;
    }
    let response_tail = renderer
        .response_tail
        .zip(exchange)
        .map(|(section_id, exchange)| ResponseTail {
            section_id,
            turn_id: exchange.turn.last().map(|turn| turn.id().to_owned()),
            order: next_order,
        });
    let activity_tail = renderer.activity_tail.map(|section_id| ActivityTail {
        section_id,
        next_order: next_activity_order,
    });
    Ok(RenderedEntry {
        agent_summary_version: None,
        fork: None,
        fork_source: None,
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
        response_tail,
        activity_tail,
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
    if agent.exchanges.is_empty()
        && (unavailable || matches!(agent.state, AgentState::Finished(_)))
    {
        renderer.literal(
            &format!("{id}:partial"),
            "The provider supplied no child turn detail.",
            None,
        )?;
    }
    if let Some(task) = agent.task
        .filter(|task| !task.trim().is_empty())
    {
        renderer.blocks.markdown(&format!("{id}:task"), task, MarkdownRole::Detail)?;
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


fn declaration_comparison(
    renderer: &mut EntryRenderer<'_>,
    status_id: &str,
    execution_id: &str,
    progress: &SemanticProgress,
) -> Result<()> {
    let identity = format!("{status_id}:implementation:{execution_id}");
    renderer.literal(&identity, "▸ Declaration comparison", None)?;
    let section = renderer.blocks.begin_section(2);
    let mut file = BTreeMap::<&str, Vec<(&str, &str)>>::new();
    for (state, findings) in [
        ("missing", &progress.missing),
        ("different", &progress.different),
        ("unverified", &progress.unverified),
    ] {
        for finding in findings {
            let (path, detail) = finding.split_once(": ").unwrap_or((finding, ""));
            file.entry(path).or_default().push((state, detail));
        }
    }
    for (path, findings) in &file {
        let file_id = format!(
            "{identity}:{}",
            forge_plan::digest(path.as_bytes())
        );
        let state = findings
            .iter()
            .map(|(state, _)| *state)
            .collect::<std::collections::BTreeSet<_>>()
            .into_iter()
            .collect::<Vec<_>>()
            .join(" · ");
        renderer.literal(&file_id, &format!("▸ {path} · {state}"), None)?;
        let detail_section = renderer.blocks.begin_section(2);
        for (index, (state, detail)) in findings.iter().enumerate() {
            renderer.literal(
                &format!("{file_id}:finding:{index}"),
                if detail.is_empty() { state } else { detail },
                None,
            )?;
        }
        renderer.blocks.finish_section(detail_section, &file_id, true);
    }
    if !progress.matched.is_empty() {
        let matched_id = format!("{identity}:matched");
        renderer.literal(
            &matched_id,
            &format!("▸ Matched files · {}", progress.matched.len()),
            None,
        )?;
        let matched_section = renderer.blocks.begin_section(2);
        for path in &progress.matched {
            renderer.literal(
                &format!(
                    "{identity}:{}",
                    forge_plan::digest(path.as_bytes())
                ),
                path,
                None,
            )?;
        }
        renderer.blocks.finish_section(matched_section, &matched_id, true);
    }
    renderer.blocks.finish_section(section, &identity, true);
    Ok(())
}
