//! Render saved exchange rows and their pinned text ranges.

use crate::clock::{Clock as _, SystemClock};
use crate::session::presentation::saved_diff::DiffSource;

use std::collections::{HashMap, HashSet};
use std::sync::Arc;

use crate::error::{Context, Result, ensure};
use forge_buffer::identity::{BlockId, FoldId, TargetId};
use forge_buffer::node::{NodeDisplay, NodeKind, NodeState};
use forge_buffer::width::WidthProfile;
use forge_history::projection::exchange::{self as records, Opening};
use forge_provider_api::usage::TokenUsage;
use rusqlite::Connection;

use crate::history::objects::ObjectStore;
use crate::session::ExchangeState;
use crate::session::agents::summary::ChildSummary;
use crate::session::presentation::identity::DisplayRegistry;
use crate::session::presentation::projection::{
    self, ActivityPart, ContentGroupKind, ProjectedEntry, ProjectionSource, TranscriptAction,
    retained_row_action, retained_row_action_at, retained_saved_question_action,
};
use forge_history::projection::{self as persisted, InheritedRow, TextPrefixBatch};
use forge_transcript::checks::SettledCheckHeading;
use forge_transcript::heading::{
    HeadingDisplay, HeadingMeasurements, ToolTally, settled_exchange_heading,
};
use forge_transcript::transcript::TranscriptRenderer;

use super::super::{
    activity::{self, Activity, DisplayKind, DisplayOrder},
    artifact::record::ArtifactId,
    check::record as saved_check,
    checkpoint::IndexedCheckpointDiff,
    exchange::ExchangeOwner,
    exchange_summary::record::CompletedExchangeSummary,
    fork_lineage,
    notice::{self, Notice, NoticeKind, PlanNotice, StatusNotice},
    question::display::{self as saved_question, SavedQuestion, SavedQuestionDetails},
};
use super::{
    Body, DocumentBodyPage, DocumentTextBody, DocumentTextRole, deferred_block,
    retain_indexed_summary, retained_text,
};

pub(super) mod activity_render;
pub(crate) use activity_render::render_resident_compaction;
mod question_render;

struct TextRange<'stream> {
    stream_id: &'stream str,
    byte_end: u64,
}

#[derive(Clone, Copy)]
enum TextRead<'source> {
    Preview,
    Batch(&'source TextPrefixBatch<'source>),
    AddressOnly,
}

impl TextRead<'_> {
    fn read(
        self,
        connection: &Connection,
        body: Body<'_>,
        role: DocumentTextRole,
    ) -> Result<DocumentTextBody> {
        let byte_end = body.byte_end.context("saved text has no pinned extent")?;
        let bytes = match self {
            Self::Preview => return DocumentTextBody::preview(connection, body, role),
            Self::Batch(prefixes) => Arc::clone(
                prefixes
                    .get(&(body.stream_id, u64::try_from(byte_end)?))
                    .context("saved text omitted from its batch")?,
            ),
            Self::AddressOnly => Arc::from([]),
        };
        Ok(DocumentTextBody {
            stream_id: body.stream_id.to_owned(),
            byte_end,
            bytes,
            role,
            access_label: None,
        })
    }
}

/// Width-independent display facts for one local exchange.
#[derive(Debug)]
pub(in crate::history::event_store) struct SavedExchange {
    session_id: String,
    recorded_close: bool,
    opened_at_ms: i64,
    opening: Opening,
    opening_stream_id: Option<String>,
    has_agents: bool,
    has_plan_edits: bool,
    failure: Option<String>,
    summary: DisplaySummary,
    notices: Vec<Notice>,
}

#[derive(Debug)]
enum DisplaySummary {
    Closed(Box<CompletedExchangeSummary>),
    Detached(Box<DetachedExchangeSummary>),
}

/// Retained display facts for an exchange without a committed result.
#[derive(Debug)]
struct DetachedExchangeSummary {
    /// Owning exchange.
    exchange_id: i64,
    /// Lifecycle inferred from the recorded Stop marker.
    state: ExchangeState,
    /// Exclusive extent of the opening text.
    opening_text_end_byte: Option<u64>,
    /// Access label shown with the opening.
    opening_access_label: Option<String>,
    /// Whether the visible prefix contains Thought detail.
    thinking_has_detail: bool,
    /// Display measurements from persisted observations.
    measurements: HeadingMeasurements,
}

#[derive(Default)]
struct ExpandedSections {
    thought: Option<Vec<ProjectedEntry>>,
    checks: Option<ProjectedEntry>,
    agents: Option<ProjectedEntry>,
    questions: Option<Vec<ProjectedEntry>>,
    notice_details: HashMap<i64, Vec<ProjectedEntry>>,
}

/// A history read snapshot and the object store for versions it retains.
pub(super) struct DisplayReader<'snapshot> {
    /// Read snapshot shared by metadata and its pinned content.
    pub(super) connection: &'snapshot Connection,
    /// Object store that owns the referenced versions.
    pub(super) objects: &'snapshot ObjectStore,
}

/// Width and permissions for projecting one viewer's saved timeline.
#[derive(Clone, Copy)]
pub(crate) struct DisplayView<'viewer> {
    /// Session whose saved rows grant visibility of actions.
    pub(crate) session_id: &'viewer str,
    /// Presentation profile for the active document.
    pub(crate) width: &'viewer WidthProfile,
    /// Effective token display preference.
    pub(crate) heading_display: HeadingDisplay,
}

struct OrderedThoughtRow {
    position: DisplayOrder,
    after_tool: bool,
    kind: ThoughtRowKind,
    rows: Vec<ProjectedEntry>,
    group_notices: Vec<ProjectedEntry>,
}

#[derive(Clone, Copy, Eq, PartialEq)]
enum ThoughtRowKind {
    Steer,
    Tool,
    Commentary,
    Boundary,
    Direct,
    Group(ContentGroupKind),
}

impl SavedExchange {
    fn from_record(record: records::TimelineExchange) -> Self {
        let mut has_plan_edits = false;
        let summary = match record.summary {
            Some(summary) => {
                has_plan_edits = summary.has_plan_edits;
                DisplaySummary::Closed(summary)
            }
            None => DisplaySummary::Detached(Box::new(DetachedExchangeSummary {
                exchange_id: record.id,
                state: record.state,
                opening_text_end_byte: record.opening_text_end_byte,
                opening_access_label: record.opening_access_label,
                thinking_has_detail: false,
                measurements: HeadingMeasurements {
                    elapsed_ms: None,
                    tools: ToolTally {
                        successful: 0,
                        denied: 0,
                        total: 0,
                    },
                    tool_duration_ms: None,
                    usage: TokenUsage::default(),
                    output_tokens: None,
                    estimated_model_active_ms: 0,
                    context_before: None,
                    context_after: None,
                },
            })),
        };
        let mut exchange = Self::from_opening(record.opening, summary);
        exchange.has_plan_edits = has_plan_edits;
        exchange.recorded_close = record.closed;
        exchange
    }

    fn from_opening(record: records::OpeningRecord, summary: DisplaySummary) -> Self {
        Self {
            session_id: record.session_id,
            recorded_close: false,
            opened_at_ms: record.opened_at_ms,
            opening: record.opening,
            opening_stream_id: record.opening_stream_id,
            has_agents: record.has_agents,
            has_plan_edits: false,
            failure: record.failure,
            summary,
            notices: Vec::new(),
        }
    }

    fn display_order(&self) -> DisplayOrder {
        DisplayOrder(self.opened_at_ms, DisplayKind::Exchange, self.id())
    }

    fn id(&self) -> i64 {
        match &self.summary {
            DisplaySummary::Closed(summary) => summary.exchange_id,
            DisplaySummary::Detached(summary) => summary.exchange_id,
        }
    }

    fn closed(&self) -> Option<&CompletedExchangeSummary> {
        match &self.summary {
            DisplaySummary::Closed(summary) => Some(summary),
            DisplaySummary::Detached(_) => None,
        }
    }

    fn has_thought(&self) -> bool {
        if self.has_agents || self.notices.iter().any(agent_interaction_notice) {
            return true;
        }
        match &self.summary {
            DisplaySummary::Closed(summary) => summary.thinking_has_detail,
            DisplaySummary::Detached(summary) => summary.thinking_has_detail,
        }
    }

    fn has_questions(&self) -> bool {
        self.closed()
            .is_some_and(|summary| question_counts(summary).iter().any(|(count, _)| *count > 0))
    }

    fn opening_body(&self) -> Result<Option<TextRange<'_>>> {
        let end_byte = match &self.summary {
            DisplaySummary::Closed(summary) => summary.opening_text_end_byte,
            DisplaySummary::Detached(summary) => summary.opening_text_end_byte,
        };
        text_range(self.opening_stream_id.as_deref(), end_byte)
    }

    fn opening_access_label(&self) -> Option<&str> {
        match &self.summary {
            DisplaySummary::Closed(summary) => summary.opening_access_label.as_deref(),
            DisplaySummary::Detached(summary) => summary.opening_access_label.as_deref(),
        }
    }

    fn response_body(&self) -> Result<Option<(TextRange<'_>, i64)>> {
        match &self.summary {
            DisplaySummary::Closed(summary) => {
                let range = text_range(
                    summary.response_stream_id.as_deref(),
                    summary.response_text_end_byte,
                )?;
                match (range, summary.response_at_ms) {
                    (Some(range), Some(at_ms)) => Ok(Some((range, at_ms))),
                    (None, None) => Ok(None),
                    _ => crate::error::bail!(
                        "exchange {} has an incomplete response reference",
                        self.id()
                    ),
                }
            }
            DisplaySummary::Detached(_) => Ok(None),
        }
    }
}

/// Capture one timeline's exchange previews and notice headers in a read snapshot.
pub(super) fn read_collapsed(
    connection: &Connection,
    session_id: &str,
    inherited_ids: &[i64],
) -> Result<(Vec<records::TimelineExchange>, Vec<Notice>)> {
    let started = std::time::Instant::now();
    let exchanges = records::collapsed_exchanges(
        connection,
        session_id,
        inherited_ids,
        crate::session::presentation::sections::PAGE_BYTES,
    )?;
    tracing::info!(
        event_name = "startup.sql",
        session_id,
        phase = "T1",
        duration_ms = started.elapsed().as_secs_f64() * 1000.0,
        rows = exchanges.len()
    );
    let ids = exchanges
        .iter()
        .map(|exchange| exchange.id)
        .collect::<Vec<_>>();
    let started = std::time::Instant::now();
    let notices = notice::current_for_timeline(connection, session_id, &ids)?;
    tracing::info!(
        event_name = "startup.sql",
        session_id,
        phase = "T2",
        duration_ms = started.elapsed().as_secs_f64() * 1000.0,
        rows = notices.len()
    );
    Ok((exchanges, notices))
}

/// Format the captured headers and bounded text previews without reading saved detail.
pub(super) fn collapsed_exchanges(
    connection: &Connection,
    session_id: &str,
    records: Vec<records::TimelineExchange>,
    mut notices: HashMap<i64, Vec<Notice>>,
    width: &WidthProfile,
    heading_display: HeadingDisplay,
) -> Result<Vec<(DisplayOrder, ProjectedEntry)>> {
    let mut projected = Vec::with_capacity(records.len());
    for mut record in records {
        let opening_preview = record.opening_preview.take();
        let response_preview = record.response_preview.take();
        let mut exchange = SavedExchange::from_record(record);
        exchange.notices = notices.remove(&exchange.id()).unwrap_or_default();
        let mut prefixes = TextPrefixBatch::new();
        if matches!(exchange.opening, Opening::Prompt { .. })
            && let Some(range) = exchange.opening_body()?
        {
            prefixes.insert(
                (range.stream_id, range.byte_end),
                Arc::from(opening_preview.context("saved opening omitted from its batch")?),
            );
        }
        if let Some((range, _)) = exchange.response_body()? {
            prefixes.insert(
                (range.stream_id, range.byte_end),
                Arc::from(response_preview.context("saved response omitted from its batch")?),
            );
        }
        let entry = render_exchange_with_sections(
            connection,
            width,
            &exchange,
            heading_display,
            ExpandedSections::default(),
            TextRead::Batch(&prefixes),
            session_id,
        )?;
        projected.push((exchange.display_order(), entry));
    }
    Ok(projected)
}

/// Project one visible exchange from the same saved fields as the history list.
pub(super) fn collapsed_exchange(
    connection: &Connection,
    session_id: &str,
    exchange_id: i64,
    width: &WidthProfile,
    heading_display: HeadingDisplay,
) -> Result<Option<ProjectedEntry>> {
    let inherited_ids = fork_lineage::inherited_exchange_ids(connection, session_id)?;
    let Some(exchange) = saved_exchange(connection, session_id, exchange_id, &inherited_ids)?
    else {
        return Ok(None);
    };
    let mut entry = render_exchange_with_sections(
        connection,
        width,
        &exchange,
        heading_display,
        ExpandedSections::default(),
        TextRead::Preview,
        session_id,
    )?;
    if has_preceding_entry(connection, session_id, &inherited_ids, &exchange)? {
        super::prepend_exchange_separator(width, &mut entry)?;
    }
    Ok(Some(entry))
}

/// Load the display facts for one visible local or inherited exchange without reading its text bytes.
pub(in crate::history::event_store) fn saved_exchange(
    connection: &Connection,
    session_id: &str,
    exchange_id: i64,
    inherited_ids: &[i64],
) -> Result<Option<SavedExchange>> {
    let Some(record) = records::saved_exchange(connection, session_id, exchange_id, inherited_ids)?
    else {
        return Ok(None);
    };
    let mut exchange = SavedExchange::from_record(record);
    exchange.notices = notice::current_for_exchanges(connection, &[exchange_id])?;
    Ok(Some(exchange))
}

/// Render a conversation fork's immediate origin and bind the whole row to its source.
pub(crate) fn fork_notice(
    session_id: &str,
    notice: &fork_lineage::ForkNotice,
    width: &WidthProfile,
    leading_separator: bool,
) -> Result<ProjectedEntry> {
    let renderer = TranscriptRenderer::new(width)?;
    let age =
        forge_buffer::presentation_time::relative_ms(notice.created_at_ms, SystemClock.now_ms());
    let id = BlockId(format!("fork-notice:{session_id}"));
    let heading = renderer.fork_divider(id, &notice.parent_name, &age)?;
    let mut entry = ProjectedEntry::retained_block(heading, width, false)?;
    entry.fork = Some(notice.clone());
    entry.order = Some(notice.display_order());
    retained_row_action_at(
        &mut entry,
        TargetId(format!("fork-source:{}", notice.parent_id)),
        TranscriptAction::Session {
            session_id: notice.parent_id.clone(),
        },
    );
    if leading_separator {
        super::prepend_exchange_separator(width, &mut entry)?;
    }
    Ok(entry)
}

/// Project standalone notices from the same saved records used by fork snapshots.
pub(in crate::history::event_store) fn standalone_notices(
    notices: Vec<Notice>,
    session_id: &str,
    width: &WidthProfile,
) -> Result<Vec<(DisplayOrder, ProjectedEntry)>> {
    let renderer = TranscriptRenderer::new(width)?;
    notices
        .into_iter()
        .map(|notice| {
            let entry = render_notice(width, &renderer, session_id, None, &notice)?;
            let position = DisplayOrder(notice.display_at_ms, DisplayKind::Notice, notice.id);
            Ok((position, entry))
        })
        .collect()
}

/// Project completed standalone compactions in the same ordering as local exchanges and notices.
pub(in crate::history::event_store) fn standalone_compactions(
    compactions: Vec<activity::ActivityRow>,
    width: &WidthProfile,
) -> Result<Vec<(DisplayOrder, ProjectedEntry)>> {
    let mut entries = Vec::new();
    for row in compactions {
        if let Activity::Compaction(compaction) = &row.activity
            && let Some(entry) =
                activity_render::render_compaction(width, None, row.id, compaction)?
        {
            entries.push((row.display_order(), entry));
        }
    }
    Ok(entries)
}

/// Read a standalone compaction when a live operation refreshes its saved row.
pub(super) fn standalone_compaction(
    connection: &Connection,
    session_id: &str,
    thread_id: &str,
    operation_id: &str,
    width: &WidthProfile,
) -> Result<Option<ProjectedEntry>> {
    let Some(row) =
        activity::standalone_compaction(connection, session_id, thread_id, operation_id)?
    else {
        return Ok(None);
    };
    let Activity::Compaction(compaction) = &row.activity else {
        unreachable!("standalone compaction query uses the compaction decoder");
    };
    let mut entry = activity_render::render_compaction(width, None, row.id, compaction)?;
    if let Some(entry) = &mut entry {
        entry.order = Some(row.display_order());
    }
    Ok(entry)
}

/// Check whether a saved exchange needs a separator before its opening.
pub(super) fn has_preceding_entry(
    connection: &Connection,
    session_id: &str,
    inherited_ids: &[i64],
    exchange: &SavedExchange,
) -> Result<bool> {
    persisted::has_preceding_entry(
        connection,
        session_id,
        inherited_ids,
        exchange.display_order(),
    )
    .map_err(crate::HarnessError::from)
}

/// Render selected saved folds from the exchange's own rows.
pub(super) fn expanded_exchange(
    reader: DisplayReader<'_>,
    view: DisplayView<'_>,
    exchange_id: i64,
    folds: &HashSet<FoldId>,
    live_checks: Option<&crate::session::checks::ResidentCheckRuns>,
) -> Result<Option<ProjectedEntry>> {
    expanded_saved_exchange(reader, view, exchange_id, folds, live_checks, None)
}

/// Project only the requested indexed sections, including committed progress when selected.
pub(super) fn expanded_saved_exchange(
    reader: DisplayReader<'_>,
    view: DisplayView<'_>,
    exchange_id: i64,
    folds: &HashSet<FoldId>,
    live_checks: Option<&crate::session::checks::ResidentCheckRuns>,
    detail_scope: Option<&BlockId>,
) -> Result<Option<ProjectedEntry>> {
    let connection = reader.connection;
    let DisplayView {
        session_id,
        width,
        heading_display,
    } = view;
    let inherited_ids = fork_lineage::inherited_exchange_ids(connection, session_id)?;
    let Some(exchange) = saved_exchange(connection, session_id, exchange_id, &inherited_ids)?
    else {
        return Ok(None);
    };
    // A nested address needs the shape of Thought before it can load its own data.
    // Only opening Thought itself displays the prefixes of its authored rows.
    let thought_text =
        if detail_scope.is_some_and(|block| block.0 != format!("{exchange_id}:summary")) {
            TextRead::AddressOnly
        } else {
            TextRead::Preview
        };
    let sections =
        render_expanded_sections(&reader, &view, &exchange, folds, live_checks, thought_text)?;
    let mut entry = render_exchange_with_sections(
        connection,
        width,
        &exchange,
        heading_display,
        sections,
        if detail_scope.is_some() {
            TextRead::AddressOnly
        } else {
            TextRead::Preview
        },
        session_id,
    )?;
    if has_preceding_entry(connection, session_id, &inherited_ids, &exchange)? {
        super::prepend_exchange_separator(width, &mut entry)?;
    }
    Ok(Some(entry))
}

fn render_expanded_sections(
    reader: &DisplayReader<'_>,
    view: &DisplayView<'_>,
    exchange: &SavedExchange,
    folds: &HashSet<FoldId>,
    live_checks: Option<&crate::session::checks::ResidentCheckRuns>,
    thought_text: TextRead<'_>,
) -> Result<ExpandedSections> {
    let DisplayReader {
        connection,
        objects,
    } = *reader;
    let DisplayView {
        session_id: viewing_session_id,
        width,
        heading_display,
    } = *view;
    let exchange_id = exchange.id();
    let key = exchange_id.to_string();
    let mut sections = ExpandedSections::default();
    let owner = ExchangeOwner {
        session_id: &exchange.session_id,
        exchange_id: &key,
    };
    for notice in &exchange.notices {
        let id = format!("notice:{}", notice.id);
        if !folds.contains(&FoldId(id.clone())) {
            continue;
        }
        let details = match notice.kind {
            NoticeKind::ImplementationReport(artifact_id) => {
                let report =
                    super::super::exchange::report::read_saved(connection, objects, artifact_id)?;
                vec![projection::project(
                    ProjectionSource::RetainedReport {
                        exchange_id: &key,
                        identity: &id,
                        report: &report,
                    },
                    width,
                    0,
                    false,
                    &HashMap::new(),
                    &HashMap::new(),
                    &mut DisplayRegistry::for_history(exchange.opened_at_ms),
                )?]
            }
            NoticeKind::Plan {
                review: Some(artifact_id),
                activity,
                ref plan_id,
                revision,
            } => {
                let review = notice::read_plan_review(connection, objects, artifact_id)?;
                if matches!(activity, PlanNotice::RevisionRequested)
                    && !review.annotation.is_empty()
                {
                    vec![projection::project(
                        ProjectionSource::RetainedReview {
                            exchange_id: &key,
                            identity: &id,
                            plan_id,
                            revision,
                            detail: &review,
                        },
                        width,
                        0,
                        false,
                        &HashMap::new(),
                        &HashMap::new(),
                        &mut DisplayRegistry::for_history(exchange.opened_at_ms),
                    )?]
                } else {
                    render_plan_patches(
                        width,
                        viewing_session_id,
                        &key,
                        notice.id,
                        artifact_id,
                        review.artifact,
                    )?
                }
            }
            _ => continue,
        };
        sections.notice_details.insert(notice.id, details);
    }
    let agent_summary_open = folds.contains(&FoldId(format!("{key}:agents")));
    let thought_open = folds.contains(&FoldId(format!("{key}:exchange"))) && exchange.has_thought();
    let children = if exchange.has_agents && (agent_summary_open || thought_open) {
        crate::history::history_observed::observed_summaries(connection, exchange_id)?
    } else {
        Vec::new()
    };
    if agent_summary_open && !children.is_empty() {
        let labels =
            crate::session::agents::summary::labels(&children, heading_display, width.into())?;
        let renderer = TranscriptRenderer::new(width)?;
        for label in labels {
            let id = BlockId(format!("{key}:agents:{}", label.suffix));
            let mut block = renderer.literal(id, &label.label, 2)?;
            block.metadata.transcript_exchange = Some(key.clone());
            let mut row = ProjectedEntry::retained_block(block, width, false)?;
            if let Some(child_key) = label.child_key {
                retained_row_action(
                    &mut row,
                    TranscriptAction::AgentExchange {
                        session_id: child_key.to_owned(),
                        exchange_id: key.clone(),
                    },
                );
            }
            if let Some(group) = &mut sections.agents {
                group.retain_rows([row]);
            } else {
                sections.agents = Some(row);
            }
        }
    }
    if folds.contains(&FoldId(format!("{key}:questions"))) && exchange.has_questions() {
        let questions = saved_question::list(connection, &[exchange_id])?;
        sections.questions = Some(render_question_groups(
            connection,
            width,
            exchange_id,
            &questions,
            folds,
        )?);
    }
    if thought_open {
        let rows = activity::exchange(connection, exchange_id)?;
        let tool_positions: HashMap<_, _> = rows
            .iter()
            .filter(|row| matches!(row.activity, Activity::Tool(_)))
            .map(|row| (row.id, row.display_order()))
            .collect();
        let mut approval_timeouts = HashMap::<(i64, &str), Vec<&Notice>>::new();
        for notice in exchange
            .notices
            .iter()
            .filter(|notice| approval_timeout_notice(notice))
        {
            if let Some(owner) = notice.turn_id.zip(notice.tool_item_id.as_deref()) {
                approval_timeouts.entry(owner).or_default().push(notice);
            }
        }
        let renderer = TranscriptRenderer::new(width)?;
        let mut entries = children
            .iter()
            .map(|child| render_agent_spawn(width, &renderer, &key, child))
            .collect::<Result<Vec<_>>>()?;
        for notice in exchange
            .notices
            .iter()
            .filter(|notice| agent_interaction_notice(notice))
        {
            entries.push(OrderedThoughtRow {
                position: DisplayOrder(notice.display_at_ms, DisplayKind::Notice, notice.id),
                after_tool: false,
                kind: ThoughtRowKind::Group(ContentGroupKind::InteractedAgents),
                rows: vec![render_notice(
                    width,
                    &renderer,
                    viewing_session_id,
                    Some(&key),
                    notice,
                )?],
                group_notices: Vec::new(),
            });
        }
        for row in &rows {
            let projected = activity_render::render(
                connection,
                &exchange.session_id,
                &key,
                width,
                row,
                thought_text,
            )?;
            let kind = match &row.activity {
                Activity::Tool(_) => ThoughtRowKind::Tool,
                Activity::Steer(_) => ThoughtRowKind::Steer,
                Activity::Text(text) => match text.kind {
                    activity::TextKind::Commentary => ThoughtRowKind::Commentary,
                    activity::TextKind::EarlierAnswer => ThoughtRowKind::Boundary,
                },
                Activity::Instruction { .. } => {
                    ThoughtRowKind::Group(ContentGroupKind::Instructions)
                }
                Activity::Skill(_) => ThoughtRowKind::Group(ContentGroupKind::Skills),
                _ => ThoughtRowKind::Direct,
            };
            let group_notices = match &row.activity {
                Activity::Tool(tool) => row
                    .turn_id
                    .and_then(|turn| approval_timeouts.remove(&(turn, tool.item_id.as_str()))),
                _ => None,
            }
            .into_iter()
            .flatten()
            .map(|notice| render_notice(width, &renderer, viewing_session_id, Some(&key), notice))
            .collect::<Result<Vec<_>>>()?;
            let owning_tool = match &row.activity {
                Activity::Skill(skill) => tool_positions.get(&skill.tool_call_id).copied(),
                _ => None,
            };
            entries.push(OrderedThoughtRow {
                position: owning_tool.unwrap_or_else(|| row.display_order()),
                after_tool: owning_tool.is_some(),
                kind,
                rows: projected,
                group_notices,
            });
        }
        entries.sort_by_key(|row| (row.position, row.after_tool));
        sections.thought = Some(render_activity(width, &key, entries)?);
    }
    if folds.contains(&FoldId(format!("{key}:results:checks")))
        && exchange
            .closed()
            .is_some_and(|summary| summary.check_has_detail)
    {
        let checks = saved_check::runs_in_order(connection, owner)?;
        let mut runs = Vec::new();
        for check in checks {
            if let Some(mut run) = check.load_result(connection, objects, owner)? {
                if let Some(live_checks) = live_checks {
                    live_checks.attach_output(&mut run);
                }
                runs.push(run);
            }
        }
        if !runs.is_empty() {
            let identity = format!("{key}:results");
            let expansion = folds.iter().map(|fold| (fold.0.clone(), true)).collect();
            sections.checks = Some(projection::project(
                ProjectionSource::RetainedCheckGroup {
                    exchange_id: &key,
                    identity: &identity,
                    runs: &runs,
                },
                width,
                0,
                false,
                &expansion,
                &HashMap::new(),
                &mut DisplayRegistry::for_history(exchange.opened_at_ms),
            )?);
        }
    }
    Ok(sections)
}

fn render_agent_spawn(
    width: &WidthProfile,
    renderer: &TranscriptRenderer<'_>,
    exchange_id: &str,
    child: &ChildSummary,
) -> Result<OrderedThoughtRow> {
    let id = BlockId(format!("{exchange_id}:spawn:{}", child.key));
    let mut block = renderer.notice_heading(id, &child.spawn_label())?;
    block.metadata.transcript_exchange = Some(exchange_id.to_owned());
    let mut row = ProjectedEntry::retained_block(block, width, false)?;
    retained_row_action(
        &mut row,
        TranscriptAction::AgentExchange {
            session_id: child.key.clone(),
            exchange_id: exchange_id.to_owned(),
        },
    );
    Ok(OrderedThoughtRow {
        // Keep the query's child order and place spawns before notices with the same timestamp.
        position: DisplayOrder(child.started, DisplayKind::Notice, 0),
        after_tool: false,
        kind: ThoughtRowKind::Group(ContentGroupKind::SpawnedAgents),
        rows: vec![row],
        group_notices: Vec::new(),
    })
}

fn render_plan_patches(
    width: &WidthProfile,
    viewing_session_id: &str,
    exchange_id: &str,
    notice_id: i64,
    artifact_id: ArtifactId,
    artifact: Option<crate::session::ArtifactChange>,
) -> Result<Vec<ProjectedEntry>> {
    use super::IndexedPlanPatch;
    use forge_diff::patch::UnifiedPatch;

    let Some(artifact) = artifact else {
        return Ok(Vec::new());
    };
    let mut rows = Vec::new();
    let overview = artifact
        .declaration
        .as_ref()
        .map(|declaration| declaration.document_diff.as_str());
    let patches = [
        (
            "changes",
            "Proposed changes",
            Some(artifact.diff_text.as_str()),
            IndexedPlanPatch::proposed_changes(viewing_session_id, notice_id, artifact_id),
        ),
        (
            "overview",
            "Document overview",
            overview,
            IndexedPlanPatch::document_overview(viewing_session_id, notice_id, artifact_id),
        ),
    ];
    for (suffix, label, text, source) in patches {
        let Some(text) = text.filter(|text| !text.trim().is_empty()) else {
            continue;
        };
        let stats = UnifiedPatch::parse(text)?.display()?.stats();
        rows.push(ProjectedEntry::retained_plan_patch(
            width,
            exchange_id,
            format!("notice:{notice_id}:{suffix}"),
            label,
            stats,
            source,
        )?);
    }
    Ok(rows)
}

fn render_activity(
    width: &WidthProfile,
    exchange_id: &str,
    mut ordered: Vec<OrderedThoughtRow>,
) -> Result<Vec<ProjectedEntry>> {
    if let Some(first) = ordered.iter().position(|row| {
        matches!(
            row.kind,
            ThoughtRowKind::Commentary
                | ThoughtRowKind::Tool
                | ThoughtRowKind::Group(
                    ContentGroupKind::SpawnedAgents | ContentGroupKind::InteractedAgents
                )
                | ThoughtRowKind::Boundary
        )
    }) && matches!(
        ordered[first].kind,
        ThoughtRowKind::Tool
            | ThoughtRowKind::Group(
                ContentGroupKind::SpawnedAgents | ContentGroupKind::InteractedAgents
            )
    ) {
        let heading = ProjectedEntry::retained_prose(
            BlockId(format!("{exchange_id}:initial")),
            projection::INITIAL_COMMENTARY,
            projection::MarkdownRole::Commentary,
            None,
            exchange_id,
            width,
        )?;
        ordered.insert(
            first,
            OrderedThoughtRow {
                position: ordered[first].position,
                after_tool: false,
                kind: ThoughtRowKind::Commentary,
                rows: vec![heading],
                group_notices: Vec::new(),
            },
        );
    }
    let spans = projection::commentary_sections(ordered.iter().map(|row| match row.kind {
        ThoughtRowKind::Commentary => ActivityPart::Commentary {
            has_activity: false,
        },
        ThoughtRowKind::Tool | ThoughtRowKind::Steer | ThoughtRowKind::Group(_) => {
            ActivityPart::Activity
        }
        ThoughtRowKind::Boundary => ActivityPart::Boundary,
        _ => ActivityPart::Event,
    }));
    let mut entries = ordered.into_iter();
    let mut result = Vec::new();
    let mut position = 0;
    for span in spans {
        let before = entries.by_ref().take(*span.start() - position);
        result.extend(group_activity(width, exchange_id, before)?);
        let mut heading = entries
            .next()
            .and_then(|mut row| row.rows.pop())
            .context("missing saved commentary heading")?;
        let children = entries.by_ref().take(span.end() - span.start());
        heading.retain_rows(group_activity(width, exchange_id, children)?);
        let id = heading.entry.id.clone();
        heading.finish_activity(&id, NodeKind::Thought)?;
        result.push(heading);
        position = *span.end() + 1;
    }
    result.extend(group_activity(width, exchange_id, entries)?);
    Ok(result)
}

fn group_activity(
    width: &WidthProfile,
    exchange_id: &str,
    ordered: impl Iterator<Item = OrderedThoughtRow>,
) -> Result<Vec<ProjectedEntry>> {
    let mut output = Vec::new();
    let mut entries = ordered.peekable();
    while let Some(OrderedThoughtRow {
        position,
        kind,
        mut rows,
        mut group_notices,
        ..
    }) = entries.next()
    {
        if matches!(kind, ThoughtRowKind::Tool) {
            while let Some(tool) = entries.next_if(|row| matches!(row.kind, ThoughtRowKind::Tool)) {
                rows.extend(tool.rows);
                group_notices.extend(tool.group_notices);
            }
            output.push(ProjectedEntry::retained_tool_group(
                width,
                exchange_id,
                position.2,
                rows,
            )?);
            output.extend(group_notices);
            continue;
        }
        let ThoughtRowKind::Group(grouped_kind) = kind else {
            output.extend(rows);
            continue;
        };
        while let Some(next) = entries.next_if(|row| row.kind == kind) {
            rows.extend(next.rows);
        }
        if rows.len() == 1 {
            output.extend(rows);
        } else {
            output.push(retained_activity_group(
                width,
                exchange_id,
                grouped_kind,
                rows,
            )?);
        }
    }
    Ok(output)
}

fn retained_activity_group(
    width: &WidthProfile,
    exchange_id: &str,
    kind: ContentGroupKind,
    rows: Vec<ProjectedEntry>,
) -> Result<ProjectedEntry> {
    let key = kind.key();
    let label = kind.heading(rows.len());
    let first = rows
        .first()
        .context("activity group has no child rows")?
        .entry
        .id
        .clone();
    let id = BlockId(format!("{exchange_id}:activity-group:{key}:{first}"));
    let renderer = TranscriptRenderer::new(width)?;
    let mut heading = projection::activity_literal(&renderer, id.clone(), &label)?;
    heading.metadata.transcript_exchange = Some(exchange_id.to_owned());
    let mut group = ProjectedEntry::retained_block(heading, width, false)?;
    group.retain_rows(rows);
    group.finish_activity(&id.0, NodeKind::Group)?;
    Ok(group)
}

fn render_question_groups(
    connection: &Connection,
    width: &WidthProfile,
    exchange_id: i64,
    questions: &[SavedQuestion],
    folds: &HashSet<FoldId>,
) -> Result<Vec<ProjectedEntry>> {
    let mut groups = Vec::<Vec<&SavedQuestion>>::new();
    let mut group_index = HashMap::<&str, usize>::new();
    for question in questions
        .iter()
        .filter(|question| question.exchange_id == exchange_id)
    {
        let index = *group_index
            .entry(&question.question_set_id)
            .or_insert_with(|| {
                groups.push(Vec::new());
                groups.len() - 1
            });
        groups[index].push(question);
    }
    let exchange_id = exchange_id.to_string();
    groups
        .into_iter()
        .map(|mut group| {
            group.sort_by_key(|question| question.ordinal);
            let first = group[0];
            let expanded = folds.contains(&question_render::group_fold(
                &exchange_id,
                &first.question_set_id,
            ));
            let details = if expanded {
                group
                    .iter()
                    .map(|question| saved_question::details(connection, question))
                    .collect::<forge_history::Result<Vec<_>>>()?
            } else {
                Vec::new()
            };
            let rows = group
                .into_iter()
                .enumerate()
                .map(|(index, question)| (question, details.get(index)))
                .collect::<Vec<_>>();
            question_render::group(connection, width, &exchange_id, &rows)
        })
        .collect()
}

/// Read a deferred body through its visible saved row and pinned content references.
pub(super) fn body_page(
    connection: &Connection,
    objects: &ObjectStore,
    session_id: &str,
    block: &BlockId,
    offset: usize,
    limit: usize,
) -> Result<Option<DocumentBodyPage>> {
    if let Some(notice_id) = block
        .0
        .strip_prefix("notice:")
        .and_then(|id| id.parse().ok())
    {
        let mut notice = visible_notice(connection, session_id, notice_id)?;
        if notice.is_none()
            && let Some(exchange_id) = persisted::inherited_row_exchange(
                connection,
                session_id,
                InheritedRow::Notice,
                notice_id,
            )?
        {
            notice = exchange_notice(connection, exchange_id, notice_id)?;
        }
        let Some(notice) = notice else {
            return Ok(None);
        };
        if let NoticeKind::Plan {
            review: Some(artifact_id),
            ..
        } = notice.kind
        {
            let detail = notice::read_plan_review(connection, objects, artifact_id)?;
            return Ok(Some(super::windowed_document_body(
                detail.markdown().into_bytes(),
                offset,
                limit,
            )));
        }
        return notice
            .body
            .map(|body| {
                range_page(
                    connection,
                    &body.stream_id,
                    usize::try_from(body.end_byte)?,
                    offset,
                    limit,
                )
            })
            .transpose();
    }
    if let Some(compaction_id) = block
        .0
        .strip_prefix("compaction:")
        .and_then(|id| id.parse().ok())
    {
        let mut compaction =
            activity::visible_local_compaction_by_id(connection, session_id, compaction_id)?;
        if compaction.is_none()
            && let Some(exchange_id) = persisted::inherited_row_exchange(
                connection,
                session_id,
                InheritedRow::Compaction,
                compaction_id,
            )?
        {
            compaction = exchange_compaction(connection, exchange_id, compaction_id)?;
        }
        let Some(compaction) = compaction else {
            return Ok(None);
        };
        return compaction_page(connection, compaction, offset, limit).map(Some);
    }
    let Some((exchange_id, suffix)) = block.0.split_once(':') else {
        return Ok(None);
    };
    let Ok(exchange_id) = exchange_id.parse::<i64>() else {
        return Ok(None);
    };
    if !matches!(suffix, "prompt" | "start" | "origin") {
        return Ok(None);
    }
    let inherited_ids = fork_lineage::inherited_exchange_ids(connection, session_id)?;
    let Some(exchange) = saved_exchange(connection, session_id, exchange_id, &inherited_ids)?
    else {
        return Ok(None);
    };
    if let Opening::AnsweredQuestions { ref set_id, .. } = exchange.opening {
        return Ok(Some(answered_opening_page(
            connection, &exchange, set_id, offset, limit,
        )?));
    }
    exchange
        .opening_body()?
        .map(|body| {
            range_page(
                connection,
                body.stream_id,
                usize::try_from(body.byte_end)?,
                offset,
                limit,
            )
        })
        .transpose()
}

/// Read the addressed question from its session's saved display rows.
pub(in crate::history::event_store) fn saved_question_set(
    connection: &Connection,
    viewing_session: &str,
    exchange_id: i64,
    set_id: &str,
) -> Result<Vec<(SavedQuestion, SavedQuestionDetails)>> {
    let local = persisted::opening_question(connection, viewing_session, exchange_id)?;
    if let Some(opening_set) = local {
        let answer_opening = (opening_set.as_deref() == Some(set_id)).then_some(exchange_id);
        return saved_question::list(connection, &[exchange_id])?
            .into_iter()
            .filter(|question| reaches_question(question, set_id, answer_opening))
            .map(|question| {
                let details = saved_question::details(connection, &question)?;
                Ok((question, details))
            })
            .collect();
    }
    Ok(Vec::new())
}

fn reaches_question(question: &SavedQuestion, set_id: &str, answer_opening: Option<i64>) -> bool {
    question.question_set_id == set_id
        || matches!(question.resolution, saved_question::Resolution::Answered { opening_exchange_id: Some(owner), .. }
            if answer_opening == Some(owner))
}

fn answered_opening_page(
    connection: &Connection,
    exchange: &SavedExchange,
    set_id: &str,
    offset: usize,
    limit: usize,
) -> Result<DocumentBodyPage> {
    let mut markdown = String::new();
    for question in saved_question::list(connection, &[exchange.id()])? {
        if !reaches_question(&question, set_id, Some(exchange.id())) {
            continue;
        }
        let details = saved_question::details(connection, &question)?;
        let saved_question::Resolution::Answered {
            answer_message_id,
            opening_exchange_id,
            ..
        } = question.resolution
        else {
            continue;
        };
        if opening_exchange_id == Some(exchange.id())
            && let Some(answer) = details
                .messages
                .iter()
                .find(|message| message.id == answer_message_id)
        {
            use std::fmt::Write as _;
            writeln!(
                &mut markdown,
                "### {}\n\n{}\n\n**Answer**\n\n{}\n",
                question.header,
                question.wording.read(connection)?,
                answer.text.read(connection)?
            )
            .map_err(|error| crate::HarnessError::External(Box::new(error)))?;
        }
    }
    Ok(super::windowed_document_body(
        markdown.into_bytes(),
        offset,
        limit,
    ))
}

fn range_page(
    connection: &Connection,
    stream_id: &str,
    byte_end: usize,
    offset: usize,
    limit: usize,
) -> Result<DocumentBodyPage> {
    let body = Body {
        stream_id,
        byte_end: Some(byte_end),
    };
    let page = body.read(connection, offset, limit)?;
    Ok(DocumentBodyPage {
        bytes: page.content,
        next_offset: page.next_offset,
    })
}

/// Read an addressed notice visible in the session.
pub(in crate::history::event_store) fn visible_notice(
    connection: &Connection,
    session_id: &str,
    notice_id: i64,
) -> Result<Option<Notice>> {
    notice::current_for_session_by_id(connection, session_id, notice_id)
        .map_err(crate::HarnessError::from)
}

fn compaction_page(
    connection: &Connection,
    compaction: activity::Compaction,
    offset: usize,
    limit: usize,
) -> Result<DocumentBodyPage> {
    let detail = compaction.detail.as_ref().map_or(0, |range| range.end_byte);
    let summary = compaction
        .summary
        .as_ref()
        .map_or(0, |range| range.end_byte);
    let separator: &[u8] = if detail > 0 && summary > 0 {
        b"\n\n"
    } else {
        b""
    };
    let summary_start = detail
        .checked_add(separator.len())
        .context("compaction extent overflow")?;
    let total = summary_start
        .checked_add(summary)
        .context("compaction extent overflow")?;
    ensure!(limit > 0, "body page limit must be greater than zero");
    ensure!(offset <= total, "body offset exceeds its visible extent");
    let page_end = offset.saturating_add(limit).min(total);
    let mut bytes = Vec::new();
    if let Some(range) = compaction.detail
        && offset < page_end.min(detail)
    {
        bytes.extend(
            range_page(
                connection,
                &range.stream_id,
                detail,
                offset,
                page_end.min(detail) - offset,
            )?
            .bytes,
        );
    }
    let separator_from = offset.clamp(detail, summary_start) - detail;
    let separator_to = page_end.clamp(detail, summary_start) - detail;
    if separator_from < separator_to {
        bytes.extend_from_slice(&separator[separator_from..separator_to]);
    }
    if let Some(range) = compaction.summary
        && offset.max(summary_start) < page_end
    {
        let start = offset.max(summary_start);
        bytes.extend(
            range_page(
                connection,
                &range.stream_id,
                summary,
                start - summary_start,
                page_end - start,
            )?
            .bytes,
        );
    }
    Ok(DocumentBodyPage {
        bytes,
        next_offset: (page_end < total).then_some(page_end),
    })
}

fn text_range(stream_id: Option<&str>, byte_end: Option<u64>) -> Result<Option<TextRange<'_>>> {
    match (stream_id, byte_end) {
        (Some(stream_id), Some(byte_end)) => Ok(Some(TextRange {
            stream_id,
            byte_end,
        })),
        (None, None) => Ok(None),
        _ => crate::error::bail!("incomplete saved text range"),
    }
}

fn render_exchange_with_sections(
    connection: &Connection,
    width: &WidthProfile,
    exchange: &SavedExchange,
    heading_display: HeadingDisplay,
    mut sections: ExpandedSections,
    text_read: TextRead<'_>,
    viewing_session_id: &str,
) -> Result<ProjectedEntry> {
    let id = exchange.id().to_string();
    let renderer = TranscriptRenderer::new(width)?;
    let mut entry = render_opening(connection, width, &renderer, exchange, &id, text_read)?;
    entry.entry.block[0].metadata.exchange_opened_at_ms = Some(exchange.opened_at_ms);
    entry.entry.id.clone_from(&id);
    entry.retain_rows([render_thought(
        width,
        exchange,
        &id,
        heading_display,
        sections.thought.take(),
    )?]);
    if let Some(summary) = exchange.closed().filter(|_| exchange.has_questions()) {
        let heading = question_heading(summary);
        let mut group = render_group(
            width,
            &renderer,
            &id,
            "questions",
            &heading,
            sections.questions.is_none(),
        )?;
        if let Some(rows) = sections.questions.take() {
            group.retain_rows(rows);
            ProjectedEntry::retained_fold(&mut group.entry.block, 0, NodeKind::Group)?;
        }
        entry.retain_rows([group]);
    }
    if let Some(diagnostic) = &exchange.failure {
        let mut block =
            renderer.literal(BlockId(format!("{id}:results:failure")), diagnostic, 2)?;
        block.metadata.transcript_exchange = Some(id.clone());
        entry.retain_rows([ProjectedEntry::retained_block(block, width, false)?]);
    }
    if let Some(summary) = exchange.closed() {
        if exchange.has_agents {
            entry.agent_summary_version = Some(summary.agent_revision.to_string());
        }
        entry.retain_rows(workspace_results(
            width,
            &renderer,
            exchange,
            summary,
            viewing_session_id,
            &id,
        )?);
        entry.retain_rows(render_sections(
            width,
            &renderer,
            summary,
            heading_display,
            &id,
            exchange.has_agents,
            &mut sections,
        )?);
    }
    let response = exchange.response_body()?;
    let mut notice_details = sections.notice_details;
    let (before_response, after_response) = exchange
        .notices
        .iter()
        .filter(|notice| !approval_timeout_notice(notice) && !agent_interaction_notice(notice))
        .partition::<Vec<_>, _>(|notice| {
            !terminal_notice(&notice.kind)
                && response.as_ref().is_none_or(|(body, at_ms)| {
                    let response_turn = super::super::message::display_address(body.stream_id)
                        .and_then(|(turn, _)| turn.parse::<i64>().ok());
                    notice.display_at_ms < *at_ms
                        || matches!(
                            notice.kind,
                            NoticeKind::Plan {
                                activity: PlanNotice::Submitted,
                                ..
                            }
                        ) && response_turn.is_some()
                            && notice.turn_id == response_turn
                })
        });
    for notice in before_response {
        entry.retain_rows([render_expanded_notice(
            width,
            &renderer,
            viewing_session_id,
            &id,
            notice,
            notice_details.remove(&notice.id),
        )?]);
    }
    if let Some((response, _)) = response {
        let block_id = message_block_id(response.stream_id, || format!("{id}:response"));
        let body = read_text(connection, &response, DocumentTextRole::Response, text_read)?;
        entry.retain_rows([retained_text(body, &renderer, block_id, &id, width)?]);
    }
    for notice in after_response {
        entry.retain_rows([render_expanded_notice(
            width,
            &renderer,
            viewing_session_id,
            &id,
            notice,
            notice_details.remove(&notice.id),
        )?]);
    }
    entry.order = Some(exchange.display_order());
    entry.saved_exchange = Some((exchange.session_id.clone(), exchange.recorded_close));
    if exchange.session_id != viewing_session_id {
        entry.restrict_fork_navigation();
    }
    Ok(entry)
}

/// Find a notice inside an exchange whose visibility the caller already validated.
pub(super) fn exchange_notice(
    connection: &Connection,
    exchange_id: i64,
    notice_id: i64,
) -> Result<Option<Notice>> {
    Ok(notice::current_for_exchanges(connection, &[exchange_id])?
        .into_iter()
        .find(|notice| notice.id == notice_id))
}

/// Find a settled compaction inside an exchange whose visibility the caller already validated.
pub(super) fn exchange_compaction(
    connection: &Connection,
    exchange_id: i64,
    compaction_id: i64,
) -> Result<Option<activity::Compaction>> {
    Ok(activity::exchange(connection, exchange_id)?
        .into_iter()
        .find_map(|row| match row.activity {
            Activity::Compaction(compaction) if row.id == compaction_id => Some(compaction),
            _ => None,
        }))
}

fn message_block_id(stream_id: &str, other_id: impl FnOnce() -> String) -> BlockId {
    BlockId(
        super::super::message::display_address(stream_id)
            .map_or_else(other_id, |(turn, item)| format!("{turn}:content:{item}")),
    )
}

fn render_expanded_notice(
    width: &WidthProfile,
    renderer: &TranscriptRenderer<'_>,
    session_id: &str,
    exchange_id: &str,
    notice: &Notice,
    details: Option<Vec<ProjectedEntry>>,
) -> Result<ProjectedEntry> {
    let mut entry = render_notice(width, renderer, session_id, Some(exchange_id), notice)?;
    if let Some(details) = details.filter(|rows| !rows.is_empty()) {
        if matches!(
            notice.kind,
            NoticeKind::Plan {
                activity: PlanNotice::RevisionRequested,
                ..
            }
        ) {
            // The structured thread replaces the deferred Markdown summary.
            entry.entry.block.truncate(1);
            if let Some(node) = &mut entry.entry.block[0].metadata.node {
                node.more = false;
            }
        }
        entry.retain_rows(details);
    } else if matches!(notice.kind, NoticeKind::ImplementationReport(_)) {
        let heading = &entry.entry.block[0].id;
        let placeholder = deferred_block(heading, exchange_id);
        entry.entry.block.push(placeholder);
    } else {
        return Ok(entry);
    }
    ProjectedEntry::retained_fold(&mut entry.entry.block, 0, NodeKind::Group)?;
    if matches!(notice.kind, NoticeKind::ImplementationReport(_)) {
        TranscriptRenderer::fold_marker(&mut entry.entry.block[0]);
        TranscriptRenderer::resolve_marker(&mut entry.entry.block[0])?;
    }
    Ok(entry)
}

/// Use only summary counts and immutable references when projecting a collapsed exchange.
fn workspace_results(
    width: &WidthProfile,
    renderer: &TranscriptRenderer<'_>,
    exchange: &SavedExchange,
    summary: &CompletedExchangeSummary,
    viewing_session_id: &str,
    exchange_id: &str,
) -> Result<Vec<ProjectedEntry>> {
    use crate::session::presentation::projection::workspace::{self, Checkpoint, Edits};
    use forge_diff::patch::PatchStats;
    use forge_exchange::change::replay::EditComparison;

    let stats =
        |files: u64, additions: Option<u64>, deletions: Option<u64>| -> Result<PatchStats> {
            Ok(PatchStats {
                file_count: files.try_into()?,
                additions: additions
                    .context("workspace result has no addition count")?
                    .try_into()?,
                deletions: deletions
                    .context("workspace result has no deletion count")?
                    .try_into()?,
            })
        };
    let edits = if let Some(files) = summary.edit_file_count {
        let action = summary
            .edit_object_id
            .as_ref()
            .map(|object_id| TranscriptAction::Diff {
                source: DiffSource::Reported(crate::history::IndexedFileChanges::reported(
                    viewing_session_id,
                    summary.exchange_id,
                    object_id.clone(),
                )),
                syntax: false,
            });
        let comparison = match summary.edit_comparison.as_deref() {
            _ if files > 0 && action.is_none() => EditComparison::Incomplete,
            Some("matches") => EditComparison::Matches,
            Some("differs") => EditComparison::Differs,
            _ => EditComparison::Incomplete,
        };
        Some(Edits {
            stats: stats(
                files,
                summary.edit_added_line_count,
                summary.edit_deleted_line_count,
            )?,
            comparison,
            action,
        })
    } else {
        None
    };
    ensure!(
        summary.file_edits_unavailable_reason.is_some() == summary.file_edits_diagnostic.is_some(),
        "checkpoint summary has incomplete failure details"
    );
    let checkpoint = if let Some(diagnostic) = &summary.file_edits_diagnostic {
        Checkpoint::Unavailable(diagnostic)
    } else if let Some(files) = summary.file_changed_count {
        let before = summary
            .file_checkpoint_before_id
            .clone()
            .context("checkpoint has no baseline")?;
        let after = summary
            .file_checkpoint_after_id
            .clone()
            .context("checkpoint has no closing capture")?;
        Checkpoint::Captured {
            stats: stats(
                files,
                summary.file_added_line_count,
                summary.file_deleted_line_count,
            )?,
            action: TranscriptAction::Diff {
                source: DiffSource::Checkpoint(IndexedCheckpointDiff::new(
                    &exchange.session_id,
                    summary.exchange_id,
                    before,
                    after,
                )),
                syntax: false,
            },
            suffix: "",
        }
    } else {
        Checkpoint::Absent
    };
    let mut rows = workspace::rows(renderer, exchange_id, edits, checkpoint)?;
    if exchange.has_plan_edits && exchange.session_id == viewing_session_id {
        let source =
            crate::history::IndexedFileChanges::plan(viewing_session_id, summary.exchange_id, None);
        rows.insert(0, workspace::plan_edits(renderer, exchange_id, source)?);
    }
    rows.into_iter()
        .map(|row| workspace::retained(row, width, exchange_id))
        .collect()
}

fn render_sections(
    width: &WidthProfile,
    renderer: &TranscriptRenderer<'_>,
    summary: &CompletedExchangeSummary,
    heading_display: HeadingDisplay,
    exchange_id: &str,
    has_agents: bool,
    sections: &mut ExpandedSections,
) -> Result<Vec<ProjectedEntry>> {
    let mut rows = Vec::new();
    if let Some(checks) = sections.checks.take() {
        rows.push(checks);
    } else if let Some(state) = summary.check_latest_state {
        let heading = SettledCheckHeading {
            state,
            diagnostic: summary.check_latest_diagnostic.as_deref(),
            duration_ms: summary.check_duration_ms,
            run_count: summary.check_run_count,
            definitions: (
                summary.check_definition_passed_count,
                summary.check_definition_count,
            ),
            cases: (summary.check_case_passed_count, summary.check_case_count),
        };
        rows.push(render_group(
            width,
            renderer,
            exchange_id,
            "results:checks",
            &heading.label(),
            summary.check_has_detail,
        )?);
    }
    if has_agents {
        let agent_heading = forge_transcript::agent::summary_label(
            &summary.agent_totals,
            0,
            summary.agent_closed_count.unwrap_or_default(),
            summary.agent_incomplete_count.unwrap_or_default(),
            heading_display,
        );
        let mut group = render_group(
            width,
            renderer,
            exchange_id,
            "agents",
            &agent_heading,
            sections.agents.is_none(),
        )?;
        if let Some(agents) = sections.agents.take() {
            group.retain_rows([agents]);
            ProjectedEntry::retained_fold(&mut group.entry.block, 0, NodeKind::Group)?;
        }
        rows.push(group);
    }
    Ok(rows)
}

fn question_counts(summary: &CompletedExchangeSummary) -> [(u64, &str); 4] {
    [
        (summary.question_pending_count, "pending"),
        (summary.question_answered_count, "answered"),
        (summary.question_withdrawn_count, "withdrawn"),
        (summary.question_moved_count, "answered later"),
    ]
}

fn question_heading(summary: &CompletedExchangeSummary) -> String {
    let mut heading = String::from("Questions");
    for (count, label) in question_counts(summary) {
        if count > 0 {
            heading.push_str(&format!(" · {count} {label}"));
        }
    }
    heading
}

fn render_group(
    width: &WidthProfile,
    renderer: &TranscriptRenderer<'_>,
    exchange_id: &str,
    suffix: &str,
    label: &str,
    fold: bool,
) -> Result<ProjectedEntry> {
    let id = BlockId(format!("{exchange_id}:{suffix}"));
    let mut heading = renderer.literal(id.clone(), label, 0)?;
    heading.metadata.transcript_exchange = Some(exchange_id.to_owned());
    let mut entry = ProjectedEntry::retained_block(heading, width, false)?;
    if fold {
        entry.entry.block.push(deferred_block(&id, exchange_id));
        ProjectedEntry::retained_fold(&mut entry.entry.block, 0, NodeKind::Group)?;
    }
    Ok(entry)
}

fn terminal_notice(kind: &NoticeKind) -> bool {
    matches!(
        kind,
        NoticeKind::Status(
            StatusNotice::ToolTimeout
                | StatusNotice::TurnDiagnostic
                | StatusNotice::TurnRefused
                | StatusNotice::TurnTokenLimit
                | StatusNotice::TurnRequestLimit
        )
    )
}

fn approval_timeout_notice(notice: &Notice) -> bool {
    matches!(
        notice.kind,
        NoticeKind::Status(StatusNotice::ApprovalTimeout)
    )
}

fn agent_interaction_notice(notice: &Notice) -> bool {
    matches!(
        notice.kind,
        NoticeKind::Status(StatusNotice::AgentInteraction)
    )
}

/// Render a notice and bind its action to its committed target.
pub(in crate::history::event_store) fn render_notice(
    width: &WidthProfile,
    renderer: &TranscriptRenderer<'_>,
    session_id: &str,
    exchange_id: Option<&str>,
    notice: &Notice,
) -> Result<ProjectedEntry> {
    let id = BlockId(format!("notice:{}", notice.id));
    let mut heading = renderer.notice_heading(id.clone(), &notice.heading)?;
    heading.metadata.transcript_exchange = exchange_id.map(str::to_owned);
    let mut entry = ProjectedEntry::retained_block(heading, width, false)?;
    if notice.body.is_some()
        || matches!(
            notice.kind,
            NoticeKind::Plan {
                review: Some(_),
                ..
            }
        )
    {
        retain_indexed_summary(&mut entry, &id.0)?;
        TranscriptRenderer::fold_marker(&mut entry.entry.block[0]);
        TranscriptRenderer::resolve_marker(&mut entry.entry.block[0])?;
    }
    let action = match &notice.kind {
        NoticeKind::File { path } => Some(TranscriptAction::File {
            path: path.clone(),
            line: 1,
            column: None,
        }),
        NoticeKind::Plan {
            plan_id, revision, ..
        } => Some(TranscriptAction::Plan {
            plan_id: plan_id.clone(),
            revision: Some(*revision),
        }),
        NoticeKind::HostFileChange(artifact_id) => Some(TranscriptAction::Diff {
            source: DiffSource::Reported(crate::history::IndexedFileChanges::saved_host(
                session_id,
                notice.id,
                *artifact_id,
            )),
            syntax: false,
        }),
        NoticeKind::ImplementationReport(_) => {
            exchange_id.map(crate::session::planning::implementation_report::review_action)
        }
        NoticeKind::Status(_) => None,
    };
    if let Some(action) = action {
        retained_row_action(&mut entry, action);
    }
    Ok(entry)
}

fn render_opening(
    connection: &Connection,
    width: &WidthProfile,
    renderer: &TranscriptRenderer<'_>,
    exchange: &SavedExchange,
    exchange_id: &str,
    text_read: TextRead<'_>,
) -> Result<ProjectedEntry> {
    let prompt_id = BlockId(format!("{exchange_id}:prompt"));
    match &exchange.opening {
        Opening::Prompt { input_id } => {
            if let Some(range) = exchange.opening_body()? {
                let mut body = read_text(connection, &range, DocumentTextRole::Prompt, text_read)?;
                body.access_label = exchange.opening_access_label().map(str::to_owned);
                let mut entry = retained_text(body, renderer, prompt_id, exchange_id, width)?;
                entry.entry.block[0]
                    .metadata
                    .prompt_input_id
                    .clone_from(input_id);
                return Ok(entry);
            }
            let mut block = renderer.literal(prompt_id, "Exchange", 0)?;
            block.metadata.transcript_exchange = Some(exchange_id.to_owned());
            ProjectedEntry::retained_block(block, width, false)
        }
        Opening::AnsweredQuestions { set_id, count } => {
            let noun = if *count == 1 { "question" } else { "questions" };
            let label = format!("▸ Answered {count} {noun}");
            let mut block = renderer.literal(prompt_id.clone(), &label, 0)?;
            block.metadata.transcript_exchange = Some(exchange_id.to_owned());
            TranscriptRenderer::question_prompt(&mut block);
            let mut entry = ProjectedEntry::retained_block(block, width, false)?;
            entry.prompt.push(prompt_id.clone());
            retained_saved_question_action(&mut entry, exchange.id(), set_id);
            retain_indexed_summary(&mut entry, &prompt_id.0)?;
            Ok(entry)
        }
        Opening::TaskStarted(start) => render_task_opening(
            width,
            renderer,
            exchange,
            exchange_id,
            "start",
            &start.heading(),
        ),
        Opening::TaskContinuation { reason } => render_task_opening(
            width,
            renderer,
            exchange,
            exchange_id,
            "origin",
            TranscriptRenderer::continuation_heading(reason),
        ),
    }
}

fn render_task_opening(
    width: &WidthProfile,
    renderer: &TranscriptRenderer<'_>,
    exchange: &SavedExchange,
    exchange_id: &str,
    suffix: &str,
    heading: &str,
) -> Result<ProjectedEntry> {
    let id = BlockId(format!("{exchange_id}:{suffix}"));
    let mut block = renderer.notice_heading(id.clone(), heading)?;
    block.metadata.transcript_exchange = Some(exchange_id.to_owned());
    let mut entry = ProjectedEntry::retained_block(block, width, true)?;
    if exchange
        .opening_body()?
        .is_some_and(|body| body.byte_end > 0)
    {
        retain_indexed_summary(&mut entry, &id.0)?;
        TranscriptRenderer::fold_marker(&mut entry.entry.block[0]);
        TranscriptRenderer::resolve_marker(&mut entry.entry.block[0])?;
    }
    Ok(entry)
}

fn render_thought(
    width: &WidthProfile,
    exchange: &SavedExchange,
    exchange_id: &str,
    heading_display: HeadingDisplay,
    detail: Option<Vec<ProjectedEntry>>,
) -> Result<ProjectedEntry> {
    let id = BlockId(format!("{exchange_id}:summary"));
    let closed_measurements;
    let (state, measurements) = match &exchange.summary {
        DisplaySummary::Closed(summary) => {
            closed_measurements = HeadingMeasurements {
                elapsed_ms: summary.exchange_elapsed_ms,
                tools: ToolTally {
                    successful: usize::try_from(summary.tool_success_count)?,
                    denied: usize::try_from(summary.tool_denial_count)?,
                    total: usize::try_from(summary.tool_count)?,
                },
                tool_duration_ms: summary.tool_duration_ms,
                usage: TokenUsage {
                    input: summary.token_input_count,
                    cached_input: summary.token_cached_input_count,
                    output: summary.token_output_count,
                    reasoning: None,
                },
                output_tokens: summary.response_token_output_count,
                estimated_model_active_ms: summary.estimated_model_active_ms,
                context_before: summary.context_before,
                context_after: summary.context_after,
            };
            (summary.exchange_outcome.state(), &closed_measurements)
        }
        DisplaySummary::Detached(summary) => (summary.state, &summary.measurements),
    };
    let mut heading =
        settled_exchange_heading(width, id.clone(), state, measurements, heading_display)?;
    heading.metadata.transcript_exchange = Some(exchange_id.to_owned());
    let mut entry = ProjectedEntry::retained_block(heading, width, false)?;
    if exchange.has_thought() {
        if let Some(detail) = detail.filter(|rows| !rows.is_empty()) {
            entry.retain_rows(detail);
        } else {
            entry.entry.block.push(deferred_block(&id, exchange_id));
        }
        entry.finish_activity(&format!("{exchange_id}:exchange"), NodeKind::Exchange)?;
    } else {
        entry.entry.block[0].metadata.node = Some(NodeState::new(
            FoldId(id.0),
            NodeKind::Exchange,
            NodeDisplay::Heading,
        ));
    }
    Ok(entry)
}

fn read_text(
    connection: &Connection,
    range: &TextRange<'_>,
    role: DocumentTextRole,
    text_read: TextRead<'_>,
) -> Result<DocumentTextBody> {
    text_read.read(
        connection,
        Body {
            stream_id: range.stream_id,
            byte_end: Some(usize::try_from(range.byte_end)?),
        },
        role,
    )
}
