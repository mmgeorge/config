//! Render saved exchange rows and their pinned text ranges.

use std::collections::{HashMap, HashSet};
use std::sync::Arc;

use crate::error::{Context, Result, ensure};
use forge_buffer::identity::{BlockId, FoldId};
use forge_buffer::node::{NodeDisplay, NodeKind, NodeState};
use forge_buffer::width::WidthProfile;
use forge_harness_storage::projection::exchange::{self as records, Opening, SavedAgentResult};
use forge_provider_api::usage::TokenUsage;
use forge_transcript::agent::{AgentModel, AgentResult};
pub(super) use records::saved_agents;
use rusqlite::Connection;

use crate::buffer::identity::DisplayRegistry;
use crate::buffer::projection::{
    self, ActivityPart, ContentGroupKind, ProjectedEntry, ProjectionSource, TranscriptAction,
    retained_row_action, retained_saved_question_action,
};
use crate::exchange::ExchangeState;
use crate::storage::objects::ObjectStore;
use forge_harness_storage::projection::{self as persisted, InheritedRow, TextPrefixBatch};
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
mod open;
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
pub(in crate::storage::event_store) struct SavedExchange {
    session_id: String,
    opened_at_ms: i64,
    opening: Opening,
    opening_stream_id: Option<String>,
    has_agents: bool,
    has_plan_edits: bool,
    failure: Option<String>,
    summary: DisplaySummary,
    notices: Vec<Notice>,
    questions: Vec<SavedQuestion>,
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
    agents_expanded: bool,
    observed_heading: Option<String>,
    questions: Option<Vec<ProjectedEntry>>,
    notice_patches: HashMap<i64, Vec<ProjectedEntry>>,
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
pub(super) struct DisplayView<'viewer> {
    /// Session whose saved rows grant visibility of actions.
    pub(super) session_id: &'viewer str,
    /// Presentation profile for the active document.
    pub(super) width: &'viewer WidthProfile,
    /// Effective token display preference.
    pub(super) heading_display: HeadingDisplay,
}

struct OrderedThoughtRow<'question> {
    position: DisplayOrder,
    question_id: Option<&'question str>,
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
    fn closed_record(record: records::ClosedExchange) -> Self {
        let mut exchange = Self::from_opening(record.opening, DisplaySummary::Closed(record.summary));
        exchange.has_plan_edits = record.has_plan_edits;
        exchange
    }

    fn from_opening(record: records::OpeningRecord, summary: DisplaySummary) -> Self {
        Self {
            session_id: record.session_id,
            opened_at_ms: record.opened_at_ms,
            opening: record.opening,
            opening_stream_id: record.opening_stream_id,
            has_agents: record.has_agents,
            has_plan_edits: false,
            failure: record.failure,
            summary,
            notices: Vec::new(),
            questions: Vec::new(),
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
        match &self.summary {
            DisplaySummary::Closed(summary) => summary.thinking_has_detail,
            DisplaySummary::Detached(summary) => summary.thinking_has_detail,
        }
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

/// Project all exchanges selected by the session and its fork lineage.
///
/// Use the caller's read snapshot for both the heading facts and the pinned text ranges.
pub(super) fn collapsed_exchanges(
    connection: &Connection,
    session_id: &str,
    inherited_ids: &[i64],
    width: &WidthProfile,
    heading_display: HeadingDisplay,
) -> Result<Vec<(DisplayOrder, ProjectedEntry)>> {
    let mut exchanges = records::collapsed_exchanges(connection, session_id, inherited_ids)?
        .into_iter()
        .map(SavedExchange::closed_record)
        .collect::<Vec<_>>();
    exchanges.extend(open::unfinished_exchanges(connection, session_id, None)?);
    let exchange_ids = exchanges.iter().map(SavedExchange::id).collect::<Vec<_>>();
    // Native child notices commit independently of the root summary. Read only visible headers.
    let mut notices = exchange_notices(connection, &exchange_ids)?;
    let mut questions = HashMap::<i64, Vec<SavedQuestion>>::new();
    for question in saved_question::list(connection, &exchange_ids)? {
        questions
            .entry(question.exchange_id)
            .or_default()
            .push(question);
    }
    for exchange in &mut exchanges {
        exchange.notices = notices.remove(&exchange.id()).unwrap_or_default();
        exchange.questions = questions.remove(&exchange.id()).unwrap_or_default();
    }
    let prefixes = read_text_prefixes(connection, &exchanges)?;
    let mut projected = Vec::with_capacity(exchanges.len());
    for exchange in &exchanges {
        let entry = render_exchange_with_sections(
            connection,
            width,
            exchange,
            heading_display,
            ExpandedSections::default(),
            TextRead::Batch(&prefixes),
            session_id,
        )?;
        projected.push((exchange.display_order(), entry));
    }
    Ok(projected)
}

fn read_text_prefixes<'source>(
    connection: &Connection,
    exchanges: &'source [SavedExchange],
) -> Result<TextPrefixBatch<'source>> {
    let mut seen = HashSet::new();
    let mut ranges = Vec::new();
    for exchange in exchanges {
        let opening = if matches!(exchange.opening, Opening::Prompt { .. }) {
            exchange.opening_body()?
        } else {
            None
        };
        let response = exchange.response_body()?.map(|(range, _)| range);
        for (is_opening, range) in [(true, opening), (false, response)] {
            if let Some(range) = range {
                let key = (range.stream_id, range.byte_end);
                if seen.insert(key) {
                    ranges.push((range.stream_id, range.byte_end, is_opening));
                }
            }
        }
    }
    persisted::text_prefixes(connection, ranges, crate::buffer::sections::PAGE_BYTES)
        .map_err(crate::HarnessError::from)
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
pub(in crate::storage::event_store) fn saved_exchange(
    connection: &Connection,
    session_id: &str,
    exchange_id: i64,
    inherited_ids: &[i64],
) -> Result<Option<SavedExchange>> {
    let Some(record) = records::saved_exchange(connection, session_id, exchange_id, inherited_ids)? else {
        return open::unfinished_exchange(connection, session_id, exchange_id);
    };
    let mut exchange = SavedExchange::closed_record(record);
    exchange.notices = notice::current_for_exchanges(connection, &[exchange_id])?;
    exchange.questions = saved_question::list(connection, &[exchange_id])?
        .into_iter()
        .filter(|question| question.exchange_id == exchange_id)
        .collect();
    Ok(Some(exchange))
}

/// Project standalone notices from the same saved records used by fork snapshots.
pub(in crate::storage::event_store) fn standalone_notices(
    connection: &Connection,
    session_id: &str,
    width: &WidthProfile,
) -> Result<Vec<(DisplayOrder, ProjectedEntry)>> {
    let renderer = TranscriptRenderer::new(width)?;
    notice::current_for_session(connection, session_id)?
        .into_iter()
        .map(|notice| {
            let entry = render_notice(width, &renderer, session_id, None, &notice)?;
            let position = DisplayOrder(notice.display_at_ms, DisplayKind::Notice, notice.id);
            Ok((position, entry))
        })
        .collect()
}

/// Project completed standalone compactions in the same ordering as local exchanges and notices.
pub(in crate::storage::event_store) fn standalone_compactions(
    connection: &Connection,
    session_id: &str,
    width: &WidthProfile,
) -> Result<Vec<(DisplayOrder, ProjectedEntry)>> {
    let mut entries = Vec::new();
    for row in activity::standalone_compactions(connection, session_id)? {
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
    live_checks: Option<&crate::checks::ResidentCheckRuns>,
) -> Result<Option<ProjectedEntry>> {
    expanded_saved_exchange(reader, view, exchange_id, folds, live_checks, None)
}

/// Project only the requested indexed sections, including committed progress when selected.
pub(super) fn expanded_saved_exchange(
    reader: DisplayReader<'_>,
    view: DisplayView<'_>,
    exchange_id: i64,
    folds: &HashSet<FoldId>,
    live_checks: Option<&crate::checks::ResidentCheckRuns>,
    detail_scope: Option<&BlockId>,
) -> Result<Option<ProjectedEntry>> {
    let connection = reader.connection;
    let DisplayView {
        session_id,
        width,
        heading_display,
    } = view;
    let inherited_ids = fork_lineage::inherited_exchange_ids(connection, session_id)?;
    let Some(exchange) = saved_exchange(connection, session_id, exchange_id, &inherited_ids)? else {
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
    live_checks: Option<&crate::checks::ResidentCheckRuns>,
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
        if folds.contains(&FoldId(format!("notice:{}", notice.id)))
            && let NoticeKind::Plan {
                review: Some(artifact_id),
                ..
            } = notice.kind
        {
            let review = notice::read_plan_review(connection, objects, artifact_id)?;
            sections.notice_patches.insert(
                notice.id,
                render_plan_patches(
                    width,
                    viewing_session_id,
                    &key,
                    notice.id,
                    artifact_id,
                    review.artifact,
                )?,
            );
        }
    }
    sections.agents_expanded = folds.contains(&FoldId(format!("{key}:agents")));
    if exchange.has_agents && sections.agents_expanded {
        let agents = saved_agents(connection, exchange_id)?;
        sections.agents = Some(render_agent_results(width, &key, &agents, heading_display)?);
    }
    let questions = render_question_groups(connection, width, exchange, folds)?;
    if folds.contains(&FoldId(format!("{key}:exchange"))) && exchange.has_thought() {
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
        let mut entries = Vec::new();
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
                question_id: None,
                after_tool: owning_tool.is_some(),
                kind,
                rows: projected,
                group_notices,
            });
        }
        if exchange.has_agents {
            let references = forge_harness_storage::delegation::history::parent_references(
                connection, owner, false,
            )?;
            let mut seen_agents = HashSet::new();
            for reference in references {
                let delegation = reference.display(&key);
                let resumed = !seen_agents.insert(delegation.child_agent_id.clone());
                let projected =
                    activity_render::render_agent_reference(width, &key, &reference, resumed)?;
                entries.push(OrderedThoughtRow {
                    position: DisplayOrder(
                        reference.display_at_ms,
                        DisplayKind::Tool,
                        reference.row_id,
                    ),
                    question_id: None,
                    after_tool: true,
                    kind: if resumed {
                        ThoughtRowKind::Group(ContentGroupKind::ResumedAgents)
                    } else {
                        ThoughtRowKind::Group(ContentGroupKind::SpawnedAgents)
                    },
                    rows: vec![projected],
                    group_notices: Vec::new(),
                });
            }
        }
        for (question, entry) in questions {
            let tool = question
                .asking_tool_call_id
                .and_then(|id| tool_positions.get(&id).copied());
            let position = tool.unwrap_or(DisplayOrder(
                question.display_at_ms,
                DisplayKind::Question,
                0,
            ));
            entries.push(OrderedThoughtRow {
                position,
                question_id: Some(question.id.as_str()),
                after_tool: tool.is_some(),
                kind: ThoughtRowKind::Boundary,
                rows: vec![entry],
                group_notices: Vec::new(),
            });
        }
        entries.sort_by_key(|row| (row.position, row.after_tool, row.question_id));
        sections.thought = Some(render_activity(width, &key, entries)?);
    } else {
        sections.questions = Some(questions.into_iter().map(|(_, entry)| entry).collect());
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

fn render_plan_patches(
    width: &WidthProfile,
    viewing_session_id: &str,
    exchange_id: &str,
    notice_id: i64,
    artifact_id: ArtifactId,
    artifact: Option<crate::exchange::ArtifactChange>,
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
    mut ordered: Vec<OrderedThoughtRow<'_>>,
) -> Result<Vec<ProjectedEntry>> {
    if let Some(first) = ordered.iter().position(|row| {
        matches!(
            row.kind,
            ThoughtRowKind::Commentary | ThoughtRowKind::Tool | ThoughtRowKind::Boundary
        )
    }) && ordered[first].kind == ThoughtRowKind::Tool
    {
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
                question_id: None,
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
        ThoughtRowKind::Tool
        | ThoughtRowKind::Steer
        | ThoughtRowKind::Group(ContentGroupKind::Instructions | ContentGroupKind::Skills) => {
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

fn group_activity<'a>(
    width: &WidthProfile,
    exchange_id: &str,
    ordered: impl Iterator<Item = OrderedThoughtRow<'a>>,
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

fn render_question_groups<'source>(
    connection: &Connection,
    width: &WidthProfile,
    exchange: &'source SavedExchange,
    folds: &HashSet<FoldId>,
) -> Result<Vec<(&'source SavedQuestion, ProjectedEntry)>> {
    let mut groups = Vec::<Vec<&SavedQuestion>>::new();
    let mut group_index = HashMap::<&str, usize>::new();
    for question in exchange
        .questions
        .iter()
        .filter(|question| question.exchange_id == exchange.id())
    {
        let index = *group_index
            .entry(&question.question_set_id)
            .or_insert_with(|| {
                groups.push(Vec::new());
                groups.len() - 1
            });
        groups[index].push(question);
    }
    let exchange_id = exchange.id().to_string();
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
                    .collect::<forge_harness_storage::Result<Vec<_>>>()?
            } else {
                Vec::new()
            };
            let rows = group
                .into_iter()
                .enumerate()
                .map(|(index, question)| (question, details.get(index)))
                .collect::<Vec<_>>();
            Ok((
                first,
                question_render::group(connection, width, &exchange_id, &rows)?,
            ))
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
        if let NoticeKind::ImplementationReport(artifact_id) = notice.kind {
            let report =
                super::super::exchange::report::read_saved(connection, objects, artifact_id)?;
            let markdown = super::implementation_report_markdown(&report);
            return Ok(Some(super::windowed_document_body(
                markdown.into_bytes(),
                offset,
                limit,
            )));
        }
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
    let Some(exchange) = saved_exchange(connection, session_id, exchange_id, &inherited_ids)? else {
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
pub(in crate::storage::event_store) fn saved_question_set(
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
pub(in crate::storage::event_store) fn visible_notice(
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

fn exchange_notices(connection: &Connection, flagged: &[i64]) -> Result<HashMap<i64, Vec<Notice>>> {
    let mut by_exchange = HashMap::<i64, Vec<Notice>>::new();
    for notice in notice::current_for_exchanges(connection, flagged)? {
        let owner = notice
            .exchange_id
            .context("batched exchange notice has no owner")?;
        by_exchange.entry(owner).or_default().push(notice);
    }
    Ok(by_exchange)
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

use crate::agent::summary::ChildSummary;

/// Restrict the summary to the same visible notices as the inline child links.
/// Earlier snapshots contain lifecycle metadata but no compact measurements.
fn observed_summaries(connection: &Connection, exchange: &SavedExchange) -> Result<Vec<ChildSummary>> {
    use crate::agent::ObservedAgentState;
    let ids = exchange.notices.iter()
        .filter(|notice| notice.body.as_ref().is_some_and(|body| body.stream_id.starts_with("native-agent:")))
        .map(|notice| notice.id)
        .collect::<Vec<_>>();
    if ids.is_empty() {
        return Ok(Vec::new());
    }
    let mut statement = connection.prepare_cached(
        "SELECT item_id, json_extract(detail_json, '$.summary'), display_at_ms,
                coalesce(json_extract(detail_json, '$.description.nickname'),
                         json_extract(detail_json, '$.description.definition'),
                         json_extract(detail_json, '$.key.agent_id'), 'child'),
                json_extract(detail_json, '$.state')
         FROM notice WHERE id IN (SELECT value FROM json_each(?1))
           AND exchange_id = ?2 AND item_id = body_stream_id AND retired_at_ms IS NULL
         ORDER BY display_at_ms, item_id",
    )?;
    let mut rows = statement.query(rusqlite::params![serde_json::to_string(&ids)?, exchange.id()])?;
    let mut children = Vec::new();
    while let Some(row) = rows.next()? {
        let key: String = row.get(0)?;
        let mut child = if let Some(json) = row.get::<_, Option<String>>(1)? {
            let summary: ChildSummary = serde_json::from_str(&json)?;
            ensure!(summary.key == key, "native summary has a different child identity");
            summary
        } else {
            ChildSummary {
                key,
                name: row.get(3)?,
                state: serde_json::from_str(&row.get::<_, String>(4)?)?,
                started: row.get(2)?,
                finished: None,
                model: None,
                totals: Default::default(),
            }
        };
        if !matches!(child.state, ObservedAgentState::Finished(_)) {
            child.state = ObservedAgentState::NotObserved;
        }
        children.push(child);
    }
    Ok(children)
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
    let thought_expanded = sections.thought.is_some();
    entry.retain_rows([render_thought(
        width,
        exchange,
        &id,
        heading_display,
        sections.thought.take(),
    )?]);
    if let Some(questions) = sections.questions.take() {
        entry.retain_rows(questions);
    } else if !thought_expanded {
        entry.retain_rows(
            render_question_groups(connection, width, exchange, &HashSet::new())?
                .into_iter()
                .map(|(_, entry)| entry),
        );
    }
    if let Some(diagnostic) = &exchange.failure {
        let mut block =
            renderer.literal(BlockId(format!("{id}:results:failure")), diagnostic, 2)?;
        block.metadata.transcript_exchange = Some(id.clone());
        entry.retain_rows([ProjectedEntry::retained_block(block, width, false)?]);
    }
    if let Some(summary) = exchange.closed() {
        let observed = observed_summaries(connection, exchange)?;
        if !observed.is_empty() {
            entry.agent_summary_version = Some(forge_plan::digest_serialized(&observed)?);
            sections.observed_heading = Some(crate::agent::summary::heading(&observed, heading_display));
            if sections.agents_expanded {
                let rows = crate::agent::summary::labels(&observed, heading_display, width.into())?;
                for (child, label) in observed.into_iter().zip(rows) {
                    let block_id = BlockId(format!("{id}:agents:{}", child.key));
                    let mut block = renderer.literal(block_id, &label, 2)?;
                    block.metadata.transcript_exchange = Some(id.clone());
                    let mut row = ProjectedEntry::retained_block(block, width, false)?;
                    retained_row_action(&mut row, TranscriptAction::AgentExchange {
                        session_id: child.key,
                        exchange_id: id.clone(),
                    });
                    if let Some(group) = &mut sections.agents {
                        group.retain_rows([row]);
                    } else {
                        sections.agents = Some(row);
                    }
                }
            }
        } else if summary.agent_totals.agent_completed_count.is_some() {
            entry.agent_summary_version =
                Some(forge_plan::digest_serialized(&summary.agent_totals)?);
        }
        entry.retain_rows(workspace_results(width, &renderer, exchange, summary, viewing_session_id, &id)?);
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
    let mut notice_patches = sections.notice_patches;
    let (before_response, after_response) = exchange
        .notices
        .iter()
        .filter(|notice| !approval_timeout_notice(notice))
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
            notice_patches.remove(&notice.id),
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
            notice_patches.remove(&notice.id),
        )?]);
    }
    entry.order = Some(exchange.display_order());
    if exchange.session_id != viewing_session_id {
        retain_inherited_navigation(&mut entry);
    }
    Ok(entry)
}

fn retain_inherited_navigation(entry: &mut ProjectedEntry) {
    // Saved native child links are read-only. Selection checks the original
    // exchange against the viewer's inherited prefix before loading detail.
    entry.action.retain(|_, action| {
        if let TranscriptAction::AgentExchange { session_id, .. } = action {
            return session_id.starts_with("native-agent:");
        }
        matches!(
            action,
            TranscriptAction::File { .. }
                | TranscriptAction::Url { .. }
                | TranscriptAction::SourceLine { .. }
        )
    });
    for block in &mut entry.entry.block {
        block.metadata.prompt_input_id = None;
        block
            .metadata
            .target
            .retain(|target| entry.action.contains_key(&target.id));
    }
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
    patches: Option<Vec<ProjectedEntry>>,
) -> Result<ProjectedEntry> {
    let mut entry = render_notice(width, renderer, session_id, Some(exchange_id), notice)?;
    if let Some(patches) = patches.filter(|patches| !patches.is_empty()) {
        entry.retain_rows(patches);
        ProjectedEntry::retained_fold(&mut entry.entry.block, 0, NodeKind::Group)?;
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
    use crate::buffer::projection::workspace::{self, Checkpoint, Edits};
    use forge_diff::patch::PatchStats;
    use forge_exchange::change::replay::EditComparison;

    let stats = |files: u64, additions: Option<u64>, deletions: Option<u64>| -> Result<PatchStats> {
        Ok(PatchStats {
            file_count: files.try_into()?,
            additions: additions.context("workspace result has no addition count")?.try_into()?,
            deletions: deletions.context("workspace result has no deletion count")?.try_into()?,
        })
    };
    let edits = if let Some(files) = summary.edit_file_count {
        let action = summary.edit_object_id.as_ref().map(|object_id| {
            TranscriptAction::ProviderChanges {
                source: crate::storage::IndexedFileChanges::reported(
                    viewing_session_id, summary.exchange_id, object_id.clone(),
                ),
            }
        });
        let comparison = match summary.edit_comparison.as_deref() {
            _ if files > 0 && action.is_none() => EditComparison::Incomplete,
            Some("matches") => EditComparison::Matches,
            Some("differs") => EditComparison::Differs,
            _ => EditComparison::Incomplete,
        };
        Some(Edits {
            stats: stats(files, summary.edit_added_line_count, summary.edit_deleted_line_count)?,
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
        let before = summary.file_checkpoint_before_id.clone().context("checkpoint has no baseline")?;
        let after = summary.file_checkpoint_after_id.clone().context("checkpoint has no closing capture")?;
        Checkpoint::Captured {
            stats: stats(files, summary.file_added_line_count, summary.file_deleted_line_count)?,
            action: TranscriptAction::CheckpointDiff {
                source: IndexedCheckpointDiff::new(
                    &exchange.session_id,
                    summary.exchange_id,
                    before,
                    after,
                ),
            },
            suffix: "",
        }
    } else {
        Checkpoint::Absent
    };
    let mut rows = workspace::rows(renderer, exchange_id, edits, checkpoint)?;
    if exchange.has_plan_edits && exchange.session_id == viewing_session_id {
        let source = crate::storage::IndexedFileChanges::plan(
            viewing_session_id,
            summary.exchange_id,
            None,
        );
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
    if has_agents || sections.observed_heading.is_some() {
        let agent_heading = sections.observed_heading.take().unwrap_or_else(||
            forge_transcript::agent::totals_label(&summary.agent_totals, 0, heading_display));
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

fn render_agent_results(
    width: &WidthProfile,
    exchange_id: &str,
    agents: &[SavedAgentResult],
    heading_display: HeadingDisplay,
) -> Result<ProjectedEntry> {
    let renderer = TranscriptRenderer::new(width)?;
    let mut result_rows = Vec::new();
    for (index, agent) in agents.iter().enumerate() {
        let measurements = HeadingMeasurements {
            elapsed_ms: agent.elapsed_ms,
            tools: ToolTally {
                successful: usize::try_from(agent.tool_success_count)?,
                denied: usize::try_from(agent.tool_denial_count)?,
                total: usize::try_from(agent.tool_count)?,
            },
            tool_duration_ms: agent.tool_duration_ms,
            usage: agent.usage.clone(),
            output_tokens: agent.output_tokens,
            estimated_model_active_ms: agent.estimated_model_active_ms,
            context_before: None,
            context_after: None,
        };
        let label = AgentResult {
            state: agent.state,
            name: if agent.name.is_empty() {
                &agent.profile
            } else {
                &agent.name
            },
            number: index + 1,
            model: Some(AgentModel::Saved {
                model: &agent.model_id,
                tier: agent.service_tier,
            }),
            changed_files: agent.provider_changed_file_count,
            error: agent.diagnostic.as_deref(),
        }
        .row(&measurements, heading_display);
        result_rows.push(label);
    }
    let labels = forge_transcript::agent::aligned_agent_results(
        &result_rows,
        forge_buffer::width::LayoutWidth::from(width),
    )?;
    let mut rows = Vec::new();
    for (agent, label) in agents.iter().zip(labels) {
        let id = BlockId(format!("{exchange_id}:agents:{}", agent.exchange_id));
        let mut block = renderer.literal(id, &label, 2)?;
        block.metadata.transcript_exchange = Some(exchange_id.to_owned());
        let mut entry = ProjectedEntry::retained_block(block, width, false)?;
        retained_row_action(
            &mut entry,
            TranscriptAction::AgentExchange {
                session_id: agent.session_id.clone(),
                exchange_id: agent.exchange_id.to_string(),
            },
        );
        rows.push(entry);
    }
    let mut rows = rows.into_iter();
    let mut first = rows
        .next()
        .context("saved Agents heading has no child assignments")?;
    first.retain_rows(rows);
    Ok(first)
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

/// Render a notice and bind its action to its committed target.
pub(in crate::storage::event_store) fn render_notice(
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
            NoticeKind::ImplementationReport(_)
                | NoticeKind::Plan {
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
        NoticeKind::HostFileChange(artifact_id) => Some(TranscriptAction::ProviderChanges {
            source: crate::storage::IndexedFileChanges::saved_host(
                session_id,
                notice.id,
                *artifact_id,
            ),
        }),
        NoticeKind::ImplementationReport(_) => {
            exchange_id.map(crate::plan::implementation_report::review_action)
        }
        NoticeKind::Status(StatusNotice::TurnDiagnostic) if notice.body.as_ref().is_some_and(|body| body.stream_id.starts_with("native-agent:")) => {
            exchange_id.map(|exchange| TranscriptAction::AgentExchange {
                session_id: notice.body.as_ref().expect("identified native child").stream_id.clone(),
                exchange_id: exchange.to_owned(),
            })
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
