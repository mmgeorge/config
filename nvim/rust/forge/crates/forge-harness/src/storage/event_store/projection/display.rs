//! Render saved exchange rows and their pinned text ranges.

use std::{
    collections::{HashMap, HashSet},
    path::Path,
    sync::Arc,
};

use anyhow::{Context, Result, ensure};
use forge_buffer::identity::{BlockId, FoldId};
use forge_buffer::node::{NodeDisplay, NodeKind, NodeLifecycle, NodeState};
use forge_buffer::width::WidthProfile;
use forge_provider_api::{ServiceTier, usage::TokenUsage};
use rusqlite::{Connection, OptionalExtension, Row, params};

use crate::buffer::identity::DisplayRegistry;
use crate::buffer::projection::{
    self, HeadingDisplay, ProjectedEntry, ProjectionSource, SettledCheckHeading, SettledHeadingMeasurements,
    ToolTally, TranscriptAction, retained_checklist_label, retained_row_action,
    retained_saved_question_action, settled_exchange_heading,
};
use crate::buffer::transcript::TranscriptRenderer;
use crate::exchange::{ExchangeState, TaskStart};
use crate::storage::objects::ObjectStore;
use crate::task::TaskKind;

use super::super::{
    activity::{self, Activity, DisplayKind, DisplayOrder},
    artifact::record::ArtifactId,
    check::record as saved_check,
    checklist::record::{self as saved_checklist, ChecklistDisplay},
    checkpoint::IndexedCheckpointDiff,
    exchange::ExchangeOwner,
    exchange_summary::record::CompletedExchangeSummary,
    fork_lineage,
    notice::{self, Notice, NoticeKind, PlanNotice, StatusNotice},
    question::display::{self as saved_question, SavedQuestion, SavedQuestionDetails},
    state_code::{OpeningKind, StateCode},
};
use super::{
    Body, DocumentBodyPage, DocumentTextBody, DocumentTextRole, deferred_block,
    retain_indexed_summary, retained_text,
};

pub(super) mod activity_render;
pub(crate) use activity_render::render_resident_compaction;
mod open;
mod question_render;

pub(super) use open::unfinished_preview;

const OPENING_COLUMNS: &str = "
    owner.session_id, owner.opened_at_ms, owner.opening_kind, owner.opening_input_id,
           owner.opening_task_kind, owner.opening_task_title, owner.opening_stream_id,
           owner.state, owner.close_diagnostic, question.question_set_id,
           CASE WHEN question.id IS NOT NULL THEN (
               SELECT count(DISTINCT answer.question_id)
               FROM question_message AS answer
               WHERE answer.exchange_id = owner.id AND answer.kind = 2
           ) END AS answered_count,
           EXISTS(SELECT 1 FROM exchange AS child
                  WHERE child.assigning_exchange_id = owner.id
                    AND child.history_disposition = 0 AND child.retracted_at_ms IS NULL
                    AND child.state IN (3, 4, 5, 6)) AS has_agents";
const VISIBLE_OPENINGS: &str = "
    LEFT JOIN question ON question.id = owner.opening_question_id
    WHERE owner.session_id = ?1 AND owner.history_disposition = 0
      AND owner.retracted_at_ms IS NULL";

struct TextRange<'stream> {
    stream_id: &'stream str,
    byte_end: u64,
}

type TextPrefixBatch<'source> = HashMap<(&'source str, u64), Arc<[u8]>>;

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

#[derive(Debug)]
enum Opening {
    Prompt { input_id: Option<String> },
    AnsweredQuestions { set_id: String, count: u64 },
    TaskStarted(TaskStart),
    TaskContinuation { reason: String },
}

/// Width-independent display facts for one local exchange.
#[derive(Debug)]
pub(in crate::storage::event_store) struct SavedExchange {
    session_id: String,
    opened_at_ms: i64,
    opening: Opening,
    opening_stream_id: Option<String>,
    has_agents: bool,
    failure: Option<String>,
    summary: DisplaySummary,
    notices: Vec<Notice>,
    questions: Vec<SavedQuestion>,
}

#[derive(Debug)]
enum DisplaySummary {
    Closed(Box<CompletedExchangeSummary>),
    Open(Box<OpenExchangeSummary>),
}

/// Captured display facts for an exchange that remains open after its source turn settles.
#[derive(Debug)]
pub(in crate::storage::event_store) struct OpenExchangeSummary {
    /// Owning exchange.
    pub(in crate::storage::event_store) exchange_id: i64,
    /// Lifecycle observed at the sealed turn.
    pub(in crate::storage::event_store) state: ExchangeState,
    /// Exclusive extent of the opening text.
    pub(in crate::storage::event_store) opening_text_end_byte: Option<u64>,
    /// Access label shown with the opening.
    pub(in crate::storage::event_store) opening_access_label: Option<String>,
    /// Last eligible answer through the selected turn.
    pub(in crate::storage::event_store) response: Option<SavedResponse>,
    /// Whether the visible prefix contains Thought detail.
    pub(in crate::storage::event_store) thinking_has_detail: bool,
    /// Display measurements through the selected turn.
    pub(in crate::storage::event_store) measurements: SettledHeadingMeasurements,
    /// Checklist version selected at the turn boundary.
    pub(in crate::storage::event_store) checklist_id: Option<i64>,
}

/// Pin a visible response in a partial exchange at a turn boundary.
#[derive(Debug)]
pub(in crate::storage::event_store) struct SavedResponse {
    pub(in crate::storage::event_store) stream_id: String,
    pub(in crate::storage::event_store) text_end_byte: u64,
    pub(in crate::storage::event_store) at_ms: i64,
}

#[derive(Debug, serde::Serialize)]
pub(super) struct SavedAgentResult {
    exchange_id: i64,
    session_id: String,
    name: String,
    profile: String,
    model_id: String,
    service_tier: ServiceTier,
    state: ExchangeState,
    elapsed_ms: Option<u64>,
    provider_changed_file_count: Option<u64>,
    tool_count: u64,
    tool_success_count: u64,
    tool_denial_count: u64,
    tool_duration_ms: Option<u64>,
    usage: TokenUsage,
    output_tokens: Option<u64>,
    estimated_model_active_ms: u64,
}

#[derive(Default)]
struct ExpandedSections {
    thought: Option<Vec<ProjectedEntry>>,
    checks: Option<ProjectedEntry>,
    checklist: Option<ProjectedEntry>,
    agents: Option<ProjectedEntry>,
    questions: Option<Vec<ProjectedEntry>>,
    notice_patches: HashMap<i64, Vec<ProjectedEntry>>,
}

/// A history read snapshot and the object store for versions it retains.
pub(super) struct DisplayReader<'snapshot> {
    /// Read snapshot shared by metadata and its pinned content.
    pub(super) connection: &'snapshot Connection,
    /// Object store that owns the referenced versions.
    pub(super) objects: &'snapshot ObjectStore,
    /// History root used by actions that load their own pages.
    pub(super) root: &'snapshot Path,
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

#[derive(Clone, Copy)]
enum ThoughtRowKind {
    Tool,
    Direct,
}

impl SavedExchange {
    fn display_order(&self) -> DisplayOrder {
        DisplayOrder(self.opened_at_ms, DisplayKind::Exchange, self.id())
    }

    fn id(&self) -> i64 {
        match &self.summary {
            DisplaySummary::Closed(summary) => summary.exchange_id,
            DisplaySummary::Open(summary) => summary.exchange_id,
        }
    }

    fn closed(&self) -> Option<&CompletedExchangeSummary> {
        match &self.summary {
            DisplaySummary::Closed(summary) => Some(summary),
            DisplaySummary::Open(_) => None,
        }
    }

    fn has_thought(&self) -> bool {
        match &self.summary {
            DisplaySummary::Closed(summary) => summary.thinking_has_detail,
            DisplaySummary::Open(summary) => summary.thinking_has_detail,
        }
    }

    fn checklist_id(&self) -> Option<i64> {
        match &self.summary {
            DisplaySummary::Closed(summary) => summary.checklist_id,
            DisplaySummary::Open(summary) => summary.checklist_id,
        }
    }

    fn opening_body(&self) -> Result<Option<TextRange<'_>>> {
        let end_byte = match &self.summary {
            DisplaySummary::Closed(summary) => summary.opening_text_end_byte,
            DisplaySummary::Open(summary) => summary.opening_text_end_byte,
        };
        text_range(self.opening_stream_id.as_deref(), end_byte)
    }

    fn opening_access_label(&self) -> Option<&str> {
        match &self.summary {
            DisplaySummary::Closed(summary) => summary.opening_access_label.as_deref(),
            DisplaySummary::Open(summary) => summary.opening_access_label.as_deref(),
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
                    _ => anyhow::bail!(
                        "exchange {} has an incomplete response reference",
                        self.id()
                    ),
                }
            }
            DisplaySummary::Open(summary) => Ok(summary.response.as_ref().map(|response| {
                (
                    TextRange {
                        stream_id: &response.stream_id,
                        byte_end: response.text_end_byte,
                    },
                    response.at_ms,
                )
            })),
        }
    }
}

/// Capture the saved opening and notices with measurements from the still-open owner.
pub(in crate::storage::event_store) fn capture_open_exchange(
    connection: &Connection,
    session_id: &str,
    exchange_id: i64,
    summary: OpenExchangeSummary,
) -> Result<Option<SavedExchange>> {
    let sql = format!(
        "SELECT {OPENING_COLUMNS} FROM exchange AS owner {VISIBLE_OPENINGS}
         AND owner.id = ?2 AND owner.closed_at_ms IS NULL"
    );
    let mut statement = connection.prepare_cached(&sql)?;
    let mut rows = statement.query(params![session_id, exchange_id])?;
    let Some(row) = rows.next()? else {
        return Ok(None);
    };
    let StateCode(state): StateCode<ExchangeState> = row.get("state")?;
    ensure!(
        summary.exchange_id == exchange_id && summary.state == state,
        "open exchange summary differs from its owning row"
    );
    Ok(Some(SavedExchange {
        session_id: session_id.to_owned(),
        opened_at_ms: row.get("opened_at_ms")?,
        opening: read_opening(row)?,
        opening_stream_id: row.get("opening_stream_id")?,
        has_agents: row.get("has_agents")?,
        failure: None,
        summary: DisplaySummary::Open(Box::new(summary)),
        notices: notice::current_for_exchanges(connection, &[exchange_id])?,
        questions: saved_question::list(connection, &[exchange_id])?,
    }))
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
    let sql = format!(
        "WITH visible(id) AS (
             SELECT id FROM exchange
             WHERE session_id = ?1 AND history_disposition = 0 AND retracted_at_ms IS NULL
             UNION ALL
             SELECT value FROM json_each(?2)
         )
         SELECT {OPENING_COLUMNS}, saved.*, owner.state AS exchange_outcome,
                owner.baseline_checkpoint_id AS file_checkpoint_before_id,
                owner.closing_checkpoint_id AS file_checkpoint_after_id
         FROM visible JOIN exchange AS owner ON owner.id = visible.id
         JOIN exchange_summary AS saved ON saved.exchange_id = owner.id
         LEFT JOIN question ON question.id = owner.opening_question_id"
    );
    let inherited_json = serde_json::to_string(inherited_ids)?;
    let mut statement = connection.prepare_cached(&sql)?;
    let mut rows = statement.query(params![session_id, inherited_json])?;
    let mut exchanges = Vec::new();
    while let Some(row) = rows.next()? {
        exchanges.push(read_exchange(row)?);
    }
    let flagged = exchanges
        .iter()
        .filter_map(|exchange| {
            exchange
                .closed()
                .filter(|summary| summary.timeline_has_notices)
                .map(|summary| summary.exchange_id)
        })
        .collect::<Vec<_>>();
    let mut notices = exchange_notices(connection, &flagged)?;
    let exchange_ids = exchanges.iter().map(SavedExchange::id).collect::<Vec<_>>();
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
    if ranges.is_empty() {
        return Ok(HashMap::new());
    }
    let page_bytes = crate::buffer::sections::PAGE_BYTES;
    let mut prefixes = vec![Vec::new(); ranges.len()];
    let mut statement = connection.prepare_cached(
        "WITH requested AS (
             SELECT CAST(key AS INTEGER) AS request_id,
                    json_extract(value, '$[0]') AS body_id,
                    json_extract(value, '$[1]') AS byte_end,
                    json_extract(value, '$[2]') AS is_opening
             FROM json_each(?1)
         )
         SELECT request_id,
                substr(CAST(coalesce(opening.opening_text, response.body) AS BLOB),
                    1, min(byte_end, ?2)),
                length(CAST(coalesce(opening.opening_text, response.body) AS BLOB))
         FROM requested
         LEFT JOIN exchange AS opening ON requested.is_opening
             AND opening.opening_stream_id = requested.body_id AND opening.opening_text IS NOT NULL
         LEFT JOIN exchange_text AS response ON NOT requested.is_opening
             AND response.stream_id = requested.body_id AND response.body IS NOT NULL",
    )?;
    let mut rows = statement.query(params![serde_json::to_string(&ranges)?, page_bytes])?;
    while let Some(row) = rows.next()? {
        let request: usize = row.get(0)?;
        let extent = row.get::<_, Option<u64>>(2)?.unwrap_or_default();
        let (body_id, end, _) = ranges[request];
        ensure!(end <= extent, "saved body {body_id} is incomplete");
        prefixes[request] = row.get::<_, Option<Vec<u8>>>(1)?.unwrap_or_default();
    }
    for ((stream, end, _), prefix) in ranges.iter().zip(&prefixes) {
        ensure!(
            prefix.len() == usize::try_from(*end)?.min(page_bytes),
            "saved text prefix for {stream} is incomplete"
        );
    }
    Ok(ranges
        .into_iter()
        .map(|(body_id, end, _)| (body_id, end))
        .zip(prefixes.into_iter().map(Arc::from))
        .collect())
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
    let Some(exchange) = saved_exchange(connection, session_id, exchange_id, &inherited_ids)? else {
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
    if has_preceding_entry(
        connection,
        session_id,
        &inherited_ids,
        &exchange,
    )? {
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
    let inherited = inherited_ids.contains(&exchange_id);
    let sql = if inherited {
        format!(
            "SELECT {OPENING_COLUMNS}, saved.*, owner.state AS exchange_outcome,
                    owner.baseline_checkpoint_id AS file_checkpoint_before_id,
                    owner.closing_checkpoint_id AS file_checkpoint_after_id FROM exchange AS owner
             JOIN exchange_summary AS saved ON saved.exchange_id = owner.id
             LEFT JOIN question ON question.id = owner.opening_question_id
             WHERE owner.id = ?1"
        )
    } else {
        format!(
            "SELECT {OPENING_COLUMNS}, saved.*, owner.state AS exchange_outcome,
                    owner.baseline_checkpoint_id AS file_checkpoint_before_id,
                    owner.closing_checkpoint_id AS file_checkpoint_after_id FROM exchange AS owner
             JOIN exchange_summary AS saved ON saved.exchange_id = owner.id
             {VISIBLE_OPENINGS} AND owner.id = ?2"
        )
    };
    let mut statement = connection.prepare_cached(&sql)?;
    let mut rows = if inherited {
        statement.query([exchange_id])?
    } else {
        statement.query(params![session_id, exchange_id])?
    };
    let Some(row) = rows.next()? else {
        return Ok(None);
    };
    let mut exchange = read_exchange(row)?;
    if exchange
        .closed()
        .is_some_and(|summary| summary.timeline_has_notices)
    {
        exchange.notices = notice::current_for_exchanges(connection, &[exchange_id])?;
    }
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
    let opening = exchange.display_order();
    Ok(connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM exchange
                       WHERE session_id = ?1 AND (opened_at_ms, id) < (?2, ?3)
                         AND history_disposition = 0 AND retracted_at_ms IS NULL)
             OR EXISTS(SELECT 1 FROM exchange
                       WHERE id IN (SELECT value FROM json_each(?4))
                         AND (opened_at_ms, id) < (?2, ?3))
             OR EXISTS(SELECT 1 FROM notice
                       WHERE session_id = ?1 AND exchange_id IS NULL
                         AND display_at_ms < ?2 AND kind NOT IN (0, 1, 2, 18, 19, 20)
                         AND retired_at_ms IS NULL)
             OR EXISTS(SELECT 1 FROM compaction
                       WHERE session_id = ?1 AND exchange_id IS NULL
                         AND display_at_ms < ?2 AND visible = 1 AND state IN (1, 2, 3))",
        params![session_id, opening.0, opening.2, serde_json::to_string(inherited_ids)?],
        |row| row.get(0),
    )?)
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
    let mut exchange = saved_exchange(connection, session_id, exchange_id, &inherited_ids)?;
    if detail_scope.is_some() && exchange.is_none() {
        exchange = open::unfinished_exchange(connection, session_id, Some(exchange_id), true)?;
    }
    let Some(exchange) = exchange else {
        return Ok(None);
    };
    // A nested address needs the shape of Thought before it can load its own data.
    // Only opening Thought itself displays the prefixes of its authored rows.
    let thought_text = if detail_scope.is_some_and(|block| block.0 != format!("{exchange_id}:summary")) {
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
        if detail_scope.is_some() { TextRead::AddressOnly } else { TextRead::Preview },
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
        root,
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
    if exchange.has_agents && folds.contains(&FoldId(format!("{key}:agents"))) {
        let agents = saved_agents(connection, exchange_id)?;
        sections.agents = Some(render_agent_results(
            width,
            &key,
            &agents,
            heading_display,
        )?);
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
                connection, root, &exchange.session_id, &key, width, row, thought_text,
            )?;
            let kind = if matches!(row.activity, Activity::Tool(_)) {
                ThoughtRowKind::Tool
            } else {
                ThoughtRowKind::Direct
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
                kind: ThoughtRowKind::Direct,
                rows: vec![entry],
                group_notices: Vec::new(),
            });
        }
        entries.sort_by_key(|row| (row.position, row.after_tool, row.question_id));
        sections.thought = Some(group_thought_tools(width, &key, entries)?);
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
            sections.checks = Some(projection::project(
                ProjectionSource::RetainedCheckGroup {
                    exchange_id: &key,
                    identity: &identity,
                    runs: &runs,
                },
                width,
                0,
                false,
                &HashMap::new(),
                &HashMap::new(),
                &mut DisplayRegistry::for_history(exchange.opened_at_ms),
            )?);
        }
    }
    if folds.contains(&FoldId(format!("{key}:provider-checklist")))
        && let Some(checklist_id) = exchange.checklist_id()
    {
        let checklist = saved_checklist::read(connection, exchange_id, checklist_id)?
            .context("saved Checklist is missing")?;
        sections.checklist = render_checklist(width, &key, &checklist)?;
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

fn group_thought_tools(
    width: &WidthProfile,
    exchange_id: &str,
    ordered: Vec<OrderedThoughtRow<'_>>,
) -> Result<Vec<ProjectedEntry>> {
    let mut output = Vec::new();
    let mut entries = ordered.into_iter().peekable();
    while let Some(OrderedThoughtRow {
        position,
        kind,
        mut rows,
        mut group_notices,
        ..
    }) = entries.next()
    {
        if matches!(kind, ThoughtRowKind::Direct) {
            output.extend(rows);
            continue;
        }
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
    }
    Ok(output)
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
                    .collect::<Result<Vec<_>>>()?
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

fn render_checklist(
    width: &WidthProfile,
    exchange_id: &str,
    checklist: &ChecklistDisplay,
) -> Result<Option<ProjectedEntry>> {
    use crate::exchange::{ChecklistItem, ChecklistSnapshot};
    use forge_provider_api::ChecklistStatus;
    let (current, superseded) = checklist
        .items
        .iter()
        .enumerate()
        .map(|(ordinal, item)| ChecklistItem {
            id: item.id.clone(),
            provider_id: None,
            title: item.title.clone(),
            priority: None,
            status: item.state,
            provider_ordinal: ordinal,
            attributed: false,
        })
        .partition(|item| item.status != ChecklistStatus::Superseded);
    let snapshot = ChecklistSnapshot {
        scope_id: exchange_id.into(),
        name: checklist.name.clone(),
        revision: u64::try_from(checklist.id)?,
        complete: false,
        current,
        superseded,
    };
    let mut blocks =
        projection::retained_checklist_blocks(&snapshot, exchange_id, true, 0, width)?.into_iter();
    let Some(heading) = blocks.next() else {
        return Ok(None);
    };
    let mut entry = ProjectedEntry::retained_block(heading, width, false)?;
    entry.entry.block.extend(blocks);
    Ok(Some(entry))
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
            && let Some(exchange_id) = inherited_row_exchange(
                connection,
                session_id,
                "SELECT exchange_id FROM notice WHERE id = ?1",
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
            && let Some(exchange_id) = inherited_row_exchange(
                connection,
                session_id,
                "SELECT exchange_id FROM compaction WHERE id = ?1",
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
    let mut exchange = saved_exchange(connection, session_id, exchange_id, &inherited_ids)?;
    if exchange.is_none() {
        exchange = open::unfinished_exchange(connection, session_id, Some(exchange_id), true)?;
    }
    let Some(exchange) = exchange else {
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
    let local = connection
        .query_row(
            "SELECT target.question_set_id FROM exchange AS owner
         LEFT JOIN question AS target ON target.id = owner.opening_question_id
         WHERE owner.id = ?1 AND owner.session_id = ?2
           AND owner.history_disposition = 0 AND owner.retracted_at_ms IS NULL",
            params![exchange_id, viewing_session],
            |row| row.get::<_, Option<String>>(0),
        )
        .optional()?;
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
            )?;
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

fn read_exchange(row: &Row<'_>) -> Result<SavedExchange> {
    let summary = CompletedExchangeSummary::read(row)?;
    let StateCode(state): StateCode<ExchangeState> = row.get("state")?;
    ensure!(
        state == summary.exchange_outcome.state(),
        "exchange {} and its saved outcome disagree",
        summary.exchange_id
    );
    Ok(SavedExchange {
        session_id: row.get("session_id")?,
        opened_at_ms: row.get("opened_at_ms")?,
        opening: read_opening(row)?,
        opening_stream_id: row.get("opening_stream_id")?,
        has_agents: row.get("has_agents")?,
        failure: if state == ExchangeState::Failed {
            row.get("close_diagnostic")?
        } else {
            None
        },
        summary: DisplaySummary::Closed(Box::new(summary)),
        notices: Vec::new(),
        questions: Vec::new(),
    })
}

fn read_opening(row: &Row<'_>) -> Result<Opening> {
    let StateCode(opening): StateCode<OpeningKind> = row.get("opening_kind")?;
    Ok(match opening {
        OpeningKind::User => match row.get::<_, Option<String>>("question_set_id")? {
            Some(set_id) => Opening::AnsweredQuestions {
                set_id,
                count: u64::try_from(row.get::<_, i64>("answered_count")?)?,
            },
            None => Opening::Prompt {
                input_id: row.get("opening_input_id")?,
            },
        },
        OpeningKind::Delegated => Opening::Prompt { input_id: None },
        OpeningKind::TaskStarted => Opening::TaskStarted(TaskStart {
            kind: row.get::<_, StateCode<TaskKind>>("opening_task_kind")?.0,
            title: row.get("opening_task_title")?,
        }),
        OpeningKind::TaskContinuation => Opening::TaskContinuation {
            reason: row.get("opening_task_title")?,
        },
    })
}

fn text_range(stream_id: Option<&str>, byte_end: Option<u64>) -> Result<Option<TextRange<'_>>> {
    match (stream_id, byte_end) {
        (Some(stream_id), Some(byte_end)) => Ok(Some(TextRange {
            stream_id,
            byte_end,
        })),
        (None, None) => Ok(None),
        _ => anyhow::bail!("incomplete saved text range"),
    }
}

/// Project saved display facts with their pinned text ranges.
pub(in crate::storage::event_store) fn render_exchange(
    connection: &Connection,
    width: &WidthProfile,
    exchange: &SavedExchange,
    heading_display: HeadingDisplay,
) -> Result<ProjectedEntry> {
    render_exchange_with_sections(
        connection,
        width,
        exchange,
        heading_display,
        ExpandedSections::default(),
        TextRead::Preview,
        &exchange.session_id,
    )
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
        let mut block = renderer.literal(BlockId(format!("{id}:results:failure")), diagnostic, 2)?;
        block.metadata.transcript_exchange = Some(id.clone());
        entry.retain_rows([ProjectedEntry::retained_block(block, width, false)?]);
    }
    if let Some(summary) = exchange.closed() {
        let owner = ExchangeOwner {
            session_id: &exchange.session_id,
            exchange_id: &id,
        };
        entry.retain_rows(render_sections(
            width,
            &renderer,
            summary,
            owner,
            exchange.has_agents,
            &mut sections,
        )?);
    } else if let Some(checklist) = sections.checklist.take() {
        entry.retain_rows([checklist]);
    } else if let Some(checklist_id) = exchange.checklist_id()
        && let Some(heading) = open_checklist_heading(connection, exchange.id(), checklist_id)?
    {
        entry.retain_rows([render_group(
            width,
            &renderer,
            &id,
            "provider-checklist",
            &heading,
            true,
        )?]);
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
    // Source links keep their original destinations. Session actions require a local owner.
    entry.action.retain(|_, action| {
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

fn inherited_row_exchange(
    connection: &Connection,
    session_id: &str,
    owner_query: &str,
    row_id: i64,
) -> Result<Option<i64>> {
    let owner = connection
        .prepare_cached(owner_query)?
        .query_row([row_id], |row| row.get::<_, Option<i64>>(0))
        .optional()?
        .flatten();
    let Some(exchange_id) = owner else {
        return Ok(None);
    };
    let inherited_ids = fork_lineage::inherited_exchange_ids(connection, session_id)?;
    Ok(inherited_ids.contains(&exchange_id).then_some(exchange_id))
}

/// Find a notice inside an exchange whose visibility the caller already validated.
pub(super) fn exchange_notice(
    connection: &Connection,
    exchange_id: i64,
    notice_id: i64,
) -> Result<Option<Notice>> {
    Ok(
        notice::current_for_exchanges(connection, &[exchange_id])?
            .into_iter()
            .find(|notice| notice.id == notice_id),
    )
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

fn open_checklist_heading(
    connection: &Connection,
    exchange_id: i64,
    checklist_id: i64,
) -> Result<Option<String>> {
    let checklist = saved_checklist::read(connection, exchange_id, checklist_id)?
        .context("open exchange has no saved Checklist version")?;
    let completed = checklist
        .items
        .iter()
        .filter(|item| item.state == crate::provider::ChecklistStatus::Completed)
        .count();
    let superseded = checklist
        .items
        .iter()
        .filter(|item| item.state == crate::provider::ChecklistStatus::Superseded)
        .count();
    Ok(retained_checklist_label(
        checklist.items.len() - superseded,
        completed,
        superseded,
        checklist.name.as_deref(),
    ))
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

fn render_sections(
    width: &WidthProfile,
    renderer: &TranscriptRenderer<'_>,
    summary: &CompletedExchangeSummary,
    owner: ExchangeOwner<'_>,
    has_agents: bool,
    sections: &mut ExpandedSections,
) -> Result<Vec<ProjectedEntry>> {
    let ExchangeOwner {
        session_id,
        exchange_id,
    } = owner;
    let mut rows = Vec::new();
    ensure!(
        summary.file_edits_unavailable_reason.is_some() == summary.file_edits_diagnostic.is_some(),
        "Edits summary has incomplete failure details"
    );
    if let Some(diagnostic) = &summary.file_edits_diagnostic {
        rows.push(render_group(
            width,
            renderer,
            exchange_id,
            "results:changes",
            &format!("◇ Edits unavailable: {diagnostic}"),
            false,
        )?);
    } else if let Some(files) = summary.file_changed_count.filter(|count| *count > 0) {
        let additions = summary
            .file_added_line_count
            .context("Edits summary has no addition count")?;
        let deletions = summary
            .file_deleted_line_count
            .context("Edits summary has no deletion count")?;
        let before = summary
            .file_checkpoint_before_id
            .clone()
            .context("Edits summary has no baseline")?;
        let after = summary
            .file_checkpoint_after_id
            .clone()
            .context("Edits summary has no closing checkpoint")?;
        let stats = forge_diff::patch::PatchStats {
            file_count: usize::try_from(files)?,
            additions: usize::try_from(additions)?,
            deletions: usize::try_from(deletions)?,
        };
        rows.push(ProjectedEntry::retained_edits(
            width,
            exchange_id,
            stats,
            IndexedCheckpointDiff::new(session_id, before, after),
        )?);
    }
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
        let mut group = render_group(
            width,
            renderer,
            exchange_id,
            "agents",
            "Agents",
            sections.agents.is_none(),
        )?;
        if let Some(agents) = sections.agents.take() {
            group.retain_rows([agents]);
            ProjectedEntry::retained_fold(&mut group.entry.block, 0, NodeKind::Group)?;
        }
        rows.push(group);
    }
    if let Some(checklist) = sections.checklist.take() {
        rows.push(checklist);
    } else if summary.checklist_id.is_some()
        && let Some(heading) = retained_checklist_label(
            usize::try_from(summary.checklist_item_count)?,
            usize::try_from(summary.checklist_completed_count)?,
            usize::try_from(summary.checklist_superseded_count)?,
            summary.checklist_name.as_deref(),
        )
    {
        rows.push(render_group(
            width,
            renderer,
            exchange_id,
            "provider-checklist",
            &heading,
            true,
        )?);
    }
    Ok(rows)
}

pub(super) fn saved_agents(connection: &Connection, exchange_id: i64) -> Result<Vec<SavedAgentResult>> {
    let mut statement = connection.prepare_cached(
        "SELECT child.id, child.session_id, child.state, session.name, subagent.profile,
                subagent.model_id, subagent.service_tier, saved.exchange_elapsed_ms,
                saved.file_provider_changed_count, saved.tool_count, saved.tool_success_count,
                saved.tool_denial_count, saved.tool_duration_ms, saved.token_input_count,
                saved.token_cached_input_count, saved.response_token_output_count,
                saved.token_output_count, saved.estimated_model_active_ms
         FROM exchange AS child JOIN session ON session.id = child.session_id
         JOIN subagent ON subagent.session_id = child.session_id
         LEFT JOIN exchange_summary AS saved ON saved.exchange_id = child.id
         WHERE child.assigning_exchange_id = ?1 AND child.history_disposition = 0
           AND child.retracted_at_ms IS NULL
         ORDER BY child.opened_at_ms, child.id",
    )?;
    Ok(statement
        .query_map([exchange_id], |row| {
            Ok(SavedAgentResult {
                exchange_id: row.get("id")?,
                session_id: row.get("session_id")?,
                name: row.get("name")?,
                profile: row.get("profile")?,
                model_id: row.get("model_id")?,
                service_tier: row.get::<_, StateCode<ServiceTier>>("service_tier")?.0,
                state: row.get::<_, StateCode<ExchangeState>>("state")?.0,
                elapsed_ms: row.get("exchange_elapsed_ms")?,
                provider_changed_file_count: row.get("file_provider_changed_count")?,
                tool_count: row.get::<_, Option<u64>>("tool_count")?.unwrap_or_default(),
                tool_success_count: row
                    .get::<_, Option<u64>>("tool_success_count")?
                    .unwrap_or_default(),
                tool_denial_count: row
                    .get::<_, Option<u64>>("tool_denial_count")?
                    .unwrap_or_default(),
                tool_duration_ms: row.get("tool_duration_ms")?,
                usage: TokenUsage {
                    input: row.get("token_input_count")?,
                    cached_input: row.get("token_cached_input_count")?,
                    output: row.get("token_output_count")?,
                    reasoning: None,
                },
                output_tokens: row.get("response_token_output_count")?,
                estimated_model_active_ms: row.get::<_, Option<u64>>("estimated_model_active_ms")?.unwrap_or_default(),
            })
        })?
        .collect::<rusqlite::Result<Vec<_>>>()?)
}

fn render_agent_results(
    width: &WidthProfile,
    exchange_id: &str,
    agents: &[SavedAgentResult],
    heading_display: HeadingDisplay,
) -> Result<ProjectedEntry> {
    let renderer = TranscriptRenderer::new(width)?;
    let mut rows = Vec::new();
    for agent in agents {
        let label = projection::retained_agent_result_label(
            agent.state,
            agent.elapsed_ms,
            &agent.name,
            &agent.profile,
            &agent.model_id,
            agent.service_tier,
            ToolTally {
                successful: usize::try_from(agent.tool_success_count)?,
                denied: usize::try_from(agent.tool_denial_count)?,
                total: usize::try_from(agent.tool_count)?,
            },
            agent.tool_duration_ms,
            heading_display.token_usage.then_some(&agent.usage),
            agent.output_tokens,
            agent.estimated_model_active_ms,
            agent.provider_changed_file_count,
        );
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
        NoticeKind::ImplementationReport(_) => exchange_id.map(crate::plan::implementation_report::review_action),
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
            closed_measurements = SettledHeadingMeasurements {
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
        DisplaySummary::Open(summary) => (summary.state, &summary.measurements),
    };
    let mut heading =
        settled_exchange_heading(width, id.clone(), state, measurements, heading_display)?;
    heading.metadata.transcript_exchange = Some(exchange_id.to_owned());
    let mut entry = ProjectedEntry::retained_block(heading, width, false)?;
    if exchange.has_thought() {
        if let Some(detail) = detail.filter(|rows| !rows.is_empty()) {
            entry.retain_rows(detail);
            entry.nest_retained(1)?;
        } else {
            entry.entry.block.push(deferred_block(&id, exchange_id));
        }
        ProjectedEntry::retained_fold(&mut entry.entry.block, 0, NodeKind::Exchange)?;
        let fold_id = FoldId(format!("{exchange_id}:exchange"));
        let (heading, children) = entry
            .entry
            .block
            .split_first_mut()
            .context("missing Thought heading")?;
        heading.metadata.fold[0].id = fold_id.clone();
        if let Some(node) = &mut heading.metadata.node {
            node.id = fold_id.clone();
        }
        for child in children {
            if let Some(node) = child.metadata.node.as_mut()
                && node.parent.as_ref().is_some_and(|parent| parent.0 == id.0)
            {
                node.parent = Some(fold_id.clone());
            }
        }
        TranscriptRenderer::fold_marker(heading);
    }
    let heading = &mut entry.entry.block[0];
    let node = heading.metadata.node.get_or_insert_with(|| {
        NodeState::new(
            FoldId(heading.id.0.clone()),
            NodeKind::Exchange,
            NodeDisplay::Heading,
        )
    });
    node.lifecycle = NodeLifecycle::Settled;
    node.default_display = NodeDisplay::Heading;
    node.display = NodeDisplay::Heading;
    for fold in &mut heading.metadata.fold {
        fold.closed = true;
    }
    TranscriptRenderer::resolve_marker(heading)?;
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
