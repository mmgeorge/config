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
use serde::{Deserialize, Serialize};

use crate::buffer::identity::DisplayRegistry;
use crate::buffer::projection::{
    self, ProjectedEntry, ProjectionSource, SettledCheckHeading, SettledHeadingMeasurements,
    ToolTally, TranscriptAction, retained_agent_label, retained_checklist_label,
    retained_row_action, retained_saved_question_action, settled_exchange_heading,
};
use crate::buffer::transcript::TranscriptRenderer;
use crate::exchange::{ExchangeState, TaskStart};
use crate::storage::objects::ObjectStore;
use crate::task::TaskKind;

use super::super::{
    activity::{self, Activity, ActivityRow},
    artifact::record::{ArtifactId, artifact_get},
    check::record::{self as saved_check, SavedCheck},
    checklist::record::{self as saved_checklist, ChecklistDisplay},
    checkpoint::IndexedCheckpointDiff,
    exchange::ExchangeOwner,
    exchange_summary::record::CompletedExchangeSummary,
    notice::{self, Notice, NoticeKind, NoticePosition, RelativePosition, StatusNotice},
    question::display::{self as saved_question, SavedQuestion, SavedQuestionDetails},
    state_code::{OpeningKind, StateCode},
    timeline_manifest::{self, TimelineVersion},
    transcript::SourcePosition,
};
use super::{
    Body, DocumentBodyPage, DocumentTextBody, DocumentTextRole, deferred_block,
    retain_indexed_summary, retained_text,
};

mod activity_render;
mod open;
mod question_render;

pub(super) use open::unfinished_preview;

const OPENING_COLUMNS: &str = "
    owner.session_id, owner.opening_source_event_id, owner.opening_kind, owner.opening_input_id, owner.opening_prompt_id,
           owner.opening_task_kind, owner.opening_task_title, owner.opening_stream_id,
           owner.state, question.question_set_id,
           CASE WHEN question.id IS NOT NULL THEN (
               SELECT count(DISTINCT answer.question_id)
               FROM question_message AS answer
               WHERE answer.exchange_id = owner.id AND answer.kind = 2
           ) END AS answered_count";
const VISIBLE_OPENINGS: &str = "
    LEFT JOIN question ON question.id = owner.opening_question_id
    WHERE owner.session_id = ?1 AND owner.history_disposition = 0
      AND owner.retracted_at_ms IS NULL";

struct TextRange<'stream> {
    stream_id: &'stream str,
    byte_end: u64,
}

type TextPrefixBatch<'source> = HashMap<(&'source str, u64), Arc<[u8]>>;

#[derive(Debug, Deserialize, Serialize)]
enum Opening {
    Prompt { input_id: Option<String> },
    AnsweredQuestions { set_id: String, count: u64 },
    TaskStarted(TaskStart),
    TaskContinuation { reason: String },
}

/// Width-independent exchange display facts that can also be sealed in a fork manifest.
#[derive(Debug, Deserialize, Serialize)]
pub(in crate::storage::event_store) struct SavedExchange {
    session_id: String,
    opening_event_id: i64,
    opening: Opening,
    opening_prompt_id: Option<i64>,
    opening_stream_id: Option<String>,
    summary: DisplaySummary,
    notices: Vec<Notice>,
    questions: Vec<SavedQuestion>,
    details_artifact_id: Option<ArtifactId>,
}

#[derive(Debug, Deserialize, Serialize)]
enum DisplaySummary {
    Closed(Box<CompletedExchangeSummary>),
    Open(OpenExchangeSummary),
}

/// Captured display facts for an exchange that remains open after its source turn settles.
#[derive(Debug, Deserialize, Serialize)]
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
#[derive(Debug, Deserialize, Serialize)]
pub(in crate::storage::event_store) struct SavedResponse {
    pub(in crate::storage::event_store) stream_id: String,
    pub(in crate::storage::event_store) text_end_byte: u64,
    pub(in crate::storage::event_store) at_ms: i64,
    pub(in crate::storage::event_store) source_event_id: i64,
}

/// Lazily loaded facts for the folds available in a saved exchange version.
#[derive(Debug, Deserialize, Serialize)]
pub(in crate::storage::event_store) struct SavedExchangeDetails {
    activity: Vec<ActivityRow>,
    checks: Vec<SavedCheck>,
    checklist: Option<ChecklistDisplay>,
    questions: Vec<(SavedQuestion, SavedQuestionDetails)>,
    agents: Vec<SavedAgentResult>,
}

/// An independently stored object reached by a sealed display version.
pub(in crate::storage::event_store) enum RetainedReference<'snapshot> {
    /// Content chunk stream reached by a pinned body.
    Stream(&'snapshot str),
    /// Authored prompt and ordered attachment paths.
    Prompt(i64),
    /// Content-addressed object row.
    Artifact(ArtifactId),
    /// File checkpoint manifest.
    Checkpoint(&'snapshot str),
    /// Saved check and its owned log references.
    Check(&'snapshot str),
    /// Saved plan revision and review documents.
    Plan(&'snapshot str, u32),
    /// Immutable provider Checklist version.
    Checklist(i64),
    /// Exact child exchange opened from an Agents result.
    ChildExchange(i64),
}

impl SavedExchangeDetails {
    /// Visit the streams, objects, and owners reachable from this sealed detail version.
    pub(in crate::storage::event_store) fn visit_retained<'snapshot>(
        &'snapshot self,
        mut visit: impl FnMut(RetainedReference<'snapshot>),
    ) {
        for row in &self.activity {
            visit_activity_references(row, &mut visit);
        }
        for check in &self.checks {
            visit(RetainedReference::Check(&check.id));
            if let Some(result) = &check.result {
                visit(RetainedReference::Artifact(result.artifact_id));
            }
        }
        if let Some(checklist) = &self.checklist {
            visit(RetainedReference::Checklist(checklist.id));
        }
        for agent in &self.agents {
            visit(RetainedReference::ChildExchange(agent.exchange_id));
        }
        for (question, details) in &self.questions {
            visit(RetainedReference::Stream(&question.wording.stream_id));
            for message in &details.messages {
                visit(RetainedReference::Stream(&message.text.stream_id));
            }
        }
    }
}

/// Visit the content and artifact records needed to reopen a sealed notice.
pub(in crate::storage::event_store) fn visit_notice_references<'snapshot>(
    notice: &'snapshot Notice,
    mut visit: impl FnMut(RetainedReference<'snapshot>),
) {
    if let Some(body) = &notice.body {
        visit(RetainedReference::Stream(&body.stream_id));
    }
    match &notice.kind {
        NoticeKind::ImplementationReport(id) | NoticeKind::HostFileChange(id) => {
            visit(RetainedReference::Artifact(*id));
        }
        NoticeKind::Plan {
            plan_id,
            revision,
            review,
            ..
        } => {
            visit(RetainedReference::Plan(plan_id, *revision));
            if let Some(review) = review {
                visit(RetainedReference::Artifact(*review));
            }
        }
        NoticeKind::Status(_) | NoticeKind::File { .. } => {}
    }
}

/// Visit the immutable streams and prompt records used by a sealed activity row.
pub(in crate::storage::event_store) fn visit_activity_references<'snapshot>(
    activity: &'snapshot ActivityRow,
    mut visit: impl FnMut(RetainedReference<'snapshot>),
) {
    match &activity.activity {
        Activity::Tool(tool) => {
            if let Some(output) = &tool.output {
                visit(RetainedReference::Stream(&output.stream_id));
            }
            if let Some(changes) = &tool.file_changes {
                visit(RetainedReference::Stream(&changes.stream_id));
            }
        }
        Activity::Text(text) => visit(RetainedReference::Stream(&text.body.stream_id)),
        Activity::Steer(steer) => visit(RetainedReference::Prompt(steer.prompt_id)),
        Activity::Compaction(compaction) => {
            for range in [&compaction.detail, &compaction.summary]
                .into_iter()
                .flatten()
            {
                visit(RetainedReference::Stream(&range.stream_id));
            }
        }
        Activity::Instruction { .. } | Activity::Skill(_) => {}
    }
}

#[derive(Debug, Deserialize, Serialize)]
struct SavedAgentResult {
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
    response_duration_ms: Option<u64>,
    response_timing_complete: bool,
}

/// Capture the detail version referenced by one exchange snapshot.
pub(in crate::storage::event_store) fn capture_details(
    connection: &Connection,
    session_id: &str,
    exchange_id: i64,
) -> Result<SavedExchangeDetails> {
    let exchange = exchange_id.to_string();
    let owner = ExchangeOwner {
        session_id,
        exchange_id: &exchange,
    };
    let checklist = saved_checklist::latest_id(connection, exchange_id)?
        .map(|id| saved_checklist::read(connection, exchange_id, id))
        .transpose()?
        .flatten();
    Ok(SavedExchangeDetails {
        activity: activity::exchange(connection, exchange_id)?,
        checks: saved_check::runs_in_order(connection, owner)?,
        checklist,
        questions: capture_question_details(connection, exchange_id)?,
        agents: saved_agents(connection, exchange_id)?,
    })
}

fn capture_question_details(
    connection: &Connection,
    exchange_id: i64,
) -> Result<Vec<(SavedQuestion, SavedQuestionDetails)>> {
    saved_question::list(connection, &[exchange_id])?
        .into_iter()
        .map(|question| {
            let details = saved_question::details(connection, &question)?;
            Ok((question, details))
        })
        .collect()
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
pub(super) struct DisplayView<'viewer> {
    /// Session whose local or inherited history grants visibility of actions.
    pub(super) session_id: &'viewer str,
    /// Presentation profile for the active document.
    pub(super) width: &'viewer WidthProfile,
    /// Effective token display preference.
    pub(super) show_token_usage: bool,
}

struct OrderedThoughtRow {
    position: SourcePosition,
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
    /// Attach the immutable detail version pinned by the fork manifest.
    pub(in crate::storage::event_store) fn pin_details(&mut self, artifact_id: ArtifactId) {
        self.details_artifact_id = Some(artifact_id);
    }

    /// Get the lazy detail version already retained by this snapshot.
    pub(in crate::storage::event_store) fn details_artifact_id(&self) -> Option<ArtifactId> {
        self.details_artifact_id
    }

    /// Get the immutable source position of the exchange opening.
    pub(in crate::storage::event_store) fn opening_event_id(&self) -> i64 {
        self.opening_event_id
    }

    /// Visit the opening, response, summary targets, and lazy detail object retained by this version.
    pub(in crate::storage::event_store) fn visit_retained<'snapshot>(
        &'snapshot self,
        mut visit: impl FnMut(RetainedReference<'snapshot>),
    ) -> Result<()> {
        if let Some(stream) = &self.opening_stream_id {
            visit(RetainedReference::Stream(stream));
        }
        if let Some(prompt) = self.opening_prompt_id {
            visit(RetainedReference::Prompt(prompt));
        }
        if let Some((range, _)) = self.response_body()? {
            visit(RetainedReference::Stream(range.stream_id));
        }
        if let Some(summary) = self.closed() {
            for checkpoint in [
                &summary.file_checkpoint_before_id,
                &summary.file_checkpoint_after_id,
            ]
            .into_iter()
            .flatten()
            {
                visit(RetainedReference::Checkpoint(checkpoint));
            }
        }
        if let Some(checklist) = self.checklist_id() {
            visit(RetainedReference::Checklist(checklist));
        }
        if let Some(artifact) = self.details_artifact_id {
            visit(RetainedReference::Artifact(artifact));
        }
        for question in &self.questions {
            visit(RetainedReference::Stream(&question.wording.stream_id));
        }
        for notice in &self.notices {
            visit_notice_references(notice, &mut visit);
        }
        Ok(())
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
                match (
                    range,
                    summary.response_at_ms,
                    summary.response_source_event_id,
                ) {
                    (Some(range), Some(_), Some(event)) => Ok(Some((range, event))),
                    (None, None, None) => Ok(None),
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
                    response.source_event_id,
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
        opening_event_id: row.get("opening_source_event_id")?,
        opening: read_opening(row)?,
        opening_prompt_id: row.get("opening_prompt_id")?,
        opening_stream_id: row.get("opening_stream_id")?,
        summary: DisplaySummary::Open(summary),
        notices: notice::current_for_exchanges(connection, &[exchange_id])?,
        questions: saved_question::list(connection, &[exchange_id])?,
        details_artifact_id: None,
    }))
}

/// Project the session's visible local exchanges in opening source order.
///
/// Use the caller's read snapshot for both the heading facts and the pinned text ranges.
pub(super) fn collapsed_exchanges(
    connection: &Connection,
    session_id: &str,
    width: &WidthProfile,
    show_token_usage: bool,
) -> Result<Vec<(i64, ProjectedEntry)>> {
    let sql = format!(
        "SELECT {OPENING_COLUMNS}, saved.* FROM exchange AS owner
         JOIN exchange_summary AS saved ON saved.exchange_id = owner.id
         {VISIBLE_OPENINGS} ORDER BY owner.opening_source_event_id"
    );
    let mut statement = connection.prepare_cached(&sql)?;
    let mut rows = statement.query([session_id])?;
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
    exchanges
        .iter()
        .map(|exchange| {
            let entry = render_exchange_with_sections(
                connection,
                width,
                exchange,
                show_token_usage,
                ExpandedSections::default(),
                Some(&prefixes),
                session_id,
            )?;
            Ok((exchange.opening_event_id, entry))
        })
        .collect()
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
        for range in [opening, response].into_iter().flatten() {
            let key = (range.stream_id, range.byte_end);
            if seen.insert(key) {
                ranges.push(key);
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
                    json_extract(value, '$[0]') AS stream_id,
                    json_extract(value, '$[1]') AS byte_end
             FROM json_each(?1)
         )
         SELECT request_id, chunk.byte_offset,
                substr(chunk.bytes, 1, min(requested.byte_end, ?2) - chunk.byte_offset),
                coalesce((SELECT tail.byte_offset + length(tail.bytes)
                          FROM content_chunk AS tail WHERE tail.stream_id = requested.stream_id
                          ORDER BY tail.byte_offset DESC LIMIT 1), 0) AS committed_end
         FROM requested LEFT JOIN content_chunk AS chunk
           ON chunk.stream_id = requested.stream_id
           AND chunk.byte_offset < min(requested.byte_end, ?2)
         ORDER BY request_id, chunk.byte_offset",
    )?;
    let mut rows = statement.query(params![serde_json::to_string(&ranges)?, page_bytes])?;
    while let Some(row) = rows.next()? {
        let request: usize = row.get(0)?;
        let extent: u64 = row.get(3)?;
        let (stream, end) = ranges[request];
        ensure!(
            end <= extent,
            "saved text extent exceeds committed stream {stream}"
        );
        if let Some(offset) = row.get::<_, Option<usize>>(1)? {
            let bytes: Vec<u8> = row.get(2)?;
            ensure!(
                offset == prefixes[request].len(),
                "saved text stream {stream} has a gap"
            );
            prefixes[request].extend(bytes);
        }
    }
    for ((stream, end), prefix) in ranges.iter().zip(&prefixes) {
        ensure!(
            prefix.len() == usize::try_from(*end)?.min(page_bytes),
            "saved text prefix for {stream} is incomplete"
        );
    }
    Ok(ranges
        .into_iter()
        .zip(prefixes.into_iter().map(Arc::from))
        .collect())
}

/// Project one visible local exchange from the same saved fields as the history list.
pub(super) fn collapsed_exchange(
    connection: &Connection,
    session_id: &str,
    exchange_id: i64,
    width: &WidthProfile,
    show_token_usage: bool,
) -> Result<Option<(i64, ProjectedEntry)>> {
    let Some(exchange) = saved_exchange(connection, session_id, exchange_id)? else {
        return Ok(None);
    };
    let entry = render_exchange(connection, width, &exchange, show_token_usage)?;
    Ok(Some((exchange.opening_event_id, entry)))
}

/// Load the display facts for one visible local exchange without reading its text bytes.
pub(in crate::storage::event_store) fn saved_exchange(
    connection: &Connection,
    session_id: &str,
    exchange_id: i64,
) -> Result<Option<SavedExchange>> {
    let sql = format!(
        "SELECT {OPENING_COLUMNS}, saved.* FROM exchange AS owner
         JOIN exchange_summary AS saved ON saved.exchange_id = owner.id
         {VISIBLE_OPENINGS} AND owner.id = ?2"
    );
    let mut statement = connection.prepare_cached(&sql)?;
    let mut rows = statement.query(params![session_id, exchange_id])?;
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
) -> Result<Vec<(SourcePosition, ProjectedEntry)>> {
    let renderer = TranscriptRenderer::new(width)?;
    notice::current_for_session(connection, session_id)?
        .into_iter()
        .map(|notice| {
            let entry = render_notice(width, &renderer, session_id, None, &notice)?;
            let position = SourcePosition::from_display_parts(
                notice.position.source_event_id,
                match notice.position.relative {
                    RelativePosition::BeforeAnchor => 0,
                    RelativePosition::AtAnchor => 1,
                },
                notice.position.introduction_event_id,
            )?;
            Ok((position, entry))
        })
        .collect()
}

/// Project completed standalone compactions in the same ordering as local exchanges and notices.
pub(in crate::storage::event_store) fn standalone_compactions(
    connection: &Connection,
    session_id: &str,
    width: &WidthProfile,
) -> Result<Vec<(SourcePosition, ProjectedEntry)>> {
    let mut entries = Vec::new();
    for row in activity::standalone_compactions(connection, session_id)? {
        if let Activity::Compaction(compaction) = &row.activity
            && let Some(entry) =
                activity_render::render_compaction(width, None, row.id, compaction)?
        {
            entries.push((row.position, entry));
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
    activity_render::render_compaction(width, None, row.id, compaction)
}

/// Check whether a saved local exchange needs a separator before its opening.
pub(super) fn has_preceding_entry(
    connection: &Connection,
    session_id: &str,
    opening_event_id: i64,
) -> Result<bool> {
    Ok(connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM fork WHERE session_id = ?1)
             OR EXISTS(SELECT 1 FROM exchange
                       WHERE session_id = ?1 AND opening_source_event_id < ?2
                         AND history_disposition = 0 AND retracted_at_ms IS NULL)
             OR EXISTS(SELECT 1 FROM notice
                       WHERE session_id = ?1 AND exchange_id IS NULL
                         AND (source_event_id, source_relative_position, introduction_event_id) < (?2, 1, ?2)
                         AND retired_at_ms IS NULL)
             OR EXISTS(SELECT 1 FROM compaction
                       WHERE session_id = ?1 AND exchange_id IS NULL
                         AND (source_event_id, source_relative_position, introduction_event_id) < (?2, 1, ?2)
                         AND state IN (1, 2, 3))",
        params![session_id, opening_event_id],
        |row| row.get(0),
    )?)
}

/// Project inherited versions in the source ordering already sealed by the manifest.
pub(in crate::storage::event_store) fn inherited_entries(
    connection: &Connection,
    objects: &ObjectStore,
    session_id: &str,
    width: &WidthProfile,
    show_token_usage: bool,
) -> Result<Vec<(ProjectedEntry, bool)>> {
    let Some(manifest) = timeline_manifest::inherited(connection, objects, session_id)? else {
        return Ok(Vec::new());
    };
    let renderer = TranscriptRenderer::new(width)?;
    let mut entries = Vec::new();
    for version in manifest.entries {
        match version {
            TimelineVersion::Exchange {
                exchange_id,
                artifact_id,
            } => {
                let exchange =
                    load_exchange_version(connection, objects, exchange_id, artifact_id)?;
                let entry = render_exchange_with_sections(
                    connection,
                    width,
                    &exchange,
                    show_token_usage,
                    ExpandedSections::default(),
                    None,
                    session_id,
                )?;
                entries.push((entry, true));
            }
            TimelineVersion::Notice {
                notice_id,
                artifact_id,
            } => {
                let notice: Notice = load_version(connection, objects, artifact_id)?;
                ensure!(
                    notice.id == notice_id,
                    "timeline version contains a different notice"
                );
                let entry = render_notice(width, &renderer, session_id, None, &notice)?;
                entries.push((entry, false));
            }
            TimelineVersion::Compaction {
                compaction_id,
                artifact_id,
            } => {
                let row: ActivityRow = load_version(connection, objects, artifact_id)?;
                ensure!(
                    row.id == compaction_id,
                    "timeline version contains a different compaction"
                );
                let Activity::Compaction(compaction) = row.activity else {
                    anyhow::bail!("timeline compaction version contains another activity kind")
                };
                if let Some(entry) =
                    activity_render::render_compaction(width, None, row.id, &compaction)?
                {
                    entries.push((entry, false));
                }
            }
        }
    }
    Ok(entries)
}

/// Read and render an exchange at the version inherited by this session.
pub(super) fn inherited_exchange(
    connection: &Connection,
    objects: &ObjectStore,
    session_id: &str,
    exchange_id: i64,
    width: &WidthProfile,
    show_token_usage: bool,
) -> Result<Option<ProjectedEntry>> {
    let Some(exchange) = saved_inherited_exchange(connection, objects, session_id, exchange_id)?
    else {
        return Ok(None);
    };
    let mut entry = render_exchange_with_sections(
        connection,
        width,
        &exchange,
        show_token_usage,
        ExpandedSections::default(),
        None,
        session_id,
    )?;
    super::prepend_exchange_separator(width, &mut entry)?;
    Ok(Some(entry))
}

/// Render selected saved folds from their own rows or the exact inherited detail version.
pub(super) fn expanded_exchange(
    reader: DisplayReader<'_>,
    view: DisplayView<'_>,
    exchange_id: i64,
    folds: &HashSet<FoldId>,
) -> Result<Option<ProjectedEntry>> {
    let DisplayReader {
        connection,
        objects,
        root: _,
    } = reader;
    let DisplayView {
        session_id,
        width,
        show_token_usage,
    } = view;
    let (exchange, inherited) =
        if let Some(exchange) = saved_exchange(connection, session_id, exchange_id)? {
            (exchange, false)
        } else if let Some(exchange) =
            saved_inherited_exchange(connection, objects, session_id, exchange_id)?
        {
            (exchange, true)
        } else {
            return Ok(None);
        };
    let version: Option<SavedExchangeDetails> = exchange
        .details_artifact_id
        .map(|artifact_id| load_version(connection, objects, artifact_id))
        .transpose()?;
    let sections = render_expanded_sections(
        &reader,
        &view,
        &exchange,
        folds,
        version.as_ref(),
        inherited,
    )?;
    let mut entry = render_exchange_with_sections(
        connection,
        width,
        &exchange,
        show_token_usage,
        sections,
        None,
        session_id,
    )?;
    if inherited || has_preceding_entry(connection, session_id, exchange.opening_event_id)? {
        super::prepend_exchange_separator(width, &mut entry)?;
    }
    Ok(Some(entry))
}

fn render_expanded_sections(
    reader: &DisplayReader<'_>,
    view: &DisplayView<'_>,
    exchange: &SavedExchange,
    folds: &HashSet<FoldId>,
    version: Option<&SavedExchangeDetails>,
    inherited: bool,
) -> Result<ExpandedSections> {
    let DisplayReader {
        connection,
        objects,
        root,
    } = *reader;
    let DisplayView {
        session_id: viewing_session_id,
        width,
        show_token_usage,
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
    if folds.contains(&FoldId(format!("{key}:agents"))) {
        let local;
        let agents = if let Some(version) = version {
            &version.agents
        } else {
            ensure!(!inherited, "inherited Agents has no saved detail version");
            local = saved_agents(connection, exchange_id)?;
            &local
        };
        sections.agents = Some(render_agent_results(width, &key, agents, show_token_usage)?);
    }
    let questions = render_question_groups(connection, width, exchange, folds, version, inherited)?;
    if folds.contains(&FoldId(format!("{key}:exchange"))) && exchange.has_thought() {
        let local;
        let rows = if let Some(version) = version {
            &version.activity
        } else {
            ensure!(!inherited, "inherited Thought has no saved detail version");
            local = activity::exchange(connection, exchange_id)?;
            &local
        };
        let mut approval_timeouts = HashMap::<i64, Vec<&Notice>>::new();
        for notice in exchange
            .notices
            .iter()
            .filter(|notice| approval_timeout_notice(notice))
        {
            approval_timeouts
                .entry(notice.position.source_event_id)
                .or_default()
                .push(notice);
        }
        let renderer = TranscriptRenderer::new(width)?;
        let mut entries = Vec::new();
        for row in rows {
            let projected =
                activity_render::render(connection, root, &exchange.session_id, &key, width, row)?;
            let kind = if matches!(row.activity, Activity::Tool(_)) {
                ThoughtRowKind::Tool
            } else {
                ThoughtRowKind::Direct
            };
            let group_notices = approval_timeouts
                .remove(&row.position.introduction_id())
                .into_iter()
                .flatten()
                .map(|notice| {
                    render_notice(width, &renderer, viewing_session_id, Some(&key), notice)
                })
                .collect::<Result<Vec<_>>>()?;
            entries.push(OrderedThoughtRow {
                position: row.position,
                after_tool: false,
                kind,
                rows: projected,
                group_notices,
            });
        }
        for (question, entry) in questions {
            let tool = question.asking_tool_call_id.and_then(|id| {
                rows.iter()
                    .find(|row| row.id == id && matches!(row.activity, Activity::Tool(_)))
            });
            let position = tool.map_or(question.position, |row| row.position);
            entries.push(OrderedThoughtRow {
                position,
                after_tool: tool.is_some(),
                kind: ThoughtRowKind::Direct,
                rows: vec![entry],
                group_notices: Vec::new(),
            });
        }
        entries.sort_by_key(|row| (row.position, row.after_tool));
        sections.thought = Some(group_thought_tools(width, &key, entries)?);
    } else {
        sections.questions = Some(questions.into_iter().map(|(_, entry)| entry).collect());
    }
    if folds.contains(&FoldId(format!("{key}:results:checks")))
        && exchange
            .closed()
            .is_some_and(|summary| summary.check_has_detail)
    {
        let local;
        let checks = if let Some(version) = version {
            &version.checks
        } else {
            ensure!(!inherited, "inherited Checks has no saved detail version");
            local = saved_check::runs_in_order(connection, owner)?;
            &local
        };
        let mut runs = Vec::new();
        for check in checks {
            if let Some(run) = check.load_result(connection, objects, owner)? {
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
                    history_root: root,
                },
                width,
                0,
                false,
                &HashMap::new(),
                &HashMap::new(),
                &mut DisplayRegistry::for_history(exchange.opening_event_id),
            )?);
        }
    }
    if folds.contains(&FoldId(format!("{key}:provider-checklist")))
        && let Some(checklist_id) = exchange.checklist_id()
    {
        let local;
        let checklist = if let Some(version) = version {
            version.checklist.as_ref()
        } else {
            ensure!(
                !inherited,
                "inherited Checklist has no saved detail version"
            );
            local = saved_checklist::read(connection, exchange_id, checklist_id)?;
            local.as_ref()
        }
        .context("saved Checklist version is missing")?;
        sections.checklist = render_checklist(width, &key, checklist)?;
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
    ordered: Vec<OrderedThoughtRow>,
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
            position.introduction_id(),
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
    version: Option<&SavedExchangeDetails>,
    inherited: bool,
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
            let local = if expanded && version.is_none() {
                ensure!(!inherited, "inherited question has no saved detail version");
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
                .map(|(index, question)| {
                    let details = expanded
                        .then(|| {
                            version
                                .and_then(|version| {
                                    version
                                        .questions
                                        .iter()
                                        .find(|(source, _)| source.id == question.id)
                                        .map(|(_, details)| details)
                                })
                                .or_else(|| local.get(index))
                        })
                        .flatten();
                    (question, details)
                })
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

fn saved_inherited_exchange(
    connection: &Connection,
    objects: &ObjectStore,
    session_id: &str,
    exchange_id: i64,
) -> Result<Option<SavedExchange>> {
    let Some(manifest) = timeline_manifest::inherited(connection, objects, session_id)? else {
        return Ok(None);
    };
    manifest
        .entries
        .into_iter()
        .find_map(|entry| match entry {
            TimelineVersion::Exchange {
                exchange_id: id,
                artifact_id,
            } if id == exchange_id => Some(load_exchange_version(
                connection,
                objects,
                exchange_id,
                artifact_id,
            )),
            TimelineVersion::Exchange { .. }
            | TimelineVersion::Notice { .. }
            | TimelineVersion::Compaction { .. } => None,
        })
        .transpose()
}

/// Read an exact exchange display version referenced by a manifest entry.
pub(in crate::storage::event_store) fn load_exchange_version(
    connection: &Connection,
    objects: &ObjectStore,
    exchange_id: i64,
    artifact_id: ArtifactId,
) -> Result<SavedExchange> {
    let exchange: SavedExchange = load_version(connection, objects, artifact_id)?;
    ensure!(
        exchange.id() == exchange_id,
        "timeline version contains a different exchange"
    );
    Ok(exchange)
}

/// Load and verify one typed saved display artifact.
pub(in crate::storage::event_store) fn load_version<Display: serde::de::DeserializeOwned>(
    connection: &Connection,
    objects: &ObjectStore,
    artifact_id: ArtifactId,
) -> Result<Display> {
    let object = artifact_get(connection, artifact_id)?
        .with_context(|| format!("timeline version artifact {artifact_id} is missing"))?;
    let bytes = object.read(objects, None)?;
    serde_json::from_slice(&bytes)
        .with_context(|| format!("decode timeline version artifact {artifact_id}"))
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
        let Some(notice) = visible_notice(connection, objects, session_id, notice_id)? else {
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
        let Some(compaction) = visible_compaction(connection, objects, session_id, compaction_id)?
        else {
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
    let exchange = match saved_exchange(connection, session_id, exchange_id)? {
        Some(exchange) => Some(exchange),
        None => saved_inherited_exchange(connection, objects, session_id, exchange_id)?,
    };
    let Some(exchange) = exchange else {
        return Ok(None);
    };
    if let Opening::AnsweredQuestions { ref set_id, .. } = exchange.opening {
        return Ok(Some(answered_opening_page(
            connection, objects, &exchange, set_id, offset, limit,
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

/// Read a historical question target using the current or inherited display version.
pub(in crate::storage::event_store) fn saved_question_set(
    connection: &Connection,
    objects: &ObjectStore,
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
    let Some(exchange) =
        saved_inherited_exchange(connection, objects, viewing_session, exchange_id)?
    else {
        return Ok(Vec::new());
    };
    let detail_id = exchange
        .details_artifact_id
        .context("inherited question target has no detail version")?;
    let details: SavedExchangeDetails = load_version(connection, objects, detail_id)?;
    let answer_opening = matches!(exchange.opening, Opening::AnsweredQuestions { set_id: ref target, .. } if target == set_id)
        .then_some(exchange_id);
    Ok(details
        .questions
        .into_iter()
        .filter(|(question, _)| reaches_question(question, set_id, answer_opening))
        .collect())
}

fn reaches_question(question: &SavedQuestion, set_id: &str, answer_opening: Option<i64>) -> bool {
    question.question_set_id == set_id
        || matches!(question.resolution, saved_question::Resolution::Answered { opening_exchange_id: Some(owner), .. }
            if answer_opening == Some(owner))
}

fn answered_opening_page(
    connection: &Connection,
    objects: &ObjectStore,
    exchange: &SavedExchange,
    set_id: &str,
    offset: usize,
    limit: usize,
) -> Result<DocumentBodyPage> {
    let mut markdown = String::new();
    let questions = match exchange.details_artifact_id {
        Some(artifact_id) => {
            load_version::<SavedExchangeDetails>(connection, objects, artifact_id)?.questions
        }
        None => capture_question_details(connection, exchange.id())?,
    };
    for (question, details) in questions {
        if !reaches_question(&question, set_id, Some(exchange.id())) {
            continue;
        }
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
        total_bytes: page.total,
    })
}

/// Read the authorized local or fork-pinned version of a notice.
pub(in crate::storage::event_store) fn visible_notice(
    connection: &Connection,
    objects: &ObjectStore,
    session_id: &str,
    notice_id: i64,
) -> Result<Option<Notice>> {
    if let Some(notice) = notice::current_for_session_by_id(connection, session_id, notice_id)? {
        return Ok(Some(notice));
    }
    let Some(manifest) = timeline_manifest::inherited(connection, objects, session_id)? else {
        return Ok(None);
    };
    for version in manifest.entries {
        match version {
            TimelineVersion::Notice {
                notice_id: id,
                artifact_id,
            } if id == notice_id => {
                let notice: Notice = load_version(connection, objects, artifact_id)?;
                ensure!(
                    notice.id == notice_id,
                    "timeline version contains a different notice"
                );
                return Ok(Some(notice));
            }
            TimelineVersion::Exchange {
                exchange_id,
                artifact_id,
            } => {
                let exchange =
                    load_exchange_version(connection, objects, exchange_id, artifact_id)?;
                if let Some(notice) = exchange
                    .notices
                    .into_iter()
                    .find(|notice| notice.id == notice_id)
                {
                    return Ok(Some(notice));
                }
            }
            TimelineVersion::Notice { .. } | TimelineVersion::Compaction { .. } => {}
        }
    }
    Ok(None)
}

fn visible_compaction(
    connection: &Connection,
    objects: &ObjectStore,
    session_id: &str,
    compaction_id: i64,
) -> Result<Option<activity::Compaction>> {
    if let Some(compaction) =
        activity::visible_local_compaction_by_id(connection, session_id, compaction_id)?
    {
        return Ok(Some(compaction));
    }
    let Some(manifest) = timeline_manifest::inherited(connection, objects, session_id)? else {
        return Ok(None);
    };
    for version in manifest.entries {
        match version {
            TimelineVersion::Compaction {
                compaction_id: id,
                artifact_id,
            } if id == compaction_id => {
                let row = load_version(connection, objects, artifact_id)?;
                return Ok(select_compaction(vec![row], compaction_id));
            }
            TimelineVersion::Exchange {
                exchange_id,
                artifact_id,
            } => {
                let exchange =
                    load_exchange_version(connection, objects, exchange_id, artifact_id)?;
                if let Some(artifact_id) = exchange.details_artifact_id {
                    let details: SavedExchangeDetails =
                        load_version(connection, objects, artifact_id)?;
                    if let Some(compaction) = select_compaction(details.activity, compaction_id) {
                        return Ok(Some(compaction));
                    }
                }
            }
            TimelineVersion::Notice { .. } | TimelineVersion::Compaction { .. } => {}
        }
    }
    Ok(None)
}

/// Read a saved tool's current or inherited output prefix without resolving an event address.
pub(super) fn tool_output(
    connection: &Connection,
    objects: &ObjectStore,
    session_id: &str,
    tool_call_id: i64,
    limit: u64,
) -> Result<super::IndexedToolOutput> {
    let tool = visible_tool(connection, objects, session_id, tool_call_id)?
        .context("tool call is outside the visible transcript")?;
    let Some(range) = tool.output else {
        return Ok(super::IndexedToolOutput {
            stream_id: None,
            bytes: Vec::new(),
            total: 0,
        });
    };
    let page = range_page(
        connection,
        &range.stream_id,
        range.end_byte,
        0,
        usize::try_from(limit)?,
    )?;
    Ok(super::IndexedToolOutput {
        stream_id: Some(range.stream_id),
        bytes: page.bytes,
        total: u64::try_from(page.total_bytes)?,
    })
}

fn visible_tool(
    connection: &Connection,
    objects: &ObjectStore,
    session_id: &str,
    tool_call_id: i64,
) -> Result<Option<activity::ToolCall>> {
    if let Some(tool) = activity::visible_local_tool_by_id(connection, session_id, tool_call_id)? {
        return Ok(Some(tool));
    }
    let Some(manifest) = timeline_manifest::inherited(connection, objects, session_id)? else {
        return Ok(None);
    };
    for version in manifest.entries {
        if let TimelineVersion::Exchange {
            exchange_id,
            artifact_id,
        } = version
        {
            let exchange = load_exchange_version(connection, objects, exchange_id, artifact_id)?;
            if let Some(detail_id) = exchange.details_artifact_id {
                let details: SavedExchangeDetails = load_version(connection, objects, detail_id)?;
                for row in details.activity {
                    if row.id == tool_call_id
                        && let Activity::Tool(tool) = row.activity
                    {
                        return Ok(Some(tool));
                    }
                }
            }
        }
    }
    Ok(None)
}

fn select_compaction(rows: Vec<ActivityRow>, id: i64) -> Option<activity::Compaction> {
    rows.into_iter().find_map(|row| match row.activity {
        Activity::Compaction(compaction) if row.id == id => Some(compaction),
        _ => None,
    })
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
        total_bytes: total,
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
        opening_event_id: row.get("opening_source_event_id")?,
        opening: read_opening(row)?,
        opening_prompt_id: row.get("opening_prompt_id")?,
        opening_stream_id: row.get("opening_stream_id")?,
        summary: DisplaySummary::Closed(Box::new(summary)),
        notices: Vec::new(),
        questions: Vec::new(),
        details_artifact_id: None,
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

/// Project saved or inherited display facts with their pinned text ranges.
pub(in crate::storage::event_store) fn render_exchange(
    connection: &Connection,
    width: &WidthProfile,
    exchange: &SavedExchange,
    show_token_usage: bool,
) -> Result<ProjectedEntry> {
    render_exchange_with_sections(
        connection,
        width,
        exchange,
        show_token_usage,
        ExpandedSections::default(),
        None,
        &exchange.session_id,
    )
}

fn render_exchange_with_sections(
    connection: &Connection,
    width: &WidthProfile,
    exchange: &SavedExchange,
    show_token_usage: bool,
    mut sections: ExpandedSections,
    prefixes: Option<&TextPrefixBatch<'_>>,
    viewing_session_id: &str,
) -> Result<ProjectedEntry> {
    let id = exchange.id().to_string();
    let renderer = TranscriptRenderer::new(width)?;
    let mut entry = render_opening(connection, width, &renderer, exchange, &id, prefixes)?;
    entry.entry.id.clone_from(&id);
    let thought_expanded = sections.thought.is_some();
    entry.retain_rows([render_thought(
        width,
        exchange,
        &id,
        show_token_usage,
        sections.thought.take(),
    )?]);
    if let Some(questions) = sections.questions.take() {
        entry.retain_rows(questions);
    } else if !thought_expanded {
        entry.retain_rows(
            render_question_groups(connection, width, exchange, &HashSet::new(), None, false)?
                .into_iter()
                .map(|(_, entry)| entry),
        );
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
            show_token_usage,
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
                && response.as_ref().is_none_or(|(_, event_id)| {
                    notice.position
                        < NoticePosition {
                            source_event_id: *event_id,
                            relative: RelativePosition::AtAnchor,
                            introduction_event_id: *event_id,
                        }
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
    if let Some((response, event_id)) = response {
        let block_id = message_block_id(response.stream_id, || format!("history-event:{event_id}"));
        let body = read_text(connection, &response, DocumentTextRole::Response, prefixes)?;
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
    Ok(entry)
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
    let (name, item_count, completed, superseded): (Option<String>, usize, usize, usize) =
        connection
            .query_row(
                "SELECT checklist.name,
                    count(CASE WHEN item.state IN (0, 1, 2) THEN 1 END),
                    count(CASE WHEN item.state = 2 THEN 1 END),
                    count(CASE WHEN item.state = 3 THEN 1 END)
             FROM checklist LEFT JOIN checklist_item AS item ON item.checklist_id = checklist.id
             WHERE checklist.exchange_id = ?1 AND checklist.id = ?2
             GROUP BY checklist.id",
                params![exchange_id, checklist_id],
                |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?, row.get(3)?)),
            )
            .context("open exchange has no saved Checklist version")?;
    Ok(retained_checklist_label(
        item_count,
        completed,
        superseded,
        name.as_deref(),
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
    show_token_usage: bool,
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
    if let Some(elapsed) = summary.agent_elapsed_ms {
        let usage = TokenUsage {
            input: summary.agent_token_input_count,
            cached_input: summary.agent_token_cached_input_count,
            output: summary.agent_token_output_count,
            reasoning: None,
        };
        let heading = retained_agent_label(
            usize::try_from(summary.agent_count)?,
            usize::try_from(summary.agent_completed_count)?,
            elapsed,
            ToolTally {
                successful: usize::try_from(summary.agent_tool_success_count)?,
                denied: usize::try_from(summary.agent_tool_denial_count)?,
                total: usize::try_from(summary.agent_tool_count)?,
            },
            summary.agent_tool_duration_ms,
            show_token_usage.then_some(&usage),
        );
        let mut group = render_group(
            width,
            renderer,
            exchange_id,
            "agents",
            &heading,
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

fn saved_agents(connection: &Connection, exchange_id: i64) -> Result<Vec<SavedAgentResult>> {
    let mut statement = connection.prepare_cached(
        "SELECT child.id, child.session_id, child.state, session.name, subagent.profile,
                subagent.model_id, subagent.service_tier, saved.exchange_elapsed_ms,
                saved.file_provider_changed_count, saved.tool_count, saved.tool_success_count,
                saved.tool_denial_count, saved.tool_duration_ms, saved.token_input_count,
                saved.token_cached_input_count, saved.response_token_output_count,
                saved.response_duration_ms, saved.response_timing_complete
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
                    output: row.get("response_token_output_count")?,
                    reasoning: None,
                },
                response_duration_ms: row.get("response_duration_ms")?,
                response_timing_complete: row
                    .get::<_, Option<bool>>("response_timing_complete")?
                    .unwrap_or(false),
            })
        })?
        .collect::<rusqlite::Result<Vec<_>>>()?)
}

fn render_agent_results(
    width: &WidthProfile,
    exchange_id: &str,
    agents: &[SavedAgentResult],
    show_token_usage: bool,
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
            show_token_usage.then_some(&agent.usage),
            agent
                .response_duration_ms
                .filter(|_| agent.response_timing_complete),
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
        NoticeKind::Status(_) | NoticeKind::ImplementationReport(_) => None,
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
    prefixes: Option<&TextPrefixBatch<'_>>,
) -> Result<ProjectedEntry> {
    let prompt_id = BlockId(format!("{exchange_id}:prompt"));
    match &exchange.opening {
        Opening::Prompt { input_id } => {
            if let Some(range) = exchange.opening_body()? {
                let mut body = read_text(connection, &range, DocumentTextRole::Prompt, prefixes)?;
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
    show_token_usage: bool,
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
                    output: summary.response_token_output_count,
                    reasoning: None,
                },
                response_duration_ms: summary.response_duration_ms,
                response_timing_complete: summary.response_timing_complete.unwrap_or(false),
            };
            (summary.exchange_outcome.state(), &closed_measurements)
        }
        DisplaySummary::Open(summary) => (summary.state, &summary.measurements),
    };
    let mut heading =
        settled_exchange_heading(width, id.clone(), state, measurements, show_token_usage)?;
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
    prefixes: Option<&TextPrefixBatch<'_>>,
) -> Result<DocumentTextBody> {
    let byte_end = usize::try_from(range.byte_end)?;
    if let Some(prefixes) = prefixes {
        let bytes = Arc::clone(
            prefixes
                .get(&(range.stream_id, range.byte_end))
                .context("saved text omitted from its batch")?,
        );
        return Ok(DocumentTextBody {
            stream_id: range.stream_id.to_owned(),
            byte_end,
            bytes,
            role,
            access_label: None,
        });
    }
    DocumentTextBody::preview(
        connection,
        Body {
            stream_id: range.stream_id,
            byte_end: Some(byte_end),
        },
        role,
    )
}
