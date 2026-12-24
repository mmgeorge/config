//! Load exchange openings and settled summary records independently of document layout.

use crate::Result;
use crate::activity::{DisplayKind, DisplayOrder};
use crate::notice::{self, Notice};
use crate::timeline::Body;
use crate::{
    exchange_summary::record::CompletedExchangeSummary,
    state_code::{OpeningKind, StateCode},
};
use forge_exchange::{
    ExchangeState,
    task::{TaskKind, TaskStart},
};
use rusqlite::{Connection, Row, params};

const OPENING_COLUMNS: &str = "
    owner.session_id, owner.opened_at_ms, owner.opening_kind, owner.opening_input_id,
           owner.opening_task_kind, owner.opening_task_title, owner.opening_stream_id,
           owner.state, owner.close_diagnostic, owner.opening_question_set_id AS question_set_id,
           owner.opening_answer_count AS answered_count";

const SUMMARY_COLUMNS: &str = "
    saved.exchange_id, saved.exchange_elapsed_ms, saved.opening_text_end_byte,
    saved.opening_access_label, saved.thinking_has_detail, saved.response_stream_id,
    saved.response_text_end_byte, saved.response_at_ms, saved.response_token_output_count,
    saved.response_duration_ms, saved.response_timing_complete, saved.estimated_model_active_ms,
    saved.native_model_active_ms, saved.tool_count, saved.tool_success_count,
    saved.tool_failure_count, saved.tool_denial_count, saved.tool_duration_ms,
    saved.token_input_count, saved.token_cached_input_count, saved.token_output_count,
    saved.credits_used, saved.file_changed_count, saved.file_added_line_count,
    saved.file_deleted_line_count, saved.file_provider_changed_count, saved.edit_file_count,
    saved.edit_added_line_count, saved.edit_deleted_line_count, saved.edit_object_id,
    saved.edit_comparison, saved.file_edits_unavailable_reason, saved.file_edits_diagnostic,
    saved.check_latest_state, saved.check_latest_diagnostic, saved.check_has_detail,
    saved.check_duration_ms, saved.check_run_count, saved.check_definition_count,
    saved.check_definition_passed_count, saved.check_case_count, saved.check_case_passed_count,
    saved.agent_completed_count, saved.agent_failed_count, saved.agent_cancelled_count,
    saved.agent_interrupted_count, saved.agent_elapsed_ms, saved.agent_tool_count,
    saved.agent_tool_success_count, saved.agent_tool_denial_count, saved.agent_tool_duration_ms,
    saved.agent_token_input_count, saved.agent_token_cached_input_count,
    saved.agent_token_output_count, saved.agent_file_changed_count, saved.agent_closed_count,
    saved.agent_incomplete_count, saved.agent_revision, saved.has_plan_edits,
    saved.question_answered_count, saved.question_pending_count, saved.question_withdrawn_count,
    saved.question_moved_count, saved.context_before, saved.context_after, saved.context_compacted";
#[derive(Debug)]
pub enum Opening {
    Prompt { input_id: Option<String> },
    AnsweredQuestions { set_id: String, count: u64 },
    TaskStarted(TaskStart),
    TaskContinuation { reason: String },
}

/// Retain the source identities and ordering of one visible opening.
pub struct OpeningRecord {
    pub session_id: String,
    pub opened_at_ms: i64,
    pub opening: Opening,
    pub opening_stream_id: Option<String>,
    pub has_agents: bool,
    pub failure: Option<String>,
}

/// Pair the exchange opening with the owning row's persisted measurements.
pub struct TimelineExchange {
    pub id: i64,
    pub opening: OpeningRecord,
    pub opening_text_end_byte: Option<u64>,
    pub opening_access_label: Option<String>,
    pub opening_preview: Option<Vec<u8>>,
    pub response_preview: Option<Vec<u8>>,
    pub state: ExchangeState,
    /// Whether the owner recorded closure, including an interrupted exchange without measurements.
    pub closed: bool,
    pub summary: Option<Box<CompletedExchangeSummary>>,
}

impl TimelineExchange {
    /// Order this exchange among the local entries.
    pub fn display_order(&self) -> DisplayOrder {
        DisplayOrder(self.opening.opened_at_ms, DisplayKind::Exchange, self.id)
    }

    /// Pin the opening to its recorded visible text extent.
    pub fn opening_body(&self) -> Result<Option<Body<'_>>> {
        let end = match &self.summary {
            Some(summary) => summary.opening_text_end_byte,
            None => self.opening_text_end_byte,
        };
        body(self.opening.opening_stream_id.as_deref(), end)
    }

    /// Pin the settled response to its recorded visible extent.
    pub fn response_body(&self) -> Result<Option<(Body<'_>, i64)>> {
        let Some(summary) = &self.summary else {
            return Ok(None);
        };
        let body = body(summary.response_stream_id.as_deref(), summary.response_text_end_byte)?;
        match (body, summary.response_at_ms) {
            (Some(body), Some(at_ms)) => Ok(Some((body, at_ms))),
            (None, None) => Ok(None),
            _ => crate::bail!("exchange {} has an incomplete response reference", self.id),
        }
    }

    /// Get the access label associated with the opening.
    pub fn access_label(&self) -> Option<&str> {
        match &self.summary {
            Some(summary) => summary.opening_access_label.as_deref(),
            None => self.opening_access_label.as_deref(),
        }
    }
}

/// Visible exchange settings and its attached notice headers from the same snapshot.
pub struct SavedExchange {
    /// Opening and summary records.
    pub record: TimelineExchange,
    /// Notice headers attached to this exchange.
    pub notices: Vec<Notice>,
}

/// Load the addressed exchange and its notice headers without reading text or details.
pub fn exchange_with_notices(
    connection: &Connection,
    session_id: &str,
    exchange_id: i64,
    inherited_ids: &[i64],
) -> Result<Option<SavedExchange>> {
    let Some(record) = saved_exchange(connection, session_id, exchange_id, inherited_ids)? else {
        return Ok(None);
    };
    Ok(Some(SavedExchange {
        record,
        notices: notice::current_for_exchanges(connection, &[exchange_id])?,
    }))
}

fn body(stream_id: Option<&str>, end: Option<u64>) -> Result<Option<Body<'_>>> {
    match (stream_id, end) {
        (Some(stream_id), Some(end)) => Ok(Some(Body {
            stream_id,
            byte_end: Some(usize::try_from(end)?),
        })),
        (None, None) => Ok(None),
        _ => crate::bail!("incomplete saved text range"),
    }
}

/// Read all settled exchanges visible through the requested session and its lineage.
pub fn collapsed_exchanges(
    connection: &Connection,
    session_id: &str,
    inherited_ids: &[i64],
    preview_bytes: usize,
) -> Result<Vec<TimelineExchange>> {
    collapsed_exchange_window(
        connection,
        session_id,
        inherited_ids,
        preview_bytes,
        None,
        None,
        false,
    )
}

/// Read the latest visible exchanges preceding the merged timeline cursor.
pub fn collapsed_exchange_window(
    connection: &Connection,
    session_id: &str,
    inherited_ids: &[i64],
    preview_bytes: usize,
    before: Option<DisplayOrder>,
    limit: Option<usize>,
    has_fork_notice: bool,
) -> Result<Vec<TimelineExchange>> {
    let seek = before.map_or("", |cursor| match DisplayKind::Exchange.cmp(&cursor.1) {
        std::cmp::Ordering::Less => "AND owner.opened_at_ms <= :before_time",
        std::cmp::Ordering::Equal => {
            "AND (owner.opened_at_ms, owner.id) < (:before_time, :before_id)"
        }
        std::cmp::Ordering::Greater => "AND owner.opened_at_ms < :before_time",
    });
    let limit_clause = if limit.is_some() { "LIMIT :limit" } else { "" };
    let local = format!(
        "owner.session_id = :session AND owner.history_disposition = 0 AND owner.retracted_at_ms IS NULL {seek}"
    );
    let columns = exchange_columns(Some(":preview"));
    let sql = if inherited_ids.is_empty() {
        format!(
            "SELECT {columns} FROM exchange AS owner
            LEFT JOIN exchange_summary AS saved ON saved.exchange_id = owner.id
            WHERE {local}
            ORDER BY owner.opened_at_ms DESC, owner.id DESC {limit_clause}"
        )
    } else if has_fork_notice {
        // Both streams are bounded before sorting by their position relative to the marker.
        format!(
            "WITH local AS (
                SELECT owner.id, owner.opened_at_ms FROM exchange AS owner WHERE {local}
                ORDER BY owner.opened_at_ms DESC, owner.id DESC {limit_clause}
             ), visible AS (
                SELECT id, opened_at_ms, 1 AS is_local FROM local
                UNION ALL
                SELECT owner.id, owner.opened_at_ms, 0 AS is_local FROM exchange AS owner
                    WHERE owner.id IN (SELECT value FROM json_each(:inherited))
                ORDER BY is_local DESC, opened_at_ms DESC, id DESC {limit_clause}
             )
             SELECT {columns} FROM visible JOIN exchange AS owner ON owner.id = visible.id
             LEFT JOIN exchange_summary AS saved ON saved.exchange_id = owner.id
             ORDER BY visible.is_local DESC, owner.opened_at_ms DESC, owner.id DESC"
        )
    } else {
        format!(
            "WITH visible AS (
                SELECT owner.id, owner.opened_at_ms FROM exchange AS owner WHERE {local}
                UNION ALL SELECT owner.id, owner.opened_at_ms FROM exchange AS owner
                    WHERE owner.id IN (SELECT value FROM json_each(:inherited)) {seek}
                ORDER BY opened_at_ms DESC, id DESC {limit_clause}
            )
            SELECT {columns} FROM visible JOIN exchange AS owner ON owner.id = visible.id
            LEFT JOIN exchange_summary AS saved ON saved.exchange_id = owner.id
            ORDER BY owner.opened_at_ms DESC, owner.id DESC"
        )
    };
    let inherited_json = serde_json::to_string(inherited_ids)?;
    let mut statement = connection.prepare_cached(&sql)?;
    let session_parameter = statement.parameter_index(":session")?.unwrap();
    let preview_parameter = statement.parameter_index(":preview")?.unwrap();
    statement.raw_bind_parameter(session_parameter, session_id)?;
    statement.raw_bind_parameter(preview_parameter, preview_bytes)?;
    if let Some(index) = statement.parameter_index(":inherited")? {
        statement.raw_bind_parameter(index, inherited_json)?;
    }
    if let Some(before) = before {
        let time_parameter = statement.parameter_index(":before_time")?.unwrap();
        statement.raw_bind_parameter(time_parameter, before.0)?;
        if let Some(index) = statement.parameter_index(":before_id")? {
            statement.raw_bind_parameter(index, before.2)?;
        }
    }
    if let Some(limit) = limit {
        let limit_parameter = statement.parameter_index(":limit")?.unwrap();
        statement.raw_bind_parameter(limit_parameter, limit)?;
    }
    let mut rows = statement.raw_query();
    let mut exchanges = Vec::new();
    while let Some(row) = rows.next()? {
        exchanges.push(read_exchange(row)?);
    }

    exchanges.reverse();
    Ok(exchanges)
}

/// Read only the visible local or inherited exchange named by this target.
pub fn saved_exchange(
    connection: &Connection,
    session_id: &str,
    exchange_id: i64,
    inherited_ids: &[i64],
) -> Result<Option<TimelineExchange>> {
    let columns = exchange_columns(None);
    let sql = format!(
        "SELECT {columns} FROM exchange AS owner
         LEFT JOIN exchange_summary AS saved ON saved.exchange_id = owner.id
         WHERE owner.id = ?1 AND ((owner.session_id = ?2 AND owner.history_disposition = 0
                                    AND owner.retracted_at_ms IS NULL) OR ?3)"
    );
    let mut statement = connection.prepare_cached(&sql)?;
    let mut rows = statement.query(params![
        exchange_id,
        session_id,
        inherited_ids.contains(&exchange_id)
    ])?;
    let Some(row) = rows.next()? else {
        return Ok(None);
    };
    Ok(Some(read_exchange(row)?))
}

fn exchange_columns(preview_bytes: Option<&str>) -> String {
    let prefixes = match preview_bytes {
        Some(preview_bytes) => format!(
            "substr(CAST(owner.opening_text AS BLOB), 1,
                    min({preview_bytes}, coalesce(saved.opening_text_end_byte, owner.opening_text_end_byte))) AS opening_preview,
             substr(CAST(saved.response_text AS BLOB), 1,
                    min({preview_bytes}, saved.response_text_end_byte)) AS response_preview",
        ),
        None => "NULL AS opening_preview, NULL AS response_preview".to_owned(),
    };
    format!(
        "{OPENING_COLUMNS}, {SUMMARY_COLUMNS}, owner.id,
         owner.state AS exchange_outcome, owner.closed_at_ms IS NOT NULL AS closed,
         owner.closed_at_ms IS NOT NULL AND owner.state IN (3, 4, 5, 7) AS committed,
         owner.baseline_checkpoint_id AS file_checkpoint_before_id,
         owner.closing_checkpoint_id AS file_checkpoint_after_id,
         owner.opening_text_end_byte AS admitted_text_end_byte,
         owner.opening_access_label AS admitted_access_label,
         coalesce(owner.close_cause = 'stopped', 0) AS stopped,
         {prefixes}"
    )
}

fn read_exchange(row: &Row<'_>) -> Result<TimelineExchange> {
    let StateCode(state): StateCode<ExchangeState> = row.get("state")?;
    let committed = row.get::<_, bool>("committed")?;
    let summary = if committed && row.get::<_, Option<i64>>("exchange_id")?.is_some() {
        Some(Box::new(CompletedExchangeSummary::read_heading(row, None)?))
    } else {
        None
    };
    let opening = OpeningRecord {
        session_id: row.get("session_id")?,
        opened_at_ms: row.get("opened_at_ms")?,
        opening: read_opening(row)?,
        opening_stream_id: row.get("opening_stream_id")?,
        has_agents: summary
            .as_ref()
            .is_some_and(|summary| summary.agent_totals.agent_completed_count.is_some()),
        failure: if state == ExchangeState::Failed {
            row.get("close_diagnostic")?
        } else {
            None
        },
    };
    Ok(TimelineExchange {
        id: row.get("id")?,
        opening,
        opening_text_end_byte: row.get("admitted_text_end_byte")?,
        opening_access_label: row.get("admitted_access_label")?,
        opening_preview: row.get("opening_preview")?,
        response_preview: row.get("response_preview")?,
        state: if committed && summary.is_some() {
            state
        } else if row.get("stopped")? {
            ExchangeState::Cancelled
        } else {
            ExchangeState::Interrupted
        },
        closed: row.get("closed")?,
        summary,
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
