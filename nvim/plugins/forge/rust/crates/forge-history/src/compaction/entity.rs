//! Persist one native compaction under its admitted owner.

use crate::Result;
use crate::ensure;
use forge_exchange::timeline::compaction::{compaction_context_tokens, compaction_detail};
use forge_provider_api::{Compaction, CompactionState, ProviderErrorKind, ProviderPhase};
use rusqlite::{Connection, OptionalExtension, Row, params};

use super::super::{
    activity::StreamRange,
    identity::{read_optional_id, row_id},
    state_code::StateCode,
};
use super::CompactionConflictError;
use super::Scope;
use sha2::{Digest, Sha256};

/// Address one saved compaction without reading its content.
pub(super) struct Retained {
    pub(super) id: i64,
    pub(super) item_id: String,
    pub(super) exchange_id: Option<String>,
    pub(super) turn_id: Option<String>,
    pub(super) display_at_ms: i64,
    pub(super) compaction: Compaction,
    pub(super) summary: Option<StreamRange>,
}

/// Select the columns required to reconstruct an addressed compaction.
pub(super) const COLUMNS: &str = "item_id, exchange_id, turn_id, display_at_ms,
    provider_operation_id, provider_thread_id, state, manual, started_at_ms,
    completed_at_ms, result_json, summary_stream_id, summary_end_byte, id";

/// Load the row by the provider operation identity.
pub(super) fn get(
    connection: &Connection,
    session_id: &str,
    thread_id: &str,
    operation_id: &str,
) -> Result<Option<Retained>> {
    let sql = format!(
        "SELECT {COLUMNS} FROM compaction WHERE session_id = ?1
         AND provider_thread_id = ?2 AND provider_operation_id = ?3"
    );
    Ok(connection
        .prepare_cached(&sql)?
        .query_row(params![session_id, thread_id, operation_id], decode)
        .optional()?)
}

/// Decode lifecycle evidence independently of the generated summary.
pub(super) fn decode(row: &Row<'_>) -> rusqlite::Result<Retained> {
    let result = serde_json::from_str(&row.get::<_, String>(10)?).map_err(|error| {
        rusqlite::Error::FromSqlConversionFailure(10, rusqlite::types::Type::Text, Box::new(error))
    })?;
    let summary = row
        .get::<_, Option<String>>(11)?
        .map(|stream_id| {
            Ok::<_, rusqlite::Error>(StreamRange {
                stream_id,
                end_byte: row.get(12)?,
            })
        })
        .transpose()?;
    Ok(Retained {
        id: row.get(13)?,
        item_id: row.get(0)?,
        exchange_id: read_optional_id(row, 1)?,
        turn_id: read_optional_id(row, 2)?,
        display_at_ms: row.get(3)?,
        compaction: Compaction {
            id: row.get(4)?,
            thread_id: row.get(5)?,
            state: row.get::<_, StateCode<CompactionState>>(6)?.0,
            manual: row.get(7)?,
            started_at_ms: row.get(8)?,
            completed_at_ms: row.get(9)?,
            result,
        },
        summary,
    })
}

/// Open the immutable owner association and initial timeline position.
pub(super) fn open(
    connection: &Connection,
    scope: Scope<'_>,
    item_id: &str,
    compaction: &Compaction,
    event_at_ms: i64,
    turn_restarted: bool,
) -> Result<i64> {
    validate(connection, compaction)?;
    let facts = CompactionColumns::encode(scope, item_id, None, compaction)?;
    let (tokens_before, tokens_after) = facts.context_tokens.unzip();
    let changed = connection.execute(
        "INSERT INTO compaction (session_id, exchange_id, turn_id, item_id,
            provider_thread_id, provider_operation_id, display_at_ms, observed_at_ms,
            started_at_ms, completed_at_ms, state, manual, turn_restarted, result_json, visible,
            context_tokens_before, context_tokens_after, provider_explanation,
            detail_stream_id, detail_end_byte, summary_stream_id, summary_end_byte, detail_text, summary_text)
         VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?7, ?8, ?9, ?10, ?11, ?12, ?13, ?14,
                 ?15, ?16, ?17, ?18, ?19, ?20, ?21, ?22, ?23)
         ON CONFLICT(session_id, provider_thread_id, provider_operation_id) DO NOTHING",
        params![
            scope.session_id,
            scope.exchange_id.map(row_id).transpose()?,
            scope.turn_id.map(row_id).transpose()?,
            item_id,
            compaction.thread_id,
            compaction.id,
            event_at_ms,
            compaction.started_at_ms,
            compaction.completed_at_ms,
            StateCode(compaction.state),
            compaction.manual,
            turn_restarted,
            facts.result_json,
            facts.visible,
            tokens_before,
            tokens_after,
            facts.provider_explanation,
            facts.detail.as_ref().map(|body| &body.0.stream_id),
            facts.detail.as_ref().map(|body| body.0.end_byte),
            facts.summary.as_ref().map(|body| &body.0.stream_id),
            facts.summary.as_ref().map(|body| body.0.end_byte),
            facts.detail.as_ref().map(|body| &body.1),
            facts.summary.as_ref().map(|body| &body.1),
        ],
    )?;
    ensure!(changed == 1, CompactionConflictError);
    Ok(connection.last_insert_rowid())
}

/// Update the addressed row using the exact lifecycle predecessor supplied by its owner.
pub(super) fn update(
    connection: &Connection,
    scope: Scope<'_>,
    previous: &Compaction,
    compaction: &Compaction,
    event_at_ms: i64,
    turn_restarted: bool,
) -> Result<()> {
    validate(connection, compaction)?;
    ensure!(
        previous.thread_id == compaction.thread_id && previous.id == compaction.id,
        "compaction changed its native identity"
    );
    if previous == compaction && !turn_restarted {
        return Ok(());
    }
    let stream_key = format!("{}:{}", compaction.thread_id, compaction.id);
    let facts = CompactionColumns::encode(scope, &stream_key, Some(previous), compaction)?;
    let (tokens_before, tokens_after) = facts.context_tokens.unzip();
    let changed = connection.execute(
        "UPDATE compaction SET observed_at_ms = MAX(observed_at_ms, ?5), started_at_ms = ?6,
            completed_at_ms = ?7, state = ?8, manual = ?9, turn_restarted = MAX(turn_restarted, ?10),
            result_json = ?11, visible = ?12, context_tokens_before = ?13, context_tokens_after = ?14,
            provider_explanation = ?15, detail_stream_id = ?16, detail_end_byte = ?17,
            summary_stream_id = COALESCE(summary_stream_id, ?18),
            summary_end_byte = COALESCE(summary_end_byte, ?19), detail_text = ?23,
            summary_text = COALESCE(summary_text, ?24)
         WHERE session_id = ?1 AND exchange_id IS ?2 AND provider_thread_id = ?3
           AND provider_operation_id = ?4 AND state = ?20
           AND started_at_ms IS ?21 AND completed_at_ms IS ?22",
        params![
            scope.session_id, scope.exchange_id.map(row_id).transpose()?, compaction.thread_id,
            compaction.id, event_at_ms, compaction.started_at_ms, compaction.completed_at_ms,
            StateCode(compaction.state), compaction.manual, turn_restarted, facts.result_json,
            facts.visible, tokens_before, tokens_after, facts.provider_explanation,
            facts.detail.as_ref().map(|body| &body.0.stream_id),
            facts.detail.as_ref().map(|body| body.0.end_byte),
            facts.summary.as_ref().map(|body| &body.0.stream_id),
            facts.summary.as_ref().map(|body| body.0.end_byte),
            StateCode(previous.state), previous.started_at_ms, previous.completed_at_ms,
            facts.detail.as_ref().map(|body| &body.1),
            facts.summary.as_ref().map(|body| &body.1),
        ],
    )?;
    ensure!(
        changed == 1,
        "compaction changed its original owner or lifecycle"
    );
    Ok(())
}

struct CompactionColumns {
    result_json: String,
    visible: bool,
    context_tokens: Option<(u64, u64)>,
    provider_explanation: Option<String>,
    detail: Option<(StreamRange, String)>,
    summary: Option<(StreamRange, String)>,
}

impl CompactionColumns {
    fn encode(
        scope: Scope<'_>,
        stream_key: &str,
        previous: Option<&Compaction>,
        compaction: &Compaction,
    ) -> Result<Self> {
        let mut result = compaction.result.clone();
        let summary = result.summary_content.take();
        let summary = if previous
            .and_then(|previous| previous.result.summary_content.as_ref())
            .is_none()
        {
            retain_text(scope.session_id, stream_key, "summary", summary)
        } else {
            None
        };
        Ok(Self {
            result_json: serde_json::to_string(&result)?,
            visible: scope.exchange_id.is_none()
                || compaction.state != CompactionState::Unconfirmed
                || !result.error.is_some_and(|error| {
                    error.kind() == ProviderErrorKind::Cancelled
                        && error.phase() == ProviderPhase::Interruption
                }),
            context_tokens: compaction_context_tokens(compaction),
            provider_explanation: result
                .provider_explanation
                .as_ref()
                .map(ToString::to_string),
            detail: retain_text(
                scope.session_id,
                stream_key,
                "detail",
                compaction_detail(compaction),
            ),
            summary,
        })
    }
}

fn retain_text(
    session_id: &str,
    item_id: &str,
    role: &str,
    text: Option<String>,
) -> Option<(StreamRange, String)> {
    let text = text?;
    let stream_id = format!(
        "compaction-{role}:{session_id}:{item_id}:{}",
        hex::encode(Sha256::digest(text.as_bytes())),
    );
    Some((
        StreamRange {
            stream_id,
            end_byte: text.len(),
        },
        text,
    ))
}

fn validate(connection: &Connection, compaction: &Compaction) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "compaction evidence requires a transaction"
    );
    ensure!(
        !compaction.id.trim().is_empty() && !compaction.thread_id.trim().is_empty(),
        "compaction has no native identity"
    );
    Ok(())
}
