//! Load exchange openings and settled summary records independently of document layout.

use crate::Result;
use crate::ensure;
use crate::{
    exchange_summary::record::CompletedExchangeSummary,
    state_code::{OpeningKind, StateCode},
};
use forge_exchange::{
    ExchangeState,
    task::{TaskKind, TaskStart},
};
use forge_provider_api::{ServiceTier, usage::TokenUsage};
use rusqlite::{Connection, Row, params};

const OPENING_COLUMNS: &str = "
    owner.session_id, owner.opened_at_ms, owner.opening_kind, owner.opening_input_id,
           owner.opening_task_kind, owner.opening_task_title, owner.opening_stream_id,
           owner.state, owner.close_diagnostic, question.question_set_id,
           CASE WHEN question.id IS NOT NULL THEN (
               SELECT count(DISTINCT answer.question_id)
               FROM question_message AS answer
               WHERE answer.exchange_id = owner.id AND answer.kind = 2
           ) END AS answered_count";
/// Find finished children for active exchanges and summaries without outcome counts.
const HAS_FINISHED_CHILD: &str = "EXISTS(SELECT 1 FROM exchange AS child
                  WHERE child.assigning_exchange_id = owner.id
                    AND child.history_disposition = 0 AND child.retracted_at_ms IS NULL
                    AND child.state IN (3, 4, 5, 6))";
pub(super) const VISIBLE_OPENINGS: &str = "
    LEFT JOIN question ON question.id = owner.opening_question_id
    WHERE owner.session_id = ?1 AND owner.history_disposition = 0
      AND owner.retracted_at_ms IS NULL";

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
pub struct ClosedExchange {
    pub opening: OpeningRecord,
    pub summary: Box<CompletedExchangeSummary>,
}

/// Validate an open summary against its session and current lifecycle state.
pub fn visible_opening(
    connection: &Connection,
    session_id: &str,
    exchange_id: i64,
    summary_id: i64,
    summary_state: ExchangeState,
) -> Result<Option<OpeningRecord>> {
    let sql = format!(
        "SELECT {OPENING_COLUMNS}, {HAS_FINISHED_CHILD} AS has_agents
         FROM exchange AS owner {VISIBLE_OPENINGS}
         AND owner.id = ?2 AND owner.closed_at_ms IS NULL"
    );
    let mut statement = connection.prepare_cached(&sql)?;
    let mut rows = statement.query(params![session_id, exchange_id])?;
    let Some(row) = rows.next()? else {
        return Ok(None);
    };
    let StateCode(state): StateCode<ExchangeState> = row.get("state")?;
    ensure!(
        summary_id == exchange_id && summary_state == state,
        "open exchange summary differs from its owning row"
    );
    Ok(Some(OpeningRecord {
        session_id: session_id.to_owned(),
        opened_at_ms: row.get("opened_at_ms")?,
        opening: read_opening(row)?,
        opening_stream_id: row.get("opening_stream_id")?,
        has_agents: row.get("has_agents")?,
        failure: None,
    }))
}

/// Read all settled exchanges visible through the requested session and its lineage.
pub fn collapsed_exchanges(
    connection: &Connection,
    session_id: &str,
    inherited_ids: &[i64],
) -> Result<Vec<ClosedExchange>> {
    let sql = format!(
        "WITH visible(id) AS (
             SELECT id FROM exchange
             WHERE session_id = ?1 AND history_disposition = 0 AND retracted_at_ms IS NULL
             UNION ALL
             SELECT value FROM json_each(?2)
         )
         SELECT {columns}
         FROM visible JOIN exchange AS owner ON owner.id = visible.id
         JOIN exchange_summary AS saved ON saved.exchange_id = owner.id
         LEFT JOIN question ON question.id = owner.opening_question_id",
        columns = closed_columns(),
    );
    let inherited_json = serde_json::to_string(inherited_ids)?;
    let mut statement = connection.prepare_cached(&sql)?;
    let mut rows = statement.query(params![session_id, inherited_json])?;
    let mut exchanges = Vec::new();
    while let Some(row) = rows.next()? {
        exchanges.push(read_exchange(row)?);
    }

    Ok(exchanges)
}

/// Read only the visible local or inherited exchange named by this target.
pub fn saved_exchange(
    connection: &Connection,
    session_id: &str,
    exchange_id: i64,
    inherited_ids: &[i64],
) -> Result<Option<ClosedExchange>> {
    let inherited = inherited_ids.contains(&exchange_id);
    let columns = closed_columns();
    let sql = if inherited {
        format!(
            "SELECT {columns} FROM exchange AS owner
             JOIN exchange_summary AS saved ON saved.exchange_id = owner.id
             LEFT JOIN question ON question.id = owner.opening_question_id
             WHERE owner.id = ?1"
        )
    } else {
        format!(
            "SELECT {columns} FROM exchange AS owner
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
    Ok(Some(read_exchange(row)?))
}

/// Skip the child lookup when the parent recorded outcomes, even if every child failed.
fn closed_columns() -> String {
    format!(
        "{OPENING_COLUMNS},
         CASE WHEN saved.agent_completed_count IS NOT NULL THEN 1
              ELSE {HAS_FINISHED_CHILD} END AS has_agents,
         saved.*, owner.state AS exchange_outcome,
         owner.baseline_checkpoint_id AS file_checkpoint_before_id,
         owner.closing_checkpoint_id AS file_checkpoint_after_id"
    )
}

fn read_exchange(row: &Row<'_>) -> Result<ClosedExchange> {
    let summary = CompletedExchangeSummary::read(row)?;
    let StateCode(state): StateCode<ExchangeState> = row.get("state")?;
    ensure!(
        state == summary.exchange_outcome.state(),
        "exchange {} and its saved outcome disagree",
        summary.exchange_id
    );
    Ok(ClosedExchange {
        opening: OpeningRecord {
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
        },
        summary: Box::new(summary),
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

#[derive(Debug, serde::Serialize)]
pub struct SavedAgentResult {
    pub exchange_id: i64,
    pub session_id: String,
    pub name: String,
    pub profile: String,
    pub model_id: String,
    pub service_tier: ServiceTier,
    pub state: ExchangeState,
    pub diagnostic: Option<String>,
    pub elapsed_ms: Option<u64>,
    pub provider_changed_file_count: Option<u64>,
    pub tool_count: u64,
    pub tool_success_count: u64,
    pub tool_denial_count: u64,
    pub tool_duration_ms: Option<u64>,
    pub usage: TokenUsage,
    pub output_tokens: Option<u64>,
    pub estimated_model_active_ms: u64,
}

pub fn saved_agents(connection: &Connection, exchange_id: i64) -> Result<Vec<SavedAgentResult>> {
    let mut statement = connection.prepare_cached(
        "WITH ranked AS (
             SELECT child.id, child.session_id, child.state, child.close_diagnostic,
                    row_number() OVER (
                        PARTITION BY child.session_id
                        ORDER BY child.opened_at_ms DESC, child.id DESC
                    ) AS run_rank
             FROM exchange AS child
             WHERE child.assigning_exchange_id = ?1 AND child.history_disposition = 0
               AND child.retracted_at_ms IS NULL
         )
         SELECT child.id, child.session_id, child.state, child.close_diagnostic, session.name, subagent.profile,
                subagent.model_id, subagent.service_tier, saved.exchange_elapsed_ms,
                saved.file_provider_changed_count, saved.tool_count, saved.tool_success_count,
                saved.tool_denial_count, saved.tool_duration_ms, saved.token_input_count,
                saved.token_cached_input_count, saved.response_token_output_count,
                saved.token_output_count, saved.estimated_model_active_ms
         FROM ranked AS child JOIN session ON session.id = child.session_id
         JOIN subagent ON subagent.session_id = child.session_id
         LEFT JOIN exchange_summary AS saved ON saved.exchange_id = child.id
         WHERE child.run_rank = 1
         ORDER BY session.created_at_ms, session.id",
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
                diagnostic: row.get("close_diagnostic")?,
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
                estimated_model_active_ms: row
                    .get::<_, Option<u64>>("estimated_model_active_ms")?
                    .unwrap_or_default(),
            })
        })?
        .collect::<rusqlite::Result<Vec<_>>>()?)
}
