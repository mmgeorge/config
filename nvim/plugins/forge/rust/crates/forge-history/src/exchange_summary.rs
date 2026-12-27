//! Save the collapsed timeline heading and refresh it after late results.
use crate::{Context, Result, ensure};
use crate::{checkpoint::EditsSummary, exchange::ExchangeKey, identity::row_id};
use forge_exchange::{
    Exchange, ExchangeOutcome, checks::heading::CheckRunHeading,
    question::QuestionCounts,
};
use rusqlite::{Connection, OptionalExtension, params};

pub mod record;
use record::CompletedExchangeSummary;

const TERMINAL: &str = "owner.closed_at_ms IS NOT NULL AND owner.state IN (3, 4, 5, 7)";

/// Save the live exchange's measurements in the transaction that closes it.
pub fn write_closed(
    connection: &Connection,
    exchange: &Exchange,
    outcome: ExchangeOutcome,
    questions: Option<QuestionCounts>,
    edits: Option<EditsSummary>,
) -> Result<()> {
    let id = row_id(&exchange.id)?;
    let mut summary = CompletedExchangeSummary::new(id, outcome);
    summary.measure(exchange)?;
    summary.count_questions(connection, questions)?;
    summary.record_edits(exchange, edits)?;
    summary.record_model_usage(exchange);
    summary.record_messages(exchange)?;
    let headings = exchange
        .checks()
        .map(CheckRunHeading::capture)
        .collect::<Vec<_>>();
    summary.record_checks(&headings);
    summary.write_row(connection)
}

/// Update a settled heading after a late check or file change in the caller's transaction.
pub fn refresh_closed(connection: &Connection, key: ExchangeKey<'_>) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "summary refresh requires a transaction"
    );
    let Some(mut summary) = saved(connection, key.session_id, row_id(key.exchange_id)?)? else {
        return Ok(());
    };
    let exchange = crate::exchange::load(connection, key.exchange_id, None, false)?
        .context("cannot read measurements for a settled exchange")?;
    summary.measure(&exchange)?;
    summary.has_plan_edits |= forge_exchange::change::has_authoring_changes(&exchange);
    summary.thinking_has_detail = has_thought_detail(
        connection,
        summary.exchange_id,
        summary.response_stream_id.as_deref(),
    )?;
    summary.record_checks(&saved_checks(connection, summary.exchange_id)?);
    summary.write_row(connection)
}

/// Check whether the exchange has a terminal summary in this session.
pub fn has_exchange_summary(
    connection: &Connection,
    session_id: &str,
    exchange_id: &str,
) -> Result<bool> {
    let sql = format!(
            "SELECT EXISTS (
                SELECT 1 FROM exchange AS owner JOIN exchange_summary AS saved ON saved.exchange_id = owner.id
                WHERE owner.session_id = ?1 AND owner.id = ?2 AND {TERMINAL}
            )",
        );
    let mut statement = connection.prepare_cached(&sql)?;
    Ok(statement.query_row(params![session_id, row_id(exchange_id)?], |row| row.get(0))?)
}

/// Load the settled measurements at an exact session and exchange identity.
pub fn saved(
    connection: &Connection,
    session_id: &str,
    id: i64,
) -> Result<Option<CompletedExchangeSummary>> {
    let saved = connection
        .query_row(
            "SELECT saved.*, owner.state AS exchange_outcome,
                owner.baseline_checkpoint_id AS file_checkpoint_before_id,
                owner.closing_checkpoint_id AS file_checkpoint_after_id
         FROM exchange_summary AS saved
             JOIN exchange AS owner ON owner.id = saved.exchange_id
             WHERE owner.session_id = ?1 AND owner.id = ?2 AND owner.closed_at_ms IS NOT NULL
               AND owner.state IN (3, 4, 5, 7)",
            params![session_id, id],
            CompletedExchangeSummary::read,
        )
        .optional()?;

    Ok(saved)
}

/// Determine whether the exchange has a saved Thought body.
fn has_thought_detail(
    connection: &Connection,
    exchange_id: i64,
    selected_response: Option<&str>,
) -> Result<bool> {
    Ok(connection.query_row(
        "WITH root_turns AS (SELECT id FROM turn WHERE exchange_id = ?1 AND agent_id IS NULL)
         SELECT EXISTS(SELECT 1 FROM tool_call WHERE exchange_id = ?1 AND turn_id IN root_turns)
              OR EXISTS(SELECT 1 FROM instruction_read WHERE exchange_id = ?1 AND turn_id IN root_turns)
              OR EXISTS(SELECT 1 FROM exchange_text WHERE exchange_id = ?1 AND kind IS NOT NULL
                        AND turn_id IN root_turns AND text_end_byte > 0 AND stream_id IS NOT ?2)
              OR EXISTS(SELECT 1 FROM steer WHERE exchange_id = ?1 AND turn_id IN root_turns)
              OR EXISTS(SELECT 1 FROM compaction WHERE exchange_id = ?1 AND visible = 1 AND state <> 0
                        AND (turn_id IS NULL OR turn_id IN root_turns))",
        params![exchange_id, selected_response],
        |row| row.get(0),
    )?)
}

fn saved_checks(connection: &Connection, exchange_id: i64) -> Result<Vec<CheckRunHeading>> {
    let mut statement = connection.prepare_cached(
        "SELECT result_facts_json FROM \"check\"
         WHERE exchange_id = ?1 AND result_facts_json IS NOT NULL
         ORDER BY admitted_at_ms, id",
    )?;
    let mut rows = statement.query([exchange_id])?;
    let mut headings = Vec::new();
    while let Some(row) = rows.next()? {
        headings.push(forge_protocol::codec::from_str(&row.get::<_, String>(0)?)?);
    }
    Ok(headings)
}
