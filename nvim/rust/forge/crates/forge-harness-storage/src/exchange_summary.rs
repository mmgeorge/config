//! Read and update settled exchange measurements inside the owner's snapshot.
use crate::identity::row_id;
use anyhow::{Context, Result};
use forge_exchange::{Exchange, TerminalTurn, ToolCounter, tool_duration::ToolInterval};
use rusqlite::{Connection, OptionalExtension, params};

pub mod record;
const TERMINAL: &str = "owner.state IN (3, 4, 5, 6)";

/// Test if the addressed session owns a terminal summary.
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

/// Read the persisted section flags from the records that own the detail.
pub fn apply_sections(
    connection: &Connection,
    summary: &mut record::CompletedExchangeSummary,
) -> Result<()> {
    summary.thinking_has_detail = has_thought_detail(
        connection,
        summary.exchange_id,
        summary.response_stream_id.as_deref(),
    )?;
    summary.timeline_has_notices = connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM notice WHERE exchange_id = ?1 AND retired_at_ms IS NULL
                       AND kind NOT BETWEEN 18 AND 21)",
        [summary.exchange_id],
        |row| row.get(0),
    )?;

    Ok(())
}

/// Determine whether the exchange has a saved Thought body.
pub fn has_thought_detail(
    connection: &Connection,
    exchange_id: i64,
    selected_response: Option<&str>,
) -> Result<bool> {
    Ok(connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM tool_call WHERE exchange_id = ?1)
              OR EXISTS(SELECT 1 FROM skill_read WHERE exchange_id = ?1)
              OR EXISTS(SELECT 1 FROM instruction_read WHERE exchange_id = ?1)
              OR EXISTS(SELECT 1 FROM exchange_text WHERE exchange_id = ?1 AND kind IS NOT NULL
                        AND text_end_byte > 0 AND stream_id IS NOT ?2)
              OR EXISTS(SELECT 1 FROM steer WHERE exchange_id = ?1)
              OR EXISTS(SELECT 1 FROM compaction WHERE exchange_id = ?1 AND visible = 1 AND state <> 0)",
        params![exchange_id, selected_response],
        |row| row.get(0),
    )?)
}

/// Update only the summary measurements amended by a resident terminal receipt.
pub fn update_resident_terminal(
    connection: &Connection,
    exchange: &Exchange,
    terminal: &TerminalTurn,
) -> Result<()> {
    let usage = exchange.metrics.completion_measurements(&terminal.usage);
    let mut measured_turn = exchange
        .turn
        .iter()
        .filter(|turn| turn.completed_normally() && turn.estimated_model_active_ms > 0)
        .peekable();
    let response_tokens = if measured_turn.peek().is_some() {
        let corrected: std::collections::HashMap<_, _> = terminal.usage.breakdowns().collect();
        measured_turn.try_fold(0_u64, |total, turn| {
            let output = if let Some(breakdown) = corrected.get(&turn.provider().scope.turn_id) {
                let (count, incomplete) = breakdown[1];
                u64::try_from(count.filter(|_| !incomplete)?).ok()
            } else {
                turn.usage()?.output
            };
            total.checked_add(output?)
        })
    } else {
        None
    };
    let tool_changed = !terminal.tool_finishes.is_empty();
    let mut tools = exchange.tool_counter;
    let mut duration = exchange.tool_duration_index().clone();
    for finish in &terminal.tool_finishes {
        let tool = exchange
            .tool(&terminal.turn.turn_id, &finish.call.item_id)
            .context("retained tool has no resident owner")?;
        duration.replace(ToolInterval::of(tool), ToolInterval::after_finish(finish));
        tools.replace(
            ToolCounter::contribution(tool),
            ToolCounter {
                total: 1,
                running: 0,
                completed: usize::from(matches!(
                    finish.outcome,
                    forge_provider_api::ToolOutcome::Succeeded
                )),
                failed: usize::from(matches!(
                    finish.outcome,
                    forge_provider_api::ToolOutcome::Failed { .. }
                )),
                denied: usize::from(matches!(
                    finish.outcome,
                    forge_provider_api::ToolOutcome::Denied { .. }
                )),
            },
        );
    }
    let display_at = exchange.completed_at_ms().unwrap_or(exchange.created_at_ms);
    connection.execute(
        "UPDATE exchange_summary SET token_input_count = ?2, token_cached_input_count = ?3,
             token_output_count = ?4, response_duration_ms = ?5,
             tool_count = CASE WHEN ?6 THEN ?7 ELSE tool_count END,
             tool_success_count = CASE WHEN ?6 THEN ?8 ELSE tool_success_count END,
             tool_failure_count = CASE WHEN ?6 THEN ?9 ELSE tool_failure_count END,
             tool_denial_count = CASE WHEN ?6 THEN ?10 ELSE tool_denial_count END,
             tool_duration_ms = CASE WHEN ?6 THEN ?11 ELSE tool_duration_ms END,
             response_token_output_count = CASE WHEN estimated_model_active_ms > 0 THEN ?12 END
         WHERE exchange_id = ?1",
        params![
            row_id(&exchange.id)?,
            usage.tokens.input,
            usage.tokens.cached_input,
            usage.tokens.output,
            usage.response_duration_ms,
            tool_changed,
            i64::try_from(tools.total)?,
            i64::try_from(tools.completed)?,
            i64::try_from(tools.failed)?,
            i64::try_from(tools.denied)?,
            duration.elapsed(exchange.tool_instant(display_at)),
            response_tokens,
        ],
    )?;
    Ok(())
}

/// Load the settled measurements at an exact session and exchange identity.
pub fn saved(
    connection: &Connection,
    session_id: &str,
    id: i64,
) -> Result<Option<record::CompletedExchangeSummary>> {
    let saved = connection
        .query_row(
            "SELECT saved.*, owner.state AS exchange_outcome,
                owner.baseline_checkpoint_id AS file_checkpoint_before_id,
                owner.closing_checkpoint_id AS file_checkpoint_after_id
         FROM exchange_summary AS saved
             JOIN exchange AS owner ON owner.id = saved.exchange_id
             WHERE owner.session_id = ?1 AND owner.id = ?2",
            params![session_id, id],
            record::CompletedExchangeSummary::read,
        )
        .optional()?;

    Ok(saved)
}

/// Check assignment ownership before counting provider paths.
pub fn assigned(connection: &Connection, session_id: &str, exchange_id: i64) -> Result<bool> {
    let assigned: bool = connection.query_row(
        "SELECT assigning_exchange_id IS NOT NULL FROM exchange WHERE id = ?1 AND session_id = ?2",
        params![exchange_id, session_id],
        |row| row.get(0),
    )?;

    Ok(assigned)
}
