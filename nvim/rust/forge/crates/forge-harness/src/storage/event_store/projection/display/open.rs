use super::*;
use crate::storage::ExchangeCloseIntent;

/// Project the newest open exchange from its committed display facts.
pub(in crate::storage::event_store::projection) fn unfinished_preview(
    connection: &Connection,
    session_id: &str,
    width: &WidthProfile,
    heading_display: HeadingDisplay,
    owned: bool,
) -> Result<Option<(DisplayOrder, ProjectedEntry)>> {
    let Some(exchange) = unfinished_exchange(connection, session_id, None, owned)? else {
        return Ok(None);
    };
    Ok(Some((
        exchange.display_order(),
        render_exchange(connection, width, &exchange, heading_display)?,
    )))
}

pub(super) fn unfinished_exchange(
    connection: &Connection,
    session_id: &str,
    exchange_id: Option<i64>,
    recorded: bool,
) -> Result<Option<SavedExchange>> {
    let sql = format!(
        "SELECT owner.id, owner.state,
                owner.opening_text_end_byte, owner.observed_elapsed_ms, owner.opening_access_label,
                (SELECT id FROM checklist WHERE exchange_id = owner.id),
                owner.close_intent_json, coalesce(owner.close_cause = 'stopped', 0)
         FROM exchange AS owner {VISIBLE_OPENINGS}
         AND owner.closed_at_ms IS NULL AND owner.state IN (?2, ?3, ?4)
         AND (?5 IS NULL OR owner.id = ?5)
         ORDER BY owner.opened_at_ms DESC, owner.id DESC LIMIT 1"
    );
    let mut statement = connection.prepare_cached(&sql)?;
    let mut rows = statement.query(params![
        session_id,
        StateCode(ExchangeState::Queued),
        StateCode(ExchangeState::Running),
        StateCode(ExchangeState::Finalizing),
        exchange_id,
    ])?;
    let Some(row) = rows.next()? else {
        return Ok(None);
    };
    let exchange_id = row.get(0)?;
    let StateCode(state) = row.get::<_, StateCode<ExchangeState>>(1)?;
    let (projected_state, elapsed_ms) = if recorded {
        (state, row.get(3)?)
    } else {
        let intent: Option<String> = row.get(6)?;
        let intent = intent.as_deref().map(serde_json::from_str).transpose()?;
        let outcome = ExchangeCloseIntent::detached_outcome(intent, row.get(7)?);
        let elapsed_ms =
            super::super::super::recovery::detached_elapsed_ms(connection, exchange_id)?;
        (outcome.state(), Some(elapsed_ms))
    };
    let response = last_saved_response(connection, exchange_id)?;
    let tools = connection.query_row(
        "SELECT coalesce(sum(outcome = 0), 0), coalesce(sum(outcome = 2), 0), count(*)
         FROM tool_call WHERE exchange_id = ?1",
        [exchange_id],
        |row| {
            Ok((
                row.get::<_, i64>(0)?,
                row.get::<_, i64>(1)?,
                row.get::<_, i64>(2)?,
            ))
        },
    )?;
    let summary = OpenExchangeSummary {
        exchange_id,
        state,
        opening_text_end_byte: row
            .get::<_, Option<i64>>(2)?
            .map(u64::try_from)
            .transpose()?,
        opening_access_label: row.get(4)?,
        thinking_has_detail: super::super::super::exchange_summary::has_thought_detail(
            connection,
            exchange_id,
            response
                .as_ref()
                .map(|response| response.stream_id.as_str()),
        )?,
        response,
        measurements: SettledHeadingMeasurements {
            elapsed_ms,
            tools: ToolTally {
                successful: usize::try_from(tools.0)?,
                denied: usize::try_from(tools.1)?,
                total: usize::try_from(tools.2)?,
            },
            tool_duration_ms: None,
            usage: TokenUsage::default(),
            output_tokens: None,
            estimated_model_active_ms: 0,
            context_before: None,
            context_after: None,
        },
        checklist_id: row.get(5)?,
    };
    let Some(mut exchange) = capture_open_exchange(connection, session_id, exchange_id, summary)?
    else {
        return Ok(None);
    };
    if let DisplaySummary::Open(summary) = &mut exchange.summary {
        summary.state = projected_state;
    }
    Ok(Some(exchange))
}

fn last_saved_response(connection: &Connection, exchange_id: i64) -> Result<Option<SavedResponse>> {
    Ok(connection
        .query_row(
            "SELECT stream_id, text_end_byte, display_at_ms FROM exchange_text
         WHERE exchange_id = ?1 AND kind = 1 AND state = 1 AND text_end_byte > 0
         ORDER BY display_at_ms DESC, id DESC LIMIT 1",
            [exchange_id],
            |row| {
                Ok(SavedResponse {
                    stream_id: row.get(0)?,
                    text_end_byte: row.get(1)?,
                    at_ms: row.get(2)?,
                })
            },
        )
        .optional()?)
}
