use super::*;
use crate::storage::ExchangeCloseIntent;
use persisted::open::Observation;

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
    let Some(row) =
        persisted::open::unfinished_exchange(connection, session_id, exchange_id, recorded)?
    else {
        return Ok(None);
    };
    let exchange_id = row.exchange_id;
    let state = row.state;
    let (projected_state, elapsed_ms) = match row.observation {
        Observation::Recorded { elapsed_ms } => (state, elapsed_ms),
        Observation::Detached {
            close_intent: intent,
            stopped,
        } => {
            let intent = intent.as_deref().map(serde_json::from_str).transpose()?;
            let outcome = ExchangeCloseIntent::detached_outcome(intent, stopped);
            let elapsed_ms =
                super::super::super::recovery::detached_elapsed_ms(connection, exchange_id)?;
            (outcome.state(), Some(elapsed_ms))
        }
    };
    let response = persisted::open::last_saved_response(connection, exchange_id)?;
    let tools = persisted::open::tool_counts(connection, exchange_id)?;
    let summary = OpenExchangeSummary {
        exchange_id,
        state,
        opening_text_end_byte: row.opening_text_end_byte,
        opening_access_label: row.opening_access_label,
        thinking_has_detail: super::super::super::exchange_summary::has_thought_detail(
            connection,
            exchange_id,
            response
                .as_ref()
                .map(|response| response.stream_id.as_str()),
        )?,
        response,
        measurements: HeadingMeasurements {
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
