use crate::error::Result;
use forge_harness_storage::projection as persisted;
use forge_provider_api::usage::TokenUsage;
use forge_transcript::heading::{HeadingMeasurements, ToolTally};
use rusqlite::Connection;

use super::{DetachedExchangeSummary, DisplaySummary, SavedExchange, notice, saved_question};

pub(super) fn unfinished_exchanges(
    connection: &Connection,
    session_id: &str,
    exchange_id: Option<i64>,
) -> Result<Vec<SavedExchange>> {
    Ok(persisted::open::unfinished_exchanges(connection, session_id, exchange_id)?
        .into_iter()
        .map(|row| {
            let summary = DetachedExchangeSummary {
                exchange_id: row.exchange_id,
                state: row.state,
                opening_text_end_byte: row.opening_text_end_byte,
                opening_access_label: row.opening_access_label,
                thinking_has_detail: row.thinking_has_detail,
                measurements: HeadingMeasurements {
                    elapsed_ms: row.elapsed_ms,
                    tools: ToolTally {
                        successful: row.tool_success_count,
                        denied: row.tool_denial_count,
                        total: row.tool_count,
                    },
                    tool_duration_ms: None,
                    usage: TokenUsage::default(),
                    output_tokens: None,
                    estimated_model_active_ms: 0,
                    context_before: None,
                    context_after: None,
                },
            };
            SavedExchange::from_opening(
                row.opening,
                DisplaySummary::Detached(Box::new(summary)),
            )
        })
        .collect())
}

pub(super) fn unfinished_exchange(
    connection: &Connection,
    session_id: &str,
    exchange_id: i64,
) -> Result<Option<SavedExchange>> {
    let mut exchanges = unfinished_exchanges(connection, session_id, Some(exchange_id))?;
    let Some(mut exchange) = exchanges.pop() else {
        return Ok(None);
    };
    exchange.notices = notice::current_for_exchanges(connection, &[exchange_id])?;
    exchange.questions = saved_question::list(connection, &[exchange_id])?;
    Ok(Some(exchange))
}
