//! Persist the selected input before handing a turn to the provider.

use crate::error::Result;
use forge_history::exchange::start::{TurnInput, allocate_turn};
#[cfg(test)]
use forge_provider_api::InvocationScope;
use forge_provider_api::{ExchangeId, TurnId};
#[cfg(test)]
use rusqlite::Connection;
use rusqlite::TransactionBehavior;

use super::{DeferredSteerRow, HistoryStore, writer::HistoryWriter};

impl HistoryStore {
    /// Allocate the initial turn ID in an immediate transaction before starting native work.
    pub(crate) fn record_provider_turn(
        &mut self,
        exchange_id: &ExchangeId,
        provider: &str,
        reasoning_effort: Option<&str>,
        requested_at_ms: i64,
        input: &TurnInput,
    ) -> Result<TurnId> {
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let turn_id = allocate_turn(
            &transaction,
            exchange_id,
            provider,
            reasoning_effort,
            requested_at_ms,
            input,
        )?;
        transaction.commit()?;
        Ok(turn_id)
    }

    /// Allocate a continuation's turn ID through the session writer.
    pub(crate) fn record_provider_follow_up(
        root: &std::path::Path,
        exchange_id: &ExchangeId,
        provider: &str,
        reasoning_effort: Option<&str>,
        requested_at_ms: i64,
        input: &TurnInput,
    ) -> Result<TurnId> {
        HistoryWriter::for_root(root)?
            .commit(|transaction| {
                allocate_turn(
                    transaction,
                    exchange_id,
                    provider,
                    reasoning_effort,
                    requested_at_ms,
                    input,
                )
            })
            .map_err(crate::HarnessError::from)
    }

    /// Queue the new turn's steering and compaction evidence for settlement.
    pub(crate) fn stage_started_turn(
        &mut self,
        exchange_id: &str,
        started_at_ms: i64,
        steers: impl IntoIterator<Item = DeferredSteerRow>,
    ) {
        let pending = self
            .pending_settlements
            .entry(exchange_id.to_owned())
            .or_default();
        pending.steers.extend(steers);
        pending.restarted_compaction_at = Some(started_at_ms);
    }
}

/// Seed the exact turn described by a fixture's scope.
#[cfg(test)]
pub(in crate::history) fn seed_turn_request(
    connection: &Connection,
    scope: &InvocationScope,
    now: i64,
) -> Result<()> {
    use crate::session::provider::ThreadScope;
    let thread = scope.thread();
    let turn = super::turn::TurnKey {
        session_id: thread.session_id().as_str(),
        exchange_id: scope.exchange_id.as_str(),
        turn_id: scope.turn_id.as_str(),
    };
    super::turn::fixture::admit(connection, turn, now)
}

/// Allocate a fixture's ordinary provider turn and preserve its authored input.
#[cfg(test)]
pub(in crate::history) fn allocate_fixture_turn(
    connection: &Connection,
    exchange: &crate::session::Exchange,
    now_ms: i64,
) -> Result<InvocationScope> {
    let thread = crate::session::provider::ThreadIdentity::new(
        exchange.session_id.clone().into(),
        forge_provider_api::agent::AgentId::new(exchange.agent_id.clone())?,
    )?;
    let exchange_id = ExchangeId::from(exchange.id.clone());
    let input = TurnInput::default();
    let turn_id = allocate_turn(connection, &exchange_id, "mock", None, now_ms, &input)?;
    Ok(InvocationScope {
        thread_id: thread.into(),
        exchange_id,
        turn_id,
    })
}
