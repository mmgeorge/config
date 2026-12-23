use crate::error::{Result, ensure};
use crate::session::{Exchange, TerminalTurn};

use super::SqliteStore;

impl SqliteStore {
    /// Stage terminal turn completion in memory without committing to SQLite.
    ///
    /// Turn completion, usage, messages, tools, and steering rows are flushed in the
    /// single batched settlement transaction when the exchange settles.
    pub(crate) fn stage_terminal_turn_in_memory(
        &mut self,
        exchange: &Exchange,
        terminal: &TerminalTurn,
        pending_message_ids: &[String],
        pending: Option<&super::pending_messages::PendingInbox>,
    ) -> Result<Vec<crate::session::PreparedInput>> {
        ensure!(
            terminal.turn.address.scope.exchange_id.as_str() == exchange.id,
            "terminal evidence belongs to another exchange"
        );
        let result = terminal.turn.completed.result();
        if !matches!(
            result.outcome(),
            forge_exchange::turn::TurnOutcome::Completed { .. }
        ) {
            return Ok(Vec::new());
        }
        let (prepared, rows) = super::event_store::prepare_pending_steering(
            exchange,
            &terminal.turn.address.scope,
            pending,
            pending_message_ids,
            None,
            result.completed_at_ms(),
        )?;
        if !rows.is_empty() {
            self.pending_settlements
                .entry(exchange.id.clone())
                .or_default()
                .steers
                .extend(rows);
        }
        if let Some(inbox) = pending {
            for id in pending_message_ids {
                inbox.remove(id);
            }
        }
        Ok(prepared)
    }
}
