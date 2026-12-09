use anyhow::{Result, ensure};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};

use crate::{
    exchange::{
        ChecklistAttribution, ChecklistSnapshot, ChecklistTracker, Exchange, ExchangeState,
    },
    provider::{ProviderChecklistUpdate, TurnAddress},
    storage::{CommittedChecklist, SqliteStore},
    turn::TurnState,
};

use super::{
    admission::row_id,
    exchange::ExchangeOwner,
    state_code::StateCode,
    turn::{self, TurnOwner, record::Lifecycle},
};

pub(super) mod record;

impl SqliteStore {
    /// Commit a resident checklist revision using its accepted in-memory predecessor.
    pub(in crate::storage) fn save_event_checklist_update(
        &mut self,
        exchange: &Exchange,
        address: &TurnAddress,
        snapshot: &ChecklistSnapshot,
    ) -> Result<()> {
        ensure!(
            address.scope.exchange_id.as_str() == exchange.id
                && exchange
                    .turn_by_address(address)
                    .is_some_and(|turn| turn.state() == TurnState::Running),
            "checklist has no original running turn"
        );
        let exchange_id = row_id(&exchange.id)?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        record::write(
            &transaction,
            exchange_id,
            exchange.checklist.as_ref(),
            snapshot,
        )?;
        let changed = transaction.execute(
            "UPDATE exchange SET observed_elapsed_ms = max(observed_elapsed_ms, ?3)
             WHERE id = ?1 AND session_id = ?2 AND state IN (?4, ?5)",
            params![
                exchange_id,
                exchange.session_id,
                exchange.metrics.observed_elapsed_ms,
                StateCode(ExchangeState::Running),
                StateCode(ExchangeState::Finalizing)
            ],
        )?;
        ensure!(changed == 1, "checklist has no open exchange");
        transaction.commit()?;
        Ok(())
    }

    /// Apply a late checklist to its authenticated running turn without reading transcript bodies.
    pub(in crate::storage) fn save_event_retained_checklist(
        &mut self,
        session_id: &str,
        address: &TurnAddress,
        update: &ProviderChecklistUpdate,
    ) -> Result<Option<CommittedChecklist>> {
        let Ok(turn) = turn::addressed_owner(session_id, address) else {
            return Ok(None);
        };
        let exchange_id = row_id(turn.exchange_id)?;
        let turn_id = row_id(turn.turn_id)?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let Some((StateCode(state), started_at, elapsed_ms)) = transaction
            .query_row(
                "SELECT turn.state, turn.started_at_ms, exchange.observed_elapsed_ms
             FROM turn JOIN exchange ON exchange.id = turn.exchange_id
             WHERE turn.id = ?1 AND exchange.id = ?2 AND exchange.session_id = ?3",
                params![turn_id, exchange_id, session_id],
                |row| {
                    Ok((
                        row.get::<_, StateCode<Lifecycle>>(0)?,
                        row.get::<_, Option<i64>>(1)?,
                        row.get(2)?,
                    ))
                },
            )
            .optional()?
        else {
            return Ok(None);
        };
        if started_at.is_none() {
            return Ok(None);
        }
        ensure!(
            state == Lifecycle::Running,
            "completed turn rejects checklist updates"
        );
        let turn_id = turn::presentation_id(&transaction, turn)?;
        let previous = record::snapshot(&transaction, exchange_id)?;
        let mut tracker = previous
            .clone()
            .map(ChecklistTracker::from_snapshot)
            .unwrap_or_default();
        let snapshot = tracker.replace(update).clone();
        record::write(&transaction, exchange_id, previous.as_ref(), &snapshot)?;
        transaction.commit()?;
        Ok(Some(CommittedChecklist {
            exchange_id: turn.exchange_id.to_owned(),
            turn_id,
            previous_revision: previous.map(|snapshot| snapshot.revision),
            snapshot,
            elapsed_ms,
        }))
    }
}

/// Load checklist facts directly from the exchange-owned entities.
pub(super) fn visible(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
) -> Result<Option<ChecklistSnapshot>> {
    record::snapshot(connection, row_id(owner.exchange_id)?)
}

/// Retain the attributed item together with its original tool's mutation.
pub(super) fn attribute(
    transaction: &Connection,
    turn: TurnOwner<'_>,
    attribution: &ChecklistAttribution,
) -> Result<()> {
    ensure!(
        !transaction.is_autocommit(),
        "checklist attribution requires an owner transaction"
    );
    ensure!(
        attribution.call.turn.scope.exchange_id.as_str() == turn.exchange_id
            && attribution.call.turn.scope.turn_id.as_str() == turn.turn_id,
        "checklist attribution changed its original turn"
    );
    let changed = transaction.execute(
        "UPDATE checklist_item SET attributed = 1 WHERE checklist_id = ?1 AND item_id = ?2",
        params![row_id(turn.exchange_id)?, attribution.target],
    )?;
    ensure!(changed == 1, "tool has no checklist item to attribute");
    Ok(())
}
