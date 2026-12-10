use anyhow::{Result, ensure};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};

use crate::{
    exchange::{ChecklistAttribution, ChecklistSnapshot, ChecklistTracker, Exchange},
    provider::{ProviderChecklistUpdate, TurnAddress},
    storage::{CommittedChecklist, SqliteStore},
};

use super::{
    admission::row_id,
    exchange::ExchangeOwner,
    state_code::StateCode,
    turn::{self, TurnOwner, record::Lifecycle},
};

pub(super) mod record;

impl SqliteStore {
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
        record::save(&transaction, exchange_id, &snapshot)?;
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
    ensure!(
        attribution
            .snapshot
            .current
            .iter()
            .chain(&attribution.snapshot.superseded)
            .any(|item| item.id == attribution.target && item.attributed),
        "tool has no checklist item to attribute"
    );
    record::save(
        transaction,
        row_id(turn.exchange_id)?,
        &attribution.snapshot,
    )
}

/// Retain the latest resident checklist with its exchange settlement.
pub(in crate::storage) fn commit_checklist(
    connection: &Connection,
    exchange: &Exchange,
) -> Result<()> {
    if let Some(snapshot) = &exchange.checklist {
        record::save(connection, row_id(&exchange.id)?, snapshot)?;
    }
    Ok(())
}
