use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};

use crate::{
    exchange::{ChecklistSnapshot, ChecklistTracker, Exchange},
    provider::{ProviderChecklistUpdate, TurnAddress},
    storage::{CommittedChecklist, SqliteStore},
};

use super::{
    exchange::{ExchangeOwner, runtime},
    turn::{self, TurnOwner},
};

pub(super) mod record;

impl SqliteStore {
    /// Commit a live provider checklist and the observed exchange clock together.
    pub(in crate::storage) fn save_event_checklist_update(
        &mut self,
        exchange: &Exchange,
        address: &TurnAddress,
        snapshot: &ChecklistSnapshot,
    ) -> Result<()> {
        let turn = turn::addressed_owner(&exchange.session_id, address)?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        ensure!(
            turn.exchange_id == exchange.id
                && turn.native_started_at(&transaction)?.is_some()
                && exchange.turn_by_address(address).is_some(),
            "checklist has no original turn"
        );
        ensure!(
            turn.retained_finish(&transaction)?.is_none(),
            "completed turn rejects checklist updates"
        );
        let owner = exchange_owner(turn);
        let previous_revision = exchange
            .checklist
            .as_ref()
            .map(|snapshot| snapshot.revision);
        let previous = visible(&transaction, owner, i64::MAX)?;
        ensure!(
            previous.as_ref().map(|snapshot| snapshot.revision) == previous_revision,
            "checklist predecessor or original durable turn changed"
        );
        let now_ms = crate::provider::retry::now_ms();
        record(&transaction, turn, now_ms, snapshot)?;
        runtime::advance_observed_elapsed(
            &transaction,
            owner,
            exchange.metrics.observed_elapsed_ms,
            now_ms,
        )?;
        transaction.commit()?;
        Ok(())
    }

    /// Apply a late checklist to its authenticated running turn without reading transcript bodies.
    pub(in crate::storage) fn save_event_retained_checklist(
        &mut self,
        session_id: &str,
        address: &TurnAddress,
        update: &ProviderChecklistUpdate,
        now_ms: i64,
    ) -> Result<Option<CommittedChecklist>> {
        let Ok(turn) = turn::addressed_owner(session_id, address) else {
            return Ok(None);
        };
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        if turn.native_started_at(&transaction)?.is_none() {
            return Ok(None);
        }
        ensure!(
            turn.retained_finish(&transaction)?.is_none(),
            "completed turn rejects checklist updates"
        );
        let owner = exchange_owner(turn);
        let previous = visible(&transaction, owner, i64::MAX)?;
        let previous_revision = previous.as_ref().map(|snapshot| snapshot.revision);
        let mut tracker = previous
            .map(ChecklistTracker::from_snapshot)
            .unwrap_or_default();
        let snapshot = tracker.replace(update).clone();
        let clock = runtime::clock_observation(&transaction, owner, i64::MAX)?
            .context("checklist owner has no clock")?;
        let elapsed_ms = clock.clock.elapsed(now_ms);
        let turn_id = turn::presentation_id(&transaction, turn)?;
        record(&transaction, turn, now_ms, &snapshot)?;
        runtime::advance_observed_elapsed(&transaction, owner, elapsed_ms, now_ms)?;
        transaction.commit()?;
        Ok(Some(CommittedChecklist {
            exchange_id: owner.exchange_id.to_owned(),
            turn_id,
            previous_revision,
            snapshot,
            elapsed_ms,
        }))
    }
}

/// Seek the last standalone or tool-attributed checklist visible through this cutoff.
pub(super) fn visible(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    cutoff: i64,
) -> Result<Option<ChecklistSnapshot>> {
    let details: Option<String> = connection
        .prepare_cached(
            "SELECT details FROM session_event
         WHERE session_id = ?1 AND exchange_id = ?2 AND event_id <= ?3
           AND kind IN ('checklist_revised', 'tool_checklist_attributed')
         ORDER BY event_id DESC LIMIT 1",
        )?
        .query_row(
            params![owner.session_id, owner.exchange_id, cutoff],
            |row| row.get(0),
        )
        .optional()?;
    Ok(details.as_deref().map(serde_json::from_str).transpose()?)
}

fn exchange_owner(turn: TurnOwner<'_>) -> ExchangeOwner<'_> {
    ExchangeOwner {
        session_id: turn.session_id,
        exchange_id: turn.exchange_id,
    }
}

fn record(
    connection: &Connection,
    turn: TurnOwner<'_>,
    now_ms: i64,
    snapshot: &ChecklistSnapshot,
) -> Result<()> {
    connection.execute(
        "INSERT INTO session_event (session_id, exchange_id, turn_id, kind, occurred_at_ms, details)
         VALUES (?1, ?2, ?3, 'checklist_revised', ?4, ?5)",
        params![turn.session_id, turn.exchange_id, turn.turn_id, now_ms, serde_json::to_string(snapshot)?],
    )?;
    record::write(
        connection,
        super::admission::row_id(turn.exchange_id)?,
        snapshot,
    )?;
    Ok(())
}
