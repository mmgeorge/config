use anyhow::{Context, Result, ensure};
use forge_provider_api::InvocationScope;
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};

use crate::{
    exchange::{Exchange, HistoryDisposition},
    storage::SqliteStore,
    timeline::{SessionEventKind, SessionEventRecord},
};

use super::{ExchangeOwner, source::verify_tail, wait};

impl SqliteStore {
    /// Commit a task entry and its child wait release under the accepted invocation.
    pub(in crate::storage) fn save_event_task_start_acceptance(
        &mut self,
        exchange: &Exchange,
        scope: &InvocationScope,
        event: &SessionEventRecord,
        review_only: bool,
    ) -> Result<bool> {
        self.verify_committed_exchange(exchange)?;
        let prefix = format!("{}:task-start:", exchange.session_id);
        ensure!(
            event
                .id
                .strip_prefix(&prefix)
                .is_some_and(|id| !id.is_empty()),
            "accepted task start has no input identity"
        );
        let owner = ExchangeOwner {
            session_id: &exchange.session_id,
            exchange_id: &exchange.id,
        };
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let kind = if review_only {
            "task_start_accepted"
        } else {
            "task_timeline"
        };
        if replay(&transaction, owner, scope, event, kind)? {
            return Ok(false);
        }
        let requested: bool = transaction.query_row(
            "SELECT EXISTS(SELECT 1 FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
                AND turn_id = ?3 AND kind = 'turn_requested')",
            params![owner.session_id, owner.exchange_id, scope.turn_id.as_str()],
            |row| row.get(0),
        )?;
        ensure!(
            requested,
            "accepted task start has no original durable turn request"
        );
        ensure!(
            owner.state(&transaction)? == exchange.state()
                && owner.disposition(&transaction, i64::MAX)? == HistoryDisposition::Current
                && !super::super::lineage::exchange_retracted(
                    &transaction,
                    owner.exchange_id,
                    i64::MAX
                )?,
            "accepted task start lost its exchange predecessor"
        );
        let predecessor = exchange
            .source_node_count()
            .checked_sub(1)
            .and_then(|position| exchange.source_node(position));
        verify_tail(&transaction, owner, predecessor)
            .context("accepted task start has a stale source boundary")?;
        wait::release_accepted_input_wait(&transaction, exchange, event.created_at_ms)?;
        let event_id = transaction.query_row(
            "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms, details)
             VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7) RETURNING event_id",
            params![owner.session_id, owner.exchange_id, scope.turn_id.as_str(), event.id,
                kind, event.created_at_ms, crate::codec::to_string(event)?],
            |row| row.get(0),
        )?;
        if !review_only {
            let turn_id = super::super::admission::row_id(scope.turn_id.as_str())?;
            super::super::notice::record_task(&transaction, event_id, Some(turn_id), event)?;
        }
        transaction.commit()?;
        Ok(true)
    }
}

fn replay(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    scope: &InvocationScope,
    event: &SessionEventRecord,
    kind: &str,
) -> Result<bool> {
    let previous: Option<(String, String, String, String)> = connection
        .query_row(
            "SELECT CAST(exchange_id AS TEXT), CAST(turn_id AS TEXT), kind, details FROM session_event
         WHERE session_id = ?1 AND item_id = ?2
           AND (kind = 'task_start_accepted' OR (kind = 'task_timeline' AND turn_id IS NOT NULL))",
            params![owner.session_id, event.id],
            |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?, row.get(3)?)),
        )
        .optional()?;
    let Some((exchange_id, turn_id, previous_kind, details)) = previous else {
        return Ok(false);
    };
    let previous: SessionEventRecord = crate::codec::from_str(&details)?;
    ensure!(
        exchange_id == owner.exchange_id
            && turn_id == scope.turn_id.as_str()
            && previous.session_id == owner.session_id
            && previous.id == event.id
            && previous.owner.session_id() == owner.session_id
            && previous.owner.exchange_id() == Some(owner.exchange_id),
        "task entry identity was reused for another invocation"
    );
    ensure!(
        previous_kind == kind
            && matches!((&previous.detail, &event.detail), (
        SessionEventKind::TaskStarted { start: previous_start, prompt: previous_prompt },
        SessionEventKind::TaskStarted { start, prompt },
    ) if previous_start == start && previous_prompt == prompt),
        "task entry identity was reused for different content or presentation"
    );
    Ok(true)
}
