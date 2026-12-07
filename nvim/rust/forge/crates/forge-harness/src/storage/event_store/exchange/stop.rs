use anyhow::{Context, Result, ensure};
use forge_provider_api::{MessageClassification, ToolOutcome, turn::TurnOutcome};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};

use crate::{
    broker::{Clock, SystemClock},
    exchange::{Exchange, ExchangeOutcome, ExchangeState, HistoryDisposition},
    storage::SqliteStore,
    turn::{MessageKind, MessageState},
};

use super::{ExchangeOwner, hydrate};

use super::super::{
    check, exchange_summary,
    message::{MessageOwner, Opening},
    recovery,
    tool::ToolFinish,
    turn::{InterruptionCause, TurnFinish, TurnOwner},
};

impl SqliteStore {
    /// Locate pending opening inputs without reading settled exchanges or their contents.
    pub(crate) fn event_pending_openings(&self, session_id: &str) -> Result<Vec<(String, String)>> {
        let mut statement = self.connection.prepare_cached(
            "SELECT work.id, json_extract(opened.details, '$.prompt_id')
             FROM exchange AS work JOIN session_event AS opened ON opened.exchange_id = work.id
             WHERE work.session_id = ?1 AND work.state IN ('queued', 'running', 'finalizing')
               AND opened.kind = 'exchange_opened'
               AND json_extract(opened.details, '$.prompt_id') IS NOT NULL",
        )?;
        let openings = statement.query_map([session_id], |row| Ok((row.get(0)?, row.get(1)?)))?;
        Ok(openings.collect::<rusqlite::Result<_>>()?)
    }

    /// Freeze the stopped foreground before its owner collects the native interrupt.
    pub(crate) fn save_event_stopped_exchange(&mut self, exchange: &Exchange) -> Result<()> {
        ensure!(
            exchange.state() == ExchangeState::Cancelled && exchange.cancellation_requested,
            "exchange has no committed Stop decision"
        );
        let stopped_at = exchange
            .completed_at_ms()
            .context("stopped exchange has no completion time")?;
        self.retire_late_tool_streams(&exchange.id);
        self.verify_committed_exchange(exchange)?;
        let writer = self.connection.writer(&self.data_root)?.clone();
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        interrupt_unsettled_execution(
            &transaction,
            exchange,
            stopped_at,
            Some(InterruptionCause::Stopped),
        )?;
        let owner = ExchangeOwner {
            session_id: &exchange.session_id,
            exchange_id: &exchange.id,
        };
        Self::retire_stopped_check_deliveries(&transaction, &self.data_root, owner, stopped_at)?;
        check::retire_outstanding(&transaction, owner, stopped_at)?;
        Self::write_event_exchange_close(&transaction, exchange)?;
        transaction.commit()?;
        writer.publish_commit();
        self.publish_checkpoint_exchange(exchange)
    }

    /// Retire the current presentation of an exchange whose owning work was retracted.
    ///
    /// Keep native requests, prompt references, and the preceding historical boundary.
    pub(in crate::storage) fn retract_event_exchange(&mut self, exchange_id: &str) -> Result<()> {
        self.settle_write_behind();
        let session_id: Option<String> = self
            .connection
            .query_row(
                "SELECT session_id FROM exchange WHERE id = ?1",
                [exchange_id],
                |row| row.get(0),
            )
            .optional()?;
        let Some(session_id) = session_id else {
            return Ok(());
        };
        if let Some(failure) = self.write_behind_failure(&session_id) {
            return Err(failure.into());
        }
        let now = SystemClock.now_ms();
        let owner = ExchangeOwner {
            session_id: &session_id,
            exchange_id,
        };
        let writer = self.connection.writer(&self.data_root)?.clone();
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let retracted: bool = transaction.query_row(
            "SELECT EXISTS (SELECT 1 FROM session_event
             WHERE session_id = ?1 AND exchange_id = ?2 AND kind = 'exchange_retracted')",
            params![session_id, exchange_id],
            |row| row.get(0),
        )?;
        if !retracted {
            ensure!(
                owner.disposition(&transaction, i64::MAX)? == HistoryDisposition::Current,
                "rollback history cannot be retracted"
            );
            let mut exchange =
                hydrate::load(&transaction, exchange_id, Some(&self.data_root), true)?
                    .context("retracted exchange has no retained opening")?;
            if !exchange.is_finished() {
                exchange.cancellation_requested = true;
                exchange.finish(ExchangeOutcome::Cancelled, now)?;
                interrupt_unsettled_execution(
                    &transaction,
                    &exchange,
                    now,
                    Some(InterruptionCause::Stopped),
                )?;
                Self::retire_stopped_check_deliveries(&transaction, &self.data_root, owner, now)?;
                check::retire_outstanding(&transaction, owner, now)?;
                Self::write_event_exchange_close(&transaction, &exchange)?;
            }
            owner.append(&transaction, "exchange_retracted", now, None, None)?;
            exchange_summary::remove(&transaction, owner)?;
        }
        transaction.commit()?;
        writer.publish_commit();
        self.publish_admission_exchange(&session_id, exchange_id, None)
    }
}

/// Settle this exchange's unresolved turns and their owned work before recording its next phase.
pub(super) fn interrupt_unsettled_execution(
    connection: &Connection,
    exchange: &Exchange,
    interrupted_at: i64,
    cause: Option<InterruptionCause>,
) -> Result<()> {
    settle_unfinished_execution(connection, exchange, interrupted_at, cause, |_| {
        Ok((interrupted_at, TurnOutcome::Interrupted))
    })
}

/// Seal unresolved execution after native collection, preserving any settled live turn outcome.
pub(super) fn settle_failed_execution(
    connection: &Connection,
    exchange: &Exchange,
    now_ms: i64,
) -> Result<()> {
    settle_unfinished_execution(connection, exchange, now_ms, None, |owner| {
        let Some(turn) = exchange
            .turn
            .iter()
            .find(|turn| turn.provider().scope.turn_id.as_str() == owner.turn_id)
        else {
            return Ok((now_ms, TurnOutcome::Interrupted));
        };
        let crate::turn::TurnState::Finished { outcome } = turn.state() else {
            anyhow::bail!("foreground failure still owns a running turn");
        };
        ensure!(
            turn.completed().is_none(),
            "native completion was not retained"
        );
        let completed_at = turn
            .completed_at_ms()
            .context("settled turn has no completion time")?;
        Ok((completed_at, outcome))
    })
}

fn settle_unfinished_execution(
    connection: &Connection,
    exchange: &Exchange,
    now_ms: i64,
    cause: Option<InterruptionCause>,
    terminal: impl Fn(TurnOwner<'_>) -> Result<(i64, TurnOutcome)>,
) -> Result<()> {
    let outstanding = recovery::outstanding(connection, &exchange.session_id)?;
    let turns: Vec<_> = outstanding
        .turns
        .iter()
        .map(|turn| turn.owner())
        .filter(|turn| turn.exchange_id == exchange.id)
        .collect();
    for tool in outstanding
        .tools
        .iter()
        .map(|tool| tool.owner())
        .filter(|tool| {
            tool.turn.exchange_id == exchange.id
                && turns.iter().any(|turn| turn.turn_id == tool.turn.turn_id)
        })
    {
        let observed_duration_ms = tool.observed_duration(connection)?;
        tool.finish(
            connection,
            now_ms,
            &ToolFinish {
                outcome: ToolOutcome::Interrupted,
                observed_duration_ms,
                cause,
            },
        )?;
    }
    for turn in turns {
        let (completed_at, outcome) = terminal(turn)?;
        finish_messages(connection, turn, exchange, completed_at)?;
        let observed_duration_ms = turn.timing(connection)?.and_then(|(_, timing)| {
            timing.observed_duration_ms.or_else(|| {
                u64::try_from(completed_at.checked_sub(timing.native_started_at_ms?)?).ok()
            })
        });
        turn.finish(
            connection,
            completed_at,
            &TurnFinish {
                outcome,
                checkpoint_id: None,
                observed_duration_ms,
                reported_duration_ms: None,
                cause,
            },
        )?;
    }
    Ok(())
}

fn finish_messages(
    connection: &Connection,
    turn: TurnOwner<'_>,
    exchange: &Exchange,
    interrupted_at: i64,
) -> Result<()> {
    let settled = exchange
        .turn
        .iter()
        .find(|settled| settled.provider().scope.turn_id.as_str() == turn.turn_id);
    let mut statement = connection.prepare_cached(
        "SELECT opening.item_id, opening.details, EXISTS (
            SELECT 1 FROM session_event AS classification
            WHERE classification.session_id = opening.session_id AND classification.exchange_id = opening.exchange_id
                AND classification.turn_id = opening.turn_id AND classification.item_id = opening.item_id
                AND classification.kind = 'message_classified'
         ) FROM session_event AS opening
         WHERE opening.session_id = ?1 AND opening.exchange_id = ?2 AND opening.turn_id = ?3
            AND opening.kind IN ('message_opened', 'commentary_opened', 'native_input_echo_opened')
            AND NOT EXISTS (
                SELECT 1 FROM session_event AS finish
                WHERE finish.session_id = opening.session_id AND finish.exchange_id = opening.exchange_id
                    AND finish.turn_id = opening.turn_id AND finish.item_id = opening.item_id
                    AND finish.kind = 'message_finished'
            )
         ORDER BY opening.event_id",
    )?;
    let messages = statement.query_map(
        params![turn.session_id, turn.exchange_id, turn.turn_id],
        |row| {
            Ok((
                row.get::<_, String>(0)?,
                row.get::<_, String>(1)?,
                row.get::<_, bool>(2)?,
            ))
        },
    )?;
    for message in messages {
        let (id, opening, classified) = message?;
        let owner = MessageOwner { turn, item_id: &id };
        if !classified {
            let opening: Opening = serde_json::from_str(&opening)?;
            if opening.classification == MessageClassification::Unclassified
                && matches!(opening.kind, MessageKind::Assistant | MessageKind::Unknown)
            {
                let role = settled
                    .and_then(|turn| turn.message(&id))
                    .and_then(|message| message.role())
                    .context("interrupted prose has no settled classification")?;
                owner.classify(connection, interrupted_at, role, &[])?;
            }
        }
        owner.finish(connection, interrupted_at, MessageState::Interrupted)?;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use crate::{
        session::SessionStore,
        storage::test::{running_exchange, seed_event_turn_request, session},
        turn::test_support::address,
    };
    use forge_provider_api::{CheckpointId, turn::TurnCompletionReason};

    use super::super::PendingWork;
    use super::*;

    #[test]
    fn retraction_preserves_the_prompt_reference_and_settles_the_requested_turn() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open_event_history(root.path())?;
        store.save_session(&session("session", "workspace"))?;
        let kept = running_exchange("kept");
        store.save_event_exchange_opening(&kept)?;
        let kept_address = address(&kept, "kept-turn");
        let kept_boundary = CheckpointId::new("last-native-boundary")?;
        {
            let transaction = store.connection.transaction()?;
            let kept_turn = TurnOwner {
                session_id: &kept.session_id,
                exchange_id: &kept.id,
                turn_id: kept_address.scope.turn_id.as_str(),
            };
            kept_turn.request(&transaction, 1)?;
            kept_turn.finish(
                &transaction,
                2,
                &TurnFinish {
                    outcome: TurnOutcome::Completed {
                        stop_reason: TurnCompletionReason::Normal,
                    },
                    checkpoint_id: Some(kept_boundary.clone()),
                    observed_duration_ms: None,
                    reported_duration_ms: None,
                    cause: None,
                },
            )?;
            ExchangeOwner {
                session_id: &kept.session_id,
                exchange_id: &kept.id,
            }
            .close(
                &transaction,
                2,
                ExchangeOutcome::Complete,
                None,
                PendingWork::default(),
            )?;
            transaction.commit()?;
        }
        let mut exchange = running_exchange("retracted");
        exchange.ordinal = store.next_exchange_ordinal(&exchange.session_id)?;
        exchange.input_message_id = Some("original".into());
        store.connection.execute(
            "INSERT INTO prompt (id, session_id, body_stream_id, intent, state, ordinal)
             VALUES ('original', 'session', 'prompt:original', 'auto', 'queued', 1)",
            [],
        )?;
        store.save_event_exchange_opening(&exchange)?;
        let address = address(&exchange, "undispatched");
        seed_event_turn_request(&store, &address.scope, 2)?;
        store.connection.execute(
            "UPDATE prompt SET state = 'removed', ordinal = NULL, exchange_id = ?1 WHERE id = 'original'",
            [&exchange.id],
        )?;

        store.delete_exchange(&exchange.id)?;
        store.delete_exchange(&exchange.id)?;
        assert!(!store.has_exchange_summary(&exchange.session_id, &exchange.id)?);
        assert!(store.has_exchange_summary(&kept.session_id, &kept.id)?);

        let current = store.list_exchange(&exchange.session_id)?;
        assert_eq!(
            current
                .iter()
                .map(|exchange| exchange.id.as_str())
                .collect::<Vec<_>>(),
            ["kept"]
        );
        assert!(store.load_exchange(&exchange.id)?.is_none());
        let finish = super::super::super::lineage::turn_finish(
            &store.connection,
            address.scope.turn_id.as_str(),
        )?
        .context("retraction did not settle the requested turn")?;
        assert_eq!(
            (finish.session_id, finish.exchange_id),
            (exchange.session_id.clone(), exchange.id.clone())
        );
        let details = finish
            .details
            .context("retracted turn has no finish payload")?;
        assert_eq!(details.outcome, TurnOutcome::Interrupted);
        assert!(matches!(details.cause, Some(InterruptionCause::Stopped)));
        let resumed = store
            .load_session(&exchange.session_id)?
            .context("retraction lost its session")?;
        assert_eq!(
            resumed.provider_checkpoint_id.as_deref(),
            Some(kept_boundary.as_str())
        );
        let reference: String = store.connection.query_row(
            "SELECT exchange_id FROM prompt WHERE id = 'original' AND state = 'removed'",
            [],
            |row| row.get(0),
        )?;
        assert_eq!(reference, exchange.id);
        let events: Vec<String> = store.connection.prepare(
            "SELECT kind FROM session_event WHERE exchange_id = ?1
             AND kind IN ('turn_finished', 'exchange_closed', 'exchange_retracted') ORDER BY event_id",
        )?.query_map([&exchange.id], |row| row.get(0))?.collect::<rusqlite::Result<_>>()?;
        assert_eq!(
            events,
            ["turn_finished", "exchange_closed", "exchange_retracted"]
        );
        Ok(())
    }
}
