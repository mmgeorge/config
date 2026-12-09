use anyhow::{Context, Result, ensure};
use forge_provider_api::{Compaction, CompactionState};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};
use uuid::Uuid;

use crate::{
    exchange::{CompactionPredecessor, Exchange, ExchangeNode, ExchangeState, HistoryDisposition},
    provider::{ThreadOwner, TurnAddress},
    session::HarnessSession,
    storage::{AutomaticCompactionSource, RetainedCompaction, SqliteStore},
    timeline::{SessionEventKind, SessionEventRecord, TimelineOwner},
};

use super::{
    admission::{read_id, row_id},
    content,
    exchange::ExchangeOwner,
    state_code::StateCode,
    turn::addressed_owner,
};

mod entity;
use entity::Retained;

/// Select the original exchange and invocation of a compaction.
#[derive(Clone, Copy, Debug)]
pub(super) struct Scope<'scope> {
    pub(super) session_id: &'scope str,
    pub(super) exchange_id: Option<&'scope str>,
    pub(super) turn_id: Option<&'scope str>,
}

/// Load the exact saved compaction and its first timeline position.
pub(super) struct ExchangeCompaction {
    pub(super) id: i64,
    pub(super) occurred_at_ms: i64,
    pub(super) compaction: Compaction,
    pub(super) summary: Option<super::activity::StreamRange>,
}

/// Settle a running compaction in its terminal turn transaction.
pub(super) fn settle_running(
    connection: &Connection,
    scope: Scope<'_>,
    previous: &Compaction,
    compaction: &Compaction,
    observed_at_ms: i64,
) -> Result<()> {
    ensure!(
        previous.state == CompactionState::Running,
        "compaction is not running"
    );
    entity::update(
        connection,
        scope,
        previous,
        compaction,
        observed_at_ms,
        false,
    )
}

impl SqliteStore {
    /// Open a newly admitted session compaction from its resident record.
    pub(crate) fn open_resident_session_compaction(
        &mut self,
        event: &SessionEventRecord,
        compaction: &Compaction,
    ) -> Result<i64> {
        ensure!(
            event.owner == TimelineOwner::session(&event.session_id),
            "session compaction changed its timeline owner"
        );
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let scope = Scope {
            session_id: &event.session_id,
            exchange_id: None,
            turn_id: None,
        };
        let id = entity::open(
            &transaction,
            scope,
            &event.id,
            compaction,
            event.created_at_ms,
            false,
        )?;
        transaction.commit()?;
        Ok(id)
    }

    /// Commit progress from the broker's exact resident owned compaction.
    pub(crate) fn update_resident_compaction(
        &mut self,
        session_id: &str,
        exchange_id: Option<&str>,
        previous: &Compaction,
        compaction: &Compaction,
        observed_at_ms: i64,
    ) -> Result<Compaction> {
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let scope = Scope {
            session_id,
            exchange_id,
            turn_id: None,
        };
        let mut compaction = compaction.clone();
        compaction.manual = previous.manual;
        let updated = merge(Some(previous), &compaction, observed_at_ms);
        entity::update(
            &transaction,
            scope,
            previous,
            &updated,
            observed_at_ms,
            false,
        )?;
        transaction.commit()?;
        Ok(updated)
    }

    /// Commit the resident transition under its original exchange and timeline position.
    pub(in crate::storage) fn retain_indexed_active_compaction(
        &mut self,
        exchange: &Exchange,
        compaction: &Compaction,
        now: i64,
        address: Option<&TurnAddress>,
    ) -> Result<RetainedCompaction> {
        ensure!(
            exchange.agent_id == HarnessSession::primary_agent_id(&exchange.session_id)
                && compaction.thread_id
                    == ThreadOwner::root(&exchange.session_id).thread_id().as_str()
                && matches!(
                    exchange.state(),
                    ExchangeState::Running | ExchangeState::Finalizing
                )
                && exchange.disposition() == HistoryDisposition::Current,
            "compaction belongs to another execution owner"
        );
        let turn_id = if let Some(address) = address {
            let turn = addressed_owner(&exchange.session_id, address)?;
            ensure!(
                turn.exchange_id == exchange.id && exchange.turn_by_address(address).is_some(),
                "compaction has no original native start in this exchange"
            );
            Some(turn.turn_id)
        } else {
            exchange
                .turn
                .last()
                .filter(|turn| turn.state() == crate::turn::TurnState::Running)
                .map(|turn| turn.provider().scope.turn_id.as_str())
        };
        let previous = exchange
            .compactions()
            .find(|retained| same_operation(retained, compaction));
        let predecessor = if let Some(previous) = previous {
            CompactionPredecessor::Existing(Box::new(previous.clone()))
        } else {
            CompactionPredecessor::Tail(
                exchange
                    .source_node_count()
                    .checked_sub(1)
                    .and_then(|position| exchange.source_node(position))
                    .map(|node| node.id().to_owned()),
            )
        };
        let updated = merge(previous, compaction, now);
        let turn_restarted = updated.manual
            && updated.state == CompactionState::Completed
            && updated.started_at_ms.is_some_and(|started| {
                exchange
                    .turn
                    .iter()
                    .any(|turn| turn.started_at_ms() >= started)
            });
        let node = ExchangeNode::observed_compaction(&exchange.id, updated.clone(), now);
        ensure!(
            exchange.retained_compaction_predecessor_matches(&node, &predecessor),
            "active compaction changed its live source predecessor"
        );

        // Commit the row and content before publishing the resident transition.
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let scope = Scope {
            session_id: &exchange.session_id,
            exchange_id: Some(&exchange.id),
            turn_id,
        };
        if let Some(previous) = previous {
            entity::update(&transaction, scope, previous, &updated, now, turn_restarted)?;
        } else {
            entity::open(
                &transaction,
                scope,
                &Uuid::new_v4().to_string(),
                &updated,
                now,
                turn_restarted,
            )?;
        }
        transaction.commit()?;
        Ok(RetainedCompaction {
            exchange_id: exchange.id.clone(),
            node,
            predecessor,
        })
    }

    /// Retain a first late observation under the exact admitted native turn.
    pub(in crate::storage) fn admit_indexed_late_exchange_compaction(
        &mut self,
        session_id: &str,
        address: &TurnAddress,
        compaction: &Compaction,
        now_ms: i64,
    ) -> Result<Option<RetainedCompaction>> {
        let Ok(turn) = addressed_owner(session_id, address) else {
            return Ok(None);
        };
        if compaction.thread_id != address.thread_id.as_str() {
            return Ok(None);
        }
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let native_started_at_ms = transaction.query_row(
            "SELECT turn.started_at_ms FROM turn JOIN exchange ON exchange.id = turn.exchange_id
             WHERE turn.id = ?1 AND exchange.id = ?2 AND exchange.session_id = ?3",
            params![row_id(turn.turn_id)?, row_id(turn.exchange_id)?, session_id],
            |row| row.get::<_, Option<i64>>(0),
        ).optional()?.flatten();
        if native_started_at_ms.is_none() {
            return Ok(None);
        }
        let previous = entity::get(
            &transaction,
            session_id,
            &compaction.thread_id,
            &compaction.id,
        )?;
        if previous
            .as_ref()
            .is_some_and(|row| row.exchange_id.as_deref() != Some(turn.exchange_id))
        {
            return Ok(None);
        }
        let scope = Scope {
            session_id,
            exchange_id: Some(turn.exchange_id),
            turn_id: Some(turn.turn_id),
        };
        let edit = retain_exchange_observation(&transaction, scope, previous, compaction, now_ms)?;
        transaction.commit()?;
        Ok(Some(edit))
    }

    /// Amend the addressed compaction without modifying its closed exchange.
    pub(in crate::storage) fn observe_indexed_retained_exchange_compaction(
        &mut self,
        session_id: &str,
        exchange_id: &str,
        compaction: &Compaction,
        now_ms: i64,
    ) -> Result<Option<RetainedCompaction>> {
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let previous = entity::get(
            &transaction,
            session_id,
            &compaction.thread_id,
            &compaction.id,
        )?;
        let Some(previous) = previous.filter(|row| row.exchange_id.as_deref() == Some(exchange_id))
        else {
            return Ok(None);
        };
        let scope = Scope {
            session_id,
            exchange_id: Some(exchange_id),
            turn_id: None,
        };
        let edit =
            retain_exchange_observation(&transaction, scope, Some(previous), compaction, now_ms)?;
        transaction.commit()?;
        Ok(Some(edit))
    }

    /// Open a host-owned restart attempt under the parked exchange.
    pub(crate) fn open_indexed_restart_compaction(
        &mut self,
        exchange: &Exchange,
        compaction: &Compaction,
        now: i64,
    ) -> Result<()> {
        ensure!(
            exchange.state() == ExchangeState::Running
                && exchange.disposition() == HistoryDisposition::Current,
            "compaction no longer owns the interrupted exchange"
        );
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let scope = Scope {
            session_id: &exchange.session_id,
            exchange_id: Some(&exchange.id),
            turn_id: exchange
                .turn
                .last()
                .map(|turn| turn.provider().scope.turn_id.as_str()),
        };
        let item = ExchangeNode::compaction_id(&exchange.id, compaction);
        entity::open(&transaction, scope, &item, compaction, now, false)?;
        transaction.commit()?;
        Ok(())
    }

    /// Read the addressed host-owned restart attempt.
    pub(crate) fn load_indexed_restart_compaction(
        &self,
        session: &str,
        exchange: &str,
        compaction: &Compaction,
    ) -> Result<Option<Compaction>> {
        Ok(
            restart_attempt(&self.connection, session, exchange, compaction)?
                .map(|attempt| attempt.compaction),
        )
    }

    /// Apply native evidence to the pinned owner of the restart attempt.
    pub(crate) fn merge_indexed_restart_compaction(
        &mut self,
        session: &str,
        exchange: &str,
        compaction: &Compaction,
        now: i64,
    ) -> Result<bool> {
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let Some(attempt) = restart_attempt(&transaction, session, exchange, compaction)? else {
            return Ok(false);
        };
        let scope = Scope {
            session_id: session,
            exchange_id: Some(exchange),
            turn_id: attempt.turn_id.as_deref(),
        };
        let updated = merge_saved(&attempt, compaction, now);
        let turn_restarted = saved_turn_restarted(&transaction, scope, &updated)?;
        entity::update(
            &transaction,
            scope,
            &attempt.compaction,
            &updated,
            now,
            turn_restarted,
        )?;
        transaction.commit()?;
        Ok(true)
    }

    /// Mark root-owned compactions unconfirmed when the owner's worker loses evidence.
    pub(crate) fn unconfirm_indexed_root_compactions(
        &mut self,
        session: &str,
        thread: &str,
        now: i64,
    ) -> Result<()> {
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let sql = format!(
            "SELECT {} FROM compaction WHERE session_id = ?1 AND provider_thread_id = ?2
             AND state = ?3 AND (exchange_id IS NULL OR exchange_id IN (
                 SELECT id FROM exchange WHERE session_id = ?1 AND state = ?4
             ))",
            entity::COLUMNS,
        );
        let running = transaction
            .prepare_cached(&sql)?
            .query_map(
                params![
                    session,
                    thread,
                    StateCode(CompactionState::Running),
                    StateCode(ExchangeState::Running)
                ],
                entity::decode,
            )?
            .collect::<rusqlite::Result<Vec<_>>>()?;
        for attempt in running {
            if let Some(exchange) = attempt.exchange_id.as_deref()
                && attempt.item_id != ExchangeNode::compaction_id(exchange, &attempt.compaction)
            {
                continue;
            }
            let scope = Scope {
                session_id: session,
                exchange_id: attempt.exchange_id.as_deref(),
                turn_id: attempt.turn_id.as_deref(),
            };
            let updated = unconfirmed(&attempt.compaction, now, scope.exchange_id.is_none());
            entity::update(
                &transaction,
                scope,
                &attempt.compaction,
                &updated,
                now,
                false,
            )?;
        }
        transaction.commit()?;
        Ok(())
    }

    /// Load the newest exchange's started local turn and any retained native compaction.
    pub(crate) fn indexed_automatic_compaction_source(
        &self,
        session_id: &str,
    ) -> Result<Option<AutomaticCompactionSource>> {
        let connection = &self.connection;
        let row = connection
            .query_row(
                "SELECT exchange.id, turn.id, EXISTS(SELECT 1 FROM compaction
                WHERE compaction.exchange_id = exchange.id AND compaction.state IN (?2, ?3))
             FROM exchange JOIN turn ON turn.exchange_id = exchange.id
             WHERE exchange.id = (
                SELECT id FROM exchange WHERE session_id = ?1 AND
                    history_disposition = 0 AND retracted_at_ms IS NULL
                ORDER BY opened_at_ms DESC, id DESC LIMIT 1
             ) AND turn.started_at_ms IS NOT NULL
             ORDER BY turn.requested_at_ms DESC, turn.id DESC LIMIT 1",
                params![
                    session_id,
                    StateCode(CompactionState::Running),
                    StateCode(CompactionState::Completed)
                ],
                |row| {
                    Ok(AutomaticCompactionSource {
                        exchange_id: read_id(row, 0)?,
                        turn_id: read_id(row, 1)?,
                        native_compacted: row.get(2)?,
                    })
                },
            )
            .optional()?;
        Ok(row)
    }

    /// Load the original exchange by the native operation identity.
    pub(in crate::storage) fn event_exchange_compaction_owner(
        &self,
        session_id: &str,
        thread_id: &str,
        operation_id: &str,
    ) -> Result<Option<String>> {
        Ok(
            entity::get(&self.connection, session_id, thread_id, operation_id)?
                .and_then(|retained| retained.exchange_id),
        )
    }

    /// Save a standalone compaction under its original session timeline identity.
    pub(in crate::storage) fn save_event_session_compaction(
        &mut self,
        event: &SessionEventRecord,
        compaction: &Compaction,
    ) -> Result<()> {
        ensure!(
            event.owner == TimelineOwner::session(&event.session_id),
            "session compaction changed its timeline owner"
        );
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let scope = Scope {
            session_id: &event.session_id,
            exchange_id: None,
            turn_id: None,
        };
        let previous = entity::get(
            &transaction,
            &event.session_id,
            &compaction.thread_id,
            &compaction.id,
        )?;
        if let Some(previous) = previous {
            ensure!(
                previous.item_id == event.id && previous.exchange_id.is_none(),
                "compaction changed its original owner"
            );
            let observed_at_ms = compaction
                .completed_at_ms
                .or(compaction.started_at_ms)
                .unwrap_or(event.created_at_ms);
            let updated = merge_saved(&previous, compaction, observed_at_ms);
            entity::update(
                &transaction,
                scope,
                &previous.compaction,
                &updated,
                observed_at_ms,
                false,
            )?;
        } else {
            let compaction = compaction.clone().observed(event.created_at_ms);
            entity::open(
                &transaction,
                scope,
                &event.id,
                &compaction,
                event.created_at_ms,
                false,
            )?;
        }
        transaction.commit()?;
        Ok(())
    }

    /// Resolve a standalone compaction by provider identity without opening its summary.
    pub(in crate::storage) fn load_event_session_compaction(
        &self,
        session_id: &str,
        thread_id: &str,
        operation_id: &str,
    ) -> Result<Option<SessionEventRecord>> {
        Ok(
            entity::get(&self.connection, session_id, thread_id, operation_id)?
                .filter(|retained| retained.exchange_id.is_none())
                .map(|retained| session_record(session_id, retained)),
        )
    }

    /// Read the newest standalone compaction that may have replaced native history.
    pub(in crate::storage) fn event_newest_session_compaction(
        &self,
        session_id: &str,
    ) -> Result<Option<i64>> {
        Ok(self.connection.query_row(
            "SELECT max(COALESCE(started_at_ms, display_at_ms)) FROM compaction
             WHERE session_id = ?1 AND exchange_id IS NULL AND state IN (?2, ?3)",
            params![
                session_id,
                StateCode(CompactionState::Completed),
                StateCode(CompactionState::Unconfirmed)
            ],
            |row| row.get(0),
        )?)
    }

    /// Read a standalone compaction by its saved timeline identity.
    pub(in crate::storage) fn read_event_session_compaction_item(
        &self,
        session_id: &str,
        item_id: &str,
    ) -> Result<Option<SessionEventRecord>> {
        let sql = format!(
            "SELECT {} FROM compaction WHERE session_id = ?1 AND item_id = ?2 AND exchange_id IS NULL",
            entity::COLUMNS,
        );
        let retained = self
            .connection
            .prepare_cached(&sql)?
            .query_row(params![session_id, item_id], entity::decode)
            .optional()?;
        Ok(retained.map(|retained| session_record(session_id, retained)))
    }
}

fn retain_exchange_observation(
    connection: &Connection,
    scope: Scope<'_>,
    previous: Option<Retained>,
    incoming: &Compaction,
    now_ms: i64,
) -> Result<RetainedCompaction> {
    let exchange_id = scope.exchange_id.context("compaction has no exchange")?;
    let previous = previous
        .map(|mut row| -> Result<Compaction> {
            if let Some(summary) = row.summary {
                row.compaction.result.summary_content = Some(if summary.end_byte == 0 {
                    String::new()
                } else {
                    String::from_utf8(
                        content::read_bytes(connection, &summary.stream_id, 0, summary.end_byte)?
                            .content,
                    )?
                });
            }
            Ok(row.compaction)
        })
        .transpose()?;
    let updated = merge(previous.as_ref(), incoming, now_ms);
    let turn_restarted = saved_turn_restarted(connection, scope, &updated)?;
    let predecessor = if let Some(previous) = previous.as_ref() {
        entity::update(
            connection,
            scope,
            previous,
            &updated,
            now_ms,
            turn_restarted,
        )?;
        CompactionPredecessor::Existing(Box::new(previous.clone()))
    } else {
        entity::open(
            connection,
            scope,
            &Uuid::new_v4().to_string(),
            &updated,
            now_ms,
            turn_restarted,
        )?;
        CompactionPredecessor::DetachedOpening
    };
    if updated.state == CompactionState::Running || updated.state == CompactionState::Completed {
        connection.execute(
            "UPDATE exchange_summary SET timeline_has_notices = 1 WHERE exchange_id = ?1",
            [row_id(exchange_id)?],
        )?;
    }
    Ok(RetainedCompaction {
        exchange_id: exchange_id.to_owned(),
        node: ExchangeNode::observed_compaction(exchange_id, updated, now_ms),
        predecessor,
    })
}

/// Mark outstanding compactions under one detached exchange using saved observation times.
pub(super) fn unconfirm_detached_exchange(
    transaction: &Connection,
    owner: ExchangeOwner<'_>,
) -> Result<()> {
    unconfirm_detached(
        transaction,
        owner.session_id,
        Some(row_id(owner.exchange_id)?),
    )
}

/// Mark standalone compactions whose session owner exited.
pub(super) fn unconfirm_detached_session(transaction: &Connection, session_id: &str) -> Result<()> {
    unconfirm_detached(transaction, session_id, None)
}

fn unconfirm_detached(
    transaction: &Connection,
    session_id: &str,
    exchange_id: Option<i64>,
) -> Result<()> {
    ensure!(
        !transaction.is_autocommit(),
        "compaction recovery requires a transaction"
    );
    let owner = match exchange_id {
        Some(_) => "exchange_id = ?2",
        None => "exchange_id IS ?2 AND exchange_id IS NULL",
    };
    let sql = format!(
        "UPDATE compaction SET state = ?3,
              completed_at_ms = MAX(observed_at_ms, COALESCE(started_at_ms, observed_at_ms))
         WHERE session_id = ?1 AND {owner} AND state = ?4",
    );
    transaction.execute(
        &sql,
        params![
            session_id,
            exchange_id,
            StateCode(CompactionState::Unconfirmed),
            StateCode(CompactionState::Running)
        ],
    )?;
    Ok(())
}

/// Read the saved exchange's compaction evidence in observation order.
pub(super) fn saved_exchange_compactions(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
) -> Result<Vec<ExchangeCompaction>> {
    let sql = format!(
        "SELECT {} FROM compaction WHERE session_id = ?1 AND exchange_id = ?2
         ORDER BY display_at_ms, id",
        entity::COLUMNS,
    );
    Ok(connection
        .prepare_cached(&sql)?
        .query_map(
            params![owner.session_id, row_id(owner.exchange_id)?],
            entity::decode,
        )?
        .map(|row| {
            row.map(|row| ExchangeCompaction {
                id: row.id,
                occurred_at_ms: row.display_at_ms,
                compaction: row.compaction,
                summary: row.summary,
            })
        })
        .collect::<rusqlite::Result<_>>()?)
}

fn restart_attempt(
    connection: &Connection,
    session: &str,
    exchange: &str,
    compaction: &Compaction,
) -> Result<Option<Retained>> {
    let item = ExchangeNode::compaction_id(exchange, compaction);
    Ok(
        entity::get(connection, session, &compaction.thread_id, &compaction.id)?.filter(
            |attempt| attempt.exchange_id.as_deref() == Some(exchange) && attempt.item_id == item,
        ),
    )
}

fn saved_turn_restarted(
    connection: &Connection,
    scope: Scope<'_>,
    compaction: &Compaction,
) -> Result<bool> {
    let (Some(exchange), Some(started)) = (scope.exchange_id, compaction.started_at_ms) else {
        return Ok(false);
    };
    if !compaction.manual || compaction.state != CompactionState::Completed {
        return Ok(false);
    }
    Ok(connection.query_row(
        "SELECT EXISTS (SELECT 1 FROM turn WHERE exchange_id = ?1 AND started_at_ms >= ?2)",
        params![row_id(exchange)?, started],
        |row| row.get(0),
    )?)
}

fn same_operation(left: &Compaction, right: &Compaction) -> bool {
    left.id == right.id && left.thread_id == right.thread_id
}

fn merge(previous: Option<&Compaction>, incoming: &Compaction, now: i64) -> Compaction {
    let Some(previous) = previous else {
        return incoming.clone().observed(now);
    };
    let mut updated = previous.clone();
    let mut incoming = incoming.clone();
    incoming.manual |= previous.manual;
    let summary = previous
        .result
        .summary_content
        .clone()
        .or(incoming.result.summary_content.take());
    updated.observe(incoming, now);
    updated.result.summary_content = summary;
    updated
}

fn merge_saved(previous: &Retained, incoming: &Compaction, now: i64) -> Compaction {
    let mut incoming = incoming.clone();
    incoming.manual = previous.compaction.manual;
    if previous.summary.is_some() {
        incoming.result.summary_content = None;
    }
    merge(Some(&previous.compaction), &incoming, now)
}

fn session_record(session_id: &str, retained: Retained) -> SessionEventRecord {
    SessionEventRecord {
        id: retained.item_id,
        session_id: session_id.to_owned(),
        owner: TimelineOwner::session(session_id),
        created_at_ms: retained.display_at_ms,
        detail: SessionEventKind::Compaction {
            compaction: retained.compaction.into(),
        },
    }
}

fn unconfirmed(compaction: &Compaction, at: i64, standalone: bool) -> Compaction {
    use forge_provider_api::{
        FailureDisposition, ProviderFailure, ProviderFailureKind, ProviderOperation, ProviderPhase,
    };

    let mut updated = compaction.clone();
    updated.state = CompactionState::Unconfirmed;
    updated.completed_at_ms = Some(at.max(compaction.started_at_ms.unwrap_or(at)));
    if standalone {
        updated.result.error.get_or_insert_with(|| {
            ProviderFailure::new(
                ProviderOperation::ThreadCompact,
                ProviderFailureKind::Transport,
            )
            .at_phase(ProviderPhase::Observation, FailureDisposition::Uncertain)
        });
    }
    updated
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::SessionStore;
    use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

    /// The terminal edit owns its content and leaves the first observation's position intact.
    #[test]
    fn resident_compaction_accepts_progress_and_terminal_evidence_without_selects() -> Result<()> {
        let directory = tempfile::tempdir()?;
        let mut store = SqliteStore::open(directory.path())?;
        let session_id = "session";
        store.save_session(&crate::storage::test::session(session_id, "/workspace"))?;
        store.connection().execute(
            "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
             VALUES (1, 'session', 1, 1, 0)",
            [],
        )?;
        let scope = Scope {
            session_id,
            exchange_id: Some("1"),
            turn_id: None,
        };
        let running = Compaction {
            id: "native-compact".into(),
            thread_id: "native-thread".into(),
            state: CompactionState::Running,
            manual: false,
            started_at_ms: Some(4),
            completed_at_ms: None,
            result: Default::default(),
        };
        let mut complete = running.clone();
        complete.state = CompactionState::Completed;
        complete.completed_at_ms = Some(7);
        complete.result.summary_content = Some("generated summary".into());
        store.connection().flush_prepared_statement_cache();
        store
            .connection()
            .authorizer(Some(|context: AuthContext<'_>| match context.action {
                AuthAction::Select => Authorization::Deny,
                _ => Authorization::Allow,
            }))?;
        let transaction = store.connection.transaction()?;
        entity::open(&transaction, scope, "stable-row", &running, 4, false)?;
        settle_running(&transaction, scope, &running, &complete, 7)?;
        entity::update(&transaction, scope, &complete, &complete, 9, false)?;
        transaction.commit()?;
        store
            .connection()
            .authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;

        let row = entity::get(
            store.connection(),
            session_id,
            &complete.thread_id,
            &complete.id,
        )?
        .context("missing committed compaction")?;
        assert_eq!(row.display_at_ms, 4);
        assert_eq!(row.compaction.completed_at_ms, Some(7));
        let summary = row.summary.context("missing committed generated summary")?;
        assert_eq!(
            content::read_bytes(store.connection(), &summary.stream_id, 0, summary.end_byte)?
                .content,
            b"generated summary",
        );
        Ok(())
    }

    #[test]
    fn automatic_compaction_reads_the_started_turn_and_latest_native_compaction_state() -> Result<()>
    {
        let directory = tempfile::tempdir()?;
        let mut store = SqliteStore::open(directory.path())?;
        let session = "session";
        store.save_session(&crate::storage::test::session(session, "/workspace"))?;
        store.connection().execute_batch(
            "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
             VALUES (1, 'session', 3, 1, 0);
             INSERT INTO turn (id, exchange_id, state, provider, requested_at_ms, started_at_ms)
             VALUES (1, 1, 1, 'mock', 2, 3), (2, 1, 0, 'mock', 4, NULL);",
        )?;
        assert_eq!(
            store
                .indexed_automatic_compaction_source(session)?
                .map(|source| (source.turn_id, source.native_compacted)),
            Some(("1".into(), false))
        );

        let scope = Scope {
            session_id: session,
            exchange_id: Some("1"),
            turn_id: Some("1"),
        };
        let mut compaction = Compaction {
            id: "native-compact".into(),
            thread_id: "native-thread".into(),
            state: CompactionState::Running,
            manual: false,
            started_at_ms: Some(5),
            completed_at_ms: None,
            result: Default::default(),
        };
        let transaction = store.connection.transaction()?;
        entity::open(&transaction, scope, "compact", &compaction, 5, false)?;
        transaction.commit()?;
        assert_eq!(
            store
                .exchange_compaction_owner(session, "native-thread", "native-compact", None)?
                .as_deref(),
            Some("1")
        );
        assert_eq!(
            store
                .indexed_automatic_compaction_source(session)?
                .map(|source| (source.turn_id, source.native_compacted)),
            Some(("1".into(), true))
        );

        let previous = compaction.clone();
        compaction.state = CompactionState::Failed;
        compaction.completed_at_ms = Some(6);
        let transaction = store.connection.transaction()?;
        entity::update(&transaction, scope, &previous, &compaction, 6, false)?;
        transaction.commit()?;
        assert_eq!(
            store
                .indexed_automatic_compaction_source(session)?
                .map(|source| (source.turn_id, source.native_compacted)),
            Some(("1".into(), false))
        );
        Ok(())
    }

    #[test]
    fn session_compaction_uses_one_stable_item_and_retains_its_summary() -> Result<()> {
        let directory = tempfile::tempdir()?;
        let mut store = SqliteStore::open(directory.path())?;
        let session_id = "session";
        store.save_session(&crate::storage::test::session(session_id, "/workspace"))?;
        let thread = crate::provider::ThreadOwner::root(session_id).thread_id();
        let mut compaction = Compaction {
            id: "native-operation".into(),
            thread_id: thread.as_str().into(),
            state: CompactionState::Running,
            manual: true,
            started_at_ms: Some(4),
            completed_at_ms: None,
            result: Default::default(),
        };
        let mut event = SessionEventRecord {
            id: "retained-compaction".into(),
            session_id: session_id.into(),
            owner: TimelineOwner::session(session_id),
            created_at_ms: 4,
            detail: SessionEventKind::Compaction {
                compaction: Box::new(compaction.clone()),
            },
        };
        store.save_session_event(&event)?;
        assert_eq!(store.latest_session_compaction_start(session_id)?, Some(4));
        compaction.state = CompactionState::Completed;
        compaction.completed_at_ms = Some(7);
        compaction.result.summary_content = Some("compact summary".into());
        event.detail = SessionEventKind::Compaction {
            compaction: Box::new(compaction),
        };
        store.save_session_event(&event)?;
        store.save_session_event(&event)?;
        assert_eq!(store.latest_session_compaction_start(session_id)?, None);

        let found = store
            .load_session_compaction(session_id, thread.as_str(), "native-operation")?
            .context("missing session compaction")?;
        assert_eq!(found.id, event.id);
        assert_eq!(found.created_at_ms, 4);
        let by_item = store
            .load_session_event(session_id, &event.id)?
            .context("missing compaction item")?;
        assert!(
            matches!(by_item.detail, SessionEventKind::Compaction { compaction }
            if compaction.state == CompactionState::Completed && compaction.result.summary_content.is_none())
        );
        let retained = entity::get(
            store.connection(),
            session_id,
            thread.as_str(),
            "native-operation",
        )?
        .context("missing retained compaction evidence")?;
        let stream_id = retained
            .summary
            .context("missing compaction summary stream")?
            .stream_id;
        assert_eq!(
            content::read_characters(store.connection(), &stream_id, 0, 20)?.content,
            "compact summary"
        );
        Ok(())
    }
}
