//! Retain compaction observations under their original exchange or session.
use crate::ensure;
use crate::{Context, Result};
use crate::{
    content,
    exchange::ExchangeOwner,
    identity::{read_id, row_id},
    state_code::StateCode,
    turn::addressed_owner,
};
use forge_exchange::{
    CompactionPredecessor, Exchange, ExchangeNode, ExchangeState, HistoryDisposition,
    timeline::{SessionEventKind, SessionEventRecord, TimelineOwner},
};
use forge_provider_api::{Compaction, CompactionState, TurnAddress};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};
use uuid::Uuid;

/// Supply the saved display facts after native evidence has been merged.
pub struct DisplayFacts {
    pub context_tokens: Option<(u64, u64)>,
    pub detail: Option<String>,
}

pub type Capture = fn(&Compaction) -> DisplayFacts;

/// Address a committed compaction and the exact predecessor it replaced.
#[derive(Debug)]
pub struct RetainedCompaction {
    pub exchange_id: String,
    pub node: ExchangeNode,
    pub predecessor: CompactionPredecessor,
}

/// Keep the newest started turn eligible for automatic compaction.
pub struct AutomaticCompactionSource {
    pub exchange_id: String,
    pub turn_id: String,
    pub native_compacted: bool,
}

/// The proposed compaction identity already belongs to a saved owner.
#[derive(Debug, thiserror::Error)]
#[error("compaction already has a retained owner")]
pub struct ExistingCompactionOwner;

mod entity;
use entity::Retained;

/// Select the original exchange and invocation of a compaction.
#[derive(Clone, Copy, Debug)]
pub struct Scope<'scope> {
    pub capture: Capture,
    pub session_id: &'scope str,
    pub exchange_id: Option<&'scope str>,
    pub turn_id: Option<&'scope str>,
}

/// Load the exact saved compaction and its first timeline position.
pub struct ExchangeCompaction {
    pub id: i64,
    pub occurred_at_ms: i64,
    pub compaction: Compaction,
    pub summary: Option<super::activity::StreamRange>,
}

/// Settle a running compaction in its terminal turn transaction.
pub fn settle_running(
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

/// Persist the settled state of one resident exchange compaction inside the caller's transaction.
pub fn settle_resident_exchange_compaction(
    connection: &Connection,
    scope: Scope<'_>,
    compaction: &Compaction,
    observed_at_ms: i64,
    turn_restarted: bool,
) -> Result<()> {
    if let Some(existing) = entity::get(
        connection,
        scope.session_id,
        &compaction.thread_id,
        &compaction.id,
    )? {
        if existing.exchange_id.as_deref() == scope.exchange_id
            && (existing.compaction != *compaction || turn_restarted)
        {
            entity::update(
                connection,
                scope,
                &existing.compaction,
                compaction,
                observed_at_ms,
                turn_restarted,
            )?;
        }
    } else {
        entity::open(
            connection,
            scope,
            &Uuid::new_v4().to_string(),
            compaction,
            observed_at_ms,
            turn_restarted,
        )?;
    }
    Ok(())
}

/// Open a newly admitted session compaction from its resident record.
pub fn open_resident_session_compaction(
    connection: &mut Connection,
    capture: Capture,
    event: &SessionEventRecord,
    compaction: &Compaction,
) -> Result<i64> {
    ensure!(
        event.owner == TimelineOwner::session(&event.session_id),
        "session compaction changed its timeline owner"
    );
    let transaction = connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
    let scope = Scope {
        capture,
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
pub fn update_resident_compaction(
    connection: &mut Connection,
    capture: Capture,
    session_id: &str,
    exchange_id: Option<&str>,
    previous: &Compaction,
    compaction: &Compaction,
    observed_at_ms: i64,
) -> Result<Compaction> {
    let transaction = connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
    let scope = Scope {
        capture,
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
pub fn retain_indexed_active_compaction(
    connection: &mut Connection,
    capture: Capture,
    exchange: &Exchange,
    compaction: &Compaction,
    now: i64,
    address: Option<&TurnAddress>,
) -> Result<RetainedCompaction> {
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
            .filter(|turn| turn.state() == forge_exchange::turn::TurnState::Running)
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
    let transaction = connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
    let scope = Scope {
        capture,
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
pub fn admit_indexed_late_exchange_compaction(
    connection: &mut Connection,
    capture: Capture,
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
    let transaction = connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
    let native_started_at_ms = transaction
        .query_row(
            "SELECT turn.started_at_ms FROM turn JOIN exchange ON exchange.id = turn.exchange_id
             WHERE turn.agent_id IS NULL AND turn.id = ?1 AND exchange.id = ?2 AND exchange.session_id = ?3",
            params![row_id(turn.turn_id)?, row_id(turn.exchange_id)?, session_id],
            |row| row.get::<_, Option<i64>>(0),
        )
        .optional()?
        .flatten();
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
        capture,
        session_id,
        exchange_id: Some(turn.exchange_id),
        turn_id: Some(turn.turn_id),
    };
    let edit = retain_exchange_observation(&transaction, scope, previous, compaction, now_ms)?;
    transaction.commit()?;
    Ok(Some(edit))
}

/// Amend the addressed compaction without modifying its closed exchange.
pub fn observe_indexed_retained_exchange_compaction(
    connection: &mut Connection,
    capture: Capture,
    session_id: &str,
    exchange_id: &str,
    compaction: &Compaction,
    now_ms: i64,
) -> Result<Option<RetainedCompaction>> {
    let transaction = connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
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
        capture,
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
pub fn open_indexed_restart_compaction(
    connection: &mut Connection,
    capture: Capture,
    exchange: &Exchange,
    compaction: &Compaction,
    now: i64,
) -> Result<()> {
    ensure!(
        exchange.state() == ExchangeState::Running
            && exchange.disposition() == HistoryDisposition::Current,
        "compaction no longer owns the interrupted exchange"
    );
    let transaction = connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
    let scope = Scope {
        capture,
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
pub fn load_indexed_restart_compaction(
    connection: &Connection,
    session: &str,
    exchange: &str,
    compaction: &Compaction,
) -> Result<Option<Compaction>> {
    Ok(restart_attempt(connection, session, exchange, compaction)?
        .map(|attempt| attempt.compaction))
}

/// Apply native evidence to the pinned owner of the restart attempt.
pub fn merge_indexed_restart_compaction(
    connection: &mut Connection,
    capture: Capture,
    session: &str,
    exchange: &str,
    compaction: &Compaction,
    now: i64,
) -> Result<bool> {
    let transaction = connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
    let Some(attempt) = restart_attempt(&transaction, session, exchange, compaction)? else {
        return Ok(false);
    };
    let scope = Scope {
        capture,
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
pub fn unconfirm_indexed_root_compactions(
    connection: &mut Connection,
    capture: Capture,
    session: &str,
    thread: &str,
    now: i64,
) -> Result<()> {
    let transaction = connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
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
            capture,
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
pub fn indexed_automatic_compaction_source(
    connection: &Connection,
    session_id: &str,
) -> Result<Option<AutomaticCompactionSource>> {
    let row = connection
        .query_row(
            "SELECT exchange.id, turn.id, EXISTS(SELECT 1 FROM compaction
                WHERE compaction.exchange_id = exchange.id AND compaction.state IN (?2, ?3))
             FROM exchange JOIN turn ON turn.exchange_id = exchange.id
             WHERE exchange.id = (
                SELECT id FROM exchange WHERE session_id = ?1 AND
                    history_disposition = 0 AND retracted_at_ms IS NULL
                ORDER BY opened_at_ms DESC, id DESC LIMIT 1
             ) AND turn.agent_id IS NULL AND turn.started_at_ms IS NOT NULL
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
pub fn event_exchange_compaction_owner(
    connection: &Connection,
    session_id: &str,
    thread_id: &str,
    operation_id: &str,
) -> Result<Option<String>> {
    Ok(
        entity::get(connection, session_id, thread_id, operation_id)?
            .and_then(|retained| retained.exchange_id),
    )
}

/// Save a standalone compaction under its original session timeline identity.
pub fn save_event_session_compaction(
    connection: &mut Connection,
    capture: Capture,
    event: &SessionEventRecord,
    compaction: &Compaction,
) -> Result<()> {
    ensure!(
        event.owner == TimelineOwner::session(&event.session_id),
        "session compaction changed its timeline owner"
    );
    let transaction = connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
    let scope = Scope {
        capture,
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
pub fn load_event_session_compaction(
    connection: &Connection,
    session_id: &str,
    thread_id: &str,
    operation_id: &str,
) -> Result<Option<SessionEventRecord>> {
    Ok(
        entity::get(connection, session_id, thread_id, operation_id)?
            .filter(|retained| retained.exchange_id.is_none())
            .map(|retained| session_record(session_id, retained)),
    )
}

/// Read the newest standalone compaction that may have replaced native history.
pub fn event_newest_session_compaction(
    connection: &Connection,
    session_id: &str,
) -> Result<Option<i64>> {
    Ok(connection.query_row(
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
pub fn read_event_session_compaction_item(
    connection: &Connection,
    session_id: &str,
    item_id: &str,
) -> Result<Option<SessionEventRecord>> {
    let sql = format!(
        "SELECT {} FROM compaction WHERE session_id = ?1 AND item_id = ?2 AND exchange_id IS NULL",
        entity::COLUMNS,
    );
    let retained = connection
        .prepare_cached(&sql)?
        .query_row(params![session_id, item_id], entity::decode)
        .optional()?;
    Ok(retained.map(|retained| session_record(session_id, retained)))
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
    Ok(RetainedCompaction {
        exchange_id: exchange_id.to_owned(),
        node: ExchangeNode::observed_compaction(exchange_id, updated, now_ms),
        predecessor,
    })
}

/// Read the saved exchange's compaction evidence in observation order.
pub fn saved_exchange_compactions(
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
        "SELECT EXISTS (SELECT 1 FROM turn WHERE exchange_id = ?1 AND agent_id IS NULL AND started_at_ms >= ?2)",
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

pub fn status_root(
    connection: &Connection,
    session_id: &str,
    owned_exchanges: &[String],
) -> Result<Option<(String, ExchangeState)>> {
    Ok(connection
        .query_row(
            "SELECT id, state FROM exchange
             WHERE session_id = ?1 AND history_disposition = 0 AND retracted_at_ms IS NULL
               AND (closed_at_ms IS NOT NULL
                    OR id IN (SELECT CAST(value AS INTEGER) FROM json_each(?4)))
             ORDER BY CASE state WHEN ?2 THEN 2 WHEN ?3 THEN 1 ELSE 0 END DESC,
                      opened_at_ms DESC, id DESC LIMIT 1",
            rusqlite::params![
                session_id,
                StateCode(ExchangeState::Running),
                StateCode(ExchangeState::Finalizing),
                serde_json::to_string(owned_exchanges)?,
            ],
            |row| {
                Ok((
                    read_id(row, 0)?,
                    row.get::<_, StateCode<ExchangeState>>(1)?.0,
                ))
            },
        )
        .optional()?)
}

/// Read the latest running compaction of the root thread.
pub fn latest_start(
    connection: &Connection,
    session_id: &str,
    thread_id: &str,
) -> Result<Option<i64>> {
    Ok(connection
        .query_row(
            "SELECT CASE WHEN state = ?3 THEN COALESCE(started_at_ms, display_at_ms) END
                     FROM compaction WHERE session_id = ?1 AND exchange_id IS NULL
                       AND provider_thread_id = ?2
                     ORDER BY display_at_ms DESC, id DESC LIMIT 1",
            params![session_id, thread_id, StateCode(CompactionState::Running),],
            |row| row.get::<_, Option<i64>>(0),
        )
        .optional()?
        .flatten())
}

#[cfg(test)]
mod tests {
    use super::*;

    use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

    /// The terminal edit owns its content and leaves the first observation's position intact.
    #[test]
    fn resident_compaction_accepts_progress_and_terminal_evidence_without_selects() -> Result<()> {
        let mut store = crate::tests::history_database()?;
        let session_id = "session";
        crate::tests::seed_session(&store, session_id)?;
        store.execute_batch(
            "SAVEPOINT fixture_exchange;
             INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, workspace_path)
             VALUES (1, 'session', 1, 1, 0, '/workspace');
             INSERT INTO exchange_summary (exchange_id) VALUES (1);
             RELEASE fixture_exchange;",
            )?;
        let scope = Scope {
            capture: |_| DisplayFacts {
                context_tokens: None,
                detail: None,
            },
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
        store.flush_prepared_statement_cache();
        store.authorizer(Some(|context: AuthContext<'_>| match context.action {
            AuthAction::Select => Authorization::Deny,
            _ => Authorization::Allow,
        }))?;
        let transaction = store.transaction()?;
        entity::open(&transaction, scope, "stable-row", &running, 4, false)?;
        settle_running(&transaction, scope, &running, &complete, 7)?;
        entity::update(&transaction, scope, &complete, &complete, 9, false)?;
        transaction.commit()?;
        store.authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;

        let row = entity::get(&store, session_id, &complete.thread_id, &complete.id)?
            .context("missing committed compaction")?;
        assert_eq!(row.display_at_ms, 4);
        assert_eq!(row.compaction.completed_at_ms, Some(7));
        let summary = row.summary.context("missing committed generated summary")?;
        assert_eq!(
            content::read_bytes(&store, &summary.stream_id, 0, summary.end_byte)?.content,
            b"generated summary",
        );
        Ok(())
    }

    #[test]
    fn automatic_compaction_reads_the_started_turn_and_latest_native_compaction_state() -> Result<()>
    {
        let mut store = crate::tests::history_database()?;
        let session = "session";
        crate::tests::seed_session(&store, session)?;
        store.execute_batch(
            "SAVEPOINT fixture_exchange;
             INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, workspace_path)
             VALUES (1, 'session', 3, 1, 0, '/workspace');
             INSERT INTO exchange_summary (exchange_id) VALUES (1);
             RELEASE fixture_exchange;
             INSERT INTO turn (id, exchange_id, state, provider, requested_at_ms, started_at_ms)
             VALUES (1, 1, 1, 'mock', 2, 3), (2, 1, 0, 'mock', 4, NULL);",
        )?;
        assert_eq!(
            indexed_automatic_compaction_source(&store, session)?
                .map(|source| (source.turn_id, source.native_compacted)),
            Some(("1".into(), false))
        );

        let scope = Scope {
            capture: |_| DisplayFacts {
                context_tokens: None,
                detail: None,
            },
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
        let transaction = store.transaction()?;
        entity::open(&transaction, scope, "compact", &compaction, 5, false)?;
        transaction.commit()?;
        assert_eq!(
            event_exchange_compaction_owner(&store, session, "native-thread", "native-compact")?
                .as_deref(),
            Some("1")
        );
        assert_eq!(
            indexed_automatic_compaction_source(&store, session)?
                .map(|source| (source.turn_id, source.native_compacted)),
            Some(("1".into(), true))
        );

        let previous = compaction.clone();
        compaction.state = CompactionState::Failed;
        compaction.completed_at_ms = Some(6);
        let transaction = store.transaction()?;
        entity::update(&transaction, scope, &previous, &compaction, 6, false)?;
        transaction.commit()?;
        assert_eq!(
            indexed_automatic_compaction_source(&store, session)?
                .map(|source| (source.turn_id, source.native_compacted)),
            Some(("1".into(), false))
        );
        Ok(())
    }
}
