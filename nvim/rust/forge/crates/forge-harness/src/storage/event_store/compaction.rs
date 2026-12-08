use anyhow::{Context, Result, ensure};
use forge_provider_api::{Compaction, CompactionState};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};
use uuid::Uuid;

use crate::{
    exchange::{CompactionPredecessor, Exchange, ExchangeNode, ExchangeState, HistoryDisposition},
    provider::{ThreadOwner, TurnAddress},
    session::HarnessSession,
    storage::{RetainedCompaction, SqliteStore},
    timeline::{SessionEventKind, SessionEventRecord, TimelineOwner},
};

use super::{
    activity::{self, StreamRange, write as display_write},
    admission::{read_id, read_optional_id, row_id},
    content,
    exchange::{ExchangeOwner, source},
    exchange_summary, lineage,
    transcript::SourcePosition,
    turn::addressed_owner,
};

/// Select the initial location of a native compaction observation.
#[derive(Clone, Copy, Debug)]
pub(super) struct Scope<'scope> {
    pub(super) session_id: &'scope str,
    pub(super) exchange_id: Option<&'scope str>,
    pub(super) turn_id: Option<&'scope str>,
}

/// Read compaction metadata without opening the generated summary.
#[derive(Debug, Eq, PartialEq)]
pub(super) struct Retained {
    pub(super) event_id: i64,
    pub(super) item_id: String,
    pub(super) exchange_id: Option<String>,
    pub(super) turn_id: Option<String>,
    pub(super) compaction: Compaction,
    pub(super) summary_stream_id: Option<String>,
}

pub(super) struct ExchangeCompaction {
    pub(super) position: i64,
    pub(super) occurred_at_ms: i64,
    pub(super) compaction: Compaction,
    pub(super) summary_stream_id: Option<String>,
}

/// Merge native compaction evidence under its initial position within the session.
///
/// Compare by native conversation and operation identity. A completion-only observation
/// establishes its own position. Exact repeats write no new event. Roll back on error.
pub(super) fn retain(
    connection: &Connection,
    scope: Scope<'_>,
    incoming: Compaction,
    occurred_at_ms: i64,
) -> Result<Retained> {
    retain_item(connection, scope, None, incoming, occurred_at_ms)
}

fn retain_item(
    connection: &Connection,
    scope: Scope<'_>,
    item_id: Option<&str>,
    mut incoming: Compaction,
    occurred_at_ms: i64,
) -> Result<Retained> {
    ensure!(
        !connection.is_autocommit(),
        "compaction evidence requires a transaction"
    );
    ensure!(
        !incoming.id.trim().is_empty() && !incoming.thread_id.trim().is_empty(),
        "compaction has no native identity"
    );
    let summary = incoming.result.summary_content.take();
    let previous = get(
        connection,
        scope.session_id,
        &incoming.thread_id,
        &incoming.id,
        i64::MAX,
    )?;
    let (mut retained, kind) = if let Some(previous) = previous {
        if let Some(item_id) = item_id {
            ensure!(
                previous.item_id == item_id
                    && previous.exchange_id.as_deref() == scope.exchange_id
                    && previous.turn_id.as_deref() == scope.turn_id,
                "compaction changed its original owner"
            );
            // A session-owned attempt keeps the origin recorded when its row opened.
            incoming.manual = previous.compaction.manual;
        }
        let mut updated = previous.compaction.clone();
        updated.observe(incoming, occurred_at_ms);
        if updated == previous.compaction
            && (summary.is_none() || previous.summary_stream_id.is_some())
        {
            return Ok(previous);
        }
        (
            Retained {
                compaction: updated,
                ..previous
            },
            "compaction_updated",
        )
    } else {
        validate_scope(connection, scope)?;
        if let Some(item_id) = item_id {
            let exists: bool = connection.query_row(
                "SELECT EXISTS (SELECT 1 FROM session_event WHERE session_id = ?1 AND item_id = ?2
                    AND kind IN ('compaction_started', 'compaction_finished', 'compaction_updated'))",
                params![scope.session_id, item_id],
                |row| row.get(0),
            )?;
            ensure!(
                !exists,
                "compaction item identity already belongs to another operation"
            );
        }
        let kind = if incoming.state == CompactionState::Running {
            "compaction_started"
        } else {
            "compaction_finished"
        };
        (
            Retained {
                event_id: 0,
                item_id: item_id.map_or_else(|| Uuid::new_v4().to_string(), str::to_owned),
                exchange_id: scope.exchange_id.map(str::to_owned),
                turn_id: scope.turn_id.map(str::to_owned),
                compaction: incoming.observed(occurred_at_ms),
                summary_stream_id: None,
            },
            kind,
        )
    };
    if retained.summary_stream_id.is_none()
        && let Some(summary) = summary
    {
        let stream_id = format!("compaction:{}", retained.item_id);
        if !summary.is_empty() {
            content::append(connection, &stream_id, 0, &summary)?;
        }
        retained.summary_stream_id = Some(stream_id);
    }
    retained.event_id = connection.query_row(
        "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms, details, stream_id)
         VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8) RETURNING event_id",
        params![scope.session_id, retained.exchange_id, retained.turn_id, retained.item_id, kind, occurred_at_ms,
            serde_json::to_string(&retained.compaction)?, retained.summary_stream_id],
        |row| row.get(0),
    )?;
    retain_display(connection, scope.session_id, &retained)?;
    if let Some(exchange_id) = retained.exchange_id.as_deref() {
        exchange_summary::refresh_closed(
            connection,
            ExchangeOwner {
                session_id: scope.session_id,
                exchange_id,
            },
        )?;
    }
    Ok(retained)
}

fn retain_display(connection: &Connection, session_id: &str, retained: &Retained) -> Result<()> {
    use crate::buffer::projection::{compaction_context_tokens, compaction_detail};
    use forge_provider_api::{ProviderFailureKind, ProviderPhase};

    let owner = display_write::CompactionOwner {
        session_id,
        exchange_id: retained.exchange_id.as_deref().map(row_id).transpose()?,
        turn_id: retained.turn_id.as_deref().map(row_id).transpose()?,
    };
    let compaction = &retained.compaction;
    if owner.exchange_id.is_some()
        && compaction.state == CompactionState::Unconfirmed
        && compaction.result.error.is_some_and(|error| {
            error.kind() == ProviderFailureKind::Cancelled
                && error.phase() == ProviderPhase::Interruption
        })
    {
        connection.execute(
            "DELETE FROM compaction WHERE session_id = ?1 AND provider_thread_id = ?2 AND provider_operation_id = ?3",
            params![session_id, compaction.thread_id, compaction.id],
        )?;
        return Ok(());
    }
    let (source_event_id, display_at_ms) = connection.query_row(
        "SELECT event_id, occurred_at_ms FROM session_event WHERE session_id = ?1 AND item_id = ?2
           AND kind IN ('compaction_started', 'compaction_finished', 'compaction_updated')
         ORDER BY event_id LIMIT 1",
        params![session_id, retained.item_id],
        |row| Ok((row.get(0)?, row.get(1)?)),
    )?;
    let detail = compaction_detail(compaction)
        .map(|detail| {
            let stream_id = format!(
                "compaction-details:{}:{}",
                retained.item_id,
                crate::plan::digest(detail.as_bytes()),
            );
            content::append(connection, &stream_id, 0, &detail)?;
            Ok::<_, anyhow::Error>(StreamRange {
                stream_id,
                end_byte: detail.len(),
            })
        })
        .transpose()?;
    let summary = retained
        .summary_stream_id
        .as_ref()
        .map(|stream_id| {
            let end_byte: usize = connection.query_row(
                "SELECT COALESCE(
                (SELECT byte_offset + length(bytes) FROM content_chunk
                 WHERE stream_id = ?1 ORDER BY byte_offset DESC LIMIT 1),
                0
             )",
                [stream_id],
                |row| row.get(0),
            )?;
            Ok::<_, anyhow::Error>(StreamRange {
                stream_id: stream_id.clone(),
                end_byte,
            })
        })
        .transpose()?;
    let context_tokens = compaction_context_tokens(compaction)
        .map(|(before, after)| activity::ContextTokens { before, after });
    let turn_restarted = if let (Some(exchange_id), Some(started_at_ms)) =
        (owner.exchange_id, compaction.started_at_ms)
        && compaction.manual
        && compaction.state == CompactionState::Completed
    {
        connection.query_row(
            "SELECT EXISTS (SELECT 1 FROM turn WHERE exchange_id = ?1 AND started_at_ms >= ?2)",
            params![exchange_id, started_at_ms],
            |row| row.get(0),
        )?
    } else {
        false
    };
    display_write::compaction(
        connection,
        owner,
        display_write::Introduction {
            position: SourcePosition::at(source_event_id),
            display_at_ms,
        },
        &activity::Compaction {
            provider_thread_id: compaction.thread_id.clone(),
            provider_operation_id: compaction.id.clone(),
            started_at_ms: compaction.started_at_ms,
            completed_at_ms: compaction.completed_at_ms,
            state: compaction.state,
            manual: compaction.manual,
            turn_restarted,
            context_tokens,
            provider_explanation: compaction
                .result
                .provider_explanation
                .as_ref()
                .map(ToString::to_string),
            detail,
            summary,
        },
    )?;
    Ok(())
}

impl SqliteStore {
    /// Retain a native compaction under its original live owner and exact source predecessor.
    pub(in crate::storage) fn retain_indexed_active_compaction(
        &mut self,
        exchange: &Exchange,
        compaction: &Compaction,
        now: i64,
        address: Option<&TurnAddress>,
    ) -> Result<RetainedCompaction> {
        let owner = ExchangeOwner {
            session_id: &exchange.session_id,
            exchange_id: &exchange.id,
        };
        ensure!(
            exchange.agent_id == HarnessSession::primary_agent_id(owner.session_id)
                && compaction.thread_id == ThreadOwner::root(owner.session_id).thread_id().as_str(),
            "compaction belongs to another execution owner"
        );
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let opened: bool = transaction.query_row(
            "SELECT EXISTS (SELECT 1 FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
             AND kind = 'exchange_opened' AND json_extract(details, '$.ordinal') = ?3)",
            params![
                owner.session_id,
                owner.exchange_id,
                i64::try_from(exchange.ordinal)?
            ],
            |row| row.get(0),
        )?;
        ensure!(
            opened
                && matches!(
                    exchange.state(),
                    ExchangeState::Running | ExchangeState::Finalizing
                )
                && owner.state(&transaction)? == exchange.state()
                && !lineage::exchange_retracted(&transaction, owner.exchange_id, i64::MAX)?
                && owner.disposition(&transaction, i64::MAX)? == HistoryDisposition::Current,
            "active compaction changed its durable exchange owner"
        );
        let live_tail = exchange
            .source_node_count()
            .checked_sub(1)
            .and_then(|position| exchange.source_node(position));
        source::verify_tail(&transaction, owner, live_tail)?;

        let address = address.or_else(|| {
            exchange
                .turn
                .last()
                .filter(|turn| turn.state() == crate::turn::TurnState::Running)
                .map(crate::turn::Turn::provider)
        });
        let turn = if let Some(address) = address {
            let turn = addressed_owner(owner.session_id, address)?;
            ensure!(
                turn.exchange_id == owner.exchange_id
                    && turn.native_started_at(&transaction)?.is_some(),
                "compaction has no original native start in this exchange"
            );
            Some(turn.turn_id)
        } else {
            None
        };
        let previous = get(
            &transaction,
            owner.session_id,
            &compaction.thread_id,
            &compaction.id,
            i64::MAX,
        )?;
        let mut summary = compaction.result.summary_content.clone();
        let (predecessor, turn_id) = if let Some(previous) = &previous {
            ensure!(
                previous.exchange_id.as_deref() == Some(owner.exchange_id),
                "compaction changed its original exchange"
            );
            let mut old = previous.compaction.clone();
            if previous.summary_stream_id.is_some() {
                summary = exchange
                    .compactions()
                    .find(|existing| {
                        existing.id == compaction.id && existing.thread_id == compaction.thread_id
                    })
                    .and_then(|existing| existing.result.summary_content.clone());
                old.result.summary_content.clone_from(&summary);
            }
            (
                CompactionPredecessor::Existing(Box::new(old)),
                previous.turn_id.as_deref(),
            )
        } else {
            (
                CompactionPredecessor::Tail(live_tail.map(|node| node.id().to_owned())),
                turn,
            )
        };

        let scope = Scope {
            session_id: owner.session_id,
            exchange_id: Some(owner.exchange_id),
            turn_id,
        };
        let mut retained = retain(&transaction, scope, compaction.clone(), now)?.compaction;
        retained.result.summary_content = summary;
        let node = ExchangeNode::observed_compaction(owner.exchange_id, retained, now);
        ensure!(
            exchange.retained_compaction_predecessor_matches(&node, &predecessor),
            "active compaction changed its live source predecessor"
        );
        transaction.commit()?;
        Ok(RetainedCompaction {
            exchange_id: exchange.id.clone(),
            node,
            predecessor,
        })
    }

    /// Retain the first late observation under the exact admitted native turn.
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
        if turn.native_started_at(&transaction)?.is_none() {
            return Ok(None);
        }
        let previous = get(
            &transaction,
            session_id,
            &compaction.thread_id,
            &compaction.id,
            i64::MAX,
        )?;
        if previous
            .as_ref()
            .is_some_and(|row| row.exchange_id.as_deref() != Some(turn.exchange_id))
        {
            return Ok(None);
        }
        let owner = ExchangeOwner {
            session_id,
            exchange_id: turn.exchange_id,
        };
        let edit = retain_exchange_observation(
            &transaction,
            owner,
            Some(turn.turn_id),
            previous,
            compaction,
            now_ms,
        )?;
        transaction.commit()?;
        Ok(Some(edit))
    }

    /// Append a revision to the original compaction without modifying its exchange state.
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
        let previous = get(
            &transaction,
            session_id,
            &compaction.thread_id,
            &compaction.id,
            i64::MAX,
        )?;
        let Some(previous) = previous.filter(|row| row.exchange_id.as_deref() == Some(exchange_id))
        else {
            return Ok(None);
        };
        let owner = ExchangeOwner {
            session_id,
            exchange_id,
        };
        let edit = retain_exchange_observation(
            &transaction,
            owner,
            None,
            Some(previous),
            compaction,
            now_ms,
        )?;
        transaction.commit()?;
        Ok(Some(edit))
    }

    /// Record the host attempt inside the original exchange after collection has parked it.
    pub(crate) fn open_indexed_restart_compaction(
        &mut self,
        exchange: &Exchange,
        compaction: &Compaction,
        now: i64,
    ) -> Result<()> {
        self.verify_committed_exchange(exchange)?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let owner = super::exchange::ExchangeOwner {
            session_id: &exchange.session_id,
            exchange_id: &exchange.id,
        };
        let parked: bool = transaction.query_row(
            "SELECT EXISTS(SELECT 1 FROM exchange WHERE session_id = ?1 AND id = ?2 AND state = 1)",
            params![owner.session_id, owner.exchange_id],
            |row| row.get(0),
        )?;
        ensure!(
            parked
                && owner.disposition(&transaction, i64::MAX)?
                    == crate::exchange::HistoryDisposition::Current,
            "compaction no longer owns the interrupted exchange"
        );
        let scope = Scope {
            session_id: owner.session_id,
            exchange_id: Some(owner.exchange_id),
            turn_id: exchange
                .turn
                .last()
                .map(|turn| turn.provider().scope.turn_id.as_str()),
        };
        let item = ExchangeNode::compaction_id(&exchange.id, compaction);
        retain_item(&transaction, scope, Some(&item), compaction.clone(), now)?;
        transaction.commit()?;
        Ok(())
    }

    /// Read an exact host-owned restart compaction without loading its exchange.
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

    /// Apply native progress or a terminal result to the original host-owned restart attempt.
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
        retain_item(
            &transaction,
            scope,
            Some(&attempt.item_id),
            compaction.clone(),
            now,
        )?;
        transaction.commit()?;
        Ok(true)
    }

    /// Settle outstanding root compaction observations after losing native completion evidence.
    pub(crate) fn unconfirm_indexed_root_compactions(
        &mut self,
        session: &str,
        thread: &str,
        now: i64,
    ) -> Result<()> {
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let running = {
            let mut statement = transaction.prepare_cached(
                "SELECT observed.item_id, observed.exchange_id, observed.turn_id, observed.details
                 FROM session_event AS observed
                 WHERE observed.session_id = ?1 AND json_extract(observed.details, '$.thread_id') = ?2
                   AND observed.kind IN ('compaction_started', 'compaction_finished', 'compaction_updated')
                   AND json_extract(observed.details, '$.state') = 'running'
                   AND (observed.exchange_id IS NULL OR EXISTS (SELECT 1 FROM exchange AS owner
                       WHERE owner.session_id = ?1 AND owner.id = observed.exchange_id AND owner.state = 1))
                   AND observed.event_id = (SELECT latest.event_id FROM session_event AS latest
                       WHERE latest.session_id = ?1 AND latest.item_id = observed.item_id
                         AND latest.kind IN ('compaction_started', 'compaction_finished', 'compaction_updated')
                       ORDER BY latest.event_id DESC LIMIT 1)",
            )?;
            statement
                .query_map(params![session, thread], |row| {
                    Ok((
                        row.get::<_, String>(0)?,
                        read_optional_id(row, 1)?,
                        read_optional_id(row, 2)?,
                        row.get::<_, String>(3)?,
                    ))
                })?
                .collect::<rusqlite::Result<Vec<_>>>()?
        };
        for (item, exchange, turn, details) in running {
            let mut compaction: Compaction = serde_json::from_str(&details)?;
            if let Some(exchange) = exchange.as_deref()
                && item != ExchangeNode::compaction_id(exchange, &compaction)
            {
                continue;
            }
            compaction.state = CompactionState::Unconfirmed;
            compaction.completed_at_ms = Some(now.max(compaction.started_at_ms.unwrap_or(now)));
            if exchange.is_none() {
                compaction.result.error.get_or_insert_with(|| {
                    forge_provider_api::ProviderFailure::new(
                        forge_provider_api::ProviderOperation::ThreadCompact,
                        forge_provider_api::ProviderFailureKind::Transport,
                    )
                    .at_phase(
                        forge_provider_api::ProviderPhase::Observation,
                        forge_provider_api::FailureDisposition::Uncertain,
                    )
                });
            }
            let scope = Scope {
                session_id: session,
                exchange_id: exchange.as_deref(),
                turn_id: turn.as_deref(),
            };
            retain_item(&transaction, scope, Some(&item), compaction, now)?;
        }
        transaction.commit()?;
        Ok(())
    }

    /// Find automatic compaction's newest started local turn and its existing native compaction.
    pub(crate) fn indexed_automatic_compaction_source(
        &self,
        session_id: &str,
    ) -> Result<Option<(String, bool)>> {
        self.read_snapshot(|| {
            let range = lineage::VisibleRange { session_id: session_id.into(), through_event_id: i64::MAX };
            let Some(opening) = lineage::newest_exchange_opening(&self.connection, &[range])? else {
                return Ok(None);
            };
            let turn: Option<String> = self.connection.query_row(
                "SELECT requested.turn_id FROM session_event AS requested
                 WHERE requested.session_id = ?1 AND requested.exchange_id = ?2 AND requested.kind = 'turn_requested'
                 AND EXISTS (SELECT 1 FROM session_event AS timing
                     WHERE timing.session_id = ?1 AND timing.exchange_id = ?2 AND timing.turn_id = requested.turn_id
                       AND timing.kind = 'turn_timing' AND json_extract(timing.details, '$.native_started_at_ms') IS NOT NULL)
                 ORDER BY requested.event_id DESC LIMIT 1",
                params![session_id, opening.exchange_id], |row| read_id(row, 0),
            ).optional()?;
            let Some(turn) = turn else { return Ok(None); };
            let native_compacted: bool = self.connection.query_row(
                "SELECT EXISTS (SELECT 1 FROM session_event AS observed
                 WHERE observed.session_id = ?1 AND observed.exchange_id = ?2 AND observed.exchange_id IS NOT NULL
                   AND observed.kind IN ('compaction_started', 'compaction_finished', 'compaction_updated')
                   AND json_extract(observed.details, '$.state') IN ('running', 'completed')
                   AND observed.event_id = (SELECT latest.event_id FROM session_event AS latest
                       WHERE latest.session_id = ?1 AND latest.item_id = observed.item_id
                         AND latest.kind IN ('compaction_started', 'compaction_finished', 'compaction_updated')
                       ORDER BY latest.event_id DESC LIMIT 1))",
                params![session_id, opening.exchange_id], |row| row.get(0),
            )?;
            Ok(Some((turn, native_compacted)))
        })
    }

    /// Return the original exchange scope of an indexed native compaction operation.
    pub(in crate::storage) fn event_exchange_compaction_owner(
        &self,
        session_id: &str,
        thread_id: &str,
        operation_id: &str,
    ) -> Result<Option<String>> {
        Ok(get(
            &self.connection,
            session_id,
            thread_id,
            operation_id,
            i64::MAX,
        )?
        .and_then(|retained| retained.exchange_id))
    }

    /// Retain session compaction metadata and keep its summary in the content stream.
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
        retain_item(
            &transaction,
            Scope {
                session_id: &event.session_id,
                exchange_id: None,
                turn_id: None,
            },
            Some(&event.id),
            compaction.clone(),
            event.created_at_ms,
        )?;
        transaction.commit()?;
        Ok(())
    }

    /// Resolve a session compaction by the provider identity without reading its summary.
    pub(in crate::storage) fn load_event_session_compaction(
        &self,
        session_id: &str,
        thread_id: &str,
        operation_id: &str,
    ) -> Result<Option<SessionEventRecord>> {
        self.read_snapshot(|| {
            let retained = get(
                &self.connection,
                session_id,
                thread_id,
                operation_id,
                i64::MAX,
            )?;
            let Some(retained) = retained.filter(|retained| retained.exchange_id.is_none()) else {
                return Ok(None);
            };
            self.read_event_session_compaction_item(session_id, &retained.item_id)
        })
    }

    /// Resolve each root compaction's current state without opening a summary stream.
    pub(in crate::storage) fn event_newest_session_compaction(
        &self,
        session_id: &str,
    ) -> Result<Option<i64>> {
        Ok(self.connection.query_row(
            "SELECT max(coalesce(json_extract(latest.details, '$.started_at_ms'), first.occurred_at_ms))
             FROM session_event AS first
             JOIN session_event AS latest ON latest.event_id = (
                 SELECT saved.event_id FROM session_event AS saved
                 WHERE saved.session_id = first.session_id AND saved.item_id = first.item_id
                   AND saved.exchange_id IS NULL
                   AND saved.kind IN ('compaction_started', 'compaction_finished', 'compaction_updated')
                 ORDER BY saved.event_id DESC LIMIT 1
             )
             WHERE first.session_id = ?1 AND first.exchange_id IS NULL
               AND first.kind IN ('compaction_started', 'compaction_finished')
               AND json_extract(latest.details, '$.state') IN ('completed', 'unconfirmed')",
            [session_id],
            |row| row.get(0),
        )?)
    }

    pub(in crate::storage) fn read_event_session_compaction_item(
        &self,
        session_id: &str,
        item_id: &str,
    ) -> Result<Option<SessionEventRecord>> {
        let row: Option<(i64, String)> = self.connection.query_row(
            "SELECT (SELECT occurred_at_ms FROM session_event AS opened
                     WHERE opened.session_id = ?1 AND opened.item_id = ?2
                       AND opened.kind IN ('compaction_started', 'compaction_finished', 'compaction_updated')
                     ORDER BY opened.event_id LIMIT 1), details
             FROM session_event WHERE session_id = ?1 AND item_id = ?2 AND exchange_id IS NULL
               AND kind IN ('compaction_started', 'compaction_finished', 'compaction_updated')
             ORDER BY event_id DESC LIMIT 1",
            params![session_id, item_id],
            |row| Ok((row.get(0)?, row.get(1)?)),
        ).optional()?;
        row.map(|(created_at_ms, details)| {
            Ok(SessionEventRecord {
                id: item_id.to_owned(),
                session_id: session_id.to_owned(),
                owner: TimelineOwner::session(session_id),
                created_at_ms,
                detail: SessionEventKind::Compaction {
                    compaction: serde_json::from_str(&details)?,
                },
            })
        })
        .transpose()
    }
}

fn retain_exchange_observation(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    original_turn_id: Option<&str>,
    previous: Option<Retained>,
    incoming: &Compaction,
    now_ms: i64,
) -> Result<RetainedCompaction> {
    let summary = match previous
        .as_ref()
        .and_then(|row| row.summary_stream_id.as_deref())
    {
        Some(stream) => Some(String::from_utf8(
            content::read_bytes(connection, stream, 0, usize::MAX)?.content,
        )?),
        None => None,
    };
    let (predecessor, turn_id) = match previous {
        Some(mut row) => {
            row.compaction.result.summary_content.clone_from(&summary);
            (
                CompactionPredecessor::Existing(Box::new(row.compaction)),
                row.turn_id,
            )
        }
        None => (
            CompactionPredecessor::Tail(source::tail_node_id(connection, owner)?),
            original_turn_id.map(str::to_owned),
        ),
    };
    let scope = Scope {
        session_id: owner.session_id,
        exchange_id: Some(owner.exchange_id),
        turn_id: turn_id.as_deref(),
    };
    let mut retained = retain(connection, scope, incoming.clone(), now_ms)?.compaction;
    retained.result.summary_content = summary.or_else(|| incoming.result.summary_content.clone());
    let node = ExchangeNode::observed_compaction(owner.exchange_id, retained, now_ms);
    Ok(RetainedCompaction {
        exchange_id: owner.exchange_id.to_owned(),
        node,
        predecessor,
    })
}

/// Unconfirm running compactions when recovery settles an unfinished exchange.
pub(super) fn unconfirm_detached_exchange(
    transaction: &Connection,
    owner: ExchangeOwner<'_>,
    recovered_at_ms: i64,
) -> Result<()> {
    let mut statement = transaction.prepare_cached(
        "SELECT observed.turn_id, observed.occurred_at_ms, observed.details
         FROM session_event AS observed
         WHERE observed.session_id = ?1 AND observed.exchange_id = ?2 AND observed.exchange_id IS NOT NULL
           AND observed.kind IN ('compaction_started', 'compaction_finished', 'compaction_updated')
           AND json_extract(observed.details, '$.state') = 'running'
           AND NOT EXISTS (
               SELECT 1 FROM session_event AS newer
               WHERE newer.session_id = observed.session_id AND newer.item_id = observed.item_id
                 AND newer.event_id > observed.event_id
                 AND newer.kind IN ('compaction_started', 'compaction_finished', 'compaction_updated')
           )
         ORDER BY observed.event_id",
    )?;
    let running = statement
        .query_map(params![owner.session_id, owner.exchange_id], |row| {
            Ok((
                read_optional_id(row, 0)?,
                row.get::<_, i64>(1)?,
                row.get::<_, String>(2)?,
            ))
        })?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    for (turn_id, observed_at_ms, details) in running {
        let mut compaction: Compaction = serde_json::from_str(&details)?;
        compaction.state = CompactionState::Unconfirmed;
        compaction.completed_at_ms =
            Some(observed_at_ms.max(compaction.started_at_ms.unwrap_or(observed_at_ms)));
        let scope = Scope {
            session_id: owner.session_id,
            exchange_id: Some(owner.exchange_id),
            turn_id: turn_id.as_deref(),
        };
        retain(transaction, scope, compaction, recovered_at_ms)?;
    }
    Ok(())
}

/// Read compaction introductions and their most recent visible revisions in source order.
pub(super) fn visible_exchange_compactions(
    connection: &Connection,
    owner: super::exchange::ExchangeOwner<'_>,
    cutoff: i64,
) -> Result<Vec<ExchangeCompaction>> {
    let mut statement = connection.prepare_cached(
        "SELECT first.event_id, first.occurred_at_ms, latest.details, latest.stream_id
         FROM session_event AS first JOIN session_event AS latest ON latest.event_id = (
             SELECT candidate.event_id FROM session_event AS candidate
             WHERE candidate.session_id = ?1 AND candidate.item_id = first.item_id AND candidate.event_id <= ?3
               AND candidate.kind IN ('compaction_started', 'compaction_finished', 'compaction_updated')
             ORDER BY candidate.event_id DESC LIMIT 1)
         WHERE first.session_id = ?1 AND first.exchange_id = ?2 AND first.exchange_id IS NOT NULL
           AND first.kind IN ('compaction_started', 'compaction_finished', 'compaction_updated')
           AND first.kind != 'compaction_updated' AND first.event_id <= ?3
         ORDER BY first.event_id",
    )?;
    statement
        .query_map(
            params![owner.session_id, owner.exchange_id, cutoff],
            |row| {
                Ok((
                    row.get(0)?,
                    row.get(1)?,
                    row.get::<_, String>(2)?,
                    row.get(3)?,
                ))
            },
        )?
        .map(|row| {
            let (position, occurred_at_ms, details, summary_stream_id) = row?;
            Ok(ExchangeCompaction {
                position,
                occurred_at_ms,
                compaction: serde_json::from_str(&details)?,
                summary_stream_id,
            })
        })
        .collect()
}

fn restart_attempt(
    connection: &Connection,
    session: &str,
    exchange: &str,
    compaction: &Compaction,
) -> Result<Option<Retained>> {
    let item = ExchangeNode::compaction_id(exchange, compaction);
    Ok(get(
        connection,
        session,
        &compaction.thread_id,
        &compaction.id,
        i64::MAX,
    )?
    .filter(|attempt| attempt.exchange_id.as_deref() == Some(exchange) && attempt.item_id == item))
}

/// Seek a native compaction's latest evidence at the selected history cutoff.
pub(super) fn get(
    connection: &Connection,
    session_id: &str,
    native_thread_id: &str,
    native_operation_id: &str,
    cutoff: i64,
) -> Result<Option<Retained>> {
    let row: Option<(i64, String, Option<String>, Option<String>, String, Option<String>)> = connection.query_row(
        "SELECT event_id, item_id, exchange_id, turn_id, details, stream_id FROM session_event
         WHERE session_id = ?1 AND json_extract(details, '$.thread_id') = ?2 AND json_extract(details, '$.id') = ?3
             AND kind IN ('compaction_started', 'compaction_finished', 'compaction_updated') AND event_id <= ?4
         ORDER BY event_id DESC LIMIT 1",
        params![session_id, native_thread_id, native_operation_id, cutoff],
        |row| Ok((row.get(0)?, row.get(1)?, read_optional_id(row, 2)?, read_optional_id(row, 3)?, row.get(4)?, row.get(5)?)),
    ).optional()?;
    row.map(
        |(event_id, item_id, exchange_id, turn_id, details, summary_stream_id)| {
            Ok(Retained {
                event_id,
                item_id,
                exchange_id,
                turn_id,
                compaction: serde_json::from_str(&details)?,
                summary_stream_id,
            })
        },
    )
    .transpose()
}

fn validate_scope(connection: &Connection, scope: Scope<'_>) -> Result<()> {
    let Some(turn_id) = scope.turn_id else {
        return Ok(());
    };
    let exchange_id = scope
        .exchange_id
        .context("compaction turn has no exchange")?;
    let owns_turn: bool = connection.query_row(
        "SELECT EXISTS (SELECT 1 FROM session_event WHERE turn_id = ?1 AND kind = 'turn_requested'
             AND exchange_id = ?2 AND session_id = ?3)",
        params![turn_id, exchange_id, scope.session_id],
        |row| row.get(0),
    )?;
    ensure!(owns_turn, "compaction has no admitted turn");
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::SessionStore;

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
             VALUES (1, 1, 1, 'mock', 2, 3), (2, 1, 0, 'mock', 4, NULL);
             INSERT INTO session_event (session_id, exchange_id, turn_id, kind, occurred_at_ms, details) VALUES
                 ('session', 1, NULL, 'exchange_opened', 1, '{}'),
                 ('session', 1, 1, 'turn_requested', 2, '{}'),
                 ('session', 1, 1, 'turn_timing', 3, '{\"native_started_at_ms\":3}'),
                 ('session', 1, 2, 'turn_requested', 4, '{}');",
        )?;
        assert_eq!(
            store.indexed_automatic_compaction_source(session)?,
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
        retain(&transaction, scope, compaction.clone(), 5)?;
        transaction.commit()?;
        assert_eq!(
            store
                .exchange_compaction_owner(session, "native-thread", "native-compact", None)?
                .as_deref(),
            Some("1")
        );
        assert_eq!(
            store.indexed_automatic_compaction_source(session)?,
            Some(("1".into(), true))
        );

        compaction.state = CompactionState::Failed;
        compaction.completed_at_ms = Some(6);
        let transaction = store.connection.transaction()?;
        retain(&transaction, scope, compaction, 6)?;
        transaction.commit()?;
        assert_eq!(
            store.indexed_automatic_compaction_source(session)?,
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
        let retained = get(
            store.connection(),
            session_id,
            thread.as_str(),
            "native-operation",
            i64::MAX,
        )?
        .context("missing retained compaction evidence")?;
        let stream_id = retained
            .summary_stream_id
            .context("missing compaction summary stream")?;
        assert_eq!(
            content::read_characters(store.connection(), &stream_id, 0, 20)?.content,
            "compact summary"
        );
        Ok(())
    }
}
