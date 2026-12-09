use std::{cmp::Reverse, collections::BTreeMap};

use anyhow::{Context, Result, ensure};
use forge_provider_api::turn::TurnOutcome;
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};

use crate::{
    exchange::{ExchangeOutcome, ExchangeState},
    storage::{DetachedExchangeClose, ExchangeCloseIntent, SqliteStore},
};

use super::{
    admission::{read_id, row_id},
    check, compaction, delegation, exchange, question, session,
    state_code::StateCode,
    turn::{self, InterruptionCause, TurnFinish, TurnOwner},
};

impl SqliteStore {
    /// Close detached execution under the replacement owner's session and child leases.
    pub(in crate::storage) fn recover_event_work(
        &mut self,
        session_id: &str,
        now_ms: i64,
    ) -> Result<()> {
        ensure!(
            self.session_lock.contains_key(session_id),
            "recovery requires the session lock"
        );

        // Acquire all affected owners before changing any saved execution.
        let children = delegation::managed_child_ids(&self.connection, session_id)?;
        let _child_leases = children
            .iter()
            .map(|child| self.acquire_runtime_lock(child))
            .collect::<Result<Vec<_>>>()?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let row =
            session::get(&transaction, session_id)?.context("recovery session is unavailable")?;
        ensure!(!row.deleted, "recovery session is deleted");

        // Resolve inherited Stops and assignment depth from parents before settling any rows.
        let mut exchanges = Vec::new();
        for owner in std::iter::once(session_id).chain(children.iter().map(String::as_str)) {
            exchanges.extend(detached_exchanges(&transaction, owner)?);
        }
        exchanges.sort_unstable_by_key(|exchange| exchange.id);
        let mut assignments = BTreeMap::<i64, (usize, bool)>::new();
        for exchange in &mut exchanges {
            let parent = exchange.parent_id.and_then(|id| assignments.get(&id));
            let depth = parent.map_or(0, |(depth, _)| depth + 1);
            exchange.stopped = exchange.close_cause.as_deref() == Some("stopped")
                || exchange.parent_stopped
                || parent.is_some_and(|(_, stopped)| *stopped);
            assignments.insert(exchange.id, (depth, exchange.stopped));
            if exchange.stopped && exchange.close_cause.is_none() {
                exchange::runtime::write_close_cause(
                    &transaction,
                    exchange::ExchangeOwner {
                        session_id: &exchange.session_id,
                        exchange_id: &exchange.id.to_string(),
                    },
                    InterruptionCause::Stopped,
                )?;
            }
        }

        // Settle descendants before their parents and preserve sibling report admission order.
        exchanges
            .sort_unstable_by_key(|exchange| (Reverse(assignments[&exchange.id].0), exchange.id));
        for exchange in &exchanges {
            let exchange_id = exchange.id.to_string();
            let owner = exchange::ExchangeOwner {
                session_id: &exchange.session_id,
                exchange_id: &exchange_id,
            };
            let cause = if exchange.stopped {
                InterruptionCause::Stopped
            } else {
                InterruptionCause::OwnerLost
            };
            let intent = exchange.intent.unwrap_or(ExchangeCloseIntent {
                outcome: ExchangeCloseIntent::detached_outcome(exchange.intent, exchange.stopped),
                occurred_at_ms: now_ms,
            });
            if !exchange.stopped && exchange.close_cause.is_none() && exchange.intent.is_none() {
                exchange::runtime::write_close_cause(&transaction, owner, cause)?;
            }
            settle_owned_rows(
                &transaction,
                &self.objects,
                owner,
                cause,
                intent.occurred_at_ms,
            )
            .with_context(|| format!("settle detached exchange {exchange_id}"))?;

            if exchange.baseline_checkpoint_id.is_some() {
                ensure!(
                    exchange.session_id == session_id,
                    "child exchange {} unexpectedly owns a workspace baseline",
                    exchange.id
                );
                exchange::runtime::write_close_intent(&transaction, owner, &intent)?;
                continue;
            }
            write_detached_summary(&transaction, exchange.id, intent.outcome, None)?;
            exchange::runtime::write_close(&transaction, owner, &intent, None)?;
            if exchange.parent_id.is_some() {
                delegation::publish_recovered_assignment(
                    &transaction,
                    owner,
                    intent.outcome,
                    intent.occurred_at_ms,
                )?;
            }
        }

        // Close surviving background rows from already closed exchanges by their original keys.
        for owner in std::iter::once(session_id).chain(children.iter().map(String::as_str)) {
            interrupt_remaining_background(&transaction, owner, now_ms)?;
            compaction::unconfirm_detached_session(&transaction, owner)?;
        }

        // Revoke the previous workflow permit before the new owner can admit a prompt.
        if let Some(task) = row.task {
            let paused = crate::storage::task::pause_recovered_task(&task)?;
            if let (
                crate::task::WorkflowSnapshot::Implement {
                    execution: previous,
                },
                crate::task::WorkflowSnapshot::Implement { execution },
            ) = (&task.workflow, &paused.workflow)
                && execution.record.state != previous.record.state
            {
                Self::plan_execution_write(
                    &transaction,
                    &execution.record,
                    Some(&previous.record),
                )?;
            }
            session::set_task(&transaction, session_id, Some(&paused), now_ms)?;
        }
        transaction.commit()?;
        Ok(())
    }

    /// Get the saved checkpoint operations staged for the attached session.
    pub(crate) fn detached_checkpoint_closes(
        &self,
        session_id: &str,
    ) -> Result<Vec<DetachedExchangeClose>> {
        let mut closes = Vec::new();
        for exchange in detached_exchanges(&self.connection, session_id)? {
            if let Some(baseline_checkpoint_id) = exchange.baseline_checkpoint_id {
                let intent = exchange
                    .intent
                    .context("detached exchange has no close intent")?;
                closes.push(DetachedExchangeClose {
                    exchange_id: exchange.id,
                    baseline_checkpoint_id,
                    intent,
                });
            }
        }
        Ok(closes)
    }

    /// Commit recovered workspace evidence, summary, and outcome under the saved exchange ID.
    pub(crate) fn commit_detached_checkpoint(
        &mut self,
        session_id: &str,
        close: &DetachedExchangeClose,
        checkpoint: &crate::checkpoint::CheckpointRecord,
        patch: &str,
    ) -> Result<()> {
        ensure!(
            self.session_lock.contains_key(session_id),
            "recovery requires the session lock"
        );
        ensure!(
            checkpoint.session_id == session_id,
            "detached checkpoint crosses session ownership"
        );
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let matches: bool = transaction.query_row(
            "SELECT EXISTS (
                SELECT 1 FROM exchange WHERE session_id = ?1 AND id = ?2
                  AND baseline_checkpoint_id = ?3 AND close_intent_json = ?4
             )",
            params![
                session_id,
                close.exchange_id,
                close.baseline_checkpoint_id,
                serde_json::to_string(&close.intent)?
            ],
            |row| row.get(0),
        )?;
        ensure!(matches, "detached checkpoint lost its saved close intent");
        crate::storage::ownership::require_saved_descendants(
            &transaction,
            session_id,
            close.exchange_id,
        )?;

        let checkpoint_id =
            super::artifact::checkpoint_put(&transaction, &self.objects, checkpoint)?;
        write_detached_summary(
            &transaction,
            close.exchange_id,
            close.intent.outcome,
            Some(super::checkpoint::EditsSummary::from_patch(patch)),
        )?;
        let exchange_id = close.exchange_id.to_string();
        exchange::runtime::write_close(
            &transaction,
            exchange::ExchangeOwner {
                session_id,
                exchange_id: &exchange_id,
            },
            &close.intent,
            Some(&checkpoint_id),
        )?;
        transaction.commit()?;
        Ok(())
    }
}

struct DetachedExchange {
    id: i64,
    session_id: String,
    parent_id: Option<i64>,
    close_cause: Option<String>,
    stopped: bool,
    parent_stopped: bool,
    baseline_checkpoint_id: Option<String>,
    intent: Option<ExchangeCloseIntent>,
}

/// Read retained active timing without adding the interval since the last owner exited.
pub(super) fn detached_elapsed_ms(connection: &Connection, exchange_id: i64) -> Result<u64> {
    Ok(connection.query_row(
        "SELECT max(observed_elapsed_ms, coalesce((
            SELECT sum(observed_duration_ms) FROM turn WHERE exchange_id = ?1
         ), 0)) FROM exchange WHERE id = ?1",
        [exchange_id],
        |row| row.get(0),
    )?)
}

fn detached_exchanges(connection: &Connection, session_id: &str) -> Result<Vec<DetachedExchange>> {
    let mut query = connection.prepare_cached(
        "SELECT work.id, work.assigning_exchange_id, work.close_cause,
                coalesce(parent.close_cause = 'stopped', 0), work.baseline_checkpoint_id,
                work.close_intent_json
         FROM exchange AS work LEFT JOIN exchange AS parent ON parent.id = work.assigning_exchange_id
         WHERE work.session_id = ?1 AND work.state IN (?2, ?3) ORDER BY work.id",
    )?;
    let mut rows = query.query(params![
        session_id,
        StateCode(ExchangeState::Queued),
        StateCode(ExchangeState::Running),
    ])?;
    let mut exchanges = Vec::new();
    while let Some(row) = rows.next()? {
        let intent: Option<String> = row.get(5)?;
        exchanges.push(DetachedExchange {
            id: row.get(0)?,
            session_id: session_id.to_owned(),
            parent_id: row.get(1)?,
            close_cause: row.get(2)?,
            stopped: false,
            parent_stopped: row.get(3)?,
            baseline_checkpoint_id: row.get(4)?,
            intent: intent.as_deref().map(serde_json::from_str).transpose()?,
        });
    }
    Ok(exchanges)
}

fn settle_owned_rows(
    connection: &Connection,
    objects: &crate::storage::objects::ObjectStore,
    owner: exchange::ExchangeOwner<'_>,
    cause: InterruptionCause,
    occurred_at_ms: i64,
) -> Result<()> {
    use turn::record::Lifecycle;

    let exchange_id = row_id(owner.exchange_id)?;
    let mut query = connection.prepare_cached(
        "SELECT id, requested_at_ms, started_at_ms, observed_duration_ms, reported_duration_ms
         FROM turn WHERE exchange_id = ?1 AND state IN (?2, ?3) ORDER BY id",
    )?;
    let turns = query
        .query_map(
            params![
                exchange_id,
                StateCode(Lifecycle::Requested),
                StateCode(Lifecycle::Running)
            ],
            |row| {
                Ok((
                    read_id(row, 0)?,
                    row.get::<_, i64>(1)?,
                    row.get::<_, Option<i64>>(2)?,
                    row.get::<_, Option<u64>>(3)?,
                    row.get::<_, Option<u64>>(4)?,
                ))
            },
        )?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    for (turn_id, requested_at_ms, started_at_ms, observed_duration_ms, reported_duration_ms) in
        turns
    {
        let observed_duration_ms = match (observed_duration_ms, started_at_ms) {
            (None, Some(started_at_ms)) => {
                last_turn_observation(connection, exchange_id, row_id(&turn_id)?)?.map(
                    |observed_at_ms| {
                        observed_at_ms
                            .saturating_sub(started_at_ms)
                            .max(0)
                            .unsigned_abs()
                    },
                )
            }
            (retained, _) => retained,
        };
        let finished_at_ms = started_at_ms.unwrap_or(requested_at_ms).saturating_add(
            observed_duration_ms
                .map(i64::try_from)
                .transpose()?
                .unwrap_or(0),
        );
        turn::record::settle(
            connection,
            TurnOwner {
                session_id: owner.session_id,
                exchange_id: owner.exchange_id,
                turn_id: &turn_id,
            },
            finished_at_ms,
            None,
            &TurnFinish {
                outcome: TurnOutcome::Interrupted,
                checkpoint_id: None,
                observed_duration_ms,
                reported_duration_ms,
                cause: Some(cause),
            },
        )?;
    }
    super::message::entity::interrupt_detached_for_exchange(
        connection,
        exchange_id,
        occurred_at_ms,
    )?;
    super::tool::entity::interrupt_detached_for_exchange(
        connection,
        exchange_id,
        occurred_at_ms,
        cause,
    )?;
    check::record::interrupt_detached_for_exchange(
        connection,
        objects,
        owner,
        cause == InterruptionCause::Stopped,
        occurred_at_ms,
    )?;
    question::retire_detached_for_exchange(connection, owner)?;
    compaction::unconfirm_detached_exchange(connection, owner)?;
    Ok(())
}

fn last_turn_observation(
    connection: &Connection,
    exchange_id: i64,
    turn_id: i64,
) -> Result<Option<i64>> {
    Ok(connection
        .prepare_cached(
            "SELECT max(observed_at_ms) FROM (
             SELECT coalesce(finished_at_ms, display_at_ms) AS observed_at_ms
             FROM exchange_text WHERE turn_id = ?2
             UNION ALL
             SELECT coalesce(completed_at_ms, started_at_ms, display_at_ms)
             FROM tool_call WHERE turn_id = ?2
             UNION ALL
             SELECT observed_at_ms FROM compaction WHERE exchange_id = ?1 AND turn_id = ?2
             UNION ALL
             SELECT display_at_ms FROM steer WHERE exchange_id = ?1 AND turn_id = ?2
             UNION ALL
             SELECT display_at_ms FROM skill_read WHERE exchange_id = ?1 AND turn_id = ?2
             UNION ALL
             SELECT display_at_ms FROM instruction_read WHERE exchange_id = ?1 AND turn_id = ?2
             UNION ALL
             SELECT display_at_ms FROM notice
             WHERE exchange_id = ?1 AND turn_id = ?2 AND retired_at_ms IS NULL
             UNION ALL
             SELECT display_at_ms FROM question WHERE exchange_id = ?1 AND asking_turn_id = ?2
             UNION ALL
             SELECT json_extract(report.value, '$.observed_at_ms')
             FROM turn JOIN json_each(turn.usage_reports_json) AS report
             WHERE turn.id = ?2
         )",
        )?
        .query_row(params![exchange_id, turn_id], |row| row.get(0))?)
}

fn interrupt_remaining_background(
    connection: &Connection,
    session_id: &str,
    occurred_at_ms: i64,
) -> Result<()> {
    let mut query = connection.prepare_cached(
        "SELECT id FROM tool_call
         WHERE session_id = ?1 AND background = 1 AND outcome IS NULL",
    )?;
    let ids = query
        .query_map([session_id], |row| row.get(0))?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    for id in ids {
        super::tool::entity::interrupt_detached(
            connection,
            id,
            occurred_at_ms,
            InterruptionCause::OwnerLost,
        )?;
    }
    Ok(())
}

fn write_detached_summary(
    connection: &Connection,
    exchange_id: i64,
    outcome: ExchangeOutcome,
    edits: Option<super::checkpoint::EditsSummary>,
) -> Result<()> {
    use super::{
        activity::{TextKind, ToolOutcome},
        checkpoint::EditsSummary,
        exchange_summary::record::CompletedExchangeSummary,
    };

    let mut summary = CompletedExchangeSummary::new(exchange_id, outcome);
    summary.exchange_elapsed_ms = Some(detached_elapsed_ms(connection, exchange_id)?);
    connection.query_row(
        "SELECT CASE WHEN opening_stream_id IS NOT NULL THEN coalesce(
            (SELECT byte_offset + length(bytes) FROM content_chunk
             WHERE stream_id = exchange.opening_stream_id ORDER BY byte_offset DESC LIMIT 1), 0) END,
            (SELECT access_label FROM turn WHERE exchange_id = ?1 ORDER BY id LIMIT 1)
         FROM exchange WHERE id = ?1",
        [exchange_id],
        |row| {
            summary.opening_text_end_byte = row.get(0)?;
            summary.opening_access_label = row.get(1)?;
            Ok(())
        },
    )?;
    connection.query_row(
        "SELECT sum(input_tokens), sum(cached_input_tokens), sum(output_tokens), sum(credits_used)
         FROM turn WHERE exchange_id = ?1",
        [exchange_id],
        |row| {
            summary.token_input_count = row.get(0)?;
            summary.token_cached_input_count = row.get(1)?;
            summary.token_output_count = row.get(2)?;
            summary.credits_used = row.get(3)?;
            Ok(())
        },
    )?;
    connection.query_row(
        "SELECT count(*), count(CASE WHEN outcome = ?2 THEN 1 END),
                count(CASE WHEN outcome = ?3 THEN 1 END), count(CASE WHEN outcome = ?4 THEN 1 END),
                sum(duration_ms)
         FROM tool_call WHERE exchange_id = ?1",
        params![
            exchange_id,
            StateCode(ToolOutcome::Succeeded),
            StateCode(ToolOutcome::Failed),
            StateCode(ToolOutcome::Denied)
        ],
        |row| {
            summary.tool_count = row.get(0)?;
            summary.tool_success_count = row.get(1)?;
            summary.tool_failure_count = row.get(2)?;
            summary.tool_denial_count = row.get(3)?;
            summary.tool_duration_ms = row.get(4)?;
            Ok(())
        },
    )?;
    connection
        .query_row(
            "SELECT stream_id, text_end_byte, display_at_ms FROM exchange_text
         WHERE exchange_id = ?1 AND kind = ?2 AND state = 1
         ORDER BY display_at_ms DESC, id DESC LIMIT 1",
            params![exchange_id, StateCode(TextKind::EarlierAnswer)],
            |row| {
                summary.response_stream_id = row.get(0)?;
                summary.response_text_end_byte = row.get(1)?;
                summary.response_at_ms = row.get(2)?;
                Ok(())
            },
        )
        .optional()?;

    if let Some(edits) = edits {
        match edits {
            EditsSummary::Compared {
                files,
                additions,
                deletions,
            } => {
                summary.file_changed_count = Some(u64::try_from(files)?);
                summary.file_added_line_count = Some(u64::try_from(additions)?);
                summary.file_deleted_line_count = Some(u64::try_from(deletions)?);
            }
            EditsSummary::Unavailable { kind, reason } => {
                summary.file_edits_unavailable_reason = Some(kind);
                summary.file_edits_diagnostic = Some(reason);
            }
        }
    }
    super::exchange_summary::apply_sections(connection, &mut summary)?;
    summary.write_row(connection)
}

#[cfg(test)]
mod tests {
    use forge_provider_api::{
        AgentMessageRole, AgentMessageStart, CheckpointId, ItemId, ItemStart,
        MessageClassification, turn::TurnCompletionReason,
    };
    use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

    use crate::{checkpoint::CheckpointRecord, session::SessionStore};

    use super::*;

    /// Verify that recovery closes old IDs directly and leaves accepted input for the new owner.
    #[test]
    fn owner_reopen_closes_from_owned_rows_without_replaying_lifecycle() -> Result<()> {
        let directory = tempfile::tempdir()?;
        let mut store = SqliteStore::open(directory.path())?;
        for session in ["session", "unrelated"] {
            store.save_session(&crate::storage::test::session(session, "/workspace"))?;
        }
        let capture = |head: &str, created_at_ms| CheckpointRecord {
            id: head.into(),
            session_id: "session".into(),
            workspace: "/workspace".into(),
            head: head.into(),
            tree: None,
            retained: None,
            file: Vec::new(),
            deleted: Vec::new(),
            checkout: Default::default(),
            excluded: Default::default(),
            created_at_ms,
        };
        let objects = store.objects.clone();
        let transaction = store.connection_mut().transaction()?;
        let baseline_id = super::super::artifact::checkpoint_put(
            &transaction,
            &objects,
            &capture("baseline", 10),
        )?;
        let intended = ExchangeCloseIntent {
            outcome: ExchangeOutcome::Failed,
            occurred_at_ms: 117,
        };
        transaction.execute(
            "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, baseline_checkpoint_id,
                                   observed_elapsed_ms, close_intent_json)
             VALUES (1, 'session', 1, 100, 0, ?1, 17, ?2)",
            params![baseline_id, serde_json::to_string(&intended)?],
        )?;
        transaction.execute_batch(
            "INSERT INTO session (id, workspace_path, name, session_type, parent_id,
                                  provider, settings, deleted, created_at_ms, updated_at_ms)
             VALUES ('child', '/workspace', 'child', 4, 'session', 'codex', '{}', 0, 100, 100);
             INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, assigning_exchange_id,
                                   assigning_session_id, assignment_operation_id, assignment_cancelled_by, close_cause)
             VALUES (2, 'child', 1, 103, 1, 1, 'session', 'assign', 'user', 'stopped');
             INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
             VALUES (3, 'unrelated', 1, 104, 0);
             INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind)
             VALUES (4, 'session', 3, 50, 63, 0), (5, 'session', 0, 114, NULL, 0);
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, started_at_ms)
             VALUES (1, 1, 'codex', 1, 100, 101), (2, 1, 'codex', 1, 104, 105),
                    (3, 2, 'codex', 1, 103, 104), (4, 3, 'codex', 1, 104, 105);
             UPDATE turn SET reported_duration_ms = 11 WHERE id = 2;
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, finished_at_ms, completion_reason)
             VALUES (5, 4, 'codex', 2, 51, 60, '\"normal\"');
             INSERT INTO tool_call (session_id, exchange_id, turn_id, item_id, display_at_ms, kind, title,
                                    background, duration_ms, output_stream_id, output_end_byte,
                                    completion_output_stream_id, completion_output_end_byte)
             VALUES ('session', 4, 5, 'terminal', 55, 0, 'terminal', 1, 3, 'output', 5, 'output', 3);
             INSERT INTO pending_messages (id, recipient_session_id, payload)
             VALUES ('carried', 'session', X'AABB');
             CREATE TRIGGER guard_unrelated_before_update BEFORE UPDATE ON exchange WHEN OLD.id = 3
             BEGIN SELECT raise(ABORT, 'unrelated exchange changed'); END;
             CREATE TRIGGER guard_unrelated_turn BEFORE UPDATE ON turn WHEN OLD.id = 4
             BEGIN SELECT raise(ABORT, 'unrelated turn changed'); END;
             CREATE TRIGGER guard_child_first BEFORE UPDATE OF state ON exchange WHEN OLD.id = 1
               AND EXISTS(SELECT 1 FROM exchange WHERE id = 2 AND state < 3)
             BEGIN SELECT raise(ABORT, 'parent closed before child'); END;",
        )?;
        for (session_id, exchange_id, turn_id, observed_at_ms) in
            [("session", "1", "2", 117), ("child", "2", "3", 112)]
        {
            let message = crate::turn::Message::from_provider_start(
                turn_id,
                1,
                &ItemId::new("unfinished-message")?,
                &ItemStart::AgentMessage(AgentMessageStart {
                    text: "Partial response".to_owned().into(),
                    classification: MessageClassification::Known(AgentMessageRole::Response),
                }),
                Vec::new(),
                observed_at_ms,
            )?;
            super::super::message::MessageOwner {
                turn: TurnOwner {
                    session_id,
                    exchange_id,
                    turn_id,
                },
                item_id: message.id(),
            }
            .open_entity(&transaction, &message)?;
        }
        let original = TurnFinish {
            outcome: TurnOutcome::Completed {
                stop_reason: TurnCompletionReason::Normal,
            },
            checkpoint_id: Some(CheckpointId::new("confirmed")?),
            observed_duration_ms: Some(2),
            reported_duration_ms: None,
            cause: None,
        };
        assert!(turn::record::settle(
            &transaction,
            TurnOwner {
                session_id: "session",
                exchange_id: "1",
                turn_id: "1"
            },
            103,
            Some(&turn::fixture::collected(&original, 103)?),
            &original,
        )?);
        transaction.commit()?;

        assert!(store.recover_event_work("session", 90_000).is_err());
        store.lock_session("session", "replacement")?;
        store.connection().flush_prepared_statement_cache();
        store
            .connection()
            .authorizer(Some(|context: AuthContext<'_>| match context.action {
                AuthAction::Read {
                    table_name: "session_event" | "session_recovery",
                    ..
                } => Authorization::Deny,
                _ => Authorization::Allow,
            }))?;
        store.connection().execute_batch(
            "CREATE TRIGGER reject_parent_recovery BEFORE UPDATE OF close_intent_json ON exchange
             WHEN NEW.id = 1 BEGIN SELECT raise(ABORT, 'fixture rejects the parent intent'); END;",
        )?;
        let error = store.recover_event_work("session", 90_000).unwrap_err();
        assert!(format!("{error:#}").contains("fixture rejects the parent intent"));
        let child_after_rollback =
            store
                .connection()
                .query_row("SELECT state FROM exchange WHERE id = 2", [], |row| {
                    row.get::<_, StateCode<ExchangeState>>(0)
                })?;
        assert_eq!(child_after_rollback, StateCode(ExchangeState::Running));
        assert!(
            turn::record::retained_finish(
                store.connection(),
                TurnOwner {
                    session_id: "session",
                    exchange_id: "1",
                    turn_id: "2"
                },
            )?
            .is_none()
        );
        store
            .connection()
            .execute_batch("DROP TRIGGER reject_parent_recovery")?;

        store.recover_event_work("session", 90_000)?;
        store.recover_event_work("session", 90_100)?;
        let closes = store.detached_checkpoint_closes("session")?;
        let [close] = closes.as_slice() else {
            anyhow::bail!("expected one staged recovered close")
        };
        assert_eq!(
            (
                close.exchange_id,
                &close.baseline_checkpoint_id,
                close.intent
            ),
            (1, &baseline_id, intended)
        );

        let kept = turn::record::retained_finish(
            store.connection(),
            TurnOwner {
                session_id: "session",
                exchange_id: "1",
                turn_id: "1",
            },
        )?;
        assert_eq!(kept, Some((103, original)));
        for (session_id, exchange_id, turn_id, observed, finished, cause) in [
            ("session", "1", "2", 12, 117, InterruptionCause::OwnerLost),
            ("child", "2", "3", 8, 112, InterruptionCause::Stopped),
        ] {
            let terminal = turn::record::retained_finish(
                store.connection(),
                TurnOwner {
                    session_id,
                    exchange_id,
                    turn_id,
                },
            )?
            .context("detached turn did not settle")?;
            assert_eq!(terminal.0, finished);
            assert_eq!(terminal.1.observed_duration_ms, Some(observed));
            assert_eq!(
                terminal.1.reported_duration_ms,
                (turn_id == "2").then_some(11)
            );
            assert_eq!(terminal.1.cause, Some(cause));
        }
        let queued: (i64, bool) = store.connection().query_row(
            "SELECT count(*), EXISTS(SELECT 1 FROM pending_messages WHERE id = 'carried' AND payload = X'AABB')
             FROM pending_messages WHERE recipient_session_id = 'session'",
            [],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )?;
        assert_eq!(queued, (2, true));
        assert_eq!(
            store
                .connection()
                .query_row("SELECT state FROM exchange WHERE id = 5", [], |row| {
                    row.get::<_, StateCode<ExchangeState>>(0)
                },)?,
            StateCode(ExchangeState::Interrupted)
        );
        let background_timing = store.connection().query_row(
            "SELECT interruption_cause, duration_ms, output_end_byte, completion_output_end_byte
             FROM tool_call WHERE exchange_id = 4 AND turn_id = 5 AND item_id = 'terminal'",
            [],
            |row| {
                Ok((
                    row.get::<_, String>(0)?,
                    row.get::<_, i64>(1)?,
                    row.get::<_, i64>(2)?,
                    row.get::<_, i64>(3)?,
                ))
            },
        )?;
        assert_eq!(background_timing, ("owner_lost".into(), 3, 5, 3));

        store.connection().execute_batch(
            "CREATE TRIGGER reject_recovered_summary BEFORE INSERT ON exchange_summary WHEN NEW.exchange_id = 1
             BEGIN SELECT raise(ABORT, 'fixture rejects the summary'); END;",
        )?;
        let closing = capture("closing", 90_101);
        assert!(
            store
                .commit_detached_checkpoint("session", close, &closing, "")
                .is_err()
        );
        assert_eq!(store.detached_checkpoint_closes("session")?.len(), 1);
        store
            .connection()
            .execute_batch("DROP TRIGGER reject_recovered_summary")?;
        store.commit_detached_checkpoint("session", close, &closing, "")?;
        store.recover_event_work("session", 180_000)?;
        assert!(store.detached_checkpoint_closes("session")?.is_empty());

        let original_row = store.connection().query_row(
            "SELECT exchange.state, closed_at_ms, closing_checkpoint_id, exchange_elapsed_ms
             FROM exchange JOIN exchange_summary ON exchange.id = exchange_summary.exchange_id
             WHERE exchange.id = 1",
            [],
            |row| {
                Ok((
                    row.get::<_, StateCode<ExchangeState>>(0)?.0,
                    row.get::<_, i64>(1)?,
                    row.get::<_, String>(2)?,
                    row.get::<_, u64>(3)?,
                ))
            },
        )?;
        assert_eq!(
            original_row,
            (
                ExchangeState::Failed,
                117,
                store.checkpoint_identity(&closing)?,
                17
            )
        );
        assert_eq!(
            store
                .connection()
                .query_row("SELECT state FROM exchange WHERE id = 2", [], |row| {
                    row.get::<_, StateCode<ExchangeState>>(0)
                },)?,
            StateCode(ExchangeState::Cancelled)
        );
        Ok(())
    }
}
