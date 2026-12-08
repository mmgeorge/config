use std::collections::BTreeMap;

use anyhow::{Context, Result, ensure};
use forge_provider_api::{ToolOutcome, turn::TurnOutcome};
use rusqlite::{Connection, OptionalExtension, Row, TransactionBehavior, params};

use crate::{
    exchange::{ExchangeOutcome, ExchangeState},
    storage::SqliteStore,
};

use super::{
    admission::{read_id, row_id},
    check::{self, CheckRecord},
    compaction, delegation,
    delivery::{self, Delivery, RecoveryBoundary},
    exchange::{self, LocalClose, PendingWork, UnfinishedExchange},
    question::{self, CurrentQuestion},
    session,
    state_code::StateCode,
    tool::{ToolFinish, ToolOwner},
    turn::{InterruptionCause, TurnFinish, TurnOwner},
};

/// Work still owed by the local owner after loading one committed snapshot.
#[derive(Debug)]
pub(super) struct Outstanding {
    pub(super) exchanges: Vec<UnfinishedExchange>,
    pub(super) turns: Vec<DetachedTurn>,
    pub(super) tools: Vec<DetachedTool>,
    pub(super) checks_by_exchange: BTreeMap<String, Vec<CheckRecord>>,
    pub(super) deliveries: Vec<Delivery>,
    pub(super) questions: Vec<CurrentQuestion>,
}

impl Outstanding {
    /// Retain the work that the next owner must seek at this close boundary.
    pub(super) fn pending_work(&self) -> PendingWork {
        PendingWork {
            pending_tool_ids: self
                .tools
                .iter()
                .map(|tool| tool.owner().item_id.to_owned())
                .collect(),
            pending_question_ids: self
                .questions
                .iter()
                .map(|question| question.id.as_str().to_owned())
                .collect(),
            pending_deliveries: self
                .deliveries
                .iter()
                .map(|delivery| delivery.identity.clone())
                .collect(),
        }
    }
}

/// A local turn with a request and no terminal evidence.
#[derive(Debug, Eq, PartialEq)]
pub(super) struct DetachedTurn {
    session_id: String,
    exchange_id: String,
    turn_id: String,
}

impl DetachedTurn {
    /// Address the turn for owner-authorized settlement after provider recovery.
    pub(super) fn owner(&self) -> TurnOwner<'_> {
        TurnOwner {
            session_id: &self.session_id,
            exchange_id: &self.exchange_id,
            turn_id: &self.turn_id,
        }
    }
}

/// A local tool opening whose service still owes terminal evidence.
#[derive(Debug, Eq, PartialEq)]
pub(super) struct DetachedTool {
    turn: DetachedTurn,
    item_id: String,
}

impl DetachedTool {
    /// Address the original operation, even when its exchange already closed.
    pub(super) fn owner(&self) -> ToolOwner<'_> {
        ToolOwner {
            turn: self.turn.owner(),
            item_id: &self.item_id,
        }
    }
}

/// Reconstruct local work without reading tool bodies or replaying old closed exchanges.
///
/// Use one SQLite snapshot. The owner holds the session lock before using these records
/// to settle work, and first reconciles any native terminal evidence it can still obtain.
pub(super) fn outstanding(connection: &Connection, session_id: &str) -> Result<Outstanding> {
    ensure!(
        !connection.is_autocommit(),
        "recovery requires a SQLite snapshot"
    );
    let exchanges = exchange::unfinished_exchanges(connection, session_id)?;
    let close = exchange::latest_local_close(connection, session_id)?;
    let mut tools = if let Some(close) = &close {
        carried_tools(connection, session_id, close)?
    } else {
        Vec::new()
    };
    let deliveries = delivery::recover(
        connection,
        session_id,
        close.as_ref().map(|close| RecoveryBoundary {
            event_id: close.event_id,
            pending: &close.details.pending_deliveries,
        }),
    )?;
    let questions = question::recover(connection, session_id, close.as_ref())?;
    let mut turns = Vec::new();
    let mut checks_by_exchange = BTreeMap::new();

    let mut open_turns = connection.prepare_cached(
        "SELECT requested.session_id, requested.exchange_id, requested.turn_id
         FROM session_event AS requested
         WHERE requested.session_id = ?1 AND requested.exchange_id = ?2
             AND requested.kind = 'turn_requested'
             AND NOT EXISTS (
                 SELECT 1 FROM session_event AS terminal
                 WHERE terminal.turn_id = requested.turn_id AND terminal.kind = 'turn_finished'
             )
         ORDER BY requested.event_id",
    )?;
    let mut open_tools = connection.prepare_cached(
        "SELECT opened.session_id, opened.exchange_id, opened.turn_id, opened.item_id
         FROM session_event AS opened
         WHERE opened.session_id = ?1 AND opened.exchange_id = ?2 AND opened.kind = 'tool_opened'
             AND opened.kind IN (
                 'exchange_opened', 'exchange_finalizing', 'exchange_closed',
                 'turn_requested', 'turn_resolved', 'turn_finished',
                 'tool_opened', 'tool_state_changed', 'tool_finished'
             )
             AND NOT EXISTS (
                 SELECT 1 FROM session_event AS terminal
                 WHERE terminal.session_id = opened.session_id AND terminal.item_id = opened.item_id
                     AND terminal.kind = 'tool_finished'
             )
         ORDER BY opened.event_id",
    )?;
    for exchange in &exchanges {
        let checks = check::outstanding(
            connection,
            exchange::ExchangeOwner {
                session_id,
                exchange_id: &exchange.exchange_id,
            },
        )?;
        if !checks.is_empty() {
            checks_by_exchange.insert(exchange.exchange_id.clone(), checks);
        }
        let arguments = params![session_id, row_id(&exchange.exchange_id)?];
        for turn in open_turns.query_map(arguments, read_turn)? {
            turns.push(turn?);
        }
        for tool in open_tools.query_map(arguments, read_tool)? {
            tools.push(tool?);
        }
    }
    Ok(Outstanding {
        exchanges,
        turns,
        tools,
        checks_by_exchange,
        deliveries,
        questions,
    })
}

/// Settle executions still lacking terminal evidence after the previous owner is gone.
///
/// Call in the replacement owner's write transaction after collecting recoverable native
/// completion evidence. The caller may keep an exchange parked for check or user input
/// and otherwise records finalization and captures any required closing checkpoint.
pub(super) fn interrupt_detached(
    connection: &Connection,
    session_id: &str,
    occurred_at_ms: i64,
) -> Result<Outstanding> {
    let unresolved = outstanding(connection, session_id)?;
    for tool in &unresolved.tools {
        let duration = tool.owner().observed_duration(connection)?;
        tool.owner().finish(
            connection,
            occurred_at_ms,
            &ToolFinish {
                outcome: ToolOutcome::Interrupted,
                observed_duration_ms: duration,
                cause: Some(InterruptionCause::OwnerLost),
            },
        )?;
    }
    for turn in &unresolved.turns {
        let duration = turn
            .owner()
            .timing(connection)?
            .and_then(|(_, timing)| timing.observed_duration_ms);
        let (finished_at, finish) = match turn.owner().collection(connection)? {
            Some(collected) => {
                let result = collected.result();
                (
                    result.completed_at_ms(),
                    TurnFinish {
                        outcome: result.outcome(),
                        checkpoint_id: result.checkpoint_id().cloned(),
                        observed_duration_ms: duration,
                        reported_duration_ms: result.reported_duration_ms(),
                        cause: None,
                    },
                )
            }
            None => (
                occurred_at_ms,
                TurnFinish {
                    outcome: TurnOutcome::Interrupted,
                    checkpoint_id: None,
                    observed_duration_ms: duration,
                    reported_duration_ms: None,
                    cause: Some(InterruptionCause::OwnerLost),
                },
            ),
        };
        turn.owner().finish(connection, finished_at, &finish)?;
    }
    for exchange in &unresolved.exchanges {
        let owner = exchange::ExchangeOwner {
            session_id,
            exchange_id: &exchange.exchange_id,
        };
        compaction::unconfirm_detached_exchange(connection, owner, occurred_at_ms)?;
    }
    Ok(unresolved)
}

impl SqliteStore {
    /// Settle local detached activity after the replacement owner has recovered its process scope.
    pub(in crate::storage) fn recover_event_work(
        &mut self,
        session_id: &str,
        now_ms: i64,
    ) -> Result<()> {
        ensure!(
            self.session_lock.contains_key(session_id),
            "recovery requires the session lock"
        );

        // Claim all child scopes before collecting any processes or publishing recovery state.
        let children = delegation::managed_child_ids(&self.connection, session_id)?;
        let _child_leases = children
            .iter()
            .map(|child| self.acquire_runtime_lock(child))
            .collect::<Result<Vec<_>>>()?;
        for child in &children {
            crate::provider::process_scope::recover(&self.data_root, child)
                .with_context(|| format!("recover the prior runtime of managed child {child}"))?;
        }

        // Settle child work before preparing the parent for workspace finalization.
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let row =
            session::get(&transaction, session_id)?.context("recovery session is unavailable")?;
        ensure!(!row.deleted, "recovery session is deleted");
        for work in exchange::unfinished_exchanges(&transaction, session_id)? {
            let owner = exchange::ExchangeOwner {
                session_id,
                exchange_id: &work.exchange_id,
            };
            if exchange::runtime::clock_observation(&transaction, owner, i64::MAX)?
                .is_some_and(|clock| clock.cancellation_requested)
            {
                delegation::retire_stopped_assignments(&transaction, owner, now_ms)?;
                Self::retire_stopped_check_deliveries(
                    &transaction,
                    &self.data_root,
                    owner,
                    now_ms,
                )?;
                check::retire_outstanding(&transaction, owner, now_ms)?;
            }
        }
        for child in &children {
            delegation::recover_assignments(&transaction, session_id, child, now_ms)?;
        }
        let unresolved = interrupt_detached(&transaction, session_id, now_ms)?;
        for exchange in &unresolved.exchanges {
            let owner = exchange::ExchangeOwner {
                session_id,
                exchange_id: &exchange.exchange_id,
            };
            let cancellation_requested =
                exchange::runtime::clock_observation(&transaction, owner, i64::MAX)?
                    .is_some_and(|clock| clock.cancellation_requested);
            for check in check::record::runs_in_order(&transaction, owner)? {
                if check.result.is_none() {
                    check::record::interrupt_detached(
                        &transaction,
                        &self.objects,
                        check::CheckOwner {
                            exchange: owner,
                            check_id: &check.id,
                        },
                        now_ms,
                    )?;
                }
            }
            if !cancellation_requested {
                delivery::child_report::recover(&transaction, owner, now_ms)?;
            }
            let required_question_pending = unresolved.questions.iter().any(|question| {
                question.exchange_id == exchange.exchange_id
                    && question.opening.requirement
                        == crate::question::QuestionRequirement::Required
            });
            if matches!(
                exchange.state,
                ExchangeState::Running | ExchangeState::Finalizing
            ) && !cancellation_requested
                && (!check::record::replayable_results(&transaction, owner)?.is_empty()
                    || match exchange.state {
                        ExchangeState::Finalizing => {
                            delegation::has_automatic_report(&transaction, owner)?
                        }
                        _ => !delivery::child_report::ready(&transaction, owner)?.is_empty(),
                    })
            {
                if exchange.state == ExchangeState::Finalizing {
                    let exchange_id = row_id(owner.exchange_id)?;
                    transaction.execute(
                        "UPDATE exchange SET state = ?3
                         WHERE id = ?1 AND session_id = ?2 AND state = ?4",
                        params![
                            exchange_id,
                            session_id,
                            StateCode(ExchangeState::Running),
                            StateCode(ExchangeState::Finalizing),
                        ],
                    )?;
                    transaction.execute(
                        "INSERT INTO session_event
                            (session_id, exchange_id, kind, occurred_at_ms)
                         VALUES (?1, ?2, 'exchange_reopened', ?3)",
                        params![session_id, exchange_id, now_ms],
                    )?;
                }
                exchange::runtime::pause_detached_exchange(&transaction, owner, now_ms)?;
                continue;
            }
            if exchange.state != ExchangeState::Running {
                continue;
            }
            exchange::runtime::pause_detached_exchange(&transaction, owner, now_ms)?;
            if required_question_pending && !cancellation_requested {
                continue;
            }
            delegation::retire_pending_reports(&transaction, owner, now_ms)?;
            if cancellation_requested {
                owner.begin_finalization(&transaction, now_ms, ExchangeOutcome::Cancelled)?;
            } else {
                owner.begin_interrupted_finalization(
                    &transaction,
                    now_ms,
                    InterruptionCause::OwnerLost,
                )?;
            }
        }

        // Seal observed native checkpoints after recovery has committed the turn's display facts.
        for turn in &unresolved.turns {
            let owner = turn.owner();
            let Some(finish) = super::lineage::turn_finish(&transaction, owner.turn_id)? else {
                continue;
            };
            if finish
                .details
                .is_some_and(|details| details.checkpoint_id.is_some())
            {
                super::capture_terminal_timeline(
                    &transaction,
                    &self.objects,
                    owner.session_id,
                    owner.exchange_id,
                    owner.turn_id,
                    finish.occurred_at_ms,
                )?;
            }
        }

        // Pause recovered workflow authority before the replacement owner starts.
        if let Some(task) = row.task {
            let paused = crate::storage::task::pause_recovered_task(&task)?;
            if let crate::task::WorkflowSnapshot::Implement { execution } = &paused.workflow {
                Self::event_plan_execution_write(&transaction, &execution.record, now_ms)?;
            }
            session::set_task(&transaction, session_id, Some(&paused), now_ms)?;
        }
        transaction.commit()?;
        Ok(())
    }
}

fn carried_tools(
    connection: &Connection,
    session_id: &str,
    close: &LocalClose,
) -> Result<Vec<DetachedTool>> {
    let mut query = connection.prepare_cached(
        "SELECT session_id, exchange_id, turn_id, item_id, kind FROM session_event
         WHERE session_id = ?1 AND item_id = ?2
             AND kind IN ('tool_opened', 'tool_state_changed', 'tool_finished')
         ORDER BY event_id DESC LIMIT 1",
    )?;
    let pending_tool_ids = &close.details.pending_tool_ids;
    let mut tools = Vec::with_capacity(pending_tool_ids.len());
    for item_id in pending_tool_ids {
        let (tool, kind): (DetachedTool, String) = query
            .query_row(params![session_id, item_id], |row| {
                Ok((read_tool(row)?, row.get(4)?))
            })
            .optional()?
            .with_context(|| format!("carried tool {item_id} has no lifecycle"))?;
        if kind != "tool_finished" {
            tools.push(tool);
        }
    }
    Ok(tools)
}

fn read_turn(row: &Row<'_>) -> rusqlite::Result<DetachedTurn> {
    Ok(DetachedTurn {
        session_id: row.get(0)?,
        exchange_id: read_id(row, 1)?,
        turn_id: read_id(row, 2)?,
    })
}

fn read_tool(row: &Row<'_>) -> rusqlite::Result<DetachedTool> {
    Ok(DetachedTool {
        turn: read_turn(row)?,
        item_id: row.get(3)?,
    })
}

#[cfg(test)]
mod tests {
    use super::super::{
        content,
        tool::{ToolActivity, ToolOutput},
        turn::TurnTiming,
    };
    use super::*;

    #[test]
    fn ordinary_owner_recovery_leaves_exactly_one_pending_finalization() -> Result<()> {
        use crate::session::SessionStore;

        for saw_native_start in [false, true] {
            let directory = tempfile::tempdir()?;
            let mut store = SqliteStore::open(directory.path())?;
            store.save_session(&crate::storage::test::session("session", "/workspace"))?;
            let mut exchange = crate::storage::test::running_exchange("provisional");
            store.save_allocated_exchange_opening(&mut exchange, None, None)?;
            assert!(store.interrupt_detached_execution("session").is_err());
            store.lock_session("session", "replacement")?;
            let transaction = store.connection_mut().transaction()?;
            let turn_id = super::super::admission::allocate_turn(
                &transaction,
                "session",
                &forge_provider_api::ExchangeId::from(exchange.id.as_str()),
                "codex",
                None,
                23,
                &super::super::admitted_input::AdmittedTurnInput::new(
                    crate::provider::ProviderInput::from_user_text("admitted user input"),
                    Vec::new(),
                    Vec::new(),
                ),
            )?;
            let turn = TurnOwner {
                session_id: "session",
                exchange_id: &exchange.id,
                turn_id: turn_id.as_str(),
            };
            if saw_native_start {
                turn.observe_timing(
                    &transaction,
                    28,
                    TurnTiming {
                        native_started_at_ms: Some(24),
                        observed_duration_ms: Some(4),
                        access_label: None,
                    },
                )?;
            }
            transaction.commit()?;

            store.interrupt_detached_execution("session")?;
            store.interrupt_detached_execution("session")?;
            let owner = exchange::ExchangeOwner {
                session_id: "session",
                exchange_id: &exchange.id,
            };
            assert_eq!(owner.state(store.connection())?, ExchangeState::Finalizing);
            assert_eq!(
                owner.finalization_cause(store.connection())?,
                Some(InterruptionCause::OwnerLost)
            );
            let finish = super::super::lineage::turn_finish(store.connection(), turn.turn_id)?
                .and_then(|finish| finish.details)
                .context("missing recovered turn")?;
            assert_eq!(finish.outcome, TurnOutcome::Interrupted);
            assert_eq!(finish.observed_duration_ms, saw_native_start.then_some(4));
            let (requests, finishes, finalizations): (i64, i64, i64) =
                store.connection().query_row(
                    "SELECT count(*) FILTER (WHERE kind = 'turn_requested'),
                            count(*) FILTER (WHERE kind = 'turn_finished'),
                            count(*) FILTER (WHERE kind = 'exchange_finalizing')
                     FROM session_event WHERE exchange_id = ?1",
                    [row_id(&exchange.id)?],
                    |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
                )?;
            assert_eq!((requests, finishes, finalizations), (1, 1, 1));
            assert_eq!(
                store
                    .load_exchange(&exchange.id)?
                    .context("opening lost on recovery")?
                    .prompt,
                exchange.prompt,
            );
        }
        Ok(())
    }

    #[test]
    fn recovery_follows_local_carries_and_skips_inherited_work() -> Result<()> {
        use super::super::tool::ToolOpening;
        use forge_provider_api::{InspectableArguments, ItemId, ToolDescriptor};

        let mut connection = Connection::open_in_memory()?;
        super::super::schema::initialize(&mut connection, crate::storage::state::VERSION)?;
        let transaction = connection.transaction()?;
        transaction.execute_batch(
            "INSERT INTO session (id, workspace_path, name, session_type, provider, settings, deleted, created_at_ms, updated_at_ms)
             VALUES ('source', '/workspace', 'Source', 0, 'codex', '{}', 0, 1, 1);
             INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
             VALUES (1, 'source', 3, 1, 0), (2, 'source', 1, 4, 0);
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, finished_at_ms)
             VALUES (1, 1, 'codex', 2, 1, 3), (2, 2, 'codex', 0, 4, NULL);
             INSERT INTO session_event (session_id, exchange_id, turn_id, kind, occurred_at_ms)
             VALUES ('source', 1, 1, 'turn_requested', 1),
                    ('source', 2, 2, 'turn_requested', 4);",
        )?;
        let tool = |item_id, turn_id| ToolOwner {
            turn: TurnOwner {
                session_id: "source",
                exchange_id: turn_id,
                turn_id,
            },
            item_id,
        };
        for (item_id, turn_id, at_ms) in [
            ("settled-late", "1", 1),
            ("still-carried", "1", 2),
            ("not-carried", "1", 3),
            ("current-tool", "2", 5),
        ] {
            tool(item_id, turn_id).open(
                &transaction,
                at_ms,
                &ToolOpening {
                    native_item_id: ItemId::new(item_id)?,
                    kind: crate::turn::ToolKind::ToolCall,
                    descriptor: ToolDescriptor {
                        name: "read".into(),
                        title: "Read".into(),
                        semantics: Default::default(),
                        arguments: InspectableArguments::new(serde_json::Value::Null),
                    },
                    runtime: None,
                },
            )?;
        }
        transaction.execute_batch(
            "INSERT INTO session_event (session_id, exchange_id, kind, occurred_at_ms, details)
             VALUES ('source', 1, 'exchange_closed', 6,
                 '{\"outcome\":\"complete\",\"cause\":null,\"pending_tool_ids\":[\"settled-late\",\"still-carried\"],\"pending_question_ids\":[],\"pending_deliveries\":[]}');
             INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider, settings, deleted, created_at_ms, updated_at_ms)
             VALUES ('child', '/workspace', 'Child', 5, 'source', 'codex', '{}', 0, 8, 8);
             INSERT INTO fork (session_id, state, source_turn_id) VALUES ('child', 0, 1);",
        )?;
        tool("settled-late", "1").finish(
            &transaction,
            7,
            &ToolFinish {
                outcome: ToolOutcome::Succeeded,
                observed_duration_ms: None,
                cause: None,
            },
        )?;
        let check = check::CheckOwner {
            check_id: "check",
            exchange: exchange::ExchangeOwner {
                session_id: "source",
                exchange_id: "2",
            },
        };
        check.admit(&transaction, 8, "Unit tests")?;
        check.start(&transaction, 8)?;
        let child = outstanding(&transaction, "child")?;
        assert!(child.exchanges.is_empty() && child.turns.is_empty() && child.tools.is_empty());
        assert!(child.deliveries.is_empty());
        assert!(child.questions.is_empty());
        assert!(child.checks_by_exchange.is_empty());
        let source = outstanding(&transaction, "source")?;
        assert_eq!(source.exchanges[0].exchange_id, "2");
        assert_eq!(source.turns[0].owner().turn_id, "2");
        let tools: Vec<&str> = source
            .tools
            .iter()
            .map(|tool| tool.owner().item_id)
            .collect();
        assert_eq!(tools, ["still-carried", "current-tool"]);
        source.turns[0].owner().observe_timing(
            &transaction,
            8,
            TurnTiming {
                native_started_at_ms: Some(4),
                observed_duration_ms: Some(3),
                access_label: None,
            },
        )?;
        source.tools[0].owner().activity(
            &transaction,
            8,
            ToolActivity::Background {
                started_active_ms: Some(1),
                observed_duration_ms: Some(5),
            },
        )?;
        source.tools[0].owner().output(
            &transaction,
            8,
            "shared-output",
            ToolOutput::Append {
                offset: 0,
                text: "checkpoint output",
            },
        )?;
        let interrupted = interrupt_detached(&transaction, "source", 9)?;
        assert_eq!(interrupted.turns.len(), 1);
        assert_eq!(interrupted.tools.len(), 2);
        let recovered = interrupt_detached(&transaction, "source", 10)?;
        assert!(recovered.turns.is_empty() && recovered.tools.is_empty());
        assert_eq!(recovered.checks_by_exchange["2"][0].id, "check");
        let finish = super::super::lineage::turn_finish(&transaction, "2")?
            .and_then(|event| event.details)
            .context("missing recovery finish")?;
        assert_eq!(finish.observed_duration_ms, Some(3));
        assert_eq!(finish.cause, Some(InterruptionCause::OwnerLost));
        let tool_finish: String = transaction.query_row(
            "SELECT details FROM session_event WHERE item_id = 'still-carried' AND kind = 'tool_finished'",
            [], |row| row.get(0),
        )?;
        let tool_finish: ToolFinish = serde_json::from_str(&tool_finish)?;
        assert_eq!(tool_finish.observed_duration_ms, Some(5));
        let output = content::read_characters(&transaction, "shared-output", 0, 40)?;
        assert_eq!(output.content, "checkpoint output");
        let closed_state = exchange::ExchangeOwner {
            session_id: "source",
            exchange_id: "1",
        }
        .state(&transaction)?;
        assert_eq!(closed_state, crate::exchange::ExchangeState::Complete);
        Ok(())
    }
}
