use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, Row, params};

use crate::session::ProviderForkPoint;

use super::{
    admission, fork_lineage,
    session::{self, ForkLineage, ForkState, SessionParent, SessionRow},
};

/// Select the source's last completed turn or the final turn of a finished exchange.
pub(super) enum Boundary<'target> {
    /// The newest finished turn with a native checkpoint, even while a later turn still runs.
    /// A fork without a local checkpoint can reuse the turn pinned by its parent link.
    Latest {
        stops_at_compaction: bool,
    },
    Fresh,
    LatestCommitted {
        stops_at_compaction: bool,
    },
    FinishedExchange {
        exchange_id: &'target str,
        turn_id: &'target str,
        stops_at_compaction: bool,
    },
    /// Continue the source on a different provider without a native copy. The source's last
    /// completed turn bounds the history its handoff and transcript inherit.
    Continuation,
}

enum TurnHistory {
    Completed,
    WithCheckpoint,
}

struct SelectedTurn {
    id: i64,
    finished_at_ms: Option<i64>,
    provider_boundary_id: Option<String>,
}

/// Admit a child from the source's addressed turn in the caller's write transaction.
///
/// The caller checks provider capability and reserves the source's idle conversation
/// only when a native copy has no usable checkpoint. Admission never waits for a turn.
pub(super) fn admit(
    transaction: &Connection,
    source_id: &str,
    mut child: SessionRow,
    boundary: Boundary<'_>,
) -> Result<SessionRow> {
    ensure!(
        !transaction.is_autocommit(),
        "fork admission requires a write transaction"
    );
    let mut source = session::get(transaction, source_id)?.context("fork source is unavailable")?;
    ensure!(
        source.workspace_path == child.workspace_path,
        "fork child and source disagree on workspace"
    );
    if matches!(boundary, Boundary::Continuation) {
        // Only a user's own root chat or an ordinary fork of one can be continued elsewhere.
        ensure!(
            matches!(
                source.parent,
                session::SessionParent::Conversation | session::SessionParent::Fork(_)
            ),
            "only a root chat or a fork can fork to another provider"
        );
        ensure!(
            source.provider != child.provider,
            "a continued chat must use a different provider"
        );
    } else {
        ensure!(
            source.provider == child.provider,
            "fork child and source disagree on provider"
        );
    }
    ensure!(
        !child.deleted && child.fork.is_none(),
        "fork child already has a history boundary"
    );

    let ordinary_fork = matches!(child.parent, SessionParent::Fork(_));
    let (source_turn_id, state) = match boundary {
        Boundary::Fresh => (None, None),
        // A continuation copies no native history, so its fork is Ready with only its bound.
        Boundary::Continuation => (
            latest_finished_turn(transaction, source_id, TurnHistory::Completed)?
                .map(|turn| turn.id),
            None,
        ),
        Boundary::Latest {
            stops_at_compaction,
        } => match latest_finished_turn(transaction, source_id, TurnHistory::WithCheckpoint)? {
            Some(turn) => {
                let finished_at_ms = turn
                    .finished_at_ms
                    .context("committed turn has no finish time")?;
                ensure!(
                    !stops_at_compaction
                        || !compacted_after(transaction, source_id, finished_at_ms)?,
                    "cannot fork at the last completed turn because the provider compacted its context after it; wait for the current turn to finish"
                );
                select(transaction, &source, turn, false)?
            }
            None => {
                if ordinary_fork
                    && let Some((owner, turn)) =
                        inherited_tip(transaction, &source, stops_at_compaction)?
                {
                    source = owner;
                    select(transaction, &source, turn, false)?
                } else if source
                    .fork
                    .as_ref()
                    .is_some_and(|fork| fork.copied_native_history)
                {
                    let point = native_point(source.provider_thread_id.as_deref(), None)?;
                    (None, Some(ForkState::Preparing { point }))
                } else {
                    (None, None)
                }
            }
        },
        Boundary::LatestCommitted {
            stops_at_compaction,
        } => {
            let turn = latest_finished_turn(transaction, source_id, TurnHistory::WithCheckpoint)?;
            match (turn, source.provider_thread_id.as_deref()) {
                (Some(turn), Some(_)) => {
                    let finished_at_ms = turn
                        .finished_at_ms
                        .context("committed turn has no finish time")?;
                    if stops_at_compaction
                        && compacted_after(transaction, source_id, finished_at_ms)?
                    {
                        (None, None)
                    } else {
                        select(transaction, &source, turn, false)?
                    }
                }
                (None, _) | (Some(_), None) => (None, None),
            }
        }
        Boundary::FinishedExchange {
            exchange_id,
            turn_id,
            stops_at_compaction,
        } => {
            let exchange = admission::row_id(exchange_id)?;
            let mut exchange_owner = source.id.clone();
            if ordinary_fork
                && source.fork.is_some()
                && let Some((owner, _)) = fork_lineage::inherited_exchanges(transaction, source_id)?
                    .into_iter()
                    .find(|(_, id)| *id == exchange)
            {
                let native = fork_lineage::checkpoint_source(transaction, source_id, &owner)?;
                if native != source_id {
                    source = session::get(transaction, native)?
                        .context("the session that owns this exchange is unavailable")?;
                }
                exchange_owner = owner;
                ensure!(
                    source.provider == child.provider,
                    "this exchange uses a different provider"
                );
                ensure!(
                    source.workspace_path == child.workspace_path,
                    "fork workspace mismatch"
                );
            }
            let (turn, closed, final_turn) = transaction
                .prepare_cached(
                    "SELECT turn.id, turn.finished_at_ms, turn.provider_boundary_id,
                            exchange.closed_at_ms IS NOT NULL,
                            turn.id = (
                                SELECT last.id FROM turn AS last WHERE last.exchange_id = exchange.id
                                ORDER BY last.requested_at_ms DESC, last.id DESC LIMIT 1
                            )
                     FROM turn JOIN exchange ON exchange.id = turn.exchange_id
                     WHERE turn.id = ?1 AND exchange.id = ?2 AND exchange.session_id = ?3
                       AND (exchange.history_disposition = 0 OR ?4) AND exchange.retracted_at_ms IS NULL",
                )?
                .query_row(
                    params![
                        admission::row_id(turn_id)?,
                        exchange,
                        exchange_owner,
                        exchange_owner != source.id
                    ],
                    |row| Ok((read_turn(row)?, row.get::<_, bool>(3)?, row.get::<_, bool>(4)?)),
                )
                .optional()?
                .with_context(|| {
                    format!("turn {turn_id} is outside session {source_id}'s visible history for exchange {exchange_id}")
                })?;
            ensure!(closed, "historical fork requires a finished exchange");
            ensure!(
                final_turn && turn.finished_at_ms.is_some(),
                "historical fork requires the exchange's final completed turn"
            );
            select(transaction, &source, turn, stops_at_compaction)?
        }
    };
    ensure!(
        source.fork.as_ref().is_none_or(|fork| fork.state.is_none()),
        "fork source is still preparing"
    );
    if source.id != source_id {
        child.parent = SessionParent::Fork(source.id.clone());
    }
    child.fork = Some(ForkLineage {
        parent_id: source.id,
        source_turn_id,
        copied_native_history: false,
        state,
    });
    child.task = None;
    child.provider_thread_id = None;
    session::create_with_settings_source(transaction, &child, Some(source_id))?;
    Ok(child)
}

/// Advance an admitted child after the exact pinned turn commits.
///
/// A later source turn never supplies the checkpoint. Provider execution begins
/// after this transaction commits.
pub(super) fn advance_waiting(
    transaction: &Connection,
    child_id: &str,
    now_ms: i64,
    stops_at_compaction: bool,
) -> Result<SessionRow> {
    ensure!(
        !transaction.is_autocommit(),
        "fork advancement requires a write transaction"
    );
    let child = session::get(transaction, child_id)?.context("fork child is unavailable")?;
    let Some(ForkLineage {
        parent_id,
        source_turn_id: Some(pinned),
        state: Some(ForkState::WaitingForTurn { .. }),
        ..
    }) = &child.fork
    else {
        return Ok(child);
    };

    // An admitted child keeps its pin even if the source session is subsequently tombstoned.
    let (turn, source_thread): (SelectedTurn, Option<String>) = transaction
        .prepare_cached(
            "SELECT turn.id, turn.finished_at_ms, turn.provider_boundary_id, session.provider_thread_id
             FROM turn JOIN exchange ON exchange.id = turn.exchange_id
             JOIN session ON session.id = exchange.session_id
             WHERE turn.id = ?1 AND session.id = ?2",
        )?
        .query_row(params![pinned, parent_id], |row| Ok((read_turn(row)?, row.get(3)?)))
        .context("pending fork's selected turn is not owned by its source")?;
    let Some(finished_at_ms) = turn.finished_at_ms else {
        return Ok(child);
    };
    let failure = match (turn.provider_boundary_id.as_ref(), source_thread.as_ref()) {
        (None, _) => Some("selected turn settled without a usable native checkpoint"),
        (_, None) => Some("fork source has no available native conversation"),
        (Some(_), Some(_))
            if stops_at_compaction && compacted_after(transaction, parent_id, finished_at_ms)? =>
        {
            Some("The provider cannot fork before its context was compacted")
        }
        (Some(_), Some(_)) => None,
    };
    if let Some(failure) = failure {
        session::fail_pending_fork(transaction, child_id, *pinned, failure.to_owned(), now_ms)?;
    } else {
        let point = native_point(source_thread.as_deref(), turn.provider_boundary_id)?;
        session::publish_fork_boundary(transaction, child_id, *pinned, point, now_ms)?;
    }
    session::get(transaction, child_id)?.context("advanced fork child is unavailable")
}

/// Get the last compaction that could invalidate a native checkpoint.
pub(super) fn newest_compaction(connection: &Connection, session_id: &str) -> Result<Option<i64>> {
    Ok(connection
        .prepare_cached(
            "SELECT max(COALESCE(started_at_ms, completed_at_ms, display_at_ms))
             FROM compaction WHERE session_id = ?1 AND state IN (1, 3)",
        )?
        .query_row([session_id], |row| row.get(0))?)
}

impl crate::storage::SqliteStore {
    /// Get the pinned ancestor thread and checkpoint without copying a live head.
    pub(crate) fn inherited_agent_checkpoint(
        &self,
        session_id: &str,
        stops_at_compaction: bool,
    ) -> Result<Option<(String, String)>> {
        self.read_snapshot(|| {
            let source = session::get(&self.connection, session_id)?
                .context("missing parent session for child fork")?;
            let Some((owner, turn)) = inherited_tip(&self.connection, &source, stops_at_compaction)? else {
                return Ok(None);
            };
            Ok(owner.provider_thread_id.zip(turn.provider_boundary_id))
        })
    }
}

/// Find the original native checkpoint without following the parent's newer work.
///
/// A pin can fall inside an open exchange. Only the turn must have finished. If the
/// owner lost this checkpoint, a ready, idle fork can still copy its own conversation.
fn inherited_tip(
    connection: &Connection,
    source: &SessionRow,
    stops_at_compaction: bool,
) -> Result<Option<(SessionRow, SelectedTurn)>> {
    let mut current = source;
    let mut ancestor;
    let mut seen = std::collections::HashSet::new();
    while let SessionParent::Fork(parent) = &current.parent {
        ensure!(seen.insert(current.id.clone()), "fork lineage has a cycle");
        let fork = current.fork.as_ref().context("missing fork lineage")?;
        let Some(owner) = session::get(connection, parent)? else {
            break;
        };
        ensure!(
            owner.workspace_path == source.workspace_path,
            "fork workspace mismatch"
        );
        if owner.provider != source.provider {
            break;
        }
        let Some(pin) = fork.source_turn_id else {
            if !fork.copied_native_history {
                break;
            }
            ancestor = owner;
            current = &ancestor;
            continue;
        };
        // An indirect pin names a turn copied into the parent. Admission validates
        // membership in that copy even if the original chat has since rolled back.
        let turn = connection
            .prepare_cached(
                "SELECT turn.id, turn.finished_at_ms, turn.provider_boundary_id
                 FROM turn JOIN exchange ON exchange.id = turn.exchange_id
                 WHERE turn.id = ?1 AND (exchange.session_id <> ?2 OR exchange.history_disposition = 0)
                   AND exchange.retracted_at_ms IS NULL
                   AND turn.finished_at_ms IS NOT NULL AND turn.provider_boundary_id IS NOT NULL",
            )?
            .query_row(params![pin, parent], read_turn)
            .optional()?;
        let Some(turn) = turn else {
            break;
        };
        let finished = turn.finished_at_ms.context("missing finish time")?;
        if owner.provider_thread_id.is_none()
            || (stops_at_compaction && compacted_after(connection, parent, finished)?)
        {
            break;
        }
        return Ok(Some((owner, turn)));
    }
    Ok(None)
}

/// Find the newest finished turn in visible history, optionally requiring a native checkpoint.
///
/// A later turn may still be running; it never delays or changes the selection.
fn latest_finished_turn(
    connection: &Connection,
    session_id: &str,
    history: TurnHistory,
) -> Result<Option<SelectedTurn>> {
    let checkpoint = matches!(history, TurnHistory::WithCheckpoint);
    Ok(connection
        .prepare_cached(
            "SELECT turn.id, turn.finished_at_ms, turn.provider_boundary_id
             FROM exchange JOIN turn ON turn.exchange_id = exchange.id
             WHERE exchange.session_id = ?1 AND exchange.history_disposition = 0
               AND exchange.retracted_at_ms IS NULL AND turn.finished_at_ms IS NOT NULL
               AND (?2 = 0 OR turn.provider_boundary_id IS NOT NULL)
             ORDER BY exchange.opened_at_ms DESC, exchange.id DESC,
                      turn.requested_at_ms DESC, turn.id DESC LIMIT 1",
        )?
        .query_row(params![session_id, checkpoint], read_turn)
        .optional()?)
}

fn read_turn(row: &Row<'_>) -> rusqlite::Result<SelectedTurn> {
    Ok(SelectedTurn {
        id: row.get(0)?,
        finished_at_ms: row.get(1)?,
        provider_boundary_id: row.get(2)?,
    })
}

fn select(
    connection: &Connection,
    source: &SessionRow,
    turn: SelectedTurn,
    stops_at_compaction: bool,
) -> Result<(Option<i64>, Option<ForkState>)> {
    let SelectedTurn {
        id,
        finished_at_ms,
        provider_boundary_id,
    } = turn;
    let finished_at_ms = finished_at_ms.context("fork requires a completed turn")?;
    ensure!(
        !stops_at_compaction || !compacted_after(connection, &source.id, finished_at_ms)?,
        "The provider cannot fork before its context was compacted"
    );
    let boundary = provider_boundary_id.context("selected turn has no usable native checkpoint")?;
    let point = native_point(source.provider_thread_id.as_deref(), Some(boundary))?;
    Ok((Some(id), Some(ForkState::Preparing { point })))
}

fn native_point(
    source_thread_id: Option<&str>,
    checkpoint_id: Option<String>,
) -> Result<ProviderForkPoint> {
    let source_thread_id = source_thread_id.context("fork source has no native conversation")?;
    Ok(ProviderForkPoint {
        provider_session_id: Some(source_thread_id.to_owned()),
        checkpoint_id,
    })
}

fn compacted_after(connection: &Connection, session_id: &str, at_ms: i64) -> Result<bool> {
    Ok(newest_compaction(connection, session_id)?.is_some_and(|time| time >= at_ms))
}

#[cfg(test)]
mod tests {
    use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

    use super::*;
    use crate::storage::test::session as fixture_session;

    #[test]
    fn historical_fork_requires_the_final_completed_turn_of_a_finished_exchange() -> Result<()> {
        let mut connection = database()?;
        let transaction = connection.transaction()?;
        transaction.execute_batch(
            "INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms,
                               finished_at_ms, provider_boundary_id)
             VALUES (1, 1, 'codex', 2, 2, 3, 'selected-checkpoint'),
                    (2, 1, 'codex', 2, 4, 5, 'later-checkpoint');
             UPDATE exchange SET state = 3, closed_at_ms = 5 WHERE id = 1;
             INSERT INTO compaction (
                session_id, item_id, provider_thread_id, provider_operation_id,
                display_at_ms, observed_at_ms, result_json, state, manual, turn_restarted
             ) VALUES ('source', 'compact', 'native-source', 'compact', 6, 6, '{}', 1, 1, 0);",
        )?;
        let boundary = |turn_id, stops_at_compaction| Boundary::FinishedExchange {
            exchange_id: "1",
            turn_id,
            stops_at_compaction,
        };
        let earlier = admit(&transaction, "source", child("child"), boundary("1", false))
            .err()
            .context("an earlier turn must not create a child")?;
        assert!(earlier.to_string().contains("final completed turn"));
        let error = admit(&transaction, "source", child("child"), boundary("2", true))
            .err()
            .context("a replaced native boundary must not create a child")?;
        assert!(error.to_string().contains("context was compacted"));
        assert!(session::get(&transaction, "child")?.is_none());

        let mut discussion = child("discussion");
        discussion.parent = session::SessionParent::InlineDiscussion(Some("source".to_owned()));
        let discussion = admit(
            &transaction,
            "source",
            discussion,
            Boundary::LatestCommitted {
                stops_at_compaction: true,
            },
        )?;
        let lineage = discussion.fork.context("discussion lost its origin")?;
        assert_eq!(lineage.parent_id, "source");
        assert!(lineage.source_turn_id.is_none());
        assert!(lineage.state.is_none());

        let row = admit(&transaction, "source", child("child"), boundary("2", false))?;
        let fork = row.fork.context("child should pin the selected turn")?;
        assert_eq!(fork.source_turn_id, Some(2));
        assert!(matches!(fork.state, Some(ForkState::Preparing { point })
            if point.checkpoint_id.as_deref() == Some("later-checkpoint")));
        let child_exchanges: i64 = transaction.query_row(
            "SELECT count(*) FROM exchange WHERE session_id = 'child'",
            [],
            |row| row.get(0),
        )?;
        assert_eq!(child_exchanges, 0);
        Ok(())
    }

    #[test]
    fn latest_fork_uses_the_last_completed_turn_while_a_later_turn_runs() -> Result<()> {
        let mut connection = database()?;
        let transaction = connection.transaction()?;
        transaction.execute_batch(
            "INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms,
                               finished_at_ms, provider_boundary_id)
             VALUES (1, 1, 'codex', 2, 2, 3, 'previous-checkpoint'),
                    (2, 1, 'codex', 1, 4, NULL, NULL);",
        )?;
        let latest = Boundary::Latest {
            stops_at_compaction: true,
        };
        let admitted = admit(&transaction, "source", child("child"), latest)?;
        let fork = admitted.fork.context("child lost its fork boundary")?;
        assert_eq!(fork.source_turn_id, Some(1));
        assert_eq!(
            fork.state,
            Some(ForkState::Preparing {
                point: ProviderForkPoint {
                    provider_session_id: Some("native-source".to_owned()),
                    checkpoint_id: Some("previous-checkpoint".to_owned()),
                },
            })
        );

        // A compaction after the last completed turn makes its checkpoint unreachable.
        transaction.execute_batch(
            "INSERT INTO compaction (
                session_id, item_id, provider_thread_id, provider_operation_id,
                display_at_ms, observed_at_ms, result_json, state, manual, turn_restarted
             ) VALUES ('source', 'compact', 'native-source', 'compact', 5, 5, '{}', 1, 0, 0);",
        )?;
        let refused = admit(
            &transaction,
            "source",
            child("compacted"),
            Boundary::Latest {
                stops_at_compaction: true,
            },
        )
        .err()
        .context("a compacted checkpoint must not create a child")?;
        assert!(refused.to_string().contains("compacted its context"), "{refused:#}");
        assert!(session::get(&transaction, "compacted")?.is_none());
        let unaffected = admit(
            &transaction,
            "source",
            child("unaffected"),
            Boundary::Latest {
                stops_at_compaction: false,
            },
        )?;
        assert_eq!(
            unaffected.fork.and_then(|fork| fork.source_turn_id),
            Some(1)
        );
        Ok(())
    }

    #[test]
    fn a_waiting_fork_from_an_earlier_host_resumes_from_its_pinned_finish() -> Result<()> {
        let mut connection = database()?;
        let transaction = connection.transaction()?;
        transaction.execute_batch(
            "INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms,
                               finished_at_ms, provider_boundary_id)
             VALUES (1, 1, 'codex', 2, 2, 3, 'previous-checkpoint'),
                    (2, 1, 'codex', 1, 4, NULL, NULL);",
        )?;
        // Admission no longer pins a running turn; build the row an earlier host saved.
        let expected = Some(ForkState::WaitingForTurn {
            turn_id: "2".to_owned(),
        });
        let mut waiting = child("child");
        waiting.fork = Some(ForkLineage {
            parent_id: "source".to_owned(),
            source_turn_id: Some(2),
            copied_native_history: false,
            state: expected.clone(),
        });
        session::create(&transaction, &waiting)?;
        assert_eq!(
            advance_waiting(&transaction, "child", 5, false)?
                .fork
                .and_then(|fork| fork.state),
            expected
        );
        transaction.commit()?;

        let transaction = connection.transaction()?;
        transaction.execute_batch(
            "UPDATE turn SET state = 4, finished_at_ms = 6,
                provider_boundary_id = 'selected-checkpoint' WHERE id = 2;
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms,
                               finished_at_ms, provider_boundary_id)
             VALUES (3, 1, 'codex', 2, 7, 8, 'later-checkpoint');",
        )?;
        session::mark_deleted(&transaction, "source", 8)?;
        transaction.commit()?;

        let transaction = connection.transaction()?;
        let child = advance_waiting(&transaction, "child", 9, false)?;
        let fork = child.fork.context("child lost its fork boundary")?;
        assert_eq!(fork.source_turn_id, Some(2));
        assert_eq!(
            fork.state,
            Some(ForkState::Preparing {
                point: ProviderForkPoint {
                    provider_session_id: Some("native-source".to_owned()),
                    checkpoint_id: Some("selected-checkpoint".to_owned()),
                },
            })
        );
        transaction.commit()?;
        Ok(())
    }

    #[test]
    fn continuation_admits_a_ready_fork_on_a_different_provider() -> Result<()> {
        let mut connection = database()?;
        let transaction = connection.transaction()?;
        let mut fresh = child("fresh");
        fresh.provider = "other-provider".to_owned();
        let admitted = admit(&transaction, "source", fresh, Boundary::Continuation)?;
        let fork = admitted.fork.context("continuation lost its fork lineage")?;
        assert_eq!(
            fork.source_turn_id, None,
            "a source without a finished turn bounds nothing"
        );

        // The bound is the last finished turn, even without a native checkpoint.
        transaction.execute_batch(
            "INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms,
                               finished_at_ms, provider_boundary_id)
             VALUES (1, 1, 'codex', 2, 2, 3, 'checkpoint'), (2, 1, 'codex', 2, 4, 5, NULL);",
        )?;
        let mut other = child("child");
        other.provider = "other-provider".to_owned();
        let admitted = admit(&transaction, "source", other, Boundary::Continuation)?;
        let fork = admitted.fork.context("continuation lost its fork lineage")?;
        assert_eq!(fork.parent_id, "source");
        assert_eq!(fork.source_turn_id, Some(2));
        assert!(fork.state.is_none(), "a continuation is saved Ready");
        let saved = session::get(&transaction, "child")?.context("continuation was not saved")?;
        assert_eq!(saved.fork.and_then(|fork| fork.source_turn_id), Some(2));

        let same = admit(&transaction, "source", child("same"), Boundary::Continuation)
            .err()
            .context("a continuation onto the same provider must be refused")?;
        assert!(same.to_string().contains("different provider"));
        assert!(session::get(&transaction, "same")?.is_none());

        // An aside shares its origin's provider and is admitted as a fresh history-inheriting child.
        let mut aside = child("aside");
        aside.parent = session::SessionParent::Aside("source".to_owned());
        admit(&transaction, "source", aside, Boundary::Fresh)?;
        let mut from_aside = child("from-aside");
        from_aside.parent = session::SessionParent::Fork("aside".to_owned());
        from_aside.provider = "other-provider".to_owned();
        let refused = admit(&transaction, "aside", from_aside, Boundary::Continuation)
            .err()
            .context("a continuation from an aside must be refused")?;
        assert!(refused.to_string().contains("root chat or a fork"));
        Ok(())
    }

    fn database() -> Result<Connection> {
        let mut connection = Connection::open_in_memory()?;
        super::super::schema::initialize_current(&mut connection)?;
        let transaction = connection.transaction()?;
        let mut source = fixture_session("source", "/workspace");
        source.provider_session_id = Some("native-source".to_owned());
        session::create(&transaction, &SessionRow::from_session(&source, None))?;
        transaction.execute(
            "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
             VALUES (1, 'source', 1, 1, 0)",
            [],
        )?;
        transaction.commit()?;
        connection.authorizer(Some(|context: AuthContext<'_>| match context.action {
            AuthAction::Read {
                table_name: "session_event" | "artifact",
                ..
            } => Authorization::Deny,
            _ => Authorization::Allow,
        }))?;
        Ok(connection)
    }

    fn child(id: &str) -> SessionRow {
        let mut row = SessionRow::from_session(&fixture_session(id, "/workspace"), None);
        row.parent = session::SessionParent::Fork("source".to_owned());
        row
    }
}
