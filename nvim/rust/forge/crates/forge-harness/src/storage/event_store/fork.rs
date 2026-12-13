//! Select the Harness task and settings records used for provider forks.
use super::session::{SessionRow, SessionSettings};
use crate::task::Task;
use anyhow::Result;
pub(super) use forge_harness_storage::fork::{Boundary, admit, newest_compaction};
use rusqlite::Connection;
#[cfg(test)]
use {
    super::session::{self, ForkLineage, ForkState, SessionProjection as _},
    crate::session::ProviderForkPoint,
    anyhow::Context,
};

pub(super) fn advance_waiting(
    transaction: &Connection,
    child_id: &str,
    now_ms: i64,
    stops_at_compaction: bool,
) -> Result<SessionRow> {
    forge_harness_storage::fork::advance_waiting(transaction, child_id, now_ms, stops_at_compaction)
}

impl crate::storage::SqliteStore {
    /// Get the pinned ancestor thread and checkpoint without copying a live head.
    pub(crate) fn inherited_agent_checkpoint(
        &self,
        session_id: &str,
        stops_at_compaction: bool,
    ) -> Result<Option<(String, String)>> {
        self.read_snapshot(|| {
            forge_harness_storage::fork::inherited_agent_checkpoint::<Task, SessionSettings>(
                &self.connection,
                session_id,
                stops_at_compaction,
            )
        })
    }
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
        assert!(
            refused.to_string().contains("compacted its context"),
            "{refused:#}"
        );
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
        let fork = admitted
            .fork
            .context("continuation lost its fork lineage")?;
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
        let fork = admitted
            .fork
            .context("continuation lost its fork lineage")?;
        assert_eq!(fork.parent_id, "source");
        assert_eq!(fork.source_turn_id, Some(2));
        assert!(fork.state.is_none(), "a continuation is saved Ready");
        let saved = session::get(&transaction, "child")?.context("continuation was not saved")?;
        assert_eq!(saved.fork.and_then(|fork| fork.source_turn_id), Some(2));

        let same = admit(
            &transaction,
            "source",
            child("same"),
            Boundary::Continuation,
        )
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
