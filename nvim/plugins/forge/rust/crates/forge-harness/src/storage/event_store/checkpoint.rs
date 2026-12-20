pub use forge_harness_storage::checkpoint::IndexedCheckpointDiff;
pub(crate) use forge_harness_storage::checkpoint::Role;
pub(in crate::storage) use forge_harness_storage::checkpoint::{
    ClosingCapture, capture_final, capture_initial, load_for_exchange,
};
use serde::{Deserialize, Serialize};

impl crate::storage::SqliteStore {
    /// Validate the origin of each exchange whose file history the restore uses.
    pub(crate) fn rollback_repository<'a>(
        &self,
        workspace: &std::path::Path,
        exchanges: impl IntoIterator<Item = &'a forge_exchange::Exchange>,
    ) -> crate::error::Result<String> {
        self.read_snapshot(|| {
            forge_harness_storage::checkpoint::restore_repository(
                &self.connection,
                &self.objects,
                workspace,
                exchanges,
            )
            .map_err(Into::into)
        })
    }

    /// A missing or unreadable summary leaves the preview unverified. Checkpoint
    /// availability and restore permissions are checked independently.
    pub(crate) fn rollback_edit_summary(
        &self,
        session_id: &str,
        exchange_id: &str,
    ) -> Option<forge_harness_storage::exchange_summary::record::CompletedExchangeSummary> {
        let id = super::admission::row_id(exchange_id).ok()?;
        forge_harness_storage::exchange_summary::saved(&self.connection, session_id, id)
            .ok()
            .flatten()
    }
}
#[cfg(test)]
use {
    super::exchange::{ExchangeFixture as _, ExchangeOwner},
    crate::error::{Context, Result},
    forge_exchange::Exchange,
    rusqlite::{OptionalExtension, params},
};

/// Describe the display result of comparing the retained workspace boundaries.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(crate) enum EditsSummary {
    Compared {
        files: usize,
        additions: usize,
        deletions: usize,
    },
    Unavailable {
        kind: EditsUnavailableReason,
        reason: String,
    },
}

pub(crate) use forge_harness_storage::exchange_summary::record::EditsUnavailableReason;

impl EditsSummary {
    /// Derive the same file and line counts shown by the timeline's patch presentation.
    pub(in crate::storage) fn from_patch(text: &str) -> Self {
        use forge_diff::patch::UnifiedPatch;

        let patch = match UnifiedPatch::parse(text) {
            Ok(patch) => patch,
            Err(error) => {
                return Self::Unavailable {
                    kind: EditsUnavailableReason::InvalidPatch,
                    reason: error.to_string(),
                };
            }
        };
        match patch.display() {
            Ok(patch) => {
                let stats = patch.stats();
                Self::Compared {
                    files: stats.file_count,
                    additions: stats.additions,
                    deletions: stats.deletions,
                }
            }
            Err(error) => Self::Unavailable {
                kind: EditsUnavailableReason::InvalidDisplaySource,
                reason: error.to_string(),
            },
        }
    }
}

#[cfg(test)]
mod tests {
    use crate::{
        exchange::ExchangeOutcome,
        session::SessionStore,
        storage::{
            SqliteStore,
            test::{running_exchange, session},
        },
    };

    use super::*;

    #[test]
    fn task_decision_and_close_commit_once_across_reopen() -> Result<()> {
        use super::super::turn::{TurnFinish, TurnOwner};
        use crate::task::{SessionTaskController, Task, TaskKind, TaskTurnId, WorkflowSnapshot};
        use crate::timeline::TimelineOwner;

        let directory = tempfile::tempdir()?;
        let mut store = SqliteStore::open(directory.path())?;
        let session = session("session", "/workspace");
        store.save_session(&session)?;
        store.lock_session(&session.id, "owner")?;
        let controller = SessionTaskController::new(store.session_admission(&session.id)?)?;
        let task = Task::goal("Review the evidence".into(), Default::default(), 1);
        store.commit_task_change(&session.id, None, 1, |active| {
            *active = Some(task);
            Ok(())
        })?;
        let mut exchange = running_exchange("1");
        store.save_allocated_exchange_opening(&mut exchange, None, None)?;
        let owner = ExchangeOwner {
            session_id: &session.id,
            exchange_id: &exchange.id,
        };
        let charged = |store: &SqliteStore| {
            let task = store.load_active_task(&session.id)?.context("goal task")?;
            let WorkflowSnapshot::Goal { goal } = &task.workflow else {
                crate::error::bail!("active task is not a goal");
            };
            let continuation = task
                .turn
                .as_ref()
                .and_then(|turn| turn.continuation.clone());
            Ok::<_, crate::HarnessError>((goal.continuation.turn_count, continuation))
        };
        let finish_turn = |store: &mut SqliteStore, turn_id, now_ms| -> Result<_> {
            let turn = TurnOwner {
                session_id: &session.id,
                exchange_id: &exchange.id,
                turn_id,
            };
            let transaction = store.connection.transaction()?;
            super::super::turn::fixture::admit(&transaction, turn, now_ms)?;
            super::super::turn::record::start(&transaction, turn, now_ms, None, None)?;
            let finish = TurnFinish {
                outcome: forge_provider_api::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                },
                checkpoint_id: None,
                observed_duration_ms: None,
                reported_duration_ms: None,
                cause: None,
            };
            assert!(super::super::turn::record::settle(
                &transaction,
                turn,
                now_ms + 1,
                Some(&super::super::turn::fixture::collected(
                    turn,
                    &finish,
                    now_ms + 1
                )?),
                &finish,
            )?);
            transaction.commit()?;
            let mut exchange = store
                .load_exchange(&exchange.id)?
                .context("goal exchange")?;
            let active = store
                .load_active_task(&session.id)?
                .context("active goal")?;
            controller.observe_goal_with_workspace(
                store,
                &active.permit(),
                None,
                (
                    TaskTurnId {
                        exchange_ordinal: exchange.ordinal,
                        turn_ordinal: exchange.turn.len(),
                    },
                    TimelineOwner::exchange(&exchange),
                ),
                crate::goal::TurnEvidence {
                    workspace_changed: true,
                    ..Default::default()
                },
                now_ms + 1,
            )?;
            exchange.begin_finalization(ExchangeOutcome::Complete, now_ms + 2)?;
            store.save_event_finalization(&exchange, now_ms + 2)?;
            exchange.finish(ExchangeOutcome::Complete, now_ms + 3)?;
            Ok(exchange)
        };
        let first = finish_turn(&mut store, "1", 2)?;
        store.connection.execute_batch(
            "CREATE TEMP TRIGGER reject_close_task BEFORE UPDATE OF task ON session
             BEGIN SELECT RAISE(ABORT, 'task close rejected'); END;",
        )?;
        let failure = store
            .exchange_close_commit(&first, None, None, None)
            .unwrap_err();
        assert!(crate::storage::distinct_cause_message(&failure).contains("task close rejected"));
        assert_eq!(charged(&store)?.0, 0);
        assert_eq!(
            owner.finalization_outcome(&store.connection)?,
            Some(ExchangeOutcome::Complete)
        );
        assert_eq!(close_reference(&store, &first)?, None);
        store
            .connection
            .execute_batch("DROP TRIGGER reject_close_task")?;
        assert_eq!(
            store.exchange_close_commit(&first, None, None, None)?,
            Some(TaskKind::Goal)
        );
        assert_eq!(close_reference(&store, &first)?, Some((5, None)));
        let (count, successor) = charged(&store)?;
        assert_eq!(count, 1);
        let successor = successor.context("first close successor")?;

        drop(store);
        let mut store = SqliteStore::open(directory.path())?;
        store.lock_session(&session.id, "replacement-owner")?;
        assert!(
            store
                .exchange_close_commit(&first, None, None, None)?
                .is_none()
        );
        let (count, retained) = charged(&store)?;
        assert_eq!(count, 1);
        assert_eq!(retained.context("retained successor")?.id, successor.id);
        assert_eq!(close_reference(&store, &first)?, Some((5, None)));
        Ok(())
    }

    fn close_reference(
        store: &SqliteStore,
        exchange: &Exchange,
    ) -> Result<Option<(i64, Option<String>)>> {
        Ok(store
            .connection
            .query_row(
                "SELECT closed_at_ms, closing_checkpoint_id FROM exchange
             WHERE session_id = ?1 AND id = ?2 AND closed_at_ms IS NOT NULL",
                params![exchange.session_id, exchange.id],
                |row| Ok((row.get(0)?, row.get(1)?)),
            )
            .optional()?)
    }
}
