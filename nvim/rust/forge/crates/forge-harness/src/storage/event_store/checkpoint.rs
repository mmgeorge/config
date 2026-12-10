use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};
use serde::{Deserialize, Serialize};

use crate::{
    checkpoint::CheckpointRecord,
    exchange::{Exchange, ExchangeState},
    storage::objects::ObjectStore,
};

use super::{artifact, exchange::ExchangeOwner};

/// Distinguish the workspace snapshot before work from its closing comparison point.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum Role {
    Initial,
    Closing,
}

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

/// Identify the saved evidence or projection step that prevented displaying edits.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(crate) enum EditsUnavailableReason {
    InvalidPatch,
    InvalidDisplaySource,
    MissingClosingCheckpoint,
}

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

/// Pin the checkpoint pair in the original exchange that the document can see.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct IndexedCheckpointDiff {
    session_id: String,
    pub(super) before: String,
    pub(super) after: String,
}

impl IndexedCheckpointDiff {
    /// Address the two exact file snapshots selected by the saved display record.
    pub(in crate::storage::event_store) fn new(
        session_id: &str,
        before: String,
        after: String,
    ) -> Self {
        Self {
            session_id: session_id.to_owned(),
            before,
            after,
        }
    }

    /// Load both file snapshots by their saved IDs in one read transaction.
    pub(crate) fn load(
        &self,
        root: &std::path::Path,
    ) -> Result<(CheckpointRecord, CheckpointRecord, ObjectStore)> {
        let history = crate::storage::database::HistoryConnection::read_only(root)?;
        let objects = ObjectStore::open(root)?;
        let snapshot = history.unchecked_transaction()?;
        let initial = load_manifest(&snapshot, &objects, &self.session_id, &self.before)?;
        let closing = load_manifest(&snapshot, &objects, &self.session_id, &self.after)?;
        snapshot.commit()?;
        Ok((initial, closing, objects))
    }
}

/// Publish the initial checkpoint with the check scope before opening the tool gate.
pub(in crate::storage) fn capture_initial(
    connection: &Connection,
    objects: &ObjectStore,
    exchange: &Exchange,
    checkpoint: &CheckpointRecord,
    check_owner: &str,
) -> Result<String> {
    let owner = validate_owner(connection, exchange, checkpoint)?;
    ensure!(
        !exchange.is_finished()
            && exchange.checkpoint_after.is_none()
            && exchange
                .check_owner
                .as_deref()
                .is_none_or(|expected| expected == check_owner),
        "initial checkpoint lost its exchange predecessor"
    );
    ensure!(
        !check_owner.trim().is_empty(),
        "initial checkpoint has no check scope"
    );
    let id = artifact::checkpoint_put(connection, objects, checkpoint)?;
    ensure!(
        exchange
            .checkpoint_before
            .as_deref()
            .is_none_or(|expected| expected == id),
        "initial checkpoint changed the exchange baseline"
    );
    let updated = connection.execute(
        "UPDATE exchange SET baseline_checkpoint_id = ?3, check_owner = ?4
         WHERE session_id = ?1 AND id = ?2 AND state IN (?5, ?6)
           AND retracted_at_ms IS NULL AND close_intent_json IS NULL AND closing_checkpoint_id IS NULL
           AND (baseline_checkpoint_id IS NULL OR (baseline_checkpoint_id = ?3 AND check_owner = ?4))",
        params![
            owner.session_id,
            super::admission::row_id(owner.exchange_id)?,
            id,
            check_owner,
            super::state_code::StateCode(ExchangeState::Queued),
            super::state_code::StateCode(ExchangeState::Running),
        ],
    )?;
    ensure!(
        updated == 1,
        "initial checkpoint conflicts with the committed owner or baseline"
    );
    Ok(id)
}

pub(in crate::storage) enum ClosingCapture {
    Prepared,
    AlreadyCommitted,
}

/// Publish the final capture in the transaction about to close the exchange.
///
/// A failed pre-submission exchange can use the same manifest for both boundaries.
/// A completed exchange must preserve the baseline that authorized provider work.
pub(in crate::storage) fn capture_final(
    connection: &Connection,
    objects: &ObjectStore,
    exchange: &Exchange,
    checkpoint: &CheckpointRecord,
    previous_before: Option<&str>,
    previous_after: Option<&str>,
) -> Result<ClosingCapture> {
    let owner = validate_owner(connection, exchange, checkpoint)?;
    ensure!(
        exchange.is_finished() && previous_after.is_none(),
        "closing checkpoint requires an unsettled exchange and terminal evidence"
    );
    let id = artifact::checkpoint_put(connection, objects, checkpoint)?;
    let expected_baseline = previous_before.unwrap_or(&id);
    ensure!(
        exchange.checkpoint_after.as_deref() == Some(id.as_str())
            && exchange.checkpoint_before.as_deref() == Some(expected_baseline)
            && (previous_before.is_some()
                || exchange.state() != crate::exchange::ExchangeState::Complete),
        "closing checkpoint lost its initial capture"
    );

    // A cancelled or failed pre-submission exchange can use one snapshot for both boundaries.
    let updated = connection.execute(
        "UPDATE exchange SET baseline_checkpoint_id = ?3
         WHERE session_id = ?1 AND id = ?2 AND baseline_checkpoint_id IS ?4
           AND check_owner IS ?5 AND closing_checkpoint_id IS NULL",
        params![
            owner.session_id,
            super::admission::row_id(owner.exchange_id)?,
            expected_baseline,
            previous_before,
            exchange.check_owner,
        ],
    )?;
    if updated == 1 {
        return Ok(ClosingCapture::Prepared);
    }
    let completed_at_ms = exchange
        .completed_at_ms()
        .context("closing capture has no completion time")?;
    let existing = connection
        .query_row(
            "SELECT 1 FROM exchange
         WHERE session_id = ?1 AND id = ?2 AND baseline_checkpoint_id = ?3
           AND closing_checkpoint_id = ?4 AND check_owner IS ?5
           AND state = ?6 AND closed_at_ms = ?7 AND close_intent_json IS NULL",
            params![
                owner.session_id,
                super::admission::row_id(owner.exchange_id)?,
                expected_baseline,
                id,
                exchange.check_owner,
                super::state_code::StateCode(exchange.state()),
                completed_at_ms,
            ],
            |_| Ok(()),
        )
        .optional()?;
    ensure!(
        existing.is_some(),
        "closing checkpoint lost its committed baseline"
    );
    Ok(ClosingCapture::AlreadyCommitted)
}

/// Read the exact exchange capture used by the broker's current checkpoint pointer.
pub(in crate::storage) fn load_for_exchange(
    connection: &Connection,
    objects: &ObjectStore,
    exchange: &Exchange,
    role: Role,
    expected_id: &str,
) -> Result<Option<CheckpointRecord>> {
    let owner = ExchangeOwner {
        session_id: &exchange.session_id,
        exchange_id: &exchange.id,
    };
    let column = match role {
        Role::Initial => "baseline_checkpoint_id",
        Role::Closing => "closing_checkpoint_id",
    };
    let checkpoint_id = connection
        .query_row(
            &format!("SELECT {column} FROM exchange WHERE session_id = ?1 AND id = ?2"),
            params![
                owner.session_id,
                super::admission::row_id(owner.exchange_id)?
            ],
            |row| row.get::<_, Option<String>>(0),
        )
        .optional()?
        .flatten();
    let Some(checkpoint_id) = checkpoint_id else {
        return Ok(None);
    };
    ensure!(
        checkpoint_id == expected_id,
        "checkpoint boundary changed during read"
    );
    load_manifest(connection, objects, owner.session_id, &checkpoint_id).map(Some)
}

fn validate_owner<'exchange>(
    connection: &Connection,
    exchange: &'exchange Exchange,
    checkpoint: &CheckpointRecord,
) -> Result<ExchangeOwner<'exchange>> {
    ensure!(
        !connection.is_autocommit(),
        "checkpoint capture requires a transaction"
    );
    ensure!(
        checkpoint.session_id == exchange.session_id
            && exchange.agent_id
                == crate::session::HarnessSession::primary_agent_id(&exchange.session_id),
        "checkpoint crosses exchange ownership"
    );
    Ok(ExchangeOwner {
        session_id: &exchange.session_id,
        exchange_id: &exchange.id,
    })
}

fn load_manifest(
    connection: &Connection,
    objects: &ObjectStore,
    session_id: &str,
    checkpoint_id: &str,
) -> Result<CheckpointRecord> {
    let mut manifest = artifact::checkpoint_get(connection, objects, checkpoint_id)?
        .with_context(|| format!("checkpoint {checkpoint_id} has no retained manifest"))?;
    let workspace: String = connection.query_row(
        "SELECT workspace_path FROM session WHERE id = ?1",
        [session_id],
        |row| row.get(0),
    )?;
    ensure!(
        crate::workspace::same(&manifest.workspace, &workspace),
        "checkpoint crossed a worktree boundary"
    );
    manifest.session_id = session_id.to_owned();
    manifest.id = checkpoint_id.to_owned();
    Ok(manifest)
}

#[cfg(test)]
mod tests {
    use crate::{
        exchange::{ExchangeOutcome, ExchangeState},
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
                anyhow::bail!("active task is not a goal");
            };
            let continuation = task
                .turn
                .as_ref()
                .and_then(|turn| turn.continuation.clone());
            Ok::<_, anyhow::Error>((goal.continuation.turn_count, continuation))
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
        assert!(format!("{failure:#}").contains("task close rejected"));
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

    #[test]
    fn ordinary_checkpoint_writes_reuse_the_manifest_and_commit_the_close_atomically() -> Result<()>
    {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&session("prior", "/workspace"))?;
        store.save_session(&session("session", "/workspace"))?;
        let mut checkpoint = CheckpointRecord {
            id: "original-capture".into(),
            session_id: "prior".into(),
            workspace: "/workspace".into(),
            head: "UNBORN".into(),
            tree: None,
            retained: None,
            file: Vec::new(),
            deleted: Vec::new(),
            checkout: Default::default(),
            excluded: Default::default(),
            created_at_ms: 31,
        };
        let original_id = store.save_checkpoint(&checkpoint)?;
        let mut exchange = running_exchange("1");
        store.save_allocated_exchange_opening(&mut exchange, None, None)?;
        checkpoint.id = "initial-capture".into();
        checkpoint.session_id.clone_from(&exchange.session_id);
        checkpoint.created_at_ms = 32;
        let initial = store.save_initial_checkpoint(&checkpoint, &exchange, "check-scope")?;
        assert_eq!(initial, original_id);
        exchange.checkpoint_before = Some(initial.clone());
        exchange.check_owner = Some("check-scope".into());

        let loaded = store
            .load_exchange_checkpoint(&exchange, Role::Initial)?
            .context("missing initial checkpoint")?;
        assert_eq!(loaded.id, original_id);
        assert_eq!(loaded.session_id, exchange.session_id);
        let check_owner: String = store.connection.query_row(
            "SELECT check_owner FROM exchange WHERE session_id = ?1 AND id = ?2",
            params![exchange.session_id, exchange.id],
            |row| row.get(0),
        )?;
        assert_eq!(check_owner, "check-scope");

        exchange.begin_finalization(ExchangeOutcome::Failed, 33)?;
        store.save_event_finalization(&exchange, 33)?;
        exchange.finish(ExchangeOutcome::Failed, 35)?;
        let mut different = checkpoint.clone();
        different.head = "intervening-edit".into();
        let different_id = store.checkpoint_identity(&different)?;
        exchange.checkpoint_after = Some(different_id.clone());
        assert!(
            store
                .save_event_final_checkpoint(&different, &exchange, Some("stale-baseline"), None)
                .is_err()
        );
        assert!(store.load_checkpoint(&different_id)?.is_none());
        assert_eq!(close_reference(&store, &exchange)?, None);
        let owner = ExchangeOwner {
            session_id: &exchange.session_id,
            exchange_id: &exchange.id,
        };
        assert_eq!(
            owner.finalization_outcome(&store.connection)?,
            Some(ExchangeOutcome::Failed)
        );

        exchange.checkpoint_after = Some(initial.clone());
        exchange.checkpoint_diff_text = Some(String::new());
        checkpoint.id = "closing-capture".into();
        checkpoint.created_at_ms = 35;
        store.save_event_final_checkpoint(&checkpoint, &exchange, Some(&initial), None)?;
        assert_eq!(
            store
                .exchange_id_in_state("session", ExchangeState::Failed)?
                .as_deref(),
            Some(exchange.id.as_str())
        );
        assert_eq!(
            close_reference(&store, &exchange)?,
            Some((35, Some(initial.clone())))
        );
        assert_eq!(owner.finalization_outcome(&store.connection)?, None);
        let source =
            IndexedCheckpointDiff::new(&exchange.session_id, initial.clone(), initial.clone());
        let (before, after, _) = source.load(root.path())?;
        assert_eq!(before.id, after.id);
        assert_eq!(before.session_id, exchange.session_id);
        assert_eq!(after.session_id, exchange.session_id);
        let reopened = store
            .load_exchange(&exchange.id)?
            .context("missing settled exchange")?;
        assert!(reopened.checkpoint_diff_text.is_none());
        store.save_event_final_checkpoint(&checkpoint, &reopened, Some(&initial), None)?;
        assert_eq!(
            close_reference(&store, &reopened)?,
            Some((35, Some(initial)))
        );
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
