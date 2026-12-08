use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};
use serde::{Deserialize, Serialize};

use crate::{checkpoint::CheckpointRecord, exchange::Exchange, storage::objects::ObjectStore};

use super::{artifact, exchange::ExchangeOwner};

/// Distinguish the workspace snapshot before work from its closing comparison point.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum Role {
    Initial,
    Closing,
}

/// Reference a retained checkpoint under one exchange boundary.
#[derive(Debug, Deserialize, Eq, PartialEq, Serialize)]
struct Capture {
    role: Role,
    checkpoint_id: String,
    #[serde(default)]
    check_owner: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    edits: Option<EditsSummary>,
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

/// Distinguish parsing a stored patch from preparing its display.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(crate) enum EditsUnavailableReason {
    InvalidPatch,
    InvalidDisplaySource,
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

/// Read the captured display summary without loading a manifest or workspace file.
pub(super) fn visible_edits(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    cutoff: i64,
) -> Result<Option<(EditsSummary, IndexedCheckpointDiff)>> {
    let Some(capture) = closing_in_cycle(connection, owner, cutoff)? else {
        return Ok(None);
    };
    let Some(summary) = capture.edits else {
        return Ok(None);
    };
    let before = find(connection, owner, Role::Initial, capture.event_id)?
        .context("saved comparison has no original baseline")?;
    Ok(Some((
        summary,
        IndexedCheckpointDiff::new(
            owner.session_id,
            before.checkpoint_id,
            capture.checkpoint_id,
        ),
    )))
}

/// Give the consumer the retained manifest identity and the event that pins it.
#[derive(Debug, Eq, PartialEq)]
pub(super) struct CapturedCheckpoint {
    pub(super) event_id: i64,
    pub(super) checkpoint_id: String,
    /// Scope that owns check change attribution starting at this baseline.
    pub(super) check_owner: Option<String>,
    pub(super) edits: Option<EditsSummary>,
}

/// Capture a reference from an exchange to an existing manifest in the caller's transaction.
///
/// An exact retry returns the original capture. Roll back the transaction on any error.
pub(super) fn capture(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    role: Role,
    checkpoint_id: &str,
    occurred_at_ms: i64,
) -> Result<i64> {
    capture_reference(
        connection,
        owner,
        Capture {
            role,
            checkpoint_id: checkpoint_id.to_owned(),
            check_owner: None,
            edits: None,
        },
        occurred_at_ms,
    )
}

fn capture_reference(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    capture: Capture,
    occurred_at_ms: i64,
) -> Result<i64> {
    ensure!(
        !connection.is_autocommit(),
        "checkpoint capture requires a transaction"
    );
    let previous = match capture.role {
        Role::Initial => find(connection, owner, Role::Initial, i64::MAX)?,
        Role::Closing => closing_in_cycle(connection, owner, i64::MAX)?,
    };
    if let Some(previous) = previous {
        ensure!(
            previous.checkpoint_id == capture.checkpoint_id
                && previous.check_owner == capture.check_owner
                && previous.edits == capture.edits,
            "exchange already captured another {:?} checkpoint",
            capture.role
        );
        return Ok(previous.event_id);
    }
    ensure!(
        crate::exchange::ExchangeOutcome::try_from(owner.state(connection)?).is_err(),
        "cannot add a checkpoint to a closed exchange"
    );
    artifact::checkpoint_manifest(connection, &capture.checkpoint_id)?.with_context(|| {
        format!(
            "checkpoint {} has no retained manifest",
            capture.checkpoint_id
        )
    })?;
    let details = serde_json::to_string(&capture)?;
    Ok(connection.query_row(
        "INSERT INTO session_event (session_id, exchange_id, kind, occurred_at_ms, details)
         VALUES (?1, ?2, 'checkpoint_captured', ?3, ?4) RETURNING event_id",
        params![owner.session_id, owner.exchange_id, occurred_at_ms, details],
        |row| row.get(0),
    )?)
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
        owner.state(connection)? == exchange.state()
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
    ensure!(
        find(connection, owner, Role::Closing, i64::MAX)?.is_none(),
        "initial checkpoint crosses the closing boundary"
    );
    let id = artifact::checkpoint_put(connection, objects, checkpoint)?;
    ensure!(
        exchange
            .checkpoint_before
            .as_deref()
            .is_none_or(|expected| expected == id),
        "initial checkpoint changed the exchange baseline"
    );
    capture_reference(
        connection,
        owner,
        Capture {
            role: Role::Initial,
            checkpoint_id: id.clone(),
            check_owner: Some(check_owner.to_owned()),
            edits: None,
        },
        checkpoint.created_at_ms,
    )?;
    Ok(id)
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
    edits: Option<EditsSummary>,
) -> Result<i64> {
    let owner = validate_owner(connection, exchange, checkpoint)?;
    ensure!(
        exchange.is_finished(),
        "closing checkpoint requires a terminal exchange view"
    );
    let id = artifact::checkpoint_put(connection, objects, checkpoint)?;
    ensure!(
        exchange.checkpoint_after.as_deref() == Some(id.as_str()),
        "closing checkpoint identity changed"
    );
    let baseline = find(connection, owner, Role::Initial, i64::MAX)?;
    let closing = closing_in_cycle(connection, owner, i64::MAX)?;
    if let Some(closing) = closing {
        ensure!(
            closing.checkpoint_id == id
                && edits
                    .as_ref()
                    .is_none_or(|summary| closing.edits.as_ref() == Some(summary))
                && baseline
                    .as_ref()
                    .map(|capture| capture.checkpoint_id.as_str())
                    == exchange.checkpoint_before.as_deref(),
            "checkpoint settlement conflicts with the committed boundaries"
        );
        return Ok(closing.event_id);
    }
    ensure!(
        previous_after.is_none(),
        "closing checkpoint lost its previous capture"
    );
    if let Some(baseline) = baseline {
        ensure!(
            previous_before == Some(baseline.checkpoint_id.as_str())
                && exchange.checkpoint_before.as_deref() == previous_before
                && baseline.check_owner == exchange.check_owner,
            "closing checkpoint lost its initial capture"
        );
    } else {
        ensure!(
            previous_before.is_none()
                && exchange.checkpoint_before.as_deref() == Some(id.as_str())
                && exchange.state() != crate::exchange::ExchangeState::Complete,
            "closing checkpoint has no admitted baseline"
        );
        capture_reference(
            connection,
            owner,
            Capture {
                role: Role::Initial,
                checkpoint_id: id.clone(),
                check_owner: exchange.check_owner.clone(),
                edits: None,
            },
            checkpoint.created_at_ms,
        )?;
    }
    capture_reference(
        connection,
        owner,
        Capture {
            role: Role::Closing,
            checkpoint_id: id,
            check_owner: None,
            edits,
        },
        checkpoint.created_at_ms,
    )
}

/// Seek the closing capture of the cycle visible through the cutoff.
pub(super) fn closing_in_cycle(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    cutoff: i64,
) -> Result<Option<CapturedCheckpoint>> {
    let continued = owner.continuation_start(connection, cutoff)?;
    Ok(find(connection, owner, Role::Closing, cutoff)?
        .filter(|capture| continued.is_none_or(|start| capture.event_id > start)))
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
    let manifest = load(connection, objects, owner, role, i64::MAX)?;
    if let Some(manifest) = &manifest {
        ensure!(
            manifest.id == expected_id,
            "checkpoint boundary changed during read"
        );
    }
    Ok(manifest)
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
    let workspace: String = connection
        .query_row(
            "SELECT workspace_path FROM session WHERE id = ?1 AND deleted = 0",
            [&exchange.session_id],
            |row| row.get(0),
        )
        .context("checkpoint session is unavailable")?;
    ensure!(
        crate::workspace::same(&checkpoint.workspace, &workspace),
        "checkpoint crossed a worktree boundary"
    );
    Ok(ExchangeOwner {
        session_id: &exchange.session_id,
        exchange_id: &exchange.id,
    })
}

/// Resolve a checkpoint reference without opening its manifest or retained workspace files.
///
/// A historical caller supplies the inclusive visibility cutoff for this exchange owner.
pub(super) fn find(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    role: Role,
    through_event_id: i64,
) -> Result<Option<CapturedCheckpoint>> {
    let role_key = match role {
        Role::Initial => "initial",
        Role::Closing => "closing",
    };
    let row: Option<(i64, String)> = connection
        .query_row(
            "SELECT event_id, details FROM session_event
         WHERE exchange_id = ?1 AND session_id = ?2 AND kind = 'checkpoint_captured'
             AND json_extract(details, '$.role') = ?3 AND event_id <= ?4
         ORDER BY event_id DESC LIMIT 1",
            params![
                owner.exchange_id,
                owner.session_id,
                role_key,
                through_event_id
            ],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )
        .optional()?;
    row.map(|(event_id, details)| {
        let capture: Capture = serde_json::from_str(&details)?;
        Ok(CapturedCheckpoint {
            event_id,
            checkpoint_id: capture.checkpoint_id,
            check_owner: capture.check_owner,
            edits: capture.edits,
        })
    })
    .transpose()
}

/// Load a visible capture for comparison or restoration under its original exchange owner.
///
/// The shared manifest can have been written first by another session in the same workspace.
/// Use the capture's owner and retained checkpoint ID when handing the record to restore.
pub(super) fn load(
    connection: &Connection,
    objects: &ObjectStore,
    owner: ExchangeOwner<'_>,
    role: Role,
    through_event_id: i64,
) -> Result<Option<CheckpointRecord>> {
    let Some(capture) = find(connection, owner, role, through_event_id)? else {
        return Ok(None);
    };
    load_manifest(
        connection,
        objects,
        owner.session_id,
        &capture.checkpoint_id,
    )
    .map(Some)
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
    fn indexed_task_decision_commits_once_per_close_across_reopen() -> Result<()> {
        use super::super::turn::{TurnFinish, TurnOwner, TurnTiming};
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
        let first_turn = "1";
        let second_turn = "2";
        let finish_turn = |store: &mut SqliteStore, turn_id, now_ms| -> Result<_> {
            let turn = TurnOwner {
                session_id: &session.id,
                exchange_id: &exchange.id,
                turn_id,
            };
            let transaction = store.connection.transaction()?;
            turn.request(&transaction, now_ms)?;
            turn.observe_timing(
                &transaction,
                now_ms,
                TurnTiming {
                    native_started_at_ms: Some(now_ms),
                    observed_duration_ms: None,
                    access_label: None,
                },
            )?;
            turn.finish(
                &transaction,
                now_ms + 1,
                &TurnFinish {
                    outcome: forge_provider_api::turn::TurnOutcome::Completed {
                        stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                    },
                    checkpoint_id: None,
                    observed_duration_ms: None,
                    reported_duration_ms: None,
                    cause: None,
                },
            )?;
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
        let first = finish_turn(&mut store, first_turn, 2)?;
        store.connection.execute_batch(
            "CREATE TEMP TRIGGER reject_close_task BEFORE UPDATE OF task ON session
             BEGIN SELECT RAISE(ABORT, 'task close rejected'); END;",
        )?;
        let failure = store.save_foreground_task_close(&first, None).unwrap_err();
        assert!(format!("{failure:#}").contains("task close rejected"));
        assert_eq!(charged(&store)?.0, 0);
        assert_eq!(owner.state(&store.connection)?, ExchangeState::Finalizing);
        assert!(
            super::super::exchange::latest_local_close(&store.connection, &session.id)?.is_none()
        );
        store
            .connection
            .execute_batch("DROP TRIGGER reject_close_task")?;
        assert_eq!(
            store.save_foreground_task_close(&first, None)?,
            Some(TaskKind::Goal)
        );
        let first_close =
            super::super::exchange::latest_local_close(&store.connection, &session.id)?
                .context("first close")?;
        let (count, successor) = charged(&store)?;
        assert_eq!(count, 1);
        let successor = successor.context("first close successor")?;

        drop(store);
        let mut store = SqliteStore::open(directory.path())?;
        store.lock_session(&session.id, "replacement-owner")?;
        assert!(store.save_foreground_task_close(&first, None)?.is_none());
        let (count, retained) = charged(&store)?;
        assert_eq!(count, 1);
        assert_eq!(retained.context("retained successor")?.id, successor.id);
        let transaction = store.connection.transaction()?;
        owner.continue_completed(
            &transaction,
            6,
            &serde_json::json!({
                "previous_close_event_id": first_close.event_id,
            })
            .to_string(),
        )?;
        transaction.commit()?;
        let second = finish_turn(&mut store, second_turn, 7)?;
        let stale = store.save_foreground_task_close(&first, None).unwrap_err();
        assert!(format!("{stale:#}").contains("lost its final native turn"));
        assert_eq!(charged(&store)?.0, 1);
        assert_eq!(
            store.save_foreground_task_close(&second, None)?,
            Some(TaskKind::Goal)
        );
        let second_close =
            super::super::exchange::latest_local_close(&store.connection, &session.id)?
                .context("second close")?;
        assert!(second_close.event_id > first_close.event_id);
        assert!(store.save_foreground_task_close(&second, None)?.is_none());
        assert_eq!(charged(&store)?.0, 2);
        Ok(())
    }

    #[test]
    fn resumed_exchange_preserves_the_original_close_at_its_cutoff() -> Result<()> {
        use super::super::{
            exchange::hydrate,
            exchange_summary,
            turn::{TurnOwner, TurnTiming},
        };

        let directory = tempfile::tempdir()?;
        let mut store = SqliteStore::open(directory.path())?;
        store.save_session(&session("session", "/workspace"))?;
        let mut exchange = running_exchange("1");
        store.save_allocated_exchange_opening(&mut exchange, None, None)?;
        let exchange_id = exchange.id.clone();
        let owner = ExchangeOwner {
            session_id: "session",
            exchange_id: &exchange_id,
        };
        let checkpoint = |head: &str, created_at_ms| CheckpointRecord {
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
        let initial = checkpoint("initial", 2);
        let original = checkpoint("first-close", 3);
        let final_capture = checkpoint("second-close", 7);
        let initial_id = store.save_initial_checkpoint(&initial, &exchange, "check-scope")?;
        exchange.checkpoint_before = Some(initial_id.clone());
        exchange.check_owner = Some("check-scope".into());
        let original_id = store.checkpoint_identity(&original)?;
        exchange.checkpoint_after = Some(original_id.clone());
        exchange.checkpoint_diff_text = Some(String::new());
        exchange.finish(ExchangeOutcome::Complete, 4)?;
        store.save_event_final_checkpoint(&original, &exchange, Some(&initial_id), None)?;
        let first_close = super::super::exchange::latest_local_close(&store.connection, "session")?
            .context("missing original close")?;
        let original_summary =
            exchange_summary::read_one(&store.connection, "session", &exchange.id)?
                .context("missing original exchange summary")?;
        assert_eq!(
            original_summary.file_checkpoint_after_id.as_deref(),
            Some(original_id.as_str())
        );
        let (_, original_comparison) =
            visible_edits(&store.connection, owner, first_close.event_id)?
                .context("missing original comparison")?;

        let transaction = store.connection.transaction()?;
        owner.continue_completed(
            &transaction,
            5,
            &serde_json::json!({
                "previous_close_event_id": first_close.event_id,
            })
            .to_string(),
        )?;
        let turn = TurnOwner {
            session_id: "session",
            exchange_id: &exchange.id,
            turn_id: "1",
        };
        turn.request(&transaction, 6)?;
        turn.observe_timing(
            &transaction,
            6,
            TurnTiming {
                native_started_at_ms: Some(6),
                observed_duration_ms: None,
                access_label: None,
            },
        )?;
        transaction.commit()?;
        assert!(!store.has_exchange_summary("session", &exchange.id)?);
        let reopened = store
            .load_exchange(&exchange.id)?
            .context("missing resumed exchange")?;
        assert_eq!(reopened.state(), ExchangeState::Running);
        assert_eq!(reopened.turn.len(), 1);
        assert!(reopened.checkpoint_after.is_none());
        assert!(visible_edits(&store.connection, owner, i64::MAX)?.is_none());

        let transaction = store.connection.transaction()?;
        turn.finish(
            &transaction,
            7,
            &super::super::turn::TurnFinish {
                outcome: forge_provider_api::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                },
                checkpoint_id: None,
                observed_duration_ms: None,
                reported_duration_ms: None,
                cause: None,
            },
        )?;
        transaction.commit()?;
        let mut resumed = store
            .load_exchange(&exchange.id)?
            .context("missing settled turn")?;
        let final_id = store.checkpoint_identity(&final_capture)?;
        resumed.checkpoint_after = Some(final_id.clone());
        resumed.checkpoint_diff_text = Some(String::new());
        resumed.finish(ExchangeOutcome::Complete, 8)?;
        store.save_event_final_checkpoint(&final_capture, &resumed, Some(&initial_id), None)?;
        let summaries = exchange_summary::read_local(&store.connection, "session")?;
        assert_eq!(summaries.len(), 1);
        assert_eq!(summaries[0].exchange_id, original_summary.exchange_id);
        let final_close = super::super::exchange::latest_local_close(&store.connection, "session")?
            .context("missing final close")?;
        assert!(final_close.event_id > first_close.event_id);
        assert_eq!(
            summaries[0].file_checkpoint_after_id.as_deref(),
            Some(final_id.as_str())
        );
        let current = store
            .load_exchange(&exchange.id)?
            .context("missing final exchange")?;
        assert_eq!(current.state(), ExchangeState::Complete);
        assert_eq!(current.checkpoint_after.as_deref(), Some(final_id.as_str()));
        let prior = hydrate::load_through(
            &store.connection,
            &exchange.id,
            Some(directory.path()),
            true,
            first_close.event_id,
        )?
        .context("missing exchange through its first close")?;
        assert_eq!(prior.state(), ExchangeState::Complete);
        assert_eq!(
            prior.checkpoint_after.as_deref(),
            Some(original_id.as_str())
        );
        assert!(prior.turn.is_empty());

        let (_, prior_comparison) = visible_edits(&store.connection, owner, first_close.event_id)?
            .context("missing comparison through the original close")?;
        let (_, latest_comparison) = visible_edits(&store.connection, owner, i64::MAX)?
            .context("missing comparison through the latest close")?;
        assert_eq!(prior_comparison, original_comparison);
        assert_ne!(latest_comparison, original_comparison);
        let (before_original, after_original, _) = original_comparison.load(directory.path())?;
        let (before_latest, after_latest, _) = latest_comparison.load(directory.path())?;
        assert_eq!(before_original.id, initial_id);
        assert_eq!(before_latest.id, initial_id);
        assert_eq!(after_original.id, original_id);
        assert_eq!(after_latest.id, final_id);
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
        let owner = ExchangeOwner {
            session_id: &exchange.session_id,
            exchange_id: &exchange.id,
        };
        let capture = find(&store.connection, owner, Role::Initial, i64::MAX)?
            .context("missing initial capture")?;
        assert_eq!(capture.check_owner.as_deref(), Some("check-scope"));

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
        assert_eq!(
            store
                .exchange_id_in_state("session", ExchangeState::Finalizing)?
                .as_deref(),
            Some(exchange.id.as_str())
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
        let owner = ExchangeOwner {
            session_id: &exchange.session_id,
            exchange_id: &exchange.id,
        };
        let closing = find(&store.connection, owner, Role::Closing, i64::MAX)?
            .context("missing terminal capture")?;
        let close =
            super::super::exchange::latest_local_close(&store.connection, &exchange.session_id)?
                .context("missing exchange close")?;
        assert_eq!(closing.checkpoint_id, initial);
        assert_eq!(
            close.details.closing_checkpoint_event_id,
            Some(closing.event_id)
        );
        assert!(closing.event_id < close.event_id);
        assert!(visible_edits(&store.connection, owner, closing.event_id - 1)?.is_none());
        let (summary, source) = visible_edits(&store.connection, owner, close.event_id)?
            .context("missing compact comparison")?;
        assert_eq!(
            summary,
            EditsSummary::Compared {
                files: 0,
                additions: 0,
                deletions: 0
            }
        );
        let (before, after, _) = source.load(root.path())?;
        assert_eq!(before.id, after.id);
        assert_eq!(before.session_id, exchange.session_id);
        assert_eq!(after.session_id, exchange.session_id);
        let reopened = store
            .load_exchange(&exchange.id)?
            .context("missing settled exchange")?;
        assert!(reopened.checkpoint_diff_text.is_none());
        store.save_event_final_checkpoint(&checkpoint, &reopened, Some(&initial), None)?;
        let retry = find(&store.connection, owner, Role::Closing, i64::MAX)?
            .context("missing closing checkpoint after retry")?;
        assert_eq!(retry, closing);
        Ok(())
    }

    #[test]
    fn checkpoint_roles_share_manifest_and_obey_event_visibility() -> Result<()> {
        let mut connection = Connection::open_in_memory()?;
        super::super::schema::initialize_current(&mut connection)?;
        let transaction = connection.transaction()?;
        transaction.execute_batch(
            "INSERT INTO session (id, workspace_path, name, session_type, provider, settings, deleted, created_at_ms, updated_at_ms)
             VALUES ('source', '/workspace', 'Source', 0, 'codex', '{}', 0, 1, 1);
             INSERT INTO artifact VALUES (1, 'object', 'capture', 3);
             INSERT INTO checkpoint VALUES ('checkpoint', 1);",
        )?;
        let owner = ExchangeOwner {
            session_id: "source",
            exchange_id: "1",
        };
        owner.open(&transaction, 1, ExchangeState::Running)?;
        let initial = capture(&transaction, owner, Role::Initial, "checkpoint", 2)?;
        let closing = capture(&transaction, owner, Role::Closing, "checkpoint", 3)?;
        assert!(initial < closing);
        assert_eq!(
            capture(&transaction, owner, Role::Closing, "checkpoint", 4)?,
            closing
        );
        assert!(capture(&transaction, owner, Role::Closing, "other", 4).is_err());
        assert_eq!(find(&transaction, owner, Role::Closing, initial)?, None);
        assert_eq!(
            find(&transaction, owner, Role::Closing, closing)?,
            Some(CapturedCheckpoint {
                event_id: closing,
                checkpoint_id: "checkpoint".to_owned(),
                check_owner: None,
                edits: None,
            })
        );
        Ok(())
    }
}
