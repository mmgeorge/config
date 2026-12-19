//! Retain the exact checkpoint pair attached to a single exchange.
use crate::ensure;
use crate::{Context, Result};
use crate::{artifact, exchange::ExchangeOwner};
use forge_checkpoint::{CheckpointRecord, ObjectStore};
use forge_exchange::{Exchange, ExchangeState};
use rusqlite::{Connection, OptionalExtension, params};
use serde::{Deserialize, Serialize};
use std::path::Path;

/// Distinguish the workspace snapshot before work from its closing comparison point.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum Role {
    Initial,
    Closing,
}

/// Pin the checkpoint pair in the original exchange that the document can see.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct IndexedCheckpointDiff {
    session_id: String,
    exchange_id: i64,
    pub before: String,
    pub after: String,
}

impl IndexedCheckpointDiff {
    /// Address the two exact file snapshots selected by the saved display record.
    pub fn new(session_id: &str, exchange_id: i64, before: String, after: String) -> Self {
        Self {
            session_id: session_id.to_owned(),
            exchange_id,
            before,
            after,
        }
    }

    /// Load both file snapshots by their saved IDs in one read transaction.
    #[expect(
        clippy::disallowed_methods,
        reason = "read both snapshots under the addressed historical checkpoint lease"
    )]
    pub fn load(
        &self,
        root: &std::path::Path,
    ) -> Result<(CheckpointRecord, CheckpointRecord, ObjectStore)> {
        let history = crate::database::HistoryConnection::read_only(root)?;
        let objects = crate::objects::open(root)?;
        let snapshot = history.unchecked_transaction()?;
        let workspace: Option<String> = snapshot
            .query_row(
                "SELECT workspace_path FROM exchange WHERE id = ?1 AND session_id = ?2
                   AND baseline_checkpoint_id = ?3 AND closing_checkpoint_id = ?4",
                params![self.exchange_id, self.session_id, self.before, self.after],
                |row| row.get(0),
            )
            .optional()?
            .context("checkpoint pair is not retained by this session")?;
        let initial = load_manifest(
            &snapshot,
            &objects,
            &self.session_id,
            &self.before,
            workspace.as_deref(),
        )?;
        let closing = load_manifest(
            &snapshot,
            &objects,
            &self.session_id,
            &self.after,
            workspace.as_deref(),
        )?;
        ensure!(
            forge_checkpoint::same_workspace(&initial.workspace, &closing.workspace),
            "checkpoint pair spans different capture worktrees"
        );
        snapshot.commit()?;
        Ok((initial, closing, objects))
    }
}

/// Publish the initial checkpoint with the check scope before opening the tool gate.
pub fn capture_initial(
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
            super::identity::row_id(owner.exchange_id)?,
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

pub enum ClosingCapture {
    Prepared,
    AlreadyCommitted,
}

/// Publish the final capture in the transaction about to close the exchange.
///
/// A failed pre-submission exchange can use the same manifest for both boundaries.
/// A completed exchange must preserve the baseline that authorized provider work.
pub fn capture_final(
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
            && (previous_before.is_some() || exchange.state() != ExchangeState::Complete),
        "closing checkpoint lost its initial capture"
    );

    // A cancelled or failed pre-submission exchange can use one snapshot for both boundaries.
    let updated = connection.execute(
        "UPDATE exchange SET baseline_checkpoint_id = ?3
         WHERE session_id = ?1 AND id = ?2 AND baseline_checkpoint_id IS ?4
           AND check_owner IS ?5 AND closing_checkpoint_id IS NULL",
        params![
            owner.session_id,
            super::identity::row_id(owner.exchange_id)?,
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
                super::identity::row_id(owner.exchange_id)?,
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
pub fn load_for_exchange(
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
    let checkpoint = connection
        .query_row(
            &format!(
                "SELECT {column}, workspace_path FROM exchange WHERE session_id = ?1 AND id = ?2"
            ),
            params![
                owner.session_id,
                super::identity::row_id(owner.exchange_id)?
            ],
            |row| {
                Ok((
                    row.get::<_, Option<String>>(0)?,
                    row.get::<_, Option<String>>(1)?,
                ))
            },
        )
        .optional()?;
    let Some((Some(checkpoint_id), workspace)) = checkpoint else {
        return Ok(None);
    };
    ensure!(
        checkpoint_id == expected_id,
        "checkpoint boundary changed during read"
    );
    load_manifest(
        connection,
        objects,
        owner.session_id,
        &checkpoint_id,
        workspace.as_deref(),
    )
    .map(Some)
}

/// Verify that every exchange contributing to file undo belongs to the live destination repository.
///
/// A pre-migration checkpoint can prove its capture worktree, but never authorizes a different
/// worktree. Discovery of the old path cannot establish which repository was there at capture.
pub fn restore_repository<'a>(
    connection: &Connection,
    objects: &ObjectStore,
    root: &Path,
    exchanges: impl IntoIterator<Item = &'a Exchange>,
) -> Result<String> {
    let workspace = root.to_str().context("restore workspace is not UTF-8")?;
    let repository = crate::session::row::repository_id(workspace)?
        .context("restore destination has no Git repository")?;
    let mut origin = connection.prepare_cached(
        "SELECT workspace_path, repository_id, coalesce(baseline_checkpoint_id, closing_checkpoint_id)
         FROM exchange WHERE session_id = ?1 AND id = ?2",
    )?;
    for exchange in exchanges {
        let (source_workspace, source_repository, checkpoint) = origin.query_row(
            params![exchange.session_id, super::identity::row_id(&exchange.id)?],
            |row| {
                Ok((
                    row.get::<_, Option<String>>(0)?,
                    row.get::<_, Option<String>>(1)?,
                    row.get::<_, Option<String>>(2)?,
                ))
            },
        )?;
        if let Some(source_repository) = source_repository {
            ensure!(
                source_repository == repository,
                "exchange {} belongs to another repository",
                exchange.id
            );
            continue;
        }
        let source_workspace = match (source_workspace, checkpoint) {
            (Some(source), _) => source,
            (None, Some(checkpoint)) => {
                load_manifest(connection, objects, &exchange.session_id, &checkpoint, None)?
                    .workspace
            }
            // Legacy exchanges without checkpoints contribute no file snapshot.
            (None, None) => continue,
        };
        ensure!(
            forge_checkpoint::same_workspace(&source_workspace, workspace),
            "exchange {} has no recorded repository identity for cross-worktree restore",
            exchange.id
        );
    }
    Ok(repository)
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
            && exchange.agent_id == forge_thread_identity::primary_agent_id(&exchange.session_id),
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
    workspace: Option<&str>,
) -> Result<CheckpointRecord> {
    let mut manifest = artifact::checkpoint_get(connection, objects, checkpoint_id)?
        .with_context(|| format!("checkpoint {checkpoint_id} has no retained manifest"))?;
    ensure!(
        workspace
            .is_none_or(|workspace| forge_checkpoint::same_workspace(&manifest.workspace, workspace)),
        "checkpoint does not match the exchange capture worktree"
    );
    manifest.session_id = session_id.to_owned();
    manifest.id = checkpoint_id.to_owned();
    Ok(manifest)
}
