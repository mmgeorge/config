use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};
use std::path::PathBuf;

use crate::{
    checks::{CheckRun, CheckState},
    storage::{SqliteStore, objects::ObjectStore},
};

use super::super::{
    artifact::{
        ReferenceScope, StorageKind,
        record::{
            ArtifactContent, ArtifactId, artifact_get, artifact_replace, reference_list,
            reference_put, reference_record,
        },
    },
    exchange::ExchangeOwner,
    state_code::StateCode,
};
use super::{
    CheckFinish, CheckFinishOrigin, CheckOwner, CheckRunState, INVOCATION, PROGRESS, record,
};

const TOOL_RECEIPT: &str = "tool_receipt";
const OUTPUT: &str = "output";
const STDOUT: &str = "stdout";
const STDERR: &str = "stderr";
const STRUCTURED_LOG: &str = "structured_log";

/// Visit artifact identities whose payloads contain complete indexed check evidence.
pub(in crate::storage::event_store) fn visit_record_artifacts(
    connection: &Connection,
    mut visit: impl FnMut(String, ArtifactId) -> Result<()>,
) -> Result<()> {
    let mut query = connection.prepare(
        "SELECT owner_id, artifact_id FROM artifact_reference
         WHERE owner_kind = 'check' AND role IN (?1, ?2)
         UNION ALL SELECT id, result_artifact_id FROM \"check\" WHERE result_artifact_id IS NOT NULL",
    )?;
    let mut rows = query.query([INVOCATION, PROGRESS])?;
    while let Some(row) = rows.next()? {
        visit(row.get(0)?, row.get(1)?)?;
    }
    Ok(())
}

impl SqliteStore {
    /// Get the collected results of an unfinished exchange that still own delivery authority.
    pub(crate) fn collected_check_results(
        &self,
        session_id: &str,
        exchange_id: &str,
    ) -> Result<Vec<String>> {
        record::replayable_results(
            &self.connection,
            ExchangeOwner {
                session_id,
                exchange_id,
            },
        )
    }

    /// Check whether the original visible exchange can receive internal check results.
    pub(crate) fn event_accepts_check_result(
        &self,
        session_id: &str,
        exchange_id: &str,
    ) -> Result<bool> {
        use crate::exchange::{ExchangeState, HistoryDisposition};
        Ok(self.connection.query_row(
            "SELECT EXISTS (
                 SELECT 1 FROM exchange
                 WHERE id = ?1 AND session_id = ?2 AND state = ?3
                   AND history_disposition = ?4 AND retracted_at_ms IS NULL
             )",
            params![
                exchange_id,
                session_id,
                StateCode(ExchangeState::Running),
                StateCode(HistoryDisposition::Current),
            ],
            |row| row.get(0),
        )?)
    }

    /// Resolve the retained log selected by an activated historical check row.
    pub(crate) fn saved_check_log(
        &self,
        run_id: &str,
        ordinal: usize,
        structured: bool,
    ) -> Result<Option<(PathBuf, u64)>> {
        let ordinal = u64::try_from(ordinal)?;
        self.read_snapshot(|| {
            let id = self
                .connection
                .query_row(
                    "SELECT artifact_id FROM artifact_reference
                 WHERE owner_kind = 'check' AND owner_id = ?1 AND ordinal = ?2
                   AND role IN (?3, ?4)
                 ORDER BY role = ?4 DESC LIMIT 1",
                    params![
                        run_id,
                        ordinal,
                        OUTPUT,
                        structured.then_some(STRUCTURED_LOG)
                    ],
                    |row| row.get(0),
                )
                .optional()?;
            let Some(id) = id else { return Ok(None) };
            let artifact = artifact_get(&self.connection, id)?
                .context("check log reference points to a missing artifact")?;
            ensure!(
                artifact.content.storage_kind == StorageKind::Object,
                "check log is not in the object store"
            );
            Ok(Some((
                self.objects.path(&artifact.content.object_key)?,
                artifact.content.byte_length,
            )))
        })
    }

    /// Get the exact exchange's original tool checks that still require delivery.
    pub(crate) fn pending_event_check_results(
        &self,
        session_id: &str,
        exchange_id: &str,
    ) -> Result<Vec<String>> {
        super::pending_result_ids(
            &self.connection,
            ExchangeOwner {
                session_id,
                exchange_id,
            },
        )
    }

    /// Read tool checks whose result authority an indexed Stop retired.
    pub(crate) fn retired_event_check_results(&self, session_id: &str) -> Result<Vec<String>> {
        let mut statement = self.connection.prepare_cached(
            "SELECT retired.item_id FROM session_event AS retired
             WHERE retired.session_id = ?1 AND retired.kind = 'check_retired'
               AND EXISTS (SELECT 1 FROM artifact_reference AS receipt
                 WHERE receipt.owner_kind = 'check' AND receipt.owner_id = retired.item_id
                   AND receipt.role = 'tool_receipt')
             ORDER BY retired.item_id",
        )?;
        Ok(statement
            .query_map([session_id], |row| row.get(0))?
            .collect::<rusqlite::Result<_>>()?)
    }

    /// Persist an exchange-owned run in the indexed backend.
    ///
    /// Session-owned checks have no exchange settlement obligation.
    pub(crate) fn event_check_write(
        &mut self,
        run: &CheckRun,
        tool_receipt: Option<&[u8]>,
    ) -> Result<bool> {
        if run.owner.exchange_id().is_none() {
            return Ok(false);
        }
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        write(&transaction, &self.objects, run)?;
        if let Some(receipt) = tool_receipt {
            reference_put(
                &transaction,
                &self.objects,
                scope(&run.id, TOOL_RECEIPT),
                0,
                None,
                receipt,
            )?;
        }
        let exchange_id = run
            .owner
            .exchange_id()
            .context("check result requires an exchange owner")?;
        super::super::exchange_summary::refresh_closed(
            &transaction,
            ExchangeOwner {
                session_id: run.owner.session_id(),
                exchange_id,
            },
        )?;
        transaction.commit()?;
        Ok(true)
    }

    /// Load exchange check results from their committed metadata and artifacts.
    pub(crate) fn event_check_history(&self, session_id: &str) -> Result<Option<Vec<CheckRun>>> {
        self.read_snapshot(|| history(&self.connection, &self.objects, session_id))
            .map(Some)
    }

    /// Read committed tool receipts for the session or a single authenticated exchange.
    pub(crate) fn event_check_tool_receipts(
        &self,
        session_id: &str,
        exchange_id: Option<&str>,
    ) -> Result<Option<Vec<Vec<u8>>>> {
        self.read_snapshot(|| {
            let query = if exchange_id.is_some() {
                "SELECT run.id FROM \"check\" AS run JOIN exchange ON exchange.id = run.exchange_id
                 WHERE exchange.session_id = ?1 AND exchange.id = ?2"
            } else {
                "SELECT run.id FROM \"check\" AS run JOIN exchange ON exchange.id = run.exchange_id
                 WHERE exchange.session_id = ?1"
            };
            let mut statement = self.connection.prepare(query)?;
            let mut rows = if let Some(exchange_id) = exchange_id {
                statement.query(params![session_id, exchange_id])?
            } else {
                statement.query([session_id])?
            };
            let mut receipts = Vec::new();
            while let Some(row) = rows.next()? {
                let id: String = row.get(0)?;
                if let Some(receipt) =
                    read_bytes(&self.connection, &self.objects, &id, TOOL_RECEIPT)?
                {
                    receipts.push(receipt);
                }
            }
            Ok(Some(receipts))
        })
    }
}

/// Apply one supervisor snapshot to the check and artifact records in the caller's transaction.
pub(super) fn write(connection: &Connection, objects: &ObjectStore, run: &CheckRun) -> Result<()> {
    let exchange_id = run
        .owner
        .exchange_id()
        .context("check result requires an exchange owner")?;
    let owner = CheckOwner {
        exchange: ExchangeOwner {
            session_id: run.owner.session_id(),
            exchange_id,
        },
        check_id: &run.id,
    };
    let mut existing = owner.current(connection)?;
    if existing.is_none() {
        let name = run
            .commands
            .first()
            .and_then(|command| command.context.as_ref())
            .map_or("checks", |command| command.name.as_str());
        let automatic = run
            .context
            .as_ref()
            .is_some_and(|context| context.automatic);
        if automatic {
            owner.admit_with_policy(connection, run.started_at_ms, name, true)?;
        } else {
            owner.admit(connection, run.started_at_ms, name)?;
        }
        write_record(connection, objects, run, INVOCATION)?;
        if run.state == CheckState::Running || run.completed_at_ms.is_some() {
            owner.start(connection, run.started_at_ms)?;
        }
        existing = owner.current(connection)?;
    } else {
        let invocation = read_record(connection, objects, &run.id, INVOCATION)?
            .context("check execution has no retained invocation")?;
        ensure!(
            invocation.owner == run.owner
                && invocation.revision == run.revision
                && invocation.started_at_ms == run.started_at_ms,
            "check result changed its admitted invocation"
        );
        if run.state == CheckState::Running
            && existing
                .as_ref()
                .is_some_and(|record| record.state == CheckRunState::Command(CheckState::Pending))
        {
            owner.start(connection, run.started_at_ms)?;
        }
    }
    if let Some(completed_at) = run.completed_at_ms {
        let exit_code = match run.commands.as_slice() {
            [command] => command.exit_code,
            _ => None,
        };
        if existing
            .as_ref()
            .is_some_and(|record| record.state == CheckRunState::Command(CheckState::Running))
        {
            owner.collect(connection, completed_at, exit_code)?;
        }
        let previous = existing
            .as_ref()
            .and_then(|record| record.result.as_ref())
            .map(|result| result.artifact_id);
        let artifact =
            artifact_replace(connection, objects, previous, &crate::codec::to_vec(run)?)?;
        write_logs(connection, objects, run)?;
        owner.finish(
            connection,
            completed_at,
            CheckFinish {
                outcome: run.state,
                exit_code,
                diagnostic: None,
                facts: Some(crate::buffer::projection::CheckRunFacts::capture(run)),
                origin: CheckFinishOrigin::Collected,
            },
            artifact.id,
        )?;
        connection.execute(
            "DELETE FROM artifact_reference WHERE owner_kind = 'check' AND owner_id = ?1 AND role = ?2",
            params![run.id, PROGRESS],
        )?;
    } else if existing.is_some_and(|record| {
        matches!(
            record.state,
            CheckRunState::Command(CheckState::Pending | CheckState::Running)
                | CheckRunState::Collecting
        )
    }) {
        let references = reference_list(connection, scope(&run.id, PROGRESS))?;
        let previous = references.first().map(|reference| reference.artifact.id);
        let artifact =
            artifact_replace(connection, objects, previous, &crate::codec::to_vec(run)?)?;
        let details =
            crate::codec::to_string(&crate::buffer::projection::CheckRunFacts::capture(run))?;
        connection.execute(
            "INSERT INTO artifact_reference (owner_kind, owner_id, role, ordinal, artifact_id, details)
             VALUES ('check', ?1, ?2, 0, ?3, ?4)
             ON CONFLICT(owner_kind, owner_id, role, ordinal)
             DO UPDATE SET artifact_id = excluded.artifact_id, details = excluded.details",
            params![run.id, PROGRESS, artifact.id, details],
        )?;
    }
    Ok(())
}

/// Rebuild results from the committed artifacts and lifecycle of this session's runs.
pub(super) fn history(
    connection: &Connection,
    objects: &ObjectStore,
    session_id: &str,
) -> Result<Vec<CheckRun>> {
    let mut query = connection.prepare(
        "SELECT CAST(run.exchange_id AS TEXT), run.id FROM \"check\" AS run
         JOIN exchange ON exchange.id = run.exchange_id
         WHERE exchange.session_id = ?1 ORDER BY run.admitted_at_ms, run.id",
    )?;
    let identities = query.query_map([session_id], |row| {
        Ok((row.get::<_, String>(0)?, row.get::<_, String>(1)?))
    })?;
    let mut history = Vec::new();
    for identity in identities {
        let (exchange_id, id) = identity?;
        let owner = CheckOwner {
            exchange: ExchangeOwner {
                session_id,
                exchange_id: &exchange_id,
            },
            check_id: &id,
        };
        history.push(retained_run(connection, objects, owner)?);
    }
    Ok(history)
}

/// Load one authenticated retained attempt and resolve its original log addresses.
pub(in crate::storage::event_store) fn retained_run(
    connection: &Connection,
    objects: &ObjectStore,
    owner: CheckOwner<'_>,
) -> Result<CheckRun> {
    let id = owner.check_id;
    let saved = owner
        .current(connection)?
        .context("check does not belong to the selected exchange")?;
    let mut run = if let Some(run) = saved.load_result(connection, objects, owner.exchange)? {
        run
    } else {
        record::stored_run(connection, objects, id)?
    };
    ensure!(
        run.id == id
            && run.owner.session_id() == owner.exchange.session_id
            && run.owner.exchange_id() == Some(owner.exchange.exchange_id),
        "retained check belongs to another exchange"
    );
    restore_log_paths(connection, objects, &mut run)?;
    Ok(run)
}

fn scope<'check>(id: &'check str, role: &'static str) -> ReferenceScope<'check> {
    ReferenceScope {
        owner_kind: "check",
        owner_id: id,
        role,
    }
}

fn write_record(
    connection: &Connection,
    objects: &ObjectStore,
    run: &CheckRun,
    role: &'static str,
) -> Result<()> {
    let details = crate::codec::to_value(&crate::buffer::projection::CheckRunFacts::capture(run))?;
    reference_put(
        connection,
        objects,
        scope(&run.id, role),
        0,
        Some(&details),
        &crate::codec::to_vec(run)?,
    )?;
    Ok(())
}

fn read_record(
    connection: &Connection,
    objects: &ObjectStore,
    id: &str,
    role: &'static str,
) -> Result<Option<CheckRun>> {
    Ok(read_bytes(connection, objects, id, role)?
        .map(|bytes| crate::codec::from_slice(&bytes))
        .transpose()?)
}

fn read_bytes(
    connection: &Connection,
    objects: &ObjectStore,
    id: &str,
    role: &'static str,
) -> Result<Option<Vec<u8>>> {
    let references = reference_list(connection, scope(id, role))?;
    match references.as_slice() {
        [] => Ok(None),
        [reference] => Ok(Some(reference.artifact.read(objects, None)?)),
        _ => anyhow::bail!("check {id} has multiple {role} artifacts"),
    }
}

fn write_logs(connection: &Connection, objects: &ObjectStore, run: &CheckRun) -> Result<()> {
    for (ordinal, command) in run.commands.iter().enumerate() {
        let paths = [
            (OUTPUT, Some(command.output.as_path())),
            (STDOUT, Some(command.stdout.as_path())),
            (STDERR, Some(command.stderr.as_path())),
            (
                STRUCTURED_LOG,
                command
                    .structured_log
                    .as_ref()
                    .map(|(path, _)| path.as_path()),
            ),
        ];
        for (role, path) in paths {
            let Some(path) = path else { continue };
            let metadata = match std::fs::metadata(path) {
                Ok(metadata) => metadata,
                Err(error) if error.kind() == std::io::ErrorKind::NotFound => continue,
                Err(error) => return Err(error.into()),
            };
            let object_key = objects.put_file(path)?;
            reference_record(
                connection,
                scope(&run.id, role),
                u64::try_from(ordinal)?,
                None,
                ArtifactContent {
                    storage_kind: StorageKind::Object,
                    byte_length: metadata.len(),
                    object_key,
                },
            )?;
        }
    }
    Ok(())
}

fn restore_log_paths(
    connection: &Connection,
    objects: &ObjectStore,
    run: &mut CheckRun,
) -> Result<()> {
    for role in [OUTPUT, STDOUT, STDERR, STRUCTURED_LOG] {
        for reference in reference_list(connection, scope(&run.id, role))? {
            let command = run
                .commands
                .get_mut(usize::try_from(reference.ordinal)?)
                .context("retained check log has no command")?;
            ensure!(
                reference.artifact.content.storage_kind == StorageKind::Object,
                "check log is not in the object store"
            );
            let path = objects.path(&reference.artifact.content.object_key)?;
            match role {
                OUTPUT => command.output = path,
                STDOUT => command.stdout = path,
                STDERR => command.stderr = path,
                STRUCTURED_LOG => {
                    command.structured_log = Some((path, reference.artifact.content.byte_length))
                }
                _ => unreachable!("check log roles are exhaustive"),
            }
        }
    }
    Ok(())
}
