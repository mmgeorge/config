use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, TransactionBehavior, params};

use crate::{
    checks::{CheckRun, CheckState},
    storage::{SqliteStore, objects::ObjectStore},
};

use super::super::{
    artifact::{
        Artifact, ArtifactReference, ReferenceScope, StorageKind, artifact_insert, artifact_put,
        reference_insert, reference_list,
    },
    exchange::ExchangeOwner,
};
use super::{CheckFinish, CheckOwner, CheckRunState};

const INVOCATION: &str = "invocation";
const PROGRESS: &str = "progress";
const RESULT: &str = "result";
const TOOL_RECEIPT: &str = "tool_receipt";
const OUTPUT: &str = "output";
const STDOUT: &str = "stdout";
const STDERR: &str = "stderr";
const STRUCTURED_LOG: &str = "structured_log";

/// Visit artifact identities whose payloads contain complete indexed check evidence.
pub(in crate::storage::event_store) fn visit_record_artifacts(
    connection: &Connection,
    mut visit: impl FnMut(String, String) -> Result<()>,
) -> Result<()> {
    let mut query = connection.prepare(
        "SELECT owner_id, artifact_id FROM artifact_reference
         WHERE owner_kind = 'check' AND role IN (?1, ?2, ?3)",
    )?;
    let mut rows = query.query([INVOCATION, PROGRESS, RESULT])?;
    while let Some(row) = rows.next()? {
        visit(row.get(0)?, row.get(1)?)?;
    }
    Ok(())
}

impl SqliteStore {
    /// Get the exact exchange's original tool checks that still require delivery.
    pub(crate) fn pending_event_check_results(
        &self,
        session_id: &str,
        exchange_id: &str,
    ) -> Result<Vec<String>> {
        if !self.uses_event_history() {
            return Ok(Vec::new());
        }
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
    /// Return false for the legacy backend and for session-owned checks, which
    /// have no exchange settlement obligation.
    pub(crate) fn event_check_write(
        &mut self,
        run: &CheckRun,
        tool_receipt: Option<&[u8]>,
    ) -> Result<bool> {
        if !self.uses_event_history() || run.owner.exchange_id().is_none() {
            return Ok(false);
        }
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        write(&transaction, &self.objects, run)?;
        if let Some(receipt) = tool_receipt {
            let artifact = artifact_put(&transaction, &self.objects, receipt)?;
            reference_insert(
                &transaction,
                scope(&run.id, TOOL_RECEIPT),
                &ArtifactReference {
                    ordinal: 0,
                    artifact,
                    details: None,
                },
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
    ///
    /// A legacy connection returns None so its caller can use legacy history.
    pub(crate) fn event_check_history(&self, session_id: &str) -> Result<Option<Vec<CheckRun>>> {
        if !self.uses_event_history() {
            return Ok(None);
        }
        self.read_snapshot(|| history(&self.connection, &self.objects, session_id))
            .map(Some)
    }

    /// Read committed tool receipts for the session or a single authenticated exchange.
    ///
    /// A legacy connection returns None so the caller can consult its receipt files.
    pub(crate) fn event_check_tool_receipts(
        &self,
        session_id: &str,
        exchange_id: Option<&str>,
    ) -> Result<Option<Vec<Vec<u8>>>> {
        if !self.uses_event_history() {
            return Ok(None);
        }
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
            .is_some_and(|record| record.state == CheckRunState::Command(CheckState::Running))
        {
            owner.collect(connection, completed_at, exit_code)?;
        }
        write_record(connection, objects, run, RESULT)?;
        write_logs(connection, objects, run)?;
        owner.finish(
            connection,
            completed_at,
            CheckFinish {
                outcome: run.state,
                exit_code,
                diagnostic: None,
            },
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
        let artifact = artifact_put(connection, objects, &crate::codec::to_vec(run)?)?;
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
        "SELECT exchange_id, item_id FROM session_event
         WHERE session_id = ?1 AND kind = 'check_admitted' ORDER BY event_id",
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
    ensure!(
        owner.current(connection)?.is_some(),
        "check {id} does not belong to the selected exchange"
    );
    let mut run = if let Some(run) = read_record(connection, objects, id, RESULT)? {
        run
    } else {
        let progress = read_record(connection, objects, id, PROGRESS)?;
        let mut run = match progress {
            Some(progress) => progress,
            None => read_record(connection, objects, id, INVOCATION)?
                .context("check execution has no retained invocation")?,
        };
        if let Some(finish) = owner
            .history(connection)?
            .into_iter()
            .find(|entry| matches!(entry.event, super::CheckEvent::Finished(_)))
            && let super::CheckEvent::Finished(evidence) = finish.event
        {
            ensure!(
                evidence.outcome == CheckState::Interrupted,
                "terminal check has no result artifact"
            );
            run.interrupt();
            run.completed_at_ms = Some(finish.occurred_at_ms);
            if let Some(event) = run.lifecycle.last_mut() {
                event.created_at_ms = finish.occurred_at_ms;
            }
            for command in &mut run.commands {
                if command.state == CheckState::Running {
                    command.state = CheckState::Interrupted;
                    command.completed_at_ms = run.completed_at_ms;
                }
            }
        }
        run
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
    let artifact = artifact_put(connection, objects, &crate::codec::to_vec(run)?)?;
    let details = crate::codec::to_value(&crate::buffer::projection::CheckRunFacts::capture(run))?;
    reference_insert(
        connection,
        scope(&run.id, role),
        &ArtifactReference {
            ordinal: 0,
            artifact,
            details: Some(details),
        },
    )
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
            let artifact = Artifact {
                id: object_key.clone(),
                storage_kind: StorageKind::Object,
                byte_length: metadata.len(),
                object_key,
            };
            artifact_insert(connection, &artifact)?;
            reference_insert(
                connection,
                scope(&run.id, role),
                &ArtifactReference {
                    ordinal: u64::try_from(ordinal)?,
                    artifact,
                    details: None,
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
                reference.artifact.storage_kind == StorageKind::Object,
                "check log is not in the object store"
            );
            let path = objects.path(&reference.artifact.object_key)?;
            match role {
                OUTPUT => command.output = path,
                STDOUT => command.stdout = path,
                STDERR => command.stderr = path,
                STRUCTURED_LOG => {
                    command.structured_log = Some((path, reference.artifact.byte_length))
                }
                _ => unreachable!("check log roles are exhaustive"),
            }
        }
    }
    Ok(())
}
