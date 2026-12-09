use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};
use std::path::PathBuf;

use crate::{
    checks::{CheckRun, CheckState, completion::result_message_id},
    provider::ProviderInput,
    storage::{
        SqliteStore,
        objects::ObjectStore,
        pending_messages::{self, PendingMessage},
    },
};
use forge_provider_api::forge::TurnKind;

use super::super::{
    artifact::{
        ReferenceScope, StorageKind,
        record::{
            ArtifactContent, ArtifactId, artifact_get, artifact_replace, reference_insert,
            reference_list, reference_put,
        },
    },
    exchange::ExchangeOwner,
    state_code::StateCode,
};
use super::{CheckOwner, CheckRunState, INVOCATION, PROGRESS, record};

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

    /// Read tool checks belonging to a stopped exchange.
    pub(crate) fn retired_event_check_results(&self, session_id: &str) -> Result<Vec<String>> {
        let mut statement = self.connection.prepare_cached(
            "SELECT run.id FROM exchange JOIN \"check\" AS run ON run.exchange_id = exchange.id
             WHERE exchange.session_id = ?1 AND exchange.close_cause = 'stopped'
               AND EXISTS (SELECT 1 FROM artifact_reference AS receipt
                 WHERE receipt.owner_kind = 'check' AND receipt.owner_id = run.id
                   AND receipt.role = 'tool_receipt')
             ORDER BY run.id",
        )?;
        Ok(statement
            .query_map([session_id], |row| row.get(0))?
            .collect::<rusqlite::Result<_>>()?)
    }

    /// Commit an exchange check snapshot and get its pending messages for live publication.
    ///
    /// A session-owned check has no exchange settlement obligation.
    pub(crate) fn event_check_write(
        &mut self,
        run: &CheckRun,
        tool_receipt: Option<&[u8]>,
    ) -> Result<Option<Vec<PendingMessage>>> {
        if run.owner.exchange_id().is_none() {
            return Ok(None);
        }
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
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
        let pending = write(&transaction, &self.objects, run)?;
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
        Ok(Some(pending))
    }

    /// Admit a check using the exchange owner and prepared invocation captured in memory.
    pub(crate) fn admit_live_check(
        &mut self,
        run: &CheckRun,
        tool_receipt: Option<&[u8]>,
    ) -> Result<()> {
        let owner = run_owner(run)?;
        let name = run_definition_name(run);
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        record::admit_live(&transaction, owner, run.started_at_ms, name)?;
        let facts =
            crate::codec::to_string(&crate::buffer::projection::CheckRunFacts::capture(run))?;
        write_new_reference(
            &transaction,
            &self.objects,
            &run.id,
            INVOCATION,
            Some(&facts),
            &crate::codec::to_vec(run)?,
        )?;
        if let Some(receipt) = tool_receipt {
            write_new_reference(
                &transaction,
                &self.objects,
                &run.id,
                TOOL_RECEIPT,
                None,
                receipt,
            )?;
        }
        if run.state == CheckState::Running {
            owner.start(&transaction, run.started_at_ms)?;
        }
        transaction.commit()?;
        Ok(())
    }

    /// Start a queued check using the row identity committed when it was admitted.
    pub(crate) fn start_live_check(&mut self, run: &CheckRun) -> Result<()> {
        let owner = run_owner(run)?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        owner.start(&transaction, run.started_at_ms)?;
        transaction.commit()?;
        Ok(())
    }

    /// Settle a known live check on its admitted row without rereading history.
    pub(crate) fn finish_live_check(
        &mut self,
        run: &CheckRun,
        owes_result: bool,
    ) -> Result<Vec<PendingMessage>> {
        let owner = run_owner(run)?;
        let completed_at_ms = run
            .completed_at_ms
            .context("live check has no completion time")?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        persist_finished_run(&transaction, &self.objects, owner, run, completed_at_ms)?;
        let pending = if owes_result {
            let message =
                prepare_result(run, owner.exchange.exchange_id, result_message_id(&run.id))?;
            pending_messages::enqueue(&transaction, &message)?;
            vec![message]
        } else {
            Vec::new()
        };
        transaction.commit()?;
        Ok(pending)
    }

    /// Save a stopped exchange's late check result without enqueuing provider input.
    pub(crate) fn finish_retired_check(&mut self, run: &CheckRun) -> Result<()> {
        let owner = run_owner(run)?;
        let completed_at_ms = run
            .completed_at_ms
            .context("retired check has no completion time")?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        persist_finished_run(&transaction, &self.objects, owner, run, completed_at_ms)?;
        super::super::exchange_summary::refresh_closed(&transaction, owner.exchange)?;
        transaction.commit()?;
        Ok(())
    }

    /// Retain collected command evidence and enqueue any newly reportable failures atomically.
    pub(crate) fn report_live_check_progress(
        &mut self,
        run: &CheckRun,
        partial: Option<&CheckRun>,
    ) -> Result<Option<PendingMessage>> {
        let exchange_id = run
            .owner
            .exchange_id()
            .context("live check requires an exchange owner")?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        persist_check_progress(&transaction, &self.objects, run, None)?;
        let message = partial
            .map(|partial| prepare_partial_result(partial, exchange_id))
            .transpose()?;
        if let Some(message) = &message {
            pending_messages::enqueue(&transaction, message)?;
        }
        transaction.commit()?;
        Ok(message)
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
pub(super) fn write(
    connection: &Connection,
    objects: &ObjectStore,
    run: &CheckRun,
) -> Result<Vec<PendingMessage>> {
    let owner = run_owner(run)?;
    let exchange_id = owner.exchange.exchange_id;
    let mut existing = owner.current(connection)?;
    if existing.is_none() {
        let name = run_definition_name(run);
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
        let encoded = crate::codec::to_vec(run)?;
        if let Some(previous) = previous {
            let artifact = artifact_get(connection, previous)?
                .context("committed check has no result artifact")?;
            ensure!(
                artifact.read(objects, None)? == encoded,
                "check result changed after collection"
            );
            return Ok(Vec::new());
        }
        persist_finished_run(connection, objects, owner, run, completed_at)?;
        return enqueue_result(connection, run, exchange_id, result_message_id(&run.id));
    } else if existing.is_some_and(|record| {
        matches!(
            record.state,
            CheckRunState::Command(CheckState::Pending | CheckState::Running)
                | CheckRunState::Collecting
        )
    }) {
        let references = reference_list(connection, scope(&run.id, PROGRESS))?;
        let partial = partial_failure(objects, run, references.first())?;
        let previous = references.first().map(|reference| reference.artifact.id);
        persist_check_progress(connection, objects, run, previous)?;
        if let Some(partial) = partial {
            let message = prepare_partial_result(&partial, exchange_id)?;
            return enqueue_result(connection, &partial, exchange_id, message.id);
        }
    }
    Ok(Vec::new())
}

fn run_owner(run: &CheckRun) -> Result<CheckOwner<'_>> {
    let exchange_id = run
        .owner
        .exchange_id()
        .context("check result requires an exchange owner")?;
    Ok(CheckOwner {
        exchange: ExchangeOwner {
            session_id: run.owner.session_id(),
            exchange_id,
        },
        check_id: &run.id,
    })
}

fn run_definition_name(run: &CheckRun) -> &str {
    run.commands
        .first()
        .and_then(|command| command.context.as_ref())
        .map_or("checks", |command| command.name.as_str())
}

fn write_new_reference(
    connection: &Connection,
    objects: &ObjectStore,
    run_id: &str,
    role: &'static str,
    details: Option<&str>,
    bytes: &[u8],
) -> Result<()> {
    reference_insert(
        connection,
        scope(run_id, role),
        0,
        details,
        ArtifactContent {
            storage_kind: StorageKind::Object,
            byte_length: u64::try_from(bytes.len())?,
            object_key: objects.put(bytes)?,
        },
    )?;
    Ok(())
}

fn persist_check_progress(
    connection: &Connection,
    objects: &ObjectStore,
    run: &CheckRun,
    previous: Option<ArtifactId>,
) -> Result<()> {
    let artifact = artifact_replace(connection, objects, previous, &crate::codec::to_vec(run)?)?;
    let details = crate::codec::to_string(&crate::buffer::projection::CheckRunFacts::capture(run))?;
    connection.execute(
        "INSERT INTO artifact_reference (owner_kind, owner_id, role, ordinal, artifact_id, details)
         VALUES ('check', ?1, ?2, 0, ?3, ?4)
         ON CONFLICT(owner_kind, owner_id, role, ordinal)
         DO UPDATE SET artifact_id = excluded.artifact_id, details = excluded.details",
        params![run.id, PROGRESS, artifact.id, details],
    )?;
    Ok(())
}

fn persist_finished_run(
    connection: &Connection,
    objects: &ObjectStore,
    owner: CheckOwner<'_>,
    run: &CheckRun,
    completed_at_ms: i64,
) -> Result<()> {
    let exit_code = match run.commands.as_slice() {
        [command] => command.exit_code,
        _ => None,
    };
    let artifact = artifact_replace(connection, objects, None, &crate::codec::to_vec(run)?)?;
    write_logs(connection, objects, run)?;
    owner.finish(
        connection,
        completed_at_ms,
        run.state,
        exit_code,
        Some(&crate::buffer::projection::CheckRunFacts::capture(run)),
        artifact.id,
    )?;
    connection.execute(
        "DELETE FROM artifact_reference WHERE owner_kind = 'check' AND owner_id = ?1 AND role = ?2",
        params![run.id, PROGRESS],
    )?;
    Ok(())
}

fn enqueue_result(
    connection: &Connection,
    run: &CheckRun,
    exchange_id: &str,
    message_id: String,
) -> Result<Vec<PendingMessage>> {
    let session_id = run.owner.session_id();
    let tool_delivery = connection.query_row(
        "SELECT EXISTS (
             SELECT 1 FROM exchange JOIN artifact_reference AS receipt
               ON receipt.owner_kind = 'check' AND receipt.owner_id = ?1 AND receipt.role = 'tool_receipt'
             WHERE exchange.id = ?2 AND exchange.session_id = ?3
               AND exchange.close_cause IS NOT 'stopped'
               AND exchange.history_disposition = ?4 AND exchange.retracted_at_ms IS NULL
         )",
        params![run.id, exchange_id, session_id, StateCode(crate::exchange::HistoryDisposition::Current)],
        |row| row.get::<_, bool>(0),
    )?;
    if !tool_delivery {
        return Ok(Vec::new());
    }
    let message = prepare_result(run, exchange_id, message_id)?;
    pending_messages::enqueue(connection, &message)?;
    Ok(vec![message])
}

fn prepare_result(run: &CheckRun, exchange_id: &str, message_id: String) -> Result<PendingMessage> {
    let result = crate::checks::completion::result(run, exchange_id);
    PendingMessage::prepare(
        message_id,
        run.owner.session_id().to_owned(),
        &ProviderInput::kind(TurnKind::CheckResult { result }),
    )
}

fn prepare_partial_result(run: &CheckRun, exchange_id: &str) -> Result<PendingMessage> {
    let result = crate::checks::completion::result(run, exchange_id);
    let message_id = format!(
        "{}:failure:{}",
        result_message_id(&run.id),
        crate::plan::digest(&crate::codec::to_vec(&result)?),
    );
    PendingMessage::prepare(
        message_id,
        run.owner.session_id().to_owned(),
        &ProviderInput::kind(TurnKind::CheckResult { result }),
    )
}

fn partial_failure(
    objects: &ObjectStore,
    run: &CheckRun,
    previous: Option<&super::super::artifact::record::ArtifactReference>,
) -> Result<Option<CheckRun>> {
    use crate::checks::completion::{definition_id, has_reportable_failure};
    if !run.commands.iter().any(has_reportable_failure) {
        return Ok(None);
    }
    let previous: Option<CheckRun> = previous
        .map(|reference| -> Result<CheckRun> {
            Ok(crate::codec::from_slice(
                &reference.artifact.read(objects, None)?,
            )?)
        })
        .transpose()?;
    let mut partial = run.clone();
    partial.commands.retain(|command| {
        has_reportable_failure(command)
            && previous.as_ref().is_none_or(|previous| {
                !previous.commands.iter().any(|saved| {
                    has_reportable_failure(saved) && definition_id(saved) == definition_id(command)
                })
            })
    });
    partial.state = CheckState::Failed;
    Ok((!partial.commands.is_empty()).then_some(partial))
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
fn retained_run(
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
    let details = crate::codec::to_value(crate::buffer::projection::CheckRunFacts::capture(run))?;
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
            reference_insert(
                connection,
                scope(&run.id, role),
                i64::try_from(ordinal)?,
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
