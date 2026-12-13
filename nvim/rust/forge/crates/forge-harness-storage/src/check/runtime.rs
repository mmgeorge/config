use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};

use crate::{
    objects::ObjectStore,
    pending_messages::{self, PendingMessage},
};
use forge_checks::CheckState;
use forge_exchange::{
    checks::{CheckRun, completion::result_message_id},
    input::ProviderInput,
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
use super::{CheckOwner, CheckRunState, FINDING, INVOCATION, record};

const TOOL_RECEIPT: &str = "tool_receipt";

/// Visit artifacts containing indexed check evidence and indicate command findings.
pub fn visit_record_artifacts(
    connection: &Connection,
    mut visit: impl FnMut(String, ArtifactId, bool) -> Result<()>,
) -> Result<()> {
    let mut query = connection.prepare(
        "SELECT owner_id, artifact_id, role = ?2 FROM artifact_reference
         WHERE owner_kind = 'check' AND role IN (?1, ?2)
         UNION ALL SELECT id, result_artifact_id, 0 FROM \"check\" WHERE result_artifact_id IS NOT NULL",
    )?;
    let mut rows = query.query([INVOCATION, FINDING])?;
    while let Some(row) = rows.next()? {
        visit(row.get(0)?, row.get(1)?, row.get(2)?)?;
    }
    Ok(())
}

/// Read tool checks belonging to a stopped exchange.
pub fn retired_event_check_results(
    connection: &Connection,
    session_id: &str,
) -> Result<Vec<String>> {
    let mut statement = connection.prepare_cached(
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

/// A session-owned check has no exchange settlement obligation.
pub fn event_check_write(
    connection: &mut Connection,
    objects: &ObjectStore,
    refresh_closed: fn(&Connection, ExchangeOwner<'_>) -> Result<()>,
    run: &CheckRun,
    tool_receipt: Option<&[u8]>,
) -> Result<Option<Vec<PendingMessage>>> {
    if run.owner.exchange_id().is_none() {
        return Ok(None);
    }
    let transaction = connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
    if let Some(receipt) = tool_receipt {
        reference_put(
            &transaction,
            objects,
            scope(&run.id, TOOL_RECEIPT),
            0,
            None,
            receipt,
        )?;
    }
    let pending = write(&transaction, objects, run)?;
    let exchange_id = run
        .owner
        .exchange_id()
        .context("check result requires an exchange owner")?;
    refresh_closed(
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
pub fn admit_live_check(
    connection: &mut Connection,
    objects: &ObjectStore,
    run: &CheckRun,
    tool_receipt: Option<&[u8]>,
) -> Result<()> {
    let owner = run_owner(run)?;
    let name = run_definition_name(run);
    let transaction = connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
    record::admit_live(&transaction, owner, run.started_at_ms, name)?;
    let facts = forge_protocol::codec::to_string(
        &forge_exchange::checks::facts::CheckRunFacts::capture(run),
    )?;
    write_new_reference(
        &transaction,
        objects,
        &run.id,
        INVOCATION,
        Some(&facts),
        &forge_protocol::codec::to_vec(run)?,
    )?;
    if let Some(receipt) = tool_receipt {
        write_new_reference(&transaction, objects, &run.id, TOOL_RECEIPT, None, receipt)?;
    }
    if run.state == CheckState::Running {
        owner.start(&transaction, run.started_at_ms)?;
    }
    transaction.commit()?;
    Ok(())
}

/// Start a queued check using the row identity committed when it was admitted.
pub fn start_live_check(connection: &mut Connection, run: &CheckRun) -> Result<()> {
    let owner = run_owner(run)?;
    let transaction = connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
    owner.start(&transaction, run.started_at_ms)?;
    transaction.commit()?;
    Ok(())
}

/// Settle a known live check on its admitted row without rereading history.
pub fn finish_live_check(
    connection: &mut Connection,
    objects: &ObjectStore,
    run: &CheckRun,
    owes_result: bool,
) -> Result<Vec<PendingMessage>> {
    let owner = run_owner(run)?;
    let completed_at_ms = run
        .completed_at_ms
        .context("live check has no completion time")?;
    let transaction = connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
    persist_finished_run(&transaction, objects, owner, run, completed_at_ms)?;
    let pending = if owes_result {
        let message = prepare_result(run, owner.exchange.exchange_id, result_message_id(&run.id))?;
        pending_messages::enqueue(&transaction, &message)?;
        vec![message]
    } else {
        Vec::new()
    };
    transaction.commit()?;
    Ok(pending)
}

/// Save a stopped exchange's late check result without enqueuing provider input.
pub fn finish_retired_check(
    connection: &mut Connection,
    objects: &ObjectStore,
    refresh_closed: fn(&Connection, ExchangeOwner<'_>) -> Result<()>,
    run: &CheckRun,
) -> Result<()> {
    let owner = run_owner(run)?;
    let completed_at_ms = run
        .completed_at_ms
        .context("retired check has no completion time")?;
    let transaction = connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
    persist_finished_run(&transaction, objects, owner, run, completed_at_ms)?;
    refresh_closed(&transaction, owner.exchange)?;
    transaction.commit()?;
    Ok(())
}

/// Commit one finished command's structured finding with its provider notification.
pub fn save_live_check_finding(
    connection: &mut Connection,
    objects: &ObjectStore,
    ordinal: usize,
    partial: &CheckRun,
    owes_result: bool,
) -> Result<Option<PendingMessage>> {
    let exchange_id = partial
        .owner
        .exchange_id()
        .context("check finding requires an exchange owner")?;
    let [command] = partial.commands.as_slice() else {
        anyhow::bail!("check finding must contain one finished command");
    };
    let transaction = connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
    write_finding(&transaction, objects, &partial.id, ordinal, command)?;
    let pending = owes_result
        .then(|| prepare_partial_result(partial, exchange_id, ordinal))
        .transpose()?;
    if let Some(message) = &pending {
        pending_messages::enqueue(&transaction, message)?;
    }
    transaction.commit()?;
    Ok(pending)
}

/// Read committed tool receipts for the session or a single authenticated exchange.
pub fn event_check_tool_receipts(
    connection: &Connection,
    objects: &ObjectStore,
    session_id: &str,
    exchange_id: Option<&str>,
) -> Result<Option<Vec<Vec<u8>>>> {
    let query = if exchange_id.is_some() {
        "SELECT run.id FROM \"check\" AS run JOIN exchange ON exchange.id = run.exchange_id
                 WHERE exchange.session_id = ?1 AND exchange.id = ?2"
    } else {
        "SELECT run.id FROM \"check\" AS run JOIN exchange ON exchange.id = run.exchange_id
                 WHERE exchange.session_id = ?1"
    };
    let mut statement = connection.prepare(query)?;
    let mut rows = if let Some(exchange_id) = exchange_id {
        statement.query(params![session_id, exchange_id])?
    } else {
        statement.query([session_id])?
    };
    let mut receipts = Vec::new();
    while let Some(row) = rows.next()? {
        let id: String = row.get(0)?;
        if let Some(receipt) = read_bytes(connection, objects, &id, TOOL_RECEIPT)? {
            receipts.push(receipt);
        }
    }
    Ok(Some(receipts))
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
        let encoded = forge_protocol::codec::to_vec(run)?;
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

/// Write one command's terminal evidence within the caller's transaction.
pub(super) fn write_finding(
    connection: &Connection,
    objects: &ObjectStore,
    run_id: &str,
    ordinal: usize,
    command: &forge_exchange::checks::CommandCheck,
) -> Result<()> {
    ensure!(
        forge_exchange::checks::completion::has_reportable_failure(command),
        "a check finding requires a finished failure"
    );
    let evidence = forge_protocol::codec::to_vec(command)?;
    reference_insert(
        connection,
        scope(run_id, FINDING),
        i64::try_from(ordinal)?,
        None,
        ArtifactContent {
            storage_kind: StorageKind::Object,
            byte_length: u64::try_from(evidence.len())?,
            object_key: objects.put(&evidence)?,
        },
    )?;
    Ok(())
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
    let artifact = artifact_replace(
        connection,
        objects,
        None,
        &forge_protocol::codec::to_vec(run)?,
    )?;
    owner.finish(
        connection,
        completed_at_ms,
        run.state,
        exit_code,
        Some(&forge_exchange::checks::facts::CheckRunFacts::capture(run)),
        artifact.id,
    )?;
    connection.execute(
        "DELETE FROM artifact_reference WHERE owner_kind = 'check' AND owner_id = ?1 AND role = ?2",
        params![run.id, FINDING],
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
        params![run.id, exchange_id, session_id, StateCode(forge_exchange::HistoryDisposition::Current)],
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
    let result = forge_exchange::checks::completion::result(run, exchange_id);
    PendingMessage::prepare(
        message_id,
        run.owner.session_id().to_owned(),
        &ProviderInput::kind(TurnKind::CheckResult { result }),
    )
}

fn prepare_partial_result(
    run: &CheckRun,
    exchange_id: &str,
    ordinal: usize,
) -> Result<PendingMessage> {
    let result = forge_exchange::checks::completion::result(run, exchange_id);
    let message_id = format!("{}:failure:{ordinal}", result_message_id(&run.id),);
    PendingMessage::prepare(
        message_id,
        run.owner.session_id().to_owned(),
        &ProviderInput::kind(TurnKind::CheckResult { result }),
    )
}

impl CheckOwner<'_> {
    /// Load a saved exchange check of any live session by identity, for a handoff that cites it.
    ///
    /// `None` means no undeleted session owns the run, or, with `workspace`, none in that
    /// workspace. The caller holds the read snapshot.
    pub fn saved_by_id(
        connection: &Connection,
        objects: &ObjectStore,
        run_id: &str,
        workspace: Option<&str>,
    ) -> Result<Option<CheckRun>> {
        saved_run_by_id(connection, objects, run_id, workspace)
    }
}

fn saved_run_by_id(
    connection: &Connection,
    objects: &ObjectStore,
    run_id: &str,
    workspace: Option<&str>,
) -> Result<Option<CheckRun>> {
    let owner: Option<(String, String)> = connection
        .prepare_cached(
            "SELECT CAST(run.exchange_id AS TEXT), exchange.session_id FROM \"check\" AS run
             JOIN exchange ON exchange.id = run.exchange_id
             JOIN session ON session.id = exchange.session_id
             WHERE run.id = ?1 AND session.deleted = 0
               AND (?2 IS NULL OR session.workspace_path = ?2)",
        )?
        .query_row(params![run_id, workspace], |row| {
            Ok((row.get(0)?, row.get(1)?))
        })
        .optional()?;
    let Some((exchange_id, session_id)) = owner else {
        return Ok(None);
    };
    let owner = CheckOwner {
        exchange: ExchangeOwner {
            session_id: &session_id,
            exchange_id: &exchange_id,
        },
        check_id: run_id,
    };
    retained_run(connection, objects, owner).map(Some)
}

/// Rebuild results from the committed artifacts and lifecycle of this session's runs.
pub fn history(
    connection: &Connection,
    objects: &ObjectStore,
    session_id: &str,
) -> Result<Vec<CheckRun>> {
    history_since(connection, objects, session_id, i64::MIN)
}

pub fn history_since(
    connection: &Connection,
    objects: &ObjectStore,
    session_id: &str,
    since: i64,
) -> Result<Vec<CheckRun>> {
    let mut query = connection.prepare(
        "SELECT CAST(run.exchange_id AS TEXT), run.id FROM \"check\" AS run
         JOIN exchange ON exchange.id = run.exchange_id
         WHERE exchange.session_id = ?1 AND run.admitted_at_ms >= ?2
         ORDER BY run.admitted_at_ms, run.id",
    )?;
    let identities = query.query_map(params![session_id, since], |row| {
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

/// Load one retained attempt through its authenticated exchange owner.
fn retained_run(
    connection: &Connection,
    objects: &ObjectStore,
    owner: CheckOwner<'_>,
) -> Result<CheckRun> {
    let id = owner.check_id;
    let saved = owner
        .current(connection)?
        .context("check does not belong to the selected exchange")?;
    let run = if let Some(run) = saved.load_result(connection, objects, owner.exchange)? {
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
    let details = forge_protocol::codec::to_value(
        forge_exchange::checks::facts::CheckRunFacts::capture(run),
    )?;
    reference_put(
        connection,
        objects,
        scope(&run.id, role),
        0,
        Some(&details),
        &forge_protocol::codec::to_vec(run)?,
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
        .map(|bytes| forge_protocol::codec::from_slice(&bytes))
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
