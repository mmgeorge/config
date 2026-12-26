use crate::ensure;
use crate::{Context, Result};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};

use crate::{objects::ObjectStore, pending_messages::PendingMessage};
use forge_checks::CheckState;
use forge_exchange::{
    checks::{
        CheckRun,
        heading::CheckRunHeading,
        result::{result, result_message_id},
    },
    input::ProviderInput,
};
use forge_provider_api::forge::TurnKind;

use super::super::{
    artifact::{
        ReferenceScope, StorageKind,
        record::{ArtifactContent, artifact_put, reference_insert},
    },
    exchange::ExchangeKey,
};
use super::{CheckKey, INVOCATION, record};

/// Mark a check that a tool requested. Only the row's existence is read.
const TOOL_RECEIPT: &str = "tool_receipt";

/// Read tool checks belonging to a stopped exchange.
pub fn retired_check_results(connection: &Connection, session_id: &str) -> Result<Vec<String>> {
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

/// Record a tool's check and its invocation before it can start.
pub fn admit_check(
    connection: &mut Connection,
    objects: &ObjectStore,
    run: &CheckRun,
) -> Result<()> {
    let key = check_key(run)?;
    let transaction = connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
    record::admit_live(&transaction, key, run.started_at_ms, definition_name(run))?;
    write_invocation(&transaction, objects, run)?;
    write_reference(&transaction, objects, &run.id, TOOL_RECEIPT, None, b"tool")?;
    if run.state == CheckState::Running {
        key.start(&transaction, run.started_at_ms)?;
    }
    transaction.commit()?;
    Ok(())
}

/// Start a queued check using the row committed when it was admitted.
pub fn start_check(connection: &mut Connection, run: &CheckRun) -> Result<()> {
    let key = check_key(run)?;
    let transaction = connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
    key.start(&transaction, run.started_at_ms)?;
    transaction.commit()?;
    Ok(())
}

/// Commit an admitted check's result and get the message it owes its exchange.
///
/// Set `owes_result` only while the exchange can still receive the message. Otherwise the
/// closed exchange's saved summary is refreshed instead.
pub fn finish_check(
    connection: &mut Connection,
    objects: &ObjectStore,
    run: &CheckRun,
    owes_result: bool,
) -> Result<Option<PendingMessage>> {
    let key = check_key(run)?;
    let transaction = connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
    write_result(&transaction, objects, key, run)?;
    let message = if owes_result {
        Some(prepare_message(run, key.exchange.exchange_id)?)
    } else {
        crate::exchange_summary::refresh_closed(&transaction, key.exchange)?;
        None
    };
    transaction.commit()?;
    Ok(message)
}

/// Save a finished record of a configuration change, which no tool result reports.
pub fn save_configuration(
    connection: &mut Connection,
    objects: &ObjectStore,
    run: &CheckRun,
) -> Result<()> {
    let key = check_key(run)?;
    let transaction = connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
    key.admit(&transaction, run.started_at_ms, definition_name(run))?;
    write_invocation(&transaction, objects, run)?;
    key.start(&transaction, run.started_at_ms)?;
    write_result(&transaction, objects, key, run)?;
    crate::exchange_summary::refresh_closed(&transaction, key.exchange)?;
    transaction.commit()?;
    Ok(())
}

fn check_key(run: &CheckRun) -> Result<CheckKey<'_>> {
    let exchange_id = run
        .placement
        .exchange_id()
        .context("check result requires an exchange")?;
    Ok(CheckKey {
        exchange: ExchangeKey {
            session_id: run.placement.session_id(),
            exchange_id,
        },
        check_id: &run.id,
    })
}

fn definition_name(run: &CheckRun) -> &str {
    run.commands
        .first()
        .map_or("checks", |command| command.context.name.as_str())
}

fn write_invocation(connection: &Connection, objects: &ObjectStore, run: &CheckRun) -> Result<()> {
    let heading = forge_protocol::codec::to_string(&CheckRunHeading::capture(run))?;
    write_reference(
        connection,
        objects,
        &run.id,
        INVOCATION,
        Some(&heading),
        &forge_protocol::codec::to_vec(run)?,
    )
}

fn write_reference(
    connection: &Connection,
    objects: &ObjectStore,
    run_id: &str,
    role: &'static str,
    details: Option<&str>,
    bytes: &[u8],
) -> Result<()> {
    reference_insert(
        connection,
        ReferenceScope {
            owner_kind: "check",
            owner_id: run_id,
            role,
        },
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

fn write_result(
    connection: &Connection,
    objects: &ObjectStore,
    key: CheckKey<'_>,
    run: &CheckRun,
) -> Result<()> {
    let completed_at_ms = run
        .completed_at_ms
        .context("finished check has no completion time")?;
    let exit_code = match run.commands.as_slice() {
        [command] => command.exit_code,
        _ => None,
    };
    let artifact = artifact_put(connection, objects, &forge_protocol::codec::to_vec(run)?)?;
    key.finish(
        connection,
        completed_at_ms,
        run.state,
        exit_code,
        Some(&CheckRunHeading::capture(run)),
        artifact.id,
    )
}

fn prepare_message(run: &CheckRun, exchange_id: &str) -> Result<PendingMessage> {
    PendingMessage::prepare(
        result_message_id(&run.id),
        run.placement.session_id().to_owned(),
        &ProviderInput::kind(TurnKind::CheckResult {
            result: result(run, exchange_id),
        }),
    )
}

impl CheckKey<'_> {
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
    let run_ids: Option<(String, String)> = connection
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
    let Some((exchange_id, session_id)) = run_ids else {
        return Ok(None);
    };
    let key = CheckKey {
        exchange: ExchangeKey {
            session_id: &session_id,
            exchange_id: &exchange_id,
        },
        check_id: run_id,
    };
    retained_run(connection, objects, key).map(Some)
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
        let key = CheckKey {
            exchange: ExchangeKey {
                session_id,
                exchange_id: &exchange_id,
            },
            check_id: &id,
        };
        history.push(retained_run(connection, objects, key)?);
    }
    Ok(history)
}

/// Load one retained attempt through its authenticated exchange owner.
fn retained_run(
    connection: &Connection,
    objects: &ObjectStore,
    key: CheckKey<'_>,
) -> Result<CheckRun> {
    let id = key.check_id;
    let saved = key
        .current(connection)?
        .context("check does not belong to the selected exchange")?;
    let run = if let Some(run) = saved.load_result(connection, objects, key.exchange)? {
        run
    } else {
        record::stored_run(connection, objects, id)?
    };
    ensure!(
        run.id == id
            && run.placement.session_id() == key.exchange.session_id
            && run.placement.exchange_id() == Some(key.exchange.exchange_id),
        "retained check belongs to another exchange"
    );
    Ok(run)
}
