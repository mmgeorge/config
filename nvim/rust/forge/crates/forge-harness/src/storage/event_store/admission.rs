//! Allocate exchange and turn identities together with the records proving admission.

use anyhow::{Context, Result, ensure};
use forge_provider_api::{ExchangeId, InvocationScope, TurnId};
use rusqlite::{Connection, Row, TransactionBehavior, params, types::Type};

use crate::{
    exchange::{ExchangeState, command::InputId},
    provider::ProviderRequest,
    storage::{PromptId, SqliteStore, writer::HistoryWriter},
};

use super::{
    admitted_input::{self, AdmittedTurnInput},
    content,
    exchange::{Opening, OpeningInput},
    state_code::{OpeningKind, StateCode},
    turn::record::Lifecycle,
};

/// Facts needed to record one opening under the admitting session.
pub(super) struct ExchangeAdmission<'opening> {
    /// The local session that owns this exchange.
    pub(super) session_id: &'opening str,
    /// The admission timestamp for this opening.
    pub(super) opened_at_ms: i64,
    /// The workflow and access facts captured at admission.
    pub(super) opening: &'opening Opening,
    /// The visible text source for this opening.
    pub(super) text: Option<&'opening str>,
    /// The logical input that supplied the opening, when it has one.
    pub(super) input_id: Option<&'opening InputId>,
    /// Stored question key qualified by the question's owning session.
    pub(super) question_id: Option<&'opening str>,
    /// The assigning exchange of a managed child.
    pub(super) assigning_exchange_id: Option<&'opening ExchangeId>,
}

/// Allocate an exchange and persist its opening facts and text.
///
/// The caller owns the transaction. Roll it back on an admission error and publish the returned
/// identity after commit.
pub(super) fn allocate_exchange(
    transaction: &Connection,
    admission: ExchangeAdmission<'_>,
) -> Result<ExchangeId> {
    ensure!(
        !transaction.is_autocommit(),
        "exchange admission requires a transaction"
    );
    // Validate the opening before creating records.
    let ExchangeAdmission {
        session_id,
        opened_at_ms,
        opening,
        text,
        input_id,
        question_id,
        assigning_exchange_id,
    } = admission;
    ensure!(
        matches!(
            opening.state,
            ExchangeState::Queued | ExchangeState::Running
        ),
        "exchange admission requires an open state"
    );
    let assigning_exchange_id = assigning_exchange_id
        .map(|id| row_id(id.as_str()))
        .transpose()?;
    let (opening_kind, task_kind, task_title) = match &opening.input {
        OpeningInput::UserText if assigning_exchange_id.is_some() => {
            (OpeningKind::Delegated, None, None)
        }
        OpeningInput::UserText | OpeningInput::Generated { .. } => (OpeningKind::User, None, None),
        OpeningInput::TaskStarted { start } => (
            OpeningKind::TaskStarted,
            Some(StateCode(start.kind)),
            Some(start.title.as_str()),
        ),
        OpeningInput::TaskContinuation { reason } => {
            (OpeningKind::TaskContinuation, None, Some(reason.as_str()))
        }
    };
    ensure!(
        assigning_exchange_id.is_none() || opening_kind == OpeningKind::Delegated,
        "only delegated openings have an assigning exchange"
    );
    let prompt_id = opening.prompt_id.as_deref().map(row_id).transpose()?;
    let (generated_input, task) = match &opening.input {
        OpeningInput::Generated { content } => (Some(serde_json::to_string(content)?), None),
        OpeningInput::TaskStarted { start } => (None, Some(serde_json::to_string(start)?)),
        OpeningInput::UserText | OpeningInput::TaskContinuation { .. } => (None, None),
    };
    let approval_mode = opening
        .approval_mode
        .as_ref()
        .map(serde_json::to_string)
        .transpose()?;
    let exchange_id: i64 = transaction.query_row(
        "INSERT INTO exchange (
             session_id, opened_at_ms, state, opening_kind, opening_prompt_id,
             opening_input_id, opening_task_kind, opening_task_title, assigning_exchange_id,
             opening_question_id, opening_access_label, opening_approval_mode,
             opening_generated_input_json, opening_task_json
         ) VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, ?10, ?11, ?12, ?13, ?14)
         RETURNING id",
        params![
            session_id,
            opened_at_ms,
            StateCode(opening.state),
            StateCode(opening_kind),
            prompt_id,
            input_id.map(InputId::as_str),
            task_kind,
            task_title,
            assigning_exchange_id,
            question_id,
            opening.access_label,
            approval_mode,
            generated_input,
            task,
        ],
        |row| row.get(0),
    )?;
    if let Some(text) = text {
        let stream_id = format!("exchange-prompt:{exchange_id}");
        if !text.is_empty() {
            content::append_prepared(transaction, &stream_id, 0, 0, text)?;
        }
        transaction.execute(
            "UPDATE exchange SET opening_stream_id = ?2, opening_text_end_byte = ?3 WHERE id = ?1",
            params![exchange_id, stream_id, i64::try_from(text.len())?],
        )?;
    }
    Ok(ExchangeId::from(exchange_id.to_string()))
}

/// Allocate a turn under its admitted exchange and record the exact requested input.
///
/// The caller commits the transaction before constructing a provider scope or dispatching input.
pub(super) fn allocate_turn(
    transaction: &Connection,
    exchange_id: &ExchangeId,
    provider: &str,
    reasoning_effort: Option<&str>,
    requested_at_ms: i64,
    input: &AdmittedTurnInput,
) -> Result<TurnId> {
    ensure!(
        !transaction.is_autocommit(),
        "turn admission requires a transaction"
    );
    let exchange_id = row_id(exchange_id.as_str())?;
    let turn_row_id: i64 = transaction.query_row(
        "INSERT INTO turn (
             exchange_id, provider, reasoning_effort, state, requested_at_ms,
             authored_prompt_id, admitted_input_id
         ) VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7)
         RETURNING id",
        params![
            exchange_id,
            provider,
            reasoning_effort,
            StateCode(Lifecycle::Requested),
            requested_at_ms,
            input.authored_prompt_id(),
            input.input_id(),
        ],
        |row| row.get(0),
    )?;
    let turn_id =
        TurnId::new(turn_row_id.to_string()).expect("SQLite allocated a nonempty turn identity");
    let stream_id = admitted_input::write(transaction, turn_id.as_str(), input)?;
    transaction.execute(
        "UPDATE turn SET admitted_input_stream_id = ?2 WHERE id = ?1",
        params![turn_row_id, stream_id],
    )?;
    Ok(turn_id)
}

impl SqliteStore {
    /// Commit the effective request and return its exact provider scope after commit.
    pub(crate) fn admit_provider_scope(
        &mut self,
        request: &ProviderRequest,
        provider: &str,
        exchange_id: ExchangeId,
        prompt_id: Option<PromptId>,
        requested_at_ms: i64,
    ) -> Result<InvocationScope> {
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let scope = allocate_scope(
            &transaction,
            request,
            provider,
            exchange_id,
            prompt_id,
            requested_at_ms,
        )?;
        transaction.commit()?;
        Ok(scope)
    }

    /// Allocate a native successor without retaining the broker or history writer across dispatch.
    pub(crate) fn admit_provider_successor(
        root: &std::path::Path,
        request: ProviderRequest,
        provider: String,
        exchange_id: ExchangeId,
        requested_at_ms: i64,
    ) -> Result<InvocationScope> {
        HistoryWriter::for_root(root)?.commit(move |transaction| {
            allocate_scope(
                transaction,
                &request,
                &provider,
                exchange_id,
                None,
                requested_at_ms,
            )
        })
    }
}

fn allocate_scope(
    transaction: &Connection,
    request: &ProviderRequest,
    provider: &str,
    exchange_id: ExchangeId,
    prompt_id: Option<PromptId>,
    requested_at_ms: i64,
) -> Result<InvocationScope> {
    let owner = request.owner()?;
    let mut input = AdmittedTurnInput::new(request.input.clone());
    if let Some(prompt_id) = prompt_id.or_else(|| request.input.authored_prompt_id()) {
        input.bind_prompt(prompt_id);
    }
    if let Some(input_id) = request
        .submission
        .as_ref()
        .map(|submission| submission.record())
        .transpose()?
        .and_then(|record| record.input_message_id)
    {
        input.bind_input(input_id);
    }
    let turn_id = allocate_turn(
        transaction,
        &exchange_id,
        provider,
        (!request.effort.is_empty()).then_some(request.effort.as_str()),
        requested_at_ms,
        &input,
    )?;
    Ok(InvocationScope {
        thread_id: owner.thread_id(),
        exchange_id,
        turn_id,
    })
}

/// Decode the decimal transport identity to the integer used by the state tables.
pub(in crate::storage) fn row_id(identity: &str) -> Result<i64> {
    let id: i64 = identity
        .parse()
        .context("expected a SQLite-allocated identity")?;
    ensure!(
        id > 0 && id.to_string() == identity,
        "invalid SQLite identity"
    );
    Ok(id)
}

/// Decode an integer row ID into its lossless decimal transport form.
pub(in crate::storage) fn read_id(row: &Row<'_>, column: usize) -> rusqlite::Result<String> {
    stored_id(column, row.get::<_, i64>(column)?)
}

/// Decode a nullable integer row ID into its decimal transport form when present.
pub(in crate::storage) fn read_optional_id(
    row: &Row<'_>,
    column: usize,
) -> rusqlite::Result<Option<String>> {
    row.get::<_, Option<i64>>(column)?
        .map(|id| stored_id(column, id))
        .transpose()
}

fn stored_id(column: usize, id: i64) -> rusqlite::Result<String> {
    if id > 0 {
        return Ok(id.to_string());
    }
    Err(rusqlite::Error::FromSqlConversionFailure(
        column,
        Type::Integer,
        std::io::Error::new(
            std::io::ErrorKind::InvalidData,
            "row identity must be positive",
        )
        .into(),
    ))
}

/// Admit an ordinarily addressed turn for a fixture that supplies its expected scope.
#[cfg(test)]
pub(in crate::storage) fn seed_turn_request(
    connection: &Connection,
    scope: &InvocationScope,
    now: i64,
) -> Result<()> {
    use crate::provider::ScopeOwner;
    let owner = scope.owner();
    let turn = super::turn::TurnOwner {
        session_id: owner.session_id().as_str(),
        exchange_id: scope.exchange_id.as_str(),
        turn_id: scope.turn_id.as_str(),
    };
    super::turn::fixture::admit(connection, turn, now)
}

/// Allocate a fixture's ordinary provider turn and preserve its authored input.
#[cfg(test)]
pub(in crate::storage) fn allocate_fixture_turn(
    connection: &Connection,
    exchange: &crate::exchange::Exchange,
    now_ms: i64,
) -> Result<InvocationScope> {
    let owner = crate::provider::ThreadOwner::new(
        exchange.session_id.clone().into(),
        forge_provider_api::agent::AgentId::new(exchange.agent_id.clone())?,
    )?;
    let exchange_id = ExchangeId::from(exchange.id.clone());
    let input = AdmittedTurnInput::new(crate::provider::ProviderInput::from_user_text(
        exchange.prompt.clone(),
    ));
    let turn_id = allocate_turn(connection, &exchange_id, "mock", None, now_ms, &input)?;
    Ok(InvocationScope {
        thread_id: owner.into(),
        exchange_id,
        turn_id,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::provider::ProviderInput;
    use rusqlite::{
        Connection, Transaction,
        hooks::{AuthAction, AuthContext, Authorization},
    };

    #[test]
    fn allocated_rows_commit_without_selects() -> Result<()> {
        let mut connection = store()?;
        connection.authorizer(Some(|context: AuthContext<'_>| match context.action {
            AuthAction::Select => Authorization::Deny,
            _ => Authorization::Allow,
        }))?;
        let transaction = connection.transaction()?;
        let input = AdmittedTurnInput::new(ProviderInput::from_user_text("hello"));
        let exchange_id = open(&transaction)?;
        let first = allocate_turn(&transaction, &exchange_id, "mock", None, 12, &input)?;
        let second = allocate_turn(&transaction, &exchange_id, "mock", Some("high"), 13, &input)?;
        transaction.commit()?;

        connection.authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
        let opening = super::super::exchange::read_opening(&connection, exchange_id.as_str())?
            .context("allocated exchange must have retained opening facts")?;
        assert_eq!(opening.prompt, "hello");
        let mut statement = connection.prepare(
            "SELECT id, requested_at_ms, admitted_input_stream_id
             FROM turn WHERE exchange_id = ?1 ORDER BY id",
        )?;
        let requests = statement
            .query_map([row_id(exchange_id.as_str())?], |row| {
                Ok((
                    row.get::<_, i64>(0)?,
                    row.get::<_, i64>(1)?,
                    row.get::<_, String>(2)?,
                ))
            })?
            .collect::<rusqlite::Result<Vec<_>>>()?;
        assert_eq!(
            requests,
            vec![
                (row_id(first.as_str())?, 12, format!("turn-input:{first}")),
                (row_id(second.as_str())?, 13, format!("turn-input:{second}"))
            ]
        );
        drop(statement);
        let transaction = connection.transaction()?;
        transaction.execute_batch("DELETE FROM turn; DELETE FROM exchange;")?;
        transaction.commit()?;

        let transaction = connection.transaction()?;
        let next_exchange = open(&transaction)?;
        let next_turn = allocate_turn(&transaction, &next_exchange, "mock", None, 14, &input)?;
        transaction.commit()?;
        assert!(row_id(next_exchange.as_str())? > row_id(exchange_id.as_str())?);
        assert!(row_id(next_turn.as_str())? > row_id(second.as_str())?);
        Ok(())
    }

    #[test]
    fn rollback_discards_admission_records_and_content() -> Result<()> {
        let mut connection = store()?;
        let transaction = connection.transaction()?;
        let input = AdmittedTurnInput::new(ProviderInput::from_user_text("hello"));
        let exchange_id = open(&transaction)?;
        allocate_turn(&transaction, &exchange_id, "mock", None, 12, &input)?;
        assert!(
            allocate_turn(
                &transaction,
                &ExchangeId::from("999"),
                "mock",
                None,
                13,
                &input
            )
            .is_err()
        );
        transaction.rollback()?;

        let counts: (i64, i64, i64) = connection.query_row(
            "SELECT (SELECT count(*) FROM exchange), (SELECT count(*) FROM turn),
                    (SELECT count(*) FROM content_chunk)",
            [],
            |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
        )?;
        assert_eq!(counts, (0, 0, 0));
        Ok(())
    }

    #[test]
    fn task_continuation_keeps_its_reason_in_the_opening_record() -> Result<()> {
        let mut connection = store()?;
        let transaction = connection.transaction()?;
        let exchange_id = allocate_exchange(
            &transaction,
            ExchangeAdmission {
                session_id: "session",
                opened_at_ms: 10,
                opening: &Opening {
                    ordinal: 1,
                    state: ExchangeState::Running,
                    prompt_id: None,
                    approval_mode: None,
                    access_label: None,
                    input: OpeningInput::TaskContinuation {
                        reason: "Resume verification".to_owned(),
                    },
                },
                text: None,
                input_id: None,
                question_id: None,
                assigning_exchange_id: None,
            },
        )?;
        transaction.commit()?;
        let (kind, reason): (i64, String) = connection.query_row(
            "SELECT opening_kind, opening_task_title FROM exchange WHERE id = ?1",
            [row_id(exchange_id.as_str())?],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )?;
        assert_eq!((kind, reason.as_str()), (3, "Resume verification"));
        Ok(())
    }

    #[test]
    fn row_id_codec_preserves_the_full_positive_sqlite_range() -> Result<()> {
        let connection = Connection::open_in_memory()?;
        let (id, absence) =
            connection.query_row("SELECT 9223372036854775807, NULL", [], |row| {
                Ok((read_id(row, 0)?, read_optional_id(row, 1)?))
            })?;
        assert_eq!(row_id(&id)?, i64::MAX);
        assert_eq!(absence, None);
        assert!(
            connection
                .query_row("SELECT 0", [], |row| read_id(row, 0))
                .is_err()
        );
        assert!(
            connection
                .query_row("SELECT '1'", [], |row| read_id(row, 0))
                .is_err()
        );
        assert!(row_id("01").is_err());
        Ok(())
    }

    fn store() -> Result<Connection> {
        let connection = Connection::open_in_memory()?;
        connection.pragma_update(None, "foreign_keys", true)?;
        connection.execute_batch(include_str!("schema_v110.sql"))?;
        connection.execute_batch(
            "INSERT INTO session (
                id, workspace_path, name, session_type, provider, settings,
                deleted, created_at_ms, updated_at_ms
             ) VALUES
                ('session', '/workspace', 'Session', 0, 'mock', '{}', 0, 0, 0),
                ('other', '/workspace', 'Other', 0, 'mock', '{}', 0, 0, 0)",
        )?;
        Ok(connection)
    }

    fn open(transaction: &Transaction<'_>) -> Result<ExchangeId> {
        allocate_exchange(
            transaction,
            ExchangeAdmission {
                session_id: "session",
                opened_at_ms: 10,
                opening: &Opening {
                    ordinal: 1,
                    state: ExchangeState::Running,
                    prompt_id: None,
                    approval_mode: None,
                    access_label: None,
                    input: OpeningInput::UserText,
                },
                text: Some("hello"),
                input_id: None,
                question_id: None,
                assigning_exchange_id: None,
            },
        )
    }
}
