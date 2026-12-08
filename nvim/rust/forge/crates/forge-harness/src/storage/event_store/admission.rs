//! Allocate exchange and turn identities together with the records proving admission.

use anyhow::{Context, Result, ensure};
use forge_provider_api::{ExchangeId, InvocationScope, TurnId};
use rusqlite::{Connection, Row, TransactionBehavior, params, types::Type};

use crate::{
    exchange::{ExchangeState, HistoryDisposition, command::InputId},
    provider::ProviderRequest,
    storage::{PromptId, SqliteStore, writer::HistoryWriter},
};

use super::{
    admitted_input::{self, AdmittedTurnInput},
    content,
    exchange::{Opening, OpeningInput, OpeningText},
    session::record::ForkState,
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
    pub(super) text: Option<OpeningText<'opening>>,
    /// The logical input that supplied the opening, when it has one.
    pub(super) input_id: Option<&'opening InputId>,
    /// Stored question key qualified by the question's owning session.
    pub(super) question_id: Option<&'opening str>,
    /// The assigning exchange of a managed child.
    pub(super) assigning_exchange_id: Option<&'opening ExchangeId>,
}

/// Allocate an exchange and persist the opening and its source position.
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
    if let Some(prompt_id) = prompt_id {
        let owned: bool = transaction.query_row(
            "SELECT EXISTS(SELECT 1 FROM prompt WHERE id = ?1 AND session_id = ?2)",
            params![prompt_id, session_id],
            |row| row.get(0),
        )?;
        ensure!(owned, "opening prompt belongs to another session");
    }
    if let Some(question_id) = question_id {
        let owned: bool = transaction.query_row(
            "SELECT EXISTS(
                SELECT 1 FROM question AS question
                JOIN exchange AS owner ON owner.id = question.exchange_id
                WHERE question.id = ?1 AND owner.session_id = ?2
            )",
            params![question_id, session_id],
            |row| row.get(0),
        )?;
        ensure!(owned, "opening question is outside the session");
    }
    let authored_stream = match text.as_ref() {
        Some(OpeningText::AuthoredPrompt) => Some(format!(
            "prompt:{}",
            prompt_id.context("exchange opening has no authored prompt")?
        )),
        Some(OpeningText::Dispatched(_)) | None => None,
    };

    // Insert before forming stream and event identities derived from the allocated exchange ID.
    let exchange_id: i64 = transaction
        .query_row(
            "INSERT INTO exchange (
                 session_id, opened_at_ms, state, opening_kind, opening_prompt_id,
                 opening_input_id, opening_task_kind, opening_task_title, assigning_exchange_id,
                 opening_question_id
             )
             SELECT id, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, ?10 FROM session
             WHERE id = ?1 AND deleted = 0 AND NOT EXISTS (
                 SELECT 1 FROM fork WHERE session_id = session.id AND state <> ?11
             )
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
                StateCode(ForkState::Ready),
            ],
            |row| row.get(0),
        )
        .context("session cannot open an exchange")?;
    let stream_id = match text {
        Some(OpeningText::Dispatched(text)) => {
            let stream_id = format!("exchange-prompt:{exchange_id}");
            if !text.is_empty() {
                content::append(transaction, &stream_id, 0, text)?;
            }
            Some(stream_id)
        }
        Some(OpeningText::AuthoredPrompt) | None => authored_stream,
    };
    let opening_event_id: i64 = transaction.query_row(
        "INSERT INTO session_event (session_id, exchange_id, kind, occurred_at_ms, details, stream_id)
         VALUES (?1, ?2, 'exchange_opened', ?3, ?4, ?5)
         RETURNING event_id",
        params![
            session_id,
            exchange_id,
            opened_at_ms,
            serde_json::to_string(opening)?,
            stream_id,
        ],
        |row| row.get(0),
    )?;
    transaction.execute(
        "UPDATE exchange SET opening_source_event_id = ?2, opening_stream_id = ?3 WHERE id = ?1",
        params![exchange_id, opening_event_id, stream_id],
    )?;
    Ok(ExchangeId::from(exchange_id.to_string()))
}

/// Allocate a turn under its admitted exchange and record the exact requested input.
///
/// The caller commits the transaction before constructing a provider scope or dispatching input.
pub(super) fn allocate_turn(
    transaction: &Connection,
    session_id: &str,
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
    let owner = super::exchange::ExchangeOwner {
        session_id,
        exchange_id: exchange_id.as_str(),
    };
    let exchange_id = row_id(owner.exchange_id)?;
    if let Some(prompt_id) = input.authored_prompt_id() {
        let owned: bool = transaction.query_row(
            "SELECT EXISTS(SELECT 1 FROM prompt WHERE id = ?1 AND session_id = ?2)",
            params![prompt_id, session_id],
            |row| row.get(0),
        )?;
        ensure!(owned, "admitted input prompt belongs to another session");
    }
    let carried_steering = input.carried_steering().collect::<Vec<_>>();
    for input_id in &carried_steering {
        ensure!(
            !super::steering::restart_consumed(transaction, owner, input_id, i64::MAX)?,
            "replacement would resend steering input {input_id}"
        );
    }
    let details = (input.authored_prompt_id().is_some()
        || input.input_id().is_some()
        || !carried_steering.is_empty())
    .then(|| {
        serde_json::to_string(&RequestSources {
            prompt_id: input.authored_prompt_id(),
            input_id: input.input_id(),
            carried_steering,
        })
    })
    .transpose()?;
    let turn_row_id: i64 = transaction
        .query_row(
            "INSERT INTO turn (exchange_id, provider, reasoning_effort, state, requested_at_ms)
             SELECT exchange.id, ?3, ?8, ?9, ?4 FROM exchange
             JOIN session ON session.id = exchange.session_id
             WHERE exchange.id = ?1 AND session.id = ?2 AND session.deleted = 0
                 AND exchange.history_disposition = ?5 AND exchange.retracted_at_ms IS NULL
                 AND exchange.opening_source_event_id IS NOT NULL
                 AND (
                     exchange.state IN (?6, ?7)
                     OR (
                         exchange.state = ?10 AND (
                             SELECT json_extract(details, '$.outcome') FROM session_event
                             WHERE session_id = ?2 AND exchange_id = ?1 AND kind = 'exchange_finalizing'
                             ORDER BY event_id DESC LIMIT 1
                         ) = 'complete' AND NOT EXISTS (
                             SELECT 1 FROM turn WHERE exchange_id = ?1 AND state NOT IN (?11, ?12, ?13)
                         )
                     )
                 )
             RETURNING id",
            params![
                exchange_id,
                session_id,
                provider,
                requested_at_ms,
                StateCode(HistoryDisposition::Current),
                StateCode(ExchangeState::Queued),
                StateCode(ExchangeState::Running),
                reasoning_effort,
                StateCode(Lifecycle::Requested),
                StateCode(ExchangeState::Finalizing),
                StateCode(Lifecycle::Completed),
                StateCode(Lifecycle::Failed),
                StateCode(Lifecycle::Interrupted),
            ],
            |row| row.get(0),
        )
        .context("turn admission has no current exchange under this session")?;
    let turn_id =
        TurnId::new(turn_row_id.to_string()).expect("SQLite allocated a nonempty turn identity");
    let stream_id = admitted_input::write(transaction, turn_id.as_str(), input)?;
    transaction.execute(
        "INSERT INTO session_event (session_id, exchange_id, turn_id, kind, occurred_at_ms, stream_id, details)
         VALUES (?1, ?2, ?3, 'turn_requested', ?4, ?5, ?6)",
        params![
            session_id,
            exchange_id,
            turn_row_id,
            requested_at_ms,
            stream_id,
            details,
        ],
    )?;
    super::delivery::child_report::attach(
        transaction,
        owner,
        turn_row_id,
        input.child_report_delivery_ids(),
        requested_at_ms,
    )?;
    Ok(turn_id)
}

#[derive(serde::Serialize)]
struct RequestSources<'source> {
    #[serde(skip_serializing_if = "Option::is_none")]
    prompt_id: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    input_id: Option<&'source str>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    carried_steering: Vec<&'source str>,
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
        use forge_provider_api::forge::TurnKind;
        let mut generated_dispatch = None;
        if !matches!(
            request.input.turn().kind(),
            TurnKind::UserMessage { .. } | TurnKind::PlanDiscussion { .. }
        ) && let Some(submission) = &request.submission
        {
            let record = submission.record()?;
            if let Some(input_id) = &record.input_message_id
                && Self::bind_event_generated_dispatch(&transaction, &scope, &record, input_id)?
            {
                generated_dispatch = Some((submission, record.attempt_id));
            }
        }
        transaction.commit()?;
        if let Some((submission, attempt_id)) = generated_dispatch {
            submission.bind_turn_scope(attempt_id, scope.clone())?;
        }
        Ok(scope)
    }

    /// Attach any recovered context to a new exchange's opening request.
    pub(crate) fn admit_foreground_scope(
        &mut self,
        request: &mut ProviderRequest,
        provider: &str,
        exchange_id: ExchangeId,
        prompt_id: Option<PromptId>,
        requested_at_ms: i64,
    ) -> Result<InvocationScope> {
        let packet = super::recovery_packet::opening_packet(
            &self.connection,
            super::exchange::ExchangeOwner {
                session_id: &request.harness_session_id,
                exchange_id: exchange_id.as_str(),
            },
        )?;
        request.input.set_session_recovery(packet);
        self.admit_provider_scope(request, provider, exchange_id, prompt_id, requested_at_ms)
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
    let mut input = AdmittedTurnInput::new(
        request.input.clone(),
        request.acknowledged_child_reports.clone(),
        request.child_report_delivery_ids.clone(),
    );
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
        owner.session_id().as_str(),
        &exchange_id,
        provider,
        (!request.effort.is_empty()).then_some(request.effort.as_str()),
        requested_at_ms,
        &input,
    )?;
    super::recovery_packet::claim(
        transaction,
        owner.session_id().as_str(),
        turn_id.as_str(),
        request.input.turn().session_recovery(),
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
    super::turn::TurnOwner {
        session_id: owner.session_id().as_str(),
        exchange_id: scope.exchange_id.as_str(),
        turn_id: scope.turn_id.as_str(),
    }
    .request(connection, now)?;
    Ok(())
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
    let input = AdmittedTurnInput::new(
        crate::provider::ProviderInput::from_user_text(exchange.prompt.clone()),
        Vec::new(),
        Vec::new(),
    );
    let turn_id = allocate_turn(
        connection,
        &exchange.session_id,
        &exchange_id,
        "mock",
        None,
        now_ms,
        &input,
    )?;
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
    use rusqlite::{Connection, Transaction};

    #[test]
    fn allocated_rows_and_events_commit_together() -> Result<()> {
        let mut connection = store()?;
        let transaction = connection.transaction()?;
        let input = AdmittedTurnInput::new(
            ProviderInput::from_user_text("hello"),
            Vec::new(),
            Vec::new(),
        );
        let exchange_id = open(&transaction)?;
        let first = allocate_turn(
            &transaction,
            "session",
            &exchange_id,
            "mock",
            None,
            12,
            &input,
        )?;
        let second = allocate_turn(
            &transaction,
            "session",
            &exchange_id,
            "mock",
            Some("high"),
            13,
            &input,
        )?;
        transaction.commit()?;

        let opening: (i64, i64, String) = connection.query_row(
            "SELECT exchange.id, event.event_id, exchange.opening_stream_id
             FROM exchange JOIN session_event AS event
               ON event.event_id = exchange.opening_source_event_id
             WHERE event.kind = 'exchange_opened' AND event.exchange_id = exchange.id",
            [],
            |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
        )?;
        assert_eq!(opening.0, row_id(exchange_id.as_str())?);
        assert_eq!(opening.1, 1);
        let text = content::read_bytes(&connection, &opening.2, 0, 5)?;
        assert_eq!(text.content, b"hello");

        let mut statement = connection.prepare(
            "SELECT turn.id, turn.requested_at_ms, event.stream_id
             FROM turn JOIN session_event AS event
               ON (event.exchange_id, event.turn_id) = (turn.exchange_id, turn.id)
             WHERE event.kind = 'turn_requested' AND event.session_id = 'session'
             ORDER BY turn.id",
        )?;
        let requests = statement
            .query_map([], |row| {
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
        transaction.execute_batch(
            "DELETE FROM session_event;
             DELETE FROM turn;
             DELETE FROM exchange;",
        )?;
        transaction.commit()?;

        let transaction = connection.transaction()?;
        let next_exchange = open(&transaction)?;
        let next_turn = allocate_turn(
            &transaction,
            "session",
            &next_exchange,
            "mock",
            None,
            14,
            &input,
        )?;
        transaction.commit()?;
        assert!(row_id(next_exchange.as_str())? > row_id(exchange_id.as_str())?);
        assert!(row_id(next_turn.as_str())? > row_id(second.as_str())?);
        Ok(())
    }

    #[test]
    fn rollback_discards_admission_records_and_content() -> Result<()> {
        let mut connection = store()?;
        let transaction = connection.transaction()?;
        let input = AdmittedTurnInput::new(
            ProviderInput::from_user_text("hello"),
            Vec::new(),
            Vec::new(),
        );
        let exchange_id = open(&transaction)?;
        allocate_turn(
            &transaction,
            "session",
            &exchange_id,
            "mock",
            None,
            12,
            &input,
        )?;
        assert!(
            allocate_turn(
                &transaction,
                "other",
                &exchange_id,
                "mock",
                None,
                13,
                &input
            )
            .is_err()
        );
        transaction.rollback()?;

        let counts: (i64, i64, i64, i64) = connection.query_row(
            "SELECT (SELECT count(*) FROM exchange), (SELECT count(*) FROM turn),
                    (SELECT count(*) FROM session_event), (SELECT count(*) FROM content_chunk)",
            [],
            |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?, row.get(3)?)),
        )?;
        assert_eq!(counts, (0, 0, 0, 0));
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
        connection.execute_batch(include_str!("schema_v109.sql"))?;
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
                text: Some(OpeningText::Dispatched("hello")),
                input_id: None,
                question_id: None,
                assigning_exchange_id: None,
            },
        )
    }
}
