//! Allocate exchange and turn identities with their owning rows.
use crate::Result;
use crate::ensure;
use crate::{
    admitted_input::AdmittedTurnInput,
    exchange::{Opening, OpeningInput},
    identity::row_id,
    state_code::{OpeningKind, StateCode},
    turn::record::Lifecycle,
};
use forge_exchange::{
    ExchangeState,
    input::{InputId, PromptId},
};
use forge_provider_api::{ExchangeId, TurnId};
use rusqlite::{Connection, params};

/// Identify the checkout used by the exchange owner, independent of later session moves.
pub struct ExchangeOrigin {
    pub workspace: String,
    pub repository: Option<String>,
    pub previous_workspace: Option<String>,
}

impl ExchangeOrigin {
    /// Load provenance once at owner attachment or for a detached admission.
    pub fn load(connection: &Connection, session: &str) -> Result<Self> {
        let mut origin = connection.query_row(
            "SELECT workspace_path, repository_id, json_extract(settings, '$.previous_workspace')
             FROM session WHERE id = ?1",
            [session],
            |row| Ok(Self {
                workspace: row.get(0)?,
                repository: row.get(1)?,
                previous_workspace: row.get(2)?,
            }),
        )?;
        if origin.repository.is_none() {
            origin.repository = crate::session::row::repository_id(&origin.workspace)?;
        }
        Ok(origin)
    }
}

/// Facts needed to record one opening under the admitting session.
pub struct ExchangeAdmission<'opening> {
    pub origin: &'opening ExchangeOrigin,
    /// The local session that owns this exchange.
    pub session_id: &'opening str,
    /// The admission timestamp for this opening.
    pub opened_at_ms: i64,
    /// The workflow and access facts captured at admission.
    pub opening: &'opening Opening,
    /// The visible text source for this opening.
    pub text: Option<&'opening str>,
    /// The logical input that supplied the opening, when it has one.
    pub input_id: Option<&'opening InputId>,
    /// Stored question key qualified by the question's owning session.
    pub question_id: Option<&'opening str>,
    /// The assigning exchange of a managed child.
    pub assigning_exchange_id: Option<&'opening ExchangeId>,
}

/// Allocate an exchange and persist its opening facts, text, and worktree provenance.
///
/// The caller owns the transaction. Roll it back on an admission error and publish the returned
/// identity after commit.
pub fn allocate_exchange(
    transaction: &Connection,
    admission: ExchangeAdmission<'_>,
) -> Result<ExchangeId> {
    ensure!(
        !transaction.is_autocommit(),
        "exchange admission requires a transaction"
    );
    // Validate the opening before creating records.
    let ExchangeAdmission {
        origin,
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
    if origin.previous_workspace.is_some() {
        transaction.execute(
            "UPDATE session SET settings = json_remove(settings, '$.previous_workspace') WHERE id = ?1",
            [session_id],
        )?;
    }
    let exchange_id: i64 = transaction.query_row(
        "INSERT INTO exchange (
             session_id, opened_at_ms, state, opening_kind, opening_prompt_id,
             opening_input_id, opening_task_kind, opening_task_title, assigning_exchange_id,
             opening_question_id, opening_access_label, opening_approval_mode,
             opening_generated_input_json, opening_task_json, workspace_path, repository_id
         ) VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, ?10, ?11, ?12, ?13, ?14, ?15, ?16)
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
            origin.workspace,
            origin.repository,
        ],
        |row| row.get(0),
    )?;
    if let Some(text) = text {
        let stream_id = format!("exchange-prompt:{exchange_id}");
        transaction.execute(
            "UPDATE exchange SET opening_stream_id = ?2, opening_text_end_byte = ?3, opening_text = ?4 WHERE id = ?1",
            params![exchange_id, stream_id, i64::try_from(text.len())?, text],
        )?;
    }
    if let Some(input_id) = input_id {
        super::pending_messages::admit_view_input(transaction, session_id, input_id.as_str())?;
    }
    Ok(ExchangeId::from(exchange_id.to_string()))
}

/// Allocate a turn under its admitted exchange and record the exact requested input.
///
/// The caller commits the transaction before constructing a provider scope or dispatching input.
pub fn allocate_turn(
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
             authored_prompt_id, admitted_input_id, requested_service_tier
         ) VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8)
         RETURNING id",
        params![
            exchange_id,
            provider,
            reasoning_effort,
            StateCode(Lifecycle::Requested),
            requested_at_ms,
            input.authored_prompt_id.map(PromptId::get),
            input.input_id,
            input.requested_service_tier.map(|tier| match tier {
                forge_provider_api::ServiceTier::Standard => "default",
                forge_provider_api::ServiceTier::Fast => "fast",
                forge_provider_api::ServiceTier::Ultrafast => "ultrafast",
            }),
        ],
        |row| row.get(0),
    )?;
    Ok(TurnId::new(turn_row_id.to_string()).expect("SQLite allocated a nonempty turn identity"))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::Context;
    use crate::identity::{read_id, read_optional_id};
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
        let input = AdmittedTurnInput {
            requested_service_tier: Some(forge_provider_api::ServiceTier::Fast),
            ..Default::default()
        };
        let exchange_id = open(&transaction)?;
        let first = allocate_turn(&transaction, &exchange_id, "mock", None, 12, &input)?;
        let second = allocate_turn(&transaction, &exchange_id, "mock", Some("high"), 13, &input)?;
        transaction.commit()?;

        connection.authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
        let opening = super::super::exchange::read_opening(&connection, exchange_id.as_str())?
            .context("allocated exchange must have retained opening facts")?;
        assert_eq!(opening.prompt, "hello");
        let mut statement = connection.prepare(
            "SELECT id, requested_at_ms, requested_service_tier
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
                (row_id(first.as_str())?, 12, "fast".to_owned()),
                (row_id(second.as_str())?, 13, "fast".to_owned())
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
        let input = AdmittedTurnInput::default();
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
                    (SELECT count(*) FROM saved_body)",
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
                origin: &super::ExchangeOrigin {
                    workspace: "/workspace".into(),
                    repository: None,
                    previous_workspace: None,
                },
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
        let connection = crate::tests::empty_database()?;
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
        let connection = crate::tests::history_database()?;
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
                origin: &super::ExchangeOrigin {
                    workspace: "/workspace".into(),
                    repository: None,
                    previous_workspace: None,
                },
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
