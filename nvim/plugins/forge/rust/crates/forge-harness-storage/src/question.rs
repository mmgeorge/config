//! Read and commit durable question records and interaction receipts.
use crate::ensure;
use crate::{Context, Result};
use rusqlite::{Connection, OptionalExtension, params};

use forge_exchange::question::{
    QuestionAnswer, QuestionContent, QuestionDelivery, QuestionId, QuestionMessage, QuestionRecord,
    QuestionRequirement, QuestionResolution,
};
use forge_exchange::task::TaskPhase;

use super::identity::{read_id, row_id};
use super::{exchange::ExchangeOwner, state_code::StateCode};

pub mod display;
pub mod interaction;

/// Find the newest local exchange eligible for an explicit continuation.
pub fn latest_exchange(connection: &Connection, session_id: &str) -> Result<Option<String>> {
    let latest: Option<String> = connection
        .query_row(
            "SELECT id FROM exchange WHERE session_id = ?1 AND retracted_at_ms IS NULL
         ORDER BY id DESC LIMIT 1",
            [session_id],
            |row| read_id(row, 0),
        )
        .optional()?;
    Ok(latest)
}

/// Check whether Stop revoked the original exchange's continuation.
pub fn exchange_stopped(
    connection: &Connection,
    session_id: &str,
    exchange_id: &str,
) -> Result<bool> {
    let cancelled: bool = connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM exchange
         WHERE session_id = ?1 AND id = ?2 AND close_cause = 'stopped')",
        params![session_id, exchange_id],
        |row| row.get(0),
    )?;
    Ok(cancelled)
}

/// Read the exact committed decision before attempting prompt preparation.
pub fn plan_answer_receipt(
    connection: &Connection,
    session_id: &str,
    operation: &str,
) -> Result<Option<(String, String)>> {
    let previous: Option<(String, String)> = connection
        .query_row(
            "SELECT request_json, result_json FROM command_receipt
             WHERE session_id = ?1 AND command_id = ?2 AND state = 'committed'",
            params![session_id, format!("plan-question-answer:{operation}")],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )
        .optional()?;
    Ok(previous)
}

/// Resolve the workspace and native provider for the active session.
pub fn prompt_context(connection: &Connection, session_id: &str) -> Result<(String, String)> {
    let (workspace, provider): (String, String) = connection.query_row(
        "SELECT workspace_path, provider FROM session WHERE id = ?1 AND deleted = 0",
        [session_id],
        |row| Ok((row.get(0)?, row.get(1)?)),
    )?;
    Ok((workspace, provider))
}

/// Store the original request and committed result under one operation.
pub fn retain_plan_answer(
    connection: &Connection,
    session_id: &str,
    operation: &str,
    request: &impl serde::Serialize,
    result: &impl serde::Serialize,
) -> Result<()> {
    require_transaction(connection)?;
    connection.execute(
        "INSERT INTO command_receipt (session_id, command_id, request_json, state, result_json)
         VALUES (?1, ?2, ?3, 'committed', ?4)",
        params![
            session_id,
            format!("plan-question-answer:{operation}"),
            serde_json::to_string(request)?,
            serde_json::to_string(result)?
        ],
    )?;
    Ok(())
}

/// Bind the original native address to the newly admitted question.
pub fn attach_tool(
    connection: &Connection,
    session: &str,
    id: &QuestionId,
    turn: &forge_provider_api::TurnId,
    native_item: &forge_provider_api::ItemId,
    saved_tool_id: Option<i64>,
) -> Result<()> {
    require_transaction(connection)?;
    connection.execute(
        "UPDATE question SET asking_turn_id = ?2, asking_item_id = ?3, asking_tool_call_id = ?4 WHERE id = ?1",
        params![display::stored_id(session, id), row_id(turn.as_str())?, native_item.as_str(), saved_tool_id],
    )?;
    Ok(())
}

/// Restore the Stop fence for answers that must wait for a later invocation.
pub fn stopped_sources(
    connection: &Connection,
    session: &str,
) -> Result<std::collections::BTreeSet<String>> {
    use forge_exchange::ExchangeState;

    let mut statement = connection.prepare_cached(
        "SELECT DISTINCT exchange.id FROM exchange
         JOIN question ON question.exchange_id = exchange.id
         WHERE exchange.session_id = ?1 AND exchange.state IN (?2, ?3)
           AND question.delivery IS NOT NULL",
    )?;
    Ok(statement
        .query_map(
            params![
                session,
                StateCode(ExchangeState::Cancelled),
                StateCode(ExchangeState::Interrupted)
            ],
            |row| read_id(row, 0),
        )?
        .collect::<rusqlite::Result<_>>()?)
}

/// Find question sources that were still open when the replacement owner attached.
pub fn detached_sources(
    connection: &Connection,
    session: &str,
) -> Result<std::collections::BTreeSet<String>> {
    let mut statement = connection.prepare_cached(
        "SELECT DISTINCT exchange.id FROM exchange
         JOIN question ON question.exchange_id = exchange.id
         WHERE exchange.session_id = ?1 AND exchange.closed_at_ms IS NULL
           AND question.delivery IS NOT NULL",
    )?;
    Ok(statement
        .query_map([session], |row| read_id(row, 0))?
        .collect::<rusqlite::Result<_>>()?)
}

/// Read current operational questions, optionally constrained to one local exchange.
pub fn records(
    connection: &Connection,
    session_id: &str,
    exchange: Option<&str>,
) -> Result<Vec<QuestionRecord>> {
    let exchange = exchange.map(row_id).transpose()?;
    let mut statement = connection.prepare_cached(
        "SELECT question.id FROM exchange
         JOIN question ON question.exchange_id = exchange.id
         WHERE exchange.session_id = ?1 AND (?2 IS NULL OR exchange.id = ?2)
           AND question.delivery IS NOT NULL
         ORDER BY question.display_at_ms, question.question_set_id, question.ordinal, question.id",
    )?;
    statement
        .query_map(params![session_id, exchange], |row| row.get::<_, String>(0))?
        .map(|key| {
            let id = display::local_id(session_id, &key?)?;
            display::record(connection, session_id, &id)?.context("listed question lost its row")
        })
        .collect()
}

/// Load a question with its revision and discussion in the supplied snapshot.
pub fn record(
    connection: &Connection,
    session_id: &str,
    id: &QuestionId,
) -> Result<Option<QuestionRecord>> {
    display::record(connection, session_id, id)
}

/// Find a question by its exact owner and operation-derived key.
pub fn has_owned_question(
    connection: &Connection,
    session_id: &str,
    exchange_id: &str,
    id: &QuestionId,
) -> Result<bool> {
    Ok(connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM question WHERE id = ?1 AND exchange_id = ?2)",
        params![display::stored_id(session_id, id), row_id(exchange_id)?],
        |row| row.get(0),
    )?)
}

/// Append a discussion message under its original question owner.
pub fn discuss(
    connection: &Connection,
    session_id: &str,
    question: &QuestionRecord,
    message: &QuestionMessage,
    occurred_at_ms: i64,
) -> Result<()> {
    save_display_message(
        connection,
        session_id,
        &question.id,
        message,
        question.content.revision,
        occurred_at_ms,
    )
}

/// Retain the originating workflow and the first revision of a question.
#[derive(Debug)]
pub struct Opening {
    pub task_id: Option<String>,
    pub phase: Option<TaskPhase>,
    pub requirement: QuestionRequirement,
    pub delivery: QuestionDelivery,
    pub content: QuestionContent,
}

/// Introduce a question under its validated session and exchange.
pub fn open(
    connection: &Connection,
    session_id: &str,
    exchange_id: &str,
    id: &QuestionId,
    opening: &Opening,
    occurred_at_ms: i64,
) -> Result<()> {
    require_transaction(connection)?;
    ensure!(
        opening.content.revision == 1,
        "question must open at revision 1"
    );
    save_display_opening(
        connection,
        session_id,
        exchange_id,
        id,
        opening,
        occurred_at_ms,
    )?;
    connection.execute(
        "UPDATE question SET task_id = ?2, task_phase = ?3, delivery = ?4 WHERE id = ?1",
        params![
            display::stored_id(session_id, id),
            opening.task_id,
            opening
                .phase
                .map(|phase| serde_json::to_string(&phase))
                .transpose()?,
            StateCode(opening.delivery)
        ],
    )?;
    Ok(())
}

/// Attach questions to the exact native tool row as it commits.
pub fn position_for_tool(
    connection: &Connection,
    turn: super::turn::TurnOwner<'_>,
    native_item: &str,
    tool_call_id: i64,
) -> Result<()> {
    require_transaction(connection)?;
    connection.execute(
        "UPDATE question SET asking_tool_call_id = ?4
         WHERE exchange_id = ?1 AND asking_turn_id = ?2 AND asking_item_id = ?3
           AND asking_tool_call_id IS NULL",
        params![
            row_id(turn.exchange_id)?,
            row_id(turn.turn_id)?,
            native_item,
            tool_call_id
        ],
    )?;
    Ok(())
}

/// Persist a revised question and retain its previous wording for prepared replies.
pub fn revise(connection: &Connection, session_id: &str, question: &QuestionRecord) -> Result<()> {
    display::revise(connection, session_id, &question.id, &question.content)?;
    connection.execute(
        "UPDATE question SET previous_content_json = ?2 WHERE id = ?1",
        params![
            display::stored_id(session_id, &question.id),
            serde_json::to_string(&question.previous)?
        ],
    )?;
    Ok(())
}

/// Resolve a guarded pending question row after its answer message commits.
pub fn settle(connection: &Connection, session_id: &str, question: &QuestionRecord) -> Result<()> {
    let resolution = match &question.resolution {
        QuestionResolution::Pending => crate::bail!("question resolution is still pending"),
        QuestionResolution::Answered { answer, message_id } => {
            let selected_option_id = match answer {
                QuestionAnswer::Selected {
                    option_id,
                    feedback,
                } => {
                    connection.execute(
                        "UPDATE question SET answer_feedback = ?2 WHERE id = ?1",
                        params![display::stored_id(session_id, &question.id), feedback],
                    )?;
                    Some(option_id.clone())
                }
                QuestionAnswer::Other { .. } => None,
            };
            display::Resolution::Answered {
                source: display::ResolutionSource::User,
                selected_option_id,
                answer_message_id: message_id.clone(),
                opening_exchange_id: None,
            }
        }
        QuestionResolution::Dismissed => {
            display::Resolution::Dismissed(display::ResolutionSource::User)
        }
        QuestionResolution::Withdrawn { reason } => display::Resolution::Withdrawn(reason.clone()),
        QuestionResolution::Retired { reason } => display::Resolution::Retired(reason.clone()),
    };
    display::resolve(
        connection,
        session_id,
        &question.id,
        question.content.revision,
        &resolution,
    )
}

/// Retire the pending questions and interaction gate of the addressed exchange.
pub fn retire_for_exchange(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    reason: &str,
) -> Result<()> {
    require_transaction(connection)?;
    let exchange_id = row_id(owner.exchange_id)?;
    let cleared = connection.execute(
        "UPDATE exchange SET question_elicitation_json = NULL, question_elicitation_task_id = NULL
         WHERE session_id = ?1 AND id = ?2 AND question_elicitation_json IS NOT NULL",
        params![owner.session_id, exchange_id],
    )?;
    let retired = display::retire_pending_for_exchange(connection, exchange_id, reason)?;
    if cleared != 0 || retired != 0 {
        connection.execute(
            "UPDATE session SET question_revision = question_revision + 1 WHERE id = ?1",
            [owner.session_id],
        )?;
    }
    Ok(())
}

/// Retire pending questions attributed to a task being removed from this session.
pub fn retire_task_questions(
    connection: &Connection,
    session: &str,
    task_id: &str,
) -> Result<std::collections::BTreeSet<String>> {
    let retired = display::retire_pending_for_task(connection, session, task_id)?;
    if !retired.is_empty() {
        connection.execute(
            "UPDATE session SET question_revision = question_revision + 1 WHERE id = ?1",
            [session],
        )?;
    }
    Ok(retired)
}

pub fn require_transaction(connection: &Connection) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "question mutation requires a write transaction"
    );
    Ok(())
}

fn save_display_opening(
    connection: &Connection,
    session_id: &str,
    exchange_id: &str,
    id: &QuestionId,
    opening: &Opening,
    occurred_at_ms: i64,
) -> Result<()> {
    let (question_set_id, ordinal) = id.operation_group().unwrap_or((id.as_str(), 0));
    display::open(
        connection,
        display::QuestionOpening {
            session_id,
            exchange_id: row_id(exchange_id)?,
            id,
            question_set_id,
            ordinal,
            display_at_ms: occurred_at_ms,
            requirement: opening.requirement,
            allow_freeform: true,
            content: &opening.content,
        },
    )
}

fn save_display_message(
    connection: &Connection,
    session_id: &str,
    id: &QuestionId,
    message: &QuestionMessage,
    revision: u64,
    occurred_at_ms: i64,
) -> Result<()> {
    let key = display::stored_id(session_id, id);
    let text = display::QuestionText::write(
        format!("question:{}:{key}:message:{}", key.len(), message.id),
        &message.text,
    )?;
    display::discuss(
        connection,
        session_id,
        id,
        &display::SavedQuestionMessage {
            id: message.id.clone(),
            exchange_id: None,
            display_at_ms: occurred_at_ms,
            kind: message.kind,
            text,
            reply_to_id: message.reply_to.clone(),
        },
        revision,
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn task_retirement_advances_question_revision_and_releases_required_gate() -> Result<()> {
        let mut connection = crate::tests::history_database()?;
        let transaction = connection.transaction()?;
        let exchange = fixture_exchange(&transaction)?;
        let id = QuestionId::try_from("required".to_owned())?;
        open(
            &transaction,
            "source",
            exchange.as_str(),
            &id,
            &Opening {
                task_id: Some("task".to_owned()),
                phase: None,
                requirement: QuestionRequirement::Required,
                delivery: QuestionDelivery::ToolResult,
                content: QuestionContent {
                    revision: 1,
                    header: "Scope".to_owned(),
                    question: "Which files?".to_owned(),
                    options: Vec::new(),
                },
            },
            2,
        )?;
        assert!(
            record(&transaction, "source", &id)?
                .context("missing pending question")?
                .pending()
        );
        retire_task_questions(&transaction, "source", "task")?;
        let retired = record(&transaction, "source", &id)?.context("missing retired question")?;
        assert_eq!(retired.delivery, QuestionDelivery::ToolResult);
        assert!(matches!(
            retired.resolution,
            QuestionResolution::Retired { .. }
        ));
        assert_eq!(
            transaction.query_row(
                "SELECT question_revision FROM session WHERE id = 'source'",
                [],
                |row| row.get::<_, i64>(0),
            )?,
            1
        );
        transaction.commit()?;
        Ok(())
    }

    #[test]
    fn interaction_questions_persist_timeout_and_skipped_answers_with_their_set()
    -> std::result::Result<(), Box<dyn std::error::Error>> {
        use forge_plan::{PlanElicitation, PlanQuestion, PlanQuestionOption, PlanQuestionSet};

        let mut connection = crate::tests::history_database()?;
        let transaction = connection.transaction()?;
        let exchange = fixture_exchange(&transaction)?;
        let mut elicitation = PlanElicitation::new(PlanQuestionSet {
            id: "plan-set".to_owned(),
            questions: vec![
                PlanQuestion {
                    id: "scope".to_owned(),
                    header: "Scope".to_owned(),
                    question: "Which files?".to_owned(),
                    options: vec![PlanQuestionOption {
                        label: "Changed".to_owned(),
                        description: "Use the changed paths".to_owned(),
                        recommended: true,
                    }],
                    allow_freeform: false,
                },
                PlanQuestion {
                    id: "notes".to_owned(),
                    header: "Notes".to_owned(),
                    question: "Any other constraints?".to_owned(),
                    options: Vec::new(),
                    allow_freeform: true,
                },
            ],
        });
        interaction::save(&transaction, "source", exchange.as_str(), &elicitation, 2)?;
        elicitation.expire()?;
        interaction::save(&transaction, "source", exchange.as_str(), &elicitation, 3)?;
        assert!(interaction::consume(
            &transaction,
            "source",
            exchange.as_str(),
            4
        )?);
        transaction.commit()?;

        let questions = display::set(
            &connection,
            "source",
            row_id(exchange.as_str())?,
            "plan-set",
        )?;
        assert_eq!(questions.len(), 2);
        assert_eq!(questions[0].id.as_str(), "scope");
        assert!(!questions[0].allow_freeform);
        assert!(matches!(
            questions[0].resolution,
            display::Resolution::Answered {
                source: display::ResolutionSource::Timeout,
                ..
            }
        ));
        assert_eq!(
            questions[1].resolution,
            display::Resolution::Skipped(display::ResolutionSource::Timeout)
        );
        let details = display::details(&connection, &questions[0])?;
        assert_eq!(details.messages[0].text.read(&connection)?, "Changed");
        Ok(())
    }

    fn fixture_exchange(transaction: &rusqlite::Transaction<'_>) -> Result<String> {
        transaction.execute(
            "INSERT INTO session (id, workspace_path, name, session_type, provider, settings,
                                  deleted, created_at_ms, updated_at_ms)
             VALUES ('source', '/workspace', 'Source', 0, 'mock', '{}', 0, 0, 0)",
            [],
        )?;
        let id: i64 = transaction.query_row(
            "INSERT INTO exchange (session_id, state, opened_at_ms, opening_kind, workspace_path)
             VALUES ('source', 1, 1, 0, '/workspace') RETURNING id",
            [],
            |row| row.get(0),
        )?;
        transaction.execute(
            "INSERT INTO exchange_summary(exchange_id) VALUES (?1)",
            [id],
        )?;
        Ok(id.to_string())
    }
}
