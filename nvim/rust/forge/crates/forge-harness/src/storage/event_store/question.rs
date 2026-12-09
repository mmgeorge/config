use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};

use crate::question::{
    QuestionAnswer, QuestionContent, QuestionDelivery, QuestionId, QuestionMessage, QuestionRecord,
    QuestionRequirement, QuestionResolution,
};
use crate::storage::status_question::{Link, Scope};
use crate::task::TaskPhase;

use super::admission::{read_id, row_id};
use super::{exchange::ExchangeOwner, state_code::StateCode};

pub(super) mod display;
pub(in crate::storage) mod interaction;

/// Revalidate the latest locally retained exchange and task in one snapshot.
pub(crate) fn continuation_current(
    connection: &Connection,
    session_id: &str,
    selection: &crate::exchange::command::ExchangeContinuationSelection,
) -> Result<bool> {
    let read = connection
        .is_autocommit()
        .then(|| connection.unchecked_transaction())
        .transpose()?;
    let connection = read.as_deref().unwrap_or(connection);
    let latest: Option<String> = connection
        .query_row(
            "SELECT id FROM exchange WHERE session_id = ?1 AND retracted_at_ms IS NULL
         ORDER BY id DESC LIMIT 1",
            [session_id],
            |row| read_id(row, 0),
        )
        .optional()?;
    if latest.as_deref() != Some(selection.id().as_str()) {
        return Ok(false);
    }
    let Some(exchange) =
        super::exchange::hydrate::load(connection, selection.id().as_str(), None, false)?
    else {
        return Ok(false);
    };
    let task: Option<String> = connection.query_row(
        "SELECT task FROM session WHERE id = ?1 AND deleted = 0",
        [session_id],
        |row| row.get(0),
    )?;
    let task: Option<crate::task::Task> = task.as_deref().map(serde_json::from_str).transpose()?;
    Ok(selection.validate(&exchange, task.as_ref()).is_ok())
}

/// Commit a decision, its attached Plan workflow, and the original response in one transaction.
pub(in crate::storage) fn answer_plan(
    connection: &Connection,
    files: &crate::plan::PlanFileStore,
    data_root: &std::path::Path,
    session_id: &str,
    request: &crate::plan::PlanQuestionAnswerRequest,
) -> std::result::Result<crate::plan::PlanQuestionAnswerCommit, crate::plan::PlanQuestionAnswerError>
{
    use crate::plan::{
        PlanQuestionAnswerCommit, PlanQuestionAnswerError, PlanQuestionOwner, PlanState,
    };
    use crate::task::{SessionTaskController, Task, WorkflowSnapshot};

    require_transaction(connection).map_err(PlanQuestionAnswerError::State)?;
    let operation = request.operation_id();
    let encoded = request.encode_receipt()?;
    let previous: Option<(String, String)> = connection
        .query_row(
            "SELECT request_json, result_json FROM command_receipt
             WHERE session_id = ?1 AND command_id = ?2 AND state = 'committed'",
            params![session_id, format!("plan-question-answer:{operation}")],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )
        .optional()?;
    if let Some((previous_request, result)) = previous {
        if previous_request != encoded {
            return Err(PlanQuestionAnswerError::IdentityConflict);
        }
        return PlanQuestionAnswerCommit::recover(request, &result);
    }
    let rendered;
    let request = if request.needs_prompt_preparation() {
        let (workspace, provider): (String, String) = connection.query_row(
            "SELECT workspace_path, provider FROM session WHERE id = ?1 AND deleted = 0",
            [session_id],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )?;
        let mut answer = request.clone();
        answer.prepare_prompt(data_root, &workspace, session_id, &provider)?;
        rendered = answer;
        &rendered
    } else {
        request
    };
    if matches!(request.owner(), PlanQuestionOwner::Interaction) {
        let (_, mut elicitation) = interaction::active(connection, session_id, request.source_id())
            .map_err(PlanQuestionAnswerError::State)?
            .ok_or(PlanQuestionAnswerError::TargetMissing)?;
        crate::storage::question::apply_plan_response(&mut elicitation, request)?;
        let now = crate::provider::retry::now_ms();
        interaction::save(
            connection,
            session_id,
            request.source_id(),
            &elicitation,
            now,
        )
        .map_err(PlanQuestionAnswerError::State)?;
        let result = PlanQuestionAnswerCommit::new(request, elicitation)?;
        retain_plan_answer(connection, session_id, operation, encoded, &result)?;
        return Ok(result);
    }

    let current: Option<String> = connection
        .query_row(
            "SELECT task FROM session WHERE id = ?1 AND deleted = 0",
            [session_id],
            |row| row.get::<_, Option<String>>(0),
        )
        .optional()?
        .flatten();
    let mut task: Option<Task> = current.as_deref().map(serde_json::from_str).transpose()?;
    let mut plan =
        crate::storage::SqliteStore::event_plan_read(connection, files, request.source_id())
            .map_err(PlanQuestionAnswerError::State)?
            .filter(|plan| plan.session_id == session_id)
            .ok_or(PlanQuestionAnswerError::TargetMissing)?;
    let attached = task.as_ref().is_some_and(|task| matches!(
        &task.workflow, WorkflowSnapshot::Plan { plan: current } if current.artifact.id == plan.id
    ));
    if matches!(request.owner(), PlanQuestionOwner::Plan) && !attached {
        return Err(PlanQuestionAnswerError::TargetMissing);
    }
    let elicitation = match request.owner() {
        PlanQuestionOwner::Plan if plan.state == PlanState::AwaitingInput => {
            plan.elicitation.as_mut()
        }
        PlanQuestionOwner::PlanReview if plan.state == PlanState::AwaitingReview => {
            plan.review.as_mut().map(|review| &mut review.elicitation)
        }
        _ => None,
    }
    .ok_or(PlanQuestionAnswerError::TargetMissing)?;
    if matches!(request.owner(), PlanQuestionOwner::PlanReview) {
        elicitation.require_review_confirmation();
    }
    crate::storage::question::apply_plan_response(elicitation, request)?;
    let now = crate::provider::retry::now_ms();
    interaction::plan_answer_display(
        connection,
        session_id,
        request.source_id(),
        elicitation,
        now,
    )
    .map_err(PlanQuestionAnswerError::State)?;
    let result = PlanQuestionAnswerCommit::new(request, elicitation.clone())?;
    let plan = crate::storage::SqliteStore::event_plan_write(connection, files, &plan, &[])
        .map_err(PlanQuestionAnswerError::State)?;
    if let Some(task) = task.as_mut().filter(|_| attached) {
        SessionTaskController::apply_plan_answer(task, plan)
            .map_err(PlanQuestionAnswerError::InvalidAnswer)?;
        super::session::set_task(connection, session_id, Some(task), now)
            .map_err(PlanQuestionAnswerError::State)?;
    }
    retain_plan_answer(connection, session_id, operation, encoded, &result)?;
    Ok(result)
}

fn retain_plan_answer(
    connection: &Connection,
    session_id: &str,
    operation: &str,
    encoded: String,
    result: &crate::plan::PlanQuestionAnswerCommit,
) -> std::result::Result<(), crate::plan::PlanQuestionAnswerError> {
    connection.execute(
        "INSERT INTO command_receipt (session_id, command_id, request_json, state, result_json)
         VALUES (?1, ?2, ?3, 'committed', ?4)",
        params![
            session_id,
            format!("plan-question-answer:{operation}"),
            encoded,
            serde_json::to_string(result)?
        ],
    )?;
    Ok(())
}

/// Read current operational questions, optionally constrained to one local exchange.
pub(crate) fn records(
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
pub(crate) fn record(
    connection: &Connection,
    session_id: &str,
    id: &QuestionId,
) -> Result<Option<QuestionRecord>> {
    display::record(connection, session_id, id)
}

/// Find a question by its exact owner and operation-derived key.
pub(crate) fn has_owned_question(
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
pub(crate) fn discuss(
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
pub(crate) struct Opening {
    pub(crate) task_id: Option<String>,
    pub(crate) phase: Option<TaskPhase>,
    pub(crate) requirement: QuestionRequirement,
    pub(crate) delivery: QuestionDelivery,
    pub(crate) content: QuestionContent,
}

/// Introduce a question under its validated session and exchange.
pub(crate) fn open(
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

/// Keep the native tool address so its eventual display row can attach the question.
pub(crate) fn open_from_tool(
    connection: &Connection,
    session: &str,
    exchange: &str,
    id: &QuestionId,
    opening: &Opening,
    call: &crate::exchange::QuestionToolCall,
    now: i64,
) -> Result<()> {
    use crate::provider::ScopeOwner;

    let scope = call.scope();
    ensure!(
        scope.owner().session_id().as_str() == session && scope.exchange_id.as_str() == exchange,
        "question tool changed its original exchange"
    );
    let native_item = call
        .item_id()
        .context("question has no original tool item")?;
    open(connection, session, exchange, id, opening, now)?;
    connection.execute(
        "UPDATE question SET asking_turn_id = ?2, asking_item_id = ?3, asking_tool_call_id = ?4 WHERE id = ?1",
        params![display::stored_id(session, id), row_id(scope.turn_id.as_str())?, native_item.as_str(), call.saved_tool_id()],
    )?;
    Ok(())
}

/// Attach questions to the exact native tool row as it commits.
pub(super) fn position_for_tool(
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
pub(crate) fn revise(
    connection: &Connection,
    session_id: &str,
    question: &QuestionRecord,
) -> Result<()> {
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
pub(crate) fn settle(
    connection: &Connection,
    session_id: &str,
    question: &QuestionRecord,
) -> Result<()> {
    let resolution = match &question.resolution {
        QuestionResolution::Pending => anyhow::bail!("question resolution is still pending"),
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

/// Retire only pending questions and the interaction gate of an abandoned exchange.
pub(super) fn retire_detached_for_exchange(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
) -> Result<()> {
    retire_for_exchange(
        connection,
        owner,
        "The exchange was interrupted when its session owner stopped.",
    )
}

/// Retire the pending questions and interaction gate of the addressed exchange.
pub(super) fn retire_for_exchange(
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
pub(crate) fn retire_task_questions(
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

/// Retain the Status diff anchor under the exact authored input and worktree base.
pub(in crate::storage) fn link_status_question(
    connection: &Connection,
    session_id: &str,
    link: &Link,
    occurred_at_ms: i64,
) -> Result<()> {
    require_transaction(connection)?;
    link.validate()?;
    let scope = serde_json::to_vec(&(&link.scope.workspace, &link.scope.base))?;
    let scope_id = crate::plan::digest(&scope);
    let command_id = format!("status-question:{scope_id}:{}", link.input_id);
    connection.execute(
        "INSERT INTO command_receipt (session_id, command_id, request_json, state, result_json)
         VALUES (?1, ?2, ?3, 'committed', json_object('linked_at_ms', ?4))
         ON CONFLICT DO NOTHING",
        params![
            session_id,
            command_id,
            serde_json::to_string(link)?,
            occurred_at_ms
        ],
    )?;
    Ok(())
}

/// List local links from the active worktree diff in submission order.
pub(in crate::storage) fn status_links(
    connection: &Connection,
    session_id: &str,
    scope: &Scope,
) -> Result<Vec<Link>> {
    let scope = serde_json::to_vec(&(&scope.workspace, &scope.base))?;
    let scope_id = crate::plan::digest(&scope);
    let mut statement = connection.prepare_cached(
        "SELECT request_json FROM command_receipt WHERE session_id = ?1 AND command_id >= ?2
           AND command_id < ?3 AND state = 'committed'
         ORDER BY json_extract(result_json, '$.linked_at_ms'), command_id",
    )?;
    let mut rows = statement.query(params![
        session_id,
        format!("status-question:{scope_id}:"),
        format!("status-question:{scope_id}~")
    ])?;
    let mut links = Vec::new();
    while let Some(row) = rows.next()? {
        links.push(serde_json::from_str(&row.get::<_, String>(0)?)?);
    }
    Ok(links)
}

fn require_transaction(connection: &Connection) -> Result<()> {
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
        connection,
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
        let mut connection = Connection::open_in_memory()?;
        connection.execute_batch(include_str!("schema_v110.sql"))?;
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
        crate::question::retire_event_task(&transaction, "source", "task", 3)?;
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
    fn interaction_questions_persist_timeout_and_skipped_answers_with_their_set() -> Result<()> {
        use crate::plan::{PlanElicitation, PlanQuestion, PlanQuestionOption, PlanQuestionSet};

        let mut connection = Connection::open_in_memory()?;
        connection.execute_batch(include_str!("schema_v110.sql"))?;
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

    #[test]
    fn status_links_are_scoped_to_their_worktree_and_input() -> Result<()> {
        let mut connection = Connection::open_in_memory()?;
        connection.execute_batch(include_str!("schema_v110.sql"))?;
        let transaction = connection.transaction()?;
        let exchange = fixture_exchange(&transaction)?;
        transaction.execute(
            "UPDATE exchange SET opening_input_id = 'admitted-input' WHERE id = ?1",
            [row_id(exchange.as_str())?],
        )?;
        for input in ["admitted-input", "queued-input"] {
            let link = serde_json::from_value::<Link>(serde_json::json!({
                "scope": { "workspace": "/workspace", "base": "HEAD" },
                "input_id": input, "path": "file.rs", "anchor": "line", "body": "Why?",
                "context": "line", "excerpt": [],
            }))?;
            link_status_question(&transaction, "source", &link, 2)?;
        }
        let scope = serde_json::from_value(
            serde_json::json!({ "workspace": "/workspace", "base": "HEAD" }),
        )?;
        assert_eq!(status_links(&transaction, "source", &scope)?.len(), 2);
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
            "INSERT INTO exchange (session_id, state, opened_at_ms, opening_kind)
             VALUES ('source', 1, 1, 0) RETURNING id",
            [],
            |row| row.get(0),
        )?;
        Ok(id.to_string())
    }
}
