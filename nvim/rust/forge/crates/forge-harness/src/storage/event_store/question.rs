use std::collections::BTreeSet;

use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};
use serde::{Deserialize, Serialize};

use crate::question::{
    QuestionAnswer, QuestionContent, QuestionDelivery, QuestionId, QuestionMessage,
    QuestionMessageKind, QuestionRecord, QuestionRequirement, QuestionResolution, answer_text,
};
use crate::storage::status_question::{Link, Scope};
use crate::task::TaskPhase;

use super::admission::{read_id, row_id};
use super::{exchange::LocalClose, transcript::SourcePosition};

pub(super) mod display;
pub(in crate::storage) mod interaction;

const KINDS: &str =
    "'question_opened', 'question_revised', 'question_answered', 'question_withdrawn'";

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
    let latest: Option<String> = connection.query_row(
        "SELECT exchange_id FROM session_event AS opened WHERE session_id = ?1 AND kind = 'exchange_opened'
         AND NOT EXISTS (SELECT 1 FROM session_event AS retracted
             WHERE retracted.exchange_id = opened.exchange_id AND retracted.kind = 'exchange_retracted')
         ORDER BY event_id DESC LIMIT 1",
        [session_id],
        |row| read_id(row, 0),
    ).optional()?;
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

#[derive(Deserialize, Serialize)]
struct PlanAnswer {
    request: String,
    result: String,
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
    let previous: Option<String> = connection
        .query_row(
            "SELECT details FROM session_event WHERE session_id = ?1 AND item_id = ?2
         AND kind = 'plan_question_answered'",
            params![session_id, operation],
            |row| row.get(0),
        )
        .optional()?;
    if let Some(previous) = previous {
        let receipt: PlanAnswer = serde_json::from_str(&previous)?;
        if receipt.request != encoded {
            return Err(PlanQuestionAnswerError::IdentityConflict);
        }
        return PlanQuestionAnswerCommit::recover(request, &receipt.result);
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
        retain_plan_answer(connection, session_id, operation, encoded, &result, now)?;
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
    retain_plan_answer(connection, session_id, operation, encoded, &result, now)?;
    Ok(result)
}

fn retain_plan_answer(
    connection: &Connection,
    session_id: &str,
    operation: &str,
    encoded: String,
    result: &crate::plan::PlanQuestionAnswerCommit,
    now: i64,
) -> std::result::Result<(), crate::plan::PlanQuestionAnswerError> {
    let receipt = PlanAnswer {
        request: encoded,
        result: serde_json::to_string(result)?,
    };
    connection.execute(
        "INSERT INTO session_event (session_id, item_id, kind, occurred_at_ms, details)
         VALUES (?1, ?2, 'plan_question_answered', ?3, ?4)",
        params![session_id, operation, now, serde_json::to_string(&receipt)?],
    )?;
    Ok(())
}

/// Read the current or historical records, optionally constrained to one local exchange.
pub(crate) fn records(
    connection: &Connection,
    session_id: &str,
    exchange: Option<&str>,
    cutoff: i64,
) -> Result<Vec<QuestionRecord>> {
    let mut statement = connection.prepare_cached(&format!(
        "SELECT item_id FROM session_event WHERE session_id = ?1 AND event_id <= ?2
           AND kind IN ({KINDS}) AND kind = 'question_opened'
           AND json_type(details, '$.elicitation') IS NULL
           AND (?3 IS NULL OR exchange_id = ?3) ORDER BY event_id"
    ))?;
    statement
        .query_map(params![session_id, cutoff, exchange], |row| {
            row.get::<_, String>(0)
        })?
        .map(|id| {
            record(connection, session_id, &QuestionId::try_from(id?)?, cutoff)?
                .context("listed question lost its opening")
        })
        .collect()
}

/// Load a question with its revision and discussion history inside the supplied snapshot.
pub(crate) fn record(
    connection: &Connection,
    session_id: &str,
    id: &QuestionId,
    cutoff: i64,
) -> Result<Option<QuestionRecord>> {
    let Some(current) = get(connection, session_id, id, cutoff)? else {
        return Ok(None);
    };
    let mut previous = Vec::new();
    if current.content.revision > 1 {
        previous.push(current.opening.content);
        let mut statement = connection.prepare_cached(&format!(
            "SELECT details FROM session_event WHERE session_id = ?1 AND item_id = ?2
             AND kind IN ({KINDS}) AND kind = 'question_revised' AND event_id <= ?3 ORDER BY event_id",
        ))?;
        for row in statement.query_map(params![session_id, id.as_str(), cutoff], |row| {
            row.get::<_, String>(0)
        })? {
            let revision: QuestionContent = serde_json::from_str(&row?)?;
            if revision.revision < current.content.revision {
                previous.push(revision);
            }
        }
    }
    let mut discussion = connection.prepare_cached(
        "SELECT details FROM session_event WHERE session_id = ?1 AND item_id = ?2
         AND kind = 'question_message' AND event_id <= ?3 ORDER BY event_id",
    )?;
    let discussion = discussion
        .query_map(params![session_id, id.as_str(), cutoff], |row| {
            row.get::<_, String>(0)
        })?
        .map(|row| Ok(serde_json::from_str::<QuestionMessage>(&row?)?))
        .collect::<Result<_>>()?;
    Ok(Some(QuestionRecord {
        id: current.id,
        exchange_id: current.exchange_id,
        task_id: current.opening.task_id,
        phase: current.opening.phase,
        requirement: current.opening.requirement,
        delivery: current.opening.delivery,
        content: current.content,
        previous,
        resolution: current.resolution,
        discussion,
    }))
}

/// Record an appended discussion message under its original question owner.
pub(crate) fn discuss(
    connection: &Connection,
    session_id: &str,
    question: &QuestionRecord,
    message: &QuestionMessage,
    occurred_at_ms: i64,
) -> Result<()> {
    require_transaction(connection)?;
    append(
        connection,
        session_id,
        &question.exchange_id,
        &question.id,
        "question_message",
        occurred_at_ms,
        message,
    )?;
    save_display_message(
        connection,
        session_id,
        &question.id,
        message,
        occurred_at_ms,
    )?;
    Ok(())
}

/// Retain the originating workflow and the first revision of a question.
#[derive(Debug, Deserialize, Serialize)]
pub(crate) struct Opening {
    pub(crate) task_id: Option<String>,
    pub(crate) phase: Option<TaskPhase>,
    pub(crate) requirement: QuestionRequirement,
    pub(crate) delivery: QuestionDelivery,
    pub(crate) content: QuestionContent,
}

/// Read the question's current wording and resolution at one historical position.
#[derive(Debug)]
pub(super) struct CurrentQuestion {
    pub(super) id: QuestionId,
    pub(super) opening: Opening,
    pub(super) exchange_id: String,
    pub(super) opening_event_id: i64,
    pub(super) latest_event_id: i64,
    pub(super) content: QuestionContent,
    pub(super) resolution: QuestionResolution,
}

/// Commit one validated decision in a transactional answer batch.
pub(crate) struct Decision<'answer> {
    pub(crate) question_id: &'answer QuestionId,
    pub(crate) revision: u64,
    pub(crate) resolution: &'answer QuestionResolution,
}

/// Tell the caller whether to create delivery work in the same write transaction.
#[derive(Debug, Eq, PartialEq)]
pub(crate) enum BatchAdmission {
    Written(Vec<i64>),
    Replayed(Vec<i64>),
}

#[derive(Debug, Deserialize, Serialize)]
struct Resolution {
    batch_id: Option<String>,
    revision: u64,
    outcome: QuestionResolution,
}

/// Introduce a question under its exact owning session and exchange.
pub(crate) fn open(
    connection: &Connection,
    session_id: &str,
    exchange_id: &str,
    id: &QuestionId,
    opening: &Opening,
    occurred_at_ms: i64,
) -> Result<i64> {
    require_transaction(connection)?;
    ensure!(
        opening.content.revision == 1,
        "question must open at revision 1"
    );
    if let Some(previous) = get(connection, session_id, id, i64::MAX)? {
        ensure!(
            previous.exchange_id == exchange_id
                && serde_json::to_string(&previous.opening)? == serde_json::to_string(opening)?,
            "question opening conflicts with its original evidence"
        );
        return Ok(previous.opening_event_id);
    }
    let event_id = append(
        connection,
        session_id,
        exchange_id,
        id,
        "question_opened",
        occurred_at_ms,
        opening,
    )?;
    save_display_opening(
        connection,
        session_id,
        exchange_id,
        id,
        opening,
        event_id,
        occurred_at_ms,
    )?;
    Ok(event_id)
}

/// Retain the authenticated call even if its native tool opening arrives later.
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

    require_transaction(connection)?;
    let scope = call.scope();
    ensure!(
        scope.owner().session_id().as_str() == session && scope.exchange_id.as_str() == exchange,
        "question tool changed its original exchange"
    );
    ensure!(
        opening.content.revision == 1,
        "question must open at revision 1"
    );
    let mut details = serde_json::to_value(opening)?;
    details["tool_item_id"] = call
        .item_id()
        .context("question has no original tool item")?
        .as_str()
        .into();
    let event_id = connection.query_row(
        "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms, details)
         SELECT session_id, exchange_id, turn_id, ?4, 'question_opened', ?5, ?6 FROM session_event
         WHERE session_id = ?1 AND exchange_id = ?2 AND turn_id = ?3 AND kind = 'turn_requested'
         RETURNING event_id",
        params![session, exchange, scope.turn_id.as_str(), id.as_str(), now, serde_json::to_string(&details)?],
        |row| row.get(0),
    ).context("question tool has no admitted original turn")?;
    save_display_opening(connection, session, exchange, id, opening, event_id, now)?;
    Ok(())
}

/// Link a question batch when the original native item was admitted before its callback.
pub(crate) fn position_for_opening_tool(
    connection: &Connection,
    session: &str,
    call: &crate::exchange::QuestionToolCall,
    now: i64,
) -> Result<()> {
    let scope = call.scope();
    let turn = super::turn::TurnOwner {
        session_id: session,
        exchange_id: scope.exchange_id.as_str(),
        turn_id: scope.turn_id.as_str(),
    };
    let item = call
        .item_id()
        .context("question has no original tool item")?
        .as_str();
    let source = connection.query_row(
        "SELECT event_id FROM session_event WHERE session_id = ?1 AND exchange_id = ?2 AND turn_id = ?3
         AND json_extract(details, '$.native_item_id') = ?4
         AND kind IN ('message_opened', 'commentary_opened', 'tool_opened') AND kind = 'tool_opened'",
        params![turn.session_id, turn.exchange_id, turn.turn_id, item],
        |row| row.get(0),
    ).optional()?;
    if let Some(source) = source {
        position_for_tool(connection, turn, item, source, now)?;
    }
    Ok(())
}

/// Fix a question's display beside its exact native item once both introductions are retained.
pub(super) fn position_for_tool(
    connection: &Connection,
    turn: super::turn::TurnOwner<'_>,
    native_item: &str,
    source: i64,
    now: i64,
) -> Result<()> {
    require_transaction(connection)?;
    let mut insert = connection.prepare_cached(
        "INSERT INTO session_event
           (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms, details,
            source_event_id, source_relative_position)
         SELECT question.session_id, question.exchange_id, question.turn_id, question.item_id,
                'question_positioned', ?5, json_object('source_event_id', ?6), ?6, 1
         FROM session_event AS question WHERE question.session_id = ?1 AND question.exchange_id = ?2
           AND question.turn_id = ?3 AND question.kind = 'question_opened'
           AND json_extract(question.details, '$.tool_item_id') = ?4
           AND NOT EXISTS (SELECT 1 FROM session_event AS positioned
             WHERE positioned.session_id = question.session_id AND positioned.item_id = question.item_id
               AND positioned.kind = 'question_positioned')
         ORDER BY question.event_id RETURNING item_id",
    )?;
    let positioned = insert
        .query_map(
            params![
                turn.session_id,
                turn.exchange_id,
                turn.turn_id,
                native_item,
                now,
                source
            ],
            |row| row.get::<_, String>(0),
        )?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    if !positioned.is_empty() {
        let tool_id = connection
            .query_row(
                "SELECT id FROM tool_call WHERE exchange_id = ?1 AND turn_id = ?2 AND item_id = ?3",
                params![
                    row_id(turn.exchange_id)?,
                    row_id(turn.turn_id)?,
                    native_item
                ],
                |row| row.get(0),
            )
            .context("positioned question has no display tool")?;
        for id in positioned {
            display::position_for_tool(
                connection,
                turn.session_id,
                &QuestionId::try_from(id)?,
                tool_id,
            )?;
        }
    }
    Ok(())
}

/// Advance a pending question from the captured content revision.
pub(crate) fn revise(
    connection: &Connection,
    session_id: &str,
    id: &QuestionId,
    content: &QuestionContent,
    occurred_at_ms: i64,
) -> Result<i64> {
    require_transaction(connection)?;
    let current = get(connection, session_id, id, i64::MAX)?.context("question is unavailable")?;
    ensure!(
        matches!(current.resolution, QuestionResolution::Pending),
        "resolved questions cannot be revised"
    );
    ensure!(
        current.content.revision.checked_add(1) == Some(content.revision),
        "question content revision changed"
    );
    let event_id = append(
        connection,
        session_id,
        &current.exchange_id,
        id,
        "question_revised",
        occurred_at_ms,
        content,
    )?;
    display::revise(connection, session_id, id, content)?;
    Ok(event_id)
}

/// Validate every answer before writing any answer and replay exact operation IDs.
///
/// The caller validates decision content using the question domain rules, commits
/// pending delivery with newly written answers, and rolls back on error.
pub(crate) fn answers(
    connection: &Connection,
    session_id: &str,
    batch_id: &str,
    decisions: &[Decision<'_>],
    occurred_at_ms: i64,
) -> Result<BatchAdmission> {
    require_transaction(connection)?;
    ensure!(
        !batch_id.trim().is_empty() && !decisions.is_empty(),
        "answer batch requires identity and decisions"
    );
    let mut seen = BTreeSet::new();
    let mut prepared = Vec::with_capacity(decisions.len());
    for decision in decisions {
        ensure!(
            seen.insert(decision.question_id.as_str()),
            "answer batch contains a duplicate question"
        );
        ensure!(
            matches!(
                decision.resolution,
                QuestionResolution::Answered { .. } | QuestionResolution::Dismissed
            ),
            "answer batch contains a nondecision resolution"
        );
        prepared.push(serde_json::to_string(&Resolution {
            batch_id: Some(batch_id.to_owned()),
            revision: decision.revision,
            outcome: decision.resolution.clone(),
        })?);
    }
    let mut replay = connection.prepare_cached(
        "SELECT event_id, item_id, details FROM session_event
         WHERE session_id = ?1 AND kind = 'question_answered' AND json_extract(details, '$.batch_id') = ?2
         ORDER BY event_id",
    )?;
    let prior: Vec<(i64, String, String)> = replay
        .query_map(params![session_id, batch_id], |row| {
            Ok((row.get(0)?, row.get(1)?, row.get(2)?))
        })?
        .collect::<rusqlite::Result<_>>()?;
    if !prior.is_empty() {
        ensure!(
            prior.len() == decisions.len()
                && prior
                    .iter()
                    .zip(decisions.iter().zip(&prepared))
                    .all(|((_, id, details), (decision, prepared))| id
                        == decision.question_id.as_str()
                        && details == prepared),
            "answer batch {batch_id} was already used for different decisions"
        );
        return Ok(BatchAdmission::Replayed(
            prior.into_iter().map(|(event_id, _, _)| event_id).collect(),
        ));
    }

    let mut owners = Vec::with_capacity(decisions.len());
    for decision in decisions {
        let current = get(connection, session_id, decision.question_id, i64::MAX)?
            .context("question is unavailable")?;
        ensure!(
            current.content.revision == decision.revision,
            "question content revision changed"
        );
        ensure!(
            matches!(current.resolution, QuestionResolution::Pending),
            "question is already resolved"
        );
        ensure!(
            current.opening.requirement == QuestionRequirement::Optional
                || !matches!(decision.resolution, QuestionResolution::Dismissed),
            "required question cannot be dismissed"
        );
        owners.push(current);
    }
    let mut events = Vec::with_capacity(decisions.len());
    for ((decision, details), current) in decisions.iter().zip(prepared).zip(owners) {
        events.push(insert(
            connection,
            session_id,
            &current.exchange_id,
            decision.question_id,
            "question_answered",
            occurred_at_ms,
            &details,
        )?);
        if interaction::visible(connection, session_id, decision.question_id, i64::MAX)?.is_none() {
            save_display_resolution(
                connection,
                session_id,
                &current,
                decision.resolution,
                occurred_at_ms,
            )?;
        }
    }
    Ok(BatchAdmission::Written(events))
}

/// Record withdrawal or retirement of a question at its current revision.
pub(crate) fn withdraw(
    connection: &Connection,
    session_id: &str,
    id: &QuestionId,
    revision: u64,
    outcome: QuestionResolution,
    occurred_at_ms: i64,
) -> Result<i64> {
    require_transaction(connection)?;
    ensure!(
        matches!(
            outcome,
            QuestionResolution::Withdrawn { .. } | QuestionResolution::Retired { .. }
        ),
        "question withdrawal requires a terminal reason"
    );
    let current = get(connection, session_id, id, i64::MAX)?.context("question is unavailable")?;
    ensure!(
        current.content.revision == revision
            && matches!(current.resolution, QuestionResolution::Pending),
        "question state changed"
    );
    let is_interaction = interaction::visible(connection, session_id, id, i64::MAX)?.is_some();
    if is_interaction {
        interaction::retire_display(connection, session_id, &current, &outcome)?;
    } else {
        save_display_resolution(connection, session_id, &current, &outcome, occurred_at_ms)?;
    }
    append(
        connection,
        session_id,
        &current.exchange_id,
        id,
        "question_withdrawn",
        occurred_at_ms,
        &Resolution {
            batch_id: None,
            revision,
            outcome,
        },
    )
}

/// Seek a question's opening, wording, and latest lifecycle at an inclusive cutoff.
pub(super) fn get(
    connection: &Connection,
    session_id: &str,
    id: &QuestionId,
    cutoff: i64,
) -> Result<Option<CurrentQuestion>> {
    let mut lookup = connection.prepare_cached(&format!(
        "SELECT event_id, exchange_id, kind, details FROM session_event
         WHERE session_id = ?1 AND item_id = ?2 AND event_id <= ?3
             AND kind IN ({KINDS}) AND (kind = ?4 OR ?4 IS NULL)
         ORDER BY event_id DESC LIMIT 1"
    ))?;
    let mut read = |kind: Option<&str>| {
        lookup
            .query_row(params![session_id, id.as_str(), cutoff, kind], |row| {
                Ok((
                    row.get::<_, i64>(0)?,
                    read_id(row, 1)?,
                    row.get::<_, String>(2)?,
                    row.get::<_, String>(3)?,
                ))
            })
            .optional()
    };
    let Some((opening_event_id, exchange_id, _, details)) = read(Some("question_opened"))? else {
        return Ok(None);
    };
    let opening: Opening = serde_json::from_str(&details)?;
    let (latest_event_id, _, lifecycle, details) =
        read(None)?.context("question lost its lifecycle")?;
    let content = if let Some((_, _, _, revision)) = read(Some("question_revised"))? {
        serde_json::from_str(&revision)?
    } else {
        opening.content.clone()
    };
    let resolution = match lifecycle.as_str() {
        "question_opened" | "question_revised" => QuestionResolution::Pending,
        "question_answered" | "question_withdrawn" => {
            let resolution: Resolution = serde_json::from_str(&details)?;
            ensure!(
                resolution.revision == content.revision,
                "question resolution names a different revision"
            );
            resolution.outcome
        }
        _ => anyhow::bail!("unexpected question lifecycle {lifecycle}"),
    };
    Ok(Some(CurrentQuestion {
        id: id.clone(),
        opening,
        exchange_id,
        opening_event_id,
        latest_event_id,
        content,
        resolution,
    }))
}

/// Recover pending local questions from the latest close and later lifecycle events.
pub(super) fn recover(
    connection: &Connection,
    session_id: &str,
    close: Option<&LocalClose>,
) -> Result<Vec<CurrentQuestion>> {
    let mut ids = BTreeSet::new();
    if let Some(close) = close {
        ids.extend(close.details.pending_question_ids.iter().cloned());
    }
    let mut statement = connection.prepare_cached(&format!(
        "SELECT item_id FROM session_event WHERE session_id = ?1 AND event_id > ?2 AND kind IN ({KINDS})"
    ))?;
    for id in statement.query_map(
        params![session_id, close.map_or(0, |close| close.event_id)],
        |row| row.get(0),
    )? {
        ids.insert(id?);
    }
    let mut pending = Vec::new();
    for id in ids {
        let id = QuestionId::try_from(id)?;
        let question = get(connection, session_id, &id, i64::MAX)?
            .context("carried question lost its opening")?;
        if matches!(question.resolution, QuestionResolution::Pending) {
            pending.push(question);
        }
    }
    pending.sort_unstable_by_key(|question| question.opening_event_id);
    Ok(pending)
}

/// Read required unanswered questions across the last local close and its later changes.
pub(crate) fn required_pending(connection: &Connection, session_id: &str) -> Result<bool> {
    let close = super::exchange::latest_local_close(connection, session_id)?;
    Ok(recover(connection, session_id, close.as_ref())?
        .iter()
        .any(|question| question.opening.requirement == QuestionRequirement::Required))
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
    connection.execute(
        "INSERT INTO session_event (session_id, exchange_id, item_id, kind, occurred_at_ms, details)
         VALUES (?1, COALESCE(
                      (SELECT id FROM exchange
                       WHERE session_id = ?1 AND opening_input_id = ?2 AND retracted_at_ms IS NULL
                       ORDER BY id DESC LIMIT 1),
                      (SELECT exchange_id FROM session_event
                       WHERE session_id = ?1 AND item_id = ?2 AND kind = 'steering_requested'
                       ORDER BY event_id DESC LIMIT 1)
                  ),
                 ?2, 'status_question_linked', ?3, ?4)
         ON CONFLICT DO NOTHING",
        params![session_id, link.input_id, occurred_at_ms, serde_json::to_string(link)?],
    )?;
    Ok(())
}

/// List local links from the active worktree diff in submission order.
pub(in crate::storage) fn status_links(
    connection: &Connection,
    session_id: &str,
    scope: &Scope,
) -> Result<Vec<Link>> {
    let mut statement = connection.prepare_cached(
        "SELECT details FROM session_event WHERE session_id = ?1 AND kind = 'status_question_linked'
             AND json_extract(details, '$.scope.workspace') = ?2 AND json_extract(details, '$.scope.base') = ?3
         ORDER BY event_id",
    )?;
    let mut rows = statement.query(params![session_id, scope.workspace, scope.base])?;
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
    event_id: i64,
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
            position: SourcePosition::at(event_id),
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
    )
}

fn save_display_resolution(
    connection: &Connection,
    session_id: &str,
    current: &CurrentQuestion,
    resolution: &QuestionResolution,
    occurred_at_ms: i64,
) -> Result<()> {
    let resolution = match resolution {
        QuestionResolution::Pending => anyhow::bail!("question resolution is still pending"),
        QuestionResolution::Answered { answer, message_id } => {
            let key = display::stored_id(session_id, &current.id);
            let message_exists = connection.query_row(
                "SELECT EXISTS(SELECT 1 FROM question_message WHERE question_id = ?1 AND id = ?2)",
                params![key, message_id],
                |row| row.get::<_, bool>(0),
            )?;
            if !message_exists {
                save_display_message(
                    connection,
                    session_id,
                    &current.id,
                    &QuestionMessage {
                        id: message_id.clone(),
                        kind: QuestionMessageKind::Answer,
                        text: answer_text(&current.content, answer)?,
                        reply_to: None,
                    },
                    occurred_at_ms,
                )?;
            }
            display::Resolution::Answered {
                source: display::ResolutionSource::User,
                selected_option_id: match answer {
                    QuestionAnswer::Selected { option_id, .. } => Some(option_id.clone()),
                    QuestionAnswer::Other { .. } => None,
                },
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
        &current.id,
        current.content.revision,
        &resolution,
    )
}

fn append(
    connection: &Connection,
    session_id: &str,
    exchange_id: &str,
    id: &QuestionId,
    kind: &str,
    occurred_at_ms: i64,
    details: &impl Serialize,
) -> Result<i64> {
    insert(
        connection,
        session_id,
        exchange_id,
        id,
        kind,
        occurred_at_ms,
        &serde_json::to_string(details)?,
    )
}

fn insert(
    connection: &Connection,
    session_id: &str,
    exchange_id: &str,
    id: &QuestionId,
    kind: &str,
    occurred_at_ms: i64,
    details: &str,
) -> Result<i64> {
    Ok(connection.query_row(
        "INSERT INTO session_event (session_id, exchange_id, item_id, kind, occurred_at_ms, details)
         SELECT session_id, id, ?3, ?4, ?5, ?6 FROM exchange WHERE id = ?2 AND session_id = ?1
         RETURNING event_id",
        params![session_id, exchange_id, id.as_str(), kind, occurred_at_ms, details],
        |row| row.get(0),
    )?)
}

#[cfg(test)]
mod tests {
    use crate::{
        exchange::{ExchangeOutcome, ExchangeState},
        question::QuestionAnswer,
    };

    use super::super::{
        admission::{ExchangeAdmission, allocate_exchange},
        exchange::{self, ExchangeOwner, Opening as ExchangeOpening, OpeningInput, PendingWork},
    };
    use super::*;

    #[test]
    fn task_retirement_advances_question_revision_and_releases_required_gate() -> Result<()> {
        let mut connection = Connection::open_in_memory()?;
        super::super::schema::initialize_current(&mut connection)?;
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
        assert!(required_pending(&transaction, "source")?);
        crate::question::retire_event_task(&transaction, "source", "task", 3)?;
        assert!(!required_pending(&transaction, "source")?);
        let retired =
            record(&transaction, "source", &id, i64::MAX)?.context("missing retired question")?;
        assert_eq!(retired.delivery, QuestionDelivery::ToolResult);
        assert!(matches!(
            retired.resolution,
            QuestionResolution::Retired { .. }
        ));
        assert_eq!(transaction.query_row(
            "SELECT count(*) FROM session_event WHERE session_id = 'source' AND kind = 'question_commit'",
            [], |row| row.get::<_, i64>(0),
        )?, 1);
        transaction.commit()?;
        Ok(())
    }

    #[test]
    fn answers_are_atomic_replayable_and_remove_carried_questions() -> Result<()> {
        let mut connection = Connection::open_in_memory()?;
        super::super::schema::initialize_current(&mut connection)?;
        let transaction = connection.transaction()?;
        let exchange = fixture_exchange(&transaction)?;
        let owner = ExchangeOwner {
            session_id: "source",
            exchange_id: exchange.as_str(),
        };
        let first = QuestionId::try_from("first".to_owned())?;
        let second = QuestionId::try_from("second".to_owned())?;
        let opening = Opening {
            task_id: None,
            phase: None,
            requirement: QuestionRequirement::Optional,
            delivery: QuestionDelivery::Message,
            content: QuestionContent {
                revision: 1,
                header: "Scope".to_owned(),
                question: "Which part?".to_owned(),
                options: vec![],
            },
        };
        open(
            &transaction,
            "source",
            exchange.as_str(),
            &first,
            &opening,
            2,
        )?;
        open(
            &transaction,
            "source",
            exchange.as_str(),
            &second,
            &opening,
            2,
        )?;
        let revision = QuestionContent {
            revision: 2,
            question: "Which files?".to_owned(),
            ..opening.content.clone()
        };
        revise(&transaction, "source", &second, &revision, 3)?;
        owner.close(
            &transaction,
            4,
            ExchangeOutcome::Complete,
            None,
            PendingWork {
                pending_question_ids: vec![first.as_str().to_owned(), second.as_str().to_owned()],
                ..PendingWork::default()
            },
        )?;
        let boundary =
            exchange::latest_local_close(&transaction, "source")?.context("missing close")?;
        let answer = QuestionResolution::Answered {
            answer: QuestionAnswer::Other {
                text: "The current file".to_owned(),
            },
            message_id: "answer".to_owned(),
        };
        let mut decisions = [
            Decision {
                question_id: &first,
                revision: 1,
                resolution: &answer,
            },
            Decision {
                question_id: &second,
                revision: 1,
                resolution: &QuestionResolution::Dismissed,
            },
        ];
        assert!(answers(&transaction, "source", "decision", &decisions, 5).is_err());
        assert_eq!(recover(&transaction, "source", Some(&boundary))?.len(), 2);
        decisions[1].revision = 2;
        let BatchAdmission::Written(events) =
            answers(&transaction, "source", "decision", &decisions, 6)?
        else {
            panic!("first valid attempt should write answers");
        };
        assert_eq!(
            answers(&transaction, "source", "decision", &decisions, 7)?,
            BatchAdmission::Replayed(events)
        );
        assert!(recover(&transaction, "source", Some(&boundary))?.is_empty());
        let historical =
            get(&transaction, "source", &second, boundary.event_id)?.context("missing question")?;
        assert!(matches!(historical.resolution, QuestionResolution::Pending));
        assert_eq!(historical.content.revision, 2);
        Ok(())
    }

    #[test]
    fn interaction_questions_persist_timeout_and_skipped_answers_with_their_set() -> Result<()> {
        use crate::plan::{PlanElicitation, PlanQuestion, PlanQuestionOption, PlanQuestionSet};

        let mut connection = Connection::open_in_memory()?;
        super::super::schema::initialize_current(&mut connection)?;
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
    fn status_links_bind_to_admitted_input_without_a_prompt_queue() -> Result<()> {
        let mut connection = Connection::open_in_memory()?;
        super::super::schema::initialize_current(&mut connection)?;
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
        let mut lookup = transaction.prepare(
            "SELECT exchange_id FROM session_event WHERE kind = 'status_question_linked' ORDER BY event_id",
        )?;
        let owners = lookup
            .query_map([], |row| row.get::<_, Option<i64>>(0))?
            .collect::<rusqlite::Result<Vec<_>>>()?;
        assert_eq!(owners, [Some(row_id(exchange.as_str())?), None]);
        let scope = serde_json::from_value(
            serde_json::json!({ "workspace": "/workspace", "base": "HEAD" }),
        )?;
        assert_eq!(status_links(&transaction, "source", &scope)?.len(), 2);
        Ok(())
    }

    fn fixture_exchange(
        transaction: &rusqlite::Transaction<'_>,
    ) -> Result<forge_provider_api::ExchangeId> {
        transaction.execute(
            "INSERT INTO session (id, workspace_path, name, session_type, provider,
                                  settings, deleted, created_at_ms, updated_at_ms)
             VALUES ('source', '/workspace', 'Source', 0, 'codex', '{}', 0, 1, 1)",
            [],
        )?;
        allocate_exchange(
            transaction,
            ExchangeAdmission {
                session_id: "source",
                opened_at_ms: 1,
                opening: &ExchangeOpening {
                    ordinal: 1,
                    state: ExchangeState::Running,
                    prompt_id: None,
                    approval_mode: None,
                    access_label: None,
                    input: OpeningInput::UserText,
                },
                text: None,
                input_id: None,
                question_id: None,
                assigning_exchange_id: None,
            },
        )
    }
}
