use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};
use serde::{Deserialize, Serialize};

use crate::{
    plan::PlanElicitation,
    question::{
        QuestionAnswer, QuestionContent, QuestionDelivery, QuestionId, QuestionOption,
        QuestionRequirement, QuestionResolution,
    },
    storage::SqliteStore,
    task::Task,
};

use super::super::exchange;
use super::{
    CurrentQuestion, Decision, KINDS, Opening, answers, append, get, require_transaction, withdraw,
};

#[derive(Deserialize, Serialize)]
struct Introduced {
    #[serde(flatten)]
    question: Opening,
    elicitation: PlanElicitation,
}

#[derive(Deserialize, Serialize)]
struct Revised {
    #[serde(flatten)]
    question: QuestionContent,
    elicitation: PlanElicitation,
}

impl SqliteStore {
    /// Read the active local interaction decision set without reading its exchange content.
    pub(in crate::storage) fn event_latest_interaction_elicitation(
        &self,
        session: &str,
    ) -> Result<Option<(String, PlanElicitation)>> {
        self.read_snapshot(|| {
            let close = exchange::latest_local_close(&self.connection, session)?;
            for pending in super::recover(&self.connection, session, close.as_ref())?
                .into_iter()
                .rev()
            {
                if let Some(elicitation) =
                    visible(&self.connection, session, &pending.id, i64::MAX)?
                {
                    return Ok(Some((pending.exchange_id, elicitation)));
                }
            }
            Ok(None)
        })
    }
}

/// Restore the addressed interaction gate, including answers that still await continuation.
pub(in crate::storage::event_store) fn active(
    connection: &Connection,
    session: &str,
    exchange: &str,
) -> Result<Option<(CurrentQuestion, PlanElicitation)>> {
    active_through(connection, session, exchange, i64::MAX)
}

/// Restore the addressed interaction gate visible at the inclusive history boundary.
pub(in crate::storage::event_store) fn active_through(
    connection: &Connection,
    session: &str,
    exchange: &str,
    cutoff: i64,
) -> Result<Option<(CurrentQuestion, PlanElicitation)>> {
    Ok(latest(connection, session, exchange, cutoff)?
        .filter(|(current, _)| matches!(current.resolution, QuestionResolution::Pending)))
}

fn latest(
    connection: &Connection,
    session: &str,
    exchange: &str,
    cutoff: i64,
) -> Result<Option<(CurrentQuestion, PlanElicitation)>> {
    let id: Option<String> = connection.query_row(
        &format!("SELECT item_id FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
         AND kind IN ({KINDS}) AND kind = 'question_opened' AND json_type(details, '$.elicitation') = 'object'
         AND event_id <= ?3
         ORDER BY event_id DESC LIMIT 1"),
        params![session, exchange, cutoff],
        |row| row.get(0),
    ).optional()?;
    let Some(id) = id else {
        return Ok(None);
    };
    let id = QuestionId::try_from(id)?;
    let current =
        get(connection, session, &id, cutoff)?.context("elicitation opening is missing")?;
    let elicitation =
        visible(connection, session, &id, cutoff)?.context("elicitation state is missing")?;
    Ok(Some((current, elicitation)))
}

/// Read the exact interaction question set as seen by a transcript or current-state reader.
pub(in crate::storage::event_store) fn visible(
    connection: &Connection,
    session: &str,
    id: &QuestionId,
    cutoff: i64,
) -> Result<Option<PlanElicitation>> {
    let details: Option<String> = connection
        .query_row(
            &format!(
                "SELECT json_extract(details, '$.elicitation') FROM session_event
         WHERE session_id = ?1 AND item_id = ?2 AND event_id <= ?3
           AND kind IN ({KINDS}) AND kind IN ('question_opened', 'question_revised')
           AND json_type(details, '$.elicitation') = 'object'
         ORDER BY event_id DESC LIMIT 1"
            ),
            params![session, id.as_str(), cutoff],
            |row| row.get(0),
        )
        .optional()?;
    details
        .as_deref()
        .map(serde_json::from_str)
        .transpose()
        .map_err(Into::into)
}

/// Open or update a required interaction gate while retaining its native question identity.
pub(in crate::storage) fn save(
    connection: &Connection,
    session: &str,
    exchange_id: &str,
    elicitation: &PlanElicitation,
    now: i64,
) -> Result<()> {
    require_transaction(connection)?;
    if let Some((current, previous)) = latest(connection, session, exchange_id, i64::MAX)? {
        if matches!(current.resolution, QuestionResolution::Pending) {
            if &previous == elicitation {
                return Ok(());
            }
            ensure!(
                elicitation.revision > previous.revision
                    || elicitation.revision == previous.revision
                        && elicitation.question_set == previous.question_set
                        && (elicitation.answer_revision > previous.answer_revision
                            || elicitation.answer_revision == previous.answer_revision
                                && elicitation.answer == previous.answer
                                && elicitation.answer_order == previous.answer_order),
                "interaction question revision changed before its update"
            );
            let revision = current
                .content
                .revision
                .checked_add(1)
                .context("interaction question revision exhausted")?;
            let record = Revised {
                question: gate_content(elicitation, revision)?,
                elicitation: elicitation.clone(),
            };
            append(
                connection,
                session,
                exchange_id,
                &current.id,
                "question_revised",
                now,
                &record,
            )?;
            return Ok(());
        }
        ensure!(
            elicitation.question_set.id != previous.question_set.id
                || elicitation.revision > previous.revision,
            "interaction question was already settled"
        );
    }
    let task: Option<String> = connection.query_row(
        "SELECT task FROM session WHERE id = ?1 AND deleted = 0",
        [session],
        |row| row.get(0),
    )?;
    let task: Option<Task> = task.as_deref().map(serde_json::from_str).transpose()?;
    let id = QuestionId::try_from(format!(
        "elicitation:{}:{}",
        exchange_id,
        uuid::Uuid::new_v4()
    ))?;
    let opening = Introduced {
        question: Opening {
            task_id: task.as_ref().map(|task| task.id.as_str().to_owned()),
            phase: task.as_ref().map(Task::phase),
            requirement: QuestionRequirement::Required,
            delivery: QuestionDelivery::Message,
            content: gate_content(elicitation, 1)?,
        },
        elicitation: elicitation.clone(),
    };
    append(
        connection,
        session,
        exchange_id,
        &id,
        "question_opened",
        now,
        &opening,
    )?;
    Ok(())
}

/// Withdraw a required interaction gate without authorizing provider continuation.
pub(in crate::storage) fn retire(
    connection: &Connection,
    session: &str,
    exchange_id: &str,
    reason: &str,
    now: i64,
) -> Result<()> {
    if let Some((current, _)) = active(connection, session, exchange_id)? {
        withdraw(
            connection,
            session,
            &current.id,
            current.content.revision,
            QuestionResolution::Withdrawn {
                reason: reason.to_owned(),
            },
            now,
        )?;
    }
    Ok(())
}

/// Release interaction gates owned by a workflow when its task is replaced.
pub(in crate::storage) fn retire_task(
    connection: &Connection,
    session: &str,
    task_id: &str,
    now: i64,
) -> Result<()> {
    let close = exchange::latest_local_close(connection, session)?;
    for question in super::recover(connection, session, close.as_ref())? {
        if question.opening.task_id.as_deref() == Some(task_id)
            && visible(connection, session, &question.id, i64::MAX)?.is_some()
        {
            withdraw(
                connection,
                session,
                &question.id,
                question.content.revision,
                QuestionResolution::Retired {
                    reason: "The owning task was cancelled, cleared, or replaced".to_owned(),
                },
                now,
            )?;
        }
    }
    Ok(())
}

/// Consume the answered gate in the transaction reserving the continuation's dispatch intent.
pub(in crate::storage) fn consume(
    connection: &Connection,
    session: &str,
    exchange_id: &str,
    now: i64,
) -> Result<bool> {
    let Some((current, elicitation)) = active(connection, session, exchange_id)? else {
        return Ok(false);
    };
    ensure!(
        !elicitation.has_pending_decisions(),
        "interaction still requires an answer"
    );
    let id = format!("{}:continuation", current.id.as_str());
    let resolution = QuestionResolution::Answered {
        answer: QuestionAnswer::Other {
            text: elicitation.feedback(),
        },
        message_id: id.clone(),
    };
    answers(
        connection,
        session,
        &id,
        &[Decision {
            question_id: &current.id,
            revision: current.content.revision,
            resolution: &resolution,
        }],
        now,
    )?;
    Ok(true)
}

fn gate_content(elicitation: &PlanElicitation, revision: u64) -> Result<QuestionContent> {
    let first = elicitation
        .question_set
        .questions
        .first()
        .context("interaction question set is empty")?;
    Ok(QuestionContent {
        revision,
        header: first.header.clone(),
        question: first.question.clone(),
        options: first
            .options
            .iter()
            .enumerate()
            .map(|(index, option)| QuestionOption {
                id: format!("{revision}:{index}"),
                label: option.label.clone(),
                description: option.description.clone(),
                recommended: option.recommended,
            })
            .collect(),
    })
}
