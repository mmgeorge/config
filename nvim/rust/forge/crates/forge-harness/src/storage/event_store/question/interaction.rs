use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};
use serde::{Deserialize, Serialize};

use crate::{
    plan::{PlanElicitation, PlanLifecycleKind, PlanLifecycleRecord, PlanQuestionResponse},
    question::{
        QuestionAnswer, QuestionContent, QuestionDelivery, QuestionId, QuestionMessageKind,
        QuestionOption, QuestionRequirement, QuestionResolution,
    },
    storage::SqliteStore,
    task::Task,
};

use super::super::{admission::row_id, exchange, transcript::SourcePosition};
use super::{
    CurrentQuestion, Decision, KINDS, Opening, answers, append, display, get, require_transaction,
    withdraw,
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
            if previous.question_set.id != elicitation.question_set.id {
                display::remove_set(
                    connection,
                    session,
                    row_id(exchange_id)?,
                    &previous.question_set.id,
                )?;
            }
            save_display(
                connection,
                session,
                exchange_id,
                elicitation,
                revision,
                current.opening_event_id,
                now,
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
    let opening_event = append(
        connection,
        session,
        exchange_id,
        &id,
        "question_opened",
        now,
        &opening,
    )?;
    save_display(
        connection,
        session,
        exchange_id,
        elicitation,
        1,
        opening_event,
        now,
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

fn save_display(
    connection: &Connection,
    session: &str,
    exchange: &str,
    elicitation: &PlanElicitation,
    revision: u64,
    opening_event: i64,
    observed_at: i64,
) -> Result<()> {
    // The workflow owns answers and can rebuild an uncommitted presentation on revision.
    let exchange = row_id(exchange)?;
    let set_id = &elicitation.question_set.id;
    let introduced_at = connection.query_row(
        "SELECT occurred_at_ms FROM session_event WHERE event_id = ?1",
        [opening_event],
        |row| row.get(0),
    )?;
    let mut previous_answers = std::collections::HashMap::new();
    for question in display::set(connection, session, exchange, set_id)? {
        if let display::Resolution::Answered {
            answer_message_id, ..
        } = &question.resolution
        {
            let details = display::details(connection, &question)?;
            let message = details
                .messages
                .into_iter()
                .find(|message| &message.id == answer_message_id)
                .context("saved plan question has no linked answer")?;
            previous_answers.insert(question.id.as_str().to_owned(), message);
        }
    }
    display::remove_set(connection, session, exchange, set_id)?;
    for (ordinal, question) in elicitation.question_set.questions.iter().enumerate() {
        let id = display::interaction_id(opening_event, &question.id)?;
        let content = QuestionContent {
            revision,
            header: question.header.clone(),
            question: question.question.clone(),
            options: question
                .options
                .iter()
                .enumerate()
                .map(|(ordinal, option)| QuestionOption {
                    id: ordinal.to_string(),
                    label: option.label.clone(),
                    description: option.description.clone(),
                    recommended: option.recommended,
                })
                .collect(),
        };
        display::open(
            connection,
            display::QuestionOpening {
                session_id: session,
                exchange_id: exchange,
                id: &id,
                question_set_id: set_id,
                ordinal,
                display_at_ms: introduced_at,
                position: SourcePosition::at(opening_event),
                requirement: QuestionRequirement::Required,
                allow_freeform: question.allow_freeform,
                content: &content,
            },
        )?;
        if let Some(answer) = elicitation
            .answer
            .iter()
            .find(|answer| answer.question_id == question.id)
        {
            let resolution = match &answer.response {
                PlanQuestionResponse::Skipped => display::Resolution::Skipped(answer.source),
                response => save_display_answer(
                    connection,
                    session,
                    &id,
                    &content,
                    response,
                    answer.source,
                    observed_at,
                    previous_answers.get(&question.id),
                )?,
            };
            display::resolve(connection, session, &id, revision, &resolution)?;
        }
    }
    Ok(())
}

fn save_display_answer(
    connection: &Connection,
    session: &str,
    id: &QuestionId,
    content: &QuestionContent,
    response: &PlanQuestionResponse,
    source: display::ResolutionSource,
    observed_at: i64,
    previous: Option<&display::SavedQuestionMessage>,
) -> Result<display::Resolution> {
    let answer = match response {
        PlanQuestionResponse::Selected { option, feedback } => {
            let selected = content
                .options
                .iter()
                .find(|choice| &choice.label == option)
                .context("saved plan answer selects a missing option")?;
            QuestionAnswer::Selected {
                option_id: selected.id.clone(),
                feedback: feedback.clone(),
            }
        }
        PlanQuestionResponse::Other { text } => QuestionAnswer::Other { text: text.clone() },
        PlanQuestionResponse::Skipped => anyhow::bail!("skipped question has no answer text"),
    };
    let text = crate::question::answer_text(content, &answer)?;
    let message_id = match previous {
        Some(previous) if previous.text.read(connection)? == text => {
            display::discuss(connection, session, id, previous)?;
            previous.id.clone()
        }
        _ => {
            let message_id = format!("answer:{}", content.revision);
            super::save_display_message(
                connection,
                session,
                id,
                &crate::question::QuestionMessage {
                    id: message_id.clone(),
                    kind: QuestionMessageKind::Answer,
                    text,
                    reply_to: None,
                },
                observed_at,
            )?;
            message_id
        }
    };
    let selected_option_id = match answer {
        QuestionAnswer::Selected { option_id, .. } => Some(option_id),
        QuestionAnswer::Other { .. } => None,
    };
    Ok(display::Resolution::Answered {
        source,
        selected_option_id,
        answer_message_id: message_id,
        opening_exchange_id: None,
    })
}

pub(super) fn retire_display(
    connection: &Connection,
    session: &str,
    current: &CurrentQuestion,
    outcome: &QuestionResolution,
) -> Result<()> {
    let elicitation = visible(connection, session, &current.id, i64::MAX)?
        .context("interaction display has no owning question set")?;
    let resolution = match outcome {
        QuestionResolution::Withdrawn { reason } => display::Resolution::Withdrawn(reason.clone()),
        QuestionResolution::Retired { reason } => display::Resolution::Retired(reason.clone()),
        _ => anyhow::bail!("interaction retirement requires a terminal reason"),
    };
    let exchange = row_id(&current.exchange_id)?;
    let set_id = &elicitation.question_set.id;
    retire_saved_set(
        connection,
        session,
        exchange,
        set_id,
        current.opening_event_id,
        &resolution,
    )
}

/// Publish an anchored planning workflow's question presentation with its lifecycle evidence.
pub(in crate::storage::event_store) fn plan_lifecycle_display(
    connection: &Connection,
    event: &PlanLifecycleRecord,
    event_id: i64,
) -> Result<()> {
    let Some(set) = &event.question else {
        return Ok(());
    };
    match event.kind {
        PlanLifecycleKind::QuestionAsked => {
            if let Some(anchor) = &event.anchor {
                save_display(
                    connection,
                    &event.session_id,
                    &anchor.exchange_id,
                    &PlanElicitation::new(set.clone()),
                    1,
                    event_id,
                    event.created_at_ms,
                )?;
            }
        }
        PlanLifecycleKind::QuestionWithdrawn => {
            if let Some((exchange, introduced)) =
                plan_question_opening(connection, &event.session_id, &event.plan_id, &set.id)?
            {
                let reason = event
                    .answer
                    .clone()
                    .unwrap_or_else(|| "No decision remains".to_owned());
                retire_saved_set(
                    connection,
                    &event.session_id,
                    exchange,
                    &set.id,
                    introduced,
                    &display::Resolution::Withdrawn(reason),
                )?;
            }
        }
        PlanLifecycleKind::QuestionAnswered
        | PlanLifecycleKind::Created
        | PlanLifecycleKind::ChangesRequested
        | PlanLifecycleKind::RevisionCreated
        | PlanLifecycleKind::Accepted
        | PlanLifecycleKind::Cancelled
        | PlanLifecycleKind::RevisionStopped => {}
    }
    Ok(())
}

/// Publish the exact confirmed plan answers on their original displayed question set.
pub(super) fn plan_answer_display(
    connection: &Connection,
    session: &str,
    plan_id: &str,
    elicitation: &PlanElicitation,
    now: i64,
) -> Result<()> {
    let set_id = &elicitation.question_set.id;
    let Some((exchange, introduced)) = plan_question_opening(connection, session, plan_id, set_id)?
    else {
        return Ok(());
    };
    let revision = display::set(connection, session, exchange, set_id)?
        .into_iter()
        .map(|question| question.revision)
        .max()
        .unwrap_or(0)
        .checked_add(1)
        .context("plan display revision exhausted")?;
    save_display(
        connection,
        session,
        &exchange.to_string(),
        elicitation,
        revision,
        introduced,
        now,
    )
}

fn plan_question_opening(
    connection: &Connection,
    session: &str,
    plan_id: &str,
    set_id: &str,
) -> Result<Option<(i64, i64)>> {
    Ok(connection
        .query_row(
            "SELECT exchange_id, event_id FROM session_event
         WHERE session_id = ?1 AND item_id = ?2 AND kind = 'plan_lifecycle'
           AND exchange_id IS NOT NULL AND json_extract(details, '$.kind') = 'question_asked'
           AND json_extract(details, '$.question.id') = ?3 ORDER BY event_id DESC LIMIT 1",
            params![session, plan_id, set_id],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )
        .optional()?)
}

fn retire_saved_set(
    connection: &Connection,
    session: &str,
    exchange: i64,
    set_id: &str,
    opening_event: i64,
    resolution: &display::Resolution,
) -> Result<()> {
    for question in display::set(connection, session, exchange, set_id)? {
        if question.resolution == display::Resolution::Pending {
            let id = display::interaction_id(opening_event, question.id.as_str())?;
            display::resolve(connection, session, &id, question.revision, resolution)?;
        }
    }
    Ok(())
}
