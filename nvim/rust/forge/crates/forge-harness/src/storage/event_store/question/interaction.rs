use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};

use crate::{
    plan::{
        PlanElicitation, PlanLifecycleKind, PlanLifecycleRecord, PlanQuestionAnswer,
        PlanQuestionResponse,
    },
    question::{
        QuestionAnswer, QuestionContent, QuestionId, QuestionMessageKind, QuestionOption,
        QuestionRequirement,
    },
    storage::SqliteStore,
};

use super::super::{admission::row_id, exchange::ExchangeOwner};
use super::{display, require_transaction};

impl SqliteStore {
    /// Read the latest active local interaction decision set.
    pub(in crate::storage) fn event_latest_interaction_elicitation(
        &self,
        session: &str,
    ) -> Result<Option<(String, PlanElicitation)>> {
        self.read_snapshot(|| {
            let row: Option<(i64, String)> = self
                .connection
                .query_row(
                    "SELECT id, question_elicitation_json FROM exchange
                 WHERE session_id = ?1 AND question_elicitation_json IS NOT NULL
                 ORDER BY id DESC LIMIT 1",
                    [session],
                    |row| Ok((row.get(0)?, row.get(1)?)),
                )
                .optional()?;
            row.map(|(id, encoded)| Ok((id.to_string(), serde_json::from_str(&encoded)?)))
                .transpose()
        })
    }
}

/// Read the addressed interaction gate, including answers awaiting continuation.
pub(in crate::storage::event_store) fn active(
    connection: &Connection,
    session: &str,
    exchange: &str,
) -> Result<Option<(i64, PlanElicitation)>> {
    let row: Option<(i64, String)> = connection
        .query_row(
            "SELECT opened_at_ms, question_elicitation_json FROM exchange
         WHERE session_id = ?1 AND id = ?2 AND question_elicitation_json IS NOT NULL",
            params![session, row_id(exchange)?],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )
        .optional()?;
    row.map(|(introduced, encoded)| Ok((introduced, serde_json::from_str(&encoded)?)))
        .transpose()
}

/// Save a validated interaction gate and its displayed question set.
pub(in crate::storage) fn save(
    connection: &Connection,
    session: &str,
    exchange_id: &str,
    elicitation: &PlanElicitation,
    now: i64,
) -> Result<()> {
    require_transaction(connection)?;
    let exchange = row_id(exchange_id)?;
    if let Some((_, previous)) = active(connection, session, exchange_id)? {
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
        if previous.question_set.id != elicitation.question_set.id {
            display::remove_set(connection, session, exchange, &previous.question_set.id)?;
        }
    }
    let (revision, introduced) = display_revision(
        connection,
        session,
        exchange,
        &elicitation.question_set.id,
        now,
    )?;
    let updated = connection.execute(
        "UPDATE exchange SET question_elicitation_json = ?3,
                question_elicitation_task_id = (SELECT json_extract(task, '$.id') FROM session WHERE id = ?1)
         WHERE session_id = ?1 AND id = ?2",
        params![session, exchange, serde_json::to_string(elicitation)?],
    )?;
    ensure!(updated == 1, "interaction question has no owning exchange");
    save_display(
        connection,
        ExchangeOwner {
            session_id: session,
            exchange_id,
        },
        elicitation,
        revision,
        introduced,
        now,
        None,
    )
}

/// Withdraw a required interaction gate while preserving already recorded decisions.
pub(in crate::storage) fn retire(
    connection: &Connection,
    session: &str,
    exchange_id: &str,
    reason: &str,
    _now: i64,
) -> Result<()> {
    require_transaction(connection)?;
    let exchange = row_id(exchange_id)?;
    if clear_gate(connection, session, exchange)? != 0 {
        display::retire_interaction_for_exchange(
            connection,
            exchange,
            &display::Resolution::Withdrawn(reason.to_owned()),
        )?;
    }
    Ok(())
}

/// Release interaction gates owned by the retired task.
pub(in crate::storage) fn retire_task(
    connection: &Connection,
    session: &str,
    task_id: &str,
    _now: i64,
) -> Result<std::collections::BTreeSet<String>> {
    require_transaction(connection)?;
    let mut statement = connection.prepare_cached(
        "UPDATE exchange SET question_elicitation_json = NULL, question_elicitation_task_id = NULL
         WHERE session_id = ?1 AND question_elicitation_task_id = ?2 AND question_elicitation_json IS NOT NULL
         RETURNING id",
    )?;
    let gates = statement
        .query_map(params![session, task_id], |row| row.get::<_, i64>(0))?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    let reason = display::Resolution::Retired(
        "The owning task was cancelled, cleared, or replaced".to_owned(),
    );
    for &exchange in &gates {
        display::retire_interaction_for_exchange(connection, exchange, &reason)?;
    }
    Ok(gates.into_iter().map(|id| id.to_string()).collect())
}

/// Consume the answered gate inside the continuation's admission transaction.
pub(in crate::storage) fn consume(
    connection: &Connection,
    session: &str,
    exchange_id: &str,
    _now: i64,
) -> Result<bool> {
    require_transaction(connection)?;
    let Some((_, elicitation)) = active(connection, session, exchange_id)? else {
        return Ok(false);
    };
    ensure!(
        !elicitation.has_pending_decisions(),
        "interaction still requires an answer"
    );
    clear_gate(connection, session, row_id(exchange_id)?)?;
    Ok(true)
}

fn clear_gate(connection: &Connection, session: &str, exchange: i64) -> Result<usize> {
    Ok(connection.execute(
        "UPDATE exchange SET question_elicitation_json = NULL, question_elicitation_task_id = NULL
         WHERE session_id = ?1 AND id = ?2 AND question_elicitation_json IS NOT NULL",
        params![session, exchange],
    )?)
}

fn display_revision(
    connection: &Connection,
    session: &str,
    exchange: i64,
    set_id: &str,
    now: i64,
) -> Result<(u64, i64)> {
    let previous = display::set(connection, session, exchange, set_id)?;
    let revision = previous
        .iter()
        .map(|question| question.revision)
        .max()
        .unwrap_or(0)
        .checked_add(1)
        .context("question display revision exhausted")?;
    let introduced = previous
        .first()
        .map_or(now, |question| question.display_at_ms);
    Ok((revision, introduced))
}

fn save_display(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    elicitation: &PlanElicitation,
    revision: u64,
    introduced_at: i64,
    observed_at: i64,
    plan_id: Option<&str>,
) -> Result<()> {
    // The workflow owns answers and can rebuild an uncommitted presentation on revision.
    let session = owner.session_id;
    let exchange = row_id(owner.exchange_id)?;
    let set_id = &elicitation.question_set.id;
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
        let id = display::interaction_id(exchange, set_id, &question.id)?;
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
                requirement: QuestionRequirement::Required,
                allow_freeform: question.allow_freeform,
                content: &content,
            },
        )?;
        if let Some(plan_id) = plan_id {
            connection.execute(
                "UPDATE question SET plan_id = ?2 WHERE id = ?1",
                params![display::stored_id(session, &id), plan_id],
            )?;
        }
        if let Some(answer) = elicitation
            .answer
            .iter()
            .find(|answer| answer.question_id == question.id)
        {
            let resolution = match &answer.response {
                PlanQuestionResponse::Skipped => display::Resolution::Skipped(answer.source),
                PlanQuestionResponse::Selected { .. } | PlanQuestionResponse::Other { .. } => {
                    save_display_answer(
                        connection,
                        session,
                        &id,
                        &content,
                        answer,
                        observed_at,
                        previous_answers.get(&question.id),
                    )?
                }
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
    decision: &PlanQuestionAnswer,
    observed_at: i64,
    previous: Option<&display::SavedQuestionMessage>,
) -> Result<display::Resolution> {
    let answer = match &decision.response {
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
            display::discuss(connection, session, id, previous, content.revision)?;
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
                content.revision,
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
        source: decision.source,
        selected_option_id,
        answer_message_id: message_id,
        opening_exchange_id: None,
    })
}

/// Store a planning workflow question set with the exchange that presented it.
pub(in crate::storage::event_store) fn plan_lifecycle_display(
    connection: &Connection,
    event: &PlanLifecycleRecord,
) -> Result<()> {
    let Some(set) = &event.question else {
        return Ok(());
    };
    match event.kind {
        PlanLifecycleKind::QuestionAsked => {
            if let Some(anchor) = &event.anchor {
                let (revision, introduced) = display_revision(
                    connection,
                    &event.session_id,
                    row_id(&anchor.exchange_id)?,
                    &set.id,
                    event.created_at_ms,
                )?;
                save_display(
                    connection,
                    ExchangeOwner {
                        session_id: &event.session_id,
                        exchange_id: &anchor.exchange_id,
                    },
                    &PlanElicitation::new(set.clone()),
                    revision,
                    introduced,
                    event.created_at_ms,
                    Some(&event.plan_id),
                )?;
            }
        }
        PlanLifecycleKind::QuestionWithdrawn => {
            if let Some((exchange, _)) =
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

/// Publish the confirmed plan answers on their original displayed question set.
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
    let (revision, _) = display_revision(connection, session, exchange, set_id, now)?;
    save_display(
        connection,
        ExchangeOwner {
            session_id: session,
            exchange_id: &exchange.to_string(),
        },
        elicitation,
        revision,
        introduced,
        now,
        Some(plan_id),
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
            "SELECT question.exchange_id, question.display_at_ms FROM question
         JOIN exchange ON exchange.id = question.exchange_id
         WHERE exchange.session_id = ?1 AND question.plan_id = ?2 AND question.question_set_id = ?3
         ORDER BY question.exchange_id DESC, question.ordinal LIMIT 1",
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
    resolution: &display::Resolution,
) -> Result<()> {
    for question in display::set(connection, session, exchange, set_id)? {
        if question.resolution == display::Resolution::Pending {
            let id = display::interaction_id(exchange, set_id, question.id.as_str())?;
            display::resolve(connection, session, &id, question.revision, resolution)?;
        }
    }
    Ok(())
}
