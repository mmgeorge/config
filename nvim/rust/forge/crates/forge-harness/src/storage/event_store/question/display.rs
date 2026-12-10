//! Save historical question wording, choices, resolution, and discussion.

use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, Row, named_params, params};
use serde::{Deserialize, Serialize};

use crate::question::{
    QuestionAnswer, QuestionContent, QuestionDelivery, QuestionId, QuestionMessage,
    QuestionMessageKind, QuestionOption, QuestionRecord, QuestionRequirement, QuestionResolution,
};
pub(in crate::storage::event_store) use crate::session::ResolutionSource;

use super::super::{
    content,
    state_code::{StateCode, StoredState, UnknownStateCode},
};

/// Reference the exact UTF-8 prefix retained for wording or discussion.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(in crate::storage::event_store) struct QuestionText {
    pub(in crate::storage::event_store) stream_id: String,
    pub(in crate::storage::event_store) byte_end: usize,
    #[serde(default)]
    content: Option<String>,
}

impl QuestionText {
    /// Write immutable text under the unique stream address prepared by the owner.
    pub(in crate::storage::event_store) fn write(stream_id: String, text: &str) -> Result<Self> {
        Ok(Self {
            stream_id,
            byte_end: text.len(),
            content: Some(text.to_owned()),
        })
    }

    /// Read the saved prefix without consuming later appended bytes.
    pub(in crate::storage::event_store) fn read(&self, connection: &Connection) -> Result<String> {
        if let Some(text) = &self.content {
            return Ok(text.clone());
        }
        if self.byte_end == 0 {
            return Ok(String::new());
        }
        let page = content::read_bytes(connection, &self.stream_id, 0, self.byte_end)?;
        ensure!(
            page.content.len() == self.byte_end,
            "question text prefix is incomplete"
        );
        Ok(String::from_utf8(page.content)?)
    }
}

/// Read a question's lifecycle and only the payload relevant to its variant.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(in crate::storage::event_store) enum Resolution {
    Pending,
    Answered {
        source: ResolutionSource,
        selected_option_id: Option<String>,
        answer_message_id: String,
        opening_exchange_id: Option<i64>,
    },
    Dismissed(ResolutionSource),
    Withdrawn(String),
    Retired(String),
    Skipped(ResolutionSource),
}

/// Locate a question in a saved timeline or immutable fork snapshot.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(in crate::storage::event_store) struct SavedQuestion {
    key: String,
    pub(in crate::storage::event_store) id: QuestionId,
    pub(in crate::storage::event_store) exchange_id: i64,
    pub(in crate::storage::event_store) asking_tool_call_id: Option<i64>,
    pub(in crate::storage::event_store) question_set_id: String,
    pub(in crate::storage::event_store) ordinal: usize,
    pub(in crate::storage::event_store) display_at_ms: i64,
    pub(in crate::storage::event_store) revision: u64,
    pub(in crate::storage::event_store) header: String,
    pub(in crate::storage::event_store) wording: QuestionText,
    pub(in crate::storage::event_store) requirement: QuestionRequirement,
    pub(in crate::storage::event_store) allow_freeform: bool,
    pub(in crate::storage::event_store) resolution: Resolution,
}

/// Preserve one attributed discussion entry without copying a referenced opening or response.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(in crate::storage::event_store) struct SavedQuestionMessage {
    pub(in crate::storage::event_store) id: String,
    pub(in crate::storage::event_store) exchange_id: Option<i64>,
    pub(in crate::storage::event_store) display_at_ms: i64,
    pub(in crate::storage::event_store) kind: QuestionMessageKind,
    pub(in crate::storage::event_store) text: QuestionText,
    pub(in crate::storage::event_store) reply_to_id: Option<String>,
}

/// Capture question content for expansion and fork snapshots.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(in crate::storage::event_store) struct SavedQuestionDetails {
    pub(in crate::storage::event_store) options: Vec<QuestionOption>,
    pub(in crate::storage::event_store) messages: Vec<SavedQuestionMessage>,
}

impl SavedQuestion {
    /// Materialize an addressed question for an expanded branch or historical action.
    pub(in crate::storage::event_store) fn question(
        &self,
        connection: &Connection,
        details: &SavedQuestionDetails,
    ) -> Result<crate::plan::PlanQuestion> {
        Ok(crate::plan::PlanQuestion {
            id: self.id.as_str().to_owned(),
            header: self.header.clone(),
            question: self.wording.read(connection)?,
            options: details
                .options
                .iter()
                .map(|option| crate::plan::PlanQuestionOption {
                    label: option.label.clone(),
                    description: option.description.clone(),
                    recommended: option.recommended,
                })
                .collect(),
            allow_freeform: self.allow_freeform,
        })
    }

    /// Get the label for the observed resolution of this question.
    pub(in crate::storage::event_store) fn status(&self) -> &str {
        match &self.resolution {
            Resolution::Pending => "Awaiting answer",
            Resolution::Answered {
                opening_exchange_id: Some(_),
                ..
            } => "Answered in a later exchange",
            Resolution::Answered {
                opening_exchange_id: None,
                ..
            } => "Answered",
            Resolution::Dismissed(_) => "Dismissed",
            Resolution::Withdrawn(reason) | Resolution::Retired(reason) => reason,
            Resolution::Skipped(ResolutionSource::Timeout) => "Skipped on automatic timeout",
            Resolution::Skipped(ResolutionSource::User) => "Skipped",
        }
    }

    /// Label an attributed discussion message at its saved resolution.
    pub(in crate::storage::event_store) fn discussion_label(
        &self,
        message: &SavedQuestionMessage,
    ) -> &str {
        match (&self.resolution, message.kind) {
            (
                Resolution::Answered {
                    source: ResolutionSource::Timeout,
                    answer_message_id,
                    ..
                },
                QuestionMessageKind::Answer,
            ) if answer_message_id == &message.id => "Automatic timeout",
            (_, QuestionMessageKind::Answer) => "You answered",
            (_, QuestionMessageKind::Clarification) => "You asked",
            (_, QuestionMessageKind::Reply) => "Explanation",
            (_, QuestionMessageKind::Correction) => "You corrected",
        }
    }

    /// Materialize read-only picker content and its exact saved discussion.
    pub(in crate::storage::event_store) fn historical(
        &self,
        connection: &Connection,
        details: &SavedQuestionDetails,
    ) -> Result<crate::buffer::projection::HistoricalQuestion> {
        let discussion = details
            .messages
            .iter()
            .map(|message| {
                Ok(format!(
                    "{}: {}",
                    self.discussion_label(message),
                    message.text.read(connection)?
                ))
            })
            .collect::<Result<_>>()?;
        Ok(crate::buffer::projection::HistoricalQuestion {
            question: self.question(connection, details)?,
            status: self.status().to_owned(),
            discussion,
        })
    }
}

/// Describe the original owner and immutable placement of a question introduction.
pub(in crate::storage::event_store) struct QuestionOpening<'opening> {
    pub(in crate::storage::event_store) session_id: &'opening str,
    pub(in crate::storage::event_store) exchange_id: i64,
    pub(in crate::storage::event_store) id: &'opening QuestionId,
    pub(in crate::storage::event_store) question_set_id: &'opening str,
    pub(in crate::storage::event_store) ordinal: usize,
    pub(in crate::storage::event_store) display_at_ms: i64,
    pub(in crate::storage::event_store) requirement: QuestionRequirement,
    pub(in crate::storage::event_store) allow_freeform: bool,
    pub(in crate::storage::event_store) content: &'opening QuestionContent,
}

/// Qualify a workflow question identity by the session that emitted it.
pub(in crate::storage::event_store) fn stored_id(session_id: &str, id: &QuestionId) -> String {
    format!("{}:{session_id}{}", session_id.len(), id.as_str())
}

/// Decode the exact local key without removing display prefixes.
pub(super) fn local_id(session: &str, stored: &str) -> Result<QuestionId> {
    let prefix = format!("{}:{session}", session.len());
    QuestionId::try_from(
        stored
            .strip_prefix(&prefix)
            .context("question ID does not belong to its exchange session")?
            .to_owned(),
    )
}

/// Scope an interaction's question ID to its particular opening.
pub(super) fn interaction_id(
    exchange_id: i64,
    set_id: &str,
    question_id: &str,
) -> Result<QuestionId> {
    let set_digest = crate::plan::digest(set_id.as_bytes());
    QuestionId::try_from(format!(
        "interaction-item:{exchange_id}-{set_digest}:{question_id}"
    ))
}

/// Replace a workflow question set while preserving sealed versions and their streams.
pub(super) fn remove_set(
    transaction: &Connection,
    session_id: &str,
    exchange_id: i64,
    question_set_id: &str,
) -> Result<()> {
    super::require_transaction(transaction)?;
    let interaction_prefix = format!("{}:{session_id}interaction-item:", session_id.len());
    let foreign_question = transaction.query_row(
        "SELECT EXISTS(
            SELECT 1 FROM question WHERE exchange_id = ?1 AND question_set_id = ?2
              AND substr(id, 1, length(?3)) <> ?3
         )",
        params![exchange_id, question_set_id, interaction_prefix],
        |row| row.get::<_, bool>(0),
    )?;
    ensure!(
        !foreign_question,
        "interaction set collides with another question owner"
    );
    transaction.execute(
        "DELETE FROM question_message WHERE question_id IN (
             SELECT id FROM question WHERE exchange_id = ?1 AND question_set_id = ?2
         )",
        params![exchange_id, question_set_id],
    )?;
    transaction.execute(
        "DELETE FROM question_option WHERE question_id IN (
             SELECT id FROM question WHERE exchange_id = ?1 AND question_set_id = ?2
         )",
        params![exchange_id, question_set_id],
    )?;
    transaction.execute(
        "DELETE FROM question WHERE exchange_id = ?1 AND question_set_id = ?2",
        params![exchange_id, question_set_id],
    )?;
    Ok(())
}

/// Commit a new question, its wording, and its ordered choices in the owner's transaction.
pub(in crate::storage::event_store) fn open(
    transaction: &Connection,
    opening: QuestionOpening<'_>,
) -> Result<()> {
    super::require_transaction(transaction)?;
    let key = stored_id(opening.session_id, opening.id);
    let content = opening.content;
    let wording = QuestionText::write(
        format!("question:{key}:wording:{}", content.revision),
        &content.question,
    )?;
    let inserted = transaction.execute(
        "INSERT INTO question
            (id, exchange_id, question_set_id, ordinal, display_at_ms, revision, header,
             stream_id, text_end_byte, requirement, allow_freeform, state, body)
         VALUES (:id, :exchange_id, :question_set_id, :ordinal, :display_at_ms, :revision, :header,
                 :stream_id, :text_end_byte, :requirement, :allow_freeform, 0, :body)",
        named_params! {
            ":id": key,
            ":exchange_id": opening.exchange_id,
            ":question_set_id": opening.question_set_id,
            ":ordinal": i64::try_from(opening.ordinal)?,
            ":display_at_ms": opening.display_at_ms,
            ":revision": i64::try_from(content.revision)?,
            ":header": content.header,
            ":stream_id": wording.stream_id,
            ":body": wording.content,
            ":text_end_byte": i64::try_from(wording.byte_end)?,
            ":requirement": StateCode(opening.requirement),
            ":allow_freeform": opening.allow_freeform,
        },
    )?;
    ensure!(
        inserted == 1,
        "question opening has no exchange in its session"
    );
    insert_options(transaction, &key, &content.options)?;
    Ok(())
}

/// Save the new wording and choices together with the question revision.
pub(in crate::storage::event_store) fn revise(
    transaction: &Connection,
    session_id: &str,
    id: &QuestionId,
    content: &QuestionContent,
) -> Result<()> {
    super::require_transaction(transaction)?;
    let key = stored_id(session_id, id);
    let wording = QuestionText::write(
        format!("question:{key}:wording:{}", content.revision),
        &content.question,
    )?;
    let updated = transaction.execute(
        "UPDATE question SET revision = ?2, header = ?3, stream_id = ?4, text_end_byte = ?5, body = ?6
         WHERE id = ?1 AND state = 0 AND revision = ?2 - 1",
        params![
            key,
            i64::try_from(content.revision)?,
            content.header,
            wording.stream_id,
            i64::try_from(wording.byte_end)?,
            wording.content,
        ],
    )?;
    ensure!(updated == 1, "question revision has no pending predecessor");
    transaction.execute("DELETE FROM question_option WHERE question_id = ?1", [&key])?;
    insert_options(transaction, &key, &content.options)?;
    Ok(())
}

/// Append an addressed discussion message and its pinned text in the owner's transaction.
pub(in crate::storage::event_store) fn discuss(
    transaction: &Connection,
    session_id: &str,
    question_id: &QuestionId,
    message: &SavedQuestionMessage,
    revision: u64,
) -> Result<()> {
    super::require_transaction(transaction)?;
    if let Some(exchange_id) = message.exchange_id {
        let same_session = transaction.query_row(
            "SELECT EXISTS(SELECT 1 FROM exchange WHERE id = ?1 AND session_id = ?2)",
            params![exchange_id, session_id],
            |row| row.get::<_, bool>(0),
        )?;
        ensure!(
            same_session,
            "question message exchange belongs to another session"
        );
    }
    let key = stored_id(session_id, question_id);
    transaction.execute(
        "INSERT INTO question_message
            (question_id, id, exchange_id, display_at_ms, kind, stream_id, text_end_byte, reply_to_id, question_revision, body)
         VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, ?10)",
        params![
            key, message.id, message.exchange_id, message.display_at_ms, StateCode(message.kind),
            message.text.stream_id, i64::try_from(message.text.byte_end)?, message.reply_to_id, revision, message.text.content
        ],
    )?;
    Ok(())
}

/// Settle the exact pending revision. The transaction must also save its answer message.
pub(in crate::storage::event_store) fn resolve(
    transaction: &Connection,
    session_id: &str,
    question_id: &QuestionId,
    revision: u64,
    resolution: &Resolution,
) -> Result<()> {
    super::require_transaction(transaction)?;
    let (state, source, option_id, message_id, reason) = match resolution {
        Resolution::Pending => anyhow::bail!("question settlement requires a terminal state"),
        Resolution::Answered {
            source,
            selected_option_id,
            answer_message_id,
            ..
        } => (
            QuestionState::Answered,
            Some(*source),
            selected_option_id.as_deref(),
            Some(answer_message_id.as_str()),
            None,
        ),
        Resolution::Dismissed(source) => {
            (QuestionState::Dismissed, Some(*source), None, None, None)
        }
        Resolution::Withdrawn(reason) => (QuestionState::Withdrawn, None, None, None, Some(reason)),
        Resolution::Retired(reason) => (QuestionState::Retired, None, None, None, Some(reason)),
        Resolution::Skipped(source) => (QuestionState::Skipped, Some(*source), None, None, None),
    };
    let updated = transaction.execute(
        "UPDATE question SET state = ?3, resolution_source = ?4,
                selected_option_id = ?5, answer_message_id = ?6, resolution_reason = ?7
         WHERE id = ?1 AND revision = ?2 AND state = 0",
        params![
            stored_id(session_id, question_id),
            i64::try_from(revision)?,
            StateCode(state),
            source.map(StateCode),
            option_id,
            message_id,
            reason,
        ],
    )?;
    ensure!(updated == 1, "question settlement has no pending revision");
    Ok(())
}

/// Settle pending questions under one interrupted exchange without touching finished answers.
pub(super) fn retire_pending_for_exchange(
    transaction: &Connection,
    exchange_id: i64,
    reason: &str,
) -> Result<usize> {
    super::require_transaction(transaction)?;
    Ok(transaction.execute(
        "UPDATE question SET state = ?2, resolution_reason = ?3
         WHERE exchange_id = ?1 AND state = ?4",
        params![
            exchange_id,
            StateCode(QuestionState::Retired),
            reason,
            StateCode(QuestionState::Pending)
        ],
    )?)
}

/// Retire only operational pending questions under the specified task.
pub(super) fn retire_pending_for_task(
    transaction: &Connection,
    session: &str,
    task_id: &str,
) -> Result<std::collections::BTreeSet<String>> {
    super::require_transaction(transaction)?;
    let prefix = format!("{}:{session}", session.len());
    let mut update = transaction.prepare_cached(
        "UPDATE question SET state = ?3, resolution_reason = ?4
         WHERE task_id = ?2 AND state = ?5 AND substr(id, 1, length(?1)) = ?1
         RETURNING exchange_id",
    )?;
    Ok(update
        .query_map(
            params![
                prefix,
                task_id,
                StateCode(QuestionState::Retired),
                crate::question::TASK_QUESTION_RETIRED_REASON,
                StateCode(QuestionState::Pending)
            ],
            |row| Ok(row.get::<_, i64>(0)?.to_string()),
        )?
        .collect::<rusqlite::Result<_>>()?)
}

/// Retire the pending presentation rows of the addressed interaction gate.
pub(super) fn retire_interaction_for_exchange(
    transaction: &Connection,
    exchange_id: i64,
    resolution: &Resolution,
) -> Result<()> {
    let (state, reason) = match resolution {
        Resolution::Retired(reason) => (QuestionState::Retired, reason),
        Resolution::Withdrawn(reason) => (QuestionState::Withdrawn, reason),
        _ => anyhow::bail!("interaction retirement requires a terminal reason"),
    };
    transaction.execute(
        "UPDATE question SET state = ?2, resolution_reason = ?3
         WHERE exchange_id = ?1 AND state = ?4 AND delivery IS NULL AND plan_id IS NULL",
        params![
            exchange_id,
            StateCode(state),
            reason,
            StateCode(QuestionState::Pending)
        ],
    )?;
    Ok(())
}

/// Associate one delivered answer with the later exchange that displays its opening.
pub(in crate::storage::event_store) fn bind_answer_opening(
    transaction: &Connection,
    session_id: &str,
    question_id: &QuestionId,
    message_id: &str,
    source_exchange_id: i64,
    opening_exchange_id: i64,
) -> Result<()> {
    super::require_transaction(transaction)?;
    let key = stored_id(session_id, question_id);
    ensure!(
        source_exchange_id != opening_exchange_id,
        "answer opening must have a separate exchange"
    );
    let guarded = transaction.execute(
        "UPDATE question SET answer_message_id = ?3
         WHERE id = ?1 AND exchange_id = ?2 AND answer_message_id = ?3",
        params![key, source_exchange_id, message_id],
    )?;
    ensure!(
        guarded == 1,
        "opening is not an admitted delivery of this question answer"
    );
    let updated = transaction.execute(
        "UPDATE question_message SET exchange_id = ?3
         WHERE question_id = ?1 AND id = ?2 AND (exchange_id IS NULL OR exchange_id = ?3)",
        params![key, message_id, opening_exchange_id],
    )?;
    ensure!(
        updated == 1,
        "opening is not an admitted delivery of this question answer"
    );
    Ok(())
}

/// Read all question headings introduced by the selected exchanges or addressed by their openings.
pub(in crate::storage::event_store) fn list(
    connection: &Connection,
    owners: &[i64],
) -> Result<Vec<SavedQuestion>> {
    if owners.is_empty() {
        return Ok(Vec::new());
    }
    let sql = format!(
        "SELECT question.id, question.asking_tool_call_id, question.exchange_id,
                question.question_set_id, question.ordinal, question.display_at_ms,
                question.revision, question.header, question.stream_id, question.text_end_byte,
                question.requirement, question.allow_freeform, question.state,
                question.resolution_source, question.selected_option_id, question.answer_message_id,
                question.resolution_reason, NULL AS body, {QUESTION_SCOPE}
         WHERE question.exchange_id IN (SELECT value FROM json_each(?1))
            OR (question.exchange_id, question.question_set_id) IN (
                SELECT target.exchange_id, target.question_set_id
                FROM exchange AS opening
                JOIN question AS target ON target.id = opening.opening_question_id
                WHERE opening.id IN (SELECT value FROM json_each(?1))
                UNION
                SELECT answered.exchange_id, answered.question_set_id
                FROM question_message AS message
                JOIN question AS answered ON answered.id = message.question_id
                  AND answered.answer_message_id = message.id
                WHERE message.exchange_id IN (SELECT value FROM json_each(?1))
            )
         {ORDER_QUESTION}",
    );
    let mut statement = connection.prepare_cached(&sql)?;
    let mut rows = statement.query([serde_json::to_string(owners)?])?;
    let mut questions = Vec::new();
    while let Some(row) = rows.next()? {
        questions.push(decode_question(row)?);
    }
    Ok(questions)
}

/// Resolve the exact set selected by a historical row, scoped to its original session and exchange.
pub(in crate::storage::event_store) fn set(
    connection: &Connection,
    session_id: &str,
    exchange_id: i64,
    question_set_id: &str,
) -> Result<Vec<SavedQuestion>> {
    let sql = format!(
        "SELECT question.*, {QUESTION_SCOPE}
         WHERE owner.session_id = ?1 AND question.exchange_id = ?2 AND question.question_set_id = ?3
         {ORDER_QUESTION}"
    );
    let mut statement = connection.prepare_cached(&sql)?;
    let mut rows = statement.query(params![session_id, exchange_id, question_set_id])?;
    let mut questions = Vec::new();
    while let Some(row) = rows.next()? {
        questions.push(decode_question(row)?);
    }
    Ok(questions)
}

/// Read saved choices and discussion addresses independently of the operational ledger.
pub(in crate::storage::event_store) fn details(
    connection: &Connection,
    question: &SavedQuestion,
) -> Result<SavedQuestionDetails> {
    read_details(connection, question, true)
}

/// Read ordered choices and discussion ranges for a saved section version.
pub(in crate::storage::event_store) fn detail_version(
    connection: &Connection,
    question: &SavedQuestion,
) -> Result<SavedQuestionDetails> {
    read_details(connection, question, false)
}

fn read_details(
    connection: &Connection,
    question: &SavedQuestion,
    include_body: bool,
) -> Result<SavedQuestionDetails> {
    let mut options = connection.prepare_cached(
        "SELECT id, label, description, recommended
         FROM question_option WHERE question_id = ?1 ORDER BY ordinal",
    )?;
    let options = options
        .query_map([&question.key], |row| {
            Ok(QuestionOption {
                id: row.get(0)?,
                label: row.get(1)?,
                description: row.get(2)?,
                recommended: row.get(3)?,
            })
        })?
        .collect::<rusqlite::Result<_>>()?;
    let body = if include_body { "body" } else { "NULL" };
    let mut messages = connection.prepare_cached(&format!(
        "SELECT id, exchange_id, display_at_ms, kind, stream_id, text_end_byte, reply_to_id, {body}
         FROM question_message WHERE question_id = ?1 ORDER BY display_at_ms, id",
    ))?;
    let messages = messages
        .query_map([&question.key], |row| {
            let StateCode(kind) = row.get(3)?;
            Ok(SavedQuestionMessage {
                id: row.get(0)?,
                exchange_id: row.get(1)?,
                display_at_ms: row.get(2)?,
                kind,
                text: QuestionText {
                    stream_id: row.get(4)?,
                    byte_end: row.get(5)?,
                    content: row.get(7)?,
                },
                reply_to_id: row.get(6)?,
            })
        })?
        .collect::<rusqlite::Result<_>>()?;
    Ok(SavedQuestionDetails { options, messages })
}

/// Read the operational question and its addressed wording, choices, and discussion.
pub(super) fn record(
    connection: &Connection,
    session_id: &str,
    id: &QuestionId,
) -> Result<Option<QuestionRecord>> {
    let sql = format!(
        "SELECT question.*, {QUESTION_SCOPE}
         WHERE owner.session_id = ?1 AND question.id = ?2 AND question.delivery IS NOT NULL"
    );
    let mut statement = connection.prepare_cached(&sql)?;
    let mut rows = statement.query(params![session_id, stored_id(session_id, id)])?;
    let Some(row) = rows.next()? else {
        return Ok(None);
    };
    let question = decode_question(row)?;
    let task_id = row.get("task_id")?;
    let phase = row.get::<_, Option<String>>("task_phase")?;
    let phase = phase.as_deref().map(serde_json::from_str).transpose()?;
    let StateCode(delivery) = row.get("delivery")?;
    let previous = serde_json::from_str(&row.get::<_, String>("previous_content_json")?)?;
    let feedback = row.get("answer_feedback")?;
    let SavedQuestionDetails { options, messages } = details(connection, &question)?;
    let discussion = messages
        .into_iter()
        .map(|message| {
            Ok(QuestionMessage {
                id: message.id,
                kind: message.kind,
                text: message.text.read(connection)?,
                reply_to: message.reply_to_id,
            })
        })
        .collect::<Result<Vec<_>>>()?;
    let resolution = match question.resolution {
        Resolution::Pending => QuestionResolution::Pending,
        Resolution::Dismissed(_) => QuestionResolution::Dismissed,
        Resolution::Withdrawn(reason) => QuestionResolution::Withdrawn { reason },
        Resolution::Retired(reason) => QuestionResolution::Retired { reason },
        Resolution::Answered {
            selected_option_id,
            answer_message_id,
            ..
        } => {
            let answer = if let Some(option_id) = selected_option_id {
                QuestionAnswer::Selected {
                    option_id,
                    feedback,
                }
            } else {
                let answer = discussion
                    .iter()
                    .find(|message| message.id == answer_message_id)
                    .context("question answer has no discussion message")?;
                QuestionAnswer::Other {
                    text: answer.text.clone(),
                }
            };
            QuestionResolution::Answered {
                answer,
                message_id: answer_message_id,
            }
        }
        Resolution::Skipped(_) => anyhow::bail!("operational question has a skipped decision"),
    };
    Ok(Some(QuestionRecord {
        id: question.id,
        exchange_id: question.exchange_id.to_string(),
        task_id,
        phase,
        requirement: question.requirement,
        delivery,
        content: QuestionContent {
            revision: question.revision,
            header: question.header,
            question: question.wording.read(connection)?,
            options,
        },
        previous,
        resolution,
        discussion,
    }))
}

const QUESTION_SCOPE: &str = "owner.session_id,
        CASE WHEN target.id IS NOT NULL
                  AND opening.session_id = owner.session_id AND opening.id <> owner.id
                  AND opening.history_disposition = 0 AND opening.retracted_at_ms IS NULL
             THEN opening.id END AS answer_opening,
        COALESCE(tool_call.display_at_ms, question.display_at_ms) AS anchor_at_ms
     FROM question
     JOIN exchange AS owner ON owner.id = question.exchange_id
     LEFT JOIN tool_call ON tool_call.id = question.asking_tool_call_id
     LEFT JOIN question_message AS answer
       ON answer.question_id = question.id AND answer.id = question.answer_message_id
     LEFT JOIN exchange AS opening ON opening.id = answer.exchange_id
     LEFT JOIN question AS target ON target.id = opening.opening_question_id";

const ORDER_QUESTION: &str = "ORDER BY anchor_at_ms,
    question.question_set_id, question.ordinal, question.id";

fn decode_question(row: &Row<'_>) -> Result<SavedQuestion> {
    let key: String = row.get("id")?;
    let session: String = row.get("session_id")?;
    let local = local_id(&session, &key)?;
    let id = local.as_str();
    let id = id
        .strip_prefix("interaction-item:")
        .and_then(|item| item.split_once(':'))
        .map_or(id, |(_, id)| id);
    let id = QuestionId::try_from(id.to_owned())?;
    let StateCode(state) = row.get::<_, StateCode<QuestionState>>("state")?;
    let source = row
        .get::<_, Option<StateCode<ResolutionSource>>>("resolution_source")?
        .map(|code| code.0);
    let option_id = row.get("selected_option_id")?;
    let message_id = row.get("answer_message_id")?;
    let reason = row.get("resolution_reason")?;
    let resolution = match (state, source, option_id, message_id, reason) {
        (QuestionState::Pending, None, None, None, None) => Resolution::Pending,
        (
            QuestionState::Answered,
            Some(source),
            selected_option_id,
            Some(answer_message_id),
            None,
        ) => Resolution::Answered {
            source,
            selected_option_id,
            answer_message_id,
            opening_exchange_id: row.get("answer_opening")?,
        },
        (QuestionState::Dismissed, Some(source), None, None, None) => Resolution::Dismissed(source),
        (QuestionState::Withdrawn, None, None, None, Some(reason)) => Resolution::Withdrawn(reason),
        (QuestionState::Retired, None, None, None, Some(reason)) => Resolution::Retired(reason),
        (QuestionState::Skipped, Some(source), None, None, None) => Resolution::Skipped(source),
        (
            QuestionState::Pending
            | QuestionState::Answered
            | QuestionState::Dismissed
            | QuestionState::Withdrawn
            | QuestionState::Retired
            | QuestionState::Skipped,
            _,
            _,
            _,
            _,
        ) => {
            anyhow::bail!("invalid resolution payload for question {key}")
        }
    };
    let StateCode(requirement) = row.get("requirement")?;
    Ok(SavedQuestion {
        key,
        id,
        exchange_id: row.get("exchange_id")?,
        asking_tool_call_id: row.get("asking_tool_call_id")?,
        question_set_id: row.get("question_set_id")?,
        ordinal: row.get("ordinal")?,
        display_at_ms: row.get("display_at_ms")?,
        revision: row.get("revision")?,
        header: row.get("header")?,
        wording: QuestionText {
            stream_id: row.get("stream_id")?,
            byte_end: row.get("text_end_byte")?,
            content: row.get("body")?,
        },
        requirement,
        allow_freeform: row.get("allow_freeform")?,
        resolution,
    })
}

fn insert_options(transaction: &Connection, key: &str, choices: &[QuestionOption]) -> Result<()> {
    let mut insert = transaction.prepare_cached(
        "INSERT INTO question_option (question_id, id, ordinal, label, description, recommended)
         VALUES (?1, ?2, ?3, ?4, ?5, ?6)",
    )?;
    for (ordinal, choice) in choices.iter().enumerate() {
        insert.execute(params![
            key,
            choice.id,
            i64::try_from(ordinal)?,
            choice.label,
            choice.description,
            choice.recommended
        ])?;
    }
    Ok(())
}

#[derive(Clone, Copy)]
enum QuestionState {
    Pending,
    Answered,
    Dismissed,
    Withdrawn,
    Retired,
    Skipped,
}

macro_rules! question_codes {
    ($domain:ident { $($variant:ident = $code:literal),+ $(,)? }) => {
        impl StoredState for $domain {
            fn storage_code(self) -> i64 {
                match self { $(Self::$variant => $code,)+ }
            }

            fn decode_storage_code(code: i64) -> Result<Self, UnknownStateCode> {
                match code {
                    $($code => Ok(Self::$variant),)+
                    _ => Err(UnknownStateCode::new(stringify!($domain), code)),
                }
            }
        }
    };
}

question_codes!(QuestionState {
    Pending = 0,
    Answered = 1,
    Dismissed = 2,
    Withdrawn = 3,
    Retired = 4,
    Skipped = 5,
});
question_codes!(ResolutionSource { User = 0, Timeout = 1 });
question_codes!(QuestionRequirement { Optional = 0, Required = 1 });
question_codes!(QuestionDelivery { Message = 0, ToolResult = 1 });
question_codes!(QuestionMessageKind { Clarification = 0, Reply = 1, Answer = 2, Correction = 3 });

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn saved_question_keeps_group_order_and_reuses_answer_opening() -> Result<()> {
        #[expect(
            clippy::disallowed_methods,
            reason = "load a disposable entity history schema"
        )]
        let mut connection = Connection::open_in_memory()?;
        connection.pragma_update(None, "foreign_keys", "ON")?;
        connection.execute_batch(include_str!("../schema_v114.sql"))?;
        connection.execute_batch(
            "INSERT INTO session (id, workspace_path, name, session_type, provider,
                                  settings, deleted, created_at_ms, updated_at_ms)
             VALUES ('source', '.', 'Source', 0, 'mock', '{}', 0, 0, 0);
             INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
             VALUES (1, 'source', 1, 1, 0), (2, 'source', 1, 30, 0);
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
             VALUES (1, 1, 'mock', 1, 2);
             INSERT INTO tool_call (id, session_id, exchange_id, turn_id, item_id, display_at_ms, kind, title)
             VALUES (1, 'source', 1, 1, 'asking', 10, 2, 'Question');",
        )?;
        let transaction = connection.transaction()?;
        let primary = QuestionId::try_from("first".to_owned())?;
        let secondary = QuestionId::try_from("second".to_owned())?;
        let other_set = QuestionId::try_from("other".to_owned())?;
        let mut wording = QuestionContent {
            revision: 1,
            header: "Scope".into(),
            question: "Which files?".into(),
            options: vec![QuestionOption {
                id: "all".into(),
                label: "All".into(),
                description: "Every file".into(),
                recommended: true,
            }],
        };
        for (ordinal, id) in [&primary, &secondary].into_iter().enumerate().rev() {
            open(
                &transaction,
                QuestionOpening {
                    session_id: "source",
                    exchange_id: 1,
                    id,
                    question_set_id: "set",
                    ordinal,
                    display_at_ms: 10,
                    requirement: QuestionRequirement::Required,
                    allow_freeform: false,
                    content: &wording,
                },
            )?;
            transaction.execute(
                "UPDATE question SET asking_tool_call_id = 1 WHERE id = ?1",
                [stored_id("source", id)],
            )?;
        }
        open(
            &transaction,
            QuestionOpening {
                session_id: "source",
                exchange_id: 1,
                id: &other_set,
                question_set_id: "independent-set",
                ordinal: 0,
                display_at_ms: 11,
                requirement: QuestionRequirement::Optional,
                allow_freeform: true,
                content: &wording,
            },
        )?;
        let first_wording = set(&transaction, "source", 1, "set")?.remove(0).wording;
        wording.revision = 2;
        wording.question = "Which changed files?".into();
        revise(&transaction, "source", &primary, &wording)?;
        let clarification = QuestionText::write("clarification".into(), "Only touched files?")?;
        discuss(
            &transaction,
            "source",
            &primary,
            &SavedQuestionMessage {
                id: "clarification".into(),
                exchange_id: None,
                display_at_ms: 22,
                kind: QuestionMessageKind::Clarification,
                text: clarification,
                reply_to_id: None,
            },
            2,
        )?;
        let answer = QuestionText::write("opening:2".into(), "All changed files")?;
        discuss(
            &transaction,
            "source",
            &primary,
            &SavedQuestionMessage {
                id: "answer".into(),
                exchange_id: None,
                display_at_ms: 26,
                kind: QuestionMessageKind::Answer,
                text: answer.clone(),
                reply_to_id: Some("clarification".into()),
            },
            2,
        )?;
        resolve(
            &transaction,
            "source",
            &primary,
            2,
            &Resolution::Answered {
                source: ResolutionSource::Timeout,
                selected_option_id: Some("all".into()),
                answer_message_id: "answer".into(),
                opening_exchange_id: None,
            },
        )?;
        let other_answer = QuestionText::write("opening:2:other".into(), "Focus on tests")?;
        discuss(
            &transaction,
            "source",
            &other_set,
            &SavedQuestionMessage {
                id: "other-answer".into(),
                exchange_id: None,
                display_at_ms: 26,
                kind: QuestionMessageKind::Answer,
                text: other_answer,
                reply_to_id: None,
            },
            1,
        )?;
        resolve(
            &transaction,
            "source",
            &other_set,
            1,
            &Resolution::Answered {
                source: ResolutionSource::User,
                selected_option_id: None,
                answer_message_id: "other-answer".into(),
                opening_exchange_id: None,
            },
        )?;
        transaction.execute(
            "UPDATE exchange SET opening_stream_id = ?1, opening_question_id = ?2 WHERE id = 2",
            params![answer.stream_id, stored_id("source", &primary)],
        )?;
        transaction.authorizer(Some(|context: rusqlite::hooks::AuthContext<'_>| {
            use rusqlite::hooks::{AuthAction, Authorization};
            match context.action {
                AuthAction::Select => Authorization::Deny,
                _ => Authorization::Allow,
            }
        }))?;
        assert!(
            bind_answer_opening(&transaction, "source", &primary, "clarification", 1, 2).is_err()
        );
        assert!(bind_answer_opening(&transaction, "source", &primary, "answer", 2, 1).is_err());
        bind_answer_opening(&transaction, "source", &primary, "answer", 1, 2)?;
        bind_answer_opening(&transaction, "source", &other_set, "other-answer", 1, 2)?;
        transaction.commit()?;

        connection.authorizer(Some(|context: rusqlite::hooks::AuthContext<'_>| {
            use rusqlite::hooks::{AuthAction, Authorization};
            if matches!(
                context.action,
                AuthAction::Read {
                    table_name: "session_event",
                    ..
                }
            ) {
                Authorization::Deny
            } else {
                Authorization::Allow
            }
        }))?;
        let questions = list(&connection, &[2])?;
        assert_eq!(
            questions
                .iter()
                .map(|question| question.id.as_str())
                .collect::<Vec<_>>(),
            ["first", "second", "other"]
        );
        let first = &questions[0];
        assert_eq!(first.asking_tool_call_id, Some(1));
        assert_eq!(first_wording.read(&connection)?, "Which files?");
        assert_eq!(first.wording.read(&connection)?, "Which changed files?");
        assert!(matches!(
            first.resolution,
            Resolution::Answered {
                source: ResolutionSource::Timeout,
                opening_exchange_id: Some(2),
                ..
            }
        ));
        let detail = details(&connection, first)?;
        assert!(detail.options[0].recommended);
        assert_eq!(detail.messages[1].text, answer);
        assert_eq!(
            detail.messages[1].reply_to_id.as_deref(),
            Some("clarification")
        );
        Ok(())
    }
}
