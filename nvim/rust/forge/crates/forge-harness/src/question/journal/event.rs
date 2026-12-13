use crate::error::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};

use crate::provider::ProviderInput;
use crate::question::{QuestionOutbox, QuestionSnapshot, QuestionState};
use crate::storage::event_questions::{self, Opening};
use crate::storage::pending_messages::{
    self, PendingMessage, PendingPayload, PendingSource, QuestionSource,
};

use super::{OperationReceipt, PendingChanges, pending_key, request_digest};

pub(super) fn pending_replies<'row>(
    rows: impl IntoIterator<Item = &'row PendingMessage>,
) -> Result<Vec<QuestionOutbox>> {
    use forge_provider_api::forge::TurnKind;

    let mut replies = Vec::new();
    for row in rows {
        let payload = row.decode()?;
        if !matches!(payload, PendingPayload::Provider(_)) {
            continue;
        }
        let (input, source) = payload.into_input_and_source()?;
        let PendingSource::Question(QuestionSource {
            task_id,
            message_kind: kind,
            text,
            exchange_ids: _,
        }) = source
        else {
            continue;
        };
        let (reply, additional_replies) = match input.turn().kind() {
            TurnKind::QuestionResponse { response } => (response, &[][..]),
            TurnKind::QuestionBatch { responses } => responses
                .split_first()
                .context("pending question batch has no replies")?,
            _ => crate::error::bail!("pending question reply has a different input kind"),
        };
        let prefix = pending_key(&row.recipient_session_id, "");
        let id = row
            .id
            .strip_prefix(&prefix)
            .context("pending question reply changed recipient")?;
        replies.push(QuestionOutbox {
            id: id.to_owned(),
            question_id: reply.question_id.clone().try_into()?,
            task_id,
            kind,
            text,
            reply: reply.clone(),
            additional_replies: additional_replies.to_vec(),
        });
    }
    Ok(replies)
}

pub(super) fn snapshot(connection: &Connection, session: &str) -> Result<QuestionSnapshot> {
    let revision = connection.query_row(
        "SELECT question_revision FROM session WHERE id = ?1 AND deleted = 0",
        [session],
        |row| row.get(0),
    )?;
    Ok(QuestionSnapshot {
        revision,
        questions: event_questions::records(connection, session, None)?,
    })
}

pub(super) fn operation(
    connection: &Connection,
    session: &str,
    id: &str,
) -> Result<Option<OperationReceipt>> {
    Ok(connection
        .query_row(
            "SELECT request_digest, committed_revision FROM question_operation
             WHERE session_id = ?1 AND operation_id = ?2",
            params![session, id],
            |row| {
                Ok(OperationReceipt {
                    request_digest: row.get(0)?,
                    committed_revision: row.get(1)?,
                })
            },
        )
        .optional()?)
}

pub(super) fn record_operation(
    connection: &Connection,
    session: &str,
    id: &str,
    request: &str,
    revision: u64,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "question receipts require a transaction"
    );
    connection.execute(
        "INSERT INTO question_operation (session_id, operation_id, request_digest, committed_revision)
         VALUES (?1, ?2, ?3, ?4)",
        params![session, id, request_digest(request), revision],
    )?;
    Ok(())
}

pub(super) fn save(
    connection: &Connection,
    session: &str,
    state: &QuestionState,
    now: i64,
) -> Result<PendingChanges> {
    let revision = state.snapshot.revision;
    let changed = connection.execute(
        "UPDATE session SET question_revision = ?2
         WHERE id = ?1 AND deleted = 0 AND question_revision = ?2 - 1",
        params![session, revision],
    )?;
    ensure!(changed == 1, "question revision changed before commit");

    // Save the source rows before changing the queue in the same transaction.
    for &position in &state.changed_questions {
        let question = &state.snapshot.questions[position];
        let Some(previous) = state.original_questions.get(position) else {
            let opening = Opening {
                task_id: question.task_id.clone(),
                phase: question.phase,
                requirement: question.requirement,
                delivery: question.delivery,
                content: question.content.clone(),
            };
            if let Some(call) = &state.opening_tool {
                event_questions::open_from_tool(
                    connection,
                    session,
                    &question.exchange_id,
                    &question.id,
                    &opening,
                    call,
                    now,
                )?;
            } else {
                event_questions::open(
                    connection,
                    session,
                    &question.exchange_id,
                    &question.id,
                    &opening,
                    now,
                )?;
            }
            continue;
        };
        ensure!(
            previous.id == question.id && previous.exchange_id == question.exchange_id,
            "question changed its identity or exchange owner"
        );
        if previous.content.revision != question.content.revision {
            event_questions::revise(connection, session, question)?;
        }
        for message in &question.discussion[previous.discussion.len()..] {
            event_questions::discuss(connection, session, question, message, now)?;
        }
        if previous.pending() && !question.pending() {
            event_questions::settle(connection, session, question)?;
        }
    }
    // Retain exact provider input until the recipient confirms acceptance.
    let mut changes = PendingChanges::default();
    let retained: std::collections::HashSet<_> =
        state.outbox.iter().map(|reply| reply.id.as_str()).collect();
    for id in &state.original_replies {
        if !retained.contains(id.as_str()) {
            let key = pending_key(session, id);
            pending_messages::remove(connection, session, &key)?;
            changes.removed.push(key);
        }
    }
    let mut owners = std::collections::HashMap::new();
    for reply in &state.outbox {
        if !state.original_replies.contains(&reply.id) {
            if owners.is_empty() {
                owners.extend(
                    state
                        .snapshot
                        .questions
                        .iter()
                        .map(|question| (question.id.as_str(), question.exchange_id.as_str())),
                );
            }
            let mut exchange_ids = Vec::new();
            let mut seen = std::collections::HashSet::new();
            for response in std::iter::once(&reply.reply).chain(&reply.additional_replies) {
                let &exchange = owners
                    .get(response.question_id.as_str())
                    .context("queued question reply has no owning exchange")?;
                if seen.insert(exchange) {
                    exchange_ids.push(exchange.to_owned());
                }
            }
            let pending = PendingMessage::prepare_question(
                pending_key(session, &reply.id),
                session.to_owned(),
                &ProviderInput::question_replies(&reply.reply, &reply.additional_replies),
                QuestionSource {
                    task_id: reply.task_id.clone(),
                    message_kind: reply.kind,
                    text: reply.text.clone(),
                    exchange_ids,
                },
            )?;
            pending_messages::enqueue(connection, &pending)?;
            changes.enqueued.push(pending);
        }
    }
    Ok(changes)
}
