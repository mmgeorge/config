use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};
use serde::{Deserialize, Serialize};

use crate::storage::event_questions::{self, Decision, Opening};

use super::super::{ChatContinuation, QuestionOutbox, QuestionRecord, QuestionResolution};
use super::{OperationReceipt, QuestionId, QuestionSnapshot, QuestionState};

#[derive(Deserialize, Serialize)]
struct Revision {
    revision: u64,
}

#[derive(Deserialize, Serialize)]
struct Operation {
    request: String,
    revision: u64,
}

#[derive(Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
enum RuntimeFact {
    DeliveryPrepared {
        delivery: QuestionOutbox,
    },
    DeliveryAcknowledged {
        id: String,
    },
    WaitResolved {
        key: String,
        questions: Vec<QuestionRecord>,
    },
    ContinuationChanged {
        exchange_id: String,
        state: ChatContinuation,
    },
    ExecutionCancelled {
        exchange_id: String,
    },
    ToolMessageObserved {
        id: String,
    },
}

pub(super) fn load_state(connection: &Connection, session: &str) -> Result<QuestionState> {
    let mut state = runtime_state(connection, session)?;
    state.snapshot = snapshot(connection, session)?;
    Ok(state)
}

pub(super) fn snapshot(connection: &Connection, session: &str) -> Result<QuestionSnapshot> {
    let revision = commit(connection, session, None)?.map_or(0, |(_, revision)| revision);
    Ok(QuestionSnapshot {
        revision,
        questions: event_questions::records(connection, session, None, i64::MAX)?,
    })
}

pub(super) fn replay(
    connection: &Connection,
    session: &str,
    revision: u64,
) -> Result<QuestionSnapshot> {
    let (cutoff, _) = commit(connection, session, Some(revision))?
        .context("question revision was not retained")?;
    Ok(QuestionSnapshot {
        revision,
        questions: event_questions::records(connection, session, None, cutoff)?,
    })
}

pub(super) fn operation(
    connection: &Connection,
    session: &str,
    id: &str,
) -> Result<Option<OperationReceipt>> {
    let details: Option<String> = connection.query_row(
        "SELECT details FROM session_event WHERE session_id = ?1 AND item_id = ?2 AND kind = 'question_operation'",
        params![session, id],
        |row| row.get(0),
    ).optional()?;
    details
        .map(|details| {
            let Operation { request, revision } = serde_json::from_str(&details)?;
            Ok(OperationReceipt { request, revision })
        })
        .transpose()
}

pub(super) fn record_operation(
    connection: &Connection,
    session: &str,
    id: &str,
    request: &str,
    revision: u64,
) -> Result<()> {
    append(
        connection,
        session,
        Some(id),
        "question_operation",
        &Operation {
            request: request.to_owned(),
            revision,
        },
    )
}

pub(super) fn created_questions(
    connection: &Connection,
    session: &str,
    exchange_id: &str,
    revision: u64,
) -> Result<Vec<QuestionId>> {
    let (through, _) = commit(connection, session, Some(revision))?
        .context("question revision was not retained")?;
    let after = if revision > 1 {
        commit(connection, session, Some(revision - 1))?
            .context("question predecessor was not retained")?
            .0
    } else {
        0
    };
    let mut statement = connection.prepare_cached(
        "SELECT item_id FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
         AND kind = 'question_opened' AND json_type(details, '$.elicitation') IS NULL
         AND event_id > ?3 AND event_id <= ?4 ORDER BY event_id",
    )?;
    statement
        .query_map(params![session, exchange_id, after, through], |row| {
            row.get::<_, String>(0)
        })?
        .map(|id| QuestionId::try_from(id?))
        .collect()
}

pub(super) fn save(
    connection: &Connection,
    session: &str,
    state: &QuestionState,
    now: i64,
) -> Result<()> {
    let revision = state.snapshot.revision;
    let previous_revision = commit(connection, session, None)?.map_or(0, |(_, revision)| revision);
    ensure!(
        previous_revision.checked_add(1) == Some(revision),
        "question revision changed before commit"
    );
    let mut decisions = Vec::new();
    for &position in &state.changed_questions {
        let question = &state.snapshot.questions[position];
        let previous = event_questions::record(connection, session, &question.id, i64::MAX)?;
        let Some(previous) = previous else {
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
            previous.exchange_id == question.exchange_id,
            "question changed exchange owner"
        );
        if previous.content.revision != question.content.revision {
            event_questions::revise(connection, session, &question.id, &question.content, now)?;
        }
        if previous.pending() {
            match &question.resolution {
                QuestionResolution::Pending => {}
                QuestionResolution::Dismissed | QuestionResolution::Answered { .. } => {
                    decisions.push(Decision {
                        question_id: &question.id,
                        revision: question.content.revision,
                        resolution: &question.resolution,
                    });
                }
                outcome @ (QuestionResolution::Withdrawn { .. }
                | QuestionResolution::Retired { .. }) => {
                    event_questions::withdraw(
                        connection,
                        session,
                        &question.id,
                        question.content.revision,
                        outcome.clone(),
                        now,
                    )?;
                }
            }
        }
        for message in &question.discussion[previous.discussion.len()..] {
            event_questions::discuss(connection, session, question, message, now)?;
        }
    }
    if let Some(call) = &state.opening_tool {
        event_questions::position_for_opening_tool(connection, session, call, now)?;
    }
    if !decisions.is_empty() {
        event_questions::answers(
            connection,
            session,
            &format!("question-revision:{revision}"),
            &decisions,
            now,
        )?;
    }
    save_runtime(connection, session, state)?;
    append(
        connection,
        session,
        None,
        "question_commit",
        &Revision { revision },
    )
}

fn commit(
    connection: &Connection,
    session: &str,
    revision: Option<u64>,
) -> Result<Option<(i64, u64)>> {
    let revision = revision.map(i64::try_from).transpose()?;
    let commit = connection
        .query_row(
            "SELECT event_id, json_extract(details, '$.revision') FROM session_event
         WHERE session_id = ?1 AND kind = 'question_commit'
           AND (?2 IS NULL OR json_extract(details, '$.revision') = ?2)
         ORDER BY event_id DESC LIMIT 1",
            params![session, revision],
            |row| Ok((row.get(0)?, row.get::<_, i64>(1)?)),
        )
        .optional()?;
    commit
        .map(|(event, revision)| Ok((event, u64::try_from(revision)?)))
        .transpose()
}

pub(super) fn runtime_state(connection: &Connection, session: &str) -> Result<QuestionState> {
    let mut statement = connection.prepare_cached(
        "SELECT details FROM session_event WHERE session_id = ?1 AND kind = 'question_runtime_fact' ORDER BY event_id",
    )?;
    let mut state = QuestionState::default();
    for details in statement.query_map([session], |row| row.get::<_, String>(0))? {
        match serde_json::from_str::<RuntimeFact>(&details?)? {
            RuntimeFact::DeliveryPrepared { delivery } => state.outbox.push(delivery),
            RuntimeFact::DeliveryAcknowledged { id } => state.outbox.retain(|entry| entry.id != id),
            RuntimeFact::WaitResolved { key, questions } => {
                state.wait_results.insert(key, questions);
            }
            RuntimeFact::ContinuationChanged {
                exchange_id,
                state: continuation,
            } => {
                state.chat_continuation.insert(exchange_id, continuation);
            }
            RuntimeFact::ExecutionCancelled { exchange_id } => {
                state.cancelled_exchanges.insert(exchange_id);
            }
            RuntimeFact::ToolMessageObserved { id } => {
                state.observed_tool_messages.insert(id);
            }
        }
    }
    let continuation: Option<String> = connection
        .query_row(
            "SELECT details FROM session_event WHERE session_id = ?1
         AND kind = 'question_continuation_delivery' ORDER BY event_id DESC LIMIT 1",
            [session],
            |row| row.get(0),
        )
        .optional()?;
    state.explicit_continuation = continuation
        .as_deref()
        .map(serde_json::from_str)
        .transpose()?
        .flatten();
    let mut statement = connection.prepare_cached(
        "SELECT item_id, details FROM session_event
         WHERE event_id IN (
             SELECT MAX(event_id) FROM session_event WHERE session_id = ?1
             AND kind = 'question_clarification_delivery' GROUP BY item_id
         ) AND details != 'null' ORDER BY event_id",
    )?;
    let changes = statement.query_map([session], |row| {
        Ok((row.get::<_, String>(0)?, row.get::<_, Option<String>>(1)?))
    })?;
    for change in changes {
        let (id, details) = change?;
        if let Some(details) = details
            && let Some(message) =
                serde_json::from_str::<Option<crate::input::InputMessage>>(&details)?
        {
            ensure!(
                message.id == id,
                "clarification outbox event names another input"
            );
            state.clarification_outbox.push(message);
        }
    }
    Ok(state)
}

fn save_runtime(connection: &Connection, session: &str, state: &QuestionState) -> Result<()> {
    let previous = runtime_state(connection, session)?;
    if previous
        .explicit_continuation
        .as_ref()
        .map(|input| &input.id)
        != state.explicit_continuation.as_ref().map(|input| &input.id)
    {
        append(
            connection,
            session,
            None,
            "question_continuation_delivery",
            &state.explicit_continuation,
        )?;
    }
    let kind = "question_clarification_delivery";
    for message in &previous.clarification_outbox {
        if !state
            .clarification_outbox
            .iter()
            .any(|entry| entry.id == message.id)
        {
            append(
                connection,
                session,
                Some(&message.id),
                kind,
                &Option::<crate::input::InputMessage>::None,
            )?;
        }
    }
    for message in &state.clarification_outbox {
        if !previous
            .clarification_outbox
            .iter()
            .any(|entry| entry.id == message.id)
        {
            append(connection, session, Some(&message.id), kind, &Some(message))?;
        }
    }
    let write =
        |fact: RuntimeFact| append(connection, session, None, "question_runtime_fact", &fact);
    for delivery in &previous.outbox {
        if !state.outbox.iter().any(|entry| entry.id == delivery.id) {
            write(RuntimeFact::DeliveryAcknowledged {
                id: delivery.id.clone(),
            })?;
        }
    }
    for delivery in &state.outbox {
        if !previous.outbox.iter().any(|entry| entry.id == delivery.id) {
            write(RuntimeFact::DeliveryPrepared {
                delivery: delivery.clone(),
            })?;
        }
    }
    for (key, questions) in &state.wait_results {
        if !previous.wait_results.contains_key(key) {
            write(RuntimeFact::WaitResolved {
                key: key.clone(),
                questions: questions.clone(),
            })?;
        }
    }
    for (exchange_id, continuation) in &state.chat_continuation {
        if previous.chat_continuation.get(exchange_id) != Some(continuation) {
            write(RuntimeFact::ContinuationChanged {
                exchange_id: exchange_id.clone(),
                state: *continuation,
            })?;
        }
    }
    for exchange_id in state
        .cancelled_exchanges
        .difference(&previous.cancelled_exchanges)
    {
        write(RuntimeFact::ExecutionCancelled {
            exchange_id: exchange_id.clone(),
        })?;
    }
    for id in state
        .observed_tool_messages
        .difference(&previous.observed_tool_messages)
    {
        write(RuntimeFact::ToolMessageObserved { id: id.clone() })?;
    }
    Ok(())
}

fn append(
    connection: &Connection,
    session: &str,
    item: Option<&str>,
    kind: &str,
    details: &impl Serialize,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "question facts require a transaction"
    );
    connection.execute(
        "INSERT INTO session_event (session_id, item_id, kind, occurred_at_ms, details) VALUES (?1, ?2, ?3, ?4, ?5)",
        params![session, item, kind, crate::provider::retry::now_ms(), serde_json::to_string(details)?],
    )?;
    Ok(())
}
