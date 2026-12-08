use anyhow::{Context, Result, ensure};
use forge_provider_api::forge::RecoveredDelivery;
use rusqlite::{Connection, params};

use super::{
    admission::row_id,
    check::{self, CheckOwner},
    content,
    delivery::{Delivery, RecipientDelivery, Source, Transition},
    exchange::ExchangeOwner,
};
use crate::storage::objects::ObjectStore;

/// Preserve collected results not proven consumed by a turn.
pub(super) fn capture_checks(
    connection: &Connection,
    objects: &ObjectStore,
    owner: ExchangeOwner<'_>,
) -> Result<()> {
    for run_id in check::record::replayable_results(connection, owner)? {
        let consumed: bool = connection.query_row(
            "SELECT EXISTS (
                SELECT 1 FROM session_event AS result
                JOIN session_event AS accepted ON accepted.event_id =
                    json_extract(result.details, '$.acknowledgement_event_id')
                WHERE result.session_id = ?1 AND result.exchange_id = ?2
                  AND result.item_id = ?3 AND result.kind = 'check_result_delivered'
                  AND (json_extract(accepted.details, '$.consumed') = 1 OR EXISTS (
                      SELECT 1 FROM session_event AS consumed
                      WHERE consumed.session_id = accepted.session_id
                        AND consumed.exchange_id = accepted.exchange_id
                        AND consumed.turn_id = accepted.turn_id
                        AND consumed.item_id = accepted.item_id
                        AND consumed.kind = 'generated_check_input_consumed'
                  ))
             )",
            params![owner.session_id, owner.exchange_id, run_id],
            |row| row.get(0),
        )?;
        if consumed {
            continue;
        }
        let run = check::record::current(
            connection,
            CheckOwner {
                exchange: owner,
                check_id: &run_id,
            },
        )?
        .context("recovered check has no saved row")?
        .load_result(connection, objects, owner)?
        .context("recovered check has no saved result")?;
        let result = crate::checks::completion::result(&run, owner.exchange_id);
        retain(
            connection,
            owner.session_id,
            &format!("check-result:{run_id}"),
            &serde_json::to_string(&result)?,
        )?;
    }
    Ok(())
}

/// Settle detached inbox entries, preserving information but not continuation commands.
pub(super) fn capture_deliveries(
    connection: &Connection,
    session: &str,
    deliveries: &[Delivery],
    now_ms: i64,
) -> Result<()> {
    for delivery in deliveries {
        let payload = match &delivery.opening.source {
            Source::ChildReport { child_exchange_id } => {
                let (source, outcome, stream, end): (String, i64, Option<String>, Option<usize>) =
                    connection.query_row(
                        "SELECT exchange.session_id, exchange_summary.exchange_outcome,
                                response_stream_id, response_text_end_byte
                         FROM exchange_summary JOIN exchange ON exchange.id = exchange_summary.exchange_id
                         WHERE exchange.id = ?1", [row_id(child_exchange_id.as_str())?],
                        |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?, row.get(3)?)),
                    )?;
                let response = match (stream, end) {
                    (Some(stream), Some(end)) if end > 0 => Some(String::from_utf8(
                        content::read_bytes(connection, &stream, 0, end)?.content,
                    )?),
                    (None, None) | (Some(_), Some(0)) => None,
                    _ => anyhow::bail!("recovered child report has an incomplete response range"),
                };
                Some(serde_json::json!({
                    "kind": "child_report", "session_id": source,
                    "exchange_id": child_exchange_id.as_str(), "outcome": outcome, "response": response,
                }).to_string())
            }
            Source::ChildCancellation => Some(
                serde_json::json!({
                    "kind": "child_cancellation", "exchange_id": delivery.opening.operation_id,
                })
                .to_string(),
            ),
            Source::ChildMessage { sender_session_id } => Some(
                serde_json::json!({
                    "kind": "agent_message", "sender_session_id": sender_session_id,
                    "recipient_session_id": session, "message": stream_text(connection, delivery)?,
                })
                .to_string(),
            ),
            Source::QuestionAnswer { question_ids } => Some(
                serde_json::json!({
                    "kind": "question_reply", "question_ids": question_ids,
                    "reply": stream_text(connection, delivery)?,
                })
                .to_string(),
            ),
            Source::Continuation => {
                super::prompt::generated::recovered_clarification(connection, delivery)?
            }
            Source::CheckResult { .. } => None,
        };
        let id = &delivery.identity.delivery_id;
        if let Some(payload) = payload {
            retain(connection, session, id, &payload)?;
        }
        RecipientDelivery {
            session_id: session,
            delivery_id: id,
        }
        .transition(
            connection,
            now_ms,
            delivery.latest_event_id,
            Transition::Retire,
        )?;
    }
    Ok(())
}

fn stream_text(connection: &Connection, delivery: &Delivery) -> Result<String> {
    let Some(stream) = delivery.stream_id.as_deref() else {
        return Ok(String::new());
    };
    Ok(content::read_characters(connection, stream, 0, usize::MAX)?.content)
}

/// Preserve admitted steering without a corresponding native confirmation.
pub(super) fn capture_steering(connection: &Connection, owner: ExchangeOwner<'_>) -> Result<()> {
    let mut query = connection.prepare_cached(
        "SELECT requested.item_id, requested.stream_id
         FROM session_event AS requested
         WHERE requested.session_id = ?1 AND requested.exchange_id = ?2
           AND requested.kind = 'steering_requested'
           AND NOT EXISTS (
               SELECT 1 FROM session_event AS confirmed
               WHERE confirmed.session_id = requested.session_id
                 AND confirmed.exchange_id = requested.exchange_id
                 AND confirmed.item_id = requested.item_id
                 AND confirmed.kind = 'steering_confirmed'
           ) ORDER BY requested.event_id",
    )?;
    for row in query.query_map(params![owner.session_id, owner.exchange_id], |row| {
        Ok((row.get::<_, String>(0)?, row.get::<_, String>(1)?))
    })? {
        let (id, stream) = row?;
        let input: crate::provider::ProviderInput = serde_json::from_str(
            &content::read_characters(connection, &stream, 0, usize::MAX)?.content,
        )?;
        if input.turn().user_input().is_none() {
            continue;
        }
        let payload = serde_json::json!({
            "kind": "user_steering", "exchange_id": owner.exchange_id,
            "text": input.text(), "attachments": input.attachments(),
        });
        retain(connection, owner.session_id, &id, &payload.to_string())?;
    }
    Ok(())
}

/// Save evidence before retiring the original delivery.
pub(super) fn retain(
    connection: &Connection,
    session: &str,
    id: &str,
    payload: &str,
) -> Result<()> {
    connection.execute(
        "INSERT INTO session_recovery (session_id, item_id, payload) VALUES (?1, ?2, ?3)
         ON CONFLICT (session_id, item_id) DO NOTHING",
        params![session, id, payload],
    )?;
    Ok(())
}

/// Read the recovery packet only for the first turn of a new exchange.
pub(super) fn opening_packet(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
) -> Result<Vec<RecoveredDelivery>> {
    let mut query = connection.prepare_cached(
        "SELECT item_id, payload FROM session_recovery
         WHERE session_id = ?1 AND turn_id IS NULL
         AND NOT EXISTS (SELECT 1 FROM turn WHERE exchange_id = ?2)
         ORDER BY rowid",
    )?;
    Ok(query
        .query_map(
            params![owner.session_id, row_id(owner.exchange_id)?],
            |row| {
                Ok(RecoveredDelivery {
                    id: row.get(0)?,
                    content: row.get(1)?,
                })
            },
        )?
        .collect::<rusqlite::Result<_>>()?)
}

/// Bind the packet to the turn that durably recorded it, before dispatch.
pub(super) fn claim(
    connection: &Connection,
    session: &str,
    turn: &str,
    packet: &[RecoveredDelivery],
) -> Result<()> {
    for item in packet {
        let changed = connection.execute(
            "UPDATE session_recovery SET turn_id = ?3
             WHERE session_id = ?1 AND item_id = ?2 AND turn_id IS NULL AND payload = ?4",
            params![session, item.id, row_id(turn)?, item.content],
        )?;
        ensure!(
            changed == 1,
            "recovery delivery {} changed during admission",
            item.id
        );
    }
    Ok(())
}

/// Clear only input acknowledged for this provider turn.
pub(super) fn acknowledge(connection: &Connection, session: &str, turn: &str) -> Result<()> {
    connection.execute(
        "DELETE FROM session_recovery WHERE session_id = ?1 AND turn_id = ?2",
        params![session, row_id(turn)?],
    )?;
    Ok(())
}

/// Release an unconfirmed packet when its claiming exchange closes.
pub(super) fn release(connection: &Connection, owner: ExchangeOwner<'_>) -> Result<()> {
    connection
        .execute(
            "UPDATE session_recovery SET turn_id = NULL WHERE session_id = ?1
         AND turn_id IN (SELECT id FROM turn WHERE exchange_id = ?2)",
            params![owner.session_id, row_id(owner.exchange_id)?],
        )
        .context("release recovery packet at exchange close")?;
    Ok(())
}
