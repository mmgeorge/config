use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, Row, params};

use super::message;

pub(super) const DISPLAY_POSITION: &str = "coalesce(source_event_id, event_id)";
pub(super) const DISPLAY_RELATIVE_POSITION: &str = "source_relative_position";

/// Stable source order, separate from the introduction's visibility cutoff.
#[derive(
    Clone, Copy, Debug, Eq, Ord, PartialEq, PartialOrd, serde::Deserialize, serde::Serialize,
)]
pub(super) struct SourcePosition {
    pub(super) event_id: i64,
    pub(super) relative: i64,
    introduction_id: i64,
}

impl SourcePosition {
    /// Decode a persisted display position without resolving either event ID.
    pub(super) fn from_display_parts(
        event_id: i64,
        relative: i64,
        introduction_id: i64,
    ) -> Result<Self> {
        ensure!(
            matches!(relative, 0 | 1),
            "unknown display source position {relative}"
        );
        Ok(Self {
            event_id,
            relative,
            introduction_id,
        })
    }

    /// Get the source sequence that breaks ties at the same anchor.
    pub(super) fn introduction_id(self) -> i64 {
        self.introduction_id
    }

    pub(super) fn at(event_id: i64) -> Self {
        Self {
            event_id,
            relative: 1,
            introduction_id: event_id,
        }
    }
}

/// Get the request identity carried by a task terminal notice.
pub(super) fn task_terminal_id<'item>(session: &str, item: &'item str) -> Option<&'item str> {
    item.strip_prefix(session)?.strip_prefix(":terminal:")
}

impl crate::storage::SqliteStore {
    /// Read local conversation prose for an explicitly requested recap or name.
    pub(crate) fn indexed_conversation_lines(&self, session_id: &str) -> Result<Vec<String>> {
        self.read_snapshot(|| local_conversation_lines(&self.connection, session_id))
    }
}

fn local_conversation_lines(connection: &Connection, session_id: &str) -> Result<Vec<String>> {
    let task_visibility = task_notice_visibility("9223372036854775807");
    let mut statement = connection.prepare_cached(&format!(
        "WITH current_opening AS MATERIALIZED (
            SELECT exchange_id, event_id AS opening_event_id FROM session_event AS opening
            WHERE opening.session_id = ?1 AND opening.kind = 'exchange_opened'
              AND NOT EXISTS (SELECT 1 FROM session_event AS retired
                WHERE retired.exchange_id = opening.exchange_id AND retired.kind = 'exchange_retracted')
              AND NOT EXISTS (SELECT 1 FROM session_event AS rolled_back
                WHERE rolled_back.exchange_id = opening.exchange_id AND rolled_back.kind = 'exchange_rolled_back')
        ), conversation AS (
            SELECT visible.*, current_opening.opening_event_id, visible.event_id AS position_event_id, 1 AS source_order
            FROM current_opening JOIN session_event AS visible ON visible.event_id = current_opening.opening_event_id
            UNION ALL
            SELECT visible.*, current_opening.opening_event_id, {DISPLAY_POSITION}, {DISPLAY_RELATIVE_POSITION}
            FROM current_opening JOIN session_event AS visible ON visible.exchange_id = current_opening.exchange_id
            WHERE visible.session_id = ?1
              AND visible.kind IN ('message_opened', 'commentary_opened', 'steering_confirmed',
                                   'steering_unconfirmed', 'steering_adopted', 'task_timeline')
              AND {task_visibility}
              AND (visible.kind != 'steering_unconfirmed' OR NOT EXISTS (
                  SELECT 1 FROM session_event AS confirmed WHERE confirmed.kind = 'steering_confirmed'
                    AND confirmed.item_id = visible.item_id))
        )
        SELECT event_id, kind, item_id, details, stream_id FROM conversation ORDER BY opening_event_id, position_event_id, source_order, event_id"
    ))?;
    let mut lines = Vec::new();
    for event in statement.query_map([session_id], read_event)? {
        let event = event?;
        let (role, text) = match event.kind {
            ConversationKind::ExchangeOpened
            | ConversationKind::SteeringConfirmed
            | ConversationKind::SteeringUnconfirmed
            | ConversationKind::SteeringAdopted => (
                "User",
                match event.stream_id {
                    Some(stream) => conversation_text(connection, &stream, usize::MAX)?,
                    None => String::new(),
                },
            ),
            ConversationKind::MessageOpened | ConversationKind::CommentaryOpened => {
                let opening: message::Opening = serde_json::from_str(
                    event
                        .details
                        .as_deref()
                        .context("conversation message opening lacks its facts")?,
                )?;
                if opening.kind != crate::turn::MessageKind::Assistant {
                    continue;
                }
                let body = conversation_message_body(connection, session_id, event, opening.body)?;
                (
                    "Assistant",
                    conversation_text(connection, &body.stream_id, body.byte_end)?,
                )
            }
            ConversationKind::TaskTimeline => {
                let notice: crate::timeline::SessionEventRecord = serde_json::from_str(
                    event
                        .details
                        .as_deref()
                        .context("conversation task notice lacks its facts")?,
                )?;
                let crate::timeline::SessionEventKind::TaskStarted { prompt, .. } = notice.detail
                else {
                    continue;
                };
                ("User", prompt)
            }
        };
        lines.push(format!("{role}: {text}"));
    }
    Ok(lines)
}

fn conversation_text(connection: &Connection, stream: &str, byte_end: usize) -> Result<String> {
    if byte_end == 0 {
        return Ok(String::new());
    }
    Ok(String::from_utf8(
        super::content::read_bytes(connection, stream, 0, byte_end)?.content,
    )?)
}

fn conversation_message_body(
    connection: &Connection,
    session_id: &str,
    event: ConversationEvent,
    opening: message::BodyVersion,
) -> Result<message::MessageBody> {
    let item_id = event
        .item_id
        .context("conversation message has no item ID")?;
    let latest: Option<(String, String)> = connection
        .prepare_cached(
            "SELECT details, stream_id FROM session_event
             WHERE session_id = ?1 AND item_id = ?2 AND event_id >= ?3 AND kind = 'message_text'
             ORDER BY event_id DESC LIMIT 1",
        )?
        .query_row(params![session_id, item_id, event.event_id], |row| {
            Ok((row.get(0)?, row.get(1)?))
        })
        .optional()?;
    let (extent, stream_id) = match latest {
        Some((details, stream_id)) => (serde_json::from_str(&details)?, stream_id),
        None => (
            opening,
            event.stream_id.context("message body stream is missing")?,
        ),
    };
    Ok(message::MessageBody {
        stream_id,
        byte_end: extent.byte_end,
    })
}

fn task_notice_visibility(cutoff: &str) -> String {
    format!(
        "(visible.kind != 'task_timeline' OR (
            NOT EXISTS (SELECT 1 FROM session_event AS retired
                WHERE retired.session_id = visible.session_id AND retired.item_id = visible.item_id
                  AND retired.kind = 'task_timeline_retired' AND retired.event_id <= {cutoff})
            AND NOT EXISTS (SELECT 1 FROM session_event AS rollback
                WHERE rollback.exchange_id = visible.exchange_id
                  AND rollback.kind = 'exchange_rolled_back' AND rollback.event_id <= {cutoff})
            AND (substr(visible.item_id, 1, length(visible.session_id || ':terminal:plan_acceptance:'))
                    != visible.session_id || ':terminal:plan_acceptance:'
                OR NOT EXISTS (SELECT 1 FROM session_event AS disposition
                    WHERE disposition.session_id = visible.session_id
                      AND disposition.item_id = substr(visible.item_id, length(visible.session_id || ':terminal:') + 1)
                      AND disposition.kind = 'task_terminal_disposition' AND disposition.event_id <= {cutoff}
                      AND json_extract(disposition.details, '$.state') = 'committed'
                      AND json_type(disposition.details, '$.result.execution_started') = 'false'))
        ))"
    )
}

enum ConversationKind {
    MessageOpened,
    CommentaryOpened,
    SteeringConfirmed,
    SteeringUnconfirmed,
    SteeringAdopted,
    ExchangeOpened,
    TaskTimeline,
}

struct ConversationEvent {
    event_id: i64,
    kind: ConversationKind,
    item_id: Option<String>,
    details: Option<String>,
    stream_id: Option<String>,
}

fn read_event(row: &Row<'_>) -> rusqlite::Result<ConversationEvent> {
    let kind: String = row.get(1)?;
    let kind = match kind.as_str() {
        "message_opened" => ConversationKind::MessageOpened,
        "commentary_opened" => ConversationKind::CommentaryOpened,
        "steering_confirmed" => ConversationKind::SteeringConfirmed,
        "steering_unconfirmed" => ConversationKind::SteeringUnconfirmed,
        "steering_adopted" => ConversationKind::SteeringAdopted,
        "exchange_opened" => ConversationKind::ExchangeOpened,
        "task_timeline" => ConversationKind::TaskTimeline,
        _ => {
            return Err(rusqlite::Error::InvalidColumnType(
                1,
                kind,
                rusqlite::types::Type::Text,
            ));
        }
    };
    Ok(ConversationEvent {
        event_id: row.get(0)?,
        kind,
        item_id: row.get(2)?,
        details: row.get(3)?,
        stream_id: row.get(4)?,
    })
}

#[cfg(test)]
mod tests;
