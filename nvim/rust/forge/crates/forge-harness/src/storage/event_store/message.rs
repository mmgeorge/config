use anyhow::{Context, Result, ensure};
use forge_provider_api::{AgentMessageRole, ItemId, MessageClassification, SubmissionId};
use rusqlite::{Connection, OptionalExtension, params};
use serde::{Deserialize, Serialize};

use crate::turn::{MessageKind, MessageState, StreamingMessageFinish};

use super::{content, turn::TurnOwner};

/// Preserve the item's native identity and its initial presentation classification.
#[derive(Debug, Deserialize, Serialize)]
pub(super) struct Opening {
    pub(super) native_item_id: ItemId,
    pub(super) kind: MessageKind,
    pub(super) classification: MessageClassification,
    pub(super) pending_check_ids: Vec<String>,
    pub(super) body: BodyVersion,
}

/// Retain the submission echoed by native user input without introducing a transcript row.
#[derive(Debug, Deserialize, Serialize)]
pub(super) struct NativeEchoOpening {
    #[serde(flatten)]
    pub(super) message: Opening,
    pub(super) submission_id: SubmissionId,
}

/// Bound the authored stream at the last visible append within a history cutoff.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(super) struct BodyVersion {
    pub(super) byte_end: usize,
}

/// Select the stream and extent of the message body at one history boundary.
#[derive(Debug, Eq, PartialEq)]
pub(super) struct MessageBody {
    pub(super) stream_id: String,
    pub(super) byte_end: usize,
}

/// Retain positive prose classification with the associated check attribution.
#[derive(Debug, Deserialize, Serialize)]
pub(super) struct Classification {
    pub(super) role: AgentMessageRole,
    pub(super) pending_check_ids: Vec<String>,
}

/// Fix placement independently of later content or classification changes.
#[derive(Clone, Copy, Debug)]
pub(super) enum Placement {
    Message,
    Commentary,
}

/// Address one message under its admitted provider turn.
#[derive(Clone, Copy, Debug)]
pub(super) struct MessageOwner<'message> {
    pub(super) turn: TurnOwner<'message>,
    pub(super) item_id: &'message str,
}

impl MessageOwner<'_> {
    /// Check the terminal edit against the committed metadata and last authored extent.
    pub(super) fn verify_streaming(
        self,
        connection: &Connection,
        edit: &StreamingMessageFinish,
    ) -> Result<()> {
        let (_, _, details) = self
            .opening(connection)?
            .context("terminal message has no opening")?;
        let opening: Opening = serde_json::from_str(&details)?;
        let classification = self.classification(connection, &opening)?;
        let extent = self.body(connection, i64::MAX)?.byte_end;
        let kind = match (opening.kind, classification) {
            (MessageKind::Unknown, MessageClassification::Known(_)) => MessageKind::Assistant,
            (kind, _) => kind,
        };
        ensure!(
            opening.native_item_id == edit.provider_id
                && kind == edit.kind
                && classification == edit.classification
                && extent == edit.bytes
                && self.lifecycle(connection, "message_finished")?.is_none(),
            "terminal message changed its retained predecessor"
        );
        Ok(())
    }

    /// Read the authoritative body reference without opening its chunks.
    pub(super) fn body(self, connection: &Connection, cutoff: i64) -> Result<MessageBody> {
        let latest: Option<(String, String)> = connection
            .query_row(
                "SELECT stream_id, details FROM session_event
             WHERE session_id = ?1 AND exchange_id = ?2 AND turn_id = ?3
                AND item_id = ?4 AND kind = 'message_text' AND event_id <= ?5
             ORDER BY event_id DESC LIMIT 1",
                params![
                    self.turn.session_id,
                    self.turn.exchange_id,
                    self.turn.turn_id,
                    self.item_id,
                    cutoff
                ],
                |row| Ok((row.get(0)?, row.get(1)?)),
            )
            .optional()?;
        if let Some((stream_id, details)) = latest {
            let BodyVersion { byte_end } = serde_json::from_str(&details)?;
            return Ok(MessageBody {
                stream_id,
                byte_end,
            });
        }
        let (opened, _, details) = self
            .opening(connection)?
            .context("message has no body opening")?;
        ensure!(
            opened <= cutoff,
            "message body is outside the requested cutoff"
        );
        let opening: Opening = serde_json::from_str(&details)?;
        Ok(MessageBody {
            stream_id: format!("message:{}", self.item_id),
            byte_end: opening.body.byte_end,
        })
    }

    /// Introduce a message once, together with its written initial content.
    pub(super) fn open(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        placement: Placement,
        opening: &Opening,
        text: &str,
    ) -> Result<i64> {
        let kind = match placement {
            Placement::Message => "message_opened",
            Placement::Commentary => "commentary_opened",
        };
        self.open_body(
            connection,
            occurred_at_ms,
            kind,
            opening.body,
            opening,
            text,
        )
    }

    /// Journal the native message behind its canonical submitted input.
    pub(super) fn open_native_echo(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        opening: &NativeEchoOpening,
        text: &str,
    ) -> Result<i64> {
        ensure!(
            opening.message.kind == MessageKind::User,
            "native input echo must be a user message"
        );
        self.open_body(
            connection,
            occurred_at_ms,
            "native_input_echo_opened",
            opening.message.body,
            opening,
            text,
        )
    }

    fn open_body(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        kind: &str,
        body: BodyVersion,
        opening: &impl Serialize,
        text: &str,
    ) -> Result<i64> {
        ensure!(
            !connection.is_autocommit(),
            "message opening requires a transaction"
        );
        ensure!(
            !self.item_id.trim().is_empty(),
            "message item identity is empty"
        );
        ensure!(
            body.byte_end == text.len(),
            "message opening does not match its body extent"
        );
        let details = serde_json::to_string(opening)?;
        let stream_id = format!("message:{}", self.item_id);
        if let Some((event_id, old_kind, previous)) = self.opening(connection)? {
            ensure!(
                old_kind == kind && previous == details,
                "message opening changed for {}",
                self.item_id
            );
            let first = content::read_bytes(connection, &stream_id, 0, text.len().max(1))?;
            ensure!(
                text.is_empty() || first.content == text.as_bytes(),
                "message opening text changed for {}",
                self.item_id
            );
            return Ok(event_id);
        }
        let event_id = connection.query_row(
            "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms, details, stream_id)
             SELECT session_id, exchange_id, turn_id, ?4, ?5, ?6, ?7, ?8
             FROM session_event WHERE session_id = ?1 AND exchange_id = ?2 AND turn_id = ?3
                 AND kind = 'turn_requested'
                 AND NOT EXISTS (SELECT 1 FROM session_event WHERE turn_id = ?3 AND kind = 'turn_finished')
             RETURNING event_id",
            params![self.turn.session_id, self.turn.exchange_id, self.turn.turn_id, self.item_id, kind, occurred_at_ms, details, stream_id],
            |row| row.get(0),
        ).optional()?.with_context(|| format!("message {} has no executing turn", self.item_id))?;
        if !text.is_empty() {
            let stored = content::append(connection, &stream_id, 0, text)?;
            ensure!(
                stored == content::AppendDisposition::Written,
                "message stream already contains text"
            );
        }
        Ok(event_id)
    }

    /// Extend the authored message and record its new byte extent in the same transaction.
    pub(super) fn append(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        byte_offset: usize,
        text: &str,
    ) -> Result<content::AppendDisposition> {
        self.require_open(connection)?;
        let stream_id = self.body(connection, i64::MAX)?.stream_id;
        let disposition = content::append(connection, &stream_id, byte_offset, text)?;
        if disposition == content::AppendDisposition::Written {
            ensure!(
                self.lifecycle(connection, "message_finished")?.is_none(),
                "message is already settled"
            );
            let body = BodyVersion {
                byte_end: byte_offset
                    .checked_add(text.len())
                    .context("message byte offset exhausted")?,
            };
            self.event(
                connection,
                "message_text",
                occurred_at_ms,
                &body,
                Some(&stream_id),
            )?;
        }
        Ok(disposition)
    }

    /// Retain authoritative replacement text without changing an earlier fork's body.
    pub(super) fn replace(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        previous: &MessageBody,
        text: &str,
    ) -> Result<i64> {
        self.require_open(connection)?;
        ensure!(
            self.lifecycle(connection, "message_finished")?.is_none(),
            "message is already settled"
        );
        ensure!(
            self.body(connection, i64::MAX)? == *previous,
            "message body predecessor changed"
        );
        let stream_id = format!("message:{}:{}", self.item_id, uuid::Uuid::new_v4());
        if !text.is_empty() {
            content::append(connection, &stream_id, 0, text)?;
        }
        self.event(
            connection,
            "message_text",
            occurred_at_ms,
            &BodyVersion {
                byte_end: text.len(),
            },
            Some(&stream_id),
        )
    }

    /// Retain the updated classification without rewriting the original display position.
    pub(super) fn classify(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        role: AgentMessageRole,
        pending_check_ids: &[String],
    ) -> Result<i64> {
        ensure!(
            !connection.is_autocommit(),
            "message classification requires a transaction"
        );
        let (_, _, details) = self
            .opening(connection)?
            .context("message has no admitted opening")?;
        let opening: Opening = serde_json::from_str(&details)?;
        ensure!(
            matches!(opening.kind, MessageKind::Unknown | MessageKind::Assistant),
            "message is not agent prose"
        );
        ensure!(
            opening.classification == MessageClassification::Unclassified,
            "message already has an initial classification"
        );
        let mut checks = opening.pending_check_ids;
        checks.extend_from_slice(pending_check_ids);
        checks.sort_unstable();
        checks.dedup();
        if let Some((event_id, previous)) = self.lifecycle(connection, "message_classified")? {
            let previous: Classification = serde_json::from_str(&previous)?;
            ensure!(
                previous.role == role && previous.pending_check_ids == checks,
                "message classification changed"
            );
            return Ok(event_id);
        }
        self.event(
            connection,
            "message_classified",
            occurred_at_ms,
            &Classification {
                role,
                pending_check_ids: checks,
            },
            None,
        )
    }

    fn classification(
        self,
        connection: &Connection,
        opening: &Opening,
    ) -> Result<MessageClassification> {
        let latest = self.lifecycle(connection, "message_classified")?;
        Ok(match latest {
            Some((_, details)) => {
                MessageClassification::Known(serde_json::from_str::<Classification>(&details)?.role)
            }
            None => opening.classification,
        })
    }

    /// Record the terminal message state, returning existing evidence on exact retry.
    pub(super) fn finish(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        state: MessageState,
    ) -> Result<i64> {
        self.require_open(connection)?;
        ensure!(
            state != MessageState::Streaming,
            "streaming is not a message outcome"
        );
        if let Some((event_id, previous)) = self.lifecycle(connection, "message_finished")? {
            ensure!(
                serde_json::from_str::<MessageState>(&previous)? == state,
                "message outcome changed"
            );
            return Ok(event_id);
        }
        self.event(connection, "message_finished", occurred_at_ms, &state, None)
    }

    fn require_open(self, connection: &Connection) -> Result<()> {
        ensure!(
            !connection.is_autocommit(),
            "message update requires a transaction"
        );
        ensure!(
            self.opening(connection)?.is_some(),
            "message {} has no admitted owner",
            self.item_id
        );
        Ok(())
    }

    fn opening(self, connection: &Connection) -> Result<Option<(i64, String, String)>> {
        let visible = connection.query_row(
            "SELECT event_id, kind, details FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
                 AND turn_id = ?3 AND item_id = ?4 AND kind IN ('message_opened', 'commentary_opened')",
            params![self.turn.session_id, self.turn.exchange_id, self.turn.turn_id, self.item_id],
            |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
        ).optional()?;
        if visible.is_some() {
            return Ok(visible);
        }
        Ok(connection.query_row(
            "SELECT event_id, kind, details FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
                 AND turn_id = ?3 AND item_id = ?4 AND kind = 'native_input_echo_opened'",
            params![self.turn.session_id, self.turn.exchange_id, self.turn.turn_id, self.item_id],
            |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
        ).optional()?)
    }

    pub(super) fn lifecycle(
        self,
        connection: &Connection,
        kind: &str,
    ) -> Result<Option<(i64, String)>> {
        self.lifecycle_through(connection, kind, i64::MAX)
    }

    /// Get the latest classification or finish visible at the inclusive history boundary.
    pub(super) fn lifecycle_through(
        self,
        connection: &Connection,
        kind: &str,
        cutoff: i64,
    ) -> Result<Option<(i64, String)>> {
        Ok(connection
            .query_row(
                "SELECT event_id, details FROM session_event WHERE session_id = ?1 AND item_id = ?2
                 AND exchange_id = ?4 AND turn_id = ?5
                 AND kind IN ('message_finished', 'message_classified') AND kind = ?3 AND event_id <= ?6
                 ORDER BY event_id DESC LIMIT 1",
                params![self.turn.session_id, self.item_id, kind, self.turn.exchange_id, self.turn.turn_id, cutoff],
                |row| Ok((row.get(0)?, row.get(1)?)),
            )
            .optional()?)
    }

    fn event(
        self,
        connection: &Connection,
        kind: &str,
        occurred_at_ms: i64,
        details: &impl Serialize,
        stream_id: Option<&str>,
    ) -> Result<i64> {
        Ok(connection.query_row(
            "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms, details, stream_id)
             VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8) RETURNING event_id",
            params![self.turn.session_id, self.turn.exchange_id, self.turn.turn_id, self.item_id, kind, occurred_at_ms, serde_json::to_string(details)?, stream_id],
            |row| row.get(0),
        )?)
    }
}

#[cfg(test)]
mod tests {
    use crate::exchange::ExchangeState;

    use super::super::{exchange::ExchangeOwner, transcript};
    use super::*;

    #[test]
    fn inherited_message_uses_the_committed_extent_at_its_cutoff() -> Result<()> {
        let mut connection = Connection::open_in_memory()?;
        super::super::schema::initialize(&mut connection, 107)?;
        let transaction = connection.transaction()?;
        transaction.execute_batch(
            "INSERT INTO session (id, workspace_path, name, purpose, provider, settings, deleted, created_at_ms, updated_at_ms)
             VALUES ('source', '/workspace', 'Source', '{}', 'codex', '{}', 0, 1, 1),
                    ('child', '/workspace', 'Child', '{}', 'codex', '{}', 0, 1, 1);",
        )?;
        let exchange = ExchangeOwner {
            session_id: "source",
            exchange_id: "exchange",
        };
        let exchange_opened = exchange.open(&transaction, 1, ExchangeState::Running)?;
        let turn = TurnOwner {
            session_id: "source",
            exchange_id: "exchange",
            turn_id: "turn",
        };
        turn.request(&transaction, 2)?;
        let message = MessageOwner {
            turn,
            item_id: "message",
        };
        let opening = Opening {
            native_item_id: ItemId::new("native")?,
            kind: MessageKind::Assistant,
            classification: MessageClassification::Unclassified,
            pending_check_ids: vec![],
            body: BodyVersion {
                byte_end: "first".len(),
            },
        };
        let opened = message.open(&transaction, 3, Placement::Commentary, &opening, "first")?;
        transaction.execute(
            "UPDATE session SET parent_id = 'source', fork_event_id = ?1 WHERE id = 'child'",
            [opened],
        )?;
        message.append(&transaction, 4, "first".len(), " second")?;
        let previous = message.body(&transaction, i64::MAX)?;
        let replacement = "authoritative final answer";
        message.replace(&transaction, 5, &previous, replacement)?;
        message.classify(&transaction, 6, AgentMessageRole::Commentary, &[])?;
        message.finish(&transaction, 7, MessageState::Completed)?;

        let page = transcript::exchange_page(&transaction, "child", exchange_opened, None, 1)?;
        let inherited = page.display.entries[0]
            .message_body
            .as_ref()
            .context("missing inherited body")?;
        assert_eq!(inherited.byte_end, "first".len());
        assert_eq!(inherited.stream_id, previous.stream_id);
        assert!(page.display.entries[0].revision.is_none());
        let page = transcript::exchange_page(&transaction, "source", exchange_opened, None, 1)?;
        assert_eq!(page.display.entries[0].introduction.event_id, opened);
        let current = page.display.entries[0]
            .message_body
            .as_ref()
            .context("missing current body")?;
        assert_eq!(current.byte_end, replacement.len());
        assert_ne!(current.stream_id, inherited.stream_id);
        assert_eq!(
            content::read_bytes(&transaction, &current.stream_id, 0, replacement.len())?.content,
            replacement.as_bytes(),
        );
        assert!(page.display.entries[0].revision.is_some());
        Ok(())
    }
}
