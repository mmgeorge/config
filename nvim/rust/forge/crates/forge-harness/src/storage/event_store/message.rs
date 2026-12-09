use anyhow::{Context, Result, ensure};
use forge_provider_api::{AgentMessageRole, ItemId, MessageClassification};
use rusqlite::{Connection, OptionalExtension, params};
use serde::{Deserialize, Serialize};

use crate::{
    exchange::{Exchange, ExchangeNode},
    turn::{Message, MessageKind, MessageState, StreamingMessageFinish},
};

use super::{
    activity::{ExchangeText, StreamRange, TextKind, write as display_write},
    admission::row_id,
    content,
    transcript::SourcePosition,
    turn::TurnOwner,
};

/// Preserve the item's native identity and its initial presentation classification.
#[derive(Debug, Deserialize, Serialize)]
pub(super) struct Opening {
    pub(super) native_item_id: ItemId,
    pub(super) kind: MessageKind,
    pub(super) classification: MessageClassification,
    pub(super) pending_check_ids: Vec<String>,
    pub(super) body: BodyVersion,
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

/// Hold the selected response's saved range and original opening location.
pub(super) struct SavedResponse {
    pub(super) body: StreamRange,
    pub(super) source_event_id: i64,
    pub(super) display_at_ms: i64,
}

/// Get the turn and message identity shared by every version of a message stream.
pub(super) fn display_address(stream_id: &str) -> Option<(&str, &str)> {
    let item = stream_id.strip_prefix("message:")?;
    let (turn, ordinal) = item.rsplit_once(":message:")?;
    if turn.is_empty() {
        return None;
    }
    let (item, ordinal) = if let Some((ordinal, version)) = ordinal.split_once(':') {
        uuid::Uuid::parse_str(version).ok()?;
        (item.strip_suffix(version)?.strip_suffix(':')?, ordinal)
    } else {
        (item, ordinal)
    };
    ordinal.parse::<std::num::NonZeroUsize>().ok()?;
    Some((turn, item))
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
        let event_id = self.open_body(
            connection,
            occurred_at_ms,
            kind,
            opening.body,
            opening,
            text,
        )?;
        if opening.kind.is_assistant_prose()
            && matches!(placement, Placement::Commentary)
            && !text.trim().is_empty()
        {
            let body = self.body(connection, i64::MAX)?;
            self.refresh_display_range(connection, &body.stream_id, body.byte_end)?;
        }
        Ok(event_id)
    }

    /// Journal the native message behind its canonical submitted input.
    pub(super) fn open_native_echo(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        opening: &Opening,
        text: &str,
    ) -> Result<i64> {
        ensure!(
            opening.kind == MessageKind::User,
            "native input echo must be a user message"
        );
        self.open_body(
            connection,
            occurred_at_ms,
            "native_input_echo_opened",
            opening.body,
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
            self.refresh_display_range(connection, &stream_id, body.byte_end)?;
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
        let event_id = self.event(
            connection,
            "message_text",
            occurred_at_ms,
            &BodyVersion {
                byte_end: text.len(),
            },
            Some(&stream_id),
        )?;
        self.refresh_display_range(connection, &stream_id, text.len())?;
        Ok(event_id)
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
            opening.kind.is_assistant_prose(),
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
        let event_id = self.event(
            connection,
            "message_classified",
            occurred_at_ms,
            &Classification {
                role,
                pending_check_ids: checks,
            },
            None,
        )?;
        if role == AgentMessageRole::Commentary {
            let body = self.body(connection, i64::MAX)?;
            self.refresh_display_range(connection, &body.stream_id, body.byte_end)?;
        }
        Ok(event_id)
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

    fn refresh_display_range(
        self,
        connection: &Connection,
        stream_id: &str,
        end_byte: usize,
    ) -> Result<()> {
        let exchange_id = row_id(self.turn.exchange_id)?;
        let (source_event_id, kind, details) = self
            .opening(connection)?
            .context("message display update has no introduction")?;
        if kind == "native_input_echo_opened" {
            return Ok(());
        }
        let opening: Opening = serde_json::from_str(&details)?;
        if !opening.kind.is_assistant_prose() {
            return Ok(());
        }
        let turn_id = row_id(self.turn.turn_id)?;
        let existing = connection.execute(
            "UPDATE exchange_text SET stream_id = ?4, text_end_byte = ?5
             WHERE exchange_id = ?1 AND turn_id = ?2 AND item_id = ?3",
            params![
                exchange_id,
                turn_id,
                opening.native_item_id.as_str(),
                stream_id,
                end_byte,
            ],
        )?;
        if existing == 0
            && end_byte > 0
            && match self.classification(connection, &opening)? {
                MessageClassification::Known(AgentMessageRole::Commentary) => true,
                MessageClassification::Known(AgentMessageRole::Response) => false,
                MessageClassification::Unclassified => kind == "commentary_opened",
            }
        {
            let display_at_ms = connection.query_row(
                "SELECT occurred_at_ms FROM session_event WHERE event_id = ?1",
                [source_event_id],
                |row| row.get(0),
            )?;
            retain_thought_text(
                connection,
                display_write::TurnOwner {
                    exchange_id,
                    turn_id,
                },
                &opening.native_item_id,
                TextKind::Commentary,
                SavedResponse {
                    source_event_id,
                    display_at_ms,
                    body: StreamRange {
                        stream_id: stream_id.to_owned(),
                        end_byte,
                    },
                },
            )?;
        }
        connection.execute(
            "UPDATE exchange_summary SET response_stream_id = ?3, response_text_end_byte = ?4
             WHERE exchange_id = ?1 AND response_source_event_id = ?2",
            params![exchange_id, source_event_id, stream_id, end_byte],
        )?;
        Ok(())
    }
}

/// Reconcile the display placement selected by the exchange's normal response reducer.
pub(super) fn retain_display(
    connection: &Connection,
    exchange: &Exchange,
) -> Result<Option<SavedResponse>> {
    let exchange_id = row_id(&exchange.id)?;
    let selected = exchange.response().map(|(node, _)| node.id());
    let mut response = None;
    for node in &exchange.node_list {
        let ExchangeNode::TurnContent { turn_id, .. } = node else {
            continue;
        };
        let Some(message) = exchange.message_for_node(node) else {
            continue;
        };
        if !message.kind().is_assistant_prose() {
            continue;
        }
        let turn = exchange
            .turn_by_id(turn_id)
            .context("display message has no turn")?;
        let local_turn = turn.provider().scope.turn_id.as_str();
        let owner = display_write::TurnOwner {
            exchange_id,
            turn_id: row_id(local_turn)?,
        };
        if !exchange.displays_node(node) || !message.has_visible_text {
            display_write::remove_text(connection, owner, message.provider_id().as_str())?;
            continue;
        }
        let message_owner = MessageOwner {
            turn: TurnOwner {
                session_id: &exchange.session_id,
                exchange_id: &exchange.id,
                turn_id: local_turn,
            },
            item_id: message.id(),
        };
        let source = display_source(connection, message_owner)?;
        if selected == Some(node.id()) {
            display_write::remove_text(connection, owner, message.provider_id().as_str())?;
            response = Some(source);
        } else {
            let kind = display_text_kind(exchange, node, message);
            retain_thought_text(connection, owner, message.provider_id(), kind, source)?;
        }
    }
    Ok(response)
}

fn retain_thought_text(
    connection: &Connection,
    owner: display_write::TurnOwner,
    item_id: &ItemId,
    kind: TextKind,
    source: SavedResponse,
) -> Result<()> {
    display_write::text(
        connection,
        owner,
        display_write::Introduction {
            position: SourcePosition::at(source.source_event_id),
            display_at_ms: source.display_at_ms,
        },
        &ExchangeText {
            item_id: item_id.as_str().to_owned(),
            kind,
            body: source.body,
        },
    )?;
    Ok(())
}

fn display_text_kind(exchange: &Exchange, node: &ExchangeNode, message: &Message) -> TextKind {
    if message.role() == Some(AgentMessageRole::Response)
        && !exchange.awaits_check_result(node, message)
    {
        TextKind::EarlierAnswer
    } else {
        TextKind::Commentary
    }
}

fn display_source(connection: &Connection, owner: MessageOwner<'_>) -> Result<SavedResponse> {
    let (source_event_id, display_at_ms) = connection
        .query_row(
            "SELECT event_id, occurred_at_ms FROM session_event
         WHERE session_id = ?1 AND exchange_id = ?2 AND turn_id = ?3 AND item_id = ?4
           AND kind IN ('message_opened', 'commentary_opened')",
            params![
                owner.turn.session_id,
                owner.turn.exchange_id,
                owner.turn.turn_id,
                owner.item_id
            ],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )
        .with_context(|| format!("display message {} has no retained opening", owner.item_id))?;
    let body = owner.body(connection, i64::MAX)?;
    Ok(SavedResponse {
        body: StreamRange {
            stream_id: body.stream_id,
            end_byte: body.byte_end,
        },
        source_event_id,
        display_at_ms,
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn message_history_keeps_its_pinned_extent_after_replacement() -> Result<()> {
        let mut connection = Connection::open_in_memory()?;
        super::super::schema::initialize_current(&mut connection)?;
        let transaction = connection.transaction()?;
        transaction.execute_batch(
            "INSERT INTO session (id, workspace_path, name, session_type, provider, settings, deleted, created_at_ms, updated_at_ms)
             VALUES ('source', '/workspace', 'Source', 0, 'codex', '{}', 0, 1, 1);
             INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
             VALUES (1, 'source', 1, 1, 0);
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
             VALUES (1, 1, 'codex', 1, 2);
             INSERT INTO session_event (session_id, exchange_id, turn_id, kind, occurred_at_ms)
             VALUES ('source', 1, 1, 'turn_requested', 2);",
        )?;
        let turn = TurnOwner {
            session_id: "source",
            exchange_id: "1",
            turn_id: "1",
        };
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
        message.append(&transaction, 4, "first".len(), " second")?;
        let previous = message.body(&transaction, i64::MAX)?;
        let replacement = "authoritative final answer";
        message.replace(&transaction, 5, &previous, replacement)?;
        message.classify(&transaction, 6, AgentMessageRole::Commentary, &[])?;
        message.finish(&transaction, 7, MessageState::Completed)?;

        let pinned = message.body(&transaction, opened)?;
        assert_eq!(pinned.byte_end, "first".len());
        assert_eq!(pinned.stream_id, previous.stream_id);
        assert_eq!(
            content::read_bytes(&transaction, &pinned.stream_id, 0, pinned.byte_end)?.content,
            b"first",
        );
        let current = message.body(&transaction, i64::MAX)?;
        assert_eq!(current.byte_end, replacement.len());
        assert_ne!(current.stream_id, pinned.stream_id);
        assert_eq!(
            content::read_bytes(&transaction, &current.stream_id, 0, replacement.len())?.content,
            replacement.as_bytes(),
        );
        Ok(())
    }

    #[test]
    fn saved_thought_uses_the_last_nonempty_uninterrupted_answer() -> Result<()> {
        use forge_provider_api::{
            AgentMessageStart, ItemCompletion, ItemEvent, ItemStart, MessageCompletion,
            MessageOutcome, ProviderEvent, TurnId,
        };

        let mut connection = Connection::open_in_memory()?;
        super::super::schema::initialize_current(&mut connection)?;
        let transaction = connection.transaction()?;
        transaction.execute_batch(
            "INSERT INTO session (id, workspace_path, name, session_type, provider, settings, deleted, created_at_ms, updated_at_ms)
             VALUES ('session', '.', 'Session', 0, 'mock', '{}', 0, 1, 1);
             INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
             VALUES (1, 'session', 1, 1, 0);
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
             VALUES (1, 1, 'mock', 1, 2);
             INSERT INTO session_event (session_id, exchange_id, turn_id, kind, occurred_at_ms)
             VALUES ('session', 1, 1, 'turn_requested', 2);",
        )?;
        let mut exchange = crate::storage::test::running_exchange("1");
        let mut address = crate::turn::test_support::address(&exchange, "native");
        address.scope.turn_id = TurnId::new("1")?;
        address.turn_id = address.scope.turn_id.clone();
        exchange.start_turn(address.clone(), 2)?;

        for (time, item, text, outcome) in [
            (3, "first", "Earlier answer", MessageOutcome::Completed),
            (5, "second", "Selected answer", MessageOutcome::Completed),
            (
                7,
                "abandoned",
                "Interrupted answer",
                MessageOutcome::Interrupted,
            ),
        ] {
            for (at, event) in [
                (
                    time,
                    ItemEvent::Started(ItemStart::AgentMessage(AgentMessageStart {
                        text: std::sync::Arc::new(text.to_owned()),
                        classification: MessageClassification::Known(AgentMessageRole::Response),
                    })),
                ),
                (
                    time + 1,
                    ItemEvent::Completed(ItemCompletion::AgentMessage(MessageCompletion {
                        text: std::sync::Arc::new(text.to_owned()),
                        outcome,
                    })),
                ),
            ] {
                let accepted = exchange
                    .observe_provider_evidence(
                        &address.scope.clone().into(),
                        &ProviderEvent::Item {
                            thread_id: address.thread_id.clone(),
                            turn_id: address.turn_id.clone(),
                            item_id: ItemId::new(item)?,
                            event,
                        },
                        at,
                        Vec::new(),
                    )?
                    .message
                    .context("response fixture observation was not accepted")?;
                super::super::execution::commit_message(&transaction, &exchange, at, &accepted)?;
            }
        }

        let response =
            retain_display(&transaction, &exchange)?.context("saved response is missing")?;
        assert_eq!(response.display_at_ms, 5);
        assert_eq!(
            content::read_bytes(
                &transaction,
                &response.body.stream_id,
                0,
                response.body.end_byte
            )?
            .content,
            b"Selected answer",
        );
        let rows = super::super::activity::exchange(&transaction, 1)?;
        assert_eq!(rows.len(), 1);
        let super::super::activity::Activity::Text(earlier) = &rows[0].activity else {
            panic!("earlier response must be retained in Thought");
        };
        assert_eq!(earlier.kind, TextKind::EarlierAnswer);
        assert_eq!(earlier.item_id, "first");
        Ok(())
    }
}
