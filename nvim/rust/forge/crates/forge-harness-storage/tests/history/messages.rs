use forge_harness_storage::Context;
use forge_harness_storage::content;
use forge_provider_api::{
    AgentMessageStart, ItemCompletion, ItemEvent, ItemId, ItemStart, MessageCompletion,
    MessageOutcome,
};

use forge_exchange::{
    MessagePredecessor,
    turn::{Message, MessageState},
};
use forge_harness_storage::Result;
use forge_harness_storage::message::{MessageOwner, entity::*};
use forge_provider_api::{AgentMessageRole, MessageClassification};
use rusqlite::Connection;

#[test]
fn message_writes_only_the_completed_body_without_selects()
-> std::result::Result<(), Box<dyn std::error::Error>> {
    let mut connection = database()?;
    let item_id = store_completed_message(&mut connection)?;
    let saved: (i64, i64, i64, i64, i64, String) = connection.query_row(
        "SELECT display_at_ms, kind, state, text_end_byte, finished_at_ms,
                stream_id
         FROM exchange_text",
        [],
        |row| {
            Ok((
                row.get(0)?,
                row.get(1)?,
                row.get(2)?,
                row.get(3)?,
                row.get(4)?,
                row.get(5)?,
            ))
        },
    )?;
    assert_eq!(saved, (17, 1, 1, 3, 21, format!("message:{item_id}")));
    assert_eq!(
        content::read_bytes(&connection, &saved.5, 0, usize::MAX)?.content,
        "終".as_bytes()
    );
    let mut retained = read_exchange(&connection, 1)?;
    let SavedMessageRow {
        id,
        turn_id,
        response_replaced,
        message,
    } = retained
        .pop()
        .context("expected the original saved message")?;
    assert!(retained.is_empty());
    assert_eq!((id, turn_id), (1, 1));
    assert!(!response_replaced);
    assert_eq!(message.id(), item_id);
    assert_eq!(message.provider_id().as_str(), "native-message");
    assert_eq!(message.text(), "終");
    assert_eq!(message.state(), MessageState::Completed);
    assert_eq!(message.role(), Some(AgentMessageRole::Response));
    Ok(())
}

fn store_completed_message(
    connection: &mut Connection,
) -> std::result::Result<String, Box<dyn std::error::Error>> {
    let provider_item = ItemId::new("native-message")?;
    let mut message = Message::from_provider_start(
        "1",
        1,
        &provider_item,
        &ItemStart::AgentMessage(AgentMessageStart {
            text: "aé".to_owned().into(),
            classification: MessageClassification::Known(AgentMessageRole::Response),
        }),
        Vec::new(),
        17,
    )?;
    let item_id = message.id().to_owned();
    let owner = MessageOwner {
        turn: forge_harness_storage::turn::TurnOwner {
            session_id: "session",
            exchange_id: "1",
            turn_id: "1",
        },
        item_id: &item_id,
    };
    super::deny_selects(connection)?;
    let transaction = connection.transaction()?;
    owner.open_entity(&transaction, &message)?;
    transaction.commit()?;
    super::allow_reads(connection)?;

    let partial: Option<String> =
        connection.query_row("SELECT body FROM exchange_text", [], |row| row.get(0))?;
    assert_eq!(partial, None);

    super::deny_selects(connection)?;
    let transaction = connection.transaction()?;
    message.record_provider_lifecycle(
        &ItemEvent::Completed(ItemCompletion::AgentMessage(MessageCompletion {
            text: "終".to_owned().into(),
            outcome: MessageOutcome::Completed,
        })),
        Vec::new(),
    )?;
    owner.update_entity(
        &transaction,
        21,
        MessagePredecessor {
            bytes: 7,
            sequence: 1,
            state: MessageState::Streaming,
        },
        &message,
        false,
    )?;
    transaction.commit()?;
    super::allow_reads(connection)?;

    Ok(item_id)
}

fn database() -> Result<Connection> {
    let connection = super::database(&[])?;
    connection.execute_batch(
        "BEGIN;
         INSERT INTO session (id, workspace_path, name, session_type, provider, settings, deleted,
                              created_at_ms, updated_at_ms)
         VALUES ('session', '.', 'Session', 0, 'mock', '{}', 0, 1, 1);
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, workspace_path)
         VALUES (1, 'session', 1, 1, 0, '.');
         INSERT INTO exchange_summary (exchange_id) VALUES (1);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
         VALUES (1, 1, 'mock', 1, 2);
         COMMIT;",
    )?;
    Ok(connection)
}
