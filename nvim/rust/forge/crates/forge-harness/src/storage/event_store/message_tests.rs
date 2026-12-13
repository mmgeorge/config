use anyhow::Context;
use forge_harness_storage::content;
use forge_provider_api::{
    AgentMessageStart, ItemCompletion, ItemEvent, ItemId, ItemStart, MessageCompletion,
    MessageOutcome,
};
use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

use anyhow::Result;
use forge_exchange::{
    MessagePredecessor,
    turn::{Message, MessageState},
};
use forge_harness_storage::message::{MessageOwner, entity::*};
use forge_provider_api::{AgentMessageRole, MessageClassification};
use rusqlite::Connection;

#[test]
fn message_writes_only_the_completed_body_without_selects() -> Result<()> {
    let mut connection = database()?;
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
        turn: crate::storage::event_store::turn::TurnOwner {
            session_id: "session",
            exchange_id: "1",
            turn_id: "1",
        },
        item_id: &item_id,
    };
    let deny_select = |request: AuthContext<'_>| match request.action {
        AuthAction::Select => Authorization::Deny,
        _ => Authorization::Allow,
    };
    connection.authorizer(Some(deny_select))?;
    let transaction = connection.transaction()?;
    owner.open_entity(&transaction, &message)?;
    transaction.commit()?;
    connection.authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;

    let partial: Option<String> =
        connection.query_row("SELECT body FROM exchange_text", [], |row| row.get(0))?;
    assert_eq!(partial, None);

    connection.authorizer(Some(deny_select))?;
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
    connection.authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;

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

#[test]
fn resident_response_uses_the_last_nonempty_uninterrupted_answer() -> Result<()> {
    use forge_provider_api::{
        AgentMessageStart, ItemCompletion, ItemEvent, ItemStart, MessageCompletion, MessageOutcome,
        ProviderEvent, TurnId,
    };

    let mut connection = database()?;
    let transaction = connection.transaction()?;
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
            let accepted = crate::exchange::fixture::message(exchange.observe_provider_evidence(
                &address.scope.clone().into(),
                &ProviderEvent::Item {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                    item_id: ItemId::new(item)?,
                    event,
                },
                at,
                Vec::new(),
            )?)
            .context("response fixture observation was not accepted")?;
            crate::storage::event_store::commit_message(&transaction, &exchange, at, &accepted)?;
        }
    }

    let (response, display_time) = resident_response(&exchange).context("response is missing")?;
    assert_eq!(display_time, 5);
    assert_eq!(
        content::read_bytes(&transaction, &response.stream_id, 0, response.end_byte)?.content,
        b"Selected answer",
    );
    let mut statement = transaction.prepare(
        "SELECT native_item_id FROM exchange_text WHERE kind = 1 ORDER BY display_at_ms, id",
    )?;
    let answers = statement
        .query_map([], |row| row.get::<_, String>(0))?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    assert_eq!(answers, ["first", "second"]);
    Ok(())
}

fn database() -> Result<Connection> {
    let connection = Connection::open_in_memory()?;
    connection.execute_batch(crate::storage::test::SCHEMA)?;
    connection.execute_batch(
        "INSERT INTO session (id, workspace_path, name, session_type, provider, settings, deleted,
                              created_at_ms, updated_at_ms)
         VALUES ('session', '.', 'Session', 0, 'mock', '{}', 0, 1, 1);
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
         VALUES (1, 'session', 1, 1, 0);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
         VALUES (1, 1, 'mock', 1, 2);",
    )?;
    Ok(connection)
}
