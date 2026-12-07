use super::{EventKind, entry, exchange_page, openings};
use crate::storage::event_store::schema;
use anyhow::Result;
use rusqlite::{Connection, params};

#[test]
fn conversation_text_reads_current_local_prose_in_display_order() -> Result<()> {
    let mut connection = database()?;
    session(&connection, "parent", None, None)?;
    let before_fork = exchange(&connection, "parent", "parent-exchange")?;
    session(&connection, "child", Some("parent"), Some(before_fork))?;
    let opening = exchange(&connection, "child", "current")?;
    exchange(&connection, "child", "rolled-back")?;
    event(
        &connection,
        "child",
        "rolled-back",
        "exchange_rolled_back",
        None,
        None,
    )?;
    let transaction = connection.transaction()?;
    for (stream, text) in [
        ("prompt", "Original"),
        ("assistant", "Reply"),
        ("steer", "Follow up"),
    ] {
        super::super::content::append(&transaction, stream, 0, text)?;
    }
    transaction.execute(
        "UPDATE session_event SET stream_id = 'prompt' WHERE event_id = ?1",
        [opening],
    )?;
    let reply = event(
        &transaction,
        "child",
        "current",
        "message_opened",
        Some("assistant"),
        Some("assistant"),
    )?;
    transaction.execute(
        "UPDATE session_event SET details = ?1 WHERE event_id = ?2",
        params![serde_json::json!({
            "native_item_id":"assistant", "kind":"assistant", "classification":{"kind":"unclassified"},
            "pending_check_ids":[], "body":{"byte_end":5}
        }).to_string(), reply],
    )?;
    let confirmed = event(
        &transaction,
        "child",
        "current",
        "steering_confirmed",
        Some("steer"),
        Some("steer"),
    )?;
    transaction.execute(
        "UPDATE session_event SET details = ?1 WHERE event_id = ?2",
        params![
            serde_json::json!({"source_event_id":reply,"before_source_event":true}).to_string(),
            confirmed
        ],
    )?;
    event(
        &transaction,
        "child",
        "current",
        "tool_opened",
        Some("tool"),
        None,
    )?;
    assert_eq!(
        super::local_conversation_lines(&transaction, "child")?,
        ["User: Original", "User: Follow up", "Assistant: Reply",]
    );
    Ok(())
}

#[test]
fn pages_visible_exchange_openings_across_a_fork_cutoff() -> Result<()> {
    let mut connection = database()?;
    session(&connection, "parent", None, None)?;
    let first = exchange(&connection, "parent", "first")?;
    let second = exchange(&connection, "parent", "second")?;
    session(&connection, "child", Some("parent"), Some(second))?;
    let hidden = exchange(&connection, "parent", "hidden")?;
    let own = exchange(&connection, "child", "own")?;
    let transaction = connection.transaction()?;

    let top = openings(&transaction, "child", None, 2)?;
    assert_eq!(
        top.entries
            .iter()
            .map(|entry| entry.event_id)
            .collect::<Vec<_>>(),
        [own, second]
    );
    assert_eq!(top.next_before_event_id, Some(second));
    let older = openings(&transaction, "child", top.next_before_event_id, 2)?;
    assert_eq!(older.entries[0].event_id, first);
    assert_eq!(older.next_before_event_id, None);
    assert!(exchange_page(&transaction, "child", hidden, None, 2).is_err());
    Ok(())
}

#[test]
fn pages_a_single_exchange_and_seeks_the_preceding_group_boundary() -> Result<()> {
    let mut connection = database()?;
    session(&connection, "source", None, None)?;
    let opening = exchange(&connection, "source", "exchange")?;
    let thought = event(
        &connection,
        "source",
        "exchange",
        "commentary_opened",
        None,
        None,
    )?;
    let mut tools = Vec::new();
    for ordinal in 0..96 {
        let item = format!("tool-{ordinal}");
        tools.push(event(
            &connection,
            "source",
            "exchange",
            "tool_opened",
            Some(&item),
            None,
        )?);
    }
    let steering = event(
        &connection,
        "source",
        "exchange",
        "steering_confirmed",
        None,
        None,
    )?;
    let final_tool = event(
        &connection,
        "source",
        "exchange",
        "tool_opened",
        Some("final"),
        None,
    )?;
    let transaction = connection.transaction()?;

    let top = exchange_page(&transaction, "source", opening, None, 1)?;
    assert_eq!(top.display.entries[0].introduction.event_id, final_tool);
    assert_eq!(top.preceding_boundary.unwrap().event_id, steering);
    let older = exchange_page(
        &transaction,
        "source",
        opening,
        Some(super::SourcePosition::at(steering)),
        2,
    )?;
    assert_eq!(
        older
            .display
            .entries
            .iter()
            .map(|entry| entry.introduction.event_id)
            .collect::<Vec<_>>(),
        [tools[95], tools[94]]
    );
    assert_eq!(
        older.display.next_before_event_id,
        Some(super::SourcePosition::at(tools[94]))
    );
    let boundary = older.preceding_boundary.unwrap();
    assert_eq!(boundary.event_id, thought);
    assert_eq!(boundary.kind, EventKind::CommentaryOpened);
    Ok(())
}

#[test]
fn inherited_tools_keep_their_position_and_resolve_late_results() -> Result<()> {
    let mut connection = database()?;
    session(&connection, "parent", None, None)?;
    let opening = exchange(&connection, "parent", "exchange")?;
    let tool = event(
        &connection,
        "parent",
        "exchange",
        "tool_opened",
        Some("tool"),
        None,
    )?;
    let question = event(
        &connection,
        "parent",
        "exchange",
        "question_opened",
        Some("question"),
        None,
    )?;
    let revision = event(
        &connection,
        "parent",
        "exchange",
        "question_revised",
        Some("question"),
        None,
    )?;
    session(&connection, "child", Some("parent"), Some(revision))?;
    event(
        &connection,
        "parent",
        "exchange",
        "question_answered",
        Some("question"),
        None,
    )?;
    event(
        &connection,
        "parent",
        "exchange",
        "tool_metadata_changed",
        Some("tool"),
        None,
    )?;
    event(
        &connection,
        "parent",
        "exchange",
        "tool_output",
        Some("tool"),
        Some("initial"),
    )?;
    let finish = event(
        &connection,
        "parent",
        "exchange",
        "tool_finished",
        Some("tool"),
        None,
    )?;
    event(
        &connection,
        "parent",
        "exchange",
        "tool_output",
        Some("tool"),
        Some("final"),
    )?;
    let hidden = event(
        &connection,
        "parent",
        "exchange",
        "tool_opened",
        Some("hidden"),
        None,
    )?;
    exchange(&connection, "child", "child-exchange")?;
    event(
        &connection,
        "child",
        "child-exchange",
        "tool_output",
        Some("tool"),
        Some("different-owner"),
    )?;
    let transaction = connection.transaction()?;

    let page = exchange_page(&transaction, "child", opening, None, 10)?;
    let [question_entry, tool_entry] = page.display.entries.as_slice() else {
        panic!("expected the visible question and tool");
    };
    assert_eq!(question_entry.introduction.event_id, question);
    assert_eq!(question_entry.revision.as_ref().unwrap().event_id, revision);
    assert_eq!(tool_entry.introduction.event_id, tool);
    assert_eq!(tool_entry.revision.as_ref().unwrap().event_id, tool);
    assert_eq!(tool_entry.tool_lifecycle.as_ref().unwrap().event_id, finish);
    assert_eq!(
        tool_entry
            .tool_output
            .as_ref()
            .unwrap()
            .stream_id
            .as_deref(),
        Some("final")
    );
    assert_eq!(
        entry(&transaction, "child", tool)?.as_ref(),
        Some(tool_entry)
    );
    assert!(entry(&transaction, "child", hidden)?.is_none());
    assert!(entry(&transaction, "child", finish)?.is_none());
    Ok(())
}

#[test]
fn positioned_question_follows_its_exact_tool_and_respects_the_fork_cutoff() -> Result<()> {
    use forge_provider_api::{
        InspectableArguments, InvocationScope, ItemId, ToolDescriptor, TurnId, control::ToolCallId,
    };

    use super::super::{
        exchange::ExchangeOwner,
        question::{self, Opening},
        tool::{ToolOpening, ToolOwner},
        turn::TurnOwner,
    };
    use crate::{
        exchange::{ExchangeState, QuestionToolCall},
        provider::ThreadOwner,
        question::{QuestionContent, QuestionDelivery, QuestionId, QuestionRequirement},
        turn::ToolKind,
    };

    for question_first in [false, true] {
        let mut connection = database()?;
        session(&connection, "source", None, None)?;
        let transaction = connection.transaction()?;
        let exchange = ExchangeOwner {
            session_id: "source",
            exchange_id: "exchange",
        }
        .open(&transaction, 1, ExchangeState::Running)?;
        let turn = TurnOwner {
            session_id: "source",
            exchange_id: "exchange",
            turn_id: "turn",
        };
        turn.request(&transaction, 2)?;
        let item = ItemId::new("normalized-ask-item")?;
        let call = QuestionToolCall::new(
            InvocationScope {
                thread_id: ThreadOwner::root("source").thread_id(),
                exchange_id: "exchange".into(),
                turn_id: TurnId::new("turn")?,
            },
            ToolCallId::new("native-ask-receipt")?,
            Some(item.clone()),
        );
        let question = QuestionId::try_from("scope".to_owned())?;
        let admit_question = || -> Result<i64> {
            question::open_from_tool(
                &transaction,
                "source",
                "exchange",
                &question,
                &Opening {
                    task_id: None,
                    phase: None,
                    requirement: QuestionRequirement::Required,
                    delivery: QuestionDelivery::ToolResult,
                    content: QuestionContent {
                        revision: 1,
                        header: "Scope".into(),
                        question: "Which scope?".into(),
                        options: Vec::new(),
                    },
                },
                &call,
                3,
            )?;
            Ok(transaction.last_insert_rowid())
        };
        let mut raw = question_first.then(|| admit_question()).transpose()?;
        let tool = ToolOwner {
            turn,
            item_id: "ask",
        }
        .open(
            &transaction,
            4,
            &ToolOpening {
                native_item_id: item.clone(),
                kind: ToolKind::ToolCall,
                descriptor: ToolDescriptor {
                    name: "question_ask".into(),
                    title: "Ask".into(),
                    semantics: Default::default(),
                    arguments: InspectableArguments::new(serde_json::Value::Null),
                },
                runtime: None,
            },
        )?;
        let unrelated = event(
            &transaction,
            "source",
            "exchange",
            "tool_opened",
            Some("unrelated"),
            None,
        )?;
        if !question_first {
            raw = Some(admit_question()?);
        }
        let raw = raw.expect("question opening");
        session(&transaction, "child", Some("source"), Some(raw))?;
        if question_first {
            question::position_for_tool(&transaction, turn, item.as_str(), tool, 5)?;
        } else {
            question::position_for_opening_tool(&transaction, "source", &call, 5)?;
        }
        let placed = transaction.last_insert_rowid();
        assert!(placed > raw);
        question::position_for_opening_tool(&transaction, "source", &call, 6)?;

        let source = exchange_page(&transaction, "source", exchange, None, 2)?;
        assert_eq!(
            source
                .display
                .entries
                .iter()
                .map(|entry| entry.introduction.event_id)
                .collect::<Vec<_>>(),
            [unrelated, placed]
        );
        assert_eq!(
            source.display.entries[1].introduction.kind,
            EventKind::QuestionPositioned
        );
        let older = exchange_page(
            &transaction,
            "source",
            exchange,
            source.display.next_before_event_id,
            2,
        )?;
        assert_eq!(
            older
                .display
                .entries
                .iter()
                .map(|entry| entry.introduction.event_id)
                .collect::<Vec<_>>(),
            [tool]
        );

        let fork = exchange_page(&transaction, "child", exchange, None, 4)?;
        assert_eq!(fork.display.entries[0].introduction.event_id, raw);
        assert_eq!(
            fork.display.entries[0].introduction.kind,
            EventKind::QuestionOpened
        );
        assert!(
            fork.display
                .entries
                .iter()
                .all(|entry| entry.introduction.event_id != placed)
        );
    }
    Ok(())
}

fn database() -> Result<Connection> {
    let mut connection = Connection::open_in_memory()?;
    schema::initialize(&mut connection, 1)?;
    Ok(connection)
}

fn session(
    connection: &Connection,
    id: &str,
    parent: Option<&str>,
    cutoff: Option<i64>,
) -> Result<()> {
    connection.execute(
        "INSERT INTO session (id, workspace_path, name, purpose, parent_id, fork_event_id,
                             provider, settings, deleted, created_at_ms, updated_at_ms)
         VALUES (?1, '.', ?1, '{}', ?2, ?3, 'codex', '{}', 0, 0, 0)",
        params![id, parent, cutoff],
    )?;
    Ok(())
}

fn exchange(connection: &Connection, owner: &str, id: &str) -> Result<i64> {
    connection.execute(
        "INSERT INTO exchange (id, session_id, state) VALUES (?1, ?2, 'open')",
        params![id, owner],
    )?;
    event(connection, owner, id, "exchange_opened", None, None)
}

fn event(
    connection: &Connection,
    owner: &str,
    exchange: &str,
    kind: &str,
    item: Option<&str>,
    stream: Option<&str>,
) -> Result<i64> {
    Ok(connection.query_row(
        "INSERT INTO session_event (session_id, exchange_id, kind, item_id, stream_id, occurred_at_ms)
         VALUES (?1, ?2, ?3, ?4, ?5, 0) RETURNING event_id",
        params![owner, exchange, kind, item, stream],
        |row| row.get(0),
    )?)
}
