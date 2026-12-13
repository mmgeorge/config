use anyhow::Result;
use rusqlite::Connection;

use super::{
    PendingInboxes, PendingMessage, PendingSource, enqueue, ensure_pending, load_for_recipient,
    remove,
};

#[test]
fn source_and_pending_message_commit_together() -> Result<()> {
    let mut connection = database()?;
    let pending = message("source", "parent", b"a completed check result");
    let exchange_id = connection.query_row(
        "INSERT INTO exchange (session_id, state, opened_at_ms, opening_kind)
         VALUES ('parent', 1, 1, 0) RETURNING id",
        [],
        |row| row.get::<_, i64>(0),
    )?;
    connection.execute(
        "INSERT INTO \"check\" (id, exchange_id, name, state, admitted_at_ms)
         VALUES ('source', ?1, 'check source', 1, 1)",
        [exchange_id],
    )?;
    let finish_check = |connection: &Connection| {
        connection.execute(
            "UPDATE \"check\" SET state = 2, finished_at_ms = 2 WHERE id = 'source'",
            [],
        )
    };
    let finished_at = |connection: &Connection| {
        connection.query_row(
            "SELECT finished_at_ms FROM \"check\" WHERE id = 'source'",
            [],
            |row| row.get::<_, Option<i64>>(0),
        )
    };

    connection.execute_batch(
        "CREATE TEMP TRIGGER reject_pending BEFORE INSERT ON pending_messages
         BEGIN SELECT RAISE(ABORT, 'reject pending'); END;",
    )?;
    let transaction = connection.transaction()?;
    finish_check(&transaction)?;
    let error = enqueue(&transaction, &pending).unwrap_err();
    assert!(error.to_string().contains("reject pending"));
    transaction.rollback()?;
    connection.execute("DROP TRIGGER reject_pending", [])?;
    assert_eq!(finished_at(&connection)?, None);
    assert!(load_for_recipient(&connection, "parent")?.is_empty());

    connection.execute_batch(
        "CREATE TEMP TRIGGER reject_source BEFORE UPDATE ON \"check\"
         BEGIN SELECT RAISE(ABORT, 'reject source'); END;",
    )?;
    let transaction = connection.transaction()?;
    enqueue(&transaction, &pending)?;
    let error = finish_check(&transaction).unwrap_err();
    assert!(error.to_string().contains("reject source"));
    transaction.rollback()?;
    connection.execute("DROP TRIGGER reject_source", [])?;
    assert_eq!(finished_at(&connection)?, None);
    assert!(load_for_recipient(&connection, "parent")?.is_empty());

    let transaction = connection.transaction()?;
    finish_check(&transaction)?;
    enqueue(&transaction, &pending)?;
    transaction.commit()?;
    assert_eq!(finished_at(&connection)?, Some(2));
    assert_eq!(load_for_recipient(&connection, "parent")?, [pending]);
    Ok(())
}

#[test]
fn acceptance_deletes_only_the_addressed_pending_message() -> Result<()> {
    let mut connection = database()?;
    let first = message("z-first", "parent", b"\x00first\xffsecond");
    let second = message("a-second", "parent", b"later");
    let child = message("child", "child", b"assigned prompt");
    let transaction = connection.transaction()?;
    for pending in [&first, &child, &second] {
        enqueue(&transaction, pending)?;
    }
    transaction.commit()?;

    let loaded = load_for_recipient(&connection, "parent")?;
    assert_eq!(loaded, [first, second]);
    let first = &loaded[0];
    let transaction = connection.transaction()?;
    remove(&transaction, "parent", &first.id)?;
    transaction.rollback()?;
    assert_eq!(load_for_recipient(&connection, "parent")?, loaded);

    remove(&connection, "child", &first.id)?;
    assert_eq!(load_for_recipient(&connection, "parent")?, loaded);
    remove(&connection, "parent", &first.id)?;
    remove(&connection, "parent", &first.id)?;
    assert_eq!(load_for_recipient(&connection, "parent")?, &loaded[1..]);
    assert_eq!(load_for_recipient(&connection, "child")?, [child]);
    Ok(())
}

#[test]
fn enqueue_requires_the_sources_transaction_and_preserves_duplicate_rows() -> Result<()> {
    let mut connection = database()?;
    let first = message("local-key", "parent", b"original");
    let duplicate = message("local-key", "parent", b"replacement");
    assert!(enqueue(&connection, &first).is_err());
    assert!(load_for_recipient(&connection, "parent")?.is_empty());

    let transaction = connection.transaction()?;
    enqueue(&transaction, &first)?;
    transaction.commit()?;
    let transaction = connection.transaction()?;
    assert!(enqueue(&transaction, &duplicate).is_err());
    transaction.rollback()?;
    let transaction = connection.transaction()?;
    ensure_pending(&transaction, &first)?;
    assert!(ensure_pending(&transaction, &duplicate).is_err());
    transaction.rollback()?;
    assert_eq!(load_for_recipient(&connection, "parent")?, [first]);
    Ok(())
}

/// Verify that only the original aside can claim its queue row, including after reattachment.
#[test]
fn aside_steering_claim_preserves_identity_and_exchange_ownership() -> Result<()> {
    use forge_exchange::input::{PromptId, ProviderInput};
    use forge_provider_api::forge::{SessionMessage, TurnKind};

    let mut connection = database()?;
    let owners = PendingInboxes::default();
    let parent = owners.attach(&connection, "parent", Default::default())?;
    let aside = |sender: &str| {
        ProviderInput::kind(TurnKind::SessionMessage {
            message: SessionMessage {
                from_session_id: sender.into(),
                from_session_name: "aside".into(),
                text: "Check the cache.".into(),
            },
        })
    };
    let queued = PendingMessage::prepare("send".into(), "parent".into(), &aside("child"))?;
    let transaction = connection.transaction()?;
    enqueue(&transaction, &queued)?;
    transaction.commit()?;
    owners.publish(queued);

    let prompt = PromptId::new(9)?;
    let claim = |sender: &str, exchange: &str| {
        PendingMessage::prepare_steering(
            "send".into(),
            "parent".into(),
            &aside(sender).with_authored_prompt_id(Some(prompt)),
            exchange,
        )
    };
    let steering = claim("child", "27")?;
    let transaction = connection.transaction()?;
    assert!(ensure_pending(&transaction, &claim("other", "27")?).is_err());
    ensure_pending(&transaction, &steering)?;
    ensure_pending(&transaction, &steering)?;
    assert!(ensure_pending(&transaction, &claim("child", "28")?).is_err());
    transaction.commit()?;
    owners.publish(steering);
    let restored = owners.attach(&connection, "parent", Default::default())?;
    for inbox in [parent, restored] {
        assert_eq!(inbox.pending_steer_ids("27"), ["send"]);
        assert_eq!(inbox.snapshot().len(), 1);
        assert_eq!(*inbox.get("send").unwrap(), claim("child", "27")?);
    }
    Ok(())
}

#[test]
fn replacement_owner_loads_exact_inputs_without_a_live_tool_route() -> Result<()> {
    use forge_exchange::input::{PromptId, ProviderInput};

    let mut connection = database()?;
    let owners = PendingInboxes::default();
    let parent = owners.attach(&connection, "parent", Default::default())?;
    let input = ProviderInput::from_user_text("admitted steering")
        .with_authored_prompt_id(Some(PromptId::new(9)?));
    let pending = PendingMessage::prepare_steering("send".into(), "parent".into(), &input, "27")?;
    let transaction = connection.transaction()?;
    enqueue(&transaction, &pending)?;
    assert!(parent.is_empty());
    transaction.commit()?;
    owners.publish(pending);
    parent.hold_for_tool_confirmation("turn", "tool", vec!["send".into()]);
    assert_eq!(parent.tool_confirmation_ids("turn", "tool"), ["send"]);
    assert!(parent.awaits_tool_confirmation("send"));
    parent.release_tool_confirmation("turn", "tool");
    assert!(!parent.awaits_tool_confirmation("send"));
    parent.hold_for_tool_confirmation("turn", "tool", vec!["send".into()]);
    drop(parent);

    let parent = owners.attach(&connection, "parent", Default::default())?;
    assert!(!parent.awaits_tool_confirmation("send"));
    let pending = parent.get("send").expect("committed input reappears");
    let (restored, source) = pending.decode()?.into_input_and_source()?;
    assert_eq!(restored, input);
    assert!(matches!(source, PendingSource::Steering { exchange_id } if exchange_id == "27"));

    let transaction = connection.transaction()?;
    remove(&transaction, "parent", "send")?;
    transaction.commit()?;
    owners.publish_removed("parent", "send");
    assert!(parent.is_empty());
    Ok(())
}

/// Pending inputs must survive a restart under their original, byte-for-byte envelope.
#[test]
fn pending_payload_bytes_preserve_the_separate_prompt_identity() -> Result<()> {
    use forge_exchange::input::{
        InputDraft, InputIntent, InputMessage, InputPurpose, PromptId, ProviderInput,
    };
    use forge_provider_api::forge::AgentMessage;
    let prompt = PromptId::new(9)?;
    let input = ProviderInput::from_user_text("keep").with_authored_prompt_id(Some(prompt));
    let pending = PendingMessage::prepare("id".into(), "parent".into(), &input)?;
    assert_eq!(
        String::from_utf8_lossy(&pending.payload),
        r#"{"provider":{"input":{"turn":{"kind":{"kind":"user_message","input":{"text":"keep"}}}},"source":"input","authored_prompt_id":9}}"#
    );
    assert_eq!(pending.decode()?.into_input_and_source()?.0, input);
    let message = AgentMessage {
        task_id: Some("t".into()),
        sent_at_ms: Some(33),
        from: "child".into(),
        text: String::from("keep").into(),
    };
    let pending = PendingMessage::prepare_managed_message("id".into(), "parent".into(), &message)?;
    assert_eq!(
        String::from_utf8_lossy(&pending.payload),
        r#"{"managed_message":{"task_id":"t","sent_at_ms":33,"from":"child","text":"keep"}}"#
    );
    assert!(
        matches!(pending.decode()?, super::PendingPayload::ManagedMessage(stored) if stored == message)
    );
    for (id, discussion) in [("status_change", false), ("discussion_input", true)] {
        let mut connection = database()?;
        let transaction = connection.transaction()?;
        let message = InputMessage::queued(InputDraft {
            id: "id".into(),
            text: "keep".into(),
            purpose: InputPurpose::User,
            attachments: vec![],
            config: None,
            intent: InputIntent::Queue,
        });
        super::save_view_input(&transaction, "parent", &message, Some(prompt), discussion)?;
        transaction.commit()?;
        let stored = super::load(&connection, "parent", "id")?.unwrap();
        let expected = r#"{"VIEW":{"message":{"id":"id","revision":0,"text":"keep","purpose":{"kind":"user"},"attachments":[],"config":null,"intent":"queue","delivery":"queued","route":null,"reservation":null,"submission_id":null,"error":null},"authored_prompt_id":9}}"#.replace("VIEW", id);
        assert_eq!(String::from_utf8_lossy(&stored.payload), expected);
        let restored = super::load_view_inputs(&connection, "parent")?;
        assert_eq!(restored.len(), 1);
        assert_eq!(restored[0].text, message.text);
        assert_eq!(restored[0].prompt_id(), Some(prompt));
    }
    Ok(())
}

#[expect(
    clippy::disallowed_methods,
    reason = "isolate queue tests in a disposable schema"
)]
fn database() -> Result<Connection> {
    let connection = Connection::open_in_memory()?;
    connection.pragma_update(None, "foreign_keys", true)?;
    connection.execute_batch(include_str!("../schema.sql"))?;
    for id in ["parent", "child"] {
        connection.execute(
            "INSERT INTO session (id, workspace_path, name, session_type, provider, settings,
                                  deleted, created_at_ms, updated_at_ms)
             VALUES (?1, '.', ?1, 0, 'codex', '{}', 0, 0, 0)",
            [id],
        )?;
    }
    Ok(connection)
}

fn message(id: &str, recipient_session_id: &str, payload: &[u8]) -> PendingMessage {
    PendingMessage {
        id: id.into(),
        recipient_session_id: recipient_session_id.into(),
        payload: payload.into(),
    }
}
