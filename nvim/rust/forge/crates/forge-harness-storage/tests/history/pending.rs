use forge_exchange::input::{
    InputDraft, InputIntent, InputMessage, InputPurpose, UserInputContent,
};
use forge_harness_storage::Result;
use forge_harness_storage::preferences::SessionListPreference;
use forge_harness_storage::thread::{SourceScope, status_change_list, validate_thread_archive};
use forge_provider_api::PromptInput;
use forge_provider_api::forge::{
    StatusDiffAction, StatusDiffContext, StatusDiffSource, TurnInput, TurnKind,
};

use forge_harness_storage::pending_messages::{
    PendingInboxes, PendingMessage, PendingSource, enqueue, ensure_pending, load_for_recipient,
    remove, save_view_input,
};

#[test]
fn archive_requires_a_status_change_addressed_to_the_recipient() -> Result<()> {
    let connection = super::database(&["recipient", "other"])?;
    let input = InputMessage::queued(InputDraft {
        id: "request".into(),
        text: "Fix the parser".into(),
        purpose: InputPurpose::User,
        attachments: Vec::new(),
        config: None,
        intent: InputIntent::Queue,
    });
    save_view_input(&connection, "recipient", &input, None, false)?;
    let validate = |recipient| validate_thread_archive(&connection, recipient, Some("request"));
    assert!(validate("recipient").is_err());
    let input = input.with_turn(TurnInput::new(TurnKind::StatusDiff {
        input: PromptInput::Text("Fix the parser".into()),
        action: StatusDiffAction::RequestChanges,
        context: change_context(),
    }));
    save_view_input(&connection, "recipient", &input, None, false)?;
    assert!(validate("other").is_err());
    validate("recipient")?;
    Ok(())
}

#[test]
fn archived_discussion_or_recipient_hides_the_link_without_retracting_the_exchange() -> Result<()> {
    let root = tempfile::tempdir()?;
    let connection = super::database(&["recipient", "discussion"])?;
    let mut context = change_context();
    context.source.as_mut().unwrap().checkout = Some("refs/heads/A".into());
    let change = UserInputContent::StatusChange {
        text: "Fix the parser".into(),
        context: Box::new(context),
    };
    connection.execute(
        "INSERT INTO exchange (session_id, state, opened_at_ms, opening_kind, opening_input_id,
                               opening_stream_id, opening_text, opening_generated_input_json)
         VALUES ('recipient', 0, 1, 0, 'request', 'prompt', 'Fix the parser', ?1)",
        [serde_json::to_string(&change)?],
    )?;
    super::deny_event_reads(&connection)?;
    let scope = |checkout| SourceScope::Status {
        checkout,
        workspace: "repository".into(),
        base: "base".into(),
    };
    for other in [None, Some("refs/heads/B".into())] {
        assert!(status_change_list(&connection, root.path(), scope(other))?.is_empty());
    }
    let links = || status_change_list(&connection, root.path(), scope(Some("refs/heads/A".into())));
    let archives = SessionListPreference::Archived;
    for session in ["discussion", "recipient"] {
        archives.set(root.path(), session, true)?;
        assert!(links()?.is_empty());
        validate_thread_archive(&connection, "recipient", Some("request"))?;
        archives.set(root.path(), session, false)?;
        assert_eq!(links()?[0].input_id, "request");
    }
    Ok(())
}

fn change_context() -> StatusDiffContext {
    StatusDiffContext {
        location: "parser.rs".into(),
        excerpt: vec!["+parse()".into()],
        quote: None,
        thread: Vec::new(),
        source: Some(StatusDiffSource {
            checkout: None,
            workspace: "repository".into(),
            base: "base".into(),
            path: "parser.rs".into(),
            fingerprint: "raw:new:0".into(),
            discussion_session_id: Some("discussion".into()),
            snapshot: None,
        }),
    }
}

#[test]
fn acceptance_deletes_only_the_addressed_pending_message() -> Result<()> {
    let mut connection = super::database(&["parent", "child"])?;
    let prepare = |id: &str, recipient: &str, text: &str| {
        PendingMessage::prepare(
            id.into(),
            recipient.into(),
            &forge_exchange::input::ProviderInput::from_user_text(text),
        )
    };
    let first = prepare("z-first", "parent", "first")?;
    let second = prepare("a-second", "parent", "later")?;
    let child = prepare("child", "child", "assigned prompt")?;
    let duplicate = prepare("z-first", "parent", "replacement")?;
    assert!(enqueue(&connection, &first).is_err());
    let transaction = connection.transaction()?;
    for pending in [&first, &child, &second] {
        enqueue(&transaction, pending)?;
    }
    transaction.commit()?;

    let transaction = connection.transaction()?;
    assert!(enqueue(&transaction, &duplicate).is_err());
    ensure_pending(&transaction, &first)?;
    assert!(ensure_pending(&transaction, &duplicate).is_err());
    transaction.rollback()?;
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

/// Verify that only the original aside can claim its queue row, including after reattachment.
#[test]
fn aside_steering_claim_preserves_identity_and_exchange_ownership() -> Result<()> {
    use forge_exchange::input::{PromptId, ProviderInput};
    use forge_provider_api::forge::{SessionMessage, TurnKind};

    let mut connection = super::database(&["parent", "child"])?;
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

    let mut connection = super::database(&["parent", "child"])?;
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
