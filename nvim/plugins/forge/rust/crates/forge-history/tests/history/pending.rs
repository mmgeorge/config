use forge_exchange::input::{
    InputDraft, InputIntent, InputMessage, InputPurpose, UserInputContent,
};
use forge_history::Result;
use forge_history::preferences::SessionListPreference;
use forge_history::thread::{SourceScope, status_change_list, validate_thread_archive};
use forge_provider_api::PromptInput;
use forge_provider_api::forge::{
    StatusDiffAction, StatusDiffContext, StatusDiffSource, TurnInput, TurnKind,
};

use forge_history::pending_messages::{PendingInboxes, PendingMessage};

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
    let owners = PendingInboxes::default();
    let inbox = owners.attach("recipient", Default::default());
    inbox.publish_view(PendingMessage::view("recipient", &input, None, false)?);
    let validate = |recipient| {
        validate_thread_archive(
            &connection,
            recipient,
            Some("request"),
            &owners.view_inputs(),
        )
    };
    assert!(validate("recipient").is_err());
    let input = input.with_turn(TurnInput::new(TurnKind::StatusDiff {
        input: PromptInput::Text("Fix the parser".into()),
        action: StatusDiffAction::RequestChanges,
        context: change_context(),
    }));
    inbox.publish_view(PendingMessage::view("recipient", &input, None, false)?);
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
    let transaction = connection.unchecked_transaction()?;
    transaction.execute(
        "INSERT INTO exchange (session_id, state, opened_at_ms, opening_kind, opening_input_id,
                               opening_stream_id, opening_text, opening_generated_input_json, workspace_path)
         VALUES ('recipient', 0, 1, 0, 'request', 'prompt', 'Fix the parser', ?1, '.')",
        [serde_json::to_string(&change)?],
    )?;
    transaction.execute(
        "INSERT INTO exchange_summary (exchange_id) VALUES (last_insert_rowid())",
        [],
    )?;
    transaction.commit()?;
    super::deny_event_reads(&connection)?;
    let scope = |checkout| SourceScope::Status {
        checkout,
        workspace: "repository".into(),
        base: "base".into(),
    };
    for other in [None, Some("refs/heads/B".into())] {
        assert!(status_change_list(&connection, root.path(), scope(other), &[])?.is_empty());
    }
    let links = || {
        status_change_list(
            &connection,
            root.path(),
            scope(Some("refs/heads/A".into())),
            &[],
        )
    };
    let archives = SessionListPreference::Archived;
    for session in ["discussion", "recipient"] {
        archives.set(root.path(), session, true)?;
        assert!(links()?.is_empty());
        validate_thread_archive(&connection, "recipient", Some("request"), &[])?;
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
fn acceptance_retires_only_the_addressed_live_message() -> Result<()> {
    let owners = PendingInboxes::default();
    let parent = owners.attach("parent", Default::default());
    let child = owners.attach("child", Default::default());
    let prepare = |id: &str, recipient: &str| {
        PendingMessage::prepare(
            id.into(),
            recipient.into(),
            &forge_exchange::input::ProviderInput::from_user_text(id),
        )
    };
    parent.publish(prepare("z-first", "parent")?);
    parent.publish(prepare("a-second", "parent")?);
    child.publish(prepare("z-first", "child")?);
    assert_eq!(
        parent
            .snapshot()
            .iter()
            .map(|entry| entry.id.as_str())
            .collect::<Vec<_>>(),
        ["z-first", "a-second"]
    );
    parent.remove("z-first");
    assert_eq!(parent.snapshot()[0].id, "a-second");
    assert_eq!(child.snapshot()[0].id, "z-first");
    Ok(())
}

#[test]
fn only_the_attached_owner_consumes_its_confirmed_tool_inputs() -> Result<()> {
    let owners = PendingInboxes::default();
    let pending = || {
        PendingMessage::prepare(
            "reply".into(),
            "session".into(),
            &forge_exchange::input::ProviderInput::from_user_text("Continue"),
        )
    };
    let previous = owners.attach("session", Default::default());
    previous.publish(pending()?);
    previous.hold_for_tool_confirmation("turn", "tool", vec!["reply".into()]);
    let active = owners.attach("session", Default::default());
    active.publish(pending()?);
    active.hold_for_tool_confirmation("turn", "tool", vec!["reply".into()]);

    previous.confirm_tool("turn", "tool");
    assert!(active.awaits_tool_confirmation("reply"));
    assert!(active.contains("reply"));
    active.confirm_tool("turn", "tool");
    assert!(!active.awaits_tool_confirmation("reply"));
    assert!(!active.contains("reply"));
    Ok(())
}
