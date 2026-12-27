use super::*;
use crate::history::writer::HistoryWriter;
use crate::session::provider::submission::SubmissionStore;

/// The public queue result cannot expose SQLite work that changed no rows.
#[test]
fn claiming_and_removing_an_input_needs_no_sqlite_transaction() -> Result<()> {
    use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

    let root = tempfile::tempdir()?;
    fixture_session(root.path(), "session")?;
    let submissions = SubmissionStore::open(root.path())?;
    let queue = SessionInputQueue::open(
        HistoryWriter::for_root(root.path())?,
        "session",
        false,
        &submissions,
        root.path(),
        Default::default(),
    )?;
    let queued = queue.apply(queued_operation("garden")?)?;
    let writer = crate::history::writer::HistoryWriter::for_root(root.path())?;
    writer
        .connection()?
        .authorizer(Some(|request: AuthContext<'_>| match request.action {
            AuthAction::Transaction { .. } | AuthAction::Savepoint { .. } => Authorization::Deny,
            _ => Authorization::Allow,
        }))?;

    let claim = queue
        .claim("garden", queued.upsert[0].revision, InputRoute::Turn)?
        .context("queued input was not claimed")?;
    let update = queue
        .set_status_if_current(
            "garden",
            InputMatch::Claimed(claim.message.revision),
            None,
            None,
            None,
        )?
        .context("claimed input was not removed")?;

    assert_eq!(update.removed, ["garden"]);
    assert!(queue.snapshot()?.messages.is_empty());
    Ok(())
}

/// Check admission even after the send removes the message from the queue.
pub(crate) fn has_admitted_input(queue: &SessionInputQueue, id: &str) -> Result<bool> {
    Ok(queue
        .state
        .lock()
        .map_err(|_| crate::error::HarnessError::Rejected("input queue lock poisoned".to_owned()))?
        .submitted
        .iter()
        .any(|input| input.as_str() == id))
}

fn submit(id: &str) -> Result<InputOperation> {
    Ok(InputOperation {
        id: format!("submit-{id}"),
        pause_revision: 0,
        after_pause: None,
        action: InputAction::Submit {
            message: Box::new(InputMessage::queued(crate::session::input::InputDraft {
                id: InputId::new(id)?,
                text: format!("message {id}"),
                kind: crate::session::input::InputKind::User,
                attachments: Vec::new(),
                config: None,
                can_steer: false,
            })),
        },
    })
}

#[test]
fn accepted_input_never_returns_as_failed_and_retry_preserves_identity() -> Result<()> {
    let root = tempfile::tempdir()?;
    fixture_session(root.path(), "session")?;
    let submissions = SubmissionStore::open(root.path())?;
    let input = SessionInputQueue::open(
        HistoryWriter::for_root(root.path())?,
        "session",
        false,
        &submissions,
        root.path(),
        Default::default(),
    )?;
    input.apply(submit("message")?)?;
    let claimed = input
        .claim("message", 1, InputRoute::Turn)?
        .unwrap()
        .message;
    assert!(
        input
            .claim("message", claimed.revision, InputRoute::Turn)?
            .is_none()
    );
    let failed = input.set_status(
        "message",
        Some(InputStatus::Failed),
        Some("attempt-one".into()),
        Some("not sent".into()),
    )?;
    let retry = InputOperation {
        id: "retry".into(),
        pause_revision: 0,
        after_pause: None,
        action: InputAction::Retry {
            id: InputId::new("message")?,
            revision: failed.upsert[0].revision,
        },
    };
    let retried = input.apply(retry.clone())?;
    assert!(retried.error.is_none());
    assert_eq!(retried.upsert[0].id.as_str(), "message");
    assert!(retried.upsert[0].submission_id().is_none());
    assert!(
        input
            .claim("message", retried.upsert[0].revision, InputRoute::Turn)?
            .is_some()
    );
    input.set_status(
        "message",
        Some(InputStatus::Accepted),
        Some("attempt-two".into()),
        None,
    )?;
    input.set_status(
        "message",
        Some(InputStatus::Failed),
        Some("attempt-one".into()),
        Some("late failure".into()),
    )?;
    assert_eq!(
        input.snapshot()?.messages[0].status(),
        InputStatus::Accepted
    );
    input.set_status("message", None, None, None)?;
    input.set_status(
        "message",
        Some(InputStatus::Failed),
        None,
        Some("late cancellation".into()),
    )?;
    assert!(input.snapshot()?.messages.is_empty());
    let replay = input.apply(retry)?;
    assert!(
        replay.snapshot.unwrap().messages.is_empty(),
        "old acknowledgement resurrected a delivered message"
    );
    Ok(())
}

/// Create a steering message in the order it entered the editor queue.
fn queued_operation(id: &str) -> Result<InputOperation> {
    Ok(InputOperation {
        id: format!("operation-{id}"),
        pause_revision: 0,
        after_pause: None,
        action: InputAction::Submit {
            message: Box::new(InputMessage::queued(crate::session::input::InputDraft {
                id: InputId::new(id)?,
                text: format!("draft {id}"),
                kind: InputKind::User,
                attachments: Vec::new(),
                config: None,
                can_steer: true,
            })),
        },
    })
}

fn fixture_session(root: &std::path::Path, id: &str) -> Result<crate::history::HistoryStore> {
    let mut store = crate::history::HistoryStore::open(root)?;
    if store.load_session(id)?.is_none() {
        let workspace = root.to_str().context("fixture workspace must be UTF-8")?;
        store.save_session(&crate::history::test::session(id, workspace))?;
    }
    Ok(store)
}

/// Open an exchange whose next turn can adopt queued steering.
fn waiting_exchange(store: &mut crate::history::HistoryStore) -> Result<crate::session::Exchange> {
    let mut exchange = crate::history::test::running_exchange("fixture");
    store.save_allocated_exchange_opening(&mut exchange, None, None)?;
    exchange.pause_for_restart(31)?;
    Ok(exchange)
}

/// Require the saved session before claiming input. The queue classifies a
/// repeated draft before requesting a filesystem scan, a private transition
/// the public input response does not expose.
#[tokio::test]
async fn provisional_input_replays_the_original_request_after_promotion() -> Result<()> {
    let root = tempfile::tempdir()?;
    let attachment = root.path().join("planting-notes.txt");
    let submissions = SubmissionStore::open(root.path())?;
    let queue = SessionInputQueue::open(
        HistoryWriter::for_root(root.path())?,
        "session",
        false,
        &submissions,
        root.path(),
        Default::default(),
    )?;
    queue.begin_provisional();
    let mut operation = queued_operation("garden")?;
    let InputAction::Submit { message } = &mut operation.action else {
        unreachable!("fixture submits a prompt")
    };
    message.attachments.push(attachment.clone());
    let command = CommandRequest::from_input(operation.clone(), None)?;
    let ProvisionalInput::Draft(mut draft) = queue.provisional_input(&command)? else {
        panic!("new provisional input must scan attachments");
    };
    let warnings =
        crate::session::prepare_provisional_input(&mut draft, root.path(), "session").await?;
    assert_eq!(warnings.len(), 1);

    let Some(ProvisionalInputUpdate::Applied(update)) = queue.apply_provisional(&command, draft)?
    else {
        panic!("provisional input did not apply");
    };
    assert!(update.error.is_none());
    assert!(update.upsert[0].attachments.is_empty());
    assert!(
        queue
            .claim("garden", update.upsert[0].revision, InputRoute::Turn)?
            .is_none()
    );
    fixture_session(root.path(), "session")?;
    assert!(
        queue
            .commit_provisional(|| {
                crate::error::bail!("settings changed during provider startup")
            })
            .is_err()
    );
    assert!(queue.is_provisional());
    assert!(
        queue
            .claim("garden", update.upsert[0].revision, InputRoute::Turn)?
            .is_none()
    );
    queue.commit_provisional(|| Ok(()))?;

    std::fs::write(attachment, "Sow peas in spring")?;
    let ProvisionalInput::Replay(replay) = queue.provisional_input(&command)? else {
        panic!("matching retry must replay before another attachment scan");
    };
    assert!(replay.error.is_none());
    assert_eq!(replay.operation_id, update.operation_id);
    assert_eq!(replay.snapshot.as_ref().unwrap().messages.len(), 1);

    let InputAction::Submit { message } = &mut operation.action else {
        unreachable!("fixture submits a prompt")
    };
    message.text = "Plant radishes instead".into();
    let conflict = CommandRequest::from_input(operation, None)?;
    assert!(matches!(
        queue.provisional_input(&conflict),
        Err(crate::error::HarnessError::CommandRecordError(error))
            if matches!(*error, CommandRecordError::IdentityConflict)
    ));

    let claimed = queue
        .claim("garden", update.upsert[0].revision, InputRoute::Turn)?
        .context("ready draft")?;
    assert!(claimed.message.prompt_id().is_some());
    assert!(claimed.message.attachments.is_empty());
    assert_eq!(claimed.message.text, "draft garden");
    Ok(())
}

/// Adopt locally queued drafts in order and discard them when the session closes.
#[test]
fn steering_transfers_in_order_until_session_closes() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut store = fixture_session(root.path(), "session")?;

    let mut exchange = waiting_exchange(&mut store)?;
    let exchange_id = exchange.id.clone();
    let submissions = SubmissionStore::open(root.path())?;
    let open = || {
        SessionInputQueue::open(
            HistoryWriter::for_root(root.path())?,
            "session",
            false,
            &submissions,
            root.path(),
            Default::default(),
        )
    };
    let queue = open()?;
    for id in ["before", "clarification", "between", "follow-up", "after"] {
        queue.apply(queued_operation(id)?)?;
    }
    queue.writer.attach_pending("session", &queue.pending)?;
    let selected = [InputId::new("between")?, InputId::new("before")?];
    let update = queue.transfer_restart_steering("interrupt", &mut exchange, &selected)?;
    assert!(update.error.is_none());
    use crate::history::pending_messages::PendingSource;
    let saved = queue.pending.snapshot();
    let inputs = saved.iter().map(|message| {
        let input = &message.input;
        ensure!(
            matches!(&message.source, PendingSource::Steering { exchange_id: original } if original == &exchange_id),
            "adopted input lost its original exchange"
        );
        Ok((message.id.as_str(), input.text()))
    }).collect::<Result<Vec<_>>>()?;
    assert_eq!(
        inputs,
        [
            ("between", "draft between".into()),
            ("before", "draft before".into())
        ]
    );
    queue.pending.retire();
    assert!(queue.pending.is_empty());
    assert!(open()?.snapshot()?.messages.is_empty());
    Ok(())
}

#[test]
fn waiting_exchange_transfers_an_unsent_prompt_and_its_attachment() -> Result<()> {
    use crate::attachment::{InputAttachment, PromptDraft};
    use crate::history::{insert_prompt, pending_messages, test::fixture_connection};

    let directory = tempfile::tempdir()?;
    let mut store = fixture_session(directory.path(), "session")?;
    let mut exchange = waiting_exchange(&mut store)?;

    let selection = directory.path().join("settings.txt");
    let draft = PromptDraft {
        text: "Use these settings".into(),
        attachments: vec![selection.clone()],
    };
    let transaction = fixture_connection(&store).unchecked_transaction()?;
    let prompt_id = insert_prompt(&transaction, &exchange.session_id, directory.path(), &draft)?;
    transaction.commit()?;
    let mut input = InputMessage::queued(InputDraft {
        id: InputId::new("queued-steering")?,
        text: draft.text.clone(),
        kind: InputKind::User,
        attachments: vec![selection.clone()],
        config: None,
        can_steer: true,
    });
    input.bind_prompt(prompt_id);
    let attachments = vec![InputAttachment::select(directory.path(), &selection)?];
    let adopted = exchange.prepare_unsent_steer(&input, attachments.clone(), 36)?;
    let source_start = exchange.source_node_count();
    let removed = [input];
    let writer = HistoryWriter::for_root(directory.path())?;
    let submissions = SubmissionStore::open(directory.path())?;
    let queue = SessionInputQueue::open(
        writer.clone(),
        "session",
        false,
        &submissions,
        directory.path(),
        Default::default(),
    )?;
    let transfer =
        |staged: &crate::session::Exchange| history::transfer_steering(&queue, staged, &removed, source_start);
    let error = exchange
        .commit_unsent_steering(vec![adopted.clone()], transfer)
        .expect_err("an offline session must reject adoption");
    assert!(
        format!("{error:#}").contains("steering recipient is offline"),
        "{error}"
    );
    assert!(exchange.input_node("queued-steering").is_none());
    writer.attach_pending("session", &queue.pending)?;
    exchange.commit_unsent_steering(vec![adopted], transfer)?;
    let pending = queue
        .pending
        .get("queued-steering")
        .context("adopted input was not retained")?;
    let prepared = &pending.input;
    assert_eq!(prepared.text(), draft.text);
    assert_eq!(prepared.prompt_id(), Some(prompt_id));
    assert_eq!(prepared.attachments(), attachments);
    assert!(matches!(
        &pending.source, pending_messages::PendingSource::Steering { exchange_id } if exchange_id == &exchange.id
    ));
    drop(queue);
    drop(submissions);
    drop(writer);
    drop(store);
    assert!(HistoryWriter::started(directory.path()).is_none());
    Ok(())
}
