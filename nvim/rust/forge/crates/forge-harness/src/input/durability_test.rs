use super::*;
use crate::error::{Context, Result, ensure};
use crate::provider::submission::SubmissionStore;

/// Create a steering message in the order it entered the editor queue.
fn queued_operation(id: &str) -> InputOperation {
    InputOperation {
        id: format!("operation-{id}"),
        control_revision: 0,
        after_control: None,
        action: InputAction::Submit {
            message: Box::new(InputMessage::queued(crate::input::InputDraft {
                id: id.into(),
                text: format!("draft {id}"),
                purpose: InputPurpose::User,
                attachments: Vec::new(),
                config: None,
                intent: InputIntent::Auto,
            })),
        },
    }
}

fn fixture_session(root: &std::path::Path, id: &str) -> Result<crate::storage::SqliteStore> {
    use crate::session::SessionStore;

    let mut store = crate::storage::SqliteStore::open(root)?;
    if store.load_session(id)?.is_none() {
        let workspace = root.to_str().context("fixture workspace must be UTF-8")?;
        store.save_session(&crate::storage::test::session(id, workspace))?;
    }
    Ok(store)
}

/// Prepare the resident exchange that owns the parked steering transfer.
fn parked_fixture_exchange(
    store: &mut crate::storage::SqliteStore,
) -> Result<crate::exchange::Exchange> {
    let mut exchange = crate::storage::test::running_exchange("fixture");
    store.save_allocated_exchange_opening(&mut exchange, None, None)?;
    exchange.pause_for_restart(31)?;
    Ok(exchange)
}

/// The owner's in-memory acceptance must precede the required foreign-key parent.
/// Dispatch cannot observe a draft with no durable authored identity.
#[test]
fn provisional_input_waits_for_the_committed_recipient() -> Result<()> {
    let root = tempfile::tempdir()?;
    let submissions = SubmissionStore::open(root.path())?;
    let queue = SessionInputQueue::open(root.path(), "session", false, &submissions, root.path())?;
    queue.begin_provisional();
    let operation = queued_operation("garden");
    let update = queue
        .apply_provisional(operation.clone())?
        .context("provisional queue")?;
    assert!(update.error.is_none());
    assert!(
        queue
            .claim("garden", update.upsert[0].revision, InputRoute::Turn)?
            .is_none()
    );
    assert!(
        queue
            .apply_provisional(operation)?
            .context("duplicate receipt")?
            .error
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
    let claimed = queue
        .claim("garden", update.upsert[0].revision, InputRoute::Turn)?
        .context("ready draft")?;
    assert!(claimed.message.prompt_id().is_some());
    assert_eq!(claimed.message.text, "draft garden");
    Ok(())
}

/// Adopt locally queued drafts in order and discard them when their owner closes.
#[test]
fn steering_transfer_is_local_to_the_admitting_owner() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut store = fixture_session(root.path(), "session")?;

    let mut exchange = parked_fixture_exchange(&mut store)?;
    let exchange_id = exchange.id.clone();
    let submissions = SubmissionStore::open(root.path())?;
    let open = || SessionInputQueue::open(root.path(), "session", false, &submissions, root.path());
    let queue = open()?;
    for id in ["before", "clarification", "between", "follow-up", "after"] {
        queue.apply(queued_operation(id))?;
    }
    let writer = crate::storage::writer::HistoryWriter::for_root(root.path())?;
    let inbox = writer.attach_pending("session", queue.changed.clone())?;
    let selected = [
        crate::exchange::command::InputId::new("between")?,
        crate::exchange::command::InputId::new("before")?,
    ];
    let update = queue.transfer_restart_steering("interrupt", &mut exchange, &selected)?;
    assert!(update.error.is_none());
    use crate::storage::pending_messages::PendingSource;
    let saved = inbox.snapshot();
    let inputs = saved.iter().map(|message| {
        let (input, source) = message.decode()?.into_input_and_source()?;
        ensure!(
            matches!(source, PendingSource::Steering { exchange_id: original } if original == exchange_id),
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
    writer.retire_pending("session", &inbox);
    assert!(inbox.is_empty());
    assert!(open()?.snapshot()?.messages.is_empty());
    Ok(())
}
