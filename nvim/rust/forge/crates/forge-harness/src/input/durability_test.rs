use super::*;
use crate::provider::submission::SubmissionStore;
use anyhow::{Context, Result, ensure};
use std::sync::Arc;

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

/// Recover adopted steering from the recipient inbox after replacing the editor queue.
#[test]
fn restart_steering_transfer_survives_reopen() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut store = fixture_session(root.path(), "session")?;

    let mut exchange = parked_fixture_exchange(&mut store)?;
    let exchange_id = exchange.id.clone();
    let submissions =
        SubmissionStore::open(root.path(), Arc::new(crate::trace::open(root.path())?))?;
    let open = || SessionInputQueue::open(root.path(), "session", &submissions, root.path());
    let queue = open()?;
    for id in ["before", "clarification", "between", "follow-up", "after"] {
        queue.apply(queued_operation(id))?;
    }
    let original_exchange = crate::codec::to_value(&exchange)?;
    let selected = [
        crate::exchange::command::InputId::new("follow-up")?,
        crate::exchange::command::InputId::new("clarification")?,
    ];
    let database = crate::storage::test::raw_connection(root.path())?;
    database.execute_batch({
        "CREATE TRIGGER refuse_steering_transfer BEFORE INSERT ON pending_messages
         BEGIN SELECT RAISE(ABORT,'steering transfer refused'); END;
         CREATE TRIGGER forbid_exchange_rewrite BEFORE UPDATE ON exchange
         BEGIN SELECT RAISE(ABORT,'steering transferred through a full exchange write'); END;"
    })?;
    let update = queue.transfer_restart_steering("interrupt", &mut exchange, &selected)?;
    let error = update
        .error
        .context("steering transfer error was not reported")?;
    assert!(error.contains("steering transfer refused"));
    assert_eq!(
        queue
            .snapshot()?
            .messages
            .iter()
            .map(|message| message.id.as_str())
            .collect::<Vec<_>>(),
        ["before", "between", "after"],
    );
    assert_eq!(crate::codec::to_value(&exchange)?, original_exchange);
    assert!(exchange.input_node("clarification").is_none());
    assert!(exchange.input_nodes().next().is_none());
    database.execute_batch("DROP TRIGGER refuse_steering_transfer;")?;
    let selected = [
        crate::exchange::command::InputId::new("between")?,
        crate::exchange::command::InputId::new("before")?,
    ];
    let update = queue.transfer_restart_steering("interrupt", &mut exchange, &selected)?;
    assert!(update.error.is_none());
    drop(queue);
    let recovered = open()?.snapshot()?;
    assert!(recovered.messages.is_empty());
    use crate::storage::pending_messages::{self, PendingSource};
    let saved = pending_messages::load_for_recipient(&database, "session")?;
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
    Ok(())
}
