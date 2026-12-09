use crate::{
    attachment::{InputAttachment, PromptDraft},
    input::{InputDraft, InputIntent, InputMessage, InputPurpose, SteeringTransfer},
    provider::SessionId,
    session::SessionStore,
    storage::{
        authored_insert, pending_messages,
        test::{running_exchange, session},
    },
};

use super::*;

#[test]
fn parked_exchange_transfers_an_unsent_prompt_and_its_attachment() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let mut store = SqliteStore::open(directory.path())?;
    store.save_session(&session("session", "workspace"))?;
    let mut exchange = running_exchange("adoption");
    store.save_allocated_exchange_opening(&mut exchange, None, None)?;
    exchange.pause_for_restart(35)?;

    let selection = directory.path().join("settings.txt");
    let draft = PromptDraft {
        text: "Use these settings".into(),
        attachments: vec![selection.clone()],
    };
    let transaction = store.connection.transaction()?;
    let prompt_id = authored_insert(
        &transaction,
        &SessionId::from(exchange.session_id.as_str()),
        directory.path(),
        &draft,
    )?;
    transaction.commit()?;
    let mut input = InputMessage::queued(InputDraft {
        id: "queued-steering".into(),
        text: draft.text.clone(),
        purpose: InputPurpose::User,
        attachments: vec![serde_json::to_value(&selection)?],
        config: None,
        intent: InputIntent::Auto,
    });
    input.bind_prompt(prompt_id);
    let attachments = vec![InputAttachment::select(directory.path(), &selection)?];
    let adopted = exchange.prepare_unsent_steer(&input, attachments.clone(), 36)?;
    let source_start = exchange.source_node_count();
    let removed = [(0, input)];
    let transfer = || SteeringTransfer {
        removed: &removed,
        source_start,
    };

    let writer = crate::storage::writer::HistoryWriter::for_root(directory.path())?;
    let commit_transfer = |staged: &Exchange| {
        writer.exclusive(|store| store.transfer_exchange_inputs(staged, transfer()))?
    };
    writer.connection()?.execute_batch(
        "CREATE TEMP TRIGGER refuse_adoption BEFORE INSERT ON pending_messages
         BEGIN SELECT RAISE(ABORT, 'adoption refused'); END;",
    )?;
    let error = exchange
        .commit_unsent_steering(vec![adopted.clone()], commit_transfer)
        .expect_err("trigger must reject adoption");
    assert!(
        format!("{error:#}").contains("adoption refused"),
        "{error:#}"
    );
    assert!(exchange.input_node("queued-steering").is_none());
    assert!(pending_messages::load(&store.connection, "session", "queued-steering")?.is_none());

    writer
        .connection()?
        .execute_batch("DROP TRIGGER refuse_adoption")?;
    exchange.commit_unsent_steering(vec![adopted], commit_transfer)?;
    let pending = pending_messages::load(&store.connection, "session", "queued-steering")?
        .context("adopted input was not retained")?;
    let (prepared, source) = pending.decode()?.into_input_and_source()?;
    assert_eq!(prepared.text(), draft.text);
    assert_eq!(prepared.authored_prompt_id(), Some(prompt_id));
    assert_eq!(prepared.attachments(), attachments);
    assert!(matches!(
        source, pending_messages::PendingSource::Steering { exchange_id } if exchange_id == exchange.id
    ));
    let restored =
        SqliteStore::load_transferred_steer_draft(&store.connection, "session", "queued-steering")?;
    assert_eq!(restored.text, draft.text);
    assert_eq!(restored.attachments, [serde_json::to_value(selection)?]);
    Ok(())
}
