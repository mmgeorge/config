use crate::exchange::ExchangeState;

use super::super::{
    exchange::{ExchangeOwner, Opening, OpeningText},
    schema, transcript,
};
use super::*;

#[test]
fn authored_opening_and_confirmed_steering_keep_their_original_positions() -> Result<()> {
    let mut connection = Connection::open_in_memory()?;
    schema::initialize(&mut connection, 107)?;
    let transaction = connection.transaction()?;
    transaction.execute_batch(
        "INSERT INTO session (id, workspace_path, name, purpose, provider, settings, deleted, created_at_ms, updated_at_ms)
         VALUES ('source', '/workspace', 'Source', '{}', 'mock', '{}', 0, 1, 1);
         INSERT INTO prompt (id, session_id, body_stream_id, intent, state, ordinal)
         VALUES ('initial', 'source', 'prompt:initial', 'auto', 'queued', 1),
                ('steering', 'source', 'prompt:steering', 'auto', 'queued', 2);",
    )?;
    content::append(&transaction, "prompt:initial", 0, "First question")?;
    let exchange = ExchangeOwner {
        session_id: "source",
        exchange_id: "exchange",
    };
    let opening = Opening {
        ordinal: 1,
        state: ExchangeState::Running,
        prompt_id: Some("initial".into()),
        approval_mode: None,
        access_label: None,
        input: super::super::exchange::OpeningInput::UserText,
    };
    let opening_id =
        exchange.open_with_prompt(&transaction, 2, &opening, Some(OpeningText::AuthoredPrompt))?;
    let stream: String = transaction.query_row(
        "SELECT stream_id FROM session_event WHERE event_id = ?1",
        [opening_id],
        |row| row.get(0),
    )?;
    assert_eq!(stream, "prompt:initial");

    let turn = TurnOwner {
        session_id: "source",
        exchange_id: "exchange",
        turn_id: "turn",
    };
    turn.request(&transaction, 3)?;
    let prompt_id = InputId::new("steering")?;
    let first_receipt = SubmissionId::try_from("first-steering".to_owned())?;
    let confirmed = || ConfirmedSteering {
        turn,
        prompt_id: &prompt_id,
        receipt: &first_receipt,
        dispatch: None,
    };
    let first = confirmed().retain(&transaction, 4, "Use the new values.")?;
    assert_eq!(
        confirmed().retain(&transaction, 5, "Use the new values.")?,
        first
    );
    assert!(
        confirmed()
            .retain(&transaction, 5, "Different text.")
            .is_err()
    );
    let another_receipt = SubmissionId::try_from("another-steering".to_owned())?;
    let second = ConfirmedSteering {
        receipt: &another_receipt,
        ..confirmed()
    }
    .retain(&transaction, 6, "Use the new values.")?;
    assert!(second > first);
    let page = transcript::exchange_page(&transaction, "source", opening_id, None, 2)?;
    assert_eq!(
        page.display
            .entries
            .iter()
            .map(|entry| entry.introduction.event_id)
            .collect::<Vec<_>>(),
        [second, first]
    );
    Ok(())
}
