use crate::exchange::ExchangeState;
use crate::provider::{ProviderInput, ThreadOwner};

use super::super::{
    activity,
    exchange::{ExchangeOwner, Opening, OpeningText},
    schema,
};
use super::*;

#[test]
fn authored_opening_and_confirmed_steering_keep_their_original_positions() -> Result<()> {
    let mut connection = Connection::open_in_memory()?;
    schema::initialize_current(&mut connection)?;
    let transaction = connection.transaction()?;
    transaction.execute_batch(
        "INSERT INTO session (id, workspace_path, name, session_type, provider, settings, deleted, created_at_ms, updated_at_ms)
         VALUES ('source', '/workspace', 'Source', 0, 'mock', '{}', 0, 1, 1);
         INSERT INTO prompt (id, session_id, recall_eligible) VALUES (1, 'source', 1);",
    )?;
    content::append(&transaction, "prompt:1", 0, "First question")?;
    let exchange = ExchangeOwner {
        session_id: "source",
        exchange_id: "1",
    };
    let opening = Opening {
        ordinal: 1,
        state: ExchangeState::Running,
        prompt_id: Some("1".into()),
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
    assert_eq!(stream, "prompt:1");

    transaction.execute_batch(
        "INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms) VALUES (1, 1, 'mock', 1, 3);
         INSERT INTO session_event (session_id, exchange_id, turn_id, kind, occurred_at_ms)
         VALUES ('source', 1, 1, 'turn_requested', 3);",
    )?;
    let turn = TurnOwner {
        session_id: "source",
        exchange_id: "1",
        turn_id: "1",
    };
    let scope = InvocationScope {
        thread_id: ThreadOwner::root("source").into(),
        exchange_id: "1".into(),
        turn_id: forge_provider_api::TurnId::new("1")?,
    };
    let prompt_id = InputId::new("steering")?;
    let input = ProviderInput::from_user_text("Use the new values.");
    let first_admission =
        admitted_input::admit_steering(&transaction, &scope, prompt_id.as_str(), 3, &input)?;
    let confirmed = || ConfirmedSteering {
        input: InputObservation {
            turn,
            input_id: prompt_id.as_str(),
            steer_admission_event_id: Some(first_admission),
        },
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
    let second_admission =
        admitted_input::admit_steering(&transaction, &scope, prompt_id.as_str(), 5, &input)?;
    let second = ConfirmedSteering {
        input: InputObservation {
            steer_admission_event_id: Some(second_admission),
            ..confirmed().input
        },
        ..confirmed()
    }
    .retain(&transaction, 6, "Use the new values.")?;
    assert!(second > first);
    let retained: (String, String) = transaction.query_row(
        "SELECT item_id, details FROM session_event WHERE event_id = ?1",
        [first_admission],
        |row| Ok((row.get(0)?, row.get(1)?)),
    )?;
    assert_eq!(retained.0, prompt_id.as_str());
    assert_eq!(
        serde_json::from_str::<serde_json::Value>(&retained.1)?
            .as_object()
            .context("steer admission details")?
            .keys()
            .map(String::as_str)
            .collect::<Vec<_>>(),
        ["prompt_id"],
    );
    assert_eq!(
        activity::exchange(&transaction, 1)?
            .iter()
            .map(|entry| entry.position.event_id)
            .collect::<Vec<_>>(),
        [first, second]
    );
    Ok(())
}
