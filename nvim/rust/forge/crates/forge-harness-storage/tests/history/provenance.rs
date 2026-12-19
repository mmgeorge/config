use forge_exchange::ExchangeState;
use forge_harness_storage::{
    Result,
    admission::{ExchangeAdmission, allocate_exchange},
    exchange::{Opening, OpeningInput},
};

#[test]
fn admitted_exchange_keeps_its_origin_after_a_session_move() -> Result<()> {
    let mut connection = super::database(&["session"])?;
    let transaction = connection.transaction()?;
    transaction.execute(
        "UPDATE session SET workspace_path = 'orchard', repository_id = 'ab' WHERE id = 'session'",
        [],
    )?;
    let exchange = allocate_exchange(
        &transaction,
        ExchangeAdmission {
            origin: &forge_harness_storage::admission::ExchangeOrigin::load(
                &transaction,
                "session",
            )?,
            session_id: "session",
            opened_at_ms: 10,
            opening: &Opening {
                ordinal: 1,
                state: ExchangeState::Running,
                prompt_id: None,
                approval_mode: None,
                access_label: None,
                input: OpeningInput::UserText,
            },
            text: None,
            input_id: None,
            question_id: None,
        },
    )?;
    transaction.commit()?;
    connection.execute(
        "UPDATE session SET workspace_path = 'nursery', repository_id = 'cd' WHERE id = 'session'",
        [],
    )?;
    let origin: (String, String) = connection.query_row(
        "SELECT workspace_path, repository_id FROM exchange WHERE id = ?1",
        [exchange.as_str()],
        |row| Ok((row.get(0)?, row.get(1)?)),
    )?;
    assert_eq!(origin, ("orchard".to_owned(), "ab".to_owned()));
    Ok(())
}
