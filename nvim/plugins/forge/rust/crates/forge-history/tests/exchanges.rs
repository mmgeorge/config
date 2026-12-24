use forge_exchange::{ExchangeOutcome, ExchangeState};
use forge_history::{Result, state_code::StateCode};

#[test]
fn close_preserves_the_original_session_and_committed_outcome() -> Result<()> {
    use forge_history::exchange::{
        ExchangeKey,
        lifecycle::{self, ExchangeCloseIntent},
    };
    let mut connection = super::database(&["source", "other"])?;
    let exchange = ExchangeKey {
        session_id: "source",
        exchange_id: "1",
    };
    let other = ExchangeKey {
        session_id: "other",
        exchange_id: "1",
    };
    connection.execute_batch(
        "BEGIN;
         INSERT INTO exchange (id,session_id,state,opened_at_ms,opening_kind, workspace_path)
         VALUES (1,'source',1,1,0, '.'),(2,'source',0,2,0, '.');
         INSERT INTO exchange_summary (exchange_id) VALUES (1), (2);
         COMMIT;",
    )?;

    super::deny_selects(&connection)?;
    let transaction = connection.transaction()?;
    let intended = ExchangeCloseIntent {
        outcome: ExchangeOutcome::Failed,
        occurred_at_ms: 5,
    };
    let interrupted = ExchangeCloseIntent {
        outcome: ExchangeOutcome::Interrupted,
        occurred_at_ms: 6,
    };
    assert!(lifecycle::write_close_intent(&transaction, other, &intended).is_err());
    lifecycle::write_close_intent(&transaction, exchange, &intended)?;
    assert!(lifecycle::write_close_intent(&transaction, exchange, &interrupted).is_err());
    lifecycle::write_close(&transaction, exchange, &intended, None)?;
    assert!(lifecycle::write_close(&transaction, exchange, &interrupted, None).is_err());
    transaction.commit()?;
    super::allow_reads(&connection)?;
    let state = |id| {
        connection.query_row("SELECT state FROM exchange WHERE id=?1", [id], |row| {
            row.get::<_, StateCode<ExchangeState>>(0)
        })
    };
    assert_eq!(state(1)?.0, ExchangeState::Failed);
    assert_eq!(state(2)?.0, ExchangeState::Queued);
    Ok(())
}
