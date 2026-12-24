use forge_exchange::ExchangeMetrics;
use forge_history::{
    Context, Result,
    turn::TurnKey,
    usage::{commit_report, ledger},
};
use forge_provider_api::{TurnAddress, TurnUsageReport, UsageReportId, usage::TokenUsage};
use rusqlite::Connection;

#[test]
fn usage_correction_writes_only_changed_totals() -> Result<()> {
    let mut connection = super::database(&[])?;
    connection.execute_batch(
        "BEGIN;
         INSERT INTO session (id, workspace_path, name, session_type, provider, settings,
                              deleted, created_at_ms, updated_at_ms)
         VALUES ('source', '/workspace', 'Source', 0, 'codex', '{}', 0, 1, 1);
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, workspace_path)
         VALUES (1, 'source', 1, 1, 0, '.');
         INSERT INTO exchange_summary (exchange_id) VALUES (1);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
         VALUES (1, 1, 'codex', 1, 1), (2, 1, 'codex', 1, 2), (3, 1, 'codex', 1, 3);
         CREATE TEMP TABLE amended_usage (turn_id INTEGER NOT NULL);
         CREATE TEMP TRIGGER record_usage_write AFTER UPDATE OF input_tokens ON turn
         BEGIN INSERT INTO amended_usage VALUES (NEW.id); END;
         COMMIT;",
    )?;
    let mut metrics = ExchangeMetrics::default();
    let snapshot = |id, time, amount| -> Result<_> {
        let tokens = TokenUsage {
            input: Some(amount),
            ..Default::default()
        };
        Ok(TurnUsageReport::tokens(
            UsageReportId::new(id)?,
            None,
            time,
            Some(tokens.clone()),
            Some(tokens),
            Some(amount),
        )?)
    };
    let first = snapshot("first", 10, 10)?;
    let second = snapshot("second", 30, 30)?;
    let independent = TurnUsageReport::accounting(
        UsageReportId::new("independent")?,
        40,
        Some(TokenUsage {
            input: Some(7),
            ..Default::default()
        }),
        None,
    )?;
    for (turn_id, report) in [("1", first), ("2", second), ("3", independent)] {
        apply_usage(&mut connection, &mut metrics, turn_id, &report, 3)?;
    }
    connection.execute("DELETE FROM amended_usage", [])?;
    connection.flush_prepared_statement_cache();
    super::deny_selects(&connection)?;
    let correction = snapshot("late snapshot", 20, 15)?;
    let address = apply_usage(&mut connection, &mut metrics, "1", &correction, 4)?;
    super::allow_reads(&connection)?;

    let written = connection
        .prepare("SELECT turn_id FROM amended_usage ORDER BY turn_id")?
        .query_map([], |row| row.get::<_, i64>(0))?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    assert_eq!(written, [1, 2]);
    let totals = connection
        .prepare("SELECT input_tokens FROM turn ORDER BY id")?
        .query_map([], |row| row.get::<_, i64>(0))?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    assert_eq!(totals, [15, 15, 7]);
    let reopened = ledger(&connection, "source", "1")?;
    assert!(
        reopened
            .prepare_usage_report(&address, &correction)?
            .is_none()
    );
    assert_eq!(reopened.usage().input, Some(37));
    assert_eq!(reopened.elapsed_ms, 4);
    Ok(())
}

fn apply_usage(
    connection: &mut Connection,
    metrics: &mut ExchangeMetrics,
    turn_id: &str,
    report: &TurnUsageReport,
    elapsed_ms: u64,
) -> Result<TurnAddress> {
    let turn = TurnKey {
        session_id: "source",
        exchange_id: "1",
        turn_id,
    };
    let address = super::fixture_address(turn)?;
    let mutation = metrics
        .prepare_usage_report(&address, report)?
        .context("new report")?;
    let transaction = connection.transaction()?;
    commit_report(&transaction, turn, &mutation, elapsed_ms)?;
    transaction.commit()?;
    metrics
        .apply_usage(mutation)
        .context("prepared report lost its predecessor")?;
    Ok(address)
}
