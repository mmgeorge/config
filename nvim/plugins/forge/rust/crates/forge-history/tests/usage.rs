use forge_exchange::{Exchange, ExchangeOpening, ExchangeState};
use forge_history::{Result, turn::TurnKey, usage::commit_turn_usage};
use forge_provider_api::{TurnUsageReport, UsageReportId, usage::TokenUsage};

#[test]
fn bulk_usage_writes_only_turns_affected_by_a_cumulative_correction() -> Result<()> {
    let mut connection = super::database(&["orchard"])?;
    connection.execute_batch(
        "BEGIN;
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, workspace_path)
         VALUES (1, 'orchard', 1, 1, 0, '.');
         INSERT INTO exchange_summary (exchange_id) VALUES (1);
         COMMIT;
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
         VALUES (1, 1, 'codex', 1, 1), (2, 1, 'codex', 1, 2), (3, 1, 'codex', 1, 3);
         CREATE TEMP TABLE usage_writes (turn_id INTEGER NOT NULL);
         CREATE TEMP TRIGGER record_usage_write AFTER UPDATE OF input_tokens ON turn
         BEGIN INSERT INTO usage_writes VALUES (NEW.id); END;",
    )?;
    let mut exchange = Exchange::retained_root(
        "1".into(),
        "orchard".into(),
        1,
        "Plan the planting".into(),
        ExchangeOpening::user_text("Plan the planting".into()),
        ExchangeState::Running,
        1,
    )?;
    let address = |turn_id| {
        super::fixture_address(TurnKey {
            session_id: "orchard",
            exchange_id: "1",
            turn_id,
        })
    };
    let independent = TurnUsageReport::call(
        UsageReportId::new("independent")?,
        None,
        40,
        Some(TokenUsage {
            input: Some(7),
            ..Default::default()
        }),
        None,
    )?;
    let first = address("1")?;
    for (turn, report) in [
        (first.clone(), cumulative("first", 10, 10)?),
        (address("2")?, cumulative("second", 30, 30)?),
        (address("3")?, independent),
    ] {
        exchange.metrics.usage_report(&turn, &report)?;
    }
    save_usage(&mut connection, &exchange)?;

    connection.execute("DELETE FROM usage_writes", [])?;
    connection.flush_prepared_statement_cache();
    super::deny_selects(&connection)?;
    exchange
        .metrics
        .usage_report(&first, &cumulative("correction", 20, 15)?)?;
    save_usage(&mut connection, &exchange)?;
    super::allow_reads(&connection)?;

    let written = connection
        .prepare("SELECT turn_id FROM usage_writes ORDER BY turn_id")?
        .query_map([], |row| row.get::<_, i64>(0))?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    assert_eq!(written, [1, 2]);
    let totals = connection
        .prepare("SELECT input_tokens FROM turn ORDER BY id")?
        .query_map([], |row| row.get::<_, i64>(0))?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    assert_eq!(totals, [15, 15, 7]);
    Ok(())
}

fn save_usage(connection: &mut rusqlite::Connection, exchange: &Exchange) -> Result<()> {
    let transaction = connection.transaction()?;
    commit_turn_usage(&transaction, exchange)?;
    transaction.commit()?;
    Ok(())
}

fn cumulative(id: &str, at: i64, input: u64) -> Result<TurnUsageReport> {
    let tokens = TokenUsage {
        input: Some(input),
        ..Default::default()
    };
    Ok(TurnUsageReport::tokens(
        UsageReportId::new(id)?,
        None,
        at,
        Some(tokens.clone()),
        Some(tokens),
        Some(input),
    )?)
}
