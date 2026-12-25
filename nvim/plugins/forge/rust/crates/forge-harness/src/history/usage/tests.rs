use crate::error::{Context, Result};
use crate::history::HistoryStore;
use crate::session::Exchange;
use forge_provider_api::usage::TokenUsage;
use forge_provider_api::{ProviderEvent, TurnAddress, TurnEvent, TurnUsageReport, UsageReportId};
use rusqlite::hooks::{AuthAction, AuthContext, Authorization};
use rusqlite::Connection;

/// A reattached session must read the usage ledger even when transcript reads are forbidden.
/// The SQLite authorizer isolates this boundary from other reads during session opening.
#[test]
fn reopening_bulk_usage_restores_corrections_without_transcript_reads() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut store = HistoryStore::open(root.path())?;
    store.save_session(&super::super::test::session("session", "D:/work"))?;
    let mut exchange = super::super::test::running_exchange("orchard");
    store.save_allocated_exchange_opening(&mut exchange, None, None)?;
    let address = start_usage_turn(&mut store, &mut exchange, 30)?;

    let report_id = UsageReportId::new("measured-turn")?;
    let timing = TurnUsageReport::timing(report_id.clone(), 32, 7);
    let correction = TurnUsageReport::tokens(
        report_id,
        None,
        32,
        Some(TokenUsage {
            output: Some(17),
            ..Default::default()
        }),
        None,
        None,
    )?;
    let mut edit = exchange.edit(&address.scope)?;
    edit.apply_usage(&address, &timing, 32)?;
    edit.apply_usage(&address, &correction, 33)?;
    finish_usage_turn(
        &mut exchange,
        &address,
        forge_exchange::turn::TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
        },
        35,
    )?;
    exchange.finish(crate::session::ExchangeOutcome::Complete, 45)?;
    store.save_exchange_close(&exchange, &[])?;
    drop(store);

    let reopened = HistoryStore::open(root.path())?;
    deny_transcript_reads(reopened.connection());
    let metrics =
        forge_history::usage::ledger(reopened.connection(), &exchange.session_id, &exchange.id)?;
    assert_eq!(metrics.usage().output, Some(17));
    assert_eq!(metrics.reported_response_ms, Some(7));
    assert!(metrics.prepare_usage_report(&address, &correction)?.is_none());
    Ok(())
}

fn start_usage_turn(
    store: &mut HistoryStore,
    exchange: &mut Exchange,
    at: i64,
) -> Result<TurnAddress> {
    let address = crate::history::test::allocate_fixture_turn(store, exchange, at)?;
    crate::session::fixture::start(
        store,
        exchange,
        &address.scope.clone().into(),
        &ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: TurnEvent::Started(forge_provider_api::turn::TurnStarted::new(at)),
        },
    )?;
    Ok(address)
}

fn finish_usage_turn(
    exchange: &mut Exchange,
    address: &TurnAddress,
    outcome: forge_exchange::turn::TurnOutcome,
    at: i64,
) -> Result<()> {
    let receipt = crate::session::provider::test_support::completed_turn(
        address.scope.clone(),
        forge_provider_api::TurnResult::new(outcome, at, None, vec![], vec![], None)?,
    )?;
    let terminal = exchange
        .prepare_terminal_turn(address, &receipt, at)?
        .context("missing usage owner finish")?;
    exchange.apply_terminal_turn(&terminal);
    Ok(())
}

fn deny_transcript_reads(connection: &Connection) {
    connection.flush_prepared_statement_cache();
    connection
        .authorizer(Some(|request: AuthContext<'_>| match request.action {
            AuthAction::Read {
                table_name: "exchange_text" | "tool_call",
                ..
            }
            | AuthAction::Read {
                table_name: "exchange",
                column_name: "opening_text",
            } => Authorization::Deny,
            _ => Authorization::Allow,
        }))
        .expect("install the transcript-read guard");
}
