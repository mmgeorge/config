use crate::error::{Context, Result};
use forge_checks::CheckState;
use forge_exchange::{
    ExchangeOutcome, ExchangeState,
    test_support::{check_run, command_check},
};

#[test]
fn detached_exchange_leaves_check_setup_available() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let mut store = crate::history::HistoryStore::open(directory.path())?;
    let mut exchange = crate::history::test::running_exchange("check-setup");
    store.save_session(&crate::history::test::session(&exchange.session_id, "."))?;
    exchange.check_setup = true;
    store.save_allocated_exchange_opening(&mut exchange, None, None)?;
    assert!(
        store
            .load_exchange(&exchange.id)?
            .context("fixture exchange")?
            .check_setup
    );

    store.lock_session(&exchange.session_id, "replacement")?;
    assert_eq!(
        store.follow_up_check_setup(&exchange.session_id)?,
        Some(exchange.created_at_ms)
    );
    assert!(
        !store
            .load_exchange(&exchange.id)?
            .context("detached exchange")?
            .is_finished()
    );
    Ok(())
}

#[test]
fn stopped_exchange_closes_before_its_retired_check_finishes() -> Result<()> {
    use forge_buffer::{identity::FoldId, width::WidthProfile};

    let directory = tempfile::tempdir()?;
    let mut store = crate::history::HistoryStore::open(directory.path())?;
    store.save_session(&crate::history::test::session("session", "."))?;
    let mut exchange = crate::history::test::running_exchange("check-owner");
    store.save_allocated_exchange_opening(&mut exchange, None, None)?;
    let log = b"fixture check output\n";
    let mut run = running_check(&exchange, log)?;
    super::admit(&mut store, &run)?;

    exchange.cancellation_requested = true;
    exchange.finish(ExchangeOutcome::Cancelled, 40)?;
    crate::history::exchange::stop::save_stopped_exchange(&mut store, &exchange, &[], false, &[])?;
    assert_eq!(
        store
            .load_exchange(&exchange.id)?
            .context("missing exchange")?
            .state(),
        ExchangeState::Cancelled
    );
    let history = super::load_history(&store, &exchange.session_id)?;
    assert_eq!(history[0].state, CheckState::Running);
    let width = WidthProfile::default();
    let view = forge_transcript::history::entry::HistoryView {
        session_id: &exchange.session_id,
        width: &width,
        heading_display: Default::default(),
    };
    let group = format!("{}:results:checks", exchange.id);
    let before = crate::history::saved_timeline::exchange(&store, view, &exchange.id, &Default::default(), None)?
        .context("missing stopped exchange summary")?;
    assert!(before.entry.block.iter().all(|block| block.id.0 != group));

    run.state = CheckState::Passed;
    run.completed_at_ms = Some(50);
    run.commands[0].state = CheckState::Passed;
    run.commands[0].completed_at_ms = Some(50);
    run.commands[0].exit_code = Some(0);
    assert!(super::finish(&mut store, &run, false)?.is_none());
    let after = crate::history::saved_timeline::exchange(&store, view, &exchange.id, &Default::default(), None)?
        .context("missing refreshed check summary")?;
    let heading = after
        .entry
        .block
        .iter()
        .find(|block| block.id.0 == group)
        .context("missing collapsed Checks heading")?;
    assert!(
        heading
            .text
            .row(0)
            .is_some_and(|row| row.contains("1 run · 1/1 checks passed"))
    );
    assert!(
        after
            .entry
            .block
            .iter()
            .all(|block| { block.text.rows().all(|row| !row.contains("fixture-check")) })
    );
    let folds = [FoldId(group)].into_iter().collect();
    let expanded = crate::history::saved_timeline::exchange(&store, view, &exchange.id, &folds, None)?
        .context("missing expanded check summary")?;
    assert!(
        expanded
            .entry
            .block
            .iter()
            .any(|block| { block.text.rows().any(|row| row.contains("fixture-check")) })
    );
    let read_log = |entry: &forge_transcript::render::RenderedEntry| -> Result<Vec<String>> {
        let log = entry
            .tool
            .values()
            .next()
            .context("saved check log row missing")?
            .complete_snapshot();
        Ok(log
            .next_batch(10, 100)?
            .context("check log contains no rows")?
            .row)
    };
    assert_eq!(
        read_log(&expanded)?,
        ["Raw output is available only from the live run."]
    );

    let run = std::sync::Arc::new(run);
    let live = crate::session::checks::LiveCheckRuns::default();
    live.remember(&run);
    let expanded = crate::history::saved_timeline::exchange(&store, view, &exchange.id, &folds, Some(&live))?
        .context("missing expanded cached check summary")?;
    assert_eq!(read_log(&expanded)?, ["fixture check output"]);
    let history = super::load_history(&store, &exchange.session_id)?;
    assert_eq!(history[0].state, CheckState::Passed);
    assert_eq!(history[0].completed_at_ms, Some(50));
    assert_eq!(
        store
            .load_exchange(&exchange.id)?
            .context("missing exchange")?
            .state(),
        ExchangeState::Cancelled
    );
    Ok(())
}

/// Prepare a cached check with captured output and no process.
fn running_check(
    exchange: &crate::session::Exchange,
    log: &[u8],
) -> Result<crate::session::checks::CheckRun> {
    let live_output = crate::session::checks::LiveCheckOutput::new();
    live_output.stdout(log, true);
    let mut run = check_run("retired-check", &exchange.session_id, &exchange.id, 30);
    *run.placement = forge_exchange::timeline::TimelinePlacement::exchange(exchange);
    run.state = CheckState::Running;
    run.commands = vec![crate::session::checks::CommandCheck {
        command: "fixture check command".into(),
        state: CheckState::Running,
        started_at_ms: Some(30),
        output_bytes: u64::try_from(log.len())?,
        live_output,
        ..command_check("fixture-check")
    }];
    Ok(run)
}
