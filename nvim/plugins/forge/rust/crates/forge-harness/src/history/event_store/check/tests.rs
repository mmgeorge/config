use crate::error::{Context, Result};
use forge_checks::CheckState;
use forge_exchange::ExchangeState;
#[test]
fn detached_exchange_leaves_check_setup_available_without_settlement() -> Result<()> {
    use crate::session::checks::CheckSetupState;

    let directory = tempfile::tempdir()?;
    let mut store = crate::history::test::event_history(directory.path())?;
    let mut exchange = crate::history::test::running_exchange("check-setup");
    store.save_session(&crate::history::test::session(&exchange.session_id, "."))?;
    exchange.check_setup = Some(CheckSetupState::Discovery);
    store.save_allocated_exchange_opening(&mut exchange, None, None)?;
    assert_eq!(
        store
            .load_exchange(&exchange.id)?
            .context("fixture exchange")?
            .check_setup,
        Some(CheckSetupState::Discovery),
    );

    exchange.check_setup = Some(CheckSetupState::Reviewed);
    let transaction = store.connection.transaction()?;
    crate::history::SqliteStore::write_event_check_setup(&transaction, &exchange)?;
    transaction.commit()?;
    store.lock_session(&exchange.session_id, "replacement")?;
    let state = store.current_exchange_state(&exchange.session_id)?;
    assert_eq!(
        state.follow_up_check_setup(),
        Some((CheckSetupState::Reviewed, exchange.created_at_ms))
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
    let mut store = crate::history::test::event_history(directory.path())?;
    store.save_session(&crate::history::test::session("session", "."))?;
    let mut exchange = crate::history::test::running_exchange("check-owner");
    store.save_allocated_exchange_opening(&mut exchange, None, None)?;
    let log = b"fixture check output\n";
    let mut run = running_check(&exchange, log)?;
    assert!(store.event_check_write(&run, None)?.is_some());

    exchange.cancellation_requested = true;
    exchange.commit_stop(40, |stopped, edits| {
        store.save_event_stopped_exchange(stopped, edits, &[], false)
    })?;
    assert_eq!(
        store
            .load_exchange(&exchange.id)?
            .context("missing exchange")?
            .state(),
        ExchangeState::Cancelled
    );
    let history = store
        .event_check_history(&exchange.session_id)?
        .context("no indexed checks")?;
    assert_eq!(history[0].state, CheckState::Running);
    let width = WidthProfile::default();
    let group = format!("{}:results:checks", exchange.id);
    let before = store
        .indexed_transcript_summary(&exchange.session_id, &exchange.id, &width)?
        .context("missing stopped exchange summary")?;
    assert!(before.entry.block.iter().all(|block| block.id.0 != group));

    run.state = CheckState::Passed;
    run.completed_at_ms = Some(50);
    run.commands[0].state = CheckState::Passed;
    run.commands[0].completed_at_ms = Some(50);
    run.commands[0].exit_code = Some(0);
    assert!(store.event_check_write(&run, None)?.is_some());
    assert!(store.event_check_write(&run, None)?.is_some());
    let after = store
        .indexed_transcript_summary(&exchange.session_id, &exchange.id, &width)?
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
    assert!(after.entry.block.iter().all(|block| {
        block
            .text
            .rows()
            .all(|row| !row.contains("fixture check command"))
    }));
    let folds = [FoldId(group)].into_iter().collect();
    let expanded = store
        .indexed_transcript_expansion(&exchange.session_id, &exchange.id, &width, &folds)?
        .context("missing expanded check summary")?;
    assert!(expanded.entry.block.iter().any(|block| {
        block
            .text
            .rows()
            .any(|row| row.contains("fixture check command"))
    }));
    let read_log =
        |entry: &crate::session::presentation::projection::ProjectedEntry| -> Result<Vec<String>> {
            let mut log = entry
                .tool
                .values()
                .next()
                .context("saved check log row missing")?
                .complete_snapshot();
            log.expand();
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
    let live = crate::session::checks::ResidentCheckRuns::default();
    live.remember(&run);
    let expanded = store
        .indexed_transcript_expansion_with_checks(
            &exchange.session_id,
            &exchange.id,
            &width,
            &folds,
            forge_transcript::heading::HeadingDisplay::default(),
            Some(&live),
        )?
        .context("missing expanded resident check summary")?;
    assert_eq!(read_log(&expanded)?, ["fixture check output"]);
    let history = store
        .event_check_history(&exchange.session_id)?
        .context("no indexed checks")?;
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

/// Prepare a resident check with captured output and no process.
fn running_check(
    exchange: &crate::session::Exchange,
    log: &[u8],
) -> Result<crate::session::checks::CheckRun> {
    let live_output = crate::session::checks::LiveCheckOutput::new();
    live_output.stdout(log, true);
    Ok(crate::session::checks::CheckRun {
        id: "retired-check".into(),
        owner: Box::new(forge_exchange::timeline::TimelineOwner::exchange(exchange)),
        revision: 0,
        context: None,
        lifecycle: Vec::new(),
        shell: forge_checks::CheckShell::System,
        executable: None,
        workspace: ".".into(),
        environment_digest: "fixture".into(),
        started_at_ms: 30,
        completed_at_ms: None,
        cancelled_inputs: None,
        cancelled_run_id: None,
        state: CheckState::Running,
        progress: Default::default(),
        planned_tests: None,
        workspace_identity: None,
        workspace_digest: Default::default(),
        commands: vec![crate::session::checks::CommandCheck {
            selected: true,
            evidence: None,
            reused_from: None,
            id: "command".into(),
            command: "fixture check command".into(),
            context: None,
            state: CheckState::Running,
            started_at_ms: Some(30),
            completed_at_ms: None,
            exit_code: None,
            error: None,
            output_bytes: u64::try_from(log.len())?,
            live_output,
            preview: String::new(),
            result: None,
            adapter_progress: None,
        }],
    })
}
