use anyhow::{Context, Result};
use forge_checks::CheckState;
use forge_exchange::ExchangeState;
#[test]
fn recovered_check_setup_can_carry_into_a_new_exchange() -> Result<()> {
    use crate::{checks::CheckSetupState, session::SessionStore};

    let directory = tempfile::tempdir()?;
    let mut store = crate::storage::test::event_history(directory.path())?;
    let mut exchange = crate::storage::test::running_exchange("check-setup");
    store.save_session(&crate::storage::test::session(&exchange.session_id, "."))?;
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
    crate::storage::SqliteStore::write_event_check_setup(&transaction, &exchange)?;
    transaction.commit()?;
    store.lock_session(&exchange.session_id, "replacement")?;
    store.interrupt_detached_execution(&exchange.session_id)?;
    let state = store.current_exchange_state(&exchange.session_id)?;
    assert_eq!(
        state.follow_up_check_setup(),
        Some((CheckSetupState::Reviewed, exchange.created_at_ms))
    );
    assert!(
        store
            .load_exchange(&exchange.id)?
            .context("recovered exchange")?
            .is_finished()
    );
    Ok(())
}

#[test]
fn live_check_lifecycle_and_result_commit_without_selects() -> Result<()> {
    use crate::session::SessionStore;
    use rusqlite::hooks::{AuthAction, AuthContext, Authorization};
    use serde_json::json;

    let directory = tempfile::tempdir()?;
    let mut store = crate::storage::test::event_history(directory.path())?;
    store.save_session(&crate::storage::test::session("session", "."))?;
    let mut exchange = crate::storage::test::running_exchange("check-owner");
    store.save_allocated_exchange_opening(&mut exchange, None, None)?;
    let mut run: crate::checks::CheckRun = serde_json::from_value(json!({
        "id":"collected-check", "owner":{"kind":"exchange", "session_id":exchange.session_id,
            "exchange_id":exchange.id, "node_count":0},
        "revision":0, "shell":"system", "workspace":".", "environment_digest":"fixture",
        "started_at_ms":30, "state":"pending", "workspace_digest":{},
        "commands":[{"id":"lint", "command":"lint", "selected":true, "state":"pending", "output_bytes":0}], "progress":crate::plan::execution::SemanticProgress::default()
    }))?;
    store.connection.flush_prepared_statement_cache();
    store
        .connection
        .authorizer(Some(|context: AuthContext<'_>| {
            if matches!(context.action, AuthAction::Select) {
                Authorization::Deny
            } else {
                Authorization::Allow
            }
        }))?;
    store.admit_live_check(&run, Some(b"admitted tool"))?;
    run.state = CheckState::Running;
    store.start_live_check(&run)?;
    let mut finding = run.clone();
    finding.state = CheckState::Failed;
    finding.commands[0].state = CheckState::Failed;
    finding.commands[0].completed_at_ms = Some(40);
    finding.commands[0].exit_code = Some(1);
    store
        .connection
        .authorizer(Some(|context: AuthContext<'_>| {
            if matches!(
                context.action,
                AuthAction::Select
                    | AuthAction::Insert {
                        table_name: "pending_messages"
                    }
            ) {
                Authorization::Deny
            } else {
                Authorization::Allow
            }
        }))?;
    assert!(store.save_live_check_finding(0, &finding, true).is_err());
    store
        .connection
        .authorizer(Some(|context: AuthContext<'_>| {
            if matches!(context.action, AuthAction::Select) {
                Authorization::Deny
            } else {
                Authorization::Allow
            }
        }))?;
    let early = store
        .save_live_check_finding(0, &finding, true)?
        .context("missing early failure")?;
    assert_eq!(early.id, format!("check-result:{}:failure:0", run.id));
    finding.completed_at_ms = Some(50);
    let pending = store.finish_live_check(&finding, true)?;
    assert_eq!(pending.len(), 1);
    store
        .connection
        .authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
    let history = store
        .event_check_history(&exchange.session_id)?
        .context("missing check history")?;
    assert_eq!(history[0].state, CheckState::Failed);
    assert_eq!(
        store.execution_checks(&exchange.session_id, 30)?[0].id,
        run.id
    );
    assert!(store.execution_checks(&exchange.session_id, 31)?.is_empty());
    assert_eq!(
        crate::storage::pending_messages::load_for_recipient(
            &store.connection,
            &exchange.session_id
        )?,
        std::iter::once(early).chain(pending).collect::<Vec<_>>()
    );
    Ok(())
}

#[test]
fn stop_cancels_the_owed_result_and_preserves_collected_evidence() -> Result<()> {
    use crate::session::SessionStore;
    use serde_json::json;

    let directory = tempfile::tempdir()?;
    let mut store = crate::storage::test::event_history(directory.path())?;
    store.save_session(&crate::storage::test::session("session", "."))?;
    let mut exchange = crate::storage::test::running_exchange("check-owner");
    store.save_allocated_exchange_opening(&mut exchange, None, None)?;
    let run: crate::checks::CheckRun = serde_json::from_value(json!({
        "id":"collected-check", "owner":{"kind":"exchange", "session_id":exchange.session_id,
            "exchange_id":exchange.id, "node_count":0},
        "revision":0, "shell":"system", "workspace":".", "environment_digest":"fixture",
        "started_at_ms":30, "completed_at_ms":40, "state":"passed", "workspace_digest":{},
        "commands":[], "progress":crate::plan::execution::SemanticProgress::default()
    }))?;
    let scope = crate::provider::InvocationScope::new(
        crate::provider::ThreadOwner::root(&exchange.session_id),
        exchange.id.as_str(),
    );
    let receipt = crate::codec::to_vec(&json!({
        "scope":scope, "call_id":"tool", "request":crate::checks::RunRequest::default(),
        "run_id":run.id, "state":"admitted"
    }))?;
    let pending = store
        .event_check_write(&run, Some(&receipt))?
        .context("pending check")?;
    let result_ids: Vec<_> = pending.into_iter().map(|message| message.id).collect();
    assert_eq!(result_ids.len(), 1);
    exchange.cancellation_requested = true;
    exchange.commit_stop(60, |stopped, edits| {
        store.save_event_stopped_exchange(stopped, edits, &result_ids, false)
    })?;
    assert!(
        crate::storage::pending_messages::load_for_recipient(
            &store.connection,
            &exchange.session_id
        )?
        .is_empty()
    );
    let history = store
        .event_check_history(&exchange.session_id)?
        .context("indexed check history")?;
    assert_eq!(history[0].state, CheckState::Passed);
    assert_eq!(history[0].completed_at_ms, Some(40));
    assert_eq!(
        store
            .load_exchange(&exchange.id)?
            .context("stopped exchange")?
            .state(),
        ExchangeState::Cancelled
    );
    Ok(())
}

#[test]
fn stopped_exchange_closes_before_its_retired_check_finishes() -> Result<()> {
    use crate::session::SessionStore;
    use forge_buffer::{identity::FoldId, width::WidthProfile};

    let directory = tempfile::tempdir()?;
    let mut store = crate::storage::test::event_history(directory.path())?;
    store.save_session(&crate::storage::test::session("session", "."))?;
    let mut exchange = crate::storage::test::running_exchange("check-owner");
    store.save_allocated_exchange_opening(&mut exchange, None, None)?;
    let log = b"fixture check output\n";
    let mut run: crate::checks::CheckRun = serde_json::from_value(serde_json::json!({
        "id":"retired-check", "owner":{"kind":"exchange", "session_id":exchange.session_id,
            "exchange_id":exchange.id, "node_count":0},
        "revision":0, "shell":"system", "workspace":".", "environment_digest":"fixture",
        "started_at_ms":30, "state":"running", "workspace_digest":{},
        "commands":[{"id":"command", "command":"fixture check command", "state":"running",
            "selected":true, "started_at_ms":30, "stdout":"unused.stdout", "stderr":"unused.stderr",
            "output_bytes":log.len(), "preview":""}],
        "progress":crate::plan::execution::SemanticProgress::default()
    }))?;
    run.commands[0].live_output = crate::checks::LiveCheckOutput::new();
    run.commands[0].live_output.stdout(log, true);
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
    let read_log = |entry: &crate::buffer::projection::ProjectedEntry| -> Result<Vec<String>> {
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
    let live = crate::checks::ResidentCheckRuns::default();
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
