use forge_checks::CheckState;
use forge_history::{
    Context, Result,
    check::runtime::{
        admit_live_check, finish_live_check, history, history_since, save_live_check_finding,
        start_live_check,
    },
    objects,
};

#[test]
fn live_check_lifecycle_and_result_commit_without_selects() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let objects = objects::open(directory.path())?;
    let mut connection = super::database(&["session"])?;
    connection.execute_batch(
        "BEGIN;
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, workspace_path)
         VALUES (1, 'session', 1, 1, 0, '.');
         INSERT INTO exchange_summary (exchange_id) VALUES (1);
         COMMIT;",
    )?;
    let mut run = forge_exchange::test_support::check_run("collected-check", "session", "1", 30);
    run.commands
        .push(forge_exchange::test_support::command_check("lint"));
    connection.flush_prepared_statement_cache();
    super::deny_selects(&connection)?;
    admit_live_check(&mut connection, &objects, &run, Some(b"admitted tool"))?;
    run.state = CheckState::Running;
    start_live_check(&mut connection, &run)?;
    let mut finding = run.clone();
    finding.state = CheckState::Failed;
    finding.commands[0].state = CheckState::Failed;
    finding.commands[0].completed_at_ms = Some(40);
    finding.commands[0].exit_code = Some(1);
    super::deny_selects(&connection)?;
    let early = save_live_check_finding(&mut connection, &objects, 0, &finding, true)?
        .context("missing early failure")?;
    assert_eq!(early.id, format!("check-result:{}:failure:0", run.id));
    finding.completed_at_ms = Some(50);
    let pending = finish_live_check(&mut connection, &objects, &finding, true)?;
    assert_eq!(pending.len(), 1);
    super::allow_reads(&connection)?;
    let history = history(&connection, &objects, "session")?;
    assert_eq!(history[0].state, CheckState::Failed);
    assert_eq!(
        history_since(&connection, &objects, "session", 30)?[0].id,
        run.id
    );
    assert!(history_since(&connection, &objects, "session", 31)?.is_empty());
    assert_ne!(pending[0].id, early.id);
    Ok(())
}
