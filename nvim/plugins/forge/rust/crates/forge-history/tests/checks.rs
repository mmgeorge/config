use forge_checks::CheckState;
use forge_history::{
    Context, Result,
    check::runtime::{admit_check, finish_check, history, history_since, start_check},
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
    admit_check(&mut connection, &objects, &run)?;
    run.state = CheckState::Running;
    start_check(&mut connection, &run)?;
    let mut finding = run.clone();
    finding.state = CheckState::Failed;
    finding.commands[0].state = CheckState::Failed;
    finding.commands[0].completed_at_ms = Some(40);
    finding.commands[0].exit_code = Some(1);
    finding.completed_at_ms = Some(50);
    let message =
        finish_check(&mut connection, &objects, &finding, true)?.context("missing check result")?;
    assert_eq!(message.id, format!("check-result:{}", run.id));
    super::allow_reads(&connection)?;
    let history = history(&connection, &objects, "session")?;
    assert_eq!(history[0].state, CheckState::Failed);
    assert_eq!(
        history_since(&connection, &objects, "session", 30)?[0].id,
        run.id
    );
    assert!(history_since(&connection, &objects, "session", 31)?.is_empty());
    Ok(())
}
