//! Preserve the saved implementation and its evidence across history
//! connections.
#![allow(
  clippy::disallowed_methods,
  reason = "the fixture owns each history writer and checks recovery through a new connection"
)]

use {
  super::fixtures::{draft, implementation, session},
  forge_harness::{error::Result, history::HistoryStore},
};

#[test]
fn plan_metadata_resolves_paths_without_plan_files() -> Result<()> {
  let root = tempfile::tempdir()?;
  let mut history = HistoryStore::open(root.path())?;
  history.save_session(&session("catalog", ".")?)?;
  assert!(history.list_plan("catalog")?.is_empty());
  history.save_plan(&draft("seeds", "catalog")?)?;

  let history = HistoryStore::read_only(root.path())?;
  let state = dunce::canonicalize(forge_harness::history::state::directory(root.path()))?;
  let directory = state.join("plans");
  let path = directory.join("catalog").join("seeds").join("working.md");
  let plan = history.load_plan("seeds")?.unwrap();
  let plans = history.list_plan("catalog")?;
  assert_eq!(plan.working_path, path.to_string_lossy());
  assert_eq!(plans.len(), 1);
  assert_eq!(plans[0].working_path, plan.working_path);
  assert!(!directory.exists());
  Ok(())
}

#[test]
fn implementation_update_saves_without_rereading_the_previous_record() -> Result<()> {
  use {
    forge_harness::plan::PlanExecutionState,
    rusqlite::hooks::{AuthAction, AuthContext, Authorization},
  };

  let root = tempfile::tempdir()?;
  let mut history = HistoryStore::open(root.path())?;
  history.save_session(&session("session", ".")?)?;
  history.save_plan(&draft("plan", "session")?)?;
  drop(history);
  let mut connection =
    rusqlite::Connection::open(forge_harness::history::state::database(root.path()))?;
  connection.flush_prepared_statement_cache();
  connection.authorizer(Some(|context: AuthContext<'_>| match context.action {
    AuthAction::Select => Authorization::Deny,
    _ => Authorization::Allow,
  }))?;

  let original = implementation("session", "plan")?;
  let mut completed = original.clone();
  completed.state = PlanExecutionState::Complete;
  completed.completed_at_ms = Some(4);
  completed
    .findings
    .push("Verified the accepted workflow".into());
  let transaction = connection.transaction()?;
  forge_history::plan::execution_record::commit(&transaction, &original, None)?;
  forge_history::plan::execution_record::commit(&transaction, &completed, Some(&original))?;
  transaction.commit()?;

  connection.authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
  let saved = forge_history::plan::execution_record::get(&connection, &original.id)?.unwrap();
  assert_eq!(saved.state, PlanExecutionState::Complete);
  assert_eq!(saved.completed_at_ms, Some(4));
  assert_eq!(saved.findings, completed.findings);
  Ok(())
}
