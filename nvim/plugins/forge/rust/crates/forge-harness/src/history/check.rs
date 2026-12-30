//! Connect stored check evidence to the live exchange summary and snapshot
//! reader.
pub(super) use forge_history::check::CheckKey;
use {
  crate::{
    error::{Context, Result},
    history::{HistoryStore, pending::PendingMessage},
  },
  forge_exchange::{
    checks::{
      CheckRun,
      result::{result, result_message_id},
    },
    input::ProviderInput,
  },
  forge_history::check::runtime,
  forge_provider_api::forge::TurnKind,
};

/// Read tool checks belonging to a stopped exchange.
pub(crate) fn retired_results(store: &HistoryStore, session_id: &str) -> Result<Vec<String>> {
  runtime::retired_check_results(&store.connection, session_id).map_err(crate::HarnessError::from)
}

/// Record a tool's check and its invocation before it can start.
pub(crate) fn admit(store: &mut HistoryStore, run: &CheckRun) -> Result<()> {
  runtime::admit_check(&mut store.connection, &store.objects, run)
    .map_err(crate::HarnessError::from)
}

/// Start a queued check using the row committed when it was admitted.
pub(crate) fn start(store: &mut HistoryStore, run: &CheckRun) -> Result<()> {
  runtime::start_check(&mut store.connection, run).map_err(crate::HarnessError::from)
}

/// Prepare any owed message before commit and release it only on success.
pub(crate) fn finish(store: &mut HistoryStore, run: &CheckRun, owes_result: bool) -> Result<Option<PendingMessage>> {
  let message = owes_result.then(|| prepare_message(run)).transpose()?;
  runtime::finish_check(&mut store.connection, &store.objects, run, owes_result)?;
  Ok(message)
}

fn prepare_message(run: &CheckRun) -> Result<PendingMessage> {
  let exchange_id = run
    .placement
    .exchange_id()
    .context("check result requires an exchange")?;
  PendingMessage::prepare(
    result_message_id(&run.id),
    run.placement.session_id().to_owned(),
    &ProviderInput::kind(TurnKind::CheckResult {
      result: result(run, exchange_id),
    }),
  )
}

/// Save a finished record of a configuration change.
pub(crate) fn save_configuration(store: &mut HistoryStore, run: &CheckRun) -> Result<()> {
  runtime::save_configuration(&mut store.connection, &store.objects, run)
    .map_err(crate::HarnessError::from)
}

/// Load exchange check results from their committed metadata and artifacts.
pub(crate) fn load_history(store: &HistoryStore, session_id: &str) -> Result<Vec<CheckRun>> {
  store.read_snapshot(|| {
    runtime::history(&store.connection, &store.objects, session_id)
      .map_err(crate::HarnessError::from)
  })
}

/// Restrict report reads to attempts admitted since implementation started.
pub(crate) fn for_execution(
  store: &HistoryStore,
  session_id: &str,
  since: i64,
) -> Result<Vec<CheckRun>> {
  store.read_snapshot(|| {
    runtime::history_since(&store.connection, &store.objects, session_id, since)
      .map_err(crate::HarnessError::from)
  })
}

/// Load one saved exchange check by its run identity, from a live session in
/// `workspace`.
///
/// Run identities are random UUIDs, so the identity alone selects the row. The
/// owning session must share the caller's workspace and be undeleted; otherwise
/// the run reads as unknown, so the lookup reveals nothing outside the
/// workspace.
pub(crate) fn load_run(
  store: &HistoryStore,
  run_id: &str,
  workspace: &str,
) -> Result<Option<CheckRun>> {
  // Sessions store their workspace canonicalized, so compare against the same
  // form.
  let workspace = dunce::canonicalize(workspace)
    .ok()
    .and_then(|path| path.into_os_string().into_string().ok())
    .unwrap_or_else(|| workspace.to_owned());
  store.read_snapshot(|| {
    CheckKey::saved_by_id(&store.connection, &store.objects, run_id, Some(&workspace))
      .map_err(crate::HarnessError::from)
  })
}

#[cfg(test)]
mod tests;
