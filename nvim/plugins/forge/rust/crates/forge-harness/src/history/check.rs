//! Connect stored check evidence to the live exchange summary and snapshot reader.
use crate::error::Result;
use crate::history::{HistoryStore, pending_messages::PendingMessage};
use forge_exchange::checks::CheckRun;
pub(super) use forge_history::check::CheckKey;
use forge_history::check::runtime;

impl HistoryStore {
    /// Read tool checks belonging to a stopped exchange.
    pub(crate) fn retired_check_results(&self, session_id: &str) -> Result<Vec<String>> {
        runtime::retired_check_results(&self.connection, session_id)
            .map_err(crate::HarnessError::from)
    }

    /// Record a tool's check and its invocation before it can start.
    pub(crate) fn admit_check(&mut self, run: &CheckRun) -> Result<()> {
        runtime::admit_check(&mut self.connection, &self.objects, run)
            .map_err(crate::HarnessError::from)
    }

    /// Start a queued check using the row committed when it was admitted.
    pub(crate) fn start_check(&mut self, run: &CheckRun) -> Result<()> {
        runtime::start_check(&mut self.connection, run).map_err(crate::HarnessError::from)
    }

    /// Commit an admitted check's result and get the message it owes its exchange.
    pub(crate) fn finish_check(
        &mut self,
        run: &CheckRun,
        owes_result: bool,
    ) -> Result<Option<PendingMessage>> {
        runtime::finish_check(&mut self.connection, &self.objects, run, owes_result)
            .map_err(crate::HarnessError::from)
    }

    /// Save a finished record of a configuration change.
    pub(crate) fn save_check_configuration(&mut self, run: &CheckRun) -> Result<()> {
        runtime::save_configuration(&mut self.connection, &self.objects, run)
            .map_err(crate::HarnessError::from)
    }

    /// Load exchange check results from their committed metadata and artifacts.
    pub(crate) fn load_check_history(&self, session_id: &str) -> Result<Vec<CheckRun>> {
        self.read_snapshot(|| {
            runtime::history(&self.connection, &self.objects, session_id)
                .map_err(crate::HarnessError::from)
        })
    }

    /// Restrict report reads to attempts admitted since implementation started.
    pub(crate) fn execution_checks(&self, session_id: &str, since: i64) -> Result<Vec<CheckRun>> {
        self.read_snapshot(|| {
            runtime::history_since(&self.connection, &self.objects, session_id, since)
                .map_err(crate::HarnessError::from)
        })
    }

    /// Load one saved exchange check by its run identity, from a live session in `workspace`.
    ///
    /// Run identities are random UUIDs, so the identity alone selects the row. The owning session
    /// must share the caller's workspace and be undeleted; otherwise the run reads as unknown, so
    /// the lookup reveals nothing outside the workspace.
    pub(crate) fn load_check_run(&self, run_id: &str, workspace: &str) -> Result<Option<CheckRun>> {
        // Sessions store their workspace canonicalized, so compare against the same form.
        let workspace = dunce::canonicalize(workspace)
            .ok()
            .and_then(|path| path.into_os_string().into_string().ok())
            .unwrap_or_else(|| workspace.to_owned());
        self.read_snapshot(|| {
            CheckKey::saved_by_id(&self.connection, &self.objects, run_id, Some(&workspace))
                .map_err(crate::HarnessError::from)
        })
    }
}

#[cfg(test)]
mod tests;
