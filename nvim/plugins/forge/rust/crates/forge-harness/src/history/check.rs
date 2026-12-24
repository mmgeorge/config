//! Connect stored check evidence to the live exchange summary and snapshot reader.
pub(super) use forge_history::check::CheckKey;
use crate::error::Result;
use crate::history::{HistoryStore, pending_messages::PendingMessage};
use forge_exchange::checks::CheckRun;
use forge_history::check::runtime;

impl HistoryStore {
    /// Read tool checks belonging to a stopped exchange.
    pub(crate) fn retired_check_results(&self, session_id: &str) -> Result<Vec<String>> {
        runtime::retired_check_results(&self.connection, session_id)
            .map_err(crate::HarnessError::from)
    }

    /// A session-owned check has no exchange settlement obligation.
    pub(crate) fn save_check_run(
        &mut self,
        run: &CheckRun,
        tool_receipt: Option<&[u8]>,
    ) -> Result<Option<Vec<PendingMessage>>> {
        runtime::save_check_run(
            &mut self.connection,
            &self.objects,
            run,
            tool_receipt,
        )
        .map_err(crate::HarnessError::from)
    }

    /// Start tracking the check and its invocation from the live exchange.
    pub(crate) fn admit_live_check(
        &mut self,
        run: &CheckRun,
        tool_receipt: Option<&[u8]>,
    ) -> Result<()> {
        runtime::admit_live_check(&mut self.connection, &self.objects, run, tool_receipt)
            .map_err(crate::HarnessError::from)
    }

    /// Start a queued check using the row identity committed when it was admitted.
    pub(crate) fn start_live_check(&mut self, run: &CheckRun) -> Result<()> {
        runtime::start_live_check(&mut self.connection, run).map_err(crate::HarnessError::from)
    }

    /// Settle a known live check on its admitted row without rereading history.
    pub(crate) fn finish_live_check(
        &mut self,
        run: &CheckRun,
        owes_result: bool,
    ) -> Result<Vec<PendingMessage>> {
        runtime::finish_live_check(&mut self.connection, &self.objects, run, owes_result)
            .map_err(crate::HarnessError::from)
    }

    /// Save a stopped exchange's late check result without enqueuing provider input.
    pub(crate) fn finish_retired_check(&mut self, run: &CheckRun) -> Result<()> {
        runtime::finish_retired_check(
            &mut self.connection,
            &self.objects,
            run,
        )
        .map_err(crate::HarnessError::from)
    }

    /// Commit one finished command's structured finding with its provider notification.
    pub(crate) fn save_live_check_finding(
        &mut self,
        ordinal: usize,
        partial: &CheckRun,
        owes_result: bool,
    ) -> Result<Option<PendingMessage>> {
        runtime::save_live_check_finding(
            &mut self.connection,
            &self.objects,
            ordinal,
            partial,
            owes_result,
        )
        .map_err(crate::HarnessError::from)
    }

    /// Load exchange check results from their committed metadata and artifacts.
    pub(crate) fn load_check_history(&self, session_id: &str) -> Result<Option<Vec<CheckRun>>> {
        self.read_snapshot(|| {
            runtime::history(&self.connection, &self.objects, session_id)
                .map_err(crate::HarnessError::from)
        })
        .map(Some)
    }

    /// Restrict report reads to attempts admitted since implementation started.
    pub(crate) fn execution_checks(&self, session_id: &str, since: i64) -> Result<Vec<CheckRun>> {
        self.read_snapshot(|| {
            runtime::history_since(&self.connection, &self.objects, session_id, since)
                .map_err(crate::HarnessError::from)
        })
    }

    /// Read committed tool receipts for the session or a single authenticated exchange.
    pub(crate) fn load_check_tool_receipts(
        &self,
        session_id: &str,
        exchange_id: Option<&str>,
    ) -> Result<Option<Vec<Vec<u8>>>> {
        self.read_snapshot(|| {
            runtime::load_check_tool_receipts(
                &self.connection,
                &self.objects,
                session_id,
                exchange_id,
            )
            .map_err(crate::HarnessError::from)
        })
    }

    /// Load one saved exchange check by its run identity, from a live session in `workspace`.
    ///
    /// Run identities are random UUIDs, so the identity alone selects the row. The owning session
    /// must share the caller's workspace and be undeleted; otherwise the run reads as unknown, so
    /// the lookup reveals nothing outside the workspace.
    pub(crate) fn load_check_run(
        &self,
        run_id: &str,
        workspace: &str,
    ) -> Result<Option<CheckRun>> {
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
