//! Record plan approvals separately from the task change that carries them out.

use crate::error::{Context, Result, ensure};
use forge_history::terminal as receipt_store;
use serde::{Deserialize, Serialize};

use super::HistoryStore;

pub(crate) type TerminalCommit = receipt_store::TerminalCommit<ApprovedExecution>;
pub(crate) type TerminalDisposition = receipt_store::TerminalDisposition<ApprovedExecution>;

/// Task that carries out a plan approval, returned again when the approval is retried.
#[derive(Clone, Debug, Serialize, Deserialize, Eq, PartialEq)]
pub(crate) struct ApprovedExecution {
    pub(crate) execution_task_id: crate::task::TaskId,
    /// Whether this approval started the implementation rather than revising it.
    pub(crate) execution_started: bool,
}

/// A committed terminal receipt's change to the active acceptance and notice.
pub(super) struct TerminalNoticeChange {
    pub(super) id: String,
    pub(super) detail: Option<forge_exchange::timeline::SessionEventKind>,
}

impl HistoryStore {
    /// Record acceptance intent with the key used by retries under new command IDs.
    pub(crate) fn record_plan_acceptance_request(
        &mut self,
        session: &str,
        id: &str,
        selection: &crate::task_selection::PlanExecutionSelection,
        request: &crate::task::ExecuteSelection,
        event: Option<forge_exchange::timeline::SessionEventRecord>,
    ) -> Result<()> {
        let key = acceptance_key(selection)?;
        let intent = serde_json::to_string(&(selection, request))?;
        let task = selection.prior().map(|task| task.id.as_str());
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;

        let inserted = receipt_store::record(&transaction, session, id, task, &intent, Some(&key))?;
        if inserted && let Some(event) = &event {
            ensure!(
                event.session_id == session,
                "terminal event belongs to another session"
            );
            Self::write_task_notice(&transaction, event)?;
        }
        transaction.commit()?;
        if inserted && let Some(event) = event {
            self.cache_task_notice(event)?;
        }
        Ok(())
    }

    /// Find the original committed decision for the same submitted content and caller settings.
    pub(crate) fn committed_plan_acceptance(
        &self,
        session: &str,
        selection: &crate::task_selection::PlanExecutionSelection,
    ) -> Result<Option<forge_exchange::input::CommandId>> {
        let id = receipt_store::committed_plan_acceptance(
            &self.connection,
            session,
            &acceptance_key(selection)?,
        )?;
        id.map(|id| {
            let id = id
                .strip_prefix("plan_acceptance:")
                .context("committed acceptance has an invalid receipt identity")?;
            Ok(forge_exchange::input::CommandId::new(id)?)
        })
        .transpose()
    }

    /// Get the durable disposition without interpreting pending intent as task success.
    pub(crate) fn terminal_disposition(
        &self,
        session: &str,
        id: &str,
    ) -> Result<Option<TerminalDisposition>> {
        self.read_snapshot(|| {
            receipt_store::disposition(&self.connection, session, id)
                .map_err(crate::HarnessError::from)
        })
    }

    /// Reject an unsettled receipt while retaining its original intent.
    pub(crate) fn reject_terminal_request(
        &mut self,
        session: &str,
        id: &str,
        reason: &str,
    ) -> Result<()> {
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;

        if !receipt_store::reject(&transaction, session, id, reason)? {
            return Ok(transaction.commit()?);
        }
        let detail = Self::refresh_terminal_notice(
            &transaction,
            session,
            id,
            &TerminalDisposition::Rejected {
                reason: reason.into(),
            },
        )?;
        transaction.commit()?;
        self.update_cached_terminal(session, id, detail)
    }
}

/// Commit the terminal receipt inside the task effect transaction.
pub(super) fn commit_indexed(
    transaction: &rusqlite::Transaction<'_>,
    session: &str,
    receipt: TerminalCommit,
) -> Result<Option<TerminalNoticeChange>> {
    let Some((id, next)) = receipt_store::commit(transaction, session, receipt)? else {
        return Ok(None);
    };
    let detail = HistoryStore::refresh_terminal_notice(transaction, session, &id, &next)?;
    Ok(Some(TerminalNoticeChange { id, detail }))
}

fn acceptance_key(selection: &crate::task_selection::PlanExecutionSelection) -> Result<String> {
    let source = selection.source();
    Ok(forge_plan::digest_serialized(&(
        source.id().as_str(),
        source.model_revision(),
        source.review_digest(),
        selection.normalized_request(),
    ))?)
}
