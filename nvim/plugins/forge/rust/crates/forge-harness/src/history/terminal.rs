//! Retain terminal intent separately from the workflow transition it may authorize.

use crate::error::{Context, Result, ensure};
use forge_history::terminal as receipt_store;
pub(crate) type TerminalCommit = receipt_store::TerminalCommit<TerminalResult>;
pub(crate) type TerminalDisposition = receipt_store::TerminalDisposition<TerminalResult>;

/// Preserve the original result shape on exact retries of each terminal command.
#[derive(Clone, Debug, serde::Serialize, serde::Deserialize, Eq, PartialEq)]
#[serde(untagged)]
pub(crate) enum TerminalResult {
    ApprovedExecution {
        approved: bool,
        execution_task_id: crate::session::tasks::TaskId,
        execution_started: bool,
        #[serde(skip_serializing_if = "Option::is_none")]
        revision: Option<u32>,
    },
    PlanAcceptance(super::PlanAcceptance),
    Execution(forge_plan::verification::ExecutionStatus),
    Goal(
        Box<(
            crate::session::tasks::GoalSnapshot,
            crate::session::goals::ContinuationDecision,
            crate::session::goals::GoalRecord,
        )>,
    ),
}
use serde::Serialize;

use super::SqliteStore;

/// A committed terminal receipt's change to the resident acceptance and notice.
pub(super) struct TerminalNoticeChange {
    pub(super) id: String,
    pub(super) detail: Option<forge_exchange::timeline::SessionEventKind>,
}

impl SqliteStore {
    /// Verify an exact replay inside the receipt transaction.
    #[cfg(test)]
    pub(crate) fn record_terminal_request(
        &mut self,
        session: &str,
        id: &str,
        intent: &impl Serialize,
    ) -> Result<()> {
        self.record_task_terminal_request(session, id, None, intent, None)
    }

    /// Record immutable intent and its optional presentation under the original task owner.
    pub(crate) fn record_task_terminal_request(
        &mut self,
        session: &str,
        id: &str,
        task: Option<&crate::session::tasks::TaskId>,
        intent: &impl Serialize,
        event: Option<forge_exchange::timeline::SessionEventRecord>,
    ) -> Result<()> {
        self.record_terminal_receipt(session, id, task, intent, event, None)
    }

    /// Record acceptance intent with the key used by retries under new command IDs.
    pub(crate) fn record_plan_acceptance_request(
        &mut self,
        session: &str,
        id: &str,
        selection: &crate::session::command::PlanExecutionSelection,
        request: &crate::session::tasks::command::ExecuteSelection,
        event: Option<forge_exchange::timeline::SessionEventRecord>,
    ) -> Result<()> {
        let key = acceptance_key(selection)?;
        self.record_terminal_receipt(
            session,
            id,
            selection.prior().map(|task| task.id()),
            &(selection, request),
            event,
            Some(&key),
        )
    }

    /// Find the original committed decision for the same submitted content and caller settings.
    pub(crate) fn committed_plan_acceptance(
        &self,
        session: &str,
        selection: &crate::session::command::PlanExecutionSelection,
    ) -> Result<Option<crate::session::command::CommandId>> {
        let id = receipt_store::committed_plan_acceptance(
            &self.connection,
            session,
            &acceptance_key(selection)?,
        )?;
        id.map(|id| {
            let id = id
                .strip_prefix("plan_acceptance:")
                .context("committed acceptance has an invalid receipt identity")?;
            Ok(crate::session::command::CommandId::new(id)?)
        })
        .transpose()
    }

    /// Read the original owners of commands that still require a disposition.
    #[cfg(test)]
    pub(crate) fn pending_terminal_requests(
        &self,
        session: &str,
    ) -> Result<Vec<(String, Option<String>)>> {
        receipt_store::pending_terminal_requests(&self.connection, session)
            .map_err(crate::HarnessError::from)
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
        let detail = Self::refresh_event_terminal_notice(
            &transaction,
            session,
            id,
            &TerminalDisposition::Rejected {
                reason: reason.into(),
            },
        )?;
        transaction.commit()?;
        self.publish_terminal_disposition(session, id, detail)
    }

    fn record_terminal_receipt(
        &mut self,
        session: &str,
        id: &str,
        task: Option<&crate::session::tasks::TaskId>,
        intent: &impl Serialize,
        event: Option<forge_exchange::timeline::SessionEventRecord>,
        acceptance: Option<&str>,
    ) -> Result<()> {
        let intent = serde_json::to_string(intent)?;
        let task = task.map(|task| task.as_str());
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;

        let inserted = receipt_store::record(&transaction, session, id, task, &intent, acceptance)?;
        if inserted && let Some(event) = &event {
            ensure!(
                event.session_id == session,
                "terminal event belongs to another session"
            );
            Self::event_task_timeline(&transaction, event)?;
        }
        transaction.commit()?;
        if inserted {
            self.publish_terminal_request(session, event)?;
        }
        Ok(())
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
    let detail = SqliteStore::refresh_event_terminal_notice(transaction, session, &id, &next)?;
    Ok(Some(TerminalNoticeChange { id, detail }))
}
fn acceptance_key(selection: &crate::session::command::PlanExecutionSelection) -> Result<String> {
    let source = selection.source();
    Ok(forge_plan::digest_serialized(&(
        source.id().as_str(),
        source.model_revision(),
        source.review_digest(),
        selection.normalized_request(),
    ))?)
}
