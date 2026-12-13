//! Retain terminal intent separately from the workflow transition it may authorize.

use anyhow::{Context, Result, ensure};
use forge_harness_storage::terminal as receipt_store;
pub(crate) use receipt_store::{TerminalCommit, TerminalDisposition};
use serde::Serialize;
use sha2::{Digest, Sha256};

use super::SqliteStore;

/// A committed terminal receipt's change to the resident acceptance and notice.
pub(super) struct TerminalNoticeChange {
    pub(super) id: String,
    pub(super) detail: Option<crate::timeline::SessionEventKind>,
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
        task: Option<&crate::task::TaskId>,
        intent: &impl Serialize,
        event: Option<crate::timeline::SessionEventRecord>,
    ) -> Result<()> {
        self.record_terminal_receipt(session, id, task, intent, event, None)
    }

    /// Record acceptance intent with the key used by retries under new command IDs.
    pub(crate) fn record_plan_acceptance_request(
        &mut self,
        session: &str,
        id: &str,
        selection: &crate::exchange::command::PlanExecutionSelection,
        request: &crate::task::command::ExecuteSelection,
        event: Option<crate::timeline::SessionEventRecord>,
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
        selection: &crate::exchange::command::PlanExecutionSelection,
    ) -> Result<Option<crate::exchange::command::CommandId>> {
        let id = receipt_store::committed_plan_acceptance(
            &self.connection,
            session,
            &acceptance_key(selection)?,
        )?;
        id.map(|id| {
            let id = id
                .strip_prefix("plan_acceptance:")
                .context("committed acceptance has an invalid receipt identity")?;
            Ok(crate::exchange::command::CommandId::new(id)?)
        })
        .transpose()
    }

    /// Read the original owners of commands that still require a disposition.
    pub(crate) fn pending_terminal_requests(
        &self,
        session: &str,
    ) -> Result<Vec<(String, Option<String>)>> {
        receipt_store::pending_terminal_requests(&self.connection, session)
    }

    /// Get the durable disposition without interpreting pending intent as task success.
    pub(crate) fn terminal_disposition(
        &self,
        session: &str,
        id: &str,
    ) -> Result<Option<TerminalDisposition>> {
        self.read_snapshot(|| receipt_store::disposition(&self.connection, session, id))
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
        task: Option<&crate::task::TaskId>,
        intent: &impl Serialize,
        event: Option<crate::timeline::SessionEventRecord>,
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
fn acceptance_key(selection: &crate::exchange::command::PlanExecutionSelection) -> Result<String> {
    let source = selection.source();
    let encoded = serde_json::to_vec(&(
        source.id().as_str(),
        source.model_revision(),
        source.review_digest(),
        selection.normalized_request(),
    ))?;
    Ok(format!("{:x}", Sha256::digest(encoded)))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn plan_acceptance_matches_normalized_intent_under_a_new_command_id() -> Result<()> {
        use crate::exchange::command::PlanExecutionSelection;
        use crate::task::command::ExecuteSelection;

        let (root, mut store, controller) = crate::task::SessionTaskController::test_goal();
        let task = controller.current()?.unwrap();
        let execution = crate::task::accepted_execution_fixture(root.path(), &mut store, &task)?;
        let plan = store.load_plan(&execution.plan_id)?.unwrap();
        let request = ExecuteSelection::default();
        let selection = PlanExecutionSelection::capture(&plan, Some(&task), request.clone())?;
        store.record_plan_acceptance_request(
            "session",
            "plan_acceptance:original",
            &selection,
            &request,
            None,
        )?;
        assert!(
            store
                .committed_plan_acceptance("session", &selection)?
                .is_none()
        );
        let transaction = store.connection.transaction()?;
        commit_indexed(
            &transaction,
            "session",
            TerminalCommit {
                id: "plan_acceptance:original".into(),
                result: serde_json::json!({ "execution_started": true }),
            },
        )?;
        transaction.commit()?;

        let replay = PlanExecutionSelection::capture(&plan, None, selection.normalized_request())?;
        let original = store
            .committed_plan_acceptance("session", &replay)?
            .unwrap();
        assert_eq!(original.as_str(), "original");
        let changed = PlanExecutionSelection::capture(
            &plan,
            None,
            ExecuteSelection {
                comment: Some("Different review".into()),
                ..request
            },
        )?;
        assert!(
            store
                .committed_plan_acceptance("session", &changed)?
                .is_none()
        );
        Ok(())
    }

    #[test]
    fn terminal_receipts_survive_reopen_and_reject_conflicting_intent() -> Result<()> {
        let (root, mut store, _) = crate::task::SessionTaskController::test_goal();

        let commit_receipt =
            |tx: &rusqlite::Transaction<'_>, receipt| commit_indexed(tx, "session", receipt);
        store.record_terminal_request(
            "session",
            "request",
            &serde_json::json!({"phase":"implement"}),
        )?;
        store.record_terminal_request(
            "session",
            "request",
            &serde_json::json!({"phase":"implement"}),
        )?;
        assert!(
            store
                .record_terminal_request(
                    "session",
                    "request",
                    &serde_json::json!({"phase":"verify"})
                )
                .is_err()
        );
        {
            let tx = store
                .connection
                .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
            commit_receipt(
                &tx,
                TerminalCommit {
                    id: "request".into(),
                    result: serde_json::json!({"next":"checking"}),
                },
            )?;
            // Dropping the enclosing transaction must also undo its receipt.
        }
        assert_eq!(
            store.terminal_disposition("session", "request")?,
            Some(TerminalDisposition::Pending)
        );
        let tx = store
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        commit_receipt(
            &tx,
            TerminalCommit {
                id: "request".into(),
                result: serde_json::json!({"next":"checking"}),
            },
        )?;
        tx.commit()?;
        let reopened = SqliteStore::open(root.path())?;
        assert_eq!(
            reopened.terminal_disposition("session", "request")?,
            Some(TerminalDisposition::Committed {
                result: serde_json::json!({"next":"checking"})
            })
        );
        Ok(())
    }

    #[test]
    fn recovery_rejects_uncommitted_intent_without_touching_replacement_tasks() -> Result<()> {
        let (_root, mut store, controller) = crate::task::SessionTaskController::test_goal();
        let original = controller.current()?.unwrap();
        store.record_task_terminal_request(
            "session",
            "old-request",
            Some(&original.id),
            &"intent",
            None,
        )?;
        controller.recover_terminal_requests(&mut store, 2)?;
        assert_eq!(
            controller.current()?.unwrap().status(),
            crate::task::TaskStatus::Paused
        );
        assert!(matches!(
            store.terminal_disposition("session", "old-request")?,
            Some(TerminalDisposition::Rejected { .. })
        ));
        controller.change(
            &mut store,
            Some(&controller.current()?.unwrap().revision),
            crate::task::TaskChange::Install(Box::new(crate::task::Task::goal(
                "Replacement".into(),
                Default::default(),
                3,
            ))),
            3,
        )?;
        store.record_task_terminal_request(
            "session",
            "late-old-request",
            Some(&original.id),
            &"intent",
            None,
        )?;
        let replacement = controller.current()?.unwrap();
        controller.recover_terminal_requests(&mut store, 4)?;
        assert_eq!(
            controller.current()?.unwrap().revision,
            replacement.revision
        );
        Ok(())
    }

    #[test]
    fn rejected_terminal_receipt_rolls_back_task_change() -> Result<()> {
        let (_root, mut store, controller) = crate::task::SessionTaskController::test_goal();
        store.record_terminal_request("session", "rejected", &"intent")?;
        store.reject_terminal_request("session", "rejected", "native turn interrupted")?;
        let before = controller.current()?.unwrap();
        let result = store.commit_task_effects("session", Some(&before.revision), 50, |active| {
            let mut draft = active.as_ref().unwrap().draft();
            draft.updated_at_ms = 50;
            *active = Some(crate::task::Task::try_from(draft)?);
            Ok((
                (),
                crate::storage::TaskEffects {
                    terminal_commit: Some(TerminalCommit {
                        id: "rejected".into(),
                        result: serde_json::json!(true),
                    }),
                    ..Default::default()
                },
            ))
        });
        assert!(result.is_err());
        assert_eq!(
            serde_json::to_value(controller.current()?)?,
            serde_json::to_value(Some(before))?
        );
        assert!(matches!(
            store.terminal_disposition("session", "rejected")?,
            Some(TerminalDisposition::Rejected { .. })
        ));
        Ok(())
    }

    /// Commit a pending plan acceptance and get the transcript rows it leaves.
    fn acceptance_rows(execution_started: bool) -> Result<Vec<String>> {
        let (root, mut store, controller) = crate::task::SessionTaskController::test_goal();
        let previous = controller.current()?.unwrap();
        let record = crate::task::accepted_execution_fixture(root.path(), &mut store, &previous)?;
        let execution = crate::task::Task::execute(
            "Execute the accepted plan".into(),
            record,
            Default::default(),
            2,
        )?;
        if execution_started {
            controller.change(
                &mut store,
                Some(&previous.revision),
                crate::task::TaskChange::Install(Box::new(execution.clone())),
                2,
            )?;
        }
        let before = controller.current()?.unwrap();
        store.record_task_terminal_request(
            "session",
            "plan_acceptance:accept",
            Some(&before.id),
            &"intent",
            Some(crate::timeline::SessionEventRecord {
                id: "session:terminal:plan_acceptance:accept".into(),
                session_id: "session".into(),
                owner: crate::timeline::TimelineOwner::session("session"),
                created_at_ms: 3,
                detail: crate::timeline::SessionEventKind::TaskAdvancement {
                    message: "Plan approved; execution is waiting".into(),
                },
            }),
        )?;
        let mut installed = if execution_started {
            before.draft()
        } else {
            execution.draft()
        };
        installed.updated_at_ms = 4;
        let installed = crate::task::Task::try_from(installed)?;
        store.commit_task_effects("session", Some(&before.revision), 4, |active| {
            *active = Some(installed);
            Ok((
                (),
                crate::storage::TaskEffects {
                    terminal_commit: Some(TerminalCommit {
                        id: "plan_acceptance:accept".into(),
                        result: serde_json::json!({}),
                    }),
                    ..Default::default()
                },
            ))
        })?;
        Ok(store
            .list_session_event("session")?
            .into_iter()
            .filter_map(|event| match event.detail {
                crate::timeline::SessionEventKind::TaskAdvancement { message } => Some(message),
                _ => None,
            })
            .collect())
    }

    /// An acceptance that installs the Execute task says execution started.
    #[test]
    fn an_acceptance_that_starts_execution_says_so() -> Result<()> {
        let rows = acceptance_rows(false)?;
        assert_eq!(rows, ["Approved plan entered execution"]);
        Ok(())
    }

    /// A revision accepted while its execution runs leaves no "entered execution" row.
    ///
    /// The execution was already running, so the row repeated the start and, recorded at the
    /// session level, was drawn after the whole Resolve exchange; the revision's own lifecycle
    /// row records the acceptance where it happened.
    #[test]
    fn a_revision_accepted_during_execution_adds_no_entered_execution_row() -> Result<()> {
        let rows = acceptance_rows(true)?;
        assert!(rows.is_empty(), "{rows:?}");
        Ok(())
    }
}
