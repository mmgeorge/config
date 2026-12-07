//! Retain terminal intent separately from the workflow transition it may authorize.

use anyhow::{Result, ensure};
use rusqlite::{OptionalExtension, params};
use serde::{Deserialize, Serialize};

use super::SqliteStore;

/// Persist whether recorded terminal intent still waits or reached a definite disposition.
#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
#[serde(tag = "state", rename_all = "snake_case")]
pub(crate) enum TerminalDisposition {
    /// The owning invocation has not committed or rejected this request.
    Pending,
    /// The task transition committed atomically with its replay result.
    Committed { result: serde_json::Value },
    /// A definite failure or superseding control prevents later advancement.
    Rejected { reason: String },
}

/// Commit this receipt in the same SQL transaction as its task transition.
pub(crate) struct TerminalCommit {
    pub id: String,
    pub result: serde_json::Value,
}

#[derive(Deserialize, Serialize)]
struct IndexedRequest {
    intent: String,
    task_id: Option<String>,
}

impl SqliteStore {
    /// A replay must retain exactly the first immutable intent and its original disposition.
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
        let intent = serde_json::to_string(intent)?;
        let indexed = self.uses_event_history();
        let tx = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        if indexed {
            let request = IndexedRequest {
                intent,
                task_id: task.map(|task| task.as_str().to_owned()),
            };
            if let Some(previous) = indexed_request(&tx, session, id)? {
                ensure!(
                    previous.intent == request.intent && previous.task_id == request.task_id,
                    "terminal request identity was reused with different intent"
                );
            } else {
                append_indexed(&tx, session, id, "task_terminal_requested", &request)?;
                if let Some(event) = event {
                    ensure!(
                        event.session_id == session,
                        "terminal event belongs to another session"
                    );
                    Self::event_task_timeline(&tx, &event)?;
                }
            }
            tx.commit()?;
            return Ok(());
        }
        let existing: Option<String> = tx
            .query_row(
                "SELECT intent FROM terminal_request WHERE session_id=?1 AND id=?2",
                params![session, id],
                |row| row.get(0),
            )
            .optional()?;
        if let Some(existing) = existing {
            ensure!(
                existing == intent,
                "terminal request identity was reused with different intent"
            );
        } else {
            tx.execute("INSERT INTO terminal_request(session_id,id,intent,disposition,task_id) VALUES(?1,?2,?3,?4,?5)",
                params![session, id, intent, serde_json::to_string(&TerminalDisposition::Pending)?, task.map(|id| id.as_str())])?;
        }
        if let Some(event) = event {
            ensure!(
                event.session_id == session && event.owner.session_id() == session,
                "terminal event belongs to another session"
            );
            tx.execute("INSERT INTO session_event_record(id,session_id,payload) VALUES(?1,?2,?3) ON CONFLICT(id) DO NOTHING",
                params![event.id, session, super::encode(&event)?])?;
        }
        tx.commit()?;
        Ok(())
    }

    /// Find the original committed decision for the same submitted content and caller settings.
    pub(crate) fn committed_plan_acceptance(
        &self,
        session: &str,
        selection: &crate::exchange::command::PlanExecutionSelection,
    ) -> Result<Option<crate::exchange::command::CommandId>> {
        let query = if self.uses_event_history() {
            "SELECT item_id, json_extract(details, '$.intent') FROM session_event AS request
             WHERE session_id = ?1 AND request.kind = 'task_terminal_requested'
               AND item_id LIKE 'plan_acceptance:%' AND EXISTS (
                 SELECT 1 FROM session_event AS result WHERE result.session_id = request.session_id
                   AND result.item_id = request.item_id AND result.kind = 'task_terminal_disposition'
                   AND json_extract(result.details, '$.state') = 'committed')
             ORDER BY event_id"
        } else {
            "SELECT id,intent FROM terminal_request WHERE session_id=?1 AND id LIKE 'plan_acceptance:%' AND json_extract(disposition,'$.state')='committed' ORDER BY rowid"
        };
        let mut query = self.connection.prepare(query)?;
        let rows = query.query_map([session], |row| {
            Ok((row.get::<_, String>(0)?, row.get::<_, String>(1)?))
        })?;
        for row in rows {
            let (id, intent) = row?;
            let (original, _): (
                crate::exchange::command::PlanExecutionSelection,
                crate::task::command::ExecuteSelection,
            ) = serde_json::from_str(&intent)?;
            if original.source().id() == selection.source().id()
                && original.source().document_version() == selection.source().document_version()
                && original.source().review_digest() == selection.source().review_digest()
                && original.normalized_request() == selection.normalized_request()
            {
                return Ok(Some(crate::exchange::command::CommandId::new(
                    id.strip_prefix("plan_acceptance:")
                        .expect("query selected acceptance identity"),
                )?));
            }
        }
        Ok(None)
    }

    /// Pending rows prove no terminal transaction committed before the old owner disappeared.
    pub(crate) fn pending_terminal_requests(
        &self,
        session: &str,
    ) -> Result<Vec<(String, Option<String>)>> {
        let query = if self.uses_event_history() {
            "SELECT item_id,json_extract(details,'$.task_id') FROM session_event AS request
             WHERE session_id = ?1 AND request.kind = 'task_terminal_requested' AND NOT EXISTS (
                 SELECT 1 FROM session_event AS result WHERE result.session_id = request.session_id
                   AND result.item_id = request.item_id AND result.kind = 'task_terminal_disposition')
             ORDER BY event_id"
        } else {
            "SELECT id,task_id FROM terminal_request WHERE session_id=?1 AND json_extract(disposition,'$.state')='pending'"
        };
        let mut query = self.connection.prepare(query)?;
        Ok(query
            .query_map([session], |row| Ok((row.get(0)?, row.get(1)?)))?
            .collect::<rusqlite::Result<Vec<_>>>()?)
    }

    /// Get the durable disposition without interpreting pending intent as task success.
    pub(crate) fn terminal_disposition(
        &self,
        session: &str,
        id: &str,
    ) -> Result<Option<TerminalDisposition>> {
        if self.uses_event_history() {
            return self.read_snapshot(|| indexed_disposition(&self.connection, session, id));
        }
        let payload: Option<String> = self
            .connection
            .query_row(
                "SELECT disposition FROM terminal_request WHERE session_id=?1 AND id=?2",
                params![session, id],
                |row| row.get(0),
            )
            .optional()?;
        payload
            .map(|payload| Ok(serde_json::from_str(&payload)?))
            .transpose()
    }

    /// A failed or superseded request remains inspectable and cannot later become successful.
    pub(crate) fn reject_terminal_request(
        &mut self,
        session: &str,
        id: &str,
        reason: &str,
    ) -> Result<()> {
        let indexed = self.uses_event_history();
        let tx = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        if indexed {
            if indexed_disposition(&tx, session, id)? == Some(TerminalDisposition::Pending) {
                append_indexed(
                    &tx,
                    session,
                    id,
                    "task_terminal_disposition",
                    &TerminalDisposition::Rejected {
                        reason: reason.into(),
                    },
                )?;
                Self::refresh_event_terminal_notice(&tx, session, id)?;
            }
            tx.commit()?;
            return Ok(());
        }
        let payload: Option<String> = tx
            .query_row(
                "SELECT disposition FROM terminal_request WHERE session_id=?1 AND id=?2",
                params![session, id],
                |row| row.get(0),
            )
            .optional()?;
        if payload
            .map(|payload| serde_json::from_str::<TerminalDisposition>(&payload))
            .transpose()?
            == Some(TerminalDisposition::Pending)
        {
            tx.execute(
                "UPDATE terminal_request SET disposition=?3 WHERE session_id=?1 AND id=?2",
                params![
                    session,
                    id,
                    serde_json::to_string(&TerminalDisposition::Rejected {
                        reason: reason.into()
                    })?
                ],
            )?;
            update_presentation(
                &tx,
                session,
                id,
                &format!("Execution did not start: {reason}"),
            )?;
        }
        tx.commit()?;
        Ok(())
    }
}

/// Commit the terminal receipt inside the indexed task effect transaction.
pub(super) fn commit_indexed(
    transaction: &rusqlite::Transaction<'_>,
    session: &str,
    receipt: TerminalCommit,
) -> Result<()> {
    let next = TerminalDisposition::Committed {
        result: receipt.result,
    };
    match indexed_disposition(transaction, session, &receipt.id)? {
        Some(TerminalDisposition::Pending) => {
            append_indexed(
                transaction,
                session,
                &receipt.id,
                "task_terminal_disposition",
                &next,
            )?;
            SqliteStore::refresh_event_terminal_notice(transaction, session, &receipt.id)
        }
        Some(previous) if previous == next => Ok(()),
        _ => anyhow::bail!("terminal request is no longer pending"),
    }
}

fn indexed_request(
    connection: &rusqlite::Connection,
    session: &str,
    id: &str,
) -> Result<Option<IndexedRequest>> {
    indexed_read(connection, session, id, "task_terminal_requested")
}

fn indexed_disposition(
    connection: &rusqlite::Connection,
    session: &str,
    id: &str,
) -> Result<Option<TerminalDisposition>> {
    if let Some(result) = indexed_read(connection, session, id, "task_terminal_disposition")? {
        return Ok(Some(result));
    }
    Ok(indexed_request(connection, session, id)?.map(|_| TerminalDisposition::Pending))
}

fn indexed_read<T: serde::de::DeserializeOwned>(
    connection: &rusqlite::Connection,
    session: &str,
    id: &str,
    kind: &str,
) -> Result<Option<T>> {
    let details: Option<String> = connection
        .query_row(
            "SELECT details FROM session_event WHERE session_id = ?1 AND item_id = ?2 AND kind = ?3
         ORDER BY event_id DESC LIMIT 1",
            params![session, id, kind],
            |row| row.get(0),
        )
        .optional()?;
    Ok(details.as_deref().map(crate::codec::from_str).transpose()?)
}

fn append_indexed(
    connection: &rusqlite::Connection,
    session: &str,
    id: &str,
    kind: &str,
    evidence: &impl Serialize,
) -> Result<()> {
    connection.execute(
        "INSERT INTO session_event (session_id, item_id, kind, occurred_at_ms, details)
         VALUES (?1, ?2, ?3, ?4, ?5)",
        params![
            session,
            id,
            kind,
            crate::provider::retry::now_ms(),
            crate::codec::to_string(evidence)?
        ],
    )?;
    Ok(())
}

/// Commit a terminal receipt and settle its timeline row.
///
/// A plan acceptance names entering execution only when the commit installs the Execute task
/// (`executing`). An acceptance that became a revision first commits on the planning task, and
/// a revision accepted while the execution runs commits on the Execute task it keeps, so in both
/// cases its pending row is removed; the revision writes its own lifecycle row.
pub(super) fn commit(
    transaction: &rusqlite::Transaction<'_>,
    session: &str,
    receipt: TerminalCommit,
    executing: bool,
) -> Result<()> {
    let state: String = transaction.query_row(
        "SELECT disposition FROM terminal_request WHERE session_id=?1 AND id=?2",
        params![session, receipt.id],
        |row| row.get(0),
    )?;
    let committed = TerminalDisposition::Committed {
        result: receipt.result,
    };
    let previous: TerminalDisposition = serde_json::from_str(&state)?;
    ensure!(
        previous == TerminalDisposition::Pending || previous == committed,
        "terminal request is no longer pending"
    );
    transaction.execute(
        "UPDATE terminal_request SET disposition=?3 WHERE session_id=?1 AND id=?2",
        params![session, receipt.id, serde_json::to_string(&committed)?],
    )?;
    if receipt.id.starts_with("plan_acceptance:") && !executing {
        transaction.execute(
            "DELETE FROM session_event_record WHERE id=?1 AND session_id=?2",
            params![format!("{session}:terminal:{}", receipt.id), session],
        )?;
        return Ok(());
    }
    update_presentation(
        transaction,
        session,
        &receipt.id,
        "Approved plan entered execution",
    )?;
    Ok(())
}

fn update_presentation(
    transaction: &rusqlite::Transaction<'_>,
    session: &str,
    id: &str,
    message: &str,
) -> Result<()> {
    let event_id = format!("{session}:terminal:{id}");
    let payload: Option<String> = transaction
        .query_row(
            "SELECT payload FROM session_event_record WHERE id=?1 AND session_id=?2",
            params![event_id, session],
            |row| row.get(0),
        )
        .optional()?;
    if let Some(payload) = payload {
        let mut event: crate::timeline::SessionEventRecord = super::decode(&payload)?;
        event.detail = crate::timeline::SessionEventKind::TaskAdvancement {
            message: message.into(),
        };
        transaction.execute(
            "UPDATE session_event_record SET payload=?2 WHERE id=?1",
            params![event_id, super::encode(&event)?],
        )?;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn terminal_receipts_survive_reopen_and_reject_conflicting_intent() -> Result<()> {
        let (root, mut store, _) = crate::task::SessionTaskController::test_goal();
        let indexed = store.uses_event_history();
        let commit_receipt = |tx: &rusqlite::Transaction<'_>, receipt| {
            if indexed {
                commit_indexed(tx, "session", receipt)
            } else {
                commit(tx, "session", receipt, false)
            }
        };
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
