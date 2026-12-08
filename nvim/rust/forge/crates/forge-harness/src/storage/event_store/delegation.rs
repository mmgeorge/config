use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};
use serde::{Deserialize, Serialize};

use crate::{
    agent::AgentSource,
    exchange::{ExchangeOutcome, ExchangeState},
};

use super::{
    admission::{ExchangeAdmission, allocate_exchange, read_id},
    content,
    delivery::{child_report, stopped_child},
    exchange::{ExchangeOwner, Opening as ExchangeOpening, OpeningInput, OpeningText},
    session,
    state_code::StateCode,
};

mod history;
mod runtime;

pub(super) use history::{ParentReference, parent_references, parent_references_between};
pub(super) use runtime::{managed_child_ids, read_display_agent, recover_assignments};

/// Identify assignment admission and retain its author and opening instruction.
pub(super) struct Assignment<'assignment> {
    pub(super) parent: ExchangeOwner<'assignment>,
    pub(super) child_session_id: &'assignment str,
    pub(super) operation_id: &'assignment str,
    pub(super) source: AgentSource,
    pub(super) instruction: &'assignment str,
}

/// Resolve an assignment without scheduling an exact retry a second time.
#[derive(Debug, Eq, PartialEq)]
pub(super) enum Admission {
    Inserted { child_exchange_id: String },
    Replayed { child_exchange_id: String },
}

/// Identify a completed child exchange that still owes the parent a report.
#[derive(Debug, Eq, PartialEq)]
pub(super) struct Report {
    pub(super) child_session_id: String,
    pub(super) child_exchange_id: String,
    state: ExchangeState,
}

/// Settle the report owed by a particular assignment.
#[derive(Clone, Copy, Debug)]
pub(super) enum Settlement {
    Delivered,
    Retired,
}

#[derive(Deserialize, Serialize)]
pub(super) struct Opening<'opening> {
    pub(super) operation_id: &'opening str,
    pub(super) child_session_id: &'opening str,
    child_exchange_id: &'opening str,
    source: AgentSource,
}

impl Assignment<'_> {
    /// Commit the assignment, child's exchange and opening instruction together.
    ///
    /// The caller verifies delegation permission and holds the parent owner. Roll back
    /// the transaction on error. A retry can reuse the operation after the parent closes.
    pub(super) fn admit(&self, connection: &Connection, occurred_at_ms: i64) -> Result<Admission> {
        ensure!(
            !connection.is_autocommit(),
            "delegation admission requires a transaction"
        );
        ensure!(
            !self.operation_id.trim().is_empty(),
            "delegation operation identity is empty"
        );
        ensure!(
            self.source != AgentSource::Root,
            "root cannot delegate a child assignment"
        );
        if let Some(replay) = self.replay(connection)? {
            return Ok(replay);
        }
        ensure!(
            self.parent.state(connection)? == ExchangeState::Running,
            "parent exchange cannot admit assignments"
        );
        let parent = session::get(connection, self.parent.session_id)?
            .context("parent session is unavailable")?;
        let child = session::get(connection, self.child_session_id)?
            .context("child session is unavailable")?;
        ensure!(
            child.id != parent.id
                && session::record::subagent_root(connection, &child.id)?
                    == session::record::subagent_root(connection, &parent.id)?,
            "assignment child does not belong to the parent's agent tree"
        );
        let opening = ExchangeOpening {
            ordinal: super::exchange::next_opening_ordinal(connection, self.child_session_id)?,
            state: ExchangeState::Queued,
            prompt_id: None,
            approval_mode: None,
            access_label: None,
            input: OpeningInput::UserText,
        };
        let assigning_exchange_id = forge_provider_api::ExchangeId::from(self.parent.exchange_id);
        let child_exchange_id = allocate_exchange(
            connection,
            ExchangeAdmission {
                session_id: self.child_session_id,
                opened_at_ms: occurred_at_ms,
                opening: &opening,
                text: Some(OpeningText::Dispatched(self.instruction)),
                input_id: None,
                question_id: None,
                assigning_exchange_id: Some(&assigning_exchange_id),
            },
        )?;
        let child_exchange_id = child_exchange_id.as_str();
        let stream_id = format!("exchange-prompt:{child_exchange_id}");
        let detail = serde_json::to_string(&Opening {
            operation_id: self.operation_id,
            child_session_id: self.child_session_id,
            child_exchange_id,
            source: self.source,
        })?;
        connection.execute(
            "INSERT INTO session_event (session_id, exchange_id, item_id, kind, occurred_at_ms, details, stream_id)
             VALUES (?1, ?2, ?3, 'delegation', ?4, ?5, ?6)",
            params![self.parent.session_id, self.parent.exchange_id, child_exchange_id, occurred_at_ms, detail, stream_id],
        )?;
        connection.execute(
            "INSERT INTO session_event (session_id, exchange_id, item_id, kind, occurred_at_ms, stream_id)
             VALUES (?1, ?2, ?2, 'assignment_opened', ?3, ?4)",
            params![self.child_session_id, child_exchange_id, occurred_at_ms, stream_id],
        )?;
        Ok(Admission::Inserted {
            child_exchange_id: child_exchange_id.to_owned(),
        })
    }

    fn replay(&self, connection: &Connection) -> Result<Option<Admission>> {
        let previous: Option<(String, String, String)> = connection.query_row(
            "SELECT exchange_id, details, stream_id FROM session_event
             WHERE session_id = ?1 AND kind = 'delegation' AND json_extract(details, '$.operation_id') = ?2",
            params![self.parent.session_id, self.operation_id],
            |row| Ok((read_id(row, 0)?, row.get(1)?, row.get(2)?)),
        ).optional()?;
        let Some((exchange_id, details, stream_id)) = previous else {
            return Ok(None);
        };
        let opening: Opening<'_> = serde_json::from_str(&details)?;
        let stored = content::read_bytes(connection, &stream_id, 0, self.instruction.len().max(1))?;
        ensure!(
            exchange_id == self.parent.exchange_id
                && opening.child_session_id == self.child_session_id
                && opening.source == self.source
                && stored.next_offset.is_none()
                && stored.content == self.instruction.as_bytes(),
            "delegation operation ID was reused for a different assignment"
        );
        Ok(Some(Admission::Replayed {
            child_exchange_id: opening.child_exchange_id.to_owned(),
        }))
    }
}

/// Read report disposition from its recipient ledger and assignment authority.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(super) enum ReportState {
    NotRequired,
    Pending,
    Delivered,
    Retired,
}

pub(super) fn report_state(
    connection: &Connection,
    parent: ExchangeOwner<'_>,
    child_exchange_id: &str,
    source: AgentSource,
) -> Result<ReportState> {
    if let Some(outcome) =
        child_report::settlement(connection, parent.session_id, child_exchange_id)?
    {
        return Ok(match outcome {
            Settlement::Delivered => ReportState::Delivered,
            Settlement::Retired => ReportState::Retired,
        });
    }
    let retired: bool = connection.query_row(
        "SELECT EXISTS (
             SELECT 1 FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
                 AND item_id = ?3 AND kind = 'delegation_retired'
         )",
        params![parent.session_id, parent.exchange_id, child_exchange_id],
        |row| row.get(0),
    )?;
    Ok(if retired {
        ReportState::Retired
    } else if source == AgentSource::Model {
        ReportState::Pending
    } else {
        ReportState::NotRequired
    })
}

/// Find ready reports in the recipient's original admission order.
pub(super) fn ready_reports(
    connection: &Connection,
    parent: ExchangeOwner<'_>,
) -> Result<Vec<Report>> {
    let mut query = connection.prepare_cached(
        "SELECT session_id, state FROM exchange WHERE id = ?1 AND assigning_exchange_id = ?2",
    )?;
    child_report::ready(connection, parent)?
        .into_iter()
        .map(|report| {
            let child_exchange_id = report.child_exchange_id.as_str();
            let (child_session_id, StateCode(state)) = query
                .query_row(params![child_exchange_id, parent.exchange_id], |row| {
                    Ok((row.get(0)?, row.get(1)?))
                })?;
            Ok(Report {
                child_session_id,
                child_exchange_id: child_exchange_id.to_owned(),
                state,
            })
        })
        .collect()
}

/// Check whether a report can resume detached finalization without a new authorization.
pub(super) fn has_automatic_report(
    connection: &Connection,
    parent: ExchangeOwner<'_>,
) -> Result<bool> {
    let ready = ready_reports(connection, parent)?;
    if ready.is_empty() {
        return Ok(false);
    }
    let stopped = pending_stopped_reports(connection, parent)?;
    Ok(ready
        .iter()
        .any(|report| !stopped.contains(&report.child_exchange_id)))
}

/// Settle report delivery or retire a report before it opens.
pub(super) fn settle_report(
    connection: &Connection,
    parent: ExchangeOwner<'_>,
    child_exchange_id: &str,
    outcome: Settlement,
    occurred_at_ms: i64,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "delegation settlement requires a transaction"
    );
    connection
        .query_row(
            "SELECT child.state FROM exchange AS child
             JOIN exchange AS parent ON parent.id = child.assigning_exchange_id
             WHERE child.id = ?3 AND parent.id = ?2 AND parent.session_id = ?1",
            params![parent.session_id, parent.exchange_id, child_exchange_id],
            |row| row.get::<_, StateCode<ExchangeState>>(0),
        )
        .context("delegation report does not belong to the selected parent")?;
    if child_report::settle(
        connection,
        parent.session_id,
        child_exchange_id,
        outcome,
        occurred_at_ms,
    )? {
        return Ok(());
    }
    match outcome {
        Settlement::Delivered => {
            anyhow::bail!("delegation report requires a published child result")
        }
        Settlement::Retired => {
            connection.execute(
                "INSERT INTO session_event (session_id, exchange_id, item_id, kind, occurred_at_ms)
                 SELECT ?1, ?2, ?3, 'delegation_retired', ?4
                 WHERE NOT EXISTS (
                     SELECT 1 FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
                         AND item_id = ?3 AND kind = 'delegation_retired'
                 )",
                params![
                    parent.session_id,
                    parent.exchange_id,
                    child_exchange_id,
                    occurred_at_ms
                ],
            )?;
        }
    }
    Ok(())
}

/// Retire the original parent obligation and carry a cancelled child's notice forward.
pub(super) fn retire_stopped_assignments(
    connection: &Connection,
    parent: ExchangeOwner<'_>,
    occurred_at_ms: i64,
) -> Result<()> {
    let mut query = connection.prepare_cached(
        "SELECT child.id FROM exchange AS child
         JOIN exchange AS parent ON parent.id = child.assigning_exchange_id
         WHERE parent.id = ?1 AND parent.session_id = ?2 AND child.state IN (0, 1, 2, 5)
         ORDER BY child.id",
    )?;
    let children = query
        .query_map(params![parent.exchange_id, parent.session_id], |row| {
            read_id(row, 0)
        })?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    for child in children {
        if child_report::settlement(connection, parent.session_id, &child)?.is_none() {
            stopped_child::retain(connection, parent.session_id, &child, occurred_at_ms)?;
        }
    }
    child_report::retire(connection, parent, occurred_at_ms)?;
    child_report::retire_unfinished(connection, parent, occurred_at_ms)
}

/// Retire a failed parent's terminal reports and keep its cancelled children's notices.
pub(super) fn retire_failed_reports(
    connection: &Connection,
    parent: ExchangeOwner<'_>,
    occurred_at_ms: i64,
) -> Result<()> {
    for report in ready_reports(connection, parent)? {
        if report.state == ExchangeState::Cancelled {
            stopped_child::retain(
                connection,
                parent.session_id,
                &report.child_exchange_id,
                occurred_at_ms,
            )?;
        }
    }
    child_report::retire(connection, parent, occurred_at_ms)
}

/// Move an exact stopped assignment's pending result to the root's recipient inbox.
pub(super) fn carry_stopped_reports(
    connection: &Connection,
    parent: ExchangeOwner<'_>,
    occurred_at_ms: i64,
) -> Result<()> {
    for child in pending_stopped_reports(connection, parent)? {
        settle_report(
            connection,
            parent,
            &child,
            Settlement::Retired,
            occurred_at_ms,
        )?;
        stopped_child::retain_report(connection, parent.session_id, &child, occurred_at_ms)?;
    }
    Ok(())
}

/// Retire detached reports that the exchange close will no longer receive.
pub(super) fn retire_pending_reports(
    connection: &Connection,
    parent: ExchangeOwner<'_>,
    occurred_at_ms: i64,
) -> Result<()> {
    let outcome = if parent.state(connection)? == ExchangeState::Finalizing {
        parent.finalization_outcome(connection)?
    } else {
        None
    };
    if outcome == Some(ExchangeOutcome::Failed) {
        // The failed close retires terminal reports and carries cancelled notices atomically.
        return Ok(());
    }
    if outcome == Some(ExchangeOutcome::Complete) {
        carry_stopped_reports(connection, parent, occurred_at_ms)?;
    }
    child_report::retire(connection, parent, occurred_at_ms)
}

fn pending_stopped_reports(
    connection: &Connection,
    parent: ExchangeOwner<'_>,
) -> Result<Vec<String>> {
    let mut query = connection.prepare_cached(
        "SELECT EXISTS (
             SELECT 1 FROM exchange AS child
             JOIN session_event AS admitted ON admitted.session_id = ?1
                 AND admitted.exchange_id = ?2 AND admitted.item_id = CAST(child.id AS TEXT)
                 AND admitted.kind = 'delegation'
             JOIN session_event AS finished ON finished.session_id = child.session_id
                 AND finished.exchange_id = child.id AND finished.kind = 'assignment_finished'
             WHERE child.id = ?3 AND child.assigning_exchange_id = ?2
               AND child.state IN (4, 5, 6)
               AND json_extract(admitted.details, '$.source') = 'model'
               AND json_extract(finished.details, '$.continuation.state') = 'requires_authorization'
               AND json_extract(finished.details, '$.continuation.task_id') = CAST(child.id AS TEXT)
        )",
    )?;
    let mut stopped = Vec::new();
    for report in ready_reports(connection, parent)? {
        if query.query_row(
            params![
                parent.session_id,
                parent.exchange_id,
                report.child_exchange_id
            ],
            |row| row.get::<_, bool>(0),
        )? {
            stopped.push(report.child_exchange_id);
        }
    }
    Ok(stopped)
}

#[cfg(test)]
mod tests {
    use crate::storage::test::session as fixture_session;

    use super::super::exchange::PendingWork;
    use super::*;

    #[test]
    fn assignment_replay_and_report_keep_child_execution_separate() -> Result<()> {
        let mut connection = fixture()?;
        let transaction = connection.transaction()?;
        let parent = ExchangeOwner {
            session_id: "root",
            exchange_id: "1",
        };
        let request = Assignment {
            parent,
            child_session_id: "child",
            operation_id: "inspect",
            source: AgentSource::Model,
            instruction: "Inspect the file",
        };
        let Admission::Inserted { child_exchange_id } = request.admit(&transaction, 2)? else {
            anyhow::bail!("first assignment did not allocate an exchange");
        };
        assert_eq!(
            request.admit(&transaction, 3)?,
            Admission::Replayed {
                child_exchange_id: child_exchange_id.clone()
            },
        );
        let different = Assignment {
            instruction: "Read the other file",
            ..request
        };
        assert!(different.admit(&transaction, 3).is_err());
        let child = ExchangeOwner {
            session_id: "child",
            exchange_id: &child_exchange_id,
        };
        assert!(ready_reports(&transaction, parent)?.is_empty());
        assert!(
            settle_report(
                &transaction,
                parent,
                &child_exchange_id,
                Settlement::Delivered,
                4
            )
            .is_err()
        );
        child.start(&transaction, 4)?;
        child.begin_finalization(&transaction, 5, ExchangeOutcome::Complete)?;
        child.close(
            &transaction,
            6,
            ExchangeOutcome::Complete,
            None,
            PendingWork::default(),
        )?;
        child_report::publish(&transaction, &child_exchange_id.as_str().into(), 6)?;
        assert_eq!(
            ready_reports(&transaction, parent)?,
            [Report {
                child_session_id: "child".to_owned(),
                child_exchange_id: child_exchange_id.clone(),
                state: ExchangeState::Complete
            }]
        );
        settle_report(
            &transaction,
            parent,
            &child_exchange_id,
            Settlement::Delivered,
            7,
        )?;
        settle_report(
            &transaction,
            parent,
            &child_exchange_id,
            Settlement::Delivered,
            8,
        )?;
        assert!(ready_reports(&transaction, parent)?.is_empty());
        assert_eq!(child.state(&transaction)?, ExchangeState::Complete);
        Ok(())
    }

    #[test]
    fn failed_parent_keeps_live_assignments_and_carries_terminal_cancellation() -> Result<()> {
        let mut connection = fixture()?;
        let transaction = connection.transaction()?;
        let parent = ExchangeOwner {
            session_id: "root",
            exchange_id: "1",
        };
        let request = Assignment {
            parent,
            child_session_id: "child",
            operation_id: "cancelled-request",
            source: AgentSource::Model,
            instruction: "Inspect the first file",
        };
        let Admission::Inserted {
            child_exchange_id: cancelled_id,
        } = request.admit(&transaction, 2)?
        else {
            anyhow::bail!("first assignment did not allocate an exchange");
        };
        let live = Assignment {
            operation_id: "live-request",
            instruction: "Inspect the second file",
            ..request
        };
        let Admission::Inserted {
            child_exchange_id: live_id,
        } = live.admit(&transaction, 3)?
        else {
            anyhow::bail!("second assignment did not allocate an exchange");
        };
        let live = ExchangeOwner {
            session_id: "child",
            exchange_id: &live_id,
        };
        live.start(&transaction, 3)?;
        let cancelled = ExchangeOwner {
            session_id: "child",
            exchange_id: &cancelled_id,
        };
        cancelled.close(
            &transaction,
            4,
            ExchangeOutcome::Cancelled,
            None,
            PendingWork::default(),
        )?;
        child_report::publish(&transaction, &cancelled_id.as_str().into(), 4)?;
        parent.begin_finalization(&transaction, 5, ExchangeOutcome::Failed)?;
        retire_pending_reports(&transaction, parent, 6)?;
        assert_eq!(ready_reports(&transaction, parent)?.len(), 1);
        retire_failed_reports(&transaction, parent, 7)?;
        assert!(ready_reports(&transaction, parent)?.is_empty());
        assert!(stopped_child::cancellation_pending(
            &transaction,
            parent.session_id,
            &cancelled_id
        )?);
        let error = parent
            .close(
                &transaction,
                7,
                ExchangeOutcome::Failed,
                None,
                PendingWork::default(),
            )
            .expect_err("a live assignment must still block failure settlement");
        assert!(
            error
                .to_string()
                .contains("outstanding delegation obligations")
        );
        assert_eq!(parent.state(&transaction)?, ExchangeState::Finalizing);
        assert_eq!(live.state(&transaction)?, ExchangeState::Running);
        Ok(())
    }

    fn fixture() -> Result<Connection> {
        #[expect(clippy::disallowed_methods, reason = "test the real disposable schema")]
        let mut connection = Connection::open_in_memory()?;
        connection.pragma_update(None, "foreign_keys", "ON")?;
        super::super::schema::initialize_current(&mut connection)?;
        let root = session::SessionRow::from_session(&fixture_session("root", "/workspace"), None);
        let mut child =
            session::SessionRow::from_session(&fixture_session("child", "/workspace"), None);
        child.parent = session::SessionParent::Subagent("root".into());
        let transaction = connection.transaction()?;
        session::create(&transaction, &root)?;
        session::create(&transaction, &child)?;
        let parent = allocate_exchange(
            &transaction,
            ExchangeAdmission {
                session_id: "root",
                opened_at_ms: 1,
                opening: &ExchangeOpening {
                    ordinal: 1,
                    state: ExchangeState::Running,
                    prompt_id: None,
                    approval_mode: None,
                    access_label: None,
                    input: OpeningInput::UserText,
                },
                text: Some(OpeningText::Dispatched("parent request")),
                input_id: None,
                question_id: None,
                assigning_exchange_id: None,
            },
        )?;
        assert_eq!(parent.as_str(), "1");
        transaction.commit()?;
        Ok(connection)
    }
}
