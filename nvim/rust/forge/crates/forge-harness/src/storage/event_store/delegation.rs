use std::collections::HashSet;

use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};
use serde::{Deserialize, Serialize};

use crate::{
    agent::AgentSource,
    exchange::{ExchangeOutcome, ExchangeState},
};

use super::{
    content,
    exchange::{ExchangeOwner, Opening as ExchangeOpening, OpeningInput, OpeningText},
    session::{self, Purpose, SessionRow},
};

mod history;
mod runtime;

pub(super) use history::{ParentReference, parent_references, parent_references_between};
pub(super) use runtime::{managed_child_ids, read_display_agent, recover_assignments};

/// Identify assignment admission and retain its author and opening instruction.
pub(super) struct Assignment<'assignment> {
    pub(super) parent: ExchangeOwner<'assignment>,
    pub(super) child_session_id: &'assignment str,
    pub(super) child_exchange_id: &'assignment str,
    pub(super) operation_id: &'assignment str,
    pub(super) source: AgentSource,
    pub(super) instruction: &'assignment str,
}

/// Resolve an assignment without scheduling an exact retry a second time.
#[derive(Debug, Eq, PartialEq)]
pub(super) enum Admission {
    Inserted,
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
        let report_state = match self.source {
            AgentSource::Model => "pending",
            AgentSource::User => "not_required",
            AgentSource::Root => {
                anyhow::bail!("root cannot be the source of a delegated assignment")
            }
        };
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
                && matches!(&child.purpose, Purpose::ManagedChild { root_session_id, .. } if root_session_id == root(&parent)),
            "assignment child does not belong to the parent's agent tree"
        );
        let child_owner = ExchangeOwner {
            session_id: self.child_session_id,
            exchange_id: self.child_exchange_id,
        };
        child_owner.open_with_prompt(
            connection,
            occurred_at_ms,
            &ExchangeOpening {
                ordinal: super::exchange::next_opening_ordinal(connection, self.child_session_id)?,
                state: ExchangeState::Queued,
                prompt_id: None,
                approval_mode: None,
                access_label: None,
                input: OpeningInput::UserText,
            },
            Some(OpeningText::Dispatched(self.instruction)),
        )?;
        connection.execute(
            "INSERT INTO delegation (child_exchange_id, parent_exchange_id, report_state) VALUES (?1, ?2, ?3)",
            params![self.child_exchange_id, self.parent.exchange_id, report_state],
        )?;
        let stream_id = format!("exchange-prompt:{}", self.child_exchange_id);
        let detail = serde_json::to_string(&Opening {
            operation_id: self.operation_id,
            child_session_id: self.child_session_id,
            child_exchange_id: self.child_exchange_id,
            source: self.source,
        })?;
        connection.execute(
            "INSERT INTO session_event (session_id, exchange_id, item_id, kind, occurred_at_ms, details, stream_id)
             VALUES (?1, ?2, ?3, 'delegation', ?4, ?5, ?6)",
            params![self.parent.session_id, self.parent.exchange_id, self.child_exchange_id, occurred_at_ms, detail, stream_id],
        )?;
        connection.execute(
            "INSERT INTO session_event (session_id, exchange_id, item_id, kind, occurred_at_ms, stream_id)
             VALUES (?1, ?2, ?2, 'assignment_opened', ?3, ?4)",
            params![self.child_session_id, self.child_exchange_id, occurred_at_ms, stream_id],
        )?;
        Ok(Admission::Inserted)
    }

    fn replay(&self, connection: &Connection) -> Result<Option<Admission>> {
        let previous: Option<(String, String, String)> = connection.query_row(
            "SELECT exchange_id, details, stream_id FROM session_event
             WHERE session_id = ?1 AND kind = 'delegation' AND json_extract(details, '$.operation_id') = ?2",
            params![self.parent.session_id, self.operation_id],
            |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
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

/// Find terminal child assignments whose parent has yet to consume the result.
pub(super) fn ready_reports(
    connection: &Connection,
    parent: ExchangeOwner<'_>,
) -> Result<Vec<Report>> {
    let mut query = connection.prepare_cached(
        "SELECT child.session_id, child.id, child.state FROM delegation AS assignment
         JOIN exchange AS child ON child.id = assignment.child_exchange_id
         JOIN exchange AS parent ON parent.id = assignment.parent_exchange_id
         WHERE assignment.parent_exchange_id = ?1 AND parent.session_id = ?2
             AND assignment.report_state = 'pending'
             AND child.state IN ('complete', 'failed', 'cancelled', 'interrupted')
         ORDER BY assignment.child_exchange_id",
    )?;
    Ok(query
        .query_map(params![parent.exchange_id, parent.session_id], |row| {
            Ok(Report {
                child_session_id: row.get(0)?,
                child_exchange_id: row.get(1)?,
                state: super::exchange::read_state(row, 2)?,
            })
        })?
        .collect::<rusqlite::Result<_>>()?)
}

/// Record report delivery or explicit retirement without modifying the child's outcome.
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
    let (report_state, event_kind) = match outcome {
        Settlement::Delivered => ("delivered", "delegation_reported"),
        Settlement::Retired => ("retired", "delegation_retired"),
    };
    let (previous, child_state): (String, String) = connection
        .query_row(
            "SELECT assignment.report_state, child.state FROM delegation AS assignment
         JOIN exchange AS parent ON parent.id = assignment.parent_exchange_id
         JOIN exchange AS child ON child.id = assignment.child_exchange_id
         WHERE child.id = ?3 AND parent.id = ?2 AND parent.session_id = ?1",
            params![parent.session_id, parent.exchange_id, child_exchange_id],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )
        .context("delegation report does not belong to the selected parent")?;
    if previous == report_state {
        return Ok(());
    }
    ensure!(
        matches!(previous.as_str(), "pending" | "not_required"),
        "delegation has no outstanding report"
    );
    ensure!(
        matches!(outcome, Settlement::Retired)
            || matches!(
                child_state.as_str(),
                "complete" | "failed" | "cancelled" | "interrupted"
            ),
        "delegation report requires a terminal child exchange"
    );
    connection.execute(
        "UPDATE delegation SET report_state = ?2 WHERE child_exchange_id = ?1",
        params![child_exchange_id, report_state],
    )?;
    connection.execute(
        "INSERT INTO session_event (session_id, exchange_id, item_id, kind, occurred_at_ms)
         VALUES (?1, ?2, ?3, ?4, ?5)",
        params![
            parent.session_id,
            parent.exchange_id,
            child_exchange_id,
            event_kind,
            occurred_at_ms
        ],
    )?;
    Ok(())
}

/// Retire the original parent obligation and carry a cancelled child's notice forward.
pub(super) fn retire_stopped_assignments(
    connection: &Connection,
    parent: ExchangeOwner<'_>,
    occurred_at_ms: i64,
) -> Result<()> {
    let mut query = connection.prepare_cached(
        "SELECT child.id, child.state FROM delegation AS edge
         JOIN exchange AS child ON child.id = edge.child_exchange_id
         WHERE edge.parent_exchange_id = ?1 AND (
             edge.report_state = 'pending' OR
             (edge.report_state = 'not_required' AND child.state IN ('queued', 'running', 'finalizing'))
         )
         ORDER BY child.id",
    )?;
    let children = query
        .query_map([parent.exchange_id], |row| {
            Ok((
                row.get::<_, String>(0)?,
                super::exchange::read_state(row, 1)?,
            ))
        })?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    for (child, state) in children {
        settle_report(
            connection,
            parent,
            &child,
            Settlement::Retired,
            occurred_at_ms,
        )?;
        if matches!(
            state,
            ExchangeState::Queued
                | ExchangeState::Running
                | ExchangeState::Finalizing
                | ExchangeState::Cancelled
        ) {
            super::delivery::stopped_child::retain(
                connection,
                parent.session_id,
                &child,
                occurred_at_ms,
            )?;
        }
    }
    Ok(())
}

/// Retire a failed parent's terminal reports and keep its cancelled children's notices.
pub(super) fn retire_failed_reports(
    connection: &Connection,
    parent: ExchangeOwner<'_>,
    occurred_at_ms: i64,
) -> Result<()> {
    for report in ready_reports(connection, parent)? {
        settle_report(
            connection,
            parent,
            &report.child_exchange_id,
            Settlement::Retired,
            occurred_at_ms,
        )?;
        if report.state == ExchangeState::Cancelled {
            super::delivery::stopped_child::retain(
                connection,
                parent.session_id,
                &report.child_exchange_id,
                occurred_at_ms,
            )?;
        }
    }
    Ok(())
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
        super::delivery::stopped_child::retain_report(
            connection,
            parent.session_id,
            &child,
            occurred_at_ms,
        )?;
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
    let carried = if outcome == Some(ExchangeOutcome::Complete) {
        pending_stopped_reports(connection, parent)?
            .into_iter()
            .collect::<HashSet<_>>()
    } else {
        HashSet::new()
    };
    let mut query = connection.prepare_cached(
        "SELECT child_exchange_id FROM delegation
         WHERE parent_exchange_id = ?1 AND report_state = 'pending'
         ORDER BY child_exchange_id",
    )?;
    let children = query
        .query_map([parent.exchange_id], |row| row.get::<_, String>(0))?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    for child in children
        .into_iter()
        .filter(|child| !carried.contains(child))
    {
        settle_report(
            connection,
            parent,
            &child,
            Settlement::Retired,
            occurred_at_ms,
        )?;
    }
    Ok(())
}

fn pending_stopped_reports(
    connection: &Connection,
    parent: ExchangeOwner<'_>,
) -> Result<Vec<String>> {
    let mut query = connection.prepare_cached(
        "SELECT child.id FROM delegation AS edge
         JOIN exchange AS parent ON parent.id = edge.parent_exchange_id
         JOIN exchange AS child ON child.id = edge.child_exchange_id
         JOIN session_event AS admitted ON admitted.session_id = parent.session_id
             AND admitted.exchange_id = parent.id AND admitted.item_id = child.id
             AND admitted.kind = 'delegation'
         JOIN session_event AS finished ON finished.session_id = child.session_id
             AND finished.exchange_id = child.id AND finished.item_id = child.id
             AND finished.kind = 'assignment_finished'
         WHERE parent.id = ?1 AND parent.session_id = ?2
             AND parent.state IN ('running', 'finalizing') AND edge.report_state = 'pending'
             AND child.state IN ('failed', 'interrupted', 'cancelled')
             AND json_extract(admitted.details, '$.source') = 'model'
             AND json_extract(admitted.details, '$.child_session_id') = child.session_id
             AND json_extract(admitted.details, '$.child_exchange_id') = child.id
             AND json_extract(finished.details, '$.continuation.state') = 'requires_authorization'
             AND json_extract(finished.details, '$.continuation.task_id') = child.id
         ORDER BY child.id",
    )?;
    Ok(query
        .query_map(params![parent.exchange_id, parent.session_id], |row| {
            row.get(0)
        })?
        .collect::<rusqlite::Result<_>>()?)
}

fn root(session: &SessionRow) -> &str {
    match &session.purpose {
        Purpose::ManagedChild {
            root_session_id, ..
        } => root_session_id,
        Purpose::Conversation
        | Purpose::Aside { .. }
        | Purpose::PlanReviewAnswer { .. }
        | Purpose::Background { .. } => &session.id,
    }
}

#[cfg(test)]
mod tests {
    use crate::{exchange::ExchangeOutcome, storage::test::session as fixture_session};

    use super::super::exchange::PendingWork;
    use super::*;

    #[test]
    fn assignment_replay_and_report_keep_child_execution_separate() -> Result<()> {
        let mut connection = Connection::open_in_memory()?;
        super::super::schema::initialize(&mut connection, 107)?;
        let transaction = connection.transaction()?;
        let root = SessionRow::from_session(&fixture_session("root", "/workspace"), None);
        session::create(&transaction, &root)?;
        let mut child = SessionRow::from_session(&fixture_session("child", "/workspace"), None);
        child.purpose = Purpose::ManagedChild {
            root_session_id: "root".to_owned(),
            agent_path: "/root/child".to_owned(),
            profile: "writer".to_owned(),
        };
        session::create(&transaction, &child)?;
        let parent = ExchangeOwner {
            session_id: "root",
            exchange_id: "parent-exchange",
        };
        parent.open(&transaction, 1, ExchangeState::Running)?;
        let request = Assignment {
            parent,
            child_session_id: "child",
            child_exchange_id: "original-assignment",
            operation_id: "request",
            source: AgentSource::Model,
            instruction: "inspect the change",
        };
        assert_eq!(request.admit(&transaction, 2)?, Admission::Inserted);
        let retry = Assignment {
            child_exchange_id: "unneeded-id",
            ..request
        };
        assert_eq!(
            retry.admit(&transaction, 2)?,
            Admission::Replayed {
                child_exchange_id: "original-assignment".to_owned()
            }
        );
        let different = Assignment {
            instruction: "different assignment",
            ..retry
        };
        assert!(different.admit(&transaction, 2).is_err());

        let child_owner = ExchangeOwner {
            session_id: "child",
            exchange_id: "original-assignment",
        };
        assert!(ready_reports(&transaction, parent)?.is_empty());
        assert!(
            settle_report(
                &transaction,
                parent,
                child_owner.exchange_id,
                Settlement::Delivered,
                3
            )
            .is_err()
        );
        child_owner.start(&transaction, 3)?;
        child_owner.begin_finalization(&transaction, 4, ExchangeOutcome::Complete)?;
        child_owner.close(
            &transaction,
            5,
            ExchangeOutcome::Complete,
            None,
            PendingWork::default(),
        )?;
        assert_eq!(
            ready_reports(&transaction, parent)?,
            [Report {
                child_session_id: "child".to_owned(),
                child_exchange_id: "original-assignment".to_owned(),
                state: ExchangeState::Complete,
            }]
        );
        settle_report(
            &transaction,
            parent,
            child_owner.exchange_id,
            Settlement::Delivered,
            6,
        )?;
        settle_report(
            &transaction,
            parent,
            child_owner.exchange_id,
            Settlement::Delivered,
            7,
        )?;
        assert!(ready_reports(&transaction, parent)?.is_empty());
        assert_eq!(child_owner.state(&transaction)?, ExchangeState::Complete);
        Ok(())
    }

    #[test]
    fn failed_parent_keeps_live_assignments_and_carries_terminal_cancellation() -> Result<()> {
        let mut connection = Connection::open_in_memory()?;
        super::super::schema::initialize(&mut connection, 107)?;
        let transaction = connection.transaction()?;
        let root = SessionRow::from_session(&fixture_session("root", "/workspace"), None);
        session::create(&transaction, &root)?;
        let mut child = SessionRow::from_session(&fixture_session("child", "/workspace"), None);
        child.purpose = Purpose::ManagedChild {
            root_session_id: "root".into(),
            agent_path: "/root/child".into(),
            profile: "writer".into(),
        };
        session::create(&transaction, &child)?;
        let parent = ExchangeOwner {
            session_id: "root",
            exchange_id: "parent",
        };
        parent.open(&transaction, 1, ExchangeState::Running)?;
        let cancelled = Assignment {
            parent,
            child_session_id: "child",
            child_exchange_id: "cancelled-assignment",
            operation_id: "cancelled-request",
            source: AgentSource::Model,
            instruction: "Inspect the first file",
        };
        cancelled.admit(&transaction, 2)?;
        let live = Assignment {
            child_exchange_id: "live-assignment",
            operation_id: "live-request",
            instruction: "Inspect the second file",
            ..cancelled
        };
        live.admit(&transaction, 3)?;
        let live = ExchangeOwner {
            session_id: "child",
            exchange_id: "live-assignment",
        };
        live.start(&transaction, 3)?;
        let cancelled = ExchangeOwner {
            session_id: "child",
            exchange_id: "cancelled-assignment",
        };
        cancelled.close(
            &transaction,
            4,
            ExchangeOutcome::Cancelled,
            None,
            PendingWork::default(),
        )?;
        parent.begin_finalization(&transaction, 5, ExchangeOutcome::Failed)?;

        retire_pending_reports(&transaction, parent, 6)?;
        assert_eq!(ready_reports(&transaction, parent)?.len(), 1);
        retire_failed_reports(&transaction, parent, 7)?;
        assert!(ready_reports(&transaction, parent)?.is_empty());
        assert!(super::super::delivery::stopped_child::cancellation_pending(
            &transaction,
            parent.session_id,
            cancelled.exchange_id,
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
}
