use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};
use serde::{Deserialize, Serialize};

use crate::{
    agent::{Agent, AgentContinuationPolicy, AgentSource, AgentTask},
    broker::{Clock, SystemClock},
    exchange::{Exchange, ExchangeOutcome, ExchangeState},
    provider::ScopeOwner,
    storage::SqliteStore,
    tools::lsp::HostFileChange,
};

use super::super::delivery::{
    managed::{self, AttachmentSettlement},
    stopped_child,
};
use super::super::exchange::{self, ExchangeOwner};
use super::super::recovery;
use super::super::turn::InterruptionCause;
use super::{Admission, Assignment, Opening, content, session};

#[derive(Deserialize, Serialize)]
struct ResultEvidence {
    final_response: Option<String>,
    error: Option<String>,
    cancelled_by: Option<crate::agent::AgentSource>,
    continuation: crate::agent::AgentContinuationPolicy,
}

#[derive(Deserialize, Serialize)]
struct ManagedProfile {
    source: crate::agent::AgentSource,
    nickname: Option<String>,
    selection: crate::agent::AgentSelection,
}

enum ParentAdmission {
    Retain,
    CompleteManual,
}

const MANAGED_AGENT_SELECT: &str =
    "SELECT child.id, child.name, child.purpose, child.provider_thread_id,
            child.created_at_ms, child.updated_at_ms, selected.details,
            (SELECT json_extract(details, '$.continuation') FROM session_event
             WHERE session_id = child.id AND kind = 'assignment_finished'
             ORDER BY event_id DESC LIMIT 1)
     FROM session AS child
     JOIN session_event AS selected ON selected.session_id = child.id
          AND selected.kind = 'managed_profile_selected'
     WHERE child.deleted = 0 AND json_extract(child.purpose, '$.root_session_id') = ?1";

impl SqliteStore {
    /// Persist a physical effect under the admitted child invocation and its assigning exchange.
    pub(crate) fn save_managed_host_file_change(
        &mut self,
        exchange: &Exchange,
        change: &HostFileChange,
        occurred_at_ms: i64,
    ) -> Result<()> {
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        write_host_file_change(&transaction, exchange, change, occurred_at_ms)?;
        transaction.commit()?;
        Ok(())
    }

    /// Commit managed identity, assignment, and child exchange before coordinator dispatch.
    pub(in crate::storage) fn event_admit_agent_task(
        &mut self,
        agent: &Agent,
        task: &AgentTask,
        parent: &Exchange,
        authorization: Option<&forge_provider_api::ExchangeId>,
    ) -> Result<()> {
        self.admit_managed_assignment(agent, task, parent, authorization, ParentAdmission::Retain)
    }

    /// Commit the completed host admission together with its independent manual assignment.
    pub(crate) fn admit_manual_agent_task(
        &mut self,
        agent: &Agent,
        task: &AgentTask,
        parent: &Exchange,
        authorization: Option<&forge_provider_api::ExchangeId>,
    ) -> Result<()> {
        ensure!(
            self.uses_event_history(),
            "manual admission requires indexed history"
        );
        self.verify_agent_admission(agent, task, parent)?;
        self.admit_managed_assignment(
            agent,
            task,
            parent,
            authorization,
            ParentAdmission::CompleteManual,
        )
    }

    fn admit_managed_assignment(
        &mut self,
        agent: &Agent,
        task: &AgentTask,
        parent: &Exchange,
        authorization: Option<&forge_provider_api::ExchangeId>,
        parent_admission: ParentAdmission,
    ) -> Result<()> {
        let assignment = Assignment {
            parent: ExchangeOwner {
                session_id: &parent.session_id,
                exchange_id: &parent.id,
            },
            child_session_id: &agent.id,
            child_exchange_id: &task.id,
            operation_id: &task.operation_id,
            source: task.source,
            instruction: &task.message,
        };
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        if let Some(Admission::Replayed { child_exchange_id }) = assignment.replay(&transaction)? {
            ensure!(
                child_exchange_id == task.id,
                "child retry changed its committed identity"
            );
            return Ok(());
        }
        let root = session::get(&transaction, &agent.session_id)?
            .context("managed child root session is unavailable")?;
        let child = session::SessionRow::managed_child(&root, agent)?;
        match session::get(&transaction, &agent.id)? {
            Some(existing) => {
                ensure!(
                    matches!(
                        existing.purpose,
                        session::Purpose::ManagedChild { root_session_id, agent_path, profile }
                            if root_session_id == root.id
                                && agent_path == agent.task_path && profile == agent.definition
                    ),
                    "managed child identity belongs to different work"
                );
                ensure!(
                    existing.provider == child.provider,
                    "managed child provider changed"
                );
                let last: Option<(String, String)> = transaction
                    .query_row(
                        "SELECT exchange_id, details FROM session_event
                     WHERE session_id = ?1 AND kind = 'assignment_finished'
                     ORDER BY event_id DESC LIMIT 1",
                        [&agent.id],
                        |row| Ok((row.get(0)?, row.get(1)?)),
                    )
                    .optional()?;
                let stopped = last
                    .as_ref()
                    .map(|(_, details)| serde_json::from_str::<ResultEvidence>(details))
                    .transpose()?
                    .and_then(|result| match result.continuation {
                        crate::agent::AgentContinuationPolicy::Ready => None,
                        crate::agent::AgentContinuationPolicy::RequiresAuthorization {
                            task_id,
                        } => Some(task_id),
                    });
                if let Some(stopped) = stopped {
                    let already_authorized: bool = transaction.query_row(
                        "SELECT EXISTS(SELECT 1 FROM session_event
                         WHERE session_id = ?1 AND item_id = ?2 AND kind = 'assignment_authorized')",
                        params![agent.id, stopped.as_str()],
                        |row| row.get(0),
                    )?;
                    if !already_authorized {
                        ensure!(
                            authorization == Some(&stopped)
                                && matches!(task.source, crate::agent::AgentSource::User),
                            "child continuation requires an explicit grant for the stopped assignment"
                        );
                        authorize_assignment(
                            &transaction,
                            &agent.id,
                            stopped.as_str(),
                            task.created_at_ms,
                        )?;
                    } else {
                        ensure!(
                            authorization.is_none(),
                            "child continuation grant was already used"
                        );
                    }
                } else {
                    ensure!(
                        authorization.is_none(),
                        "child continuation grant has no stopped assignment"
                    );
                }
            }
            None => {
                ensure!(
                    task.ordinal == 1 && authorization.is_none(),
                    "follow-up has no admitted child"
                );
                session::create(&transaction, &child)?;
                let details = serde_json::to_string(&ManagedProfile {
                    source: agent.source,
                    nickname: agent.nickname.clone(),
                    selection: agent
                        .selection
                        .clone()
                        .context("managed selection is unavailable")?,
                })?;
                transaction.execute(
                    "INSERT INTO session_event (session_id, kind, occurred_at_ms, details)
                     VALUES (?1, 'managed_profile_selected', ?2, ?3)",
                    params![agent.id, agent.created_at_ms, details],
                )?;
            }
        }
        let parent_exists: bool = transaction.query_row(
            "SELECT EXISTS(SELECT 1 FROM exchange WHERE id = ?1 AND session_id = ?2)",
            params![parent.id, parent.session_id],
            |row| row.get(0),
        )?;
        if matches!(parent_admission, ParentAdmission::CompleteManual) {
            ensure!(
                !parent_exists
                    && task.source == AgentSource::User
                    && parent.state() == ExchangeState::Running
                    && parent.turn.is_empty()
                    && parent.input_message_id.is_none()
                    && parent.checkpoint_before.is_none()
                    && parent.checkpoint_after.is_none(),
                "manual child admission requires a fresh user-owned parent without provider work"
            );
        }
        if !parent_exists {
            ensure!(
                matches!(task.source, crate::agent::AgentSource::User),
                "model delegation has no admitted parent exchange"
            );
            exchange::runtime::open(&transaction, parent)?;
        }
        ensure!(
            matches!(
                assignment.admit(&transaction, task.created_at_ms)?,
                Admission::Inserted
            ),
            "child assignment changed during admission"
        );
        if matches!(parent_admission, ParentAdmission::CompleteManual) {
            let pending = recovery::outstanding(&transaction, &parent.session_id)?.pending_work();
            assignment.parent.close_manual_admission(
                &transaction,
                assignment.child_exchange_id,
                task.created_at_ms,
                pending,
            )?;
        }
        transaction.commit()?;
        match parent_admission {
            ParentAdmission::Retain => {
                self.publish_admission_exchange(&parent.session_id, &parent.id, None)
            }
            ParentAdmission::CompleteManual => self.publish_checkpoint_exchange(parent),
        }
    }

    /// Read the durable managed-agent profiles and continuation gates for one root.
    pub(in crate::storage) fn event_list_agents(&self, root: &str) -> Result<Vec<Agent>> {
        self.read_snapshot(|| {
            let sql = format!("{MANAGED_AGENT_SELECT} ORDER BY child.created_at_ms, child.id");
            let mut statement = self.connection.prepare_cached(&sql)?;
            let mut rows = statement.query([root])?;
            let mut agents = Vec::new();
            while let Some(row) = rows.next()? {
                agents.push(read_managed_agent(&self.connection, root, row)?);
            }
            Ok(agents)
        })
    }

    /// Read assignments in parent admission order for coordinator restoration.
    pub(in crate::storage) fn event_list_agent_tasks(&self, root: &str) -> Result<Vec<AgentTask>> {
        self.read_snapshot(|| {
            let mut statement = self.connection.prepare_cached(
                "SELECT json_extract(details, '$.operation_id') FROM session_event
             WHERE session_id = ?1 AND kind = 'delegation' ORDER BY event_id",
            )?;
            let operations = statement
                .query_map([root], |row| row.get::<_, String>(0))?
                .collect::<rusqlite::Result<Vec<_>>>()?;
            operations
                .into_iter()
                .map(|operation| {
                    self.event_find_agent_task_operation(root, &operation)?
                        .context("managed assignment disappeared while restoring the coordinator")
                })
                .collect()
        })
    }

    /// Persist the managed conversation's native identity under its original owner.
    pub(in crate::storage) fn event_save_agent_identity(&mut self, agent: &Agent) -> Result<()> {
        if agent.is_primary() {
            return Ok(());
        }
        let changed = self.connection.execute(
            "UPDATE session SET provider_thread_id = COALESCE(?3, provider_thread_id),
                updated_at_ms = MAX(updated_at_ms, ?4)
             WHERE id = ?1 AND deleted = 0 AND json_extract(purpose, '$.root_session_id') = ?2",
            params![
                agent.id,
                agent.session_id,
                agent.provider_thread_id,
                agent.updated_at_ms
            ],
        )?;
        ensure!(
            changed == 1,
            "managed native identity has no matching session owner"
        );
        Ok(())
    }

    /// Recover a committed child operation without allocating a second task or exchange.
    pub(in crate::storage) fn event_find_agent_task_operation(
        &self,
        session_id: &str,
        operation_id: &str,
    ) -> Result<Option<AgentTask>> {
        self.read_snapshot(|| {
            let previous = self.connection.query_row(
                "SELECT opened.exchange_id, opened.details, opened.stream_id,
                        opened.occurred_at_ms, child.state, assignment.report_state,
                        (SELECT count(*) FROM session_event AS earlier
                         WHERE earlier.session_id = child.session_id AND earlier.kind = 'assignment_opened'
                           AND earlier.event_id <= opening.event_id),
                        (SELECT occurred_at_ms FROM session_event
                         WHERE session_id = child.session_id AND exchange_id = child.id
                           AND kind = 'exchange_closed' ORDER BY event_id DESC LIMIT 1),
                        (SELECT details FROM session_event
                         WHERE session_id = child.session_id AND exchange_id = child.id
                           AND kind = 'assignment_finished' ORDER BY event_id DESC LIMIT 1)
                 FROM session_event AS opened
                 JOIN delegation AS assignment ON assignment.child_exchange_id = opened.item_id
                 JOIN exchange AS child ON child.id = assignment.child_exchange_id
                 JOIN session_event AS opening ON opening.session_id = child.session_id
                       AND opening.exchange_id = child.id AND opening.kind = 'assignment_opened'
                 WHERE opened.session_id = ?1 AND opened.kind = 'delegation'
                       AND json_extract(opened.details, '$.operation_id') = ?2",
                params![session_id, operation_id],
                |row| Ok((
                    row.get::<_, String>(0)?, row.get::<_, String>(1)?, row.get::<_, String>(2)?,
                    row.get(3)?, exchange::read_state(row, 4)?, row.get::<_, String>(5)?,
                    row.get::<_, i64>(6)?, row.get(7)?, row.get::<_, Option<String>>(8)?,
                )),
            ).optional()?;
            let Some((parent_exchange_id, details, stream, created_at_ms, state, report_state, ordinal, completed_at_ms, result)) = previous else {
                return Ok(None);
            };
            let opening: Opening<'_> = serde_json::from_str(&details)?;
            let bytes = content::read_bytes(&self.connection, &stream, 0, usize::MAX)?;
            let result: Option<ResultEvidence> = result.as_deref().map(serde_json::from_str).transpose()?;
            let (final_response, error, cancelled_by) = result.map_or(
                (None, None, None),
                |result| (result.final_response, result.error, result.cancelled_by),
            );
            Ok(Some(AgentTask {
                id: opening.child_exchange_id.to_owned(),
                session_id: session_id.to_owned(),
                agent_id: opening.child_session_id.to_owned(),
                operation_id: opening.operation_id.to_owned(),
                ordinal: u64::try_from(ordinal).context("managed assignment has an invalid ordinal")?,
                source: opening.source,
                parent_exchange_id,
                message: String::from_utf8(bytes.content)?,
                state,
                final_response,
                error,
                parent_reported: report_state == "delivered"
                    || report_state == "retired"
                        && !stopped_child::is_pending(&self.connection, session_id, opening.child_exchange_id)?,
                cancelled_by,
                created_at_ms,
                last_activity_at_ms: None,
                completed_at_ms,
            }))
        })
    }

    /// Consume reports captured by an accepted user request and grant only their original stops.
    pub(in crate::storage) fn event_acknowledge_child_reports(
        &mut self,
        parent_scope: &crate::provider::InvocationScope,
        captured: &[AgentTask],
    ) -> Result<Vec<(Agent, AgentTask)>> {
        let owner = parent_scope.owner();
        let parent = ExchangeOwner {
            session_id: owner.session_id().as_str(),
            exchange_id: parent_scope.exchange_id.as_str(),
        };
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let requested: bool = transaction.query_row(
            "SELECT EXISTS(SELECT 1 FROM session_event
             WHERE session_id = ?1 AND exchange_id = ?2 AND turn_id = ?3 AND kind = 'turn_requested')",
            params![parent.session_id, parent.exchange_id, parent_scope.turn_id.as_str()],
            |row| row.get(0),
        )?;
        ensure!(
            requested,
            "child report receipt has no original parent invocation"
        );
        let mut seen = std::collections::HashSet::new();
        let mut acknowledged = Vec::with_capacity(captured.len());
        let occurred_at_ms = SystemClock.now_ms();
        for expected in captured {
            ensure!(
                seen.insert(&expected.id),
                "child report receipt repeats a task"
            );
            ensure!(
                expected.session_id == parent.session_id
                    && expected.parent_exchange_id == parent.exchange_id
                    && expected.source == AgentSource::Model,
                "child report receipt crosses the original parent exchange"
            );
            let (state, report, opening, completed_at) = transaction
                .query_row(
                    "SELECT child.state, edge.report_state, opened.details, finished.occurred_at_ms
                 FROM delegation AS edge
                 JOIN exchange AS child ON child.id = edge.child_exchange_id
                 JOIN session_event AS opened ON opened.session_id = ?1
                      AND opened.exchange_id = edge.parent_exchange_id
                      AND opened.item_id = child.id AND opened.kind = 'delegation'
                      AND json_extract(opened.details, '$.operation_id') = ?5
                 JOIN session_event AS finished ON finished.event_id = (
                     SELECT event_id FROM session_event WHERE exchange_id = ?3
                     AND kind IN ('exchange_started', 'exchange_finalizing', 'exchange_closed')
                     ORDER BY event_id DESC LIMIT 1
                 ) AND finished.session_id = child.session_id AND finished.kind = 'exchange_closed'
                 WHERE edge.parent_exchange_id = ?2 AND child.id = ?3 AND child.session_id = ?4",
                    params![
                        parent.session_id,
                        parent.exchange_id,
                        expected.id,
                        expected.agent_id,
                        expected.operation_id
                    ],
                    |row| {
                        Ok((
                            exchange::read_state(row, 0)?,
                            row.get::<_, String>(1)?,
                            row.get::<_, String>(2)?,
                            row.get::<_, i64>(3)?,
                        ))
                    },
                )
                .context("child report receipt has no completed original assignment")?;
            let opening: Opening<'_> = serde_json::from_str(&opening)?;
            ensure!(
                opening.source == AgentSource::Model
                    && opening.operation_id == expected.operation_id
                    && opening.child_session_id == expected.agent_id
                    && opening.child_exchange_id == expected.id
                    && state == expected.state
                    && Some(completed_at) == expected.completed_at_ms,
                "child report receipt differs from the original completed assignment"
            );
            let sql = format!("{MANAGED_AGENT_SELECT} AND child.id = ?2");
            let mut statement = transaction.prepare_cached(&sql)?;
            let mut rows = statement.query(params![parent.session_id, expected.agent_id])?;
            let mut agent = read_managed_agent(
                &transaction,
                parent.session_id,
                rows.next()?
                    .context("report has no managed child in its original tree")?,
            )?;
            if report == "delivered" && agent.continuation == AgentContinuationPolicy::Ready {
                continue;
            }
            let task_id = forge_provider_api::ExchangeId::from(expected.id.as_str());
            ensure!(
                agent.authorize_continuation(&task_id)?,
                "child report receipt no longer matches the stopped assignment"
            );
            super::settle_report(
                &transaction,
                parent,
                &expected.id,
                super::Settlement::Delivered,
                occurred_at_ms,
            )?;
            authorize_assignment(&transaction, &agent.id, &expected.id, occurred_at_ms)?;
            let mut task = expected.clone();
            task.parent_reported = true;
            acknowledged.push((agent, task));
        }
        transaction.commit()?;
        Ok(acknowledged)
    }

    /// Record a result as consumed by the original parent after its receipt succeeds.
    pub(in crate::storage) fn event_acknowledge_agent_result(
        &mut self,
        task: &AgentTask,
    ) -> Result<()> {
        if !task.parent_reported {
            return Ok(());
        }
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let parent = ExchangeOwner {
            session_id: &task.session_id,
            exchange_id: &task.parent_exchange_id,
        };
        let completed_at = task
            .completed_at_ms
            .context("unfinished task cannot acknowledge a report")?;
        let (report_state, child_state, admitted): (String, ExchangeState, String) = transaction.query_row(
            "SELECT edge.report_state, child.state, admitted.details FROM delegation AS edge
             JOIN exchange AS child ON child.id = edge.child_exchange_id
             JOIN exchange AS parent ON parent.id = edge.parent_exchange_id
             JOIN session_event AS admitted ON admitted.session_id = parent.session_id
                 AND admitted.exchange_id = parent.id AND admitted.item_id = child.id
                 AND admitted.kind = 'delegation'
             WHERE child.id = ?1 AND child.session_id = ?2 AND parent.id = ?3 AND parent.session_id = ?4",
            params![task.id, task.agent_id, parent.exchange_id, parent.session_id],
            |row| Ok((row.get(0)?, exchange::read_state(row, 1)?, row.get(2)?)),
        ).context("child report acknowledgement has no original assignment")?;
        let admitted: Opening<'_> = serde_json::from_str(&admitted)?;
        ensure!(
            child_state == task.state
                && ExchangeOutcome::try_from(child_state).is_ok()
                && admitted.source == task.source
                && admitted.operation_id == task.operation_id
                && admitted.child_session_id == task.agent_id
                && admitted.child_exchange_id == task.id,
            "child report acknowledgement differs from the original terminal assignment"
        );
        if report_state == "retired" && task.state == ExchangeState::Cancelled {
            stopped_child::settle(
                &transaction,
                parent.session_id,
                &task.id,
                completed_at,
                super::Settlement::Delivered,
            )?;
        } else if task.source == AgentSource::Model
            || (task.source == AgentSource::User && report_state == "not_required")
        {
            super::settle_report(
                &transaction,
                parent,
                &task.id,
                super::Settlement::Delivered,
                completed_at,
            )?;
        }
        Ok(transaction.commit()?)
    }

    /// Keep each terminal child outcome separate from its parent's report receipt.
    pub(in crate::storage) fn event_close_managed_tasks(
        &mut self,
        agent: &Agent,
        outcomes: &[(&AgentTask, &Exchange)],
    ) -> Result<()> {
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let child =
            session::get(&transaction, &agent.id)?.context("managed child is unavailable")?;
        ensure!(
            matches!(
                child.purpose, session::Purpose::ManagedChild { root_session_id, .. }
                    if root_session_id == agent.session_id
            ),
            "child completion crosses agent tree ownership"
        );
        let mut outstanding = recovery::outstanding(&transaction, &agent.id)?;
        for (task, exchange) in outcomes {
            let owner = ExchangeOwner {
                session_id: &agent.id,
                exchange_id: &task.id,
            };
            let completed_at_ms = task.completed_at_ms.context("child result is unsettled")?;
            for change in &exchange.host_file_changes {
                write_host_file_change(&transaction, exchange, change, completed_at_ms)?;
            }
            let outcome = crate::exchange::ExchangeOutcome::try_from(task.state)?;
            ensure!(
                outstanding
                    .turns
                    .iter()
                    .all(|turn| turn.owner().exchange_id != task.id),
                "child result has an unsettled turn"
            );
            let evidence = serde_json::to_string(&ResultEvidence {
                final_response: task.final_response.clone(),
                error: task.error.clone(),
                cancelled_by: task.cancelled_by,
                continuation: agent.continuation.clone(),
            })?;
            let previous: Option<String> = transaction
                .query_row(
                    "SELECT details FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
                    AND kind = 'assignment_finished' ORDER BY event_id DESC LIMIT 1",
                    params![agent.id, task.id],
                    |row| row.get(0),
                )
                .optional()?;
            if let Some(previous) = previous {
                ensure!(
                    previous == evidence && owner.state(&transaction)? == task.state,
                    "child retry differs from its committed result"
                );
                continue;
            }
            let attachment = if exchange.turn.is_empty() {
                AttachmentSettlement::Return
            } else {
                AttachmentSettlement::Acknowledge
            };
            managed::settle_assignment(
                &transaction,
                owner,
                completed_at_ms,
                &mut outstanding.deliveries,
                attachment,
            )?;
            owner.close(
                &transaction,
                completed_at_ms,
                outcome,
                None,
                outstanding.pending_work(),
            )?;
            write_assignment_result(&transaction, owner, completed_at_ms, &evidence)?;
            let suppressed_followup = task.state == ExchangeState::Cancelled
                && task.parent_reported
                && exchange.turn.is_empty();
            if suppressed_followup {
                let parent = ExchangeOwner {
                    session_id: &task.session_id,
                    exchange_id: &task.parent_exchange_id,
                };
                super::settle_report(
                    &transaction,
                    parent,
                    &task.id,
                    super::Settlement::Retired,
                    completed_at_ms,
                )?;
            }
            if task.state != ExchangeState::Cancelled || suppressed_followup {
                stopped_child::settle(
                    &transaction,
                    &task.session_id,
                    &task.id,
                    completed_at_ms,
                    super::Settlement::Retired,
                )?;
            }
        }
        transaction.execute(
            "UPDATE session SET provider_thread_id = COALESCE(?2, provider_thread_id), updated_at_ms = MAX(updated_at_ms, ?3)
             WHERE id = ?1",
            params![agent.id, agent.provider_thread_id, agent.updated_at_ms],
        )?;
        Ok(transaction.commit()?)
    }
}

/// List the independent runtime identities held by one root.
pub(in crate::storage::event_store) fn managed_child_ids(
    connection: &Connection,
    root_session_id: &str,
) -> Result<Vec<String>> {
    let mut query = connection.prepare_cached(
        "SELECT child.id FROM session AS child
         WHERE child.deleted = 0 AND json_extract(child.purpose, '$.root_session_id') = ?1
           AND EXISTS (SELECT 1 FROM session AS root WHERE root.id = ?1 AND root.deleted = 0)
         ORDER BY child.id",
    )?;
    Ok(query
        .query_map([root_session_id], |row| row.get(0))?
        .collect::<rusqlite::Result<_>>()?)
}

/// Settle detached assignments under the recovered child lease.
///
/// The caller holds the root and child leases and has collected the prior native
/// process scope. Close each assignment in its own session. The root's finalizer
/// captures workspace changes after all managed work has stopped.
pub(in crate::storage::event_store) fn recover_assignments(
    connection: &Connection,
    root_session_id: &str,
    child_session_id: &str,
    now_ms: i64,
) -> Result<()> {
    // Finish the child's local execution before closing assignments or returning input.
    let mut outstanding = recovery::interrupt_detached(connection, child_session_id, now_ms)?;
    outstanding.tools.clear();
    if outstanding.exchanges.is_empty() {
        return Ok(());
    }
    let mut assignment = connection.prepare_cached(
        "SELECT edge.parent_exchange_id, edge.report_state = 'pending'
         FROM delegation AS edge JOIN exchange AS parent ON parent.id = edge.parent_exchange_id
         WHERE edge.child_exchange_id = ?1 AND parent.session_id = ?2",
    )?;

    // Retire each detached assignment and its report in the same recovery transaction.
    for work in &outstanding.exchanges {
        let (parent_exchange_id, pending_report): (String, bool) = assignment
            .query_row(params![work.exchange_id, root_session_id], |row| {
                Ok((row.get(0)?, row.get(1)?))
            })
            .with_context(|| {
                format!(
                    "read the parent of detached assignment {}",
                    work.exchange_id
                )
            })?;
        let owner = ExchangeOwner {
            session_id: child_session_id,
            exchange_id: &work.exchange_id,
        };
        let stopped =
            stopped_child::cancellation_pending(connection, root_session_id, &work.exchange_id)?;
        let (outcome, cause, evidence) = if stopped {
            (
                ExchangeOutcome::Cancelled,
                None,
                ResultEvidence {
                    final_response: None,
                    error: Some(AgentSource::User.cancellation_reason().into()),
                    cancelled_by: Some(AgentSource::User),
                    continuation: AgentContinuationPolicy::RequiresAuthorization {
                        task_id: work.exchange_id.as_str().into(),
                    },
                },
            )
        } else {
            (
                ExchangeOutcome::Interrupted,
                Some(InterruptionCause::OwnerLost),
                ResultEvidence {
                    final_response: None,
                    error: Some("Runtime restarted. Inspect completed effects before assigning an explicit follow-up".into()),
                    cancelled_by: None,
                    continuation: AgentContinuationPolicy::Ready,
                },
            )
        };
        managed::settle_assignment(
            connection,
            owner,
            now_ms,
            &mut outstanding.deliveries,
            AttachmentSettlement::Return,
        )?;
        owner.close(
            connection,
            now_ms,
            outcome,
            cause,
            outstanding.pending_work(),
        )?;
        write_assignment_result(
            connection,
            owner,
            now_ms,
            &serde_json::to_string(&evidence)?,
        )?;
        if pending_report {
            let parent = ExchangeOwner {
                session_id: root_session_id,
                exchange_id: &parent_exchange_id,
            };
            super::settle_report(
                connection,
                parent,
                &work.exchange_id,
                super::Settlement::Retired,
                now_ms,
            )?;
        }
    }
    connection.execute(
        "UPDATE session SET updated_at_ms = MAX(updated_at_ms, ?2) WHERE id = ?1",
        params![child_session_id, now_ms],
    )?;
    Ok(())
}

/// Read a visible managed profile without reading its inbox or current execution policy.
pub(in crate::storage::event_store) fn read_display_agent(
    connection: &Connection,
    root: &str,
    child: &str,
    cutoff: i64,
) -> Result<Option<Agent>> {
    let mut statement = connection.prepare_cached(
        "SELECT child.id, child.name, child.purpose, child.provider_thread_id,
                child.created_at_ms, child.updated_at_ms,
                json_set(selected.details, '$.selection.instructions', '')
         FROM session AS child JOIN session_event AS selected ON selected.session_id = child.id
         WHERE child.id = ?2 AND json_extract(child.purpose, '$.root_session_id') = ?1
           AND selected.kind = 'managed_profile_selected' AND selected.event_id <= ?3
         ORDER BY selected.event_id LIMIT 1",
    )?;
    let mut rows = statement.query(params![root, child, cutoff])?;
    rows.next()?
        .map(|row| read_managed_agent_header(root, row))
        .transpose()
}

fn read_managed_agent(
    connection: &Connection,
    root: &str,
    row: &rusqlite::Row<'_>,
) -> Result<Agent> {
    let mut agent = read_managed_agent_header(root, row)?;
    let last: Option<String> = row.get(7)?;
    let mut continuation: AgentContinuationPolicy = last
        .as_deref()
        .map(serde_json::from_str)
        .transpose()?
        .unwrap_or_default();
    if let AgentContinuationPolicy::RequiresAuthorization { task_id } = &continuation {
        let authorized: bool = connection.query_row(
            "SELECT EXISTS(SELECT 1 FROM session_event WHERE session_id = ?1
             AND kind = 'assignment_authorized' AND item_id = ?2)",
            params![agent.id, task_id.as_str()],
            |row| row.get(0),
        )?;
        if authorized {
            continuation = AgentContinuationPolicy::Ready;
        }
    }
    agent.inbox = managed::inbox(connection, &agent.id)?;
    agent.continuation = continuation;
    Ok(agent)
}

fn read_managed_agent_header(root: &str, row: &rusqlite::Row<'_>) -> Result<Agent> {
    let purpose: session::Purpose = serde_json::from_str(&row.get::<_, String>(2)?)?;
    let session::Purpose::ManagedChild {
        agent_path,
        profile,
        ..
    } = purpose
    else {
        anyhow::bail!("managed profile has a foreign session purpose");
    };
    let selected: ManagedProfile = serde_json::from_str(&row.get::<_, String>(6)?)?;
    let provider_thread_id: Option<String> = row.get(3)?;
    Ok(Agent {
        id: row.get(0)?,
        session_id: root.to_owned(),
        state: if provider_thread_id.is_some() {
            crate::agent::AgentState::Ready
        } else {
            crate::agent::AgentState::Starting
        },
        provider_thread_id,
        definition: profile,
        nickname: selected.nickname,
        task_name: row.get(1)?,
        task_path: agent_path,
        source: selected.source,
        selection: Some(selected.selection),
        inbox: Vec::new(),
        continuation: AgentContinuationPolicy::Ready,
        created_at_ms: row.get(4)?,
        updated_at_ms: row.get(5)?,
    })
}

fn authorize_assignment(
    connection: &Connection,
    child_session_id: &str,
    assignment_id: &str,
    occurred_at_ms: i64,
) -> Result<()> {
    connection.execute(
        "INSERT INTO session_event (session_id, exchange_id, item_id, kind, occurred_at_ms)
         VALUES (?1, ?2, ?2, 'assignment_authorized', ?3)",
        params![child_session_id, assignment_id, occurred_at_ms],
    )?;
    Ok(())
}

fn write_assignment_result(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    completed_at_ms: i64,
    evidence: &str,
) -> Result<()> {
    connection.execute(
        "INSERT INTO session_event (session_id, exchange_id, item_id, kind, occurred_at_ms, details)
         VALUES (?1, ?2, ?2, 'assignment_finished', ?3, ?4)",
        params![owner.session_id, owner.exchange_id, completed_at_ms, evidence],
    )?;
    Ok(())
}

fn write_host_file_change(
    connection: &rusqlite::Connection,
    exchange: &Exchange,
    change: &HostFileChange,
    occurred_at_ms: i64,
) -> Result<()> {
    let owner = change.scope.owner();
    ensure!(
        owner.session_id().as_str() == exchange.session_id
            && owner.agent_id().as_str() == exchange.agent_id
            && change.scope.exchange_id.as_str() == exchange.id,
        "managed file effect crosses invocation ownership"
    );
    let previous: Option<String> = connection
        .query_row(
            "SELECT details FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
         AND item_id = ?3 AND kind = 'managed_host_file_changed'
         ORDER BY event_id DESC LIMIT 1",
            params![exchange.session_id, exchange.id, change.call_id.as_str()],
            |row| row.get(0),
        )
        .optional()?;
    if let Some(previous) = previous {
        let mut recorded: HostFileChange = serde_json::from_str(&previous)?;
        if recorded == *change {
            return Ok(());
        }
        ensure!(
            recorded.native_item_id.is_none() && change.native_item_id.is_some(),
            "managed file effect changed after recording"
        );
        recorded.native_item_id = change.native_item_id.clone();
        ensure!(
            recorded == *change,
            "managed file effect changed during native correlation"
        );
    }
    let source = connection.query_row(
        "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms, details)
         SELECT requested.session_id, requested.exchange_id, requested.turn_id, ?4,
                'managed_host_file_changed', ?5, ?6
         FROM session_event AS requested JOIN delegation AS assigned
           ON assigned.child_exchange_id = requested.exchange_id
         WHERE requested.session_id = ?1 AND requested.exchange_id = ?2
           AND requested.turn_id = ?3 AND requested.kind = 'turn_requested'
         RETURNING event_id",
        params![exchange.session_id, exchange.id, change.scope.turn_id.as_str(),
                change.call_id.as_str(), occurred_at_ms, serde_json::to_string(change)?],
        |row| row.get(0),
    ).optional()?.context("managed file effect has no admitted child turn")?;
    super::super::file_paths::record(connection, source, &change.changes)
}

#[cfg(test)]
mod tests;
