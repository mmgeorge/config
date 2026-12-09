use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};
use serde::{Deserialize, Serialize};

use crate::{
    agent::{Agent, AgentContinuationPolicy, AgentSource, AgentTask},
    broker::{Clock, SystemClock},
    exchange::{Exchange, ExchangeOutcome, ExchangeState},
    provider::ScopeOwner,
    storage::{SqliteStore, objects::ObjectStore},
    tools::lsp::HostFileChange,
};

use super::super::admission::{ExchangeAdmission, allocate_exchange, read_id};
use super::super::delivery::{
    child_report,
    managed::{self, AttachmentSettlement},
    stopped_child,
};
use super::super::exchange::{
    self, ExchangeOwner,
    host_effect::{self, RetainedHostChange},
};
use super::super::{recovery, recovery_packet};
use super::super::turn::InterruptionCause;
use super::{Admission, Assignment, Opening, content, session};

#[derive(Deserialize, Serialize)]
struct ResultEvidence {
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

const MANAGED_AGENT_SELECT: &str = "WITH RECURSIVE member(id) AS (
         SELECT id FROM session WHERE id = ?1
         UNION
         SELECT child.id FROM session AS child JOIN member ON child.parent_id = member.id
         WHERE child.session_type = 4
     )
     SELECT child.id, child.name, subagent.profile, child.provider_thread_id,
            child.created_at_ms, child.updated_at_ms, selected.details,
            (SELECT json_extract(details, '$.continuation') FROM session_event
             WHERE session_id = child.id AND kind = 'assignment_finished'
             ORDER BY event_id DESC LIMIT 1)
     FROM member JOIN session AS child ON child.id = member.id
     JOIN subagent ON subagent.session_id = child.id
     JOIN session_event AS selected ON selected.session_id = child.id
          AND selected.kind = 'managed_profile_selected'
     WHERE child.id <> ?1 AND child.deleted = 0";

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
        write_host_file_change(
            &transaction,
            &self.objects,
            exchange,
            change,
            occurred_at_ms,
        )?;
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
    ) -> Result<AgentTask> {
        self.admit_managed_assignment(agent, task, parent, authorization, ParentAdmission::Retain)
    }

    /// Commit the completed host admission together with its independent manual assignment.
    pub(crate) fn admit_manual_agent_task(
        &mut self,
        agent: &Agent,
        task: &AgentTask,
        parent: &Exchange,
        authorization: Option<&forge_provider_api::ExchangeId>,
    ) -> Result<AgentTask> {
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
    ) -> Result<AgentTask> {
        let staged_assignment = Assignment {
            parent: ExchangeOwner {
                session_id: &parent.session_id,
                exchange_id: &parent.id,
            },
            child_session_id: &agent.id,
            operation_id: &task.operation_id,
            source: task.source,
            instruction: &task.message,
        };
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        if let Some(Admission::Replayed { child_exchange_id }) =
            staged_assignment.replay(&transaction)?
        {
            let mut admitted = task.clone();
            admitted.id = child_exchange_id;
            return Ok(admitted);
        }
        let root = session::get(&transaction, &agent.session_id)?
            .context("managed child root session is unavailable")?;
        let child = session::SessionRow::managed_child(&root, &parent.session_id, agent)?;
        match session::get(&transaction, &agent.id)? {
            Some(existing) => {
                ensure!(
                    matches!(existing.parent, session::SessionParent::Subagent(_))
                        && session::record::subagent_root(&transaction, &existing.id)? == root.id
                        && existing.name == agent.task_name
                        && session::record::subagent(&transaction, &existing.id)?
                            .is_some_and(|selection| selection.profile == agent.definition),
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
                        |row| Ok((read_id(row, 0)?, row.get(1)?)),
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
                let selection = agent
                    .selection
                    .as_ref()
                    .context("managed selection is unavailable")?;
                session::record::create_subagent(
                    &transaction,
                    &agent.id,
                    &session::record::SubagentSelection {
                        profile: selection.profile.clone(),
                        model_id: selection.model.clone(),
                        service_tier: selection.service_tier,
                    },
                )?;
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
        let parent_exchange_id = if parent_exists {
            parent.id.clone()
        } else {
            ensure!(
                matches!(task.source, crate::agent::AgentSource::User),
                "model delegation has no admitted parent exchange"
            );
            let opening = exchange::Opening {
                ordinal: parent.ordinal,
                state: ExchangeState::Running,
                prompt_id: None,
                approval_mode: parent.approval_mode,
                access_label: parent.opening_access_label.clone(),
                input: exchange::OpeningInput::UserText,
            };
            allocate_exchange(
                &transaction,
                ExchangeAdmission {
                    session_id: &parent.session_id,
                    opened_at_ms: parent.created_at_ms,
                    opening: &opening,
                    text: Some(exchange::OpeningText::Dispatched(&parent.prompt)),
                    input_id: None,
                    question_id: None,
                    assigning_exchange_id: None,
                },
            )?
            .to_string()
        };
        let assignment = Assignment {
            parent: ExchangeOwner {
                session_id: &parent.session_id,
                exchange_id: &parent_exchange_id,
            },
            ..staged_assignment
        };
        let selection = if task.ordinal > 1 && task.source == AgentSource::User {
            agent.selection.as_ref()
        } else {
            None
        };
        let Admission::Inserted { child_exchange_id } =
            assignment.admit(&transaction, task.created_at_ms, selection)?
        else {
            anyhow::bail!("child assignment changed during admission");
        };
        if matches!(parent_admission, ParentAdmission::CompleteManual) {
            let pending = recovery::outstanding(&transaction, &parent.session_id)?.pending_work();
            assignment.parent.close_manual_admission(
                &transaction,
                &child_exchange_id,
                task.created_at_ms,
                pending,
            )?;
        }
        transaction.commit()?;
        match parent_admission {
            ParentAdmission::Retain => {
                self.publish_admission_exchange(&parent.session_id, &parent_exchange_id, None)?;
            }
            ParentAdmission::CompleteManual => self.publish_checkpoint_exchange(parent)?,
        }
        let mut admitted = task.clone();
        admitted.id = child_exchange_id;
        admitted.parent_exchange_id = parent_exchange_id;
        Ok(admitted)
    }

    /// Read the model controls captured for the exact follow-up at its admission.
    pub(crate) fn managed_assignment_selection(
        &self,
        child_id: &str,
        exchange_id: &str,
    ) -> Result<Option<crate::agent::AgentSelection>> {
        let details = self.connection.query_row(
            "SELECT details FROM session_event WHERE session_id = ?1
             AND exchange_id = ?2 AND kind = 'assignment_opened'",
            params![child_id, exchange_id],
            |row| row.get::<_, Option<String>>(0),
        ).optional()?.flatten();
        details.as_deref().map(serde_json::from_str).transpose().map_err(Into::into)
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
                "WITH RECURSIVE member(id) AS (
                     SELECT id FROM session WHERE id = ?1
                     UNION
                     SELECT child.id FROM session AS child JOIN member ON child.parent_id = member.id
                     WHERE child.session_type = 4
                 )
                 SELECT admitted.session_id, json_extract(admitted.details, '$.operation_id')
                 FROM session_event AS admitted JOIN member ON member.id = admitted.session_id
                 JOIN exchange AS work ON work.id = admitted.item_id
                     AND work.assigning_exchange_id = admitted.exchange_id
                 JOIN session AS child ON child.id = work.session_id AND child.deleted = 0
                 WHERE admitted.kind = 'delegation' ORDER BY admitted.event_id",
            )?;
            let operations = statement
                .query_map([root], |row| Ok((row.get::<_, String>(0)?, row.get::<_, String>(1)?)))?
                .collect::<rusqlite::Result<Vec<_>>>()?;
            operations
                .into_iter()
                .map(|(parent, operation)| {
                    self.event_find_agent_task_operation(&parent, &operation)?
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
        ensure!(
            session::record::subagent_root(&self.connection, &agent.id)? == agent.session_id,
            "managed native identity has no matching session owner"
        );
        let changed = self.connection.execute(
            "UPDATE session SET provider_thread_id = COALESCE(?2, provider_thread_id),
                updated_at_ms = MAX(updated_at_ms, ?3)
             WHERE id = ?1 AND deleted = 0 AND session_type = 4",
            params![agent.id, agent.provider_thread_id, agent.updated_at_ms],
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
                        opened.occurred_at_ms, child.state,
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
                 JOIN exchange AS child ON child.id = opened.item_id AND child.assigning_exchange_id = opened.exchange_id
                 JOIN session_event AS opening ON opening.session_id = child.session_id
                       AND opening.exchange_id = child.id AND opening.kind = 'assignment_opened'
                 WHERE opened.session_id = ?1 AND opened.kind = 'delegation'
                       AND json_extract(opened.details, '$.operation_id') = ?2",
                params![session_id, operation_id],
                |row| Ok((
                    read_id(row, 0)?, row.get::<_, String>(1)?, row.get::<_, String>(2)?,
                    row.get(3)?, exchange::read_state(row, 4)?,
                    row.get::<_, i64>(5)?, row.get(6)?, row.get::<_, Option<String>>(7)?,
                )),
            ).optional()?;
            let Some((parent_exchange_id, details, stream, created_at_ms, state, ordinal, completed_at_ms, result)) = previous else {
                return Ok(None);
            };
            let opening: Opening<'_> = serde_json::from_str(&details)?;
            let report_state = super::report_state(
                &self.connection,
                ExchangeOwner { session_id, exchange_id: &parent_exchange_id },
                opening.child_exchange_id,
                opening.source,
            )?;
            let bytes = content::read_bytes(&self.connection, &stream, 0, usize::MAX)?;
            let result: Option<ResultEvidence> = result.as_deref().map(serde_json::from_str).transpose()?;
            let (error, cancelled_by) = result.map_or(
                (None, None),
                |result| (result.error, result.cancelled_by),
            );
            let final_response = if state == ExchangeState::Complete {
                self.child_report_response(opening.child_session_id, opening.child_exchange_id)?
            } else {
                None
            };
            Ok(Some(AgentTask {
                id: opening.child_exchange_id.to_owned(),
                session_id: session::record::subagent_root(&self.connection, session_id)?,
                agent_id: opening.child_session_id.to_owned(),
                operation_id: opening.operation_id.to_owned(),
                ordinal: u64::try_from(ordinal).context("managed assignment has an invalid ordinal")?,
                source: opening.source,
                parent_exchange_id,
                message: String::from_utf8(bytes.content)?,
                state,
                final_response,
                error,
                parent_reported: report_state == super::ReportState::Delivered
                    || report_state == super::ReportState::Retired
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
            let (state, opening, completed_at) = transaction
                .query_row(
                    "SELECT child.state, opened.details, finished.occurred_at_ms
                 FROM exchange AS child
                 JOIN session_event AS opened ON opened.session_id = ?1
                      AND opened.exchange_id = child.assigning_exchange_id
                      AND opened.item_id = CAST(child.id AS TEXT) AND opened.kind = 'delegation'
                      AND json_extract(opened.details, '$.operation_id') = ?5
                 JOIN session_event AS finished ON finished.event_id = (
                     SELECT event_id FROM session_event WHERE exchange_id = ?3
                     AND kind IN ('exchange_started', 'exchange_finalizing', 'exchange_closed')
                     ORDER BY event_id DESC LIMIT 1
                 ) AND finished.session_id = child.session_id AND finished.kind = 'exchange_closed'
                 WHERE child.assigning_exchange_id = ?2 AND child.id = ?3 AND child.session_id = ?4",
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
                            row.get::<_, i64>(2)?,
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
            if super::report_state(&transaction, parent, &expected.id, expected.source)?
                == super::ReportState::Delivered
                && agent.continuation == AgentContinuationPolicy::Ready
            {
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
        let (child_state, admitted): (ExchangeState, String) = transaction.query_row(
            "SELECT child.state, admitted.details FROM exchange AS child
             JOIN exchange AS parent ON parent.id = child.assigning_exchange_id
             JOIN session_event AS admitted ON admitted.session_id = parent.session_id
                 AND admitted.exchange_id = parent.id AND admitted.item_id = CAST(child.id AS TEXT)
                 AND admitted.kind = 'delegation'
             WHERE child.id = ?1 AND child.session_id = ?2 AND parent.id = ?3 AND parent.session_id = ?4",
            params![task.id, task.agent_id, parent.exchange_id, parent.session_id],
            |row| Ok((exchange::read_state(row, 0)?, row.get(1)?)),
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
        let report_state = super::report_state(&transaction, parent, &task.id, task.source)?;
        if report_state == super::ReportState::Retired && task.state == ExchangeState::Cancelled {
            stopped_child::settle(
                &transaction,
                parent.session_id,
                &task.id,
                completed_at,
                super::Settlement::Delivered,
            )?;
        } else if task.source == AgentSource::Model
            || (task.source == AgentSource::User && report_state == super::ReportState::NotRequired)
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
            matches!(child.parent, session::SessionParent::Subagent(_))
                && session::record::subagent_root(&transaction, &agent.id)? == agent.session_id,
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
                write_host_file_change(
                    &transaction,
                    &self.objects,
                    exchange,
                    change,
                    completed_at_ms,
                )?;
            }
            let outcome = crate::exchange::ExchangeOutcome::try_from(task.state)?;
            let evidence = serde_json::to_string(&ResultEvidence {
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
            if outstanding
                .turns
                .iter()
                .any(|turn| turn.owner().exchange_id == task.id)
            {
                ensure!(
                    outcome != crate::exchange::ExchangeOutcome::Complete,
                    "successful child result has an unsettled turn"
                );
                let cause = (outcome == crate::exchange::ExchangeOutcome::Cancelled)
                    .then_some(InterruptionCause::Stopped);
                exchange::stop::interrupt_unsettled_execution(
                    &transaction,
                    exchange,
                    completed_at_ms,
                    cause,
                )?;
                outstanding.tools.retain(|tool| {
                    let owner = tool.owner().turn;
                    !outstanding.turns.iter().any(|turn| {
                        let interrupted = turn.owner();
                        interrupted.exchange_id == task.id && interrupted.turn_id == owner.turn_id
                    })
                });
                outstanding
                    .turns
                    .retain(|turn| turn.owner().exchange_id != task.id);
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
            child_report::publish(
                &transaction,
                &forge_provider_api::ExchangeId::from(task.id.as_str()),
                completed_at_ms,
            )?;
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
    let root_active: bool = connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM session WHERE id = ?1 AND deleted = 0)",
        [root_session_id],
        |row| row.get(0),
    )?;
    if !root_active {
        return Ok(Vec::new());
    }
    let mut child = session::record::subagent_tree(connection, root_session_id)?;
    child.sort_unstable();
    Ok(child)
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
    recovery_packet::capture_deliveries(connection, child_session_id, &outstanding.deliveries, now_ms)?;
    outstanding.deliveries.clear();
    crate::question::recover_deliveries(connection, child_session_id, |id, payload| {
        recovery_packet::retain(connection, child_session_id, id, payload)
    })?;
    if outstanding.exchanges.is_empty() {
        return Ok(());
    }
    let mut assignment = connection.prepare_cached(
        "SELECT parent.session_id FROM exchange AS child
         JOIN exchange AS parent ON parent.id = child.assigning_exchange_id
         WHERE child.id = ?1 AND child.session_id = ?2",
    )?;

    // Publish each interrupted assignment with its report in the same recovery transaction.
    for work in &outstanding.exchanges {
        let parent_session_id: String = assignment
            .query_row(params![work.exchange_id, child_session_id], |row| {
                row.get(0)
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
        recovery_packet::capture_steering(connection, owner)?;
        ensure!(
            session::record::subagent_root(connection, &parent_session_id)? == root_session_id,
            "recovery assignment has a foreign parent"
        );
        let stopped =
            stopped_child::cancellation_pending(connection, &parent_session_id, &work.exchange_id)?;
        let (outcome, cause, evidence) = if stopped {
            (
                ExchangeOutcome::Cancelled,
                None,
                ResultEvidence {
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
        child_report::publish(
            connection,
            &forge_provider_api::ExchangeId::from(work.exchange_id.as_str()),
            now_ms,
        )?;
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
    let sql = format!("{MANAGED_AGENT_SELECT} AND child.id = ?2 AND selected.event_id <= ?3");
    let mut statement = connection.prepare_cached(&sql)?;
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
    let profile: String = row.get(2)?;
    let task_name: String = row.get(1)?;
    let task_path = format!("{}/{task_name}", forge_provider_api::forge::ROOT_AGENT_PATH);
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
        task_name,
        task_path,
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
    objects: &ObjectStore,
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
    let previous_artifact = if let Some(previous) = previous {
        let evidence: RetainedHostChange = serde_json::from_str(&previous)?;
        let mut recorded = evidence.load(connection, objects)?;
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
        Some(evidence.artifact_id)
    } else {
        None
    };
    let source = connection.query_row(
        "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms)
         SELECT requested.session_id, requested.exchange_id, requested.turn_id, ?4,
                'managed_host_file_changed', ?5
         FROM session_event AS requested JOIN exchange AS assigned
           ON assigned.id = requested.exchange_id AND assigned.assigning_exchange_id IS NOT NULL
         WHERE requested.session_id = ?1 AND requested.exchange_id = ?2
           AND requested.turn_id = ?3 AND requested.kind = 'turn_requested'
         RETURNING event_id",
        params![exchange.session_id, exchange.id, change.scope.turn_id.as_str(),
                change.call_id.as_str(), occurred_at_ms],
        |row| row.get(0),
    ).optional()?.context("managed file effect has no admitted child turn")?;
    let artifact = match previous_artifact {
        Some(id) => id,
        None => host_effect::record_notice(connection, objects, source, occurred_at_ms, change)?,
    };
    connection.execute(
        "UPDATE session_event SET details = ?2 WHERE event_id = ?1",
        params![
            source,
            serde_json::to_string(&RetainedHostChange::new(change, artifact))?
        ],
    )?;
    super::super::file_paths::record(connection, source, &change.changes)
}

#[cfg(test)]
mod tests;
