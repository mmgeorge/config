use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};

use crate::{
    agent::{Agent, AgentSource, AgentTask, ManagedSpawnHistory},
    exchange::{Exchange, ExchangeState},
    storage::{ResidentAssignmentParent, SqliteStore},
};

use super::super::admission::{ExchangeAdmission, allocate_exchange, read_id};
use super::super::exchange::{self, ExchangeOwner, host_effect};
use super::{Admission, Assignment, content, entity, inbox, session};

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
     SELECT child.id, child.name, child.provider_thread_id, child.created_at_ms,
            child.updated_at_ms, child.provider, subagent.*
     FROM member JOIN session AS child ON child.id = member.id
     JOIN subagent ON subagent.session_id = child.id
     WHERE child.id <> ?1 AND child.deleted = 0";

impl SqliteStore {
    /// Persist a physical effect under the admitted child invocation and its assigning exchange.
    pub(crate) fn save_managed_host_file_change(
        &mut self,
        exchange: &Exchange,
        edit: crate::exchange::HostFileChangeEdit,
        occurred_at_ms: i64,
    ) -> Result<()> {
        let writer = self.connection.writer(&self.data_root)?.clone();
        writer.exclusive(|_| {
            if let Some(failure) = self.history_write_failure(&exchange.session_id) {
                return Err(failure.into());
            }
            let transaction = self
                .connection
                .transaction_with_behavior(TransactionBehavior::Immediate)?;
            host_effect::record(&transaction, &self.objects, exchange, edit, occurred_at_ms)?;
            transaction.commit()?;
            writer.publish_commit();
            Ok(())
        })?
    }

    /// Commit managed identity, assignment, and child exchange before coordinator dispatch.
    pub(in crate::storage) fn event_admit_agent_task(
        &mut self,
        agent: &Agent,
        task: &AgentTask,
        parent: &Exchange,
        history: Option<&ManagedSpawnHistory>,
    ) -> Result<AgentTask> {
        self.admit_managed_assignment(agent, task, parent, history, ParentAdmission::Retain)
    }

    /// Commit the completed host admission together with its independent manual assignment.
    pub(crate) fn admit_manual_agent_task(
        &mut self,
        agent: &Agent,
        task: &AgentTask,
        parent: &Exchange,
        history: Option<&ManagedSpawnHistory>,
    ) -> Result<AgentTask> {
        self.verify_agent_admission(agent, task, parent)?;
        self.admit_managed_assignment(agent, task, parent, history, ParentAdmission::CompleteManual)
    }

    fn admit_managed_assignment(
        &mut self,
        agent: &Agent,
        task: &AgentTask,
        parent: &Exchange,
        history: Option<&ManagedSpawnHistory>,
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
                            .is_some_and(|captured| captured.selection.profile == agent.definition),
                    "managed child identity belongs to different work"
                );
                ensure!(
                    existing.provider == child.provider,
                    "managed child provider changed"
                );
            }
            None => {
                ensure!(task.ordinal == 1, "follow-up has no admitted child");
                session::create(&transaction, &child)?;
                let selection = agent
                    .selection
                    .as_ref()
                    .context("managed selection is unavailable")?;
                session::record::create_subagent(
                    &transaction,
                    &child,
                    &session::record::SubagentSelection {
                        nickname: agent.nickname.clone(),
                        source: agent.source,
                        selection: selection.clone(),
                    },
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
                    text: Some(&parent.prompt),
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
        // The first assignment owns the immutable handoff. Later manual rows own model controls.
        ensure!(task.ordinal == 1 || history.is_none(), "a follow-up cannot replace child history");
        let selection_json = if task.ordinal == 1 {
            history.map(serde_json::to_string).transpose()?
        } else if task.source == AgentSource::User {
            agent.selection.as_ref().map(serde_json::to_string).transpose()?
        } else {
            None
        };
        let parent_turn_id = parent
            .turn
            .last()
            .filter(|turn| turn.state() == crate::turn::TurnState::Running)
            .map(|turn| turn.provider().scope.turn_id.as_str());
        let Admission::Inserted { child_exchange_id } = assignment.admit(
            &transaction,
            task.created_at_ms,
            task.ordinal,
            parent_turn_id,
            selection_json.as_deref(),
        )?
        else {
            anyhow::bail!("child assignment changed during admission");
        };
        let mut admitted = task.clone();
        admitted.id = child_exchange_id;
        admitted.parent_exchange_id = parent_exchange_id.clone();
        if matches!(parent_admission, ParentAdmission::CompleteManual) {
            let mut admission = Exchange::agent_admission(
                &parent.session_id,
                parent.ordinal,
                parent.prompt.clone(),
                parent.created_at_ms,
            );
            admission.id.clone_from(&parent_exchange_id);
            admission
                .opening_access_label
                .clone_from(&parent.opening_access_label);
            admission.approval_mode = parent.approval_mode;
            admission.append_agent_task(&admitted)?;
            admission.finish(
                crate::exchange::ExchangeOutcome::Complete,
                task.created_at_ms,
            )?;
            Self::write_event_exchange_close(&transaction, &admission)?;
        }
        transaction.commit()?;
        match parent_admission {
            ParentAdmission::Retain => {
                self.publish_admission_exchange(&parent.session_id, &parent_exchange_id, None)?;
            }
            ParentAdmission::CompleteManual => self.publish_checkpoint_exchange(parent)?,
        }
        Ok(admitted)
    }

    /// Load the original child record only until a native start or successful completion.
    pub(crate) fn pending_managed_handoff(
        &self,
        child_id: &str,
    ) -> Result<Option<forge_provider_api::forge::Handoff>> {
        use super::super::{state_code::StateCode, turn::record::Lifecycle};
        let record = self.connection.query_row(
            "SELECT assignment_selection_json FROM exchange
             WHERE session_id = ?1 AND assignment_ordinal = 1
               AND assignment_selection_json IS NOT NULL
               AND NOT EXISTS (
                 SELECT 1 FROM exchange AS work JOIN turn ON turn.exchange_id = work.id
                 WHERE work.session_id = ?1 AND work.assignment_operation_id IS NOT NULL
                   AND (turn.started_at_ms IS NOT NULL
                     OR (turn.native_completed_at_ms IS NOT NULL AND turn.state = ?2))
               )",
            params![child_id, StateCode(Lifecycle::Completed)],
            |row| row.get::<_, String>(0),
        ).optional()?;
        record.map(|json| {
            serde_json::from_str::<ManagedSpawnHistory>(&json)
                .map(|record| record.handoff)
                .context("decode the saved child handoff")
        }).transpose()
    }

    /// Read the model controls captured for the exact follow-up at its admission.
    pub(crate) fn managed_assignment_selection(
        &self,
        child_id: &str,
        exchange_id: &str,
    ) -> Result<Option<crate::agent::AgentSelection>> {
        let details = self
            .connection
            .query_row(
                "SELECT assignment_selection_json FROM exchange
             WHERE session_id = ?1 AND id = ?2 AND assignment_operation_id IS NOT NULL
               AND assignment_ordinal > 1",
                params![child_id, exchange_id],
                |row| row.get::<_, Option<String>>(0),
            )
            .optional()?
            .flatten();
        details
            .as_deref()
            .map(serde_json::from_str)
            .transpose()
            .map_err(Into::into)
    }

    /// Read captured managed agents and their inboxes for one root in a single snapshot.
    pub(in crate::storage) fn event_list_agents(&self, root: &str) -> Result<Vec<Agent>> {
        self.read_snapshot(|| {
            let mut agents = managed_agent_headers(&self.connection, root)?;
            for agent in &mut agents {
                agent.inbox = inbox::inbox(&self.connection, &agent.id)?;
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
                 SELECT work.assigning_session_id, work.assignment_operation_id
                 FROM member JOIN exchange AS work ON work.assigning_session_id = member.id
                 JOIN session AS child ON child.id = work.session_id AND child.deleted = 0
                 WHERE work.assignment_operation_id IS NOT NULL ORDER BY work.opened_at_ms, work.id",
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
        self.write_agent_identity(agent)
    }

    /// Update the native identity for a child whose runtime lease is held here.
    pub(crate) fn save_owned_agent_identity(
        &mut self,
        agent: &Agent,
        client_id: &str,
    ) -> Result<()> {
        self.session_owner(&agent.id, client_id)?;
        self.write_agent_identity(agent)
    }

    fn write_agent_identity(&self, agent: &Agent) -> Result<()> {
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
                "SELECT exchange.id, session_id, assigning_exchange_id, opening_stream_id, opened_at_ms,
                        state, assignment_ordinal, closed_at_ms, assignment_error, assignment_source,
                        assignment_cancelled_by, (closed_at_ms IS NOT NULL AND pending.id IS NULL)
                 FROM exchange LEFT JOIN pending_messages AS pending
                     ON pending.recipient_session_id = exchange.assigning_session_id
                     AND pending.id = 'child-report:' || CAST(exchange.id AS TEXT)
                 WHERE assigning_session_id = ?1 AND assignment_operation_id = ?2",
                params![session_id, operation_id],
                |row| Ok((
                    read_id(row, 0)?, row.get::<_, String>(1)?, read_id(row, 2)?,
                    row.get::<_, String>(3)?, row.get(4)?, exchange::read_state(row, 5)?,
                    row.get(6)?, row.get(7)?, row.get(8)?, row.get::<_, String>(9)?,
                    row.get::<_, Option<String>>(10)?, row.get(11)?,
                )),
            ).optional()?;
            let Some((id, agent_id, parent_exchange_id, stream, created_at_ms, state, ordinal,
                completed_at_ms, error, source, cancelled_by, parent_reported)) = previous else {
                return Ok(None);
            };
            let bytes = content::read_bytes(&self.connection, &stream, 0, usize::MAX)?;
            let final_response = if state == ExchangeState::Complete {
                entity::response(&self.connection, ExchangeOwner {
                    session_id: &agent_id,
                    exchange_id: &id,
                })?
            } else {
                None
            };
            Ok(Some(AgentTask {
                id,
                session_id: session::record::subagent_root(&self.connection, session_id)?,
                agent_id,
                operation_id: operation_id.to_owned(),
                ordinal,
                source: entity::decode_source(&source)?,
                parent_exchange_id,
                message: String::from_utf8(bytes.content)?,
                state,
                final_response,
                error,
                parent_reported,
                cancelled_by: cancelled_by.as_deref().map(entity::decode_source).transpose()?,
                created_at_ms,
                last_activity_at_ms: None,
                completed_at_ms,
            }))
        })
    }

    /// Commit terminal child rows and their prepared reports together.
    pub(in crate::storage) fn event_close_managed_tasks(
        &mut self,
        agent: &Agent,
        outcomes: &[(&AgentTask, &Exchange)],
        file_changes: &[crate::exchange::HostFileChangeEdit],
        parents: &std::collections::HashMap<String, ResidentAssignmentParent>,
    ) -> Result<()> {
        let writer = self.connection.writer(&self.data_root)?.clone();
        writer.exclusive(|_| -> Result<()> {
            let transaction = self
                .connection
                .transaction_with_behavior(TransactionBehavior::Immediate)?;

            // Settle each addressed assignment before publishing its result.
            let mut reports = Vec::new();
            for (index, (task, exchange)) in outcomes.iter().enumerate() {
                let parent = parents.get(&task.parent_exchange_id);
                let owner = ExchangeOwner {
                    session_id: &agent.id,
                    exchange_id: &task.id,
                };
                let entity::AssignmentClose::Prepared(report) = entity::prepare_assignment_close(
                    &transaction,
                    owner,
                    agent,
                    task,
                    parent.map(|parent| parent.stopped),
                )?
                else {
                    continue;
                };
                let completed_at_ms = task.completed_at_ms.context("child result is unsettled")?;
                if index == 0 {
                    for &edit in file_changes {
                        host_effect::write(
                            &transaction,
                            &self.objects,
                            exchange,
                            edit,
                            completed_at_ms,
                        )?;
                    }
                }
                if task.state != ExchangeState::Complete {
                    entity::settle_unfinished(&transaction, owner, exchange, completed_at_ms)?;
                }
                Self::write_event_exchange_close(&transaction, exchange)?;
                reports.extend(report);
            }
            let changed = transaction.execute(
                "UPDATE session SET provider_thread_id = COALESCE(?2, provider_thread_id),
                                updated_at_ms = MAX(updated_at_ms, ?3)
             WHERE id = ?1 AND deleted = 0 AND session_type = 4",
                params![agent.id, agent.provider_thread_id, agent.updated_at_ms],
            )?;
            ensure!(
                changed == 1,
                "child completion has no matching session owner"
            );

            // Publish the queued reports only after their sources commit.
            transaction.commit()?;
            for report in reports {
                writer.publish_pending(report);
            }
            Ok(())
        })?
    }

    /// Clear cleanup diagnostics for a collected child while keeping its original result.
    pub(crate) fn clear_managed_cleanup(&mut self, agent: &Agent, task: &AgentTask) -> Result<()> {
        ensure!(
            agent.id == task.agent_id,
            "child cleanup changed its original owner"
        );
        let completed_at_ms = task
            .completed_at_ms
            .context("cleanup requires a settled assignment")?;
        let writer = self.connection.writer(&self.data_root)?.clone();
        writer.exclusive(|_| -> Result<()> {
            let transaction = self.connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
            let changed = transaction.execute(
                "UPDATE exchange SET close_diagnostic = NULL
                 WHERE id = ?1 AND session_id = ?2 AND assignment_operation_id = ?3 AND closed_at_ms = ?4",
                params![super::super::admission::row_id(&task.id)?, agent.id, task.operation_id, completed_at_ms],
            )?;
            ensure!(changed == 1, "child cleanup has no matching closed assignment");
            transaction.execute(
                "UPDATE session SET updated_at_ms = MAX(updated_at_ms, ?2) WHERE id = ?1 AND deleted = 0",
                params![agent.id, agent.updated_at_ms],
            )?;
            transaction.commit()?;
            writer.publish_commit();
            Ok(())
        })?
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

fn managed_agent_headers(connection: &Connection, root: &str) -> Result<Vec<Agent>> {
    let sql = format!("{MANAGED_AGENT_SELECT} ORDER BY child.created_at_ms, child.id");
    let mut statement = connection.prepare_cached(&sql)?;
    let mut rows = statement.query([root])?;
    let mut agents = Vec::new();
    while let Some(row) = rows.next()? {
        agents.push(read_managed_agent_header(root, row)?);
    }
    Ok(agents)
}

fn read_managed_agent_header(root: &str, row: &rusqlite::Row<'_>) -> Result<Agent> {
    let captured = session::record::decode_subagent(row)?;
    let task_name: String = row.get("name")?;
    let task_path = format!("{}/{task_name}", forge_provider_api::forge::ROOT_AGENT_PATH);
    let provider_thread_id: Option<String> = row.get("provider_thread_id")?;
    Ok(Agent {
        id: row.get("id")?,
        session_id: root.to_owned(),
        state: if provider_thread_id.is_some() {
            crate::agent::AgentState::Ready
        } else {
            crate::agent::AgentState::Starting
        },
        provider_thread_id,
        definition: captured.selection.profile.clone(),
        nickname: captured.nickname,
        task_name,
        task_path,
        source: captured.source,
        selection: Some(captured.selection),
        inbox: Vec::new(),
        created_at_ms: row.get("created_at_ms")?,
        updated_at_ms: row.get("updated_at_ms")?,
    })
}

#[cfg(test)]
mod tests;
