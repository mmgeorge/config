use crate::error::{Context, Result, ensure};
use crate::storage::event_store::session::SessionProjection as _;
use rusqlite::TransactionBehavior;

use crate::{
    agent::{Agent, AgentTask, ManagedSpawnHistory},
    exchange::{Exchange, ExchangeState},
    storage::{ResidentAssignmentParent, SqliteStore},
};

use super::super::exchange::{ExchangeOwner, host_effect};
use super::{Admission, Assignment, entity, session};
use forge_harness_storage::delegation::{
    inbox,
    runtime::{self, ParentAdmission},
};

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
        self.admit_managed_assignment(
            agent,
            task,
            parent,
            history,
            ParentAdmission::CompleteManual,
        )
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

        let parent_exchange_id =
            runtime::admit_parent(&transaction, parent, task, parent_admission)?;
        let assignment = Assignment {
            parent: ExchangeOwner {
                session_id: &parent.session_id,
                exchange_id: &parent_exchange_id,
            },
            ..staged_assignment
        };

        let selection_json = runtime::selection_json(task, history, agent.selection.as_ref())?;
        let parent_turn_id = parent
            .turn
            .last()
            .filter(|turn| turn.state() == crate::turn::TurnState::Running)
            .map(|turn| turn.provider().scope.turn_id.as_str());
        let Admission::Inserted { child_exchange_id } = assignment
            .admit::<crate::task::Task, session::SessionSettings>(
                &transaction,
                task.created_at_ms,
                task.ordinal,
                parent_turn_id,
                selection_json.as_deref(),
            )?
        else {
            crate::error::bail!("child assignment changed during admission");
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
        forge_harness_storage::delegation::pending_managed_handoff(&self.connection, child_id)
            .map_err(crate::HarnessError::from)
    }
    /// Read the model controls captured for the exact follow-up at its admission.
    pub fn managed_assignment_selection(
        &self,
        child_id: &str,
        exchange_id: &str,
    ) -> Result<Option<crate::agent::AgentSelection>> {
        forge_harness_storage::delegation::managed_assignment_selection(
            &self.connection,
            child_id,
            exchange_id,
        )
        .map_err(crate::HarnessError::from)
    }
    /// Read captured managed agents and their inboxes for one root in a single snapshot.
    pub(in crate::storage) fn event_list_agents(&self, root: &str) -> Result<Vec<Agent>> {
        self.read_snapshot(|| {
            let mut agents =
                runtime::managed_agent_headers(&self.connection, root, |root, row| {
                    read_managed_agent_header(root, row).map_err(Into::into)
                })?;
            for agent in &mut agents {
                agent.inbox = inbox::inbox(&self.connection, &agent.id)?;
            }
            Ok(agents)
        })
    }

    /// Read assignments in parent admission order for coordinator restoration.
    pub(in crate::storage) fn event_list_agent_tasks(&self, root: &str) -> Result<Vec<AgentTask>> {
        self.read_snapshot(|| {
            let operations = runtime::operations(&self.connection, root)?;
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
        let changed = runtime::write_identity(
            &self.connection,
            &agent.id,
            agent.provider_thread_id.as_deref(),
            agent.updated_at_ms,
        )?;
        ensure!(
            changed,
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
            runtime::task_operation(&self.connection, session_id, operation_id)
                .map_err(crate::HarnessError::from)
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
                    &agent.id,
                    &agent.task_path,
                    task,
                    exchange.finalization_error.as_deref(),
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

            let changed = runtime::write_identity(
                &transaction,
                &agent.id,
                agent.provider_thread_id.as_deref(),
                agent.updated_at_ms,
            )?;
            ensure!(changed, "child completion has no matching session owner");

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
            let transaction = self
                .connection
                .transaction_with_behavior(TransactionBehavior::Immediate)?;

            runtime::clear_cleanup(
                &transaction,
                &agent.id,
                agent.updated_at_ms,
                task,
                completed_at_ms,
            )?;
            transaction.commit()?;
            writer.publish_commit();
            Ok(())
        })?
    }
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
