//! Read historical assignments without recreating execution or pending work.
use crate::agent::{Agent, AgentTask};
use crate::error::{Context, Result};
use crate::storage::SqliteStore;
use super::session;
use forge_harness_storage::delegation::{inbox, runtime};

impl SqliteStore {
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

    /// Read historical assignments in admission order.
    pub(in crate::storage) fn event_list_agent_tasks(&self, root: &str) -> Result<Vec<AgentTask>> {
        self.read_snapshot(|| {
            let operations = runtime::operations(&self.connection, root)?;
            operations
                .into_iter()
                .map(|(parent, operation)| {
                    self.event_find_agent_task_operation(&parent, &operation)?
                        .context("saved assignment disappeared during inspection")
                })
                .collect()
        })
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
