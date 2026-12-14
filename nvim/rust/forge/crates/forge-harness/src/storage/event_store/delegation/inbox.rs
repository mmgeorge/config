//! Commit managed sends and attach a child's remaining inputs.

use std::sync::Arc;

use crate::{
    agent::{Agent, AgentMessage, MessageOutcome},
    storage::SqliteStore,
};
use crate::error::Result;
use forge_harness_storage::delegation::inbox;

impl SqliteStore {
    /// Commit the original acknowledgement and owed input in one transaction.
    pub(in crate::storage) fn event_append_agent_message(
        &mut self,
        root: &str,
        child: &str,
        id: String,
        text: Arc<String>,
        task_id: Option<String>,
        now_ms: i64,
    ) -> Result<(AgentMessage, bool)> {
        let writer = self.connection.writer(&self.data_root)?.clone();
        writer.exclusive(|_| -> Result<(AgentMessage, bool)> {
            let (record, pending) = inbox::append::<
                crate::task::Task,
                super::session::SessionSettings,
            >(
                &mut self.connection, root, child, id, text, task_id, now_ms
            )?;
            let inserted = pending.is_some();
            if let Some(pending) = pending {
                writer.publish_pending(pending);
            }
            Ok((record, inserted))
        })?
    }

    /// Start only the child owned by the admitted assignment.
    pub(in crate::storage) fn event_start_managed_task(
        &mut self,
        agent: &Agent,
        task_id: &str,
    ) -> Result<()> {
        inbox::start(&mut self.connection, &agent.id, task_id).map_err(crate::HarnessError::from)
    }

    /// Save live evidence alongside admission and retire only an acknowledged input.
    pub(in crate::storage) fn event_settle_managed_message(
        &mut self,
        child: &str,
        message: &AgentMessage,
        outcome: MessageOutcome,
    ) -> Result<()> {
        let writer = self.connection.writer(&self.data_root)?.clone();
        writer.exclusive(|_| -> Result<()> {
            if let Some(id) = inbox::settle(&mut self.connection, child, message, outcome)? {
                writer.publish_pending_removed(child, &id);
            }
            Ok(())
        })?
    }
}
