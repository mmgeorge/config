//! Store managed inbox text once under its original agent and operation identity.

use std::sync::Arc;

use crate::error::Result;

use crate::agent::{Agent, AgentMessage, MessageOutcome};

use super::SqliteStore;

impl SqliteStore {
    /// Commit the exact informational input and its delivery outcome before publication.
    pub(crate) fn append_agent_message(
        &mut self,
        session_id: &str,
        agent_id: &str,
        id: String,
        message: Arc<String>,
        task_id: Option<String>,
        created_at_ms: i64,
    ) -> Result<(AgentMessage, bool)> {
        self.event_append_agent_message(session_id, agent_id, id, message, task_id, created_at_ms)
    }

    /// Start the original child exchange while its provider input is being admitted.
    pub(crate) fn start_managed_task(&mut self, agent: &Agent, task_id: &str) -> Result<()> {
        self.event_start_managed_task(agent, task_id)
    }

    /// Commit the result of a live attempt before reporting it to the sender.
    pub(crate) fn settle_managed_message(
        &mut self,
        agent_id: &str,
        message: &AgentMessage,
        outcome: MessageOutcome,
    ) -> Result<()> {
        self.event_settle_managed_message(agent_id, message, outcome)
    }
}
