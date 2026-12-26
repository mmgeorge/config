//! Load saved child destinations and activity.

use crate::error::Result;
use forge_exchange::agent::ChildHistoryKey;
use forge_history::timeline::children::{self, AgentDestination, SavedChild};
use forge_provider_api::ExchangeId;

impl super::HistoryStore {
    /// List the saved child destinations visible to this session.
    pub(crate) fn child_destinations(&self, session: &str) -> Result<Vec<AgentDestination>> {
        Ok(children::destinations(&self.connection, session)?)
    }

    /// Load one visible child's rows from a read snapshot.
    pub(crate) fn load_child(
        &self,
        viewer: &str,
        key: &ChildHistoryKey,
        exchange: &ExchangeId,
    ) -> Result<SavedChild> {
        Ok(children::load(
            &self.connection,
            viewer,
            &key.0,
            exchange.as_str(),
        )?)
    }
}
