//! Read durable session facts independently of a live exchange or provider binding.

use super::SqliteStore;
use crate::error::Result;
use forge_harness_storage::{
    authored_prompt::PromptId,
    identity::{read_optional_id, row_id},
    pending_messages::PendingMessage,
    state_code::StateCode,
};
use forge_provider_api::CompactionState;

/// Compact lifecycle facts without loading the generated summary or provider payload.
#[derive(Debug)]
pub struct CompactionRecord {
    pub exchange_id: Option<String>,
    pub state: CompactionState,
    pub manual: bool,
    pub turn_restarted: bool,
    pub provider_explanation: Option<String>,
}

impl SqliteStore {
    /// List both standalone and exchange-owned compactions in display order.
    pub fn list_compaction(&self, session_id: &str) -> Result<Vec<CompactionRecord>> {
        let mut statement = self.connection.prepare_cached(
            "SELECT exchange_id, state, manual, turn_restarted, provider_explanation
             FROM compaction WHERE session_id = ?1 ORDER BY display_at_ms, id",
        )?;
        let records = statement.query_map([session_id], |row| {
            Ok(CompactionRecord {
                exchange_id: read_optional_id(row, 0)?,
                state: row.get::<_, StateCode<CompactionState>>(1)?.0,
                manual: row.get(2)?,
                turn_restarted: row.get(3)?,
                provider_explanation: row.get(4)?,
            })
        })?;
        Ok(records.collect::<rusqlite::Result<_>>()?)
    }

    /// The newest authored input may still be queued or awaiting a retry.
    pub fn latest_prompt_id(&self, session_id: &str) -> Result<Option<PromptId>> {
        let id: Option<i64> = self.connection.query_row(
            "SELECT MAX(id) FROM prompt WHERE session_id = ?1",
            [session_id],
            |row| row.get(0),
        )?;
        id.map(PromptId::new)
            .transpose()
            .map_err(crate::HarnessError::from)
    }

    /// Resolve the original authored input of this exchange, if it has one.
    pub fn opening_prompt_id(&self, exchange_id: &str) -> Result<Option<PromptId>> {
        let id: Option<i64> = self.connection.query_row(
            "SELECT opening_prompt_id FROM exchange WHERE id = ?1",
            [row_id(exchange_id)?],
            |row| row.get(0),
        )?;
        id.map(PromptId::new)
            .transpose()
            .map_err(crate::HarnessError::from)
    }

    /// Read the outstanding messages owed to this recipient in delivery order.
    pub fn pending_messages(
        &self,
        session_id: &str,
    ) -> Result<Vec<std::sync::Arc<PendingMessage>>> {
        Ok(super::writer::HistoryWriter::started(&self.data_root)
            .and_then(|writer| writer.pending(session_id))
            .map(|inbox| inbox.snapshot())
            .unwrap_or_default())
    }
}
