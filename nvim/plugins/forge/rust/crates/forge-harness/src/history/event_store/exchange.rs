#[cfg(test)]
use super::admission::row_id;
#[cfg(test)]
use super::state_code::StateCode;
#[cfg(test)]
use crate::error::Result;
#[cfg(test)]
use crate::session::ExchangeOutcome;
#[cfg(test)]
use crate::session::HistoryDisposition;
pub(in crate::history) use forge_history::exchange::*;
#[cfg(test)]
use rusqlite::{Connection, params};

mod adoption;
pub(in crate::history) mod host_effect;
pub(super) mod hydrate;
pub(super) mod read;
pub(in crate::history) mod report;
pub(super) mod resume;
mod rollback;
pub(super) mod runtime;
pub(super) mod stop;
mod task_start;
#[cfg(test)]
pub(super) mod wait;

#[cfg(test)]
pub(super) trait ExchangeFixture {
    /// Read the saved decision for a close that still owes its checkpoint.
    fn finalization_outcome(self, connection: &Connection) -> Result<Option<ExchangeOutcome>>;

    /// Read the addressed exchange's current history disposition.
    fn disposition(self, connection: &Connection) -> Result<HistoryDisposition>;
}

#[cfg(test)]
impl ExchangeFixture for ExchangeOwner<'_> {
    /// Read the saved decision for a close that still owes its checkpoint.
    fn finalization_outcome(self, connection: &Connection) -> Result<Option<ExchangeOutcome>> {
        let intent: Option<String> = connection.query_row(
            "SELECT close_intent_json FROM exchange WHERE session_id = ?1 AND id = ?2",
            params![self.session_id, row_id(self.exchange_id)?],
            |row| row.get(0),
        )?;
        let intent = intent
            .as_deref()
            .map(serde_json::from_str::<crate::history::ExchangeCloseIntent>)
            .transpose()?;
        Ok(intent.map(|intent| intent.outcome))
    }

    /// Read the addressed exchange's current history disposition.
    fn disposition(self, connection: &Connection) -> Result<HistoryDisposition> {
        Ok(connection.query_row(
            "SELECT history_disposition FROM exchange WHERE session_id = ?1 AND id = ?2",
            params![self.session_id, row_id(self.exchange_id)?],
            |row| Ok(row.get::<_, StateCode<HistoryDisposition>>(0)?.0),
        )?)
    }
}
