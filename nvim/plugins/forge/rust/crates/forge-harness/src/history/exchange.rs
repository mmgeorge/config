#[cfg(test)]
use forge_history::identity::row_id;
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

pub(in crate::history) mod file_changes;
pub(super) mod read;
pub(in crate::history) mod report;
pub(super) mod resume;
pub(super) mod writes;
pub(super) mod stop;

#[cfg(test)]
pub(super) trait ExchangeFixture {
    /// Read the saved decision for a close that still owes its checkpoint.
    fn finalization_outcome(self, connection: &Connection) -> Result<Option<ExchangeOutcome>>;

    /// Read the addressed exchange's current history disposition.
    fn disposition(self, connection: &Connection) -> Result<HistoryDisposition>;
}

#[cfg(test)]
impl ExchangeFixture for ExchangeKey<'_> {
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
