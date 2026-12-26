use crate::Result;
use crate::ensure;
use rusqlite::Connection;

use super::{artifact::record::ArtifactId, exchange::ExchangeKey};
use forge_checks::CheckState;
use forge_exchange::ExchangeState;

pub mod record;
pub mod runtime;

const INVOCATION: &str = "invocation";

/// Address one execution of a saved check under its owning exchange.
///
/// Writes require a caller-owned transaction. Roll back the enclosing operation
/// on error so the row, its artifacts, and any owed message commit together.
#[derive(Clone, Copy, Debug)]
pub struct CheckKey<'check> {
    pub exchange: ExchangeKey<'check>,
    pub check_id: &'check str,
}

impl CheckKey<'_> {
    /// Admit one check on its owning exchange with its original name and timestamp.
    pub fn admit(self, connection: &Connection, occurred_at_ms: i64, name: &str) -> Result<()> {
        self.require_transaction(connection)?;
        ensure!(!name.trim().is_empty(), "check definition name is empty");
        if let Some(current) = self.current(connection)? {
            ensure!(
                current.name == name,
                "conflicting admission evidence for check {}",
                self.check_id
            );
            return Ok(());
        }
        let state = self.exchange.state(connection)?;
        ensure!(
            matches!(state, ExchangeState::Queued | ExchangeState::Running),
            "exchange {} cannot admit a new check",
            self.exchange.exchange_id
        );
        record::admit(connection, self, occurred_at_ms, name)
    }

    /// Record a check's first accepted process start.
    pub fn start(self, connection: &Connection, occurred_at_ms: i64) -> Result<()> {
        self.require_transaction(connection)?;
        record::start(connection, self, occurred_at_ms)
    }

    /// Commit the terminal heading and the result reference with the owning check.
    pub(crate) fn finish(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        outcome: CheckState,
        exit_code: Option<i32>,
        heading: Option<&forge_exchange::checks::heading::CheckRunHeading>,
        artifact_id: ArtifactId,
    ) -> Result<()> {
        self.require_transaction(connection)?;
        record::finish(
            connection,
            self,
            outcome,
            exit_code,
            heading,
            &record::FinishedCheck {
                finished_at_ms: occurred_at_ms,
                artifact_id,
            },
        )
    }

    /// Read the execution owned by this exact session and exchange.
    pub fn current(self, connection: &Connection) -> Result<Option<record::SavedCheck>> {
        record::current(connection, self)
    }

    fn require_transaction(self, connection: &Connection) -> Result<()> {
        ensure!(
            !connection.is_autocommit(),
            "check writes require a transaction"
        );
        ensure!(
            !self.check_id.trim().is_empty(),
            "check execution identity is empty"
        );
        Ok(())
    }
}

#[cfg(test)]
mod tests;
