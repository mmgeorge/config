use crate::Result;
use crate::ensure;
use rusqlite::Connection;
use serde::{Deserialize, Serialize};

use super::{artifact::record::ArtifactId, exchange::ExchangeKey};
use crate::state_code::{StoredState, UnknownStateCodeError};
use forge_checks::CheckState;
use forge_exchange::ExchangeState;

pub mod history;
pub mod record;
pub mod runtime;
pub use runtime::visit_record_artifacts;

const INVOCATION: &str = "invocation";
const FINDING: &str = "finding";

/// Address one execution of a saved check under its owning exchange.
///
/// Writes require a caller-owned transaction. Roll back the enclosing operation
/// on error so the row, its artifacts, and any owed message commit together.
#[derive(Clone, Copy, Debug)]
pub struct CheckKey<'check> {
    pub exchange: ExchangeKey<'check>,
    pub check_id: &'check str,
}

/// Track command state and the separate collection phase after process exit.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub enum CheckRunState {
    Command(CheckState),
    Collecting,
}

impl CheckKey<'_> {
    /// Admit one check on its owning exchange with its original name and timestamp.
    pub fn admit(self, connection: &Connection, occurred_at_ms: i64, name: &str) -> Result<()> {
        self.admit_with_policy(connection, occurred_at_ms, name, false)
    }

    fn admit_with_policy(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        name: &str,
        automatic: bool,
    ) -> Result<()> {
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
            matches!(state, ExchangeState::Queued | ExchangeState::Running)
                || automatic
                    && matches!(state, ExchangeState::Finalizing | ExchangeState::Complete),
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

    /// Record the process exit while the result still needs collection.
    pub fn collect(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        exit_code: Option<i32>,
    ) -> Result<()> {
        self.require_transaction(connection)?;
        record::collect(connection, self, occurred_at_ms, exit_code)
    }

    /// Commit terminal facts and the result reference with the owning check.
    pub fn finish(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        outcome: CheckState,
        exit_code: Option<i32>,
        facts: Option<&forge_exchange::checks::facts::CheckRunFacts>,
        artifact_id: ArtifactId,
    ) -> Result<()> {
        self.require_transaction(connection)?;
        record::finish(
            connection,
            self,
            outcome,
            exit_code,
            facts,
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

impl StoredState for CheckRunState {
    fn storage_code(self) -> i64 {
        match self {
            Self::Command(state) => state.storage_code(),
            Self::Collecting => 11,
        }
    }

    fn decode_storage_code(code: i64) -> Result<Self, UnknownStateCodeError> {
        if code == 11 {
            return Ok(Self::Collecting);
        }
        CheckState::decode_storage_code(code)
            .map(Self::Command)
            .map_err(|_| UnknownStateCodeError::new("CheckRunState", code))
    }
}

#[cfg(test)]
mod tests;
