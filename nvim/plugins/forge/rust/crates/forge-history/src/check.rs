use crate::Result;
use crate::ensure;
use rusqlite::{Connection, OptionalExtension, params};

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

    /// Load a saved exchange check of any live session by identity, for a handoff that cites it.
    ///
    /// `None` means no undeleted session owns the run, or, with `workspace`, none in that
    /// workspace. The caller holds the read snapshot.
    pub fn saved_by_id(
        connection: &Connection,
        objects: &crate::objects::ObjectStore,
        run_id: &str,
        workspace: Option<&str>,
    ) -> Result<Option<forge_exchange::checks::CheckRun>> {
        let run_ids: Option<(String, String)> = connection
            .prepare_cached(
                "SELECT CAST(run.exchange_id AS TEXT), exchange.session_id FROM \"check\" AS run
                 JOIN exchange ON exchange.id = run.exchange_id
                 JOIN session ON session.id = exchange.session_id
                 WHERE run.id = ?1 AND session.deleted = 0
                   AND (?2 IS NULL OR session.workspace_path = ?2)",
            )?
            .query_row(params![run_id, workspace], |row| {
                Ok((row.get(0)?, row.get(1)?))
            })
            .optional()?;
        let Some((exchange_id, session_id)) = run_ids else {
            return Ok(None);
        };
        let key = CheckKey {
            exchange: ExchangeKey {
                session_id: &session_id,
                exchange_id: &exchange_id,
            },
            check_id: run_id,
        };
        runtime::retained_run(connection, objects, key).map(Some)
    }
}

#[cfg(test)]
mod tests;
