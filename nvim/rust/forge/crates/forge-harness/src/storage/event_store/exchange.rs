#[cfg(test)]
use super::admission::row_id;
#[cfg(test)]
use super::admission::{self, ExchangeAdmission};
#[cfg(test)]
use super::state_code::StateCode;
#[cfg(test)]
use crate::exchange::ExchangeOutcome;
#[cfg(test)]
use crate::exchange::{ExchangeState, HistoryDisposition};
#[cfg(test)]
use anyhow::{Result, ensure};
pub(in crate::storage) use forge_harness_storage::exchange::*;
#[cfg(test)]
use rusqlite::{Connection, params};

mod adoption;
pub(in crate::storage) mod host_effect;
pub(super) mod hydrate;
pub(super) mod read;
pub(in crate::storage) mod report;
pub(super) mod resume;
mod rollback;
pub(super) mod runtime;
pub(super) mod stop;
mod task_start;
pub(super) mod wait;

#[cfg(test)]
pub(super) trait ExchangeFixture {
    /// Insert a queued or running exchange and record its opening in the caller's transaction.
    fn open(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        state: ExchangeState,
    ) -> Result<i64>;

    /// Admit an exchange and its optional first prompt at the same history position.
    ///
    /// A named prompt must already belong to this session. Roll back the transaction
    /// if any part of its admission fails.
    fn open_with_prompt(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        opening: &Opening,
        text: Option<&str>,
    ) -> Result<i64>;

    /// Read the saved decision for a close that still owes its checkpoint.
    fn finalization_outcome(self, connection: &Connection) -> Result<Option<ExchangeOutcome>>;

    /// Read the addressed exchange's current history disposition.
    fn disposition(self, connection: &Connection) -> Result<HistoryDisposition>;
}

#[cfg(test)]
impl ExchangeFixture for ExchangeOwner<'_> {
    /// Insert a queued or running exchange and record its opening in the caller's transaction.
    fn open(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        state: ExchangeState,
    ) -> Result<i64> {
        self.open_with_prompt(
            connection,
            occurred_at_ms,
            &Opening {
                ordinal: next_opening_ordinal(connection, self.session_id)?,
                state,
                prompt_id: None,
                approval_mode: None,
                access_label: None,
                input: OpeningInput::UserText,
            },
            None,
        )
    }

    /// Admit an exchange and its optional first prompt at the same history position.
    ///
    /// A named prompt must already belong to this session. Roll back the transaction
    /// if any part of its admission fails.
    fn open_with_prompt(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        opening: &Opening,
        text: Option<&str>,
    ) -> Result<i64> {
        let allocated = admission::allocate_exchange(
            connection,
            ExchangeAdmission {
                session_id: self.session_id,
                opened_at_ms: occurred_at_ms,
                opening,
                text,
                input_id: None,
                question_id: None,
                assigning_exchange_id: None,
            },
        )?;
        ensure!(
            allocated.as_str() == self.exchange_id,
            "allocated exchange {allocated} did not match expected {}",
            self.exchange_id
        );
        row_id(allocated.as_str())
    }

    /// Read the saved decision for a close that still owes its checkpoint.
    fn finalization_outcome(self, connection: &Connection) -> Result<Option<ExchangeOutcome>> {
        let intent: Option<String> = connection.query_row(
            "SELECT close_intent_json FROM exchange WHERE session_id = ?1 AND id = ?2",
            params![self.session_id, row_id(self.exchange_id)?],
            |row| row.get(0),
        )?;
        let intent = intent
            .as_deref()
            .map(serde_json::from_str::<crate::storage::ExchangeCloseIntent>)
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

#[cfg(test)]
mod tests {
    use super::*;
    use crate::storage::ExchangeCloseIntent;
    use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

    #[test]
    fn close_preserves_the_original_owner_and_committed_outcome() -> Result<()> {
        let mut connection = Connection::open_in_memory()?;
        connection.pragma_update(None, "foreign_keys", true)?;
        connection.execute_batch(crate::storage::test::SCHEMA)?;
        connection.execute_batch(
            "INSERT INTO session (id, workspace_path, name, session_type, provider, settings, deleted, created_at_ms, updated_at_ms)
             VALUES ('source', '/workspace', 'Source', 0, 'codex', '{}', 0, 1, 1),
                    ('other', '/workspace', 'Other', 0, 'codex', '{}', 0, 1, 1);",
        )?;
        let owner = ExchangeOwner {
            session_id: "source",
            exchange_id: "1",
        };
        let other = ExchangeOwner {
            session_id: "other",
            exchange_id: "1",
        };
        let transaction = connection.transaction()?;
        owner.open_with_prompt(
            &transaction,
            1,
            &Opening {
                ordinal: 1,
                state: ExchangeState::Running,
                prompt_id: None,
                approval_mode: None,
                access_label: None,
                input: OpeningInput::UserText,
            },
            Some("Preserve the result"),
        )?;
        transaction.commit()?;

        connection.authorizer(Some(|context: AuthContext<'_>| match context.action {
            AuthAction::Select => Authorization::Deny,
            _ => Authorization::Allow,
        }))?;
        let transaction = connection.transaction()?;
        let intended = ExchangeCloseIntent {
            outcome: ExchangeOutcome::Failed,
            occurred_at_ms: 5,
        };
        let interrupted = ExchangeCloseIntent {
            outcome: ExchangeOutcome::Interrupted,
            occurred_at_ms: 6,
        };
        assert!(runtime::write_close_intent(&transaction, other, &intended).is_err());
        runtime::write_close_intent(&transaction, owner, &intended)?;
        assert!(runtime::write_close_intent(&transaction, owner, &interrupted).is_err());
        runtime::write_close(&transaction, owner, &intended, None)?;
        assert!(runtime::write_close(&transaction, owner, &interrupted, None).is_err());
        transaction.commit()?;
        connection.authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
        assert_eq!(owner.state(&connection)?, ExchangeState::Failed);
        Ok(())
    }
}
