use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};
use serde::{Deserialize, Serialize};

use super::{
    admission::row_id,
    state_code::{OpeningKind, StateCode},
};
use crate::{
    exchange::{ExchangeState, HistoryDisposition},
    session::ApprovalMode,
};

#[cfg(test)]
use super::admission::{self, ExchangeAdmission};
#[cfg(test)]
use crate::exchange::ExchangeOutcome;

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

/// Address an exchange owned by this exact session.
///
/// Lifecycle writes require an active transaction or savepoint. Roll back the
/// enclosing operation on error so an incomplete lifecycle change cannot commit.
#[derive(Clone, Copy, Debug)]
pub(super) struct ExchangeOwner<'exchange> {
    pub(super) session_id: &'exchange str,
    pub(super) exchange_id: &'exchange str,
}

/// Facts fixed at exchange admission, independent of later execution state.
#[derive(Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(super) struct Opening {
    pub(super) ordinal: u64,
    pub(super) state: ExchangeState,
    pub(super) prompt_id: Option<String>,
    pub(super) approval_mode: Option<ApprovalMode>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(super) access_label: Option<String>,
    pub(super) input: OpeningInput,
}

/// Retain the cause of admission while the opening stream holds authored text.
#[derive(Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub(super) enum OpeningInput {
    UserText,
    Generated {
        content: crate::input::UserInputContent,
    },
    TaskStarted {
        start: crate::exchange::TaskStart,
    },
    TaskContinuation {
        reason: String,
    },
}

/// Read the immutable opening facts owned by an addressed exchange.
pub(super) struct RetainedOpening {
    /// Session that owns the saved exchange.
    pub(super) session_id: String,
    /// Current persisted execution state of the owning row.
    pub(super) state: ExchangeState,
    /// Time at which the opening was admitted.
    pub(super) created_at_ms: i64,
    /// Logical input used for admission, when it has an identity.
    pub(super) input_id: Option<String>,
    /// Approval policy captured for the opening.
    pub(super) approval_mode: Option<ApprovalMode>,
    /// Access label shown with the opening.
    pub(super) access_label: Option<String>,
    /// Text within the saved opening range.
    pub(super) prompt: String,
    /// User or workflow meaning of the opening.
    pub(super) input: OpeningInput,
}

/// Load the opening and its bounded saved text without reading lifecycle history.
pub(super) fn read_opening(connection: &Connection, id: &str) -> Result<Option<RetainedOpening>> {
    let row = connection
        .query_row(
            "SELECT session_id, state, opened_at_ms, opening_input_id, opening_approval_mode,
                opening_access_label, opening_stream_id, opening_text_end_byte, opening_kind,
                opening_generated_input_json, opening_task_json, opening_task_title
         FROM exchange WHERE id = ?1",
            [row_id(id)?],
            |row| {
                Ok((
                    row.get(0)?,
                    read_state(row, 1)?,
                    row.get(2)?,
                    row.get(3)?,
                    row.get::<_, Option<String>>(4)?,
                    row.get(5)?,
                    row.get::<_, Option<String>>(6)?,
                    row.get::<_, Option<usize>>(7)?,
                    row.get::<_, StateCode<OpeningKind>>(8)?.0,
                    row.get::<_, Option<String>>(9)?,
                    row.get::<_, Option<String>>(10)?,
                    row.get::<_, Option<String>>(11)?,
                ))
            },
        )
        .optional()?;
    let Some((
        session_id,
        state,
        created_at_ms,
        input_id,
        approval,
        access_label,
        stream,
        end,
        kind,
        generated,
        task,
        title,
    )) = row
    else {
        return Ok(None);
    };
    let prompt = match (stream, end) {
        (Some(stream), Some(end)) if end > 0 => {
            let bytes = super::content::read_bytes(connection, &stream, 0, end)?.content;
            ensure!(bytes.len() == end, "exchange opening text is incomplete");
            String::from_utf8(bytes)?
        }
        (None, None) | (Some(_), Some(0)) => String::new(),
        _ => anyhow::bail!("exchange opening has incomplete text bounds"),
    };
    let input = match kind {
        OpeningKind::User => match generated {
            Some(generated) => OpeningInput::Generated {
                content: serde_json::from_str(&generated)?,
            },
            None => OpeningInput::UserText,
        },
        OpeningKind::Delegated => OpeningInput::UserText,
        OpeningKind::TaskStarted => OpeningInput::TaskStarted {
            start: serde_json::from_str(task.as_deref().context("exchange opening has no task")?)?,
        },
        OpeningKind::TaskContinuation => OpeningInput::TaskContinuation {
            reason: title.context("exchange opening has no continuation reason")?,
        },
    };
    Ok(Some(RetainedOpening {
        session_id,
        state,
        created_at_ms,
        input_id,
        access_label,
        prompt,
        input,
        approval_mode: approval.as_deref().map(serde_json::from_str).transpose()?,
    }))
}

impl ExchangeOwner<'_> {
    /// Insert a queued or running exchange and record its opening in the caller's transaction.
    #[cfg(test)]
    pub(super) fn open(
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
    #[cfg(test)]
    pub(super) fn open_with_prompt(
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
    #[cfg(test)]
    pub(super) fn finalization_outcome(
        self,
        connection: &Connection,
    ) -> Result<Option<ExchangeOutcome>> {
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

    /// Read the state of the exact local exchange in the supplied snapshot.
    pub(super) fn state(self, connection: &Connection) -> Result<ExchangeState> {
        connection
            .query_row(
                "SELECT state FROM exchange WHERE session_id = ?1 AND id = ?2",
                params![self.session_id, self.exchange_id],
                |row| read_state(row, 0),
            )
            .with_context(|| {
                format!(
                    "read exchange {} owned by {}",
                    self.exchange_id, self.session_id
                )
            })
    }

    /// Retire a terminal exchange without changing its outcome.
    pub(super) fn record_rollback(
        self,
        connection: &Connection,
        disposition: HistoryDisposition,
        rolled_back_at_ms: i64,
    ) -> Result<()> {
        require_transaction(connection)?;
        ensure!(
            disposition != HistoryDisposition::Current,
            "rollback must retire history"
        );
        let changed = connection.execute(
            "UPDATE exchange
             SET history_disposition = ?3,
                 rolled_back_at_ms = COALESCE(rolled_back_at_ms, ?4)
             WHERE session_id = ?1 AND id = ?2 AND closed_at_ms IS NOT NULL
               AND state IN (3, 4, 5, 6) AND history_disposition IN (0, ?3)",
            params![
                self.session_id,
                row_id(self.exchange_id)?,
                StateCode(disposition),
                rolled_back_at_ms
            ],
        )?;
        ensure!(
            changed == 1,
            "rollback requires a terminal exchange with matching disposition"
        );
        Ok(())
    }

    /// Read the addressed exchange's current history disposition.
    #[cfg(test)]
    pub(super) fn disposition(self, connection: &Connection) -> Result<HistoryDisposition> {
        Ok(connection.query_row(
            "SELECT history_disposition FROM exchange WHERE session_id = ?1 AND id = ?2",
            params![self.session_id, row_id(self.exchange_id)?],
            |row| Ok(row.get::<_, StateCode<HistoryDisposition>>(0)?.0),
        )?)
    }
}

/// Allocate the next session-local exchange address from the latest opening.
pub(super) fn next_opening_ordinal(connection: &Connection, session_id: &str) -> Result<u64> {
    let previous: Option<i64> = connection
        .query_row(
            "SELECT id FROM exchange WHERE session_id = ?1 ORDER BY id DESC LIMIT 1",
            [session_id],
            |row| row.get(0),
        )
        .optional()?;
    u64::try_from(previous.unwrap_or(0))?
        .checked_add(1)
        .context("exchange ordinal exhausted")
}

fn require_transaction(connection: &Connection) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "exchange write requires a transaction"
    );
    Ok(())
}

/// Decode the stable integer exchange state.
pub(in crate::storage) fn read_state(
    row: &rusqlite::Row<'_>,
    column: usize,
) -> rusqlite::Result<ExchangeState> {
    Ok(row.get::<_, StateCode<ExchangeState>>(column)?.0)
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
        connection.execute_batch(include_str!("schema.sql"))?;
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
