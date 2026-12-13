pub mod current;
pub mod hydrate;
pub mod read;
pub mod report;
use crate::{Context, Result};
use crate::ensure;
use rusqlite::{Connection, OptionalExtension, params};
use serde::{Deserialize, Serialize};

pub mod host_effect;
pub mod lifecycle;
pub mod rollback;
pub mod wait;

use super::{
    identity::row_id,
    state_code::{OpeningKind, StateCode},
};
use forge_exchange::{ExchangeState, HistoryDisposition};
use forge_provider_api::approval::ApprovalMode;

/// Address an exchange owned by this exact session.
///
/// Lifecycle writes require an active transaction or savepoint. Roll back the
/// enclosing operation on error so an incomplete lifecycle change cannot commit.
#[derive(Clone, Copy, Debug)]
pub struct ExchangeOwner<'exchange> {
    pub session_id: &'exchange str,
    pub exchange_id: &'exchange str,
}

/// Facts fixed at exchange admission, independent of later execution state.
#[derive(Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct Opening {
    pub ordinal: u64,
    pub state: ExchangeState,
    pub prompt_id: Option<String>,
    pub approval_mode: Option<ApprovalMode>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub access_label: Option<String>,
    pub input: OpeningInput,
}

/// Retain the cause of admission while the opening stream holds authored text.
#[derive(Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum OpeningInput {
    UserText,
    Generated {
        content: forge_exchange::input::UserInputContent,
    },
    TaskStarted {
        start: forge_exchange::TaskStart,
    },
    TaskContinuation {
        reason: String,
    },
}

/// Read the immutable opening facts owned by an addressed exchange.
pub struct RetainedOpening {
    /// Session that owns the saved exchange.
    pub session_id: String,
    /// Current persisted execution state of the owning row.
    pub state: ExchangeState,
    /// Time at which the opening was admitted.
    pub created_at_ms: i64,
    /// Logical input used for admission, when it has an identity.
    pub input_id: Option<String>,
    /// Approval policy captured for the opening.
    pub approval_mode: Option<ApprovalMode>,
    /// Access label shown with the opening.
    pub access_label: Option<String>,
    /// Text within the saved opening range.
    pub prompt: String,
    /// User or workflow meaning of the opening.
    pub input: OpeningInput,
}

/// Load the opening and its bounded saved text without reading lifecycle history.
pub fn read_opening(connection: &Connection, id: &str) -> Result<Option<RetainedOpening>> {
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
        _ => crate::bail!("exchange opening has incomplete text bounds"),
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
    /// Read the state of the exact local exchange in the supplied snapshot.
    pub fn state(self, connection: &Connection) -> Result<ExchangeState> {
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
    pub fn record_rollback(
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
}

/// Allocate the next session-local exchange address from the latest opening.
pub fn next_opening_ordinal(connection: &Connection, session_id: &str) -> Result<u64> {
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

pub fn require_transaction(connection: &Connection) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "exchange write requires a transaction"
    );
    Ok(())
}

/// Decode the stable integer exchange state.
pub fn read_state(row: &rusqlite::Row<'_>, column: usize) -> rusqlite::Result<ExchangeState> {
    Ok(row.get::<_, StateCode<ExchangeState>>(column)?.0)
}

/// Confirm that a root approval points at an exchange in its current timeline.
pub fn is_root_exchange(
    connection: &Connection,
    session_id: &str,
    exchange_id: &str,
) -> Result<bool> {
    Ok(connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM exchange WHERE id = ?1 AND session_id = ?2
                    AND retracted_at_ms IS NULL)",
        params![exchange_id, session_id],
        |row| row.get(0),
    )?)
}

/// Return the assigned exchanges for a managed child in admission order.
pub fn assigned_ids(connection: &Connection, run_id: &str) -> Result<Vec<String>> {
    let mut query = connection.prepare_cached(
        "SELECT id FROM exchange WHERE session_id = ?1
                     AND assigning_exchange_id IS NOT NULL AND retracted_at_ms IS NULL
                     ORDER BY opened_at_ms, id",
    )?;
    let ids = query
        .query_map([run_id], |row| crate::identity::read_id(row, 0))?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    Ok(ids)
}

/// Check the committed lifecycle without reading or hydrating the full exchange.
pub fn active(connection: &Connection, session_id: &str, id: &str) -> Result<bool> {
    let active: bool = connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM exchange WHERE session_id = ?1 AND id = ?2
                    AND state IN (?3, ?4, ?5) AND history_disposition = 0
                    AND retracted_at_ms IS NULL)",
        rusqlite::params![
            session_id,
            row_id(id)?,
            StateCode(ExchangeState::Queued),
            StateCode(ExchangeState::Running),
            StateCode(ExchangeState::Finalizing)
        ],
        |row| row.get(0),
    )?;
    Ok(active)
}

/// Seed the admission projection before overlaying required question waits.
pub fn active_exchanges(
    connection: &Connection,
    session_id: &str,
) -> Result<std::collections::HashMap<String, bool>> {
    let mut statement = connection.prepare(
        "SELECT id FROM exchange WHERE session_id = ?1 AND state IN (?2, ?3, ?4)
               AND history_disposition = 0 AND retracted_at_ms IS NULL",
    )?;
    let owned = statement
        .query_map(
            rusqlite::params![
                session_id,
                StateCode(ExchangeState::Queued),
                StateCode(ExchangeState::Running),
                StateCode(ExchangeState::Finalizing)
            ],
            |row| Ok((crate::identity::read_id(row, 0)?, false)),
        )?
        .collect::<rusqlite::Result<std::collections::HashMap<_, _>>>()?;
    Ok(owned)
}
