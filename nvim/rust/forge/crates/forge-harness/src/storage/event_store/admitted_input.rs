//! Retain effective input under the turn that Forge admitted.

use anyhow::Result;
use rusqlite::Connection;

#[cfg(test)]
use anyhow::Context;
#[cfg(test)]
use rusqlite::{OptionalExtension, params};

use crate::{provider::ProviderInput, storage::PromptId};

use super::content;

/// Retain the typed input and authored reference selected for one provider turn.
pub(super) struct AdmittedTurnInput {
    input: ProviderInput,
    authored_prompt_id: Option<i64>,
    input_id: Option<String>,
}

impl AdmittedTurnInput {
    /// Capture the input after the owner has selected its context and attachments.
    pub(super) fn new(input: ProviderInput) -> Self {
        Self {
            input,
            authored_prompt_id: None,
            input_id: None,
        }
    }

    /// Record the original authored prompt for this send.
    pub(super) fn bind_prompt(&mut self, prompt_id: PromptId) {
        self.authored_prompt_id = Some(prompt_id.get());
    }

    /// Get the authored prompt reference for retention and addressed history reads.
    pub(super) fn authored_prompt_id(&self) -> Option<i64> {
        self.authored_prompt_id
    }

    /// Retain the logical input identity independently of its live provider attempt.
    pub(super) fn bind_input(&mut self, input_id: String) {
        self.input_id = Some(input_id);
    }

    /// Get the immutable input identity known at admission.
    pub(super) fn input_id(&self) -> Option<&str> {
        self.input_id.as_deref()
    }
}

/// Save the effective input reference in the transaction that admits its turn.
pub(super) fn write(
    connection: &Connection,
    turn_id: &str,
    request: &AdmittedTurnInput,
) -> Result<String> {
    let stream_id = format!("turn-input:{turn_id}");
    content::append_prepared(
        connection,
        &stream_id,
        0,
        0,
        &serde_json::to_string(&request.input)?,
    )?;
    Ok(stream_id)
}

#[cfg(test)]
impl crate::storage::SqliteStore {
    /// Get the effective input of the exact turn selected for continuation.
    pub(crate) fn admitted_turn_input(
        &self,
        session_id: &str,
        exchange_id: &str,
        turn_id: &str,
    ) -> Result<Option<ProviderInput>> {
        read(&self.connection, session_id, exchange_id, turn_id)?
            .map(|request| {
                let prompt_id = request
                    .authored_prompt_id()
                    .map(PromptId::new)
                    .transpose()?;
                Ok(request.input.with_authored_prompt_id(prompt_id))
            })
            .transpose()
    }
}

/// Read the effective input and attachments for the selected turn.
#[cfg(test)]
fn read(
    connection: &Connection,
    session_id: &str,
    exchange_id: &str,
    turn_id: &str,
) -> Result<Option<AdmittedTurnInput>> {
    let Some((stream_id, authored_prompt_id, input_id)) = connection
        .query_row(
            "SELECT turn.admitted_input_stream_id, turn.authored_prompt_id, turn.admitted_input_id
             FROM turn JOIN exchange ON exchange.id = turn.exchange_id
             WHERE exchange.session_id = ?1 AND turn.exchange_id = ?2 AND turn.id = ?3
                 AND turn.admitted_input_stream_id IS NOT NULL",
            params![session_id, exchange_id, turn_id],
            |row| Ok((row.get::<_, String>(0)?, row.get(1)?, row.get(2)?)),
        )
        .optional()?
    else {
        return Ok(None);
    };
    let contents = content::read_characters(connection, &stream_id, 0, usize::MAX)?.content;
    let input = serde_json::from_str(&contents)
        .with_context(|| format!("decode admitted input for turn {turn_id}"))?;
    Ok(Some(AdmittedTurnInput {
        input,
        authored_prompt_id,
        input_id,
    }))
}
