//! Retain effective input under the turn that Forge admitted.

use anyhow::Result;
#[cfg(test)]
use rusqlite::Connection;

#[cfg(test)]
use anyhow::Context;
#[cfg(test)]
use rusqlite::{OptionalExtension, params};

use crate::{provider::ProviderInput, storage::PromptId};

/// Retain the typed input and authored reference selected for one provider turn.
pub(super) struct AdmittedTurnInput {
    input: ProviderInput,
    authored_prompt_id: Option<i64>,
    input_id: Option<String>,
    requested_service_tier: Option<forge_provider_api::ServiceTier>,
}

impl AdmittedTurnInput {
    /// Capture the input after the owner has selected its context and attachments.
    pub(super) fn new(input: ProviderInput) -> Self {
        Self {
            input,
            authored_prompt_id: None,
            input_id: None,
            requested_service_tier: None,
        }
    }

    /// Record the original authored prompt for this send.
    pub(super) fn bind_prompt(&mut self, prompt_id: PromptId) {
        self.authored_prompt_id = Some(prompt_id.get());
    }

    /// Retain the tier requested at native turn admission.
    pub(super) fn bind_service_tier(&mut self, tier: forge_provider_api::ServiceTier) {
        self.requested_service_tier = Some(tier);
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

    /// Encode the exact input selected at admission.
    pub(super) fn serialize(&self) -> Result<String> {
        #[derive(serde::Serialize)]
        struct StoredInput<'a> {
            #[serde(flatten)]
            input: &'a ProviderInput,
            #[serde(skip_serializing_if = "Option::is_none")]
            requested_service_tier: Option<forge_provider_api::ServiceTier>,
        }
        Ok(serde_json::to_string(&StoredInput {
            input: &self.input,
            requested_service_tier: self.requested_service_tier,
        })?)
    }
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
    let Some((contents, authored_prompt_id, input_id)) = connection
        .query_row(
            "SELECT turn.admitted_input_json, turn.authored_prompt_id, turn.admitted_input_id
             FROM turn JOIN exchange ON exchange.id = turn.exchange_id
             WHERE exchange.session_id = ?1 AND turn.exchange_id = ?2 AND turn.id = ?3
                 AND turn.admitted_input_json IS NOT NULL",
            params![session_id, exchange_id, turn_id],
            |row| Ok((row.get::<_, String>(0)?, row.get(1)?, row.get(2)?)),
        )
        .optional()?
    else {
        return Ok(None);
    };
    let input = serde_json::from_str(&contents)
        .with_context(|| format!("decode admitted input for turn {turn_id}"))?;
    Ok(Some(AdmittedTurnInput {
        input,
        authored_prompt_id,
        input_id,
        requested_service_tier: None,
    }))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn health_service_tier_preserves_the_admitted_input_format() -> Result<()> {
        let input = ProviderInput::from_user_text("Continue");
        let mut admitted = AdmittedTurnInput::new(input.clone());
        let previous = admitted.serialize()?;
        assert_eq!(serde_json::from_str::<ProviderInput>(&previous)?, input);

        admitted.bind_service_tier(forge_provider_api::ServiceTier::Fast);
        let encoded = admitted.serialize()?;
        assert_eq!(serde_json::from_str::<ProviderInput>(&encoded)?, input);
        let row: serde_json::Value = serde_json::from_str(&encoded)?;
        assert_eq!(row["requested_service_tier"], "fast");
        Ok(())
    }
}
