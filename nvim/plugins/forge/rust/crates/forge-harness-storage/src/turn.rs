//! Store native lifecycle evidence under the original turn.
use crate::ensure;
use crate::identity::row_id;
use crate::{Context, Result};
use forge_provider_api::{CheckpointId, turn::TurnOutcome};
use rusqlite::{Connection, OptionalExtension, params};
use serde::{Deserialize, Serialize};

pub mod metadata;
pub mod record;

/// Describe why the owner observed an interrupted execution.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum InterruptionCause {
    /// Recovery could establish no terminal evidence after losing the executing owner.
    OwnerLost,
    /// The executing owner accepted an explicit stop.
    Stopped,
}

/// Retain terminal evidence independent of later item output and exchange closure.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct TurnFinish {
    pub outcome: TurnOutcome,
    pub checkpoint_id: Option<CheckpointId>,
    pub observed_duration_ms: Option<u64>,
    pub reported_duration_ms: Option<u64>,
    pub cause: Option<InterruptionCause>,
}

/// Address one local turn within its exact owning exchange.
#[derive(Clone, Copy, Debug)]
pub struct TurnOwner<'turn> {
    pub session_id: &'turn str,
    pub exchange_id: &'turn str,
    pub turn_id: &'turn str,
}

/// Derive the renderer turn key from acknowledged turns under the addressed exchange.
pub fn presentation_id(connection: &Connection, owner: TurnOwner<'_>) -> Result<String> {
    let exchange_id = row_id(owner.exchange_id)?;
    let turn_id = row_id(owner.turn_id)?;
    let ordinal: Option<i64> = connection
        .query_row(
            "SELECT (SELECT count(*) FROM turn AS admitted
                 WHERE admitted.exchange_id = turn.exchange_id AND admitted.agent_id IS turn.agent_id
                   AND admitted.id <= turn.id AND admitted.started_at_ms IS NOT NULL)
         FROM turn JOIN exchange ON exchange.id = turn.exchange_id
         WHERE turn.exchange_id = ?1 AND turn.id = ?2 AND exchange.session_id = ?3
           AND turn.started_at_ms IS NOT NULL",
            params![exchange_id, turn_id, owner.session_id],
            |row| row.get(0),
        )
        .optional()?;
    let ordinal = ordinal.context("tool turn has no acknowledged start")?;
    Ok(format!("{}:turn:{ordinal}", owner.exchange_id))
}

impl TurnOwner<'_> {
    pub fn retained_finish(self, connection: &Connection) -> Result<Option<TurnFinish>> {
        Ok(record::retained_finish(connection, self)?.map(|(_, finish)| finish))
    }

    pub fn native_started_at(self, connection: &Connection) -> Result<Option<i64>> {
        Ok(connection
            .query_row(
                "SELECT started_at_ms FROM turn WHERE id = ?1 AND exchange_id = ?2",
                params![row_id(self.turn_id)?, row_id(self.exchange_id)?],
                |row| row.get::<_, Option<i64>>(0),
            )
            .optional()?
            .flatten())
    }

    pub fn acknowledged_id(self, connection: &Connection) -> Result<Option<String>> {
        self.native_started_at(connection)?
            .map(|_| presentation_id(connection, self))
            .transpose()
    }

    pub fn metadata(
        self,
        connection: &Connection,
    ) -> Result<(
        Option<forge_provider_api::ResolvedModel>,
        Vec<forge_provider_api::ProviderFailure>,
    )> {
        let row = connection.query_row(
            "SELECT resolved_model_json, diagnostics_json FROM turn WHERE id = ?1 AND exchange_id = ?2",
            params![row_id(self.turn_id)?, row_id(self.exchange_id)?],
            |row| Ok((row.get::<_, Option<String>>(0)?, row.get::<_, String>(1)?)),
        ).optional()?.context("turn metadata has no admitted owner")?;
        let (model, diagnostics) = row;
        Ok((
            model.as_deref().map(serde_json::from_str).transpose()?,
            serde_json::from_str(&diagnostics)?,
        ))
    }
}
pub fn addressed_owner<'turn>(
    session_id: &'turn str,
    address: &'turn forge_provider_api::TurnAddress,
) -> Result<TurnOwner<'turn>> {
    let scope = &address.scope;
    let agent = forge_thread_identity::primary_agent_id(session_id);
    let owner = forge_provider_api::ThreadId::host(session_id, &agent)?;
    ensure!(
        scope.thread_id.host_parts()? == (session_id.to_owned(), agent)
            && address.thread_id == owner
            && address.turn_id == scope.turn_id,
        "turn does not belong to the addressed session runtime"
    );
    Ok(TurnOwner {
        session_id,
        exchange_id: scope.exchange_id.as_str(),
        turn_id: scope.turn_id.as_str(),
    })
}
