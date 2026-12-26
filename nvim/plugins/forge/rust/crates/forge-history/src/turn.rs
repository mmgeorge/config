//! Store native lifecycle evidence under the original turn.
use crate::Result;
use crate::ensure;
use forge_provider_api::{CheckpointId, turn::TurnOutcome};
use serde::{Deserialize, Serialize};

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
    #[serde(rename = "observed_duration_ms")]
    pub elapsed_ms: Option<u64>,
    pub reported_duration_ms: Option<u64>,
    pub cause: Option<InterruptionCause>,
}

/// Address one local turn within its exact owning exchange.
#[derive(Clone, Copy, Debug)]
pub struct TurnKey<'turn> {
    pub session_id: &'turn str,
    pub exchange_id: &'turn str,
    pub turn_id: &'turn str,
}

pub(crate) fn turn_key<'turn>(
    session_id: &'turn str,
    address: &'turn forge_provider_api::TurnAddress,
) -> Result<TurnKey<'turn>> {
    let scope = &address.scope;
    let agent = forge_thread_identity::primary_agent_id(session_id);
    let root_thread = forge_provider_api::ThreadId::host(session_id, &agent)?;
    ensure!(
        scope.thread_id.host_parts()? == (session_id.to_owned(), agent)
            && address.thread_id == root_thread
            && address.turn_id == scope.turn_id,
        "turn does not belong to the addressed session runtime"
    );
    Ok(TurnKey {
        session_id,
        exchange_id: scope.exchange_id.as_str(),
        turn_id: scope.turn_id.as_str(),
    })
}
