//! Read historical assignment identities and their saved results.
use crate::Result;
use forge_exchange::agent::AgentSource;
pub mod entity;
pub mod history;
pub mod inbox;
pub mod runtime;

/// Decode a persisted source without asking the provider to interpret it.
pub fn decode_source(source: &str) -> Result<AgentSource> {
    match source {
        "root" => Ok(AgentSource::Root),
        "model" => Ok(AgentSource::Model),
        "user" => Ok(AgentSource::User),
        other => crate::bail!("unknown managed assignment source {other}"),
    }
}
