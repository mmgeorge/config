//! Track child agents reported by the provider and their saved display preferences.
pub(crate) mod agent;
mod measurements;
pub(crate) mod preferences;

pub use agent::{Agent, AgentAvailability, AgentKey, AgentState};
pub(crate) use forge_exchange::agent::ChildHistoryKey;
pub use forge_history::timeline::children::AgentDestination;
