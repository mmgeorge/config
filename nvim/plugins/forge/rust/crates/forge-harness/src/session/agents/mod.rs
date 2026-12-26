//! Track child agents reported by the provider and their saved display preferences.
pub mod agent;
mod measurements;
pub(crate) mod preferences;

pub(crate) use agent::Agent;
pub use agent::AgentAvailability;
pub(crate) use agent::AgentKey;
pub use agent::AgentState;
pub use forge_exchange::agent::ChildHistoryKey;
pub(crate) use forge_history::timeline::children::AgentDestination;
