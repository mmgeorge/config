//! Track child agents reported by the provider and their saved display
//! preferences.
pub mod agent;
mod measurements;
pub(crate) mod preferences;

pub(crate) use {
  agent::{Agent, AgentKey},
  forge_history::timeline::children::AgentDestination,
};
pub use {
  agent::{AgentAvailability, AgentState},
  forge_exchange::agent::ChildHistoryKey,
};
