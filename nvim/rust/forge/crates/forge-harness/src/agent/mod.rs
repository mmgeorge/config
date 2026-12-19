//! Native provider observations and preferences, plus saved agent identities.
mod identity;
mod measurements;
pub(crate) mod observed;
pub(crate) mod preferences;
mod registry;
pub(crate) mod summary;

pub use forge_exchange::Delegation;
pub use forge_exchange::agent::{
    AgentMessage, AgentSelection, AgentSource, AgentTask, MessageDelivery, MessageOutcome,
};
pub use identity::{Agent, AgentState};
pub(crate) use observed::ObservedAgentError;
pub use observed::{
    ObservedAgent, ObservedAgentAvailability, ObservedAgentKey, ObservedAgentState,
};
pub use registry::AgentRegistry;
