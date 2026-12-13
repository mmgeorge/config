mod activity;
mod builtin;
mod capability;
mod coordinator;
#[cfg(test)]
mod coordinator_test;
mod delegation;
mod identity;
mod observed;
mod profile;
mod provider;
mod registry;
mod runtime;
mod selection;
mod task;
mod tool_scope;

pub(crate) use activity::status as tool_activity_status;
pub(crate) use activity::{AgentActivity, AgentToolReference};
pub(crate) use builtin::{AgentContext, BuiltinAgentId, BuiltinAssignment};
pub(crate) use coordinator::AgentLaunchHold;
pub use coordinator::AgentTarget;
pub use coordinator::{
    AgentAdmission, AgentCommand, AgentCommandSender, AgentCommit, AgentCoordinator,
    AgentForegroundClaim, AgentOperation, AgentQuiescence, AgentRequest, AgentRequestAuthority,
    AgentSettlementDisposition, AgentWork, SpawnAccess, SpawnAgentRequest, SubagentLimit,
};
pub use profile::{AgentProfileAccess, AgentProfileStore};
pub use selection::{AgentPromptSelection, AgentSelection};
pub(crate) use selection::repository_access;
pub use task::{AgentMessage, AgentSource, AgentTask, MessageDelivery, MessageOutcome};

pub use capability::AgentCapability;
pub use delegation::Delegation;
pub use forge_provider_api::agent::AgentLifecycleEvent;
pub use identity::{Agent, AgentState};
pub use observed::{
    ObservedAgent, ObservedAgentAvailability, ObservedAgentKey, ObservedAgentState,
};
pub use provider::AgentProviderFactory;
pub(crate) use profile::ProfileHistory;
pub(crate) use provider::{AgentForkPoint, AgentHistory, ManagedSpawnHistory, PreparedAgentSpawn, SpawnSelection};
pub use registry::AgentRegistry;
pub use runtime::AgentRuntime;
pub use tool_scope::{AgentToolLease, AgentToolScope};
