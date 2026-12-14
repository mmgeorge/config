mod activity;
mod builtin;
mod capability;
mod coordinator;
#[cfg(test)]
mod coordinator_test;
mod identity;
mod observed;
mod profile;
mod provider;
mod registry;
mod runtime;
mod selection;
mod tool_scope;

pub use crate::broker::AgentReply;
pub(crate) use activity::AgentToolReference;
pub(crate) use activity::status as tool_activity_status;
pub use activity::{ActivityRequest, AgentActivity};
pub(crate) use builtin::{AgentContext, BuiltinAgentId, BuiltinAssignment, builtin_id};
pub use coordinator::AgentTarget;
pub use coordinator::{
    AgentAdmission, AgentCommand, AgentCommandSender, AgentCommit, AgentCoordinator,
    AgentForegroundClaim, AgentOperation, AgentQuiescence, AgentRequest, AgentRequestAuthority,
    AgentSettlementDisposition, AgentWork, SpawnAccess, SpawnAgentRequest, SubagentLimit,
};
pub(crate) use coordinator::{AgentAdmissionHold, AgentLaunchHold};
pub use forge_exchange::agent::{
    AgentMessage, AgentSource, AgentTask, MessageDelivery, MessageOutcome,
};
pub use profile::{
    AgentProfile, AgentProfileAccess, AgentProfileSnapshot, AgentProfileStore, AgentProfiles,
    ModelSettings, ProfileDocument, ProfileHistory, ProfileMode, ProfileOverride, ProfileSummary,
    SaveProfile, Scope as ProfileScope, Source as ProfileSource,
};
pub(crate) use selection::repository_access;
pub use selection::{AgentPromptSelection, AgentSelection};

pub use capability::AgentCapability;
pub use forge_exchange::Delegation;
pub use forge_provider_api::agent::AgentLifecycleEvent;
pub use identity::{Agent, AgentState};
pub(crate) use observed::ObservedAgentError;
pub use observed::{
    ObservedAgent, ObservedAgentAvailability, ObservedAgentKey, ObservedAgentState,
};
pub use provider::AgentProviderFactory;
pub(crate) use provider::{
    AgentForkPoint, AgentHistory, ManagedSpawnHistory, PreparedAgentSpawn, SpawnSelection,
};
pub use registry::AgentRegistry;
pub use runtime::AgentRuntime;
pub use tool_scope::{
    AgentInstruction, AgentToolLease, AgentToolScope, ListAgents, ToolOutputRequest,
};
