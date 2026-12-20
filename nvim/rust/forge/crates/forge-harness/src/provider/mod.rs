pub mod approval;
pub(crate) mod approval_timeout;
mod approval_view;
mod catalog;
pub(crate) use catalog::{parse_user_input, select_model_settings};
pub use compaction::{
    Compaction, CompactionCapability, CompactionContext, CompactionCost, CompactionResult,
    CompactionState, CompactionUsage,
};
pub use forge_provider_api::compaction;
pub type ProviderCompactionRequest =
    forge_provider_api::compaction::ProviderCompactionRequest<ProviderRequest>;
mod bridge;
mod context_delivery;
mod interrupt;
pub(crate) use interrupt::{NativeInterrupt, interrupt_ownership_failure};
pub(crate) mod process_scope;
mod session_opening;
pub(crate) use bridge::{
    ConfigurationResources, ConfigureReceipt, ConfiguredBindingReceipt, NativeBindingStatus,
};
mod completion;
mod live_host_effect;
pub(crate) use live_host_effect::{LiveHostCommit, LiveHostEffect, LiveHostEffectSender};
pub mod events;
pub use events::{HarnessEvent, HarnessEventSink, HarnessEventStream, NativeEventSource};
mod host_event;
pub(crate) use forge_provider_bridge::ownership::ObservedAgentAssociation;
pub use host_event::*;
mod execution;
mod host_invocation;
pub(crate) mod lifecycle_error;
pub(crate) mod mcp;
pub mod mock_response;
pub(crate) mod operation;
mod prompt;
pub(crate) use prompt::TaskInstructions;
pub(crate) mod retry;
pub(crate) use completion::{CompletionSlot, HostEffectBatch};
pub(crate) mod session_execution;
mod steering;
pub mod submission;
pub use forge_provider_api::ServiceTier;
pub use forge_provider_api::submission::{DispatchObserver, DispatchTracker};
pub(crate) mod text_generation;
pub(crate) use catalog::ResourceCatalogScope;
pub use catalog::{
    CatalogCapability, McpDefinition, McpStatus, McpToolDefinition, ProviderCatalogRequest,
    ProviderInput, ResourceScope, SkillDefinition,
};
pub use execution::{
    AgentId, EventScope, ExchangeId, InvocationScope, ScopeOwner, SessionId, TaskId, ThreadOwner,
    ThreadOwnerError, TurnAddress, TurnEvent, TurnId,
};
pub use forge_provider_api::terminal;
pub mod terminal_status;
pub use forge_provider_api::usage;
pub use steering::SteeringInput;
pub(crate) use steering::{ActiveSteering, SteerCommand, SteeringLane, SteeringTarget};
pub use text_generation::{BACKGROUND_SYSTEM_MESSAGE, TextGeneration};

mod contract;
#[cfg(test)]
pub(crate) mod test_support;
pub use contract::*;
pub use forge_provider_api::message;
pub use forge_provider_api::testing::TestMessageContent;
pub use message::MessageClassification;
mod tool_status;
pub(crate) mod tool_admission;
pub use tool_status::{TextUpdate, ToolDiagnostic, ToolOutcome, ToolStatus};
mod capability;
pub mod capability_menu;
pub use capability::{CapabilityManifest, UnsupportedCapability};

pub use forge_provider_api::model::*;

pub use forge_provider_api::error::ProviderError;
pub use forge_provider_api::event::*;

mod prompt_mode;
pub use prompt_mode::PromptMode;

pub use forge_provider_api::completion::TurnMetrics;
