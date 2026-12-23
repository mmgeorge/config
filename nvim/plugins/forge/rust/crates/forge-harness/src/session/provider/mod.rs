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
pub use bridge::Provider;
mod context_delivery;
mod interrupt;
pub(crate) use interrupt::{NativeInterrupt, interrupt_ownership_failure};
pub(crate) mod process_scope;
mod session_opening;
pub(crate) use bridge::{
    ConfigurationResources, ConfigureReceipt, ConfiguredBindingReceipt, ThreadConfiguration,
};
mod completion;
mod live_host_effect;
pub(crate) use live_host_effect::{LiveHostCommit, LiveHostEffect, LiveHostEffectSender};
pub mod events;
pub use events::{HarnessEvent, HarnessEventSink, NativeEventSource};
mod host_event;
pub(crate) use forge_provider_bindings::ownership::{
    NativeBindingStatus, ObservedAgentAssociation,
};
pub use host_event::*;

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
    CatalogCapability, McpDefinition, McpStatus, McpToolDefinition, ProviderInput,
    ProviderSessionSettings, ResourceScope, SkillDefinition,
};
pub use forge_provider_api::execution::{
    AgentId, EventScope, ExchangeId, InvocationScope, TaskId, TurnAddress, TurnEvent, TurnId,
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

pub(crate) mod tool_admission;
pub use forge_provider_api::tool::{TextUpdate, ToolDiagnostic, ToolOutcome, ToolStatus};

pub use forge_provider_api::capability::{CapabilityManifest, UnsupportedCapability};

pub use forge_provider_api::model::*;

pub use forge_provider_api::error::ProviderError;
pub use forge_provider_api::event::*;

mod prompt_mode;
pub use prompt_mode::PromptMode;

pub use forge_provider_api::completion::TurnMetrics;

pub use forge_thread_identity::{ScopeOwner, SessionId, ThreadOwner, ThreadOwnerError};

use std::sync::{
    Arc,
    atomic::{AtomicU64, Ordering},
};

/// Share the live bridge and catalog with this session's execution loop.
pub(crate) struct SessionProvider {
    pub(crate) current: std::sync::RwLock<Arc<crate::session::provider::Provider>>,
    pub(crate) lane: Arc<tokio::sync::RwLock<()>>,
    pub(crate) catalog: tokio::sync::RwLock<crate::session::provider::ProviderSessionSettings>,
    pub(crate) revision: AtomicU64,
}

impl SessionProvider {
    pub(crate) fn snapshot(&self) -> Arc<crate::session::provider::Provider> {
        self.current
            .read()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone()
    }

    pub(crate) fn replace(&self, provider: Arc<crate::session::provider::Provider>) {
        let mut current = self
            .current
            .write()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        *current = provider;
        self.revision.fetch_add(1, Ordering::AcqRel);
    }

    pub(crate) async fn publish(&self, catalog: crate::session::provider::ProviderSessionSettings) {
        let mut current = self.catalog.write().await;
        *current = catalog;
        self.revision.fetch_add(1, Ordering::AcqRel);
    }
}
