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
mod bindings;
pub use bindings::Provider;
mod accepted_context;
mod interrupt;
pub(crate) use interrupt::{NativeInterrupt, interrupt_ownership_failure};
pub(crate) mod process_scope;
mod session_opening;
pub(crate) use bindings::{
    ConfigurationResources, SettingsChange, ThreadConfiguration, ThreadSettings,
};
mod callback_request;
pub(crate) use callback_request::{CallbackRequest, CallbackReply};
pub mod events;
pub use events::{HarnessEvent, HarnessEventSink, NativeEventSource};
mod host_event;
pub(crate) use forge_provider_bindings::ownership::{
    NativeBindingStatus, ChildAgentBinding,
};
pub use host_event::*;

mod turn_updates;
mod host_invocation;
pub(crate) mod lifecycle_error;
pub(crate) mod mcp;
pub mod mock_response;
pub(crate) mod operation;
pub(crate) mod retry;
pub(in crate::session) mod recovery;
pub(crate) use turn_updates::{TurnUpdate, TurnUpdates};
pub(crate) use threads::ProviderRuntime;
pub(crate) mod threads;
mod steering;
pub mod submission;
pub use forge_provider_api::ServiceTier;
pub use forge_provider_api::submission::{SendConfirmationReceiver, SendTracker};
pub(crate) mod text_generation;
pub(crate) use catalog::ResourceCatalogScope;
pub use catalog::{
    CatalogCapability, McpDefinition, McpStatus, McpToolDefinition, ProviderInput,
    ProviderSessionSettings, ResourceScope, SkillDefinition,
};
pub use forge_provider_api::{
    AgentId, EventScope, ExchangeId, InvocationScope, TaskId, TurnAddress, TurnEvent, TurnId,
};
pub use forge_provider_api::terminal;
pub mod terminal_status;
pub use forge_provider_api::usage;
pub(crate) use steering::{ActiveSteering, SteerCommand, SteeringLane, SteeringTarget};
pub use text_generation::{BACKGROUND_SYSTEM_MESSAGE, TextGeneration};

mod prompt;
pub(crate) use prompt::ProviderPrompt;
mod request;
mod turn_report;
#[cfg(test)]
pub(crate) mod test_support;
pub use forge_provider_api::change::{ProviderChangeKind, ProviderChangeSet, ProviderFileChange};
pub use request::{PromptMode, ProviderForkRequest, ProviderRequest, SubmittedInput};
pub use turn_report::{PlanSubmitRequest, TurnEvidence, TurnMetadata, TurnReport};
pub use forge_provider_api::event::ProviderRuntime as ProviderRuntimeInfo;
pub use forge_provider_api::message;
pub use forge_provider_api::testing::TestMessageContent;
pub use message::MessageClassification;

pub(crate) mod tool_admission;
pub use forge_provider_api::tool::{TextUpdate, ToolDiagnostic, ToolOutcome, ToolStatus};

pub use forge_provider_api::capability::{CapabilityManifest, UnsupportedCapabilityError};

pub use forge_provider_api::model::*;

pub use forge_provider_api::error::ProviderError;
pub use forge_provider_api::event::{
    AdapterActivity, BoundProviderEvent, InstructionRead, ProviderConnectionEvent, ProviderEvent,
    ProviderNoticeSeverity, ProviderUnavailable, ProviderWarning, ProviderWarningKind, ThreadEvent,
    TurnMetadataEvent, WarningScope,
};

pub use forge_thread_identity::{ThreadScope, SessionId, ThreadIdentity, ThreadIdentityError};

use std::sync::{
    Arc,
    atomic::{AtomicU64, Ordering},
};

/// Keep the current queue available while a replacement thread opens.
pub(crate) struct SessionEvents(std::sync::RwLock<Arc<threads::EventQueue>>);

impl SessionEvents {
    pub(super) fn new(events: Arc<threads::EventQueue>) -> Self {
        Self(std::sync::RwLock::new(events))
    }

    pub(crate) fn current(&self) -> Arc<threads::EventQueue> {
        self.0.read().unwrap_or_else(std::sync::PoisonError::into_inner).clone()
    }

    /// Switch queues after the original listener drains.
    pub(crate) fn replace(&self, events: Arc<threads::EventQueue>) {
        *self.0.write().unwrap_or_else(std::sync::PoisonError::into_inner) = events;
    }
}

/// Share the live provider and catalog with the session loop.
pub(crate) struct SessionProvider {
    pub(crate) current: std::sync::RwLock<Arc<crate::session::provider::Provider>>,
    pub(crate) lane: Arc<tokio::sync::RwLock<()>>,
    pub(crate) catalog: tokio::sync::RwLock<crate::session::provider::ProviderSessionSettings>,
    pub(crate) revision: AtomicU64,
}

/// Prevent provider replacement until all users of this snapshot finish.
#[derive(Clone)]
pub(super) struct ProviderReadGuard {
    pub(super) provider: Arc<Provider>,
    _lease: Arc<tokio::sync::OwnedRwLockReadGuard<()>>,
}

impl SessionProvider {
    pub(super) async fn read(&self) -> ProviderReadGuard {
        let lease = self.lane.clone().read_owned().await;
        ProviderReadGuard {
            provider: self.snapshot(),
            _lease: Arc::new(lease),
        }
    }

    /// Keep the reader's place in the lock queue while the session processes other events.
    pub(super) fn start_read(self: &Arc<Self>) -> tokio::task::JoinHandle<ProviderReadGuard> {
        let provider = self.clone();
        tokio::spawn(async move { provider.read().await })
    }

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

/// Report which lock prevented access to provider operation state.
#[derive(Debug, thiserror::Error)]
#[error("{0} lock was poisoned")]
struct ProviderLockError(&'static str);
