pub mod approval;
mod approval_choices;
pub(crate) mod approval_timeout;
mod catalog;
pub(crate) use catalog::parse_user_input;
pub(crate) use catalog::select_model_settings;
pub use compaction::Compaction;
pub use compaction::CompactionContext;
pub use compaction::CompactionCost;
pub use compaction::CompactionResult;
pub use compaction::CompactionState;
pub use compaction::CompactionUsage;
pub use forge_provider_api::compaction;
pub(crate) type ProviderCompactionRequest =
    forge_provider_api::compaction::ProviderCompactionRequest<ProviderRequest>;
mod bindings;
pub use bindings::Provider;
mod accepted_context;
mod interrupt;
pub(crate) use interrupt::NativeInterrupt;
pub(crate) use interrupt::interrupt_ownership_failure;
pub(crate) mod processes;
mod session_opening;
pub(crate) use bindings::SettingsChange;
pub(crate) use bindings::ThreadConfiguration;
pub(crate) use bindings::ThreadSettings;
mod callback_request;
pub(crate) use callback_request::CallbackReply;
pub(crate) use callback_request::CallbackRequest;
pub mod events;
pub(crate) use events::HarnessEvent;
pub(crate) use events::HarnessEventSink;
pub(crate) use events::NativeEventSource;
mod host_event;
pub(crate) use forge_provider_bindings::ownership::ChildAgentBinding;
pub use forge_provider_bindings::ownership::NativeBindingStatus;
pub use host_event::*;

pub(crate) mod lifecycle_error;
pub(crate) mod mcp;
pub mod mock_response;
pub(crate) mod operation;
pub(in crate::session) mod recovery;
pub mod retry;
mod turn_callbacks;
mod turn_updates;
pub(crate) use threads::ProviderRuntime;
pub(crate) use turn_updates::TurnUpdate;
pub(crate) use turn_updates::TurnUpdates;
mod steering;
pub(crate) mod submission;
pub(crate) mod threads;
pub use forge_provider_api::ServiceTier;
pub use forge_provider_api::submission::SendConfirmationReceiver;
pub(crate) use forge_provider_api::submission::SendTracker;
pub(crate) mod text_generation;
pub use catalog::McpDefinition;
pub use catalog::McpStatus;
pub use catalog::McpToolDefinition;
pub use catalog::ProviderInput;
pub(crate) use catalog::ProviderSessionSettings;
pub(crate) use catalog::ResourceCatalogScope;
pub(crate) use catalog::ResourceScope;
pub(crate) use catalog::SkillDefinition;
pub(crate) use forge_provider_api::EventScope;
pub use forge_provider_api::ExchangeId;
pub use forge_provider_api::InvocationScope;
pub use forge_provider_api::TaskId;
pub(crate) use forge_provider_api::TurnAddress;
pub use forge_provider_api::TurnEvent;
pub(crate) use forge_provider_api::TurnId;
pub use forge_provider_api::terminal;
pub(crate) mod terminal_status;
pub(crate) use steering::ActiveSteering;
pub(crate) use steering::SteerCommand;
pub(crate) use steering::SteeringLane;
pub(crate) use steering::SteeringTarget;
pub use text_generation::TextGeneration;

mod prompt;
pub(crate) use prompt::ProviderPrompt;
mod request;
#[cfg(test)]
pub mod test_support;
mod turn_report;
pub use forge_provider_api::change::ProviderChangeKind;
pub use forge_provider_api::change::ProviderChangeSet;
pub use forge_provider_api::change::ProviderFileChange;
pub(crate) use forge_provider_api::event::ProviderRuntime as ProviderRuntimeInfo;
pub use forge_provider_api::message;
pub use forge_provider_api::testing::TestMessageContent;
pub(crate) use request::PromptMode;
pub(crate) use request::ProviderForkRequest;
pub(crate) use request::ProviderRequest;
pub(crate) use turn_report::PlanSubmitRequest;
pub(crate) use turn_report::TurnMetadata;
pub(crate) use turn_report::TurnReport;

pub(crate) mod tool_admission;
pub use forge_provider_api::tool::TextUpdate;
pub use forge_provider_api::tool::ToolDiagnostic;
pub use forge_provider_api::tool::ToolOutcome;
pub use forge_provider_api::tool::ToolStatus;

pub use forge_provider_api::model::*;

pub(crate) use forge_provider_api::error::ProviderError;
pub use forge_provider_api::event::AdapterActivity;
pub use forge_provider_api::event::InstructionRead;
pub use forge_provider_api::event::ProviderConnectionEvent;
pub use forge_provider_api::event::ProviderEvent;
pub use forge_provider_api::event::ProviderNoticeSeverity;
pub use forge_provider_api::event::ProviderUnavailable;
pub use forge_provider_api::event::ProviderWarning;
pub use forge_provider_api::event::ProviderWarningKind;
pub use forge_provider_api::event::ThreadEvent;
pub use forge_provider_api::event::TurnMetadataEvent;
pub use forge_provider_api::event::WarningScope;

pub use forge_thread_identity::SessionId;
pub use forge_thread_identity::ThreadIdentity;
pub(crate) use forge_thread_identity::ThreadIdentityError;
pub use forge_thread_identity::ThreadScope;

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
        self.0
            .read()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone()
    }

    /// Switch queues after the original listener drains.
    pub(crate) fn replace(&self, events: Arc<threads::EventQueue>) {
        *self
            .0
            .write()
            .unwrap_or_else(std::sync::PoisonError::into_inner) = events;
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
