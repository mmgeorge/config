pub mod approval;
mod approval_choices;
pub(crate) mod approval_timeout;
mod catalog;
pub(crate) use catalog::{parse_user_input, select_model_settings};
pub use {
  compaction::{
    Compaction, CompactionContext, CompactionCost, CompactionResult, CompactionState,
    CompactionUsage,
  },
  forge_provider_api::compaction,
};
pub(crate) type ProviderCompactionRequest =
  forge_provider_api::compaction::ProviderCompactionRequest<ProviderRequest>;
mod bindings;
pub use bindings::Provider;
mod accepted_context;
mod interrupt;
pub(crate) use interrupt::{NativeInterrupt, interrupt_ownership_failure};
pub(crate) mod processes;
mod session_opening;
pub(crate) use bindings::{SettingsChange, ThreadConfiguration, ThreadSettings};
mod callback_request;
pub(crate) use callback_request::{CallbackReply, CallbackRequest};
pub mod events;
pub(crate) use events::{HarnessEvent, HarnessEventSink, NativeEventSource};
mod host_event;
pub(crate) use forge_provider_bindings::ownership::ChildAgentBinding;
pub use {forge_provider_bindings::ownership::NativeBindingStatus, host_event::*};

pub(crate) mod lifecycle_error;
pub(crate) mod mcp;
pub mod mock_response;
pub(crate) mod operation;
pub(in crate::session) mod recovery;
pub mod retry;
mod turn_callbacks;
mod turn_updates;
pub(crate) use {
  threads::ProviderRuntime,
  turn_updates::{TurnUpdate, TurnUpdates},
};
mod steering;
pub(crate) mod submission;
pub(crate) mod threads;
pub(crate) use forge_provider_api::submission::SendTracker;
pub use forge_provider_api::{ServiceTier, submission::SendConfirmationReceiver};
pub(crate) mod text_generation;
pub use {
  catalog::{McpDefinition, McpStatus, McpToolDefinition, ProviderInput},
  forge_provider_api::{ExchangeId, InvocationScope, TaskId, TurnEvent, terminal},
};
pub(crate) use {
  catalog::{ProviderSessionSettings, ResourceCatalogScope, ResourceScope, SkillDefinition},
  forge_provider_api::{EventScope, TurnAddress, TurnId},
};
pub(crate) mod terminal_status;
pub(crate) use steering::{ActiveSteering, SteerCommand, SteeringLane, SteeringTarget};
pub use text_generation::TextGeneration;

mod prompt;
pub(crate) use prompt::ProviderPrompt;
mod request;
#[cfg(test)]
pub mod test_support;
mod turn_report;
pub use forge_provider_api::{
  change::{ProviderChangeKind, ProviderChangeSet, ProviderFileChange},
  message,
  testing::TestMessageContent,
};
pub(crate) use {
  forge_provider_api::event::ProviderRuntime as ProviderRuntimeInfo,
  request::{PromptMode, ProviderForkRequest, ProviderRequest},
  turn_report::{PlanSubmitRequest, TurnMetadata, TurnReport},
};

pub(crate) mod tool_admission;
use std::sync::{
  Arc,
  atomic::{AtomicU64, Ordering},
};
pub(crate) use {
  forge_provider_api::error::ProviderError, forge_thread_identity::ThreadIdentityError,
};
pub use {
  forge_provider_api::{
    event::{
      AdapterActivity, InstructionRead, ProviderConnectionEvent, ProviderEvent,
      ProviderNoticeSeverity, ProviderUnavailable, ProviderWarning, ProviderWarningKind,
      ThreadEvent, TurnMetadataEvent, WarningScope,
    },
    model::*,
    tool::{TextUpdate, ToolDiagnostic, ToolOutcome, ToolStatus},
  },
  forge_thread_identity::{SessionId, ThreadIdentity, ThreadScope},
};

/// Keep the current queue available while a replacement thread opens.
pub(crate) struct SessionEvents(std::sync::RwLock<Arc<threads::EventQueue>>);

impl SessionEvents {
  fn new(events: Arc<threads::EventQueue>) -> Self {
    Self(std::sync::RwLock::new(events))
  }

  pub(crate) fn current(&self) -> Arc<threads::EventQueue> {
    self
      .0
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

/// Share the live provider, its event queue, and catalog with the session loop.
pub(crate) struct SessionProvider {
  pub(crate) current: std::sync::RwLock<Arc<crate::session::provider::Provider>>,
  pub(crate) events: SessionEvents,
  pub(super) diagnostics: super::service::EventEmitter<Self>,
  pub(crate) lane: Arc<tokio::sync::RwLock<()>>,
  pub(crate) catalog: tokio::sync::RwLock<crate::session::provider::ProviderSessionSettings>,
  pub(crate) revision: AtomicU64,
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
    self
      .current
      .read()
      .unwrap_or_else(std::sync::PoisonError::into_inner)
      .clone()
  }

  /// Check whether the current binding has lost native admission.
  pub(crate) fn binding_lost(&self) -> bool {
    self.snapshot().session_lost()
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

impl super::service::Service for SessionProvider {
  type Event<'a> = super::event::ProviderDiagnostic<'a>;
  type Resources<'a> = (&'a ProviderRuntime, &'a super::SessionInfo);

  fn install(
    context: &super::service::ServiceContext<'_, Self>,
    (runtime, session): Self::Resources<'_>,
  ) -> crate::error::Result<Arc<Self>> {
    let events = runtime.event_queue(&SessionId::from(session.id.as_str()))?;
    let catalog = ProviderSessionSettings::from_session(session)?;
    Ok(Arc::new(Self {
      current: std::sync::RwLock::new(runtime.provider.clone()),
      events: SessionEvents::new(events),
      diagnostics: context.events(),
      lane: Arc::new(tokio::sync::RwLock::new(())),
      catalog: tokio::sync::RwLock::new(catalog),
      revision: AtomicU64::new(0),
    }))
  }
}

/// Prevent provider replacement until all users of this snapshot finish.
#[derive(Clone)]
pub(super) struct ProviderReadGuard {
  pub(super) provider: Arc<Provider>,
  _lease: Arc<tokio::sync::OwnedRwLockReadGuard<()>>,
}

/// Report which lock prevented access to provider operation state.
#[derive(Debug, thiserror::Error)]
#[error("{0} lock was poisoned")]
struct ProviderLockError(&'static str);
