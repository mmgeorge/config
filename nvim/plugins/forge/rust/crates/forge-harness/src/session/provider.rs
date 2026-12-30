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
  atomic::{AtomicBool, AtomicU64, Ordering},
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
  current: std::sync::RwLock<Arc<ProviderRuntime>>,
  pub(crate) events: SessionEvents,
  pub(crate) lane: Arc<tokio::sync::RwLock<()>>,
  pub(crate) catalog: tokio::sync::RwLock<crate::session::provider::ProviderSessionSettings>,
  pub(crate) revision: AtomicU64,
  pub(super) configuration_lane: Arc<tokio::sync::Mutex<()>>,
  pub(super) configuration_changed: tokio::sync::Notify,
  configuration_uncertain: AtomicBool,
}

impl SessionProvider {
  /// Bind the provider runtime and event queue to this session.
  pub(super) fn new(
    runtime: Arc<ProviderRuntime>,
    session: &super::SessionDetails,
  ) -> crate::error::Result<Self> {
    let events = runtime.event_queue(&SessionId::from(session.id.as_str()))?;
    let catalog = ProviderSessionSettings::from_session(session)?;
    Ok(Self {
      current: std::sync::RwLock::new(runtime),
      events: SessionEvents::new(events),
      lane: Arc::new(tokio::sync::RwLock::new(())),
      catalog: tokio::sync::RwLock::new(catalog),
      revision: AtomicU64::new(0),
      configuration_lane: Arc::new(tokio::sync::Mutex::new(())),
      configuration_changed: tokio::sync::Notify::new(),
      configuration_uncertain: AtomicBool::new(false),
    })
  }

  pub(super) async fn read(&self) -> ProviderReadGuard {
    let lease = self.lane.clone().read_owned().await;
    ProviderReadGuard {
      provider: self.snapshot(),
      _lease: Arc::new(lease),
    }
  }

  /// Snapshot the native generation that owns this session's thread.
  pub(crate) fn threads(&self) -> Arc<ProviderRuntime> {
    self
      .current
      .read()
      .unwrap_or_else(std::sync::PoisonError::into_inner)
      .clone()
  }

  /// Snapshot the provider paired with the current runtime generation.
  pub(crate) fn snapshot(&self) -> Arc<Provider> {
    self
      .current
      .read()
      .unwrap_or_else(std::sync::PoisonError::into_inner)
      .provider
      .clone()
  }

  /// Check whether the current binding has lost native admission.
  pub(super) fn binding_lost(&self) -> bool {
    self.snapshot().session_lost()
  }

  /// Block further writes until recovery replaces the uncertain binding.
  pub(super) fn mark_configuration_uncertain(&self) {
    self.configuration_uncertain.store(true, Ordering::Release);
    self.configuration_changed.notify_one();
  }

  /// Reject writes while a previous mutation has an unknown outcome.
  pub(super) fn ensure_configuration_certain(&self) -> crate::error::Result<()> {
    crate::error::ensure!(
      !self.configuration_is_uncertain(),
      ProviderError::MutationUnconfirmed
    );
    Ok(())
  }

  pub(crate) fn configuration_is_uncertain(&self) -> bool {
    self.configuration_uncertain.load(Ordering::Acquire)
  }

  /// Allow writes to the replacement binding.
  pub(super) fn clear_configuration_uncertainty(&self) {
    self.configuration_uncertain.store(false, Ordering::Release);
    self.configuration_changed.notify_one();
  }

  /// Install a replacement generation and invalidate previous observations.
  pub(super) fn replace(&self, runtime: Arc<ProviderRuntime>) {
    let mut current = self
      .current
      .write()
      .unwrap_or_else(std::sync::PoisonError::into_inner);
    *current = runtime;
    self.invalidate_reads();
  }

  /// Invalidate observations after an in-place conversation rewind.
  pub(super) fn invalidate_reads(&self) {
    self.revision.fetch_add(1, Ordering::AcqRel);
  }

  pub(super) async fn publish(&self, catalog: crate::session::provider::ProviderSessionSettings) {
    let mut current = self.catalog.write().await;
    *current = catalog;
    self.revision.fetch_add(1, Ordering::AcqRel);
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
