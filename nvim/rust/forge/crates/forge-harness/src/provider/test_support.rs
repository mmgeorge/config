mod collect;
pub(crate) use collect::ProviderTestSession;
pub(crate) use forge_provider_fixtures::{
    EventFixtureProvider, activity, address, message, native_result, wait_gate,
};

use std::{path::Path, sync::Arc};

use super::ProviderEvent;

/// Attach a fixture adapter to the bridge backed by the host's own history and permissions.
pub(crate) fn host_fixture_provider(
    root: &Path,
    permissions: Arc<super::approval::PermissionCoordinator>,
    trace: Arc<forge_trace::TraceStore>,
    native: Arc<EventFixtureProvider>,
) -> Arc<super::Provider> {
    Arc::new(super::Provider::new(
        forge_provider_fixtures::catalog(),
        native.registration(),
        permissions,
        trace,
        root.to_owned(),
    ))
}

/// Render one turn input as a single-channel provider sees it: its own `<forge>` block, then the
/// user's words. Fixtures match on this text.
pub(crate) fn input_text(input: &forge_provider_api::forge::TurnInput) -> String {
    let user = match input.user_input() {
        Some(forge_provider_api::PromptInput::Text(text)) => text.clone(),
        Some(forge_provider_api::PromptInput::Skill { name, arguments }) => {
            format!("/{name} {arguments}")
        }
        None => String::new(),
    };
    [forge_provider_api::forge::input_block(input), user]
        .into_iter()
        .filter(|part| !part.is_empty())
        .collect::<Vec<_>>()
        .join("\n")
}

/// Use registry-advertised capabilities for normalized lifecycle fixtures.
pub(crate) fn fixture_capability() -> super::ProviderCapability {
    let id = forge_provider_fixtures::catalog()
        .nonselectable_id()
        .expect("registry has a test provider");
    forge_provider_fixtures::catalog()
        .resolve(&id)
        .expect("test provider is registered")
        .capability
}

/// Classify a fixture's host filesystem failure without leaking its raw payload into events.
pub(crate) fn io_failure(error: std::io::Error) -> super::ProviderError {
    super::lifecycle_error::classify_source(
        forge_provider_api::ProviderOperation::TurnStart,
        &error,
    )
}

pub(crate) enum FixtureBatch {
    Observation(Box<super::session_execution::OwnerObservation>),
    Observations(Vec<super::session_execution::OwnerObservation>),
    Event(Box<ProviderEvent>),
    Sequence(Vec<ProviderEvent>),
}

impl From<super::session_execution::OwnerObservation> for FixtureBatch {
    /// Retain an already scoped host owner observation without translating it into native activity.
    fn from(event: super::session_execution::OwnerObservation) -> Self {
        Self::Observation(Box::new(event))
    }
}
impl From<Vec<super::session_execution::OwnerObservation>> for FixtureBatch {
    /// Preserve ordered host owner observations in one reducer fixture batch.
    fn from(event: Vec<super::session_execution::OwnerObservation>) -> Self {
        Self::Observations(event)
    }
}
impl From<ProviderEvent> for FixtureBatch {
    fn from(event: ProviderEvent) -> Self {
        Self::Event(Box::new(event))
    }
}

impl From<Vec<ProviderEvent>> for FixtureBatch {
    fn from(event: Vec<ProviderEvent>) -> Self {
        Self::Sequence(event)
    }
}

pub(crate) use forge_provider_runtime::test_fixtures::completed_turn;

/// Supply explicit deterministic provenance for reducer fixtures without claiming live native delivery.
pub(crate) fn native_event(
    scope: impl Into<super::EventScope>,
    event: ProviderEvent,
) -> super::HarnessEvent {
    static FIXTURE_SEQUENCE: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(1);
    let sequence = FIXTURE_SEQUENCE.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    super::HarnessEvent::Native {
        source: super::NativeEventSource {
            binding_id: forge_provider_api::BindingId::new("fixture-binding")
                .expect("static fixture identity is nonempty"),
            sequence: forge_provider_api::EventSequence::new(sequence),
        },
        scope: scope.into(),
        event: Box::new(event),
    }
}
