//! Reduce admitted input attempts and the sole native turn completion.

mod cleanup;
mod inbox;
mod runtime;
pub(crate) use cleanup::{
    CleanupError, CleanupJoinFailure, CleanupWorkFailure, CleanupWorkKind, RetainedCleanupFailure,
};
pub(crate) use inbox::{
    NativeAvailabilityReceipt, ObservationEnd, SessionInboxClaim, SessionObservationInbox,
};
pub(crate) use runtime::{
    ContinuationAttempt, ExchangeCollection, HostEffectAdmission, HostEffectGuard, HostEffectId,
    HostEffectKind, HostEffectOutput, NativeReady, OwnerCloseReason, RegistryError,
    ResultEffectAdmission, SessionExecution, SessionExecutionRegistry, SettlementCell,
    SettlementCheckout, SettlementError,
};

use super::InvocationScope;
pub(crate) use forge_provider_bridge::session_execution::{
    DeliveryState, ExecutionReadiness, ExecutionState,
};

/// Deliver original-owner activity or an actually committed input receipt to the session owner.
#[derive(Clone, Debug)]
pub enum OwnerObservation {
    /// Apply native or host activity through its canonical reducer.
    Event(super::HarnessEvent),
    /// Persist a committed physical child effect independently of native or foreground lifetimes.
    HostFileChange {
        binding_id: forge_provider_api::BindingId,
        scope: InvocationScope,
        change: crate::tools::lsp::HostFileChange,
    },
    /// Apply input presentation only after the original provider acceptance succeeded.
    InputAcceptance {
        scope: InvocationScope,
        receipt: std::sync::Arc<super::submission::Submission>,
        presentation: InputPresentation,
    },
}
impl OwnerObservation {
    /// Append `following` to this observation when both are adjacent output for one native item.
    ///
    /// Output deltas queue faster than the owner publishes them while a publication is in
    /// flight. Merging neighbours there keeps the owner's work proportional to the publication
    /// rate. The merged observation takes the later publication position.
    pub fn coalesce_output(&mut self, following: &OwnerObservation) -> bool {
        let (
            Self::Event(super::HarnessEvent::Native {
                source,
                scope,
                event,
            }),
            Self::Event(super::HarnessEvent::Native {
                source: following_source,
                scope: following_scope,
                event: following_event,
            }),
        ) = (self, following)
        else {
            return false;
        };
        if source.binding_id != following_source.binding_id
            || scope != following_scope
            || !event.coalesce_output(following_event)
        {
            return false;
        }
        source.sequence = following_source.sequence;
        true
    }

    /// Queue `observation`, merging it into the last queued output delta where it continues it.
    pub fn retain_in(queue: &mut std::collections::VecDeque<Self>, observation: Self) {
        if queue
            .back_mut()
            .is_some_and(|last| last.coalesce_output(&observation))
        {
            return;
        }
        queue.push_back(observation);
    }

    /// Get the immutable owner captured before input dispatch or event publication.
    pub fn scope(&self) -> super::EventScope {
        match self {
            Self::Event(event) => event.scope().clone(),
            Self::InputAcceptance { scope, .. } | Self::HostFileChange { scope, .. } => {
                scope.clone().into()
            }
        }
    }
    /// Measure only serializable observations without exposing receipt capabilities to diagnostics.
    pub(crate) fn encoded_event_bytes(&self) -> Option<usize> {
        match self {
            Self::Event(event) => serde_json::to_vec(event).ok().map(|encoded| encoded.len()),
            Self::HostFileChange { change, .. } => {
                serde_json::to_vec(change).ok().map(|encoded| encoded.len())
            }
            Self::InputAcceptance { .. } => None,
        }
    }
    /// Get the native timestamp without assigning lifecycle meaning to host receipts.
    pub fn observed_at_ms(&self, fallback: i64) -> i64 {
        match self {
            Self::Event(event) => event.observed_at_ms(fallback),
            Self::InputAcceptance { .. } | Self::HostFileChange { .. } => fallback,
        }
    }
}

pub use forge_exchange::input::AcceptedInputDelivery;

/// Preserve the user-visible role of an accepted input independently of provider notifications.
#[derive(Clone, Debug)]
pub enum InputPresentation {
    /// Append typed input delivered to the original active exchange.
    Message {
        turn: forge_provider_api::forge::TurnInput,
        text: String,
        delivery: AcceptedInputDelivery,
    },
    /// Append the accepted workflow entry and its original instruction.
    TaskStarted {
        start: crate::exchange::TaskStart,
        prompt: String,
    },
}
