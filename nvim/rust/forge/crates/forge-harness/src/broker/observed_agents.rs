//! Route provider diagnostics independently of native child execution.
use super::{AppliedProviderEvent, HarnessBroker, SessionUpdate};
use crate::error::Result;
use crate::provider::{HarnessEvent, ScopeOwner};
use forge_provider_api::ProviderEvent;

impl HarnessBroker {
    /// Route provider-level observations on the original session.
    pub(super) fn apply_observed_child(
        &mut self,
        observation: &HarnessEvent,
    ) -> Result<AppliedProviderEvent> {
        crate::error::ensure!(
            observation.scope().owner().session_id().as_str() == self.session.id,
            "provider event crosses original session ownership"
        );
        match observation {
            HarnessEvent::Native { event, .. }
                if matches!(event.as_ref(), ProviderEvent::Provider { .. }) =>
            {
                Ok(SessionUpdate::from_observation(observation)
                    .map_or(AppliedProviderEvent::None, AppliedProviderEvent::Update))
            }
            HarnessEvent::Native { .. } | HarnessEvent::Host { .. } => {
                Ok(AppliedProviderEvent::None)
            }
        }
    }

    /// Publish a provider-level observation received while the session is idle.
    pub(super) fn observe_child_session_event(
        &mut self,
        observation: &HarnessEvent,
    ) -> Result<Vec<super::SessionEvent>> {
        let effect = self.apply_observed_child(observation)?;
        Ok(self.prepare_provider_delivery(effect)?.events)
    }
}
