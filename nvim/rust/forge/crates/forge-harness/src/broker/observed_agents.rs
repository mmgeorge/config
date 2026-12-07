//! Route provider diagnostics independently of native child execution.
use super::{AppliedProviderEvent, HarnessBroker, SessionUpdate};
use crate::provider::{HarnessEvent, ScopeOwner};
use anyhow::Result;
use forge_provider_api::ProviderEvent;

impl HarnessBroker {
    /// Reject file effects without a managed assignment.
    pub(super) fn record_observed_host_file_change(
        &mut self,
        _binding: Option<&forge_provider_api::BindingId>,
        _change: &crate::tools::lsp::HostFileChange,
    ) -> Result<()> {
        anyhow::bail!("native child file effect has no managed assignment")
    }

    /// Reject an addressed file effect without a managed assignment.
    pub(super) fn apply_observed_file_change(
        &mut self,
        _binding: &forge_provider_api::BindingId,
        _scope: &crate::provider::InvocationScope,
        _change: &crate::tools::lsp::HostFileChange,
    ) -> Result<AppliedProviderEvent> {
        anyhow::bail!("native child file effect has no managed assignment")
    }

    /// Route provider-level observations on the original session.
    pub(super) fn apply_observed_child(
        &mut self,
        observation: &HarnessEvent,
    ) -> Result<AppliedProviderEvent> {
        anyhow::ensure!(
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
