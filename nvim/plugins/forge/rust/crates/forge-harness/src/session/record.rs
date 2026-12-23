use super::*;

pub(crate) trait ExchangeObservation {
    /// Apply fixture observations through the same original-owner reducers.
    #[cfg(test)]
    fn observe_event(
        &mut self,
        event: &crate::session::provider::HarnessEvent,
        now_ms: i64,
    ) -> crate::error::Result<bool>;
    /// Keep host policy transitions separate from native turn lifecycle evidence.
    fn observe_host_event(
        &mut self,
        scope: &crate::session::provider::EventScope,
        event: &crate::session::provider::HostEvent,
        now_ms: i64,
    ) -> crate::error::Result<bool>;
}

impl ExchangeObservation for Exchange {
    #[cfg(test)]
    fn observe_event(
        &mut self,
        event: &crate::session::provider::HarnessEvent,
        now_ms: i64,
    ) -> crate::error::Result<bool> {
        match event {
            crate::session::provider::HarnessEvent::Native { scope, event, .. } => {
                let event = event.as_ref();
                self.observe_provider_event(scope, event, now_ms).map_err(
                    |error: forge_exchange::ExchangeError| crate::HarnessError::from(error),
                )
            }
            crate::session::provider::HarnessEvent::Host { scope, event } => {
                self.observe_host_event(scope, event, now_ms)
            }
        }
    }

    fn observe_host_event(
        &mut self,
        scope: &crate::session::provider::EventScope,
        event: &crate::session::provider::HostEvent,
        now_ms: i64,
    ) -> crate::error::Result<bool> {
        use crate::session::provider::{HostEvent, PermissionApprovalEvent, RetryEvent};
        if !self.owns_scope(scope) {
            return Ok(false);
        }
        match event {
            HostEvent::RetryUpdated {
                thread_id,
                turn_id,
                event,
            } => {
                let address = crate::session::provider::TurnAddress {
                    scope: scope.invocation().expect("validated scope").clone(),
                    thread_id: thread_id.clone(),
                    turn_id: turn_id.clone(),
                };
                if self.state() != ExchangeState::Running || !self.has_turn(&address) {
                    return Ok(false);
                }
                self.provider_retry = match event {
                    RetryEvent::Scheduled(retry) => Some(retry.clone()),
                    RetryEvent::Cleared => None,
                };
            }
            HostEvent::PermissionApproval {
                event:
                    event @ (PermissionApprovalEvent::Resolved(_)
                    | PermissionApprovalEvent::Cancelled(_)),
                ..
            } => {
                if !self.retain_approval_terminal(event)? {
                    return Ok(false);
                }
            }
            HostEvent::SkillRead {
                thread_id,
                turn_id,
                read,
                ..
            } => {
                let address = crate::session::provider::TurnAddress {
                    scope: scope.invocation().expect("validated scope").clone(),
                    thread_id: thread_id.clone(),
                    turn_id: turn_id.clone(),
                };
                return Ok(matches!(
                    self.edit(&address.scope)?.apply_read(
                        &address,
                        forge_exchange::ReadEvidence::Skills(read),
                        now_ms,
                        |_, _| Ok::<_, forge_exchange::ExchangeError>(true),
                    )?,
                    ExchangeChange::Read { .. }
                ));
            }
            // The session state owns pending approvals, grants, capability adoption, and
            // host failure presentation; none of them changes persisted exchange content.
            HostEvent::PermissionApproval {
                event: PermissionApprovalEvent::Requested(_),
                ..
            }
            | HostEvent::DirectoryAccessGranted(_)
            | HostEvent::CapabilitiesNegotiated { .. }
            | HostEvent::Failure { .. } => return Ok(false),
        }
        self.metrics.observe_elapsed(self.elapsed(now_ms));
        Ok(true)
    }
}
