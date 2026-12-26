//! Decide whether a claimed input can still be sent.

use std::sync::Arc;

use crate::history::pending_messages::PendingMessage;
use crate::session::{
    command::InputRevision,
    failure::OperationError,
    input::{
        InputKind, InputKindExt as _, InputMatch, InputMessage, InputStatus, InputUpdate,
        submissions::{
            self, InputAbandonment, InputOutcome, InputSendResult, InputSubmissionError,
            InputSubmissions,
        },
    },
    services::SessionServices,
};

/// One revision of an input, claimed so that nothing else sends it.
pub(in crate::session) struct QueuedInput {
    pub(in crate::session) input: InputRevision,
    pub(super) message: InputMessage,
    pub(super) pending: Option<Arc<PendingMessage>>,
    /// Send to the running turn instead of starting one.
    pub(super) steering: bool,
}

impl QueuedInput {
    pub(super) fn direct_source(&self) -> bool {
        self.pending.is_some()
            || self.message.route().is_none()
                && (self.message.kind.task_input().is_some()
                    || matches!(
                        self.message.kind,
                        InputKind::Clarification { .. }
                            | InputKind::Question { .. }
                            | InputKind::GoalChanged { .. }
                    ))
    }

    /// Check whether the input has something to send, beyond settings.
    pub(super) fn has_content(&self) -> bool {
        self.pending.is_some()
            || !self.message.text.trim().is_empty()
            || !self.message.attachments.is_empty()
    }

    /// Fail the original attempt if registered, or the input revision claimed before sending.
    pub(in crate::session) fn record_failure(
        &self,
        reason: String,
        submissions: &mut InputSubmissions,
        services: &SessionServices,
    ) -> Result<Option<InputUpdate>, InputSubmissionError> {
        if let Some(id) = submissions.registered_input(&self.input) {
            return submissions.apply(
                &id,
                InputOutcome::Settled {
                    result: InputSendResult::Failed(reason),
                    unsent_steer: false,
                },
                services,
            );
        }
        let update = services
            .view
            .input
            .set_status_if_current(
                self.input.id.as_str(),
                InputMatch::Claimed(self.input.revision),
                Some(InputStatus::Failed),
                None,
                Some(reason),
            )
            .map_err(InputSubmissionError::Queue)?;
        if self.direct_source() {
            submissions::pause_task(services, &self.message.kind)?;
        }
        Ok(update)
    }

    /// Check whether the session can still send this input.
    pub(super) fn interruption(
        &self,
        services: &SessionServices,
        session_closing: bool,
    ) -> Result<Option<InputAbandonment>, OperationError> {
        let direct = self.direct_source();
        if self.steering
            && let Some(reason) = self.steering_block_reason(services, direct)?
        {
            return Ok(Some(reason));
        }
        let suspended = if direct {
            false
        } else {
            let (status, suspended) = services
                .view
                .input
                .status(self.input.id.as_str())
                .map_err(OperationError::Domain)?;
            if status != Some(InputStatus::Sending) {
                return Ok(Some(InputAbandonment::Superseded));
            }
            suspended
        };
        if *services.cancellation.subscribe().borrow() {
            return Ok(Some(InputAbandonment::Cancelled));
        }
        if session_closing || suspended && !self.message.kind.runs_while_queue_paused() {
            return Ok(Some(InputAbandonment::ReturnToQueue));
        }
        if !self.steering
            && !services
                .can_send(&self.message, direct)
                .map_err(OperationError::Domain)?
        {
            return Ok(Some(InputAbandonment::Superseded));
        }
        Ok(None)
    }

    /// Detect steering deferral without failing or discarding a provably unsent draft.
    fn steering_block_reason(
        &self,
        services: &SessionServices,
        direct: bool,
    ) -> Result<Option<InputAbandonment>, OperationError> {
        if !services
            .can_send(&self.message, direct)
            .map_err(OperationError::Domain)?
        {
            return Ok(Some(InputAbandonment::Superseded));
        }
        let suspended = !direct
            && !self.message.kind.runs_while_queue_paused()
            && services
                .view
                .input
                .is_suspended()
                .map_err(OperationError::Domain)?;
        Ok((suspended
            || *services.cancellation.subscribe().borrow()
            || services.view.session_cache.configuration_is_uncertain())
        .then_some(InputAbandonment::ReturnToQueue))
    }
}
