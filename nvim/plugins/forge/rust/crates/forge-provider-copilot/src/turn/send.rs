//! Account for native sends from writer handoff through acknowledgement.

use super::{TurnLedger, TurnSlot, input_root};
use crate::failure::Result;
use forge_provider_api::{ExecutionError, ProviderError};
use forge_provider_runtime::error::LockUnpoisoned;
use forge_provider_runtime::running_operation;

/// Retain exclusive native execution until the turn reader exits.
pub(crate) struct TurnReaderGuard {
    pub(super) turn: std::sync::Arc<TurnLedger>,
}

impl TurnReaderGuard {
    /// Get the ledger used by the turn reader.
    pub(crate) fn ledger(&self) -> &TurnLedger {
        &self.turn
    }

    /// Track the prompt send until Copilot reports its message ID.
    pub(crate) async fn send_prompt(
        &self,
        submission: forge_provider_api::SubmissionId,
        send: impl Future<Output = Result<String>>,
    ) -> Result<()> {
        let pending = PendingSend::admit(&self.turn, submission, None)?;
        pending.finish(send.await.map(|message_id| (message_id, None)))
    }
}

/// Preserve invocation accounting after its turn reader has been collected.
impl Drop for TurnReaderGuard {
    fn drop(&mut self) {
        if let Ok(mut state) = self.turn.state.lock()
            && let TurnSlot::Active(active) = std::mem::take(&mut state.slot)
        {
            state.slot = TurnSlot::Retained(active);
        }
        self.turn.sends_changed.notify_waiters();
    }
}

/// Release in-flight admission even when the response future is cancelled or panics.
pub(super) struct PendingSend<'a> {
    turn: &'a TurnLedger,
    submission: forge_provider_api::SubmissionId,
    completed: bool,
}

impl<'a> PendingSend<'a> {
    /// Count a send before I/O without holding the admission lock across the SDK reply.
    pub(super) fn admit(
        turn: &'a TurnLedger,
        submission: forge_provider_api::SubmissionId,
        expected_scope: Option<&forge_provider_api::InvocationScope>,
    ) -> Result<Self> {
        let mut state = turn
            .state
            .lock()
            .map_err(|_| crate::CopilotError::Rejected("Copilot turn lock poisoned".into()))?;
        let Some(scope) = state.slot.scope() else {
            return Err(ProviderError::InputNotConsumed(None).into());
        };
        if expected_scope.is_some_and(|expected| scope != expected) {
            return Err(forge_provider_api::ProviderError::from(
                forge_provider_api::ProviderOperationError::new(
                    forge_provider_api::ProviderOperation::TurnSteer,
                    forge_provider_api::ProviderErrorKind::WrongInvocation,
                ),
            )
            .into());
        }
        if state.cancelled {
            return Err(ProviderError::Cancelled.into());
        }
        if state.terminal_event.is_some() {
            return Err(forge_provider_api::ProviderError::InputNotConsumed(None).into());
        }
        state.pending_sends += 1;
        Ok(Self {
            turn,
            submission,
            completed: false,
        })
    }

    /// Record native acceptance or release the pending send with its failure.
    pub(super) fn finish(self, reply: Result<(String, Option<String>)>) -> Result<()> {
        match reply {
            Ok((message_id, steer_prompt)) => self.accept(message_id, steer_prompt),
            Err(error) => Err(self.fail(error)),
        }
    }

    fn accept(mut self, message_id: String, steer_prompt: Option<String>) -> Result<()> {
        if message_id.is_empty() {
            let failure = ProviderError::Execution(ExecutionError::InvalidRequiredEvent);
            self.release(failure.clone());
            return Err(failure.into());
        }
        let mut state = self
            .turn
            .state
            .lock()
            .map_err(|_| crate::CopilotError::Rejected("Copilot turn lock poisoned".into()))?;
        if let Some(prompt) = steer_prompt {
            // The native user event may arrive before the send acknowledgement.
            if state
                .input_turns
                .get(&message_id)
                .and_then(|input| input_root(&state.root_turns, input))
                .is_none()
            {
                state.steer_prompts.insert(message_id.clone(), prompt);
            }
        }
        state
            .accepted_submissions
            .insert(message_id.clone(), self.submission.clone());
        state.accepted_inputs.insert(message_id);
        state.pending_sends -= 1;
        self.completed = true;
        drop(state);
        self.turn.sends_changed.notify_waiters();
        Ok(())
    }

    /// Release the send and retain a failure only when native acceptance is uncertain.
    fn fail(mut self, error: crate::CopilotError) -> crate::CopilotError {
        if matches!(
            error.provider(),
            Some(ProviderError::InputNotConsumed(None))
        ) || running_operation::unchanged()
        {
            self.reject();
            return error;
        }
        let failure = error
            .provider()
            .cloned()
            .unwrap_or(ProviderError::Execution(
                ExecutionError::InvalidRequiredEvent,
            ));
        self.release(failure);
        error
    }

    fn reject(mut self) {
        let mut state = self
            .turn
            .state
            .lock()
            .expect("Copilot send accounting lock is not poisoned");
        state.pending_sends -= 1;
        self.completed = true;
        drop(state);
        self.turn.sends_changed.notify_waiters();
    }

    fn release(&mut self, failure: ProviderError) {
        if self.completed {
            return;
        }
        let mut state = self.turn.state.lock_unpoisoned();
        state.pending_sends -= 1;
        state.send_failure.get_or_insert(failure);
        self.completed = true;
        drop(state);
        self.turn.sends_changed.notify_waiters();
    }
}

impl Drop for PendingSend<'_> {
    fn drop(&mut self) {
        self.release(ProviderError::Execution(ExecutionError::EventStreamClosed));
    }
}
