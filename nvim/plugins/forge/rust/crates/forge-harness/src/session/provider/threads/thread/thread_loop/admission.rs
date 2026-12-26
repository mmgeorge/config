//! Decide whether a turn may still start after a Stop.

use crate::session::provider::lifecycle_error::turn_protocol_error;
use std::collections::{HashMap, HashSet};
use std::sync::Arc;

use forge_provider_api::{ProviderErrorKind, ProviderOperation};

use crate::session::provider::submission::{
    Submission, SubmissionRecord, SubmissionRetirement, SubmissionStatus,
};
use crate::session::provider::{
    ExchangeId, InvocationScope, ProviderError, ThreadIdentity, ThreadScope,
};

use super::super::{AdmittedInvocationMap, ExchangeCollection, SendAttempt};

/// Track the turns that started, the turns Stop prevented and the exchanges it fenced.
pub(super) struct InputAdmission {
    /// Pending messages included by each started turn, shared with the thread handle.
    admitted: Arc<AdmittedInvocationMap>,
    /// Turns that must never start, including those whose start has yet to arrive.
    stopped: HashSet<InvocationScope>,
    /// Exchanges that may not start another turn until Stop finishes collecting.
    fences: HashMap<ExchangeId, Arc<InvocationScope>>,
    /// Newest turn of each exchange. Stop can name an earlier one, because a follow-up receives
    /// its ID inside this thread.
    latest: HashMap<ExchangeId, InvocationScope>,
}

impl InputAdmission {
    /// Retain the snapshot shared with the thread handle.
    pub(super) fn new(admitted: Arc<AdmittedInvocationMap>) -> Self {
        Self {
            admitted,
            stopped: HashSet::new(),
            fences: HashMap::new(),
            latest: HashMap::new(),
        }
    }

    /// Claim the send attempt for a turn that is about to start.
    ///
    /// Refusing the turn also retires its input, so nothing can send it later.
    pub(super) fn claim(
        &mut self,
        thread: &ThreadIdentity,
        scope: &InvocationScope,
        receipt: &Arc<Submission>,
        record: &SubmissionRecord,
        pending_message_ids: &Arc<[String]>,
    ) -> Result<SendAttempt, ProviderError> {
        if &scope.thread() != thread || &record.request.thread()? != thread {
            return Err(wrong_invocation());
        }
        let attempt = SendAttempt {
            submission: receipt.clone(),
            attempt_id: record.attempt_id.clone(),
        };
        if self.stopped.contains(scope) || self.is_fenced(&scope.exchange_id) {
            retire(&attempt)?;
            self.stopped.insert(scope.clone());
            return Err(ProviderError::Cancelled);
        }
        match record.send_state {
            SubmissionStatus::Prepared => {}
            SubmissionStatus::Cancelled => {
                self.stopped.insert(scope.clone());
                return Err(ProviderError::Cancelled);
            }
            SubmissionStatus::Sending
            | SubmissionStatus::Accepted
            | SubmissionStatus::Discarded => return Err(ProviderError::MutationUnconfirmed),
        }
        let mut admitted = self.admitted.lock().map_err(|_| turn_protocol_error())?;
        if admitted.contains_key(scope) {
            return Err(wrong_invocation());
        }
        admitted.insert(scope.clone(), Arc::clone(pending_message_ids));
        self.latest.insert(scope.exchange_id.clone(), scope.clone());
        Ok(attempt)
    }

    /// Fence the exchange at its newest turn and return the proof needed to resume it.
    pub(super) fn install_fence(&mut self, scope: &InvocationScope) -> ExchangeCollection {
        let started = self
            .admitted
            .lock()
            .is_ok_and(|admitted| admitted.contains_key(scope));
        let newest = if started {
            self.latest.get(&scope.exchange_id).unwrap_or(scope)
        } else {
            scope
        };
        let fence = Arc::new(newest.clone());
        self.fences
            .insert(scope.exchange_id.clone(), Arc::clone(&fence));
        ExchangeCollection {
            fence,
            thread_admissions: Arc::downgrade(&self.admitted),
        }
    }

    /// Check that no later Stop replaced the fence this collection belongs to.
    pub(super) fn collection_is_current(&self, collection: &ExchangeCollection) -> bool {
        self.fences
            .get(&collection.fence.exchange_id)
            .is_some_and(|fence| Arc::ptr_eq(fence, &collection.fence))
    }

    /// Allow subsequent dispatch after verified collection or a new request.
    pub(super) fn clear_fence(&mut self, exchange: &ExchangeId) {
        self.fences.remove(exchange);
    }

    /// Get whether Stop prevents further dispatch within this exchange.
    pub(super) fn is_fenced(&self, exchange: &ExchangeId) -> bool {
        self.fences.contains_key(exchange)
    }

    /// Prevent a turn from starting, even when its start has yet to arrive.
    pub(super) fn stop(&mut self, scope: InvocationScope) {
        self.stopped.insert(scope);
    }

    /// Get whether Stop prevented this turn from starting.
    pub(super) fn is_stopped(&self, scope: &InvocationScope) -> bool {
        self.stopped.contains(scope)
    }
}

/// Report that the attempt or scope does not match the turn being started.
fn wrong_invocation() -> ProviderError {
    ProviderError::failure(
        ProviderOperation::TurnStart,
        ProviderErrorKind::WrongInvocation,
    )
}

fn retire(attempt: &SendAttempt) -> Result<(), ProviderError> {
    match attempt
        .submission
        .retire_attempt(Some(&attempt.attempt_id), None)?
    {
        SubmissionRetirement::Cancelled => Ok(()),
        SubmissionRetirement::Sending | SubmissionRetirement::Accepted => {
            Err(ProviderError::MutationUnconfirmed)
        }
    }
}
