//! Retain prepared input identity and the Stop fences that govern native dispatch.

use crate::session::provider::lifecycle_error::turn_protocol_error;
use std::collections::{HashMap, HashSet};
use std::sync::Arc;

use forge_provider_api::{ProviderErrorKind, ProviderOperation, SendAttemptId};

use crate::session::provider::submission::{
    Submission, SubmissionRecord, SubmissionRetirement, SubmissionStatus, submission_error,
};
use crate::session::provider::{ExchangeId, InvocationScope, ProviderError, ThreadScope, ThreadIdentity};

use super::super::{AdmittedInvocationMap, ExchangeCollection, SendAttempt, PreventedInput, ReservationOrigin};

/// Track prepared inputs, collected pre-dispatch retirements and exchange Stop fences.
pub(super) struct InputAdmission {
    admitted: Arc<AdmittedInvocationMap>,
    reservations: HashMap<InvocationScope, SendAttempt>,
    prevented: HashMap<InvocationScope, PreventedInput>,
    cancelled: HashSet<InvocationScope>,
    fences: HashMap<ExchangeId, Arc<InvocationScope>>,
    latest: HashMap<ExchangeId, InvocationScope>,
}

impl InputAdmission {
    /// Retain the snapshot shared with the thread handle.
    pub(super) fn new(admitted: Arc<AdmittedInvocationMap>) -> Self {
        Self {
            admitted,
            reservations: HashMap::new(),
            prevented: HashMap::new(),
            cancelled: HashSet::new(),
            fences: HashMap::new(),
            latest: HashMap::new(),
        }
    }

    /// Register exact requested input before execution dispatch.
    pub(super) fn reserve_input(
        &mut self,
        thread: &ThreadIdentity,
        scope: InvocationScope,
        reservation: SendAttempt,
        external_work: impl FnOnce(&ExchangeId) -> bool,
    ) -> Result<(), ProviderError> {
        self.reserve(thread, scope, reservation, ReservationOrigin::PreparedInput, external_work)
    }

    /// Claim the send attempt and record which pending messages it includes.
    pub(super) fn claim(
        &mut self,
        thread: &ThreadIdentity,
        scope: &InvocationScope,
        receipt: &Arc<Submission>,
        record: &SubmissionRecord,
        pending_message_ids: &Arc<[String]>,
    ) -> Result<SendAttempt, ProviderError> {
        if let Some(prevented) = self.prevented.get(scope) {
            return if prevented.submission_id == *receipt.receipt_id()
                && prevented.attempt_id == record.attempt_id
            {
                Err(ProviderError::Cancelled)
            } else {
                Err(wrong_invocation())
            };
        }
        if !self.reservations.contains_key(scope) {
            self.reserve(
                thread,
                scope.clone(),
                SendAttempt { submission: receipt.clone(), attempt_id: record.attempt_id.clone() },
                ReservationOrigin::Execution,
                |_| false,
            )?;
            if self.was_prevented(scope) {
                return Err(ProviderError::Cancelled);
            }
        }
        let reservation = self.reservations.remove(scope).expect("execution reservation was installed above");
        if reservation.submission.receipt_id() != receipt.receipt_id()
            || reservation.attempt_id != record.attempt_id
        {
            return Err(wrong_invocation());
        }
        self.record_pending_message_ids(scope, pending_message_ids)?;
        self.check_send(scope, record, reservation)
    }

    /// Fence the latest registered attempt and return its collection authority.
    pub(super) fn install_fence(&mut self, scope: &InvocationScope) -> ExchangeCollection {
        let registered = self.admitted.lock().is_ok_and(|admitted| admitted.contains_key(scope));
        let fence_scope = if registered {
            self.latest.get(&scope.exchange_id).unwrap_or(scope)
        } else {
            scope
        };
        let fence = Arc::new(fence_scope.clone());
        self.fences.insert(scope.exchange_id.clone(), Arc::clone(&fence));
        ExchangeCollection {
            fence,
            withdrawn: None,
            thread_admissions: Arc::downgrade(&self.admitted),
        }
    }

    /// Verify the latest admitted invocation and its current Stop fence.
    pub(super) fn collection_is_current(
        &self,
        collection: &ExchangeCollection,
    ) -> Result<bool, ProviderError> {
        let scope = collection.fence.as_ref();
        let admitted = self.admitted.lock()
            .map_err(|_| turn_protocol_error()
                .with_source(crate::session::provider::ProviderLockError("admitted scope snapshot")))?;
        let registered = admitted.contains_key(scope);
        drop(admitted);
        Ok(registered
            && self.latest.get(&scope.exchange_id) == Some(scope)
            && self.fences.get(&scope.exchange_id)
                .is_some_and(|fence| Arc::ptr_eq(fence, &collection.fence)))
    }

    /// Allow subsequent dispatch after verified collection or a new request admission.
    pub(super) fn clear_fence(&mut self, exchange: &ExchangeId) {
        self.fences.remove(exchange);
    }

    /// Get whether Stop prevents further dispatch within this exchange.
    pub(super) fn is_fenced(&self, exchange: &ExchangeId) -> bool {
        self.fences.contains_key(exchange)
    }

    /// Prevent dispatch for a reservation or fence an admission that has yet to arrive.
    pub(super) fn cancel_unsent(&mut self, scope: InvocationScope) -> Result<(), ProviderError> {
        let Some(reservation) = self.reservations.get(&scope) else {
            self.cancelled.insert(scope);
            return Ok(());
        };
        prevent(&reservation.submission, &reservation.attempt_id)?;
        let reservation = self.reservations.remove(&scope).expect("reservation remains owned");
        self.record_prevention(scope, PreventedInput {
            submission_id: reservation.submission.receipt_id().clone(),
            attempt_id: reservation.attempt_id,
        });
        Ok(())
    }

    /// Retain only the lightweight proof after Stop prevents native handoff.
    pub(super) fn record_prevention(&mut self, scope: InvocationScope, evidence: PreventedInput) {
        self.prevented.insert(scope, evidence);
    }

    /// Get whether Stop prevented this invocation from starting.
    pub(super) fn was_prevented(&self, scope: &InvocationScope) -> bool {
        self.prevented.contains_key(scope)
    }

    fn reserve(
        &mut self,
        thread: &ThreadIdentity,
        scope: InvocationScope,
        reservation: SendAttempt,
        origin: ReservationOrigin,
        external_work: impl FnOnce(&ExchangeId) -> bool,
    ) -> Result<(), ProviderError> {
        if &scope.thread() != thread {
            return Err(wrong_invocation());
        }
        let record = reservation.submission.record().map_err(submission_error)?;
        if &record.request.thread()? != thread || record.attempt_id != reservation.attempt_id {
            return Err(wrong_invocation());
        }
        let mut admitted = self.admitted.lock()
            .map_err(|_| turn_protocol_error())?;
        if admitted.contains_key(&scope) {
            return self.check_existing(&scope, &reservation);
        }
        if !matches!(record.send_state, SubmissionStatus::Prepared | SubmissionStatus::Cancelled) {
            return Err(wrong_invocation());
        }
        admitted.insert(scope.clone(), Arc::default());
        drop(admitted);
        self.register_reservation(scope, reservation, origin, &record.send_state, external_work);
        Ok(())
    }

    fn check_existing(&self, scope: &InvocationScope, reservation: &SendAttempt) -> Result<(), ProviderError> {
        let receipt_id = reservation.submission.receipt_id();
        let attempt = &reservation.attempt_id;
        let reserved = self.reservations.get(scope).is_some_and(|previous| {
            previous.submission.receipt_id() == receipt_id && &previous.attempt_id == attempt
        });
        let prevented = self.prevented.get(scope).is_some_and(|previous| {
            &previous.submission_id == receipt_id && &previous.attempt_id == attempt
        });
        if reserved || prevented {
            return Ok(());
        }
        Err(wrong_invocation())
    }

    fn register_reservation(
        &mut self,
        scope: InvocationScope,
        reservation: SendAttempt,
        origin: ReservationOrigin,
        status: &SubmissionStatus,
        external_work: impl FnOnce(&ExchangeId) -> bool,
    ) {
        let update_latest = match origin {
            ReservationOrigin::PreparedInput => {
                // A request admission can follow completed Stop collection, such as a check
                // result continuing an exchange. Keep its fence only while collected work lives.
                let reserved = self.reservations.keys().any(|entry| entry.exchange_id == scope.exchange_id);
                if !reserved && !external_work(&scope.exchange_id) {
                    self.clear_fence(&scope.exchange_id);
                }
                true
            }
            ReservationOrigin::Execution => !self.is_fenced(&scope.exchange_id)
                && !self.cancelled.contains(&scope),
        };
        if update_latest {
            self.latest.insert(scope.exchange_id.clone(), scope.clone());
        }
        if matches!(status, SubmissionStatus::Cancelled) {
            self.record_prevention(scope, PreventedInput {
                submission_id: reservation.submission.receipt_id().clone(),
                attempt_id: reservation.attempt_id,
            });
        } else {
            self.reservations.insert(scope, reservation);
        }
    }

    fn record_pending_message_ids(
        &self,
        scope: &InvocationScope,
        message_ids: &Arc<[String]>,
    ) -> Result<(), ProviderError> {
        let mut admitted = self.admitted.lock()
            .map_err(|_| turn_protocol_error())?;
        let pending_ids = admitted.get_mut(scope)
            .expect("execution reservation retains admission evidence");
        *pending_ids = Arc::clone(message_ids);
        Ok(())
    }

    fn check_send(
        &mut self,
        scope: &InvocationScope,
        record: &SubmissionRecord,
        attempt: SendAttempt,
    ) -> Result<SendAttempt, ProviderError> {
        match &record.send_state {
            SubmissionStatus::Cancelled => {}
            SubmissionStatus::Prepared => {
                if !self.cancelled.remove(scope) && !self.is_fenced(&scope.exchange_id) {
                    return Ok(attempt);
                }
                prevent(&attempt.submission, &attempt.attempt_id)?;
            }
            _ => return Err(ProviderError::MutationUnconfirmed),
        }
        self.record_prevention(scope.clone(), PreventedInput {
            submission_id: attempt.submission.receipt_id().clone(),
            attempt_id: attempt.attempt_id,
        });
        Err(ProviderError::Cancelled)
    }
}

/// Report that the attempt or scope does not match the reserved input.
pub(super) fn wrong_invocation() -> ProviderError {
    ProviderError::failure(ProviderOperation::TurnStart, ProviderErrorKind::WrongInvocation)
}

fn prevent(receipt: &Submission, attempt: &SendAttemptId) -> Result<(), ProviderError> {
    match receipt.retire_prepared_attempt(attempt)? {
        SubmissionRetirement::Cancelled => Ok(()),
        SubmissionRetirement::Sending | SubmissionRetirement::Accepted => {
            Err(ProviderError::MutationUnconfirmed)
        }
    }
}
