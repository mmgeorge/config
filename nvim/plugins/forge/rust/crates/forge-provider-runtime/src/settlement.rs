//! Own exact-scope prompt coverage and native collection outcomes.

use crate::error::{LockUnpoisoned, failure, reject_before_send};
use forge_provider_api::{
    CompletedTurn, CoveredInput, SendAttemptId, EventSequence, InputRetractOutcome,
    InputRetractRequest, InputRetractUnavailable, InvocationScope, PromptRequest, ProviderError,
    ProviderErrorKind, ProviderOperation, SubmissionId, turn::TurnOutcome,
};
use std::{
    collections::{HashMap, HashSet, hash_map::Entry},
    sync::{Arc, Mutex},
};
use tokio::sync::Notify;

type Outcome = Result<CompletedTurn, ProviderError>;

/// Retain each admitted prompt under its original scope until the binding closes.
#[derive(Default)]
pub struct Settlements {
    records: Mutex<HashMap<InvocationScope, Arc<Settlement>>>,
}

impl Settlements {
    /// Reserve the exact invocation and its initial coverage before the native worker starts.
    pub fn reserve(
        &self,
        scope: &InvocationScope,
        coverage: Vec<CoveredInput>,
    ) -> Result<Arc<Settlement>, ProviderError> {
        let mut records = self.records.lock_unpoisoned();
        let Entry::Vacant(slot) = records.entry(scope.clone()) else {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderErrorKind::WrongInvocation,
            ));
        };
        let record = Arc::new(Settlement {
            state: Mutex::new(State {
                coverage,
                rejected: HashSet::new(),
                result: None,
            }),
            ready: Notify::new(),
        });
        slot.insert(record.clone());
        Ok(record)
    }

    /// Look up a collector and attribute an absent scope to the caller's operation.
    pub fn record(
        &self,
        scope: &InvocationScope,
        operation: ProviderOperation,
    ) -> Result<Arc<Settlement>, ProviderError> {
        self.records
            .lock_unpoisoned()
            .get(scope)
            .cloned()
            .ok_or_else(|| failure(operation, ProviderErrorKind::WrongInvocation))
    }

    /// Get initial and steering coverage in the order the binding accepted it.
    pub fn coverage(&self, scope: &InvocationScope) -> Result<Vec<CoveredInput>, ProviderError> {
        let record = self
            .record(scope, ProviderOperation::TurnStart)
            .map_err(|_| failure(ProviderOperation::TurnStart, ProviderErrorKind::Protocol))?;
        let coverage = record.state.lock_unpoisoned().coverage.clone();
        Ok(coverage)
    }

    /// Record native steering coverage for its original retained prompt.
    pub fn cover(&self, scope: &InvocationScope, input: CoveredInput) -> Result<(), ProviderError> {
        let error = || failure(ProviderOperation::TurnSteer, ProviderErrorKind::Protocol);
        let record = self
            .record(scope, ProviderOperation::TurnSteer)
            .map_err(|_| error())?;
        let mut state = record.state.lock_unpoisoned();
        if let Some(previous) = state
            .coverage
            .iter()
            .find(|item| item.submission_id() == input.submission_id())
        {
            return if previous == &input {
                Ok(())
            } else {
                Err(error())
            };
        }
        state.coverage.push(input);
        Ok(())
    }

    /// Record a prompt rejected before native dispatch as evidence for later retraction.
    pub fn reject(&self, request: &PromptRequest) {
        self.record(&request.scope, ProviderOperation::TurnStart)
            .expect("running prompt has a reserved settlement")
            .state
            .lock_unpoisoned()
            .rejected
            .insert((request.submission_id.clone(), request.attempt_id.clone()));
    }

    /// Keep local rejection evidence and settle the original receipt before returning the error.
    pub async fn reject_unsent(
        &self,
        request: &PromptRequest,
        error: ProviderError,
    ) -> ProviderError {
        self.reject(request);
        reject_before_send(&request.receipt, error).await
    }

    /// Decide retraction from completion and exact rejected-input evidence.
    pub fn retract(
        &self,
        request: &InputRetractRequest,
    ) -> Result<InputRetractOutcome, ProviderError> {
        let record = self.record(&request.scope, ProviderOperation::InputRetract)?;
        let state = record.state.lock_unpoisoned();
        let Some((outcome, _)) = &state.result else {
            return Ok(InputRetractOutcome::Unavailable(
                InputRetractUnavailable::NotCancelled,
            ));
        };
        if state
            .rejected
            .contains(&(request.submission_id.clone(), request.attempt_id.clone()))
        {
            return Ok(InputRetractOutcome::NeverConsumed);
        }
        let reason = if outcome
            .as_ref()
            .is_ok_and(|completed| completed.result().outcome() == TurnOutcome::Interrupted)
        {
            InputRetractUnavailable::Unsupported
        } else {
            InputRetractUnavailable::NotCancelled
        };
        Ok(InputRetractOutcome::Unavailable(reason))
    }
}

/// Keep the immutable collection result available even when observers drop their waits.
pub struct Settlement {
    state: Mutex<State>,
    ready: Notify,
}

impl Settlement {
    /// Publish native collection evidence after the matching active slot is released.
    pub fn complete(&self, result: Outcome, watermark: EventSequence) {
        self.state.lock_unpoisoned().result = Some((result, watermark));
        self.ready.notify_waiters();
    }

    /// Get the collected result, or report that collection is pending.
    pub fn result(&self) -> Option<Outcome> {
        self.state
            .lock_unpoisoned()
            .result
            .as_ref()
            .map(|(result, _)| result.clone())
    }

    /// Get the event watermark captured when the native collector completed.
    pub fn watermark(&self) -> Result<EventSequence, ProviderError> {
        self.state
            .lock_unpoisoned()
            .result
            .as_ref()
            .map(|(_, watermark)| *watermark)
            .ok_or_else(|| {
                failure(
                    ProviderOperation::TurnInterrupt,
                    ProviderErrorKind::Protocol,
                )
            })
    }

    /// Wait for the retained collector without taking ownership from it.
    pub async fn wait(&self) -> Outcome {
        loop {
            let ready = self.ready.notified();
            if let Some(result) = self.result() {
                return result;
            }
            ready.await;
        }
    }
}

struct State {
    coverage: Vec<CoveredInput>,
    rejected: HashSet<(SubmissionId, SendAttemptId)>,
    result: Option<(Outcome, EventSequence)>,
}
