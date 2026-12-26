//! Own exact-scope prompt coverage and native collection outcomes.

use crate::error::{LockUnpoisoned, failure};
use forge_provider_api::{
    CompletedTurn, CoveredInput, EventSequence, InvocationScope, ProviderError, ProviderErrorKind,
    ProviderOperation,
};
use std::{
    collections::{HashMap, hash_map::Entry},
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
    result: Option<(Outcome, EventSequence)>,
}
