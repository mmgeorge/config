use crate::session::provider::ThreadScope;
use std::sync::{Arc, Mutex};

use forge_provider_api::{
    FailureDisposition, OpenedSession, OperationContext, ProviderError, ProviderErrorKind,
    ProviderOperation, ProviderOperationError, ProviderPhase, SessionRequest,
    session::ResourceOverrides,
};

use forge_provider_bindings::binding::BindingCollection;

use super::operation::OperationControl;

/// Retain one exact open request while its native disposition remains unresolved.
#[derive(Default)]
pub(super) struct NativeSessionOpening {
    state: Mutex<OpenState>,
    quarantined: Mutex<Option<OpenedSession>>,
}

#[derive(Default)]
enum OpenState {
    #[default]
    Idle,
    Pending(PendingOpen),
    Closed(Option<PendingOpen>),
}

struct PendingOpen {
    operation: OperationControl,
    request: SessionRequest,
    resources: Arc<ResourceOverrides>,
}

impl NativeSessionOpening {
    /// Get the original resource selection while its native open can still be result.
    pub(super) fn pending_resources(&self) -> Option<Arc<ResourceOverrides>> {
        let state = self
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        match &*state {
            OpenState::Pending(pending) | OpenState::Closed(Some(pending)) => {
                Some(pending.resources.clone())
            }
            OpenState::Idle | OpenState::Closed(None) => None,
        }
    }

    /// Get the exact rejected receipt still owned before installation can proceed.
    #[cfg(test)]
    pub(super) fn quarantined_binding(&self) -> Option<forge_provider_api::BindingId> {
        self.quarantined
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .as_ref()
            .map(|opened| opened.binding.id.clone())
    }
    /// Resolve any retained native open so the caller can collect its binding.
    pub(super) async fn collect(
        &self,
        collection: Arc<BindingCollection>,
    ) -> Result<Option<OpenedSession>, ProviderError> {
        self.cancel();
        if let Some(opened) = self
            .quarantined
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .take()
        {
            return Ok(Some(opened));
        }
        let pending = {
            let state = self
                .state
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            match &*state {
                OpenState::Closed(Some(pending)) => {
                    Some((pending.operation.context(), pending.request.clone()))
                }
                OpenState::Closed(None) => None,
                OpenState::Idle | OpenState::Pending(_) => {
                    unreachable!("collection closed opening admission")
                }
            }
        };
        let Some((operation, request)) = pending else {
            return Ok(None);
        };
        let result = super::operation::run(
            ProviderOperation::ThreadOpen,
            &operation,
            forge_provider_api::EventScope::Binding {
                thread_id: request.thread().thread_id(),
            },
            None,
            collection.opener()?.thread_open(operation.clone(), request),
        )
        .await;
        // Provider-wide shutdown ends every native process that could have applied the open, so
        // an open whose result stays uncertain afterwards has nothing left to collect. The
        // Codex adapter, for one, repeats an uncertain answer for an open interrupted after its
        // `thread/start` request was written to every later collector.
        let settled = self.complete(&operation, result.as_ref().err()) || {
            let collected = collection.collected();
            if collected {
                self.release(&operation);
            }
            collected
        };
        match self.accept_open_result(result, &collection) {
            Ok(opened) => Ok(Some(opened)),
            Err(_) if settled => Ok(None),
            Err(error) => Err(error),
        }
    }

    /// Observe one retained transaction and commit its disposition before returning to the caller.
    pub(super) async fn open(
        &self,
        request: SessionRequest,
        resources: Arc<ResourceOverrides>,
        collection: Arc<BindingCollection>,
    ) -> Result<(OpenedSession, Arc<ResourceOverrides>), ProviderError> {
        let (operation, request, resources) = self.begin(request, resources)?;
        let result = super::operation::run(
            ProviderOperation::ThreadOpen,
            &operation,
            forge_provider_api::EventScope::Binding {
                thread_id: request.thread().thread_id(),
            },
            None,
            collection.opener()?.thread_open(operation.clone(), request),
        )
        .await;
        let result = self.accept_open_result(result, &collection);
        self.complete(&operation, result.as_ref().err());
        result.map(|opened| (opened, resources))
    }

    /// Keep a returned binding for later collection if its ID already names another one.
    fn accept_open_result(
        &self,
        result: Result<OpenedSession, ProviderError>,
        collection: &BindingCollection,
    ) -> Result<OpenedSession, ProviderError> {
        let opened = result?;
        if collection.observe_returned(&opened.binding.id) {
            return Ok(opened);
        }
        *self
            .quarantined
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner) = Some(opened);
        *self
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner) = OpenState::Closed(None);
        Err(ProviderError::Execution(
            forge_provider_api::ExecutionError::ownership_conflict(),
        ))
    }

    /// Start a new attempt or observe the original request with its original operation identity.
    fn begin(
        &self,
        request: SessionRequest,
        resources: Arc<ResourceOverrides>,
    ) -> Result<(OperationContext, SessionRequest, Arc<ResourceOverrides>), ProviderError> {
        let mut state = self
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if matches!(*state, OpenState::Idle) {
            *state = OpenState::Pending(PendingOpen {
                operation: OperationControl::fresh(ProviderOperation::ThreadOpen)?,
                request,
                resources,
            });
        }
        match &*state {
            OpenState::Pending(pending) => Ok((
                pending.operation.context(),
                pending.request.clone(),
                pending.resources.clone(),
            )),
            OpenState::Closed(_) => Err(ProviderOperationError::new(
                ProviderOperation::ThreadOpen,
                ProviderErrorKind::BindingClosed,
            )
            .at_phase(ProviderPhase::Admission, FailureDisposition::Invalidated)
            .into()),
            OpenState::Idle => unreachable!("idle open attempt was installed"),
        }
    }

    /// Release a completed attempt only after success or proof that preparation had no effects.
    fn complete(&self, operation: &OperationContext, error: Option<&ProviderError>) -> bool {
        let settled = match error {
            None | Some(ProviderError::Unsupported(_)) => true,
            Some(ProviderError::Failure { failure, .. }) => {
                failure.disposition() == FailureDisposition::Closed
                    || (matches!(
                        failure.phase(),
                        ProviderPhase::Admission
                            | ProviderPhase::TransportSetup
                            | ProviderPhase::Persistence
                    ) && failure.disposition() == FailureDisposition::Unchanged)
            }
            Some(_) => false,
        };
        if settled {
            self.release(operation);
        }
        settled
    }

    /// Forget a retained attempt whose native work can no longer change, so no later collection
    /// observes it again.
    fn release(&self, operation: &OperationContext) {
        let mut state = self
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        match &mut *state {
            OpenState::Pending(pending) if pending.operation.context().id() == operation.id() => {
                *state = OpenState::Idle;
            }
            OpenState::Closed(pending) => {
                if pending
                    .as_ref()
                    .is_some_and(|pending| pending.operation.context().id() == operation.id())
                {
                    *pending = None;
                }
            }
            OpenState::Idle | OpenState::Pending(_) => {}
        }
    }

    /// Revoke the retained attempt without replacing its request or releasing unresolved work.
    pub(super) fn cancel(&self) {
        let mut state = self
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        match std::mem::replace(&mut *state, OpenState::Closed(None)) {
            OpenState::Idle => {}
            OpenState::Pending(pending) => {
                pending.operation.cancel();
                *state = OpenState::Closed(Some(pending));
            }
            OpenState::Closed(pending) => *state = OpenState::Closed(pending),
        }
    }

    /// Select the exact cancelled open whose adapter still owns cleanup.
    pub(super) fn pending_id(&self) -> Option<forge_provider_api::OperationId> {
        let state = self
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        match &*state {
            OpenState::Pending(pending) | OpenState::Closed(Some(pending)) => {
                Some(pending.operation.context().id().clone())
            }
            OpenState::Idle | OpenState::Closed(None) => None,
        }
    }

    /// Discard the retained request after the adapter proves the exact open has been collected.
    pub(super) fn release_stopped(&self, id: &forge_provider_api::OperationId) {
        let mut state = self
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if let OpenState::Closed(pending) = &mut *state
            && pending
                .as_ref()
                .is_some_and(|pending| pending.operation.context().id() == id)
        {
            pending.take();
        }
    }
}
