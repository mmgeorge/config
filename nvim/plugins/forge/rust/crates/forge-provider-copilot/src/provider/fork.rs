//! Copy native history from the live session or a verified boundary.

use super::{CopilotProvider, RetainedFork};
use crate::handle::ForkCut;
use forge_provider_api::{
    ForkSource, ProviderError, ProviderFailure, ProviderFailureKind, ProviderOperation,
    SessionForkRequest,
};
use forge_provider_runtime::error::failure;
use std::sync::atomic::Ordering;

impl CopilotProvider {
    pub(super) async fn fork_history(
        &self,
        request: SessionForkRequest,
    ) -> Result<forge_provider_api::ProviderForkResult, ProviderError> {
        let operation = crate::operation::current().ok_or_else(|| {
            failure(
                ProviderOperation::Inspect,
                ProviderFailureKind::OperationConflict,
            )
        })?;
        let context = operation.context.clone();
        let operation_id = context.id().clone();
        let _admission = self.initialization_lock.lock().await;
        if let Some(retained) = self.forks.lock().await.get(&operation_id) {
            if retained.context != context || retained.request != request {
                return Err(failure(
                    ProviderOperation::ThreadFork,
                    ProviderFailureKind::HistoryConflict,
                ));
            }
            return retained.result.clone();
        }
        let immutable_request = request.clone();
        if self.closed.load(Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadFork,
                ProviderFailureKind::BindingClosed,
            ));
        }
        let (session_id, checkpoint, workspace, source) = match &request.source {
            ForkSource::Binding(binding) | ForkSource::BindingCheckpoint { binding, .. } => {
                let state = self.binding(binding, ProviderOperation::ThreadFork).await?;
                let workspace = state.request.lock().await.workspace.clone();
                if state.binding.provider_session_id.is_none() {
                    return Err(failure(
                        ProviderOperation::ThreadFork,
                        ProviderFailureKind::Rejected,
                    ));
                }
                let (session_id, checkpoint) = if let ForkSource::BindingCheckpoint {
                    provider_session_id,
                    checkpoint,
                    ..
                } = &request.source
                {
                    (provider_session_id.clone(), Some(checkpoint.clone()))
                } else {
                    let id = forge_provider_api::ProviderSessionId::try_from(
                        state.session.read().await.id().to_owned(),
                    )
                    .map_err(|_| {
                        failure(ProviderOperation::ThreadFork, ProviderFailureKind::Protocol)
                    })?;
                    (id, None)
                };
                (session_id, checkpoint, workspace, Some(state))
            }
            ForkSource::Checkpoint {
                provider_session_id,
                checkpoint,
            } => (
                provider_session_id.clone(),
                Some(checkpoint.clone()),
                request.target.workspace.clone(),
                None,
            ),
        };
        let unavailable = || failure(ProviderOperation::ThreadFork, ProviderFailureKind::Rejected);
        let (source, persisted_successor) = if source.is_none()
            && let Some(checkpoint) = &checkpoint
        {
            let client = self.runtime.client(&workspace).await?;
            let cut = client
                .persisted_fork_cut(session_id.as_str(), checkpoint)
                .await?
                .ok_or_else(unavailable)?;
            match cut {
                ForkCut::Before(successor) => (None, Some(successor)),
                ForkCut::Tip => {
                    // An open-ended request needs an idle source guard through native dispatch.
                    let bindings = self.bindings.lock().await;
                    let mut candidates = bindings.values().filter(|state| {
                        state.binding.provider_session_id.as_ref() == Some(&session_id)
                    });
                    let source = candidates.next().cloned().ok_or_else(unavailable)?;
                    if candidates.next().is_some() {
                        return Err(failure(
                            ProviderOperation::ThreadFork,
                            ProviderFailureKind::HistoryConflict,
                        ));
                    }
                    (Some(source), None)
                }
            }
        } else {
            (source, None)
        };
        let _source_admission = if let Some(state) = &source {
            Some(state.admission.lock().await)
        } else {
            None
        };
        let (client, successor) = if let Some(state) = &source {
            if self.closed.load(Ordering::Acquire) || state.closing.load(Ordering::Acquire) {
                return Err(failure(
                    ProviderOperation::ThreadFork,
                    ProviderFailureKind::BindingClosed,
                ));
            }
            if state.unsafe_history.load(Ordering::Acquire) {
                return Err(failure(
                    ProviderOperation::ThreadFork,
                    ProviderFailureKind::BindingInvalidated,
                ));
            }
            if checkpoint.is_some() {
                state
                    .require_native_idle(ProviderOperation::ThreadFork)
                    .await?;
            }
            let session = state.session.read().await.clone();
            if session.id() != session_id.as_str() {
                return Err(failure(
                    ProviderOperation::ThreadFork,
                    ProviderFailureKind::HistoryConflict,
                ));
            }
            session.ensure_healthy()?;
            let successor = if let Some(checkpoint) = &checkpoint {
                match session
                    .fork_cut(checkpoint, ProviderOperation::ThreadFork)
                    .await?
                    .ok_or_else(unavailable)?
                {
                    ForkCut::Before(successor) => Some(successor),
                    ForkCut::Tip => None,
                }
            } else {
                None
            };
            (session.client(), successor)
        } else {
            (self.runtime.client(&workspace).await?, persisted_successor)
        };
        let unknown = ProviderError::from(
            ProviderFailure::new(
                ProviderOperation::ThreadFork,
                ProviderFailureKind::Transport,
            )
            .at_phase(
                forge_provider_api::ProviderPhase::Observation,
                forge_provider_api::FailureDisposition::Uncertain,
            ),
        );
        self.forks.lock().await.insert(
            operation_id.clone(),
            RetainedFork {
                context: context.clone(),
                request: immutable_request,
                result: Err(unknown),
            },
        );
        let result = client
            .fork(
                session_id.as_str().to_owned(),
                successor.map(|id| id.as_str().to_owned()),
            )
            .await
            .and_then(|id| {
                Ok(forge_provider_api::ProviderForkResult::unprofiled(
                    id.try_into().map_err(|_| {
                        failure(ProviderOperation::ThreadFork, ProviderFailureKind::Protocol)
                    })?,
                ))
            });
        self.forks
            .lock()
            .await
            .get_mut(&operation_id)
            .expect("fork retains its admitted operation")
            .result = result.clone();
        result
    }
}
