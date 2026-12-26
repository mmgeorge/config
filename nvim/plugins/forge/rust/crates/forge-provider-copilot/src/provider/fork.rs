//! Copy native history from the live session or a verified boundary.

use super::CopilotProvider;
use crate::fork_cut::ForkCut;
use forge_provider_api::{
    ForkSource, ProviderError, ProviderErrorKind, ProviderOperation, SessionForkRequest,
};
use forge_provider_runtime::error::{LockUnpoisoned, failure};
use std::sync::atomic::Ordering;

impl CopilotProvider {
    pub(super) async fn fork_history(
        &self,
        request: SessionForkRequest,
    ) -> Result<forge_provider_api::ProviderSessionId, ProviderError> {
        if self.closed.load(Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadFork,
                ProviderErrorKind::BindingClosed,
            ));
        }
        let (session_id, checkpoint, workspace, source) = match &request.source {
            ForkSource::Binding(binding) => {
                let binding = self.binding(binding, ProviderOperation::ThreadFork)?;
                let session_id = binding
                    .provider_session_id(ProviderOperation::ThreadFork)?
                    .ok_or_else(|| {
                        failure(ProviderOperation::ThreadFork, ProviderErrorKind::Rejected)
                    })?;
                (session_id, None, binding.workspace(), Some(binding))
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
        let unavailable = || failure(ProviderOperation::ThreadFork, ProviderErrorKind::Rejected);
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
                    let bindings = self.bindings.lock_unpoisoned();
                    let mut candidates = bindings
                        .values()
                        .filter(|binding| binding.uses_history(&session_id));
                    let source = candidates.next().cloned().ok_or_else(unavailable)?;
                    if candidates.next().is_some() {
                        return Err(failure(
                            ProviderOperation::ThreadFork,
                            ProviderErrorKind::HistoryConflict,
                        ));
                    }
                    (Some(source), None)
                }
            }
        } else {
            (source, None)
        };
        let _source_admission = if let Some(binding) = &source {
            Some(binding.admission.lock().await)
        } else {
            None
        };
        let (client, successor) = if let Some(binding) = &source {
            binding.require_open(ProviderOperation::ThreadFork)?;
            if checkpoint.is_some() {
                binding.require_idle(ProviderOperation::ThreadFork)?;
            }
            let session = binding.thread(ProviderOperation::ThreadFork)?;
            if session.native_session_id() != session_id.as_str() {
                return Err(failure(
                    ProviderOperation::ThreadFork,
                    ProviderErrorKind::HistoryConflict,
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
        client
            .fork(
                session_id.as_str().to_owned(),
                successor.map(|id| id.as_str().to_owned()),
            )
            .await
            .and_then(|id| {
                Ok(id.try_into().map_err(|_| {
                    failure(ProviderOperation::ThreadFork, ProviderErrorKind::Protocol)
                })?)
            })
    }
}
