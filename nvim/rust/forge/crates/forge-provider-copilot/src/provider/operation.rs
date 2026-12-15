//! Retain operation results and collect interrupted work.

use super::{CopilotProvider, InterruptedResource};
use forge_provider_api::{CancelRequest, OperationContext, ProviderError, ProviderOperation};

impl CopilotProvider {
    /// Retain typed native work independently of observation deadlines and dropped awaiters.
    pub(super) async fn observe<P, O, F>(
        &self,
        store: &forge_provider_api::retained_operation::Store<P, O>,
        context: OperationContext,
        operation: ProviderOperation,
        payload: P,
        resource: InterruptedResource,
        work: F,
    ) -> Result<O, ProviderError>
    where
        P: Eq + Send + Sync + 'static,
        O: Clone + Send + 'static,
        F: std::future::Future<Output = Result<O, ProviderError>> + Send + 'static,
    {
        let admission = crate::operation::Admission::new(context.clone(), operation);
        let boundary = admission.clone();
        let provider = self.clone();
        let (finished, mut completed) = tokio::sync::watch::channel(false);
        let work_boundary = admission.clone();
        let work = async move {
            let result = admission.scope(work).await;
            let result = if work_boundary.dispatched()
                && matches!(
                    operation,
                    ProviderOperation::TurnStart | ProviderOperation::TurnSteer
                ) {
                result.map_err(|cause| crate::error::after_input_dispatch(cause, operation))
            } else {
                result
            };
            finished.send_replace(true);
            result
        };
        store
            .observe(context, operation, payload, work, move |reason| {
                let dispatched = boundary.dispatched();
                if dispatched {
                    boundary.revoke();
                }
                let read_only = matches!(resource, InterruptedResource::Observe);
                let phase = if dispatched {
                    match operation {
                        ProviderOperation::ThreadClose | ProviderOperation::Shutdown => {
                            forge_provider_api::ProviderPhase::Close
                        }
                        ProviderOperation::TurnInterrupt => {
                            forge_provider_api::ProviderPhase::Collection
                        }
                        ProviderOperation::ThreadOpen
                        | ProviderOperation::ThreadConfigure
                        | ProviderOperation::ThreadFork
                        | ProviderOperation::ThreadCompact
                        | ProviderOperation::TurnStart
                        | ProviderOperation::TurnSteer
                        | ProviderOperation::InputRetract
                        | ProviderOperation::ThreadRewind
                        | ProviderOperation::Inspect
                        | ProviderOperation::ModelList
                        | ProviderOperation::SkillList
                        | ProviderOperation::McpList
                        | ProviderOperation::UsageRead
                        | ProviderOperation::GetTodos
                        | ProviderOperation::TerminalList
                        | ProviderOperation::TerminalTerminate => {
                            forge_provider_api::ProviderPhase::Observation
                        }
                    }
                } else if read_only {
                    forge_provider_api::ProviderPhase::Observation
                } else {
                    forge_provider_api::ProviderPhase::Admission
                };
                let disposition =
                    if dispatched && matches!(resource, InterruptedResource::Binding(_)) {
                        forge_provider_api::FailureDisposition::Invalidated
                    } else if dispatched {
                        forge_provider_api::FailureDisposition::Uncertain
                    } else {
                        forge_provider_api::FailureDisposition::Unchanged
                    };
                let observation = reason.failure(operation, phase, disposition);
                forge_provider_api::retained_operation::Interruption::new(observation, async move {
                    if !dispatched {
                        return Ok(());
                    }
                    if matches!(resource, InterruptedResource::Binding(_)) {
                        loop {
                            let done = *completed.borrow_and_update();
                            if done {
                                break;
                            }
                            if completed.changed().await.is_err() {
                                break;
                            }
                        }
                    }
                    provider.cleanup_interrupted(resource).await
                })
            })
            .await
    }

    /// Revoke only the resource whose native mutation crossed its dispatch boundary.
    pub(super) async fn cleanup_interrupted(
        &self,
        resource: InterruptedResource,
    ) -> Result<(), ProviderError> {
        match resource {
            InterruptedResource::Observe | InterruptedResource::RetainNative => Ok(()),
            InterruptedResource::Binding(binding) => self.close_binding(&binding).await,
            InterruptedResource::Invocation { binding, scope } => {
                let state = self.bindings.lock().await.get(&binding).cloned();
                let targeted = if let Some(state) = state {
                    state
                        .active
                        .lock()
                        .await
                        .as_ref()
                        .is_some_and(|active| active.scope == scope)
                } else {
                    false
                };
                if targeted {
                    self.interrupt_invocation(
                        &binding,
                        CancelRequest {
                            scope,
                            input: forge_provider_api::operations::InterruptInput::Retain,
                        },
                    )
                    .await
                    .map(|_| ())
                } else {
                    Ok(())
                }
            }
            InterruptedResource::Opening { owner, operation } => {
                let _initialization = if self.generation_only {
                    None
                } else {
                    Some(self.initialization_lock.lock().await)
                };
                let binding = self.owners.lock().await.get(&owner).cloned();
                if let Some(binding) = binding {
                    let state = self.bindings.lock().await.get(&binding).cloned();
                    if state.is_some_and(|state| state.open_operation == operation) {
                        return self.close_binding(&binding).await;
                    }
                }
                Ok(())
            }
        }
    }
}
