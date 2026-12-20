//! Retain cleanup ownership when the caller interrupts an operation.

use super::CodexProvider;
use forge_provider_api::ProviderError;
use forge_provider_api::error::ProviderOperation;
use forge_provider_api::session::BindingId;
use std::sync::Arc;
use std::sync::atomic::Ordering;

impl CodexProvider {
    /// Retain cleanup after interruption and classify the actual predispatch or changed native boundary.
    pub(super) fn operation_interruption(
        self,
        native: Arc<crate::operation::NativeContext>,
        target: CleanupTarget,
        reason: forge_provider_api::OperationInterruption,
    ) -> forge_provider_api::retained_operation::Interruption<
        impl std::future::Future<Output = Result<(), ProviderError>> + Send + 'static,
    > {
        let changed = native.changed();
        let (phase, disposition) = if !changed {
            (
                forge_provider_api::ProviderPhase::Admission,
                forge_provider_api::FailureDisposition::Unchanged,
            )
        } else {
            match native.operation {
                ProviderOperation::TurnStart
                | ProviderOperation::TurnSteer
                | ProviderOperation::ThreadFork
                | ProviderOperation::ThreadRewind
                | ProviderOperation::TerminalTerminate => (
                    forge_provider_api::ProviderPhase::Dispatch,
                    forge_provider_api::FailureDisposition::Uncertain,
                ),
                ProviderOperation::TurnInterrupt => (
                    forge_provider_api::ProviderPhase::Collection,
                    forge_provider_api::FailureDisposition::Uncertain,
                ),
                ProviderOperation::ThreadClose | ProviderOperation::Shutdown => (
                    forge_provider_api::ProviderPhase::Close,
                    forge_provider_api::FailureDisposition::Invalidated,
                ),
                ProviderOperation::ThreadOpen
                | ProviderOperation::ThreadConfigure
                | ProviderOperation::InputRetract => (
                    forge_provider_api::ProviderPhase::Collection,
                    forge_provider_api::FailureDisposition::Invalidated,
                ),
                ProviderOperation::ThreadCompact => (
                    forge_provider_api::ProviderPhase::Observation,
                    forge_provider_api::FailureDisposition::Uncertain,
                ),
                ProviderOperation::Inspect
                | ProviderOperation::UsageRead
                | ProviderOperation::ModelList
                | ProviderOperation::SkillList
                | ProviderOperation::McpList
                | ProviderOperation::GetTodos
                | ProviderOperation::TerminalList => (
                    forge_provider_api::ProviderPhase::Observation,
                    forge_provider_api::FailureDisposition::Unchanged,
                ),
            }
        };
        let observation = reason.failure(native.operation, phase, disposition);
        let provider = self;
        forge_provider_api::retained_operation::Interruption::new(observation, async move {
            crate::operation::cleanup(async move {
                match target {
                    CleanupTarget::None => Ok(()),
                    CleanupTarget::Open(operation) => {
                        provider.collect_open_operation(&operation).await
                    }
                    CleanupTarget::Binding {
                        binding,
                        invocation,
                    } if changed => {
                        let session = match provider.binding(&binding).await {
                            Ok(session) => session,
                            Err(_) if provider.closed_bindings.lock().await.contains(&binding) => {
                                return Ok(());
                            }
                            Err(error) => return Err(error),
                        };
                        if let Some(scope) = invocation {
                            let successor = session
                                .active
                                .lock()
                                .await
                                .as_ref()
                                .is_some_and(|execution| execution.scope != scope);
                            if successor
                                || session
                                    .settlements
                                    .lock()
                                    .await
                                    .get(&scope)
                                    .is_some_and(Result::is_ok)
                            {
                                return Ok(());
                            }
                        }
                        session.fenced.store(true, Ordering::Release);
                        provider.close_binding(&binding).await
                    }
                    CleanupTarget::Binding { .. } => Ok(()),
                }
            })
            .await
        })
    }
}

pub(super) enum CleanupTarget {
    None,
    Open(forge_provider_api::OperationId),
    Binding {
        binding: BindingId,
        invocation: Option<forge_provider_api::InvocationScope>,
    },
}
