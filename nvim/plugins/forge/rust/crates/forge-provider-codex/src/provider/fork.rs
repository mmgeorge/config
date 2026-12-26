//! Copy native history and collect temporary fork writers.

use super::CodexProvider;
use super::configure::{resolve_model, validate_model_selection};
use super::session::ThreadReply;
use crate::error::failure;
use crate::resources::CodexResources;
use crate::security::CodexSecurity;
use crate::transport::requests::{History, OpenThread};
use crate::transport::rpc::NativeRpc;
use forge_provider_api::ProviderError;
use forge_provider_api::error::combine_errors;
use forge_provider_api::error::{ProviderErrorKind, ProviderOperation};
use forge_provider_api::session::BindingId;
use forge_provider_runtime::running_operation;
use std::sync::Arc;
use tokio::sync::Mutex;

impl CodexProvider {
    /// Copy native history into a new thread that no process keeps loaded.
    pub(super) async fn fork_history(
        &self,
        request: forge_provider_api::SessionForkRequest,
    ) -> Result<forge_provider_api::ProviderSessionId, ProviderError> {
        validate_model_selection(&request.target.configuration.model)?;
        let security = CodexSecurity::new(&request.target.configuration.access)?;
        let (thread_id, checkpoint, session) = match &request.source {
            forge_provider_api::ForkSource::Binding(id) => {
                let session = self.binding(id).await?;
                let thread = session.history_id();
                (thread, None, Some(session))
            }
            forge_provider_api::ForkSource::Checkpoint {
                provider_session_id,
                checkpoint,
            } => (provider_session_id.clone(), Some(checkpoint.clone()), None),
        };
        let admission = match session.as_ref() {
            Some(session) => Some(session.admission.lock().await),
            None => None,
        };
        if let Some(session) = &session {
            session.check_input_admission(ProviderOperation::ThreadFork)?;
            if session.history_id() != thread_id {
                return Err(failure(
                    ProviderOperation::ThreadFork,
                    ProviderErrorKind::HistoryConflict,
                ));
            }
        }
        let rpc = match &session {
            Some(session) => session.rpc.lock().await.shared(),
            None => self.catalog_connection().await?,
        };
        let model = resolve_model(
            &rpc,
            &request.target.configuration.model,
            ProviderOperation::ThreadFork,
        )
        .await?;
        // Fork only creates a history checkpoint. The next open negotiates the target model
        // and retains any private role files for the lifetime of the executing binding.
        let mut selection = request.target.configuration.resources;
        selection.native_agents = false;
        let mut resources = CodexResources::new(selection);
        let config = resources
            .configure(&rpc, &request.target.workspace, false)
            .await?;
        let parameters = OpenThread::new(
            &request.target.workspace,
            History::Existing {
                thread_id: thread_id.as_str(),
                exclude_turns: true,
                last_turn_id: checkpoint.as_ref().map(|id| id.as_str()),
            },
            &request.target.system_instructions,
            &model,
            &security,
            &config,
            false,
        );
        let result = async {
            let value = rpc
                .request::<ThreadReply>("thread/fork", parameters, ProviderOperation::ThreadFork)
                .await?;
            let reply = value.map_err(|source| {
                failure(ProviderOperation::ThreadFork, ProviderErrorKind::Protocol)
                    .with_source(source)
            })?;
            let id = forge_provider_api::ProviderSessionId::try_from(reply.thread.id).map_err(
                |source| {
                    failure(ProviderOperation::ThreadFork, ProviderErrorKind::Protocol)
                        .with_source(source)
                },
            )?;
            let operation = running_operation::current()
                .expect("fork retains its operation owner")
                .context
                .id()
                .clone();
            let target = Arc::new(PendingFork {
                operation: operation.clone(),
                target: id.clone(),
                rpc: rpc.clone(),
                source_binding: session.as_ref().map(|session| session.binding.id.clone()),
                cleanup: Mutex::new(()),
            });
            self.fork_targets
                .lock()
                .await
                .insert(operation, target.clone());
            // Fork creates a loaded writer in the source process. Complete its exact
            // release even if the host's wait expires before exposing durable history.
            running_operation::scope(None, self.collect_fork_target(&target)).await?;
            Ok(id)
        }
        .await;
        drop(admission);
        result
    }

    /// Release the same fork writer across cleanup retries without creating another target or touching its source.
    async fn collect_fork_target(&self, target: &Arc<PendingFork>) -> Result<(), ProviderError> {
        let _cleanup = target.cleanup.lock().await;
        if !self
            .fork_targets
            .lock()
            .await
            .get(&target.operation)
            .is_some_and(|retained| Arc::ptr_eq(retained, target))
        {
            return Ok(());
        }
        self.release_binding_writer(&target.rpc, &target.target, ProviderOperation::ThreadFork)
            .await?;
        self.fork_targets.lock().await.remove(&target.operation);
        Ok(())
    }

    /// Collect all known fork targets while their source native owners are still available.
    pub(super) async fn collect_fork_targets(
        &self,
        binding: Option<&BindingId>,
    ) -> Result<(), ProviderError> {
        let targets = self
            .fork_targets
            .lock()
            .await
            .values()
            .filter(|target| {
                binding.is_none_or(|binding| target.source_binding.as_ref() == Some(binding))
            })
            .cloned()
            .collect::<Vec<_>>();
        let mut errors = Vec::new();
        for target in targets {
            if let Err(error) =
                running_operation::scope(None, self.collect_fork_target(&target)).await
            {
                errors.push(error);
            }
        }
        combine_errors(errors)
    }
}

/// Retain the exact native fork writer until positive collection or its source runtime's successful close.
pub(super) struct PendingFork {
    pub(super) operation: forge_provider_api::OperationId,
    pub(super) target: forge_provider_api::ProviderSessionId,
    pub(super) rpc: Arc<NativeRpc>,
    pub(super) source_binding: Option<BindingId>,
    pub(super) cleanup: Mutex<()>,
}
