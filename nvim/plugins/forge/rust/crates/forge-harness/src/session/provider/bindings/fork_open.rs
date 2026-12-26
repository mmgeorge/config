use super::*;
use forge_provider_api::ProviderSessionId;

impl Provider {
    /// Copy the requested native history for a new session to resume.
    pub(crate) async fn thread_fork(
        &self,
        request: super::super::ProviderForkRequest,
    ) -> Result<ProviderSessionId, ProviderError> {
        let _source_thread = request.source.thread().map_err(|error| {
            failure_with_source(
                ProviderOperation::ThreadFork,
                ProviderErrorKind::Rejected,
                error,
            )
        })?;
        let _admission = self.provider_shared().await;
        self.ensure_admission(ProviderOperation::ThreadFork)?;
        // The same attempt observes one native copy instead of creating another.
        let id = forge_provider_api::OperationId::new(format!(
            "fork/{}/{}",
            request.target.thread_id(),
            request.attempt_id
        ))?;
        self.history_operations
            .fork(
                &self.binding_collection,
                id,
                self.prepare_fork_request(request),
            )
            .await
    }

    /// Check the open conversation without asking the adapter to inspect it again.
    pub(crate) async fn supports_live_fork(&self, identity: &ThreadIdentity) -> bool {
        use forge_provider_api::capability::CapabilityId;

        let Some(thread) = self.threads.lock().await.get(identity).cloned() else {
            return false;
        };
        thread.open_binding.get().is_some()
            && thread
                .event_progress
                .state
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .capabilities()
                .is_some_and(|manifest| manifest.supports(CapabilityId::LiveFork))
    }

    /// Capture the exact source generation and target resources before native fork admission.
    async fn prepare_fork_request(
        &self,
        request: super::super::ProviderForkRequest,
    ) -> Result<forge_provider_api::SessionForkRequest, ProviderError> {
        let identity = request.target;
        let scope = super::super::ResourceCatalogScope {
            workspace: &request.source.workspace,
            session_id: identity.session_id().as_str(),
        };
        let descriptor = self.descriptor();
        let resources = match descriptor.capability.integration.native_resources {
            true => crate::settings::load_resource_overrides(&self.root, scope, descriptor, None)
                .map_err(|error| {
                failure_with_source(
                    ProviderOperation::ThreadFork,
                    ProviderErrorKind::Rejected,
                    error,
                )
            })?,
            false => Default::default(),
        };
        let model = request.source.model_selection();
        // The forked target opens with its own binding and delivery record.
        let system_instructions = request
            .source
            .open_instructions(descriptor.capability.integration.context_channel);
        let source = self
            .fork_source(&request.source, request.checkpoint_id)
            .await?;
        let target = forge_provider_api::ForkTarget {
            thread_id: identity.thread_id(),
            workspace: request.source.workspace,
            configuration: forge_provider_api::SessionConfiguration {
                model,
                access: request.source.access,
                approval: request.source.approval_mode,
                resources,
            },
            system_instructions,
        };
        Ok(forge_provider_api::SessionForkRequest { source, target })
    }

    /// Resolve the fork source while the caller holds provider admission.
    async fn fork_source(
        &self,
        request: &ProviderRequest,
        checkpoint_id: Option<String>,
    ) -> Result<forge_provider_api::ForkSource, ProviderError> {
        use forge_provider_api::{CheckpointId, ForkSource};

        let Some(checkpoint_id) = checkpoint_id else {
            let identity = request.thread().map_err(|error| {
                failure_with_source(
                    ProviderOperation::ThreadFork,
                    ProviderErrorKind::Rejected,
                    error,
                )
            })?;
            let (binding, _permit) = self
                .reserve_binding_read(ProviderOperation::ThreadFork, &identity, None)
                .await?;
            if self.binding_collection.ambiguous(&binding) {
                return Err(ProviderError::Execution(
                    forge_provider_api::ExecutionError::ownership_conflict(),
                ));
            }
            return Ok(ForkSource::Binding(binding));
        };
        let checkpoint = CheckpointId::new(checkpoint_id).map_err(|error| {
            failure_with_source(
                ProviderOperation::ThreadFork,
                ProviderErrorKind::Rejected,
                error,
            )
        })?;
        let provider_session_id = request.provider_session_id.clone().ok_or_else(|| {
            failure(
                ProviderOperation::ThreadFork,
                ProviderErrorKind::SessionMissing,
            )
        })?;
        Ok(ForkSource::Checkpoint {
            provider_session_id,
            checkpoint,
        })
    }
}
