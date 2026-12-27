use super::*;

/// Capture the exact source generation and target resources before native fork admission.
pub(super) async fn prepare_fork_request(
    provider: &Provider,
    request: super::super::ProviderForkRequest,
) -> Result<forge_provider_api::SessionForkRequest, ProviderError> {
    let identity = request.target;
    let scope = super::super::ResourceCatalogScope {
        workspace: &request.source.workspace,
        session_id: identity.session_id().as_str(),
    };
    let descriptor = provider.descriptor();
    let resources = match descriptor.capability.integration.native_resources {
        true => crate::settings::load_resource_overrides(&provider.root, scope, descriptor, None)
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
    let source = fork_source(provider, &request.source, request.checkpoint_id)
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
    provider: &Provider,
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
        let (binding, _permit) = native_read::reserve_binding_read(provider, ProviderOperation::ThreadFork, &identity, None)
            .await?;
        if provider.binding_collection.ambiguous(&binding) {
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
