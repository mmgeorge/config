use super::*;

impl MockProvider {
    pub(super) async fn configure(
        &self,
        context: OperationContext,
        binding: &BindingId,
        configuration: SessionConfiguration,
    ) -> Result<ConfiguredSession, ProviderError> {
        let payload = (binding.clone(), configuration.clone());
        let operation = MockOperation::new(context.clone());
        let native_operation = operation.clone();
        let native = self.clone();
        let native_binding = binding.clone();
        let cleanup_binding = binding.clone();
        let cleanup = self.clone();
        self.operations
            .thread_configure
            .observe(
                context,
                ProviderOperation::ThreadConfigure,
                payload,
                async move {
                    let completed = native_operation.clone();
                    let result = native
                        .session_configure_native(native_operation, &native_binding, configuration)
                        .await;
                    completed.complete();
                    result
                },
                move |reason| {
                    let (observation, dispatched) =
                        operation.interrupt(reason, ProviderOperation::ThreadConfigure);
                    Interruption::new(observation, async move {
                        match dispatched {
                            NativeDispatch::Preparing => Ok(()),
                            NativeDispatch::Dispatched => {
                                cleanup.close_binding(&cleanup_binding).await
                            }
                        }
                    })
                },
            )
            .await
    }

    async fn session_configure_native(
        &self,
        operation: MockOperation,
        binding: &BindingId,
        configuration: SessionConfiguration,
    ) -> Result<ConfiguredSession, ProviderError> {
        let session = self
            .binding(binding, ProviderOperation::ThreadConfigure)
            .await?;
        let _admission = session.admission.lock().await;
        ensure_open(&session, ProviderOperation::ThreadConfigure)?;
        if session.active.lock().await.is_some() {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::ExecutionActive,
            ));
        }
        validate_model_selection(&configuration.model)?;
        if session.isolated
            && (!configuration.resources.skills.is_empty()
                || !configuration.resources.mcp.is_empty())
        {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::Policy,
            ));
        }
        operation.dispatch(ProviderOperation::ThreadConfigure)?;
        *session.model.lock().await = configuration.model.clone();
        *session.access.lock().await = configuration.access.clone();
        *session.approval.lock().await = configuration.approval;
        *session.selection.lock().await = configuration.resources.clone();
        operation.finish(ProviderOperation::ThreadConfigure)?;
        Ok(ConfiguredSession {
            configuration,
            capabilities: mock_capabilities(),
            watermark: session.sink.watermark(),
        })
    }
}

/// Validate every normalized model option the deterministic mock advertises.
pub(super) fn validate_model_selection(
    model: &session::ModelSelection,
) -> Result<(), ProviderError> {
    let descriptor = REGISTRATION.registration().descriptor();
    model
        .service_tier
        .validate(&descriptor.capability)
        .map_err(|_| capability::UnsupportedCapability(capability::ProviderFeature::ServiceTier))?;
    if model
        .model
        .as_deref()
        .is_some_and(|model| !matches!(model, "mock-model" | "mock-alternate"))
    {
        return Err(failure(
            ProviderOperation::ThreadConfigure,
            ProviderFailureKind::Rejected,
        ));
    }
    if model
        .context_window
        .as_deref()
        .is_some_and(|window| window != "default")
    {
        return Err(capability::UnsupportedCapability(
            capability::ProviderFeature::ContextWindowSelection,
        )
        .into());
    }
    if let generation::ReasoningSelection::Level(level) = &model.reasoning
        && !["low", "medium", "high"].contains(&level.as_str())
    {
        return Err(capability::UnsupportedCapability(
            capability::ProviderFeature::EffortSelection,
        )
        .into());
    }
    Ok(())
}
