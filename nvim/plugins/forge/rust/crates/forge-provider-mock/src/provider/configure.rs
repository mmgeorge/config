use super::*;

impl MockProvider {
    pub(super) async fn configure(
        &self,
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
                ProviderErrorKind::ExecutionActive,
            ));
        }
        validate_model_selection(&configuration.model)?;
        running_operation::start_mutation()?;
        *session.model.lock().await = configuration.model.clone();
        *session.access.lock().await = configuration.access.clone();
        *session.approval.lock().await = configuration.approval;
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
        .map_err(|_| {
            capability::UnsupportedCapabilityError(capability::ProviderFeature::ServiceTier)
        })?;
    if model
        .model
        .as_deref()
        .is_some_and(|model| !matches!(model, "mock-model" | "mock-alternate"))
    {
        return Err(failure(
            ProviderOperation::ThreadConfigure,
            ProviderErrorKind::Rejected,
        ));
    }
    if model
        .context_window
        .as_deref()
        .is_some_and(|window| window != "default")
    {
        return Err(capability::UnsupportedCapabilityError(
            capability::ProviderFeature::ContextWindowSelection,
        )
        .into());
    }
    if let ReasoningSelection::Level(level) = &model.reasoning
        && !["low", "medium", "high"].contains(&level.as_str())
    {
        return Err(capability::UnsupportedCapabilityError(
            capability::ProviderFeature::EffortSelection,
        )
        .into());
    }
    Ok(())
}
