use super::*;

impl MockProvider {
    pub(super) async fn list_models(
        &self,
        context: OperationContext,
        query: QueryContext,
    ) -> Result<Vec<ProviderModel>, ProviderError> {
        let payload = query.clone();
        let operation = MockOperation::new(context.clone());
        let native_operation = operation.clone();
        let native = self.clone();

        self.operations
            .model_list
            .observe(
                context,
                ProviderOperation::ModelList,
                payload,
                async move {
                    let completed = native_operation.clone();
                    let result = native.model_list_native(native_operation, query).await;
                    completed.complete();
                    result
                },
                move |reason| {
                    let (observation, dispatched) =
                        operation.interrupt(reason, ProviderOperation::ModelList);
                    Interruption::new(observation, async move {
                        match dispatched {
                            NativeDispatch::Preparing => Ok(()),
                            NativeDispatch::Dispatched => Ok(()),
                        }
                    })
                },
            )
            .await
    }

    async fn model_list_native(
        &self,
        operation: MockOperation,
        query: forge_provider_api::catalog::QueryContext,
    ) -> Result<Vec<ProviderModel>, ProviderError> {
        operation.dispatch(ProviderOperation::ModelList)?;
        let selected = match query {
            forge_provider_api::catalog::QueryContext::Workspace(_)
                if self
                    .control
                    .binding_model_catalog
                    .load(std::sync::atomic::Ordering::Acquire) =>
            {
                return Err(capability::UnsupportedCapability(
                    capability::ProviderFeature::ModelSelection,
                )
                .into());
            }
            forge_provider_api::catalog::QueryContext::Workspace(_) => None,
            forge_provider_api::catalog::QueryContext::Binding(binding) => {
                Some(self.binding(&binding, ProviderOperation::ModelList).await?)
            }
        };
        let (selected_reasoning, selected_context_window) = if let Some(session) = selected {
            let model = session.model.lock().await;
            let reasoning = match &model.reasoning {
                generation::ReasoningSelection::Default => Some("medium".into()),
                generation::ReasoningSelection::Lowest => Some("low".into()),
                generation::ReasoningSelection::Level(level) => Some(level.clone()),
            };
            (reasoning, model.context_window.clone())
        } else {
            (None, None)
        };
        let primary = ProviderModel {
            service_tiers: vec![
                ServiceTier::Standard,
                ServiceTier::Fast,
                ServiceTier::Ultrafast,
            ],
            id: "mock-model".into(),
            label: None,
            reasoning: vec!["low".into(), "medium".into(), "high".into()],
            default_reasoning: Some("medium".into()),
            selected_reasoning,
            context_window: vec![ProviderContextWindow {
                id: "default".into(),
                token_limit: Some(100_000),
            }],
            default_context_window: Some("default".into()),
            selected_context_window,
            vision: false,
            description: Some("Deterministic provider-neutral test model.".into()),
            is_default: true,
        };
        let alternate = ProviderModel {
            id: "mock-alternate".into(),
            is_default: false,
            selected_reasoning: None,
            selected_context_window: None,
            ..primary.clone()
        };
        Ok(vec![primary, alternate])
    }

    pub(super) async fn list_skills(
        &self,
        context: OperationContext,
        query: QueryContext,
    ) -> Result<Vec<forge_provider_api::catalog::SkillDefinition>, ProviderError> {
        let payload = query.clone();
        let operation = MockOperation::new(context.clone());
        let native_operation = operation.clone();
        let native = self.clone();

        self.operations
            .skill_list
            .observe(
                context,
                ProviderOperation::SkillList,
                payload,
                async move {
                    let completed = native_operation.clone();
                    let result = native.skill_list_native(native_operation, query).await;
                    completed.complete();
                    result
                },
                move |reason| {
                    let (observation, dispatched) =
                        operation.interrupt(reason, ProviderOperation::SkillList);
                    Interruption::new(observation, async move {
                        match dispatched {
                            NativeDispatch::Preparing => Ok(()),
                            NativeDispatch::Dispatched => Ok(()),
                        }
                    })
                },
            )
            .await
    }

    async fn skill_list_native(
        &self,
        operation: MockOperation,
        query: forge_provider_api::catalog::QueryContext,
    ) -> Result<Vec<forge_provider_api::catalog::SkillDefinition>, ProviderError> {
        operation.dispatch(ProviderOperation::SkillList)?;
        match query {
            forge_provider_api::catalog::QueryContext::Workspace(_) => Ok(Vec::new()),
            forge_provider_api::catalog::QueryContext::Binding(binding) => Ok(self
                .binding(&binding, ProviderOperation::SkillList)
                .await?
                .selection
                .lock()
                .await
                .skills
                .clone()),
        }
    }

    pub(super) async fn list_mcp_servers(
        &self,
        context: OperationContext,
        query: McpQuery,
    ) -> Result<Vec<forge_provider_api::catalog::McpDefinition>, ProviderError> {
        let payload = query.clone();
        let operation = MockOperation::new(context.clone());
        let native_operation = operation.clone();
        let native = self.clone();

        self.operations
            .mcp_list
            .observe(
                context,
                ProviderOperation::McpList,
                payload,
                async move {
                    let completed = native_operation.clone();
                    let result = native.mcp_list_native(native_operation, query).await;
                    completed.complete();
                    result
                },
                move |reason| {
                    let (observation, dispatched) =
                        operation.interrupt(reason, ProviderOperation::McpList);
                    Interruption::new(observation, async move {
                        match dispatched {
                            NativeDispatch::Preparing => Ok(()),
                            NativeDispatch::Dispatched => Ok(()),
                        }
                    })
                },
            )
            .await
    }

    async fn mcp_list_native(
        &self,
        operation: MockOperation,
        query: forge_provider_api::catalog::McpQuery,
    ) -> Result<Vec<forge_provider_api::catalog::McpDefinition>, ProviderError> {
        operation.dispatch(ProviderOperation::McpList)?;
        let forge_provider_api::catalog::QueryContext::Binding(binding) = query.context() else {
            return Ok(Vec::new());
        };
        let session = self.binding(binding, ProviderOperation::McpList).await?;
        Ok(session
            .selection
            .lock()
            .await
            .mcp
            .iter()
            .filter(
                |launch| !matches!(&query, McpQuery::Details { name, .. } if name != &launch.name),
            )
            .map(|launch| forge_provider_api::catalog::McpDefinition {
                resource_id: None,
                scope: None,
                source_path: None,
                name: launch.name.clone(),
                transport: match &launch.transport {
                    session::McpTransport::Stdio { .. } => {
                        forge_provider_api::catalog::McpTransportKind::Stdio
                    }
                    session::McpTransport::Http { .. } => {
                        forge_provider_api::catalog::McpTransportKind::Http
                    }
                    session::McpTransport::Sse { .. } => {
                        forge_provider_api::catalog::McpTransportKind::Sse
                    }
                },
                enabled: true,
                status: forge_provider_api::catalog::McpStatus::Connected,
                status_detail: None,
                token_count: None,
                token_estimated: false,
                tools: Vec::new(),
                tool_error: None,
            })
            .collect())
    }
}
