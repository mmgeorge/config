use super::*;

impl MockProvider {
    pub(super) async fn list_models(
        &self,
        query: forge_provider_api::catalog::QueryContext,
    ) -> Result<Vec<ProviderModel>, ProviderError> {
        running_operation::start_mutation()?;
        let selected = match query {
            forge_provider_api::catalog::QueryContext::Workspace(_) => None,
            forge_provider_api::catalog::QueryContext::Binding(binding) => {
                Some(self.binding(&binding, ProviderOperation::ModelList).await?)
            }
        };
        let (selected_reasoning, selected_context_window) = if let Some(session) = selected {
            let model = session.model.lock().await;
            let reasoning = match &model.reasoning {
                ReasoningSelection::Default => Some("medium".into()),
                ReasoningSelection::Lowest => Some("low".into()),
                ReasoningSelection::Level(level) => Some(level.clone()),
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
        query: forge_provider_api::catalog::QueryContext,
    ) -> Result<Vec<forge_provider_api::catalog::SkillDefinition>, ProviderError> {
        running_operation::start_mutation()?;
        if let forge_provider_api::catalog::QueryContext::Binding(binding) = query {
            self.binding(&binding, ProviderOperation::SkillList).await?;
        }
        Ok(Vec::new())
    }

    pub(super) async fn list_mcp_servers(
        &self,
        query: forge_provider_api::catalog::McpQuery,
    ) -> Result<Vec<forge_provider_api::catalog::McpDefinition>, ProviderError> {
        running_operation::start_mutation()?;
        if let forge_provider_api::catalog::QueryContext::Binding(binding) = query.context() {
            self.binding(binding, ProviderOperation::McpList).await?;
        }
        Ok(Vec::new())
    }
}
