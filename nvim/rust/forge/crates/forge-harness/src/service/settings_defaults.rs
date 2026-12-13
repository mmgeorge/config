use super::*;
use serde::{Deserialize, Serialize};

/// Provider-local defaults accepted without opening or mutating a conversation.
#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
struct ProviderDefaults {
    #[serde(skip_serializing_if = "Option::is_none")]
    model: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    effort: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    context_window: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    service_tier: Option<crate::provider::ServiceTier>,
    #[serde(skip_serializing_if = "Option::is_none")]
    ask_model: Option<crate::settings::AskModel>,
    #[serde(skip_serializing_if = "Option::is_none")]
    features: Option<std::collections::BTreeMap<String, bool>>,
}

pub(super) fn save(
    providers: forge_provider_api::registry::ProviderCatalog,
    settings: &mut crate::settings::SettingsStore,
    revision: u64,
    provider: &str,
    value: &Value,
) -> Result<()> {
    let patch: ProviderDefaults = serde_json::from_value(value.clone())?;
    if let Some(features) = &patch.features {
        for key in features.keys() {
            ensure!(
                providers
                    .features(provider)
                    .iter()
                    .any(|feature| feature.configure.is_some() && feature.id == key),
                "unknown or managed feature {provider}.{key}"
            );
        }
    }
    for value in [&patch.model, &patch.effort, &patch.context_window]
        .into_iter()
        .flatten()
    {
        ensure!(
            !value.trim().is_empty() && value.len() <= 256,
            "invalid provider default"
        );
    }
    settings.save_provider(revision, provider, &serde_json::to_value(patch)?)?;
    Ok(())
}

fn workspace_adapter(
    registry: &SessionControllerRegistry,
    provider: &str,
) -> Result<Arc<crate::provider::Provider>> {
    let kind = registry.runtime.providers.select(provider)?;
    let launch = registry
        .initialize
        .provider_launch_by_provider
        .get(&kind)
        .cloned()
        .or_else(|| {
            (kind == registry.initialize.provider.kind)
                .then(|| registry.initialize.provider.clone())
        })
        .unwrap_or_else(|| crate::provider::ProviderLaunch {
            kind,
            command: Vec::new(),
        });
    crate::provider::build(
        &registry.runtime.source,
        forge_provider_api::registry::ProviderPurpose::Discovery,
        launch,
        Arc::new(crate::provider::approval::PermissionCoordinator::new(
            registry.runtime.permission_store.clone(),
        )),
        registry.runtime.trace(),
        PathBuf::from(&registry.initialize.data_root),
    )
}

fn workspace_context(workspace: &str) -> forge_provider_api::QueryContext {
    forge_provider_api::QueryContext::Workspace(forge_provider_api::WorkspaceContext {
        workspace: workspace.to_owned(),
    })
}

/// Query provider metadata in a workspace before a prompt has a conversation.
pub(super) async fn catalog(
    registry: &SessionControllerRegistry,
    provider: &str,
    workspace: &str,
) -> Result<Value> {
    let adapter = workspace_adapter(registry, provider)?;
    let mut capability = adapter.descriptor().capability.clone();
    let result = tokio::time::timeout(
        Duration::from_secs(30),
        adapter.model_list(workspace_context(workspace)),
    )
    .await
    .context("defaults model catalog exceeded 30 seconds");
    let cleanup = tokio::time::timeout(Duration::from_secs(30), adapter.shutdown())
        .await
        .context("defaults model catalog cleanup exceeded 30 seconds");
    let models = result??;
    cleanup??;
    capability.effort_selection &= models.iter().any(|model| !model.reasoning.is_empty());
    Ok(json!({"models":models,"capability":capability}))
}

/// Query available skills for the workspace and provider of an unsent prompt.
pub(super) async fn skills(
    registry: &SessionControllerRegistry,
    provider: &str,
    workspace: &str,
) -> Result<Value> {
    let id = registry.runtime.providers.select(provider)?;
    let descriptor = registry.runtime.providers.descriptor(&id)?;
    if let Some(target) = descriptor.capability.integration.resource_target.as_deref() {
        let configured = crate::settings::SessionResources::load(
            registry.runtime.providers,
            Path::new(&registry.initialize.data_root),
            crate::provider::ResourceCatalogScope {
                workspace,
                session_id: "",
            },
            provider,
            target,
        )?;
        return Ok(serde_json::to_value(configured.skill)?);
    }
    let adapter = workspace_adapter(registry, provider)?;
    let result = tokio::time::timeout(
        Duration::from_secs(30),
        adapter.skill_list(workspace_context(workspace)),
    )
    .await
    .context("workspace skill catalog exceeded 30 seconds");
    let cleanup = tokio::time::timeout(Duration::from_secs(30), adapter.shutdown())
        .await
        .context("workspace skill catalog cleanup exceeded 30 seconds");
    let skills = result??;
    cleanup??;
    Ok(serde_json::to_value(skills)?)
}
