use super::*;
use crate::protocol::settings::{ModelCatalog, ProviderDefaults};
use crate::session::provider::ProviderModel;

/// Resolve explicit defaults before the revisioned settings write. Leave unrelated patches offline.
pub(super) async fn resolve(
    registry: &SessionRegistry,
    provider: &str,
    workspace: &str,
    initial: crate::settings::InitialModel,
    patch: &mut ProviderDefaults,
) -> Result<()> {
    let catalog = catalog(registry, provider, workspace, initial).await?;
    if let Some(selection) = &mut patch.ask_model
        && selection.model.is_some()
    {
        *selection = selection
            .resolve_override(&catalog.models)
            .map_err(|error| crate::HarnessError::External(Box::new(error)))?;
    }
    Ok(())
}

pub(super) fn save(
    providers: forge_provider_api::registry::ProviderCatalog,
    settings: &mut crate::settings::SettingsStore,
    revision: u64,
    scope: crate::settings::SettingScope,
    workspace: &str,
    provider: &str,
    patch: &ProviderDefaults,
) -> Result<()> {
    if let Some(features) = &patch.features {
        for key in features.keys() {
            ensure!(
                providers
                    .features(provider)
                    .iter()
                    .any(|feature| feature.id == key
                        && matches!(
                            feature.setting,
                            forge_provider_api::registration::LaunchSetting::Switch { .. }
                        )),
                "unknown or managed feature {provider}.{key}"
            );
        }
    }
    settings.save_scoped_provider(
        revision,
        scope,
        workspace,
        provider,
        &crate::settings::ProviderPreferences::from(patch),
    )?;
    Ok(())
}

pub(super) fn workspace_adapter(
    registry: &SessionRegistry,
    provider: &str,
    workspace: &str,
) -> Result<Arc<crate::session::provider::Provider>> {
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
        .unwrap_or_else(|| crate::session::provider::ProviderLaunch {
            kind,
            command: Vec::new(),
        });
    let launch = registry
        .runtime
        .configured_provider_launch_for_workspace(launch, workspace)?;
    Ok(crate::session::provider::Provider::acquire(
        &registry.runtime.provider_instances,
        forge_provider_api::registry::ProviderPurpose::Discovery,
        launch,
        Arc::new(
            crate::session::provider::approval::PermissionCoordinator::new(
                registry.runtime.permission_store.clone(),
            ),
        ),
        PathBuf::from(&registry.initialize.data_root),
        Path::new(workspace),
    )?)
}

pub(super) fn workspace_context(workspace: &str) -> forge_provider_api::QueryContext {
    forge_provider_api::QueryContext::Workspace(forge_provider_api::WorkspaceContext {
        workspace: workspace.to_owned(),
    })
}

/// Query provider metadata in a workspace before a prompt has a conversation.
pub(super) async fn catalog(
    registry: &SessionRegistry,
    provider: &str,
    workspace: &str,
    mut initial_model: crate::settings::InitialModel,
) -> Result<ModelCatalog> {
    let adapter = registry.runtime.discovery_provider(provider, workspace)?;
    let mut capability = adapter.descriptor().capability.clone();
    let mut models = tokio::time::timeout(
        Duration::from_secs(30),
        adapter.model_list(workspace_context(workspace)),
    )
    .await
    .context("defaults model catalog exceeded 30 seconds")??;
    crate::session::provider::select_model_settings(&mut models, None);
    let selected = ProviderModel::resolve_model(&models, &initial_model.model)
        .or_else(|| ProviderModel::default_model(&models))
        .context("provider offers no concrete model")?;
    initial_model.model.clone_from(&selected.id);
    initial_model.model_label.clone_from(&selected.label);
    if !selected.reasoning.contains(&initial_model.effort) {
        initial_model.effort = selected.default_effort().unwrap_or("default").to_owned();
    }
    capability.effort_selection &= models.iter().any(|model| !model.reasoning.is_empty());
    Ok(ModelCatalog {
        models,
        capability,
        initial_model,
    })
}

/// Query available skills for the workspace and provider of an unsent prompt.
pub(super) async fn skills(
    registry: &SessionRegistry,
    provider: &str,
    workspace: &str,
) -> Result<Vec<crate::session::provider::SkillDefinition>> {
    let adapter = workspace_adapter(registry, provider, workspace)?;
    let result = adapter.reported_skills(workspace_context(workspace)).await;
    let cleanup = tokio::time::timeout(Duration::from_secs(30), adapter.shutdown())
        .await
        .context("workspace skill catalog cleanup exceeded 30 seconds");
    let skills = result?;
    cleanup??;
    Ok(skills)
}
