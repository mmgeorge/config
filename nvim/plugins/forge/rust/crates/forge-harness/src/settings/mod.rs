mod ask_model;
pub mod checks;
mod model_selection;
pub(crate) use model_selection::ModelSelectionError;
mod provider_features;
mod resolution;
mod resources;
mod store;
mod text_generation;
pub use text_generation::TextGenerationConfig;
/// Scoped utility generation preferences.
pub mod utility;
pub(crate) use ask_model::{AskModel, AskModelError};
pub(crate) use model_selection::ValidatedModelSelection;
pub(crate) use provider_features::ProviderFeatures;
pub(crate) use resolution::{
    SessionOrigin, SessionOverrides, SessionPermissions, resolved_defaults,
};
pub(crate) use resources::{load_resource_overrides, mcp_changes};
pub(crate) use store::SettingsSnapshot;
pub use store::SettingsStore;
pub(crate) use store::{InitialModel, UtilityPreferences};
pub use store::{PortableSettings, ProviderPreferences, SettingScope};
pub(crate) use store::{SettingTarget, SettingsCache, WorkspaceSettings};

/// Register the editor's global configuration directory before standalone or session reads.
pub(crate) fn register_config_directory(
    data_root: &std::path::Path,
    global_dir: &std::path::Path,
) -> crate::error::Result<()> {
    use crate::error::Context;
    let home = std::env::home_dir().context("missing home directory")?;
    forge_history::config_file::Paths::register(data_root, global_dir, &home)?;
    Ok(())
}
