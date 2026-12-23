mod ask_model;
mod catalog;
mod import;
mod model_selection;
mod provider_features;
mod receipt;
mod resolution;
mod resources;
mod store;
mod text_generation;
pub use text_generation::TextGenerationConfig;
/// Scoped utility generation preferences.
pub mod utility;
pub use ask_model::AskModel;
pub(crate) use ask_model::AskModelError;
pub(crate) use catalog::ServerResource;
pub(crate) use catalog::SkillResource;
pub use import::ImportKind;
pub(crate) use import::{ImportedResource, NativeImport};
pub(crate) use model_selection::{ModelSelectionError, ValidatedModelSelection};
pub(crate) use provider_features::ProviderFeatures;
pub(crate) use receipt::SettingsRequest;
pub use resolution::WriteRestriction;
pub(crate) use resolution::{
    SessionOrigin, SessionOverrides, SessionPermissions, resolved_defaults,
};
pub(crate) use resources::{SessionResources, mcp_changes, select_skills};
pub use store::{
    ApplicationState, BackgroundModel, BackgroundPreferences, InitialModel, PortableSettings,
    ProviderPreferences, SettingScope, SettingsApplication, SettingsSnapshot, SettingsStore,
};
pub(crate) use store::{IntentCommit, SettingTarget, SettingsCache, WorkspaceSettings};

/// Register the editor's global configuration directory before standalone or session reads.
pub fn register_config_directory(
    data_root: &std::path::Path,
    global_dir: &std::path::Path,
) -> crate::error::Result<()> {
    use crate::error::Context;
    let home = std::env::home_dir().context("missing home directory")?;
    forge_history::config_file::Paths::register(data_root, global_dir, &home)?;
    Ok(())
}
