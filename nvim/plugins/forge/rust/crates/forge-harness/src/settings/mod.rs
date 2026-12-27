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
pub use store::{PortableSettings, ProviderPreferences, SettingScope, SettingsStore};
pub(crate) use {
  ask_model::{AskModel, AskModelError},
  model_selection::ValidatedModelSelection,
  provider_features::ProviderFeatures,
  resolution::{SessionOrigin, SessionOverrides, SessionPermissions, resolved_defaults},
  resources::{load_resource_overrides, mcp_changes},
  store::{
    InitialModel, SettingTarget, SettingsCache, SettingsSnapshot, UtilityPreferences,
    WorkspaceSettings,
  },
};

/// Register the editor's global configuration directory before standalone or
/// session reads.
pub(crate) fn register_config_directory(
  data_root: &std::path::Path,
  global_dir: &std::path::Path,
) -> crate::error::Result<()> {
  use crate::error::Context;
  let home = std::env::home_dir().context("missing home directory")?;
  forge_history::config_file::Paths::register(data_root, global_dir, &home)?;
  Ok(())
}
