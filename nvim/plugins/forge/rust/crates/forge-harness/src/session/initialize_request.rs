//! Read the editor's request to open a session.

use std::collections::HashMap;
use std::path::PathBuf;

use serde::{Deserialize, Serialize};

use super::provider::{ProviderId, ProviderLaunch};

/// Installation paths reported by the connected client for configuration inspection.
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct SourceLocations {
    /// Shared Rust workspace.
    pub forge_rust: Option<PathBuf>,
    /// Editor integration source directory.
    pub editor_source: Option<PathBuf>,
    /// Contributor documentation entry point.
    pub documentation: Option<PathBuf>,
}

/// Initialization state supplied by the editor.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct InitializeRequest {
    /// Tool-free background session.
    #[serde(default)]
    pub background: bool,
    #[serde(default)]
    /// Forge configuration directory, independent of the workspace.
    pub config_dir: Option<String>,
    /// Informational paths independent of storage and access policy.
    #[serde(default)]
    pub source_locations: SourceLocations,
    pub data_root: String,
    #[serde(default)]
    pub permission_file: Option<String>,
    pub workspace: String,
    pub client_id: String,
    pub provider: ProviderLaunch,
    #[serde(default)]
    /// Provider launches for root sessions.
    pub provider_launch_by_provider: HashMap<ProviderId, ProviderLaunch>,
    #[serde(default = "default_selection")]
    pub model: String,
    #[serde(default = "default_selection")]
    pub effort: String,
    pub session_id: Option<String>,
    #[serde(default)]
    pub new_session_name: Option<String>,
    #[serde(default = "default_goal_max_turns")]
    pub goal_max_turns: u32,
}

pub(super) fn default_selection() -> String {
    "default".into()
}

pub(super) fn default_goal_max_turns() -> u32 {
    20
}
