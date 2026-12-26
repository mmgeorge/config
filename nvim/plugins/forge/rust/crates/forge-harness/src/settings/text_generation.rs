use std::path::PathBuf;

/// Provider settings for one-shot generation without a conversation lease.
#[derive(Clone, Debug, serde::Deserialize, serde::Serialize)]
#[serde(deny_unknown_fields)]
pub struct TextGenerationConfig {
    pub provider: crate::session::provider::ProviderLaunch,
    pub model: String,
    /// Explicit effort for the isolated request, independent of the active conversation.
    pub reasoning_effort: Option<String>,
    #[serde(default)]
    /// Provider speed for the isolated request, independent of the active conversation.
    pub service_tier: crate::session::provider::ServiceTier,
    pub data_root: PathBuf,
}
