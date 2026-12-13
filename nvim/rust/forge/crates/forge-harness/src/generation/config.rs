use std::path::PathBuf;

/// Defines provider settings for one-shot generation without a conversation lease.
#[derive(Clone, Debug, serde::Deserialize, serde::Serialize)]
#[serde(deny_unknown_fields)]
pub struct TextGenerationConfig {
    #[serde(alias = "backend")]
    pub provider: crate::provider::ProviderLaunch,
    pub model: String,
    /// Explicit effort for the isolated request, independent of the active conversation.
    pub reasoning_effort: Option<String>,
    #[serde(default)]
    /// Provider speed for Background requests, independent of the active conversation.
    pub service_tier: crate::provider::ServiceTier,
    /// Background default, overridden by saved per-session policy.
    #[serde(default = "background_compaction")]
    pub auto_compaction: crate::session::AutoCompaction,
    pub data_root: PathBuf,
}

fn background_compaction() -> crate::session::AutoCompaction {
    crate::session::AutoCompaction {
        enabled: true,
        ..Default::default()
    }
}
