use crate::registry::ProviderFeature;

pub(crate) const FEATURES: &[ProviderFeature] = &[
    ProviderFeature {
        id: "scheduler",
        label: "Native scheduler",
        description: "Forge disables Antigravity’s scheduler to prevent it from starting work outside the turns managed by Forge.",
        enabled: false,
        configure: None,
    },
];
