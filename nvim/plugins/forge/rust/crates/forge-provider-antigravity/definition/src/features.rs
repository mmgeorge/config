use forge_provider_api::registration::{LaunchFeature, LaunchSetting};

pub(crate) const FEATURES: &[LaunchFeature] = &[LaunchFeature {
    id: "scheduler",
    label: "Native scheduler",
    description: "Forge disables Antigravity’s scheduler to prevent it from starting work outside the turns managed by Forge.",
    setting: LaunchSetting::Managed(false),
}];
