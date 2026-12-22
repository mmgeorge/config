use forge_provider_api::registration::{LaunchSetting, ProviderFeature};

pub(crate) const FEATURES: &[ProviderFeature] = &[
    ProviderFeature {
        id: "autopilot",
        label: "Autopilot continuation",
        description: "Forge decides when a task needs another turn. Copilot cannot continue autonomously after Forge ends a turn.",
        setting: LaunchSetting::Managed(false),
    },
    ProviderFeature {
        id: "workflow",
        label: "Native workflow tools",
        description: "Forge handles planning and questions. Copilot owns delegation when agents are enabled.",
        setting: LaunchSetting::Managed(false),
    },
    ProviderFeature {
        id: "tool_search",
        label: "Native tool search",
        description: "Forge selects the tools available to each session. Copilot’s own tool search is excluded from that set.",
        setting: LaunchSetting::Managed(false),
    },
    ProviderFeature {
        id: "memory",
        label: "Memory",
        description: "Forge keeps Copilot memory off so saved facts from other chats do not become additional instructions. Forge session history remains available.",
        setting: LaunchSetting::Managed(false),
    },
];
