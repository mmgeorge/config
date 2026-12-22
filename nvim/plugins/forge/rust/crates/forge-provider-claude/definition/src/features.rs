use forge_provider_api::registration::{LaunchSetting, ProviderFeature};

pub(crate) const FEATURES: &[ProviderFeature] = &[
    ProviderFeature {
        id: "agents",
        label: "Native agent tools",
        description: "Forge manages child agents and their access to the workspace. Claude Code cannot launch a separate tree of native agents.",
        setting: LaunchSetting::Managed(false),
    },
    ProviderFeature {
        id: "tasks",
        label: "Native plan and task tools",
        description: "Forge manages plans, reviews and task progress. Claude Code’s own plan mode and task list would track separate state.",
        setting: LaunchSetting::Managed(false),
    },
    ProviderFeature {
        id: "questions",
        label: "Native questions",
        description: "Forge collects your answers through its question tools. Claude Code’s separate question prompt is unavailable.",
        setting: LaunchSetting::Managed(false),
    },
    ProviderFeature {
        id: "auto_memory",
        label: "Auto memory",
        description: "Claude Code cannot automatically write project memories for later sessions. This does not disable explicit project instructions.",
        setting: LaunchSetting::Managed(false),
    },
];
