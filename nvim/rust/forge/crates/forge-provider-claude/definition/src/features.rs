use forge_provider_api::registration::ProviderFeature;

pub(crate) const FEATURES: &[ProviderFeature] = &[
    ProviderFeature {
        id: "agents",
        label: "Native agent tools",
        description: "Forge manages child agents and their access to the workspace. Claude Code cannot launch a separate tree of native agents.",
        enabled: false,
        configure: None,
    },
    ProviderFeature {
        id: "tasks",
        label: "Native plan and task tools",
        description: "Forge manages plans, reviews and task progress. Claude Code’s own plan mode and task list would track separate state.",
        enabled: false,
        configure: None,
    },
    ProviderFeature {
        id: "questions",
        label: "Native questions",
        description: "Forge collects your answers through its question tools. Claude Code’s separate question prompt is unavailable.",
        enabled: false,
        configure: None,
    },
    ProviderFeature {
        id: "auto_memory",
        label: "Auto memory",
        description: "Claude Code cannot automatically write project memories for later sessions. This does not disable explicit project instructions.",
        enabled: false,
        configure: None,
    },
];
