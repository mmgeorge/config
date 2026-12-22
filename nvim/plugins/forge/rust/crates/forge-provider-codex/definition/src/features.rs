use forge_provider_api::registration::{LaunchSetting, ProviderFeature};

pub(crate) const FEATURES: &[ProviderFeature] = &[
    ProviderFeature {
        id: "model_context_window",
        label: "Context window",
        description: "Enter a positive token count or Auto to use Codex settings. This applies across models. It leaves the automatic compaction threshold unchanged.",
        setting: LaunchSetting::ContextWindow(|command, tokens| {
            command.push("-c".into());
            command.push(format!("model_context_window={tokens}"));
        }),
    },
    ProviderFeature {
        id: "async_compaction",
        label: "Background compaction",
        description: "Codex can summarize older context in the background while work continues. This experimental feature changes how Codex compacts context. The Compact switch and threshold in Models still control when Forge requests a summary.",
        setting: LaunchSetting::Switch { enabled: false, configure },
    },
    ProviderFeature {
        id: "goals",
        label: "Native goals",
        description: "Forge tracks goals, progress and completion with /goal. A second goal in Codex could continue independently of the Forge task.",
        setting: LaunchSetting::Managed(false),
    },
    ProviderFeature {
        id: "multi_agent",
        label: "Native agent tools",
        description: "Forge starts and manages child agents through its agent tools. This keeps child permissions, progress and cancellation together in the parent session.",
        setting: LaunchSetting::Managed(false),
    },
    ProviderFeature {
        id: "update_plan",
        label: "Native plan tracking",
        description: "Forge owns the plan, review and implementation steps. Codex cannot maintain a separate checklist with update_plan.",
        setting: LaunchSetting::Managed(false),
    },
    ProviderFeature {
        id: "request_user_input",
        label: "Native questions",
        description: "Forge routes questions through its question tools so you can review options and answer while work continues.",
        setting: LaunchSetting::Managed(false),
    },
    ProviderFeature {
        id: "experimental_api",
        label: "Experimental app-server API",
        description: "Forge requests experimental protocol support when it connects to Codex. The adapter relies on this handshake to access app-server capabilities beyond the stable API.",
        setting: LaunchSetting::Managed(true),
    },
    ProviderFeature {
        id: "memory",
        label: "Memory",
        description: "Forge prevents Codex from generating memories or loading them into future chats. You can still resume a saved Forge conversation.",
        setting: LaunchSetting::Managed(false),
    },
];

fn configure(command: &mut Vec<String>, feature: &str, enabled: bool) {
    let flag = if enabled { "--enable" } else { "--disable" };
    command.push(flag.into());
    command.push(feature.into());
}
