//! Resolve portable files and conversation choices at their ownership boundaries.
use crate::protocol::settings::Layers;
use crate::session::{AccessPolicy, ApprovalMode, DirectoryScope, WriteScope};

use super::PortableSettings;

pub(crate) enum SessionOrigin {
    Fresh,
    Resume,
}

/// Keep writes disabled when the rest of the access group inherits its defaults.
#[derive(Clone, Copy, Debug, PartialEq, serde::Deserialize, serde::Serialize)]
#[serde(rename_all = "snake_case")]
pub enum WriteRestriction {
    Off,
}

/// Filesystem and approval choices owned by one conversation.
pub(crate) struct SessionPermissions {
    pub access: AccessPolicy,
    pub approval_mode: ApprovalMode,
}

/// Exclude conversation permissions and full access from file defaults.
#[derive(Default)]
pub(super) struct FileDefaults(PortableSettings);

impl FileDefaults {
    pub(super) fn read(mut layer: PortableSettings) -> Self {
        if let Some(access) = &mut layer.access {
            access.read_access = DirectoryScope::Workspace;
            if access.write_access == WriteScope::Full {
                access.write_access = WriteScope::Workspace;
            }
        }
        layer.approval_mode = layer
            .approval_mode
            .filter(|mode| *mode == ApprovalMode::Deny);
        layer.check_editing = None;
        layer.automatic_checks = None;
        layer.check_timing = None;
        layer.tui_test = None;
        layer.sandbox_override = None;
        layer.clear_sandbox_override = false;
        Self(layer)
    }

    pub(super) fn resolve(layers: &Layers) -> Self {
        let mut defaults = Self::default();
        for layer in [&layers.global, &layers.user, &layers.workspace] {
            defaults.overlay(layer);
        }
        defaults
    }

    pub(super) fn into_settings(self) -> PortableSettings {
        self.0
    }

    fn overlay(&mut self, layer: &PortableSettings) {
        let restricted = write_restricted(&self.0) || write_restricted(layer);
        self.0.inherit(layer.clone());
        self.0.write_access = None;
        if restricted {
            self.0
                .access
                .get_or_insert_with(Default::default)
                .write_access = WriteScope::Off;
        }
    }
}

/// Keep only choices that a conversation may own.
pub(crate) struct SessionOverrides(PortableSettings);

impl SessionOverrides {
    pub(crate) fn read(mut layer: PortableSettings) -> Self {
        // Older rows stored a complete policy. Only the sandbox choice follows the session.
        if let Some(access) = layer.access.take() {
            layer.sandbox_override.get_or_insert(access.sandbox);
        }
        layer.write_access = None;
        layer.approval_mode = None;
        layer.subagent_tools = None;
        layer.lsp_tools = None;
        layer.session_tools = None;
        layer.approval_timeout = None;
        layer.tool_timeout = None;
        layer.clear_sandbox_override = false;
        Self(layer)
    }

    pub(crate) fn for_fork(mut self) -> PortableSettings {
        self.0.sandbox_override = None;
        self.0.check_editing = None;
        self.0.tui_test = None;
        self.0
    }

    pub(crate) fn for_destination(self) -> PortableSettings {
        let mut settings = self.for_fork();
        settings.shell = None;
        settings.check_timing = None;
        settings.automatic_checks = None;
        settings.skill.clear();
        settings.mcp.clear();
        settings
    }

    pub(crate) fn patch(previous: PortableSettings, patch: &PortableSettings) -> PortableSettings {
        let mut settings = Self::read(previous).into_settings();
        settings.inherit(patch.clone());
        if patch.clear_sandbox_override {
            settings.sandbox_override = None;
        }
        Self::read(settings).into_settings()
    }

    pub(super) fn into_settings(self) -> PortableSettings {
        self.0
    }
}

/// Resolve each editor tab through its own scope, excluding conversation choices.
pub(crate) fn resolved_defaults(layers: &Layers) -> Layers {
    let mut defaults = FileDefaults::default();
    defaults.overlay(&layers.global);
    let global = defaults.0.clone();
    defaults.overlay(&layers.user);
    let user = defaults.0.clone();
    defaults.overlay(&layers.workspace);
    Layers {
        global,
        user,
        workspace: defaults.into_settings(),
        session: PortableSettings::default(),
    }
}

pub(super) fn write_restricted(layer: &PortableSettings) -> bool {
    layer.write_access.is_some()
        || layer
            .access
            .as_ref()
            .is_some_and(|access| access.write_access == WriteScope::Off)
}
