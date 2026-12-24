use forge_provider_api::access::AccessPolicy;
use forge_provider_api::capability::{ProviderFeature, UnsupportedCapabilityError};
use serde::Serialize;

/// Keep validated native isolation choices inside the Codex adapter.
#[derive(Clone, Copy)]
enum IsolationMode {
    Default,
    #[cfg(windows)]
    Elevated,
    #[cfg(windows)]
    Unelevated,
    #[cfg(windows)]
    Mxc,
}

/// Apply access settings only after validating native isolation support.
pub struct CodexSecurity<'a> {
    access: &'a AccessPolicy,
    isolation: IsolationMode,
}

impl<'a> CodexSecurity<'a> {
    /// Create native security settings without interpreting unknown values as a default.
    pub fn new(access: &'a AccessPolicy) -> Result<Self, UnsupportedCapabilityError> {
        let isolation = match access.isolation_mode.as_deref() {
            None => IsolationMode::Default,
            #[cfg(windows)]
            Some("elevated") => IsolationMode::Elevated,
            #[cfg(windows)]
            Some("unelevated") => IsolationMode::Unelevated,
            #[cfg(windows)]
            Some("mxc") => IsolationMode::Mxc,
            Some(_) => return Err(UnsupportedCapabilityError(ProviderFeature::IsolationMode)),
        };
        Ok(Self { access, isolation })
    }

    /// Configure thread isolation before any turn override.
    pub(super) fn thread(&self, isolated: bool) -> ThreadSecurity {
        let sandbox = if isolated || self.read_only() {
            "read-only"
        } else if self.access.sandbox {
            "workspace-write"
        } else {
            "danger-full-access"
        };
        ThreadSecurity {
            approval_policy: if isolated { "never" } else { "untrusted" },
            approvals_reviewer: "user",
            sandbox,
        }
    }

    /// Override persistent sandbox defaults when a binding or its policy changes.
    pub(super) fn config(&self, workspace: &str) -> SandboxConfig {
        #[cfg(not(windows))]
        let IsolationMode::Default = self.isolation;
        SandboxConfig {
            writable_roots: self.access.writable_roots(workspace),
            network_access: true,
            exclude_tmpdir_env_var: true,
            exclude_slash_tmp: true,
            #[cfg(windows)]
            sandbox: if matches!(self.isolation, IsolationMode::Unelevated) {
                "unelevated"
            } else {
                "elevated"
            },
            #[cfg(windows)]
            prefer_mxc: matches!(self.isolation, IsolationMode::Mxc),
        }
    }

    /// Replace sticky runtime roots on every turn, including return to ordinary work.
    pub(super) fn turn(&self, workspace: &str, isolated: bool, background: bool) -> TurnSecurity {
        TurnSecurity {
            runtime_workspace_roots: self
                .access
                .effective_write_roots
                .as_deref()
                .cloned()
                .unwrap_or_else(|| vec![workspace.to_owned()]),
            approval_policy: if isolated { "never" } else { "untrusted" },
            approvals_reviewer: "user",
            sandbox_policy: self.sandbox_policy(workspace, isolated, background),
        }
    }

    /// Build the native policy shared by thread updates and turn starts.
    pub(super) fn sandbox_policy(
        &self,
        workspace: &str,
        isolated: bool,
        background: bool,
    ) -> SandboxPolicy {
        if isolated || background || self.read_only() {
            SandboxPolicy::ReadOnly {
                network_access: !(isolated || background),
            }
        } else if self.access.sandbox {
            SandboxPolicy::WorkspaceWrite {
                writable_roots: self.access.writable_roots(workspace),
                network_access: true,
                exclude_slash_tmp: true,
                exclude_tmpdir_env_var: true,
            }
        } else {
            SandboxPolicy::DangerFullAccess
        }
    }

    fn read_only(&self) -> bool {
        self.access.sandbox
            && self.access.write_access == forge_provider_api::access::WriteScope::Off
    }
}

/// Native approval settings applied when opening or resuming a thread.
#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct ThreadSecurity {
    approval_policy: &'static str,
    approvals_reviewer: &'static str,
    sandbox: &'static str,
}

/// Native project sandbox settings stored under dotted config keys.
#[derive(Serialize)]
pub(super) struct SandboxConfig {
    #[serde(rename = "sandbox_workspace_write.writable_roots")]
    writable_roots: Vec<String>,
    #[serde(rename = "sandbox_workspace_write.network_access")]
    network_access: bool,
    #[serde(rename = "sandbox_workspace_write.exclude_tmpdir_env_var")]
    exclude_tmpdir_env_var: bool,
    #[serde(rename = "sandbox_workspace_write.exclude_slash_tmp")]
    exclude_slash_tmp: bool,
    #[cfg(windows)]
    #[serde(rename = "windows.sandbox")]
    sandbox: &'static str,
    #[cfg(windows)]
    #[serde(rename = "features.prefer_mxc")]
    prefer_mxc: bool,
}

/// Native approval and sandbox settings for an individual turn.
#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct TurnSecurity {
    runtime_workspace_roots: Vec<String>,
    approval_policy: &'static str,
    approvals_reviewer: &'static str,
    sandbox_policy: SandboxPolicy,
}

#[derive(PartialEq, Serialize)]
#[serde(
    tag = "type",
    rename_all = "camelCase",
    rename_all_fields = "camelCase"
)]
pub(super) enum SandboxPolicy {
    ReadOnly {
        network_access: bool,
    },
    WorkspaceWrite {
        writable_roots: Vec<String>,
        network_access: bool,
        exclude_slash_tmp: bool,
        exclude_tmpdir_env_var: bool,
    },
    DangerFullAccess,
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Enforce read-only access when the thread opens, before any turn override.
    #[test]
    fn write_off_uses_native_read_only() {
        let access = AccessPolicy {
            write_access: forge_provider_api::access::WriteScope::Off,
            ..Default::default()
        };
        let security = CodexSecurity::new(&access).unwrap();
        let thread = security.thread(false);
        assert_eq!(thread.approval_policy, "untrusted");
        assert_eq!(thread.sandbox, "read-only");
    }
}
