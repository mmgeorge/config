use serde::{Deserialize, Serialize};

/// Read model controls selected for a manual child assignment.
#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct AgentPromptSelection {
    /// Provider catalog identity selected for this assignment.
    pub model: Option<String>,
    /// Reasoning preset selected for the model.
    pub effort: Option<String>,
    /// Context tier advertised by the selected model.
    pub context_window: Option<String>,
    /// Service tier supported by the selected provider and model.
    pub service_tier: Option<String>,
}

impl AgentPromptSelection {
    /// Compare explicit values with the child assignment selected at admission.
    pub(crate) fn matches(&self, selection: &AgentSelection) -> bool {
        self.model.as_deref().is_none_or(|model| {
            model == "inherit" || model == "default" || model == selection.model
        }) && self.effort.as_deref().is_none_or(|effort| {
            effort == "inherit" || effort == "default" || effort == selection.reasoning_effort
        }) && self.context_window.as_deref().is_none_or(|context| {
            context == "inherit"
                || context == "default"
                || Some(context) == selection.context_window.as_deref()
        }) && self.service_tier.as_deref().is_none_or(|tier| {
            tier == "inherit"
                || serde_json::to_value(selection.service_tier)
                    .is_ok_and(|selected| selected == tier)
        })
    }
}

#[derive(Clone, Debug, Deserialize, Serialize)]
/// Persists a child's resolved provider selection and inherited execution authority.
pub struct AgentSelection {
    /// Captures the selected profile so later edits cannot change this child.
    pub profile: String,
    pub instructions: String,
    /// Retain the built-in identity for future assignments.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) builtin: Option<super::BuiltinAgentId>,
    /// Chooses the adapter independently of the root provider.
    pub provider: crate::provider::ProviderId,
    /// Keep the child's inherited-history instructions across follow-ups and reopen.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub forked: bool,
    /// Retains the advertised model selected before task admission.
    pub model: String,
    /// Retains reasoning validated against that model's supported choices.
    pub reasoning_effort: String,
    /// Retains the selected provider context tier.
    pub context_window: Option<String>,
    /// Retains a compatible provider service tier.
    pub service_tier: crate::provider::ServiceTier,
    /// Prevents cross-provider creation from weakening the root's access policy.
    pub access: crate::session::AccessPolicy,
    /// Retains the root's effective approval mode.
    pub approval_mode: crate::session::ApprovalMode,
}

/// Narrow the current root policy by a child's admitted selection.
///
/// A child never gains write scope its selection gave up, such as a write-off profile, and a
/// root narrowed after admission still narrows the child. Every other dimension follows the
/// current root, which owns read scope, directory grants, and sandboxing.
pub(crate) fn effective_access(
    root: &crate::session::AccessPolicy,
    selection: &crate::session::AccessPolicy,
) -> crate::session::AccessPolicy {
    let mut access = root.clone();
    access.write_access = root.write_access.intersection(selection.write_access);
    access
}

/// Limit operations on the child's shared reservation to its effective access policy.
pub(crate) fn repository_access(
    access: &crate::session::AccessPolicy,
) -> crate::repository_access::RepositoryAccess {
    match access.write_access {
        crate::session::WriteScope::Off => crate::repository_access::RepositoryAccess::Read,
        crate::session::WriteScope::Workspace | crate::session::WriteScope::Full => {
            crate::repository_access::RepositoryAccess::Write
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::repository_access::RepositoryAccess;
    use crate::session::{AccessPolicy, WriteScope};

    fn policy(write_access: WriteScope) -> AccessPolicy {
        AccessPolicy {
            write_access,
            ..Default::default()
        }
    }

    /// The effective child policy, not profile wording, selects the reservation.
    #[test]
    fn repository_access_follows_effective_child_permissions() {
        for (root, selection, expected_write, expected_access) in [
            (
                WriteScope::Workspace,
                WriteScope::Workspace,
                WriteScope::Workspace,
                RepositoryAccess::Write,
            ),
            (
                WriteScope::Full,
                WriteScope::Workspace,
                WriteScope::Workspace,
                RepositoryAccess::Write,
            ),
            (
                WriteScope::Workspace,
                WriteScope::Off,
                WriteScope::Off,
                RepositoryAccess::Read,
            ),
            (
                WriteScope::Off,
                WriteScope::Workspace,
                WriteScope::Off,
                RepositoryAccess::Read,
            ),
            (
                WriteScope::Full,
                WriteScope::Full,
                WriteScope::Full,
                RepositoryAccess::Write,
            ),
        ] {
            let effective = effective_access(&policy(root), &policy(selection));
            assert_eq!(
                effective.write_access, expected_write,
                "{root:?} narrowed by {selection:?}"
            );
            assert_eq!(repository_access(&effective), expected_access);
        }
        let mut root = policy(WriteScope::Workspace);
        root.read_access = crate::session::DirectoryScope::Full;
        let effective = effective_access(&root, &policy(WriteScope::Off));
        assert_eq!(effective.read_access, crate::session::DirectoryScope::Full);
    }
}
