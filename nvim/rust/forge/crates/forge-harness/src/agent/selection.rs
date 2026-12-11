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
    /// The root's access policy at spawn, with the child's resolved write scope.
    ///
    /// Every dispatch of this child uses this snapshot. Later changes to the root's access never
    /// reach an existing child.
    pub access: crate::session::AccessPolicy,
    /// The root's approval mode at spawn, applied to every dispatch of this child.
    pub approval_mode: crate::session::ApprovalMode,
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

    /// The child's own write scope, not profile wording, selects the reservation.
    #[test]
    fn repository_access_follows_child_write_scope() {
        for (write_access, expected) in [
            (WriteScope::Off, RepositoryAccess::Read),
            (WriteScope::Workspace, RepositoryAccess::Write),
            (WriteScope::Full, RepositoryAccess::Write),
        ] {
            assert_eq!(repository_access(&policy(write_access)), expected);
        }
    }
}
