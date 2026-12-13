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
                || service_tier(tier).is_ok_and(|selected| selected == selection.service_tier)
        })
    }
}

pub use forge_exchange::agent::AgentSelection;

/// Decode profile and prompt tier names with the provider's wire spelling.
pub(super) fn service_tier(
    name: &str,
) -> Result<crate::provider::ServiceTier, serde::de::value::Error> {
    Deserialize::deserialize(serde::de::value::StrDeserializer::new(name))
}

/// Limit operations on the child's shared reservation to its effective access policy.
pub(crate) fn repository_access(
    access: &crate::session::AccessPolicy,
) -> crate::workspace_lock::RepositoryAccess {
    match access.write_access {
        crate::session::WriteScope::Off => crate::workspace_lock::RepositoryAccess::Read,
        crate::session::WriteScope::Workspace | crate::session::WriteScope::Full => {
            crate::workspace_lock::RepositoryAccess::Write
        }
    }
}
