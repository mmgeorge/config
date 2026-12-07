use super::{AgentProfileAccess, BuiltinDefinition};

/// Describe the general-purpose profile and its inherited write scope.
pub(super) static DEFINITION: BuiltinDefinition = BuiltinDefinition {
    name: "worker",
    description: "Complete a general-purpose assignment from the parent.",
    default_access: AgentProfileAccess::Inherit,
};

/// Give the child standing instructions for each delegated task.
pub(super) const PROMPT: &str = "Complete the task assigned by your parent. \
    Stay within the scope of the assignment. Other agents may be working in the same \
    workspace, so preserve their changes. If you find a conflict or need a change \
    outside your scope, tell your parent where and why.\n\n\
    Report what you accomplished, what you verified, and what remains open.";
