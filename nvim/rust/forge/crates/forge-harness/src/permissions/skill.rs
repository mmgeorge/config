use super::document::PermissionDecision;
use super::matcher::{PermissionEvaluation, PermissionTarget};
use crate::error::Result;
use crate::skill::SkillAccess;

/// Apply the selected bundles to an existing policy evaluation. A script grant
/// still requires checking the canonical source against the caller's read policy.
pub(crate) fn apply_grants(
    access: &SkillAccess,
    targets: &[PermissionTarget],
    evaluation: &mut PermissionEvaluation,
    evaluate_canonical: impl Fn(Vec<PermissionTarget>) -> Result<PermissionDecision>,
) -> Result<PermissionDecision> {
    if evaluation.decision == PermissionDecision::Deny {
        return Ok(PermissionDecision::Deny);
    }

    let mut granted = Vec::new();
    for target in targets.iter().chain(&evaluation.pending_target_list) {
        if !access.approves(target) {
            continue;
        }
        // Splitting a command into invocations may have stripped a redirect.
        if matches!(target, PermissionTarget::Command { .. })
            && evaluation
                .pending_command_list
                .iter()
                .any(|command| &command.target == target && command.source.contains(['>', '<']))
        {
            continue;
        }
        let reads = access
            .permission_paths(target)
            .into_iter()
            .map(|path| PermissionTarget::Read {
                path: path.display().to_string(),
            })
            .collect();
        if evaluate_canonical(reads)? == PermissionDecision::Deny {
            evaluation.decision = PermissionDecision::Deny;
            return Ok(PermissionDecision::Deny);
        }
        granted.push(target.clone());
    }
    evaluation
        .pending_target_list
        .retain(|target| !granted.contains(target));
    evaluation
        .pending_command_list
        .retain(|command| !granted.contains(&command.target));
    if evaluation.pending_target_list.is_empty() {
        evaluation.decision = PermissionDecision::Allow;
    }
    Ok(evaluation.decision)
}
