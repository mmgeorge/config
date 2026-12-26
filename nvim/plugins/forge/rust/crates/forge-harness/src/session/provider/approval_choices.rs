//! Build the targets and choices an approval offers the user.
use crate::error::Result;
use crate::session::approvals::command::{
    EXACT_COMMAND_PREFIX, broad_command_pattern, exact_command_pattern, normalize_command_in,
};
use crate::session::approvals::directory::{DirectoryGrant, DirectoryOperation, DirectoryPolicy};
use crate::session::approvals::matcher::{
    PendingCommand, PermissionEvaluation, PermissionTarget, path_starts_with,
};
use crate::session::approvals::shell;
use forge_exchange::approval::{
    ApprovalChoiceError, ApprovalCommand, ApprovalRuleCategory, ApprovalRulePattern,
    ApprovalTargetId, PermissionApprovalChoice, PermissionApprovalTarget, PermissionDecision,
    PermissionRuleScope,
};
use forge_provider_api::SanitizedMessage;
use forge_shell::command::{CommandInvocation, CommandNormalization};
use std::path::Path;

/// Offer choices for every target the saved rules leave undecided.
pub(super) fn approval_targets(
    evaluation: &PermissionEvaluation,
    policy: &DirectoryPolicy,
) -> Result<Vec<PermissionApprovalTarget>> {
    evaluation
        .pending_target_list
        .iter()
        .enumerate()
        .map(|(index, target)| {
            let (title, detail) = describe(target);
            Ok(PermissionApprovalTarget {
                target_id: ApprovalTargetId::new(index.to_string())?,
                target: target.clone(),
                title,
                detail,
                commands: command_context(&evaluation.pending_command_list, target),
                choices: TargetRules::new(target, policy)?.choices()?,
            })
        })
        .collect()
}

/// Permit a request at the disclosed scope.
pub(super) fn allow(scope: PermissionRuleScope) -> PermissionDecision {
    PermissionDecision::Allow { scope }
}

/// Reject a request at the disclosed scope.
pub(super) fn deny(scope: PermissionRuleScope, reason: &str) -> Result<PermissionDecision> {
    Ok(PermissionDecision::Deny {
        scope,
        reason: SanitizedMessage::new(reason)?,
    })
}

/// Offer a decision for this request alone.
pub(super) fn once_choice(
    id: &str,
    label: &str,
    decision: PermissionDecision,
) -> Result<PermissionApprovalChoice> {
    Ok(PermissionApprovalChoice::new(
        id.into(),
        label.into(),
        decision,
        Vec::new(),
        Vec::new(),
    )?)
}

fn describe(target: &PermissionTarget) -> (String, String) {
    match target {
        PermissionTarget::Unknown => ("Unknown operation".into(), "The operation could not be normalized".into()),
        PermissionTarget::UnknownFile { operation } => (
            format!("{operation:?} path not supplied"),
            "The provider did not report a file path. Directory limits and protected paths cannot be verified. Allow only this request or reject it.".into(),
        ),
        PermissionTarget::Command { command, shell } => (
            "Run command".into(),
            crate::session::approvals::command::display_command(command, shell.unwrap_or_default()).source,
        ),
        PermissionTarget::Read { path } => ("Read path".into(), path.clone()),
        PermissionTarget::Write { path } => ("Write path".into(), path.clone()),
        PermissionTarget::Network { target } => ("Access network".into(), target.clone()),
        PermissionTarget::Mcp { target } => ("Call MCP tool".into(), target.clone()),
        PermissionTarget::Tool { target } => ("Call provider tool".into(), target.clone()),
        PermissionTarget::HostTool { name } => ("Call host tool".into(), name.clone()),
    }
}

/// Rules and directory access that one target's persistent choices would save.
#[derive(Default)]
struct TargetRules {
    /// Rules matching only this request. Empty when the target cannot be described by a rule.
    exact: Vec<ApprovalRulePattern>,
    subcommand: Option<ApprovalRulePattern>,
    broad: Vec<ApprovalRulePattern>,
    /// Directory covered by the broad rules, which their label then names.
    directory: Option<String>,
    /// Workspace offered for writes, when the target is inside it.
    writable_workspace: Option<String>,
    global_directory: Option<DirectoryGrant>,
}

impl TargetRules {
    fn new(target: &PermissionTarget, policy: &DirectoryPolicy) -> Result<Self> {
        let mut rules = Self::matching(target);
        let Some(grant) = policy.grant(target)? else {
            return Ok(rules);
        };
        let workspace = dunce::canonicalize(&policy.workspace)?;
        if grant.operation == DirectoryOperation::Write
            || !path_starts_with(Path::new(&grant.path), &workspace)
        {
            for rule in &mut rules.broad {
                rule.pattern.clone_from(&grant.path);
            }
            rules.directory = Some(grant.path.clone());
        }
        if let PermissionTarget::Write { path } = target
            && path_starts_with(Path::new(path), &workspace)
        {
            rules.writable_workspace = Some(workspace.to_string_lossy().into_owned());
        }
        rules.global_directory = policy.settings_root.is_some().then_some(grant);
        Ok(rules)
    }

    /// Derive rules from the target alone, before directory policy widens them.
    fn matching(target: &PermissionTarget) -> Self {
        use ApprovalRuleCategory as Category;
        let pair = |category, exact: &str, broad: String| Self {
            exact: vec![rule(category, exact)],
            broad: vec![rule(category, broad)],
            ..Self::default()
        };
        match target {
            PermissionTarget::Unknown | PermissionTarget::UnknownFile { .. } => Self::default(),
            PermissionTarget::Command { command, shell } => {
                Self::for_command(&normalize_command_in(command, shell.unwrap_or_default()))
            }
            PermissionTarget::Read { path } => pair(Category::Read, path, ".".into()),
            PermissionTarget::Write { path } => pair(Category::Write, path, ".".into()),
            PermissionTarget::Network { target } => pair(Category::Network, target, "*".into()),
            PermissionTarget::Mcp { target } => {
                let server = target.split('/').next().unwrap_or_default();
                pair(Category::Mcp, target, format!("{server}/*"))
            }
            PermissionTarget::Tool { target } => pair(Category::Tool, target, "*".into()),
            PermissionTarget::HostTool { name } => pair(Category::Tool, name, "*".into()),
        }
    }

    fn for_command(normalization: &CommandNormalization) -> Self {
        if normalization.failure.is_some() {
            return Self::default();
        }
        let rules = |pattern: fn(&CommandInvocation) -> Option<String>| -> Vec<_> {
            let mut patterns: Vec<_> = normalization
                .invocation_list
                .iter()
                .filter_map(pattern)
                .collect();
            patterns.sort();
            patterns.dedup();
            patterns
                .into_iter()
                .map(|pattern| rule(ApprovalRuleCategory::Command, pattern))
                .collect()
        };
        Self {
            exact: rules(exact_command_pattern),
            subcommand: subcommand_rule(normalization),
            broad: rules(broad_command_pattern),
            ..Self::default()
        }
    }

    /// List the choices in display order, with every allow before the denials.
    fn choices(self) -> Result<Vec<PermissionApprovalChoice>> {
        use PermissionRuleScope::{BroadRule, ExactRule, Once};
        let mut choices = vec![once_choice("allow_once", "Allow once", allow(Once))?];
        if let Some(grant) = &self.global_directory {
            let label = match grant.operation {
                DirectoryOperation::Read => "readable",
                DirectoryOperation::Write => "writable",
            };
            choices.push(PermissionApprovalChoice::new(
                "allow_global_directory".into(),
                format!(
                    "Allow and add to global {label} directories: {}",
                    grant.path
                ),
                allow(BroadRule),
                Vec::new(),
                vec![grant.clone()],
            )?);
        }
        if let Some(workspace) = &self.writable_workspace {
            choices.push(PermissionApprovalChoice::new(
                "allow_workspace_write".into(),
                format!("Always allow writes in this workspace: {workspace}"),
                allow(BroadRule),
                vec![rule(ApprovalRuleCategory::Write, workspace)],
                Vec::new(),
            )?);
        }
        let broad_allow =
            self.writable_workspace.is_none() || self.writable_workspace != self.directory;
        choices.extend(self.rule_choices(
            "allow",
            allow(ExactRule),
            allow(BroadRule),
            broad_allow,
        )?);
        let denied = |scope| deny(scope, "Permission denied");
        choices.push(once_choice("deny_once", "Deny once", denied(Once)?)?);
        choices.extend(self.rule_choices("deny", denied(ExactRule)?, denied(BroadRule)?, true)?);
        Ok(choices)
    }

    /// Offer to save the exact, subcommand and broad rules for one action.
    fn rule_choices(
        &self,
        action: &str,
        exact: PermissionDecision,
        broad: PermissionDecision,
        offer_broad: bool,
    ) -> Result<Vec<PermissionApprovalChoice>, ApprovalChoiceError> {
        if self.exact.is_empty() {
            return Ok(Vec::new());
        }
        let mut choices = vec![PermissionApprovalChoice::new(
            format!("{action}_exact"),
            format!("Always {action} exact: {}", display_rules(&self.exact)),
            exact,
            self.exact.clone(),
            Vec::new(),
        )?];
        if let Some(rule) = &self.subcommand {
            choices.push(PermissionApprovalChoice::new(
                format!("{action}_subcommand"),
                format!("Always {action} subcommand: {}", rule.pattern),
                broad.clone(),
                vec![rule.clone()],
                Vec::new(),
            )?);
        }
        if offer_broad {
            let label = match &self.directory {
                Some(directory) => format!("Always {action} directory: {directory}"),
                None => format!("Always {action} broad: {}", display_rules(&self.broad)),
            };
            choices.push(PermissionApprovalChoice::new(
                format!("{action}_broad"),
                label,
                broad,
                self.broad.clone(),
                Vec::new(),
            )?);
        }
        Ok(choices)
    }
}

fn rule(category: ApprovalRuleCategory, pattern: impl Into<String>) -> ApprovalRulePattern {
    ApprovalRulePattern {
        category,
        pattern: pattern.into(),
    }
}

fn command_context(
    pending_list: &[PendingCommand],
    target: &PermissionTarget,
) -> Vec<ApprovalCommand> {
    let mut result: Vec<ApprovalCommand> = Vec::new();
    for pending in pending_list
        .iter()
        .filter(|pending| pending.target == *target)
    {
        let display =
            crate::session::approvals::command::display_command(&pending.source, pending.shell);
        let Some(focus) = display.display_range(&pending.source_range) else {
            continue;
        };
        if let Some(context) = result
            .iter_mut()
            .find(|context| context.source == display.source && context.shell == display.shell)
        {
            context.focus_range_list.push(focus);
        } else {
            result.push(ApprovalCommand {
                highlight_list: shell::highlights(&display.source, display.shell),
                source: display.source,
                shell: display.shell,
                focus_range_list: vec![focus],
            });
        }
    }
    result
}

fn display_rules(rules: &[ApprovalRulePattern]) -> String {
    rules
        .iter()
        .map(|rule| {
            let pattern = rule.pattern.as_str();
            if rule.category == ApprovalRuleCategory::Command {
                let command = pattern
                    .strip_prefix(EXACT_COMMAND_PREFIX)
                    .unwrap_or(pattern);
                return format!("shell {command}");
            }
            format!("{} {pattern}", rule.category.saved_category())
        })
        .collect::<Vec<_>>()
        .join(", ")
}

/// Offer a two-word prefix only for a single invocation with a literal subcommand name.
fn subcommand_rule(normalization: &CommandNormalization) -> Option<ApprovalRulePattern> {
    let [invocation] = normalization.invocation_list.as_slice() else {
        return None;
    };
    let [program, subcommand, ..] = invocation.token_list.as_slice() else {
        return None;
    };
    if !subcommand.starts_with(|first: char| first.is_ascii_alphanumeric())
        || ![program, subcommand].iter().all(|word| {
            word.chars()
                .all(|ch| ch.is_ascii_alphanumeric() || matches!(ch, '-' | '_' | '.'))
        })
    {
        return None;
    }
    Some(rule(
        ApprovalRuleCategory::Command,
        format!("{program} {subcommand} *"),
    ))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn command_choices_require_unambiguous_invocations() -> Result<()> {
        let choices = |command: &str, shell| {
            TargetRules::matching(&PermissionTarget::Command {
                command: command.into(),
                shell,
            })
            .choices()
        };
        assert_eq!(
            choices("cargo --version; & $secret", None)?
                .iter()
                .map(PermissionApprovalChoice::choice_id)
                .collect::<Vec<_>>(),
            ["allow_once", "deny_once"]
        );

        for (command, shell, suffix, pattern) in [
            (
                "copilot --version",
                Some(forge_shell::shell::CommandShell::Zsh),
                "exact",
                "= copilot --version",
            ),
            (
                "git merge-tree main feature",
                None,
                "subcommand",
                "git merge-tree *",
            ),
        ] {
            let choices = choices(command, shell)?;
            for action in ["allow", "deny"] {
                let id = format!("{action}_{suffix}");
                let choice = choices
                    .iter()
                    .find(|choice| choice.choice_id() == id)
                    .unwrap();
                assert_eq!(
                    choice.rules(),
                    [rule(ApprovalRuleCategory::Command, pattern)]
                );
            }
        }
        Ok(())
    }
}
