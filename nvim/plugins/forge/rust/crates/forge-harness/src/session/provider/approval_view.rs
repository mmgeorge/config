//! Harness approval presentation and policy-choice records.
//!
//! Native adapters translate permission requests into semantic targets and receive only the
//! normalized `PermissionResponse`. Titles, offered rule choices, and resolution provenance
//! belong to host policy. The exchange retains the command ranges and deadlines shown to users.
use crate::error::Result;
use crate::session::approvals::directory::{DirectoryGrant, DirectoryOperation, DirectoryPolicy};
use crate::session::{InputDeadline, ResolutionSource};
use forge_shell::command::CommandNormalization;
use crate::session::approvals::shell;
use serde::{Deserialize, Serialize};
use std::path::Path;
use crate::session::approvals::command::{
    EXACT_COMMAND_PREFIX, broad_command_pattern, exact_command_pattern, normalize_command_in,
};
use crate::session::approvals::document::{
    CATEGORY_BASH, CATEGORY_EDIT, CATEGORY_ELEVATE, CATEGORY_MCP, CATEGORY_READ, CATEGORY_TOOL,
    CATEGORY_WEBFETCH,
};
use crate::session::approvals::matcher::{
    PendingCommand, PermissionEvaluation, PermissionRequest, PermissionTarget, path_starts_with,
};


/// Record the host decision selected for one approval item.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ApprovalResolution {
    AllowOnce,
    AllowExact,
    AllowBroad,
    DenyOnce,
    DenyExact,
    DenyBroad,
    /// Automatic denial by saved permissions or filesystem access policy.
    DenyPolicy,
    /// Automatic denial because approval prompts are disabled.
    DenyMode,
    /// Rejects an expired request without recording a persistent rule.
    TimedOut,
    Cancel,
}

/// Offer one host policy decision, with the rules or grant it would persist.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct ApprovalChoice {
    pub id: String,
    pub label: String,
    pub resolution: ApprovalResolution,
    #[serde(default)]
    pub rule_list: Vec<(String, String)>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub directory: Option<DirectoryGrant>,
}

/// Present one pending approval with its thread and item choices.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct ApprovalRequestView {
    pub id: String,
    #[serde(default, rename = "execution_owner", skip_serializing_if = "Option::is_none")]
    pub thread: Option<crate::session::provider::ThreadIdentity>,
    pub exchange_id: Option<String>,
    pub turn_id: Option<forge_provider_api::TurnId>,
    pub provider: Option<forge_provider_api::ProviderId>,
    pub reason: Option<String>,
    pub item_list: Vec<ApprovalItem>,
    /// Captures the original deadline independently of the active window.
    #[serde(default)]
    pub deadline: Option<InputDeadline>,
    /// Distinguishes automatic rejection from an explicit user decision.
    #[serde(default)]
    pub resolution_source: ResolutionSource,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
/// One unapproved target with choices scoped to that target.
pub struct ApprovalItem {
    pub id: String,
    pub title: String,
    pub detail: String,
    /// Full source commands containing this target, with all matching executable occurrences.
    pub command_list: Vec<ApprovalCommand>,
    pub choice_list: Vec<ApprovalChoice>,
}

pub use forge_exchange::approval::ApprovalCommand;

#[derive(Clone, Debug, Deserialize, Serialize)]
/// An explicit choice for one item in a pending approval request.
pub struct ApprovalAnswer {
    pub item_id: String,
    pub choice_id: String,
}

impl ApprovalRequestView {
    /// Build the view from the pending policy targets.
    pub(super) fn from_evaluation(
        request: &PermissionRequest,
        evaluation: &PermissionEvaluation,
        directory_policy: Option<&DirectoryPolicy>,
    ) -> Result<Self> {
        let item_list = evaluation
            .pending_target_list
            .iter()
            .enumerate()
            .map(|(index, target)| {
                let mut item = approval_item(target, index);
                item.command_list = command_context(&evaluation.pending_command_list, target);
                if let Some(policy) = directory_policy {
                    add_directory_choices(&mut item, target, policy)?;
                }
                Ok(item)
            })
            .collect::<Result<Vec<_>>>()?;
        Ok(Self {
            id: request.id.clone(),
            deadline: None,
            resolution_source: ResolutionSource::User,
            thread: None,
            exchange_id: None,
            turn_id: None,
            provider: Some(request.provider.clone()),
            reason: request.reason.clone(),
            item_list,
        })
    }
}

fn approval_item(target: &PermissionTarget, index: usize) -> ApprovalItem {
    let (title, detail) = match target {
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
        PermissionTarget::Elevate { target } => ("Elevate process".into(), target.clone()),
        PermissionTarget::Tool { target } => ("Call provider tool".into(), target.clone()),
        PermissionTarget::HostTool { name } => ("Call host tool".into(), name.clone()),
    };
    let normalization = match target {
        PermissionTarget::Command { command, shell } => {
            Some(normalize_command_in(command, shell.unwrap_or_default()))
        }
        _ => None,
    };
    let exact_rule_list = target_rule_list(target, normalization.as_ref(), false);
    let broad_rule_list = target_rule_list(target, normalization.as_ref(), true);
    let persistent = !exact_rule_list.is_empty();
    let mut item = ApprovalItem {
        id: index.to_string(),
        title,
        detail,
        command_list: Vec::new(),
        choice_list: vec![
            ApprovalChoice {
                id: "allow_once".into(),
                label: "Allow once".into(),
                resolution: ApprovalResolution::AllowOnce,
                rule_list: Vec::new(),
                directory: None,
            },
            ApprovalChoice {
                id: "allow_exact".into(),
                label: format!(
                    "Always allow exact: {}",
                    display_rule_list(&exact_rule_list)
                ),
                resolution: ApprovalResolution::AllowExact,
                rule_list: exact_rule_list.clone(),
                directory: None,
            },
            ApprovalChoice {
                id: "allow_broad".into(),
                label: format!(
                    "Always allow broad: {}",
                    display_rule_list(&broad_rule_list)
                ),
                resolution: ApprovalResolution::AllowBroad,
                rule_list: broad_rule_list.clone(),
                directory: None,
            },
            ApprovalChoice {
                id: "deny_once".into(),
                label: "Deny once".into(),
                resolution: ApprovalResolution::DenyOnce,
                rule_list: Vec::new(),
                directory: None,
            },
            ApprovalChoice {
                id: "deny_exact".into(),
                label: format!("Always deny exact: {}", display_rule_list(&exact_rule_list)),
                resolution: ApprovalResolution::DenyExact,
                rule_list: exact_rule_list,
                directory: None,
            },
            ApprovalChoice {
                id: "deny_broad".into(),
                label: format!("Always deny broad: {}", display_rule_list(&broad_rule_list)),
                resolution: ApprovalResolution::DenyBroad,
                rule_list: broad_rule_list,
                directory: None,
            },
            ApprovalChoice {
                id: "cancel".into(),
                label: "Reject all".into(),
                resolution: ApprovalResolution::Cancel,
                rule_list: Vec::new(),
                directory: None,
            },
        ],
    };
    if let Some(rule) = normalization.as_ref().and_then(subcommand_rule) {
        for (action, resolution) in [
            ("allow", ApprovalResolution::AllowBroad),
            ("deny", ApprovalResolution::DenyBroad),
        ] {
            let broad = item
                .choice_list
                .iter()
                .position(|choice| choice.resolution == resolution)
                .expect("each persistent action has a broad choice");
            item.choice_list.insert(
                broad,
                ApprovalChoice {
                    id: format!("{action}_subcommand"),
                    label: format!("Always {action} subcommand: {}", rule.1),
                    resolution,
                    rule_list: vec![rule.clone()],
                    directory: None,
                },
            );
        }
    }
    if !persistent {
        item.choice_list.retain(|choice| {
            matches!(
                choice.resolution,
                ApprovalResolution::AllowOnce
                    | ApprovalResolution::DenyOnce
                    | ApprovalResolution::Cancel
            )
        });
    }
    item
}

fn add_directory_choices(
    item: &mut ApprovalItem,
    target: &PermissionTarget,
    policy: &DirectoryPolicy,
) -> Result<()> {
    let Some(grant) = policy.grant(target)? else {
        return Ok(());
    };
    let workspace = dunce::canonicalize(&policy.workspace)?;
    if grant.operation == DirectoryOperation::Write
        || !path_starts_with(Path::new(&grant.path), &workspace)
    {
        use_directory_rules(item, &grant.path);
    }
    if let PermissionTarget::Write { path } = target
        && path_starts_with(Path::new(path), &workspace)
    {
        add_workspace_write_choice(item, &workspace, &grant.path);
    }
    if policy.settings_root.is_some() {
        let label = match grant.operation {
            DirectoryOperation::Read => "readable",
            DirectoryOperation::Write => "writable",
        };
        item.choice_list.insert(
            1,
            ApprovalChoice {
                id: "allow_global_directory".into(),
                label: format!("Allow and add to global {label} directories: {}", grant.path),
                resolution: ApprovalResolution::AllowOnce,
                rule_list: Vec::new(),
                directory: Some(grant),
            },
        );
    }
    Ok(())
}

fn use_directory_rules(item: &mut ApprovalItem, directory: &str) {
    for choice in &mut item.choice_list {
        let action = match choice.resolution {
            ApprovalResolution::AllowBroad => "allow",
            ApprovalResolution::DenyBroad => "deny",
            _ => continue,
        };
        for (_, pattern) in &mut choice.rule_list {
            *pattern = directory.to_owned();
        }
        choice.label = format!("Always {action} directory: {directory}");
    }
}

fn add_workspace_write_choice(item: &mut ApprovalItem, workspace: &Path, directory: &str) {
    if Path::new(directory) == workspace {
        item.choice_list.retain(|choice| choice.id != "allow_broad");
    }
    item.choice_list.insert(
        1,
        ApprovalChoice {
            id: "allow_workspace_write".into(),
            label: format!("Always allow writes in this workspace: {}", workspace.display()),
            resolution: ApprovalResolution::AllowBroad,
            rule_list: vec![(CATEGORY_EDIT.into(), workspace.to_string_lossy().into_owned())],
            directory: None,
        },
    );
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

fn target_rule_list(
    target: &PermissionTarget,
    normalization: Option<&CommandNormalization>,
    broad: bool,
) -> Vec<(String, String)> {
    let mut rule_list = Vec::new();
    match target {
        PermissionTarget::Unknown | PermissionTarget::UnknownFile { .. } => {}
        PermissionTarget::Command { .. } => {
            let Some(normalization) = normalization.filter(|result| result.failure.is_none()) else {
                return rule_list;
            };
            for invocation in &normalization.invocation_list {
                let pattern = if broad {
                    broad_command_pattern(invocation)
                } else {
                    exact_command_pattern(invocation)
                };
                if let Some(pattern) = pattern {
                    rule_list.push((CATEGORY_BASH.into(), pattern));
                }
            }
        }
        PermissionTarget::Read { path } => rule_list.push((
            CATEGORY_READ.into(),
            if broad { ".".into() } else { path.clone() },
        )),
        PermissionTarget::Write { path } => rule_list.push((
            CATEGORY_EDIT.into(),
            if broad { ".".into() } else { path.clone() },
        )),
        PermissionTarget::Network { target } => rule_list.push((
            CATEGORY_WEBFETCH.into(),
            if broad { "*".into() } else { target.clone() },
        )),
        PermissionTarget::Mcp { target } => rule_list.push((
            CATEGORY_MCP.into(),
            if broad {
                target
                    .split('/')
                    .next()
                    .map_or_else(|| "*".into(), |server| format!("{server}/*"))
            } else {
                target.clone()
            },
        )),
        PermissionTarget::Elevate { target } => rule_list.push((
            CATEGORY_ELEVATE.into(),
            if broad { "*".into() } else { target.clone() },
        )),
        PermissionTarget::Tool { target } => rule_list.push((
            CATEGORY_TOOL.into(),
            if broad { "*".into() } else { target.clone() },
        )),
        PermissionTarget::HostTool { name } => rule_list.push((
            CATEGORY_TOOL.into(),
            if broad { "*".into() } else { name.clone() },
        )),
    }
    rule_list.sort();
    rule_list.dedup();
    rule_list
}

fn display_rule_list(rule_list: &[(String, String)]) -> String {
    rule_list
        .iter()
        .map(|(category, pattern)| {
            let (label, pattern) = if category == CATEGORY_BASH {
                (
                    "shell",
                    pattern
                        .strip_prefix(EXACT_COMMAND_PREFIX)
                        .unwrap_or(pattern),
                )
            } else {
                (category.as_str(), pattern.as_str())
            };
            format!("{label} {pattern}")
        })
        .collect::<Vec<_>>()
        .join(", ")
}

/// Offer a two-word prefix only for a single invocation with a literal subcommand name.
fn subcommand_rule(normalization: &CommandNormalization) -> Option<(String, String)> {
    let [invocation] = normalization.invocation_list.as_slice() else {
        return None;
    };
    let [program, subcommand, ..] = invocation.token_list.as_slice() else {
        return None;
    };
    if normalization.failure.is_some()
        || !subcommand.starts_with(|first: char| first.is_ascii_alphanumeric())
        || ![program, subcommand].iter().all(|word| {
            word.chars()
                .all(|ch| ch.is_ascii_alphanumeric() || matches!(ch, '-' | '_' | '.'))
        })
    {
        return None;
    }
    Some((CATEGORY_BASH.into(), format!("{program} {subcommand} *")))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn command_choices_require_unambiguous_invocations() {
        let item = approval_item(
            &PermissionTarget::Command {
                command: "cargo --version; & $secret".into(),
                shell: None,
            },
            0,
        );
        assert_eq!(
            item.choice_list
                .iter()
                .map(|choice| choice.id.as_str())
                .collect::<Vec<_>>(),
            vec!["allow_once", "deny_once", "cancel"]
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
            let item = approval_item(
                &PermissionTarget::Command {
                    command: command.into(),
                    shell,
                },
                0,
            );
            for action in ["allow", "deny"] {
                let id = format!("{action}_{suffix}");
                let choice = item
                    .choice_list
                    .iter()
                    .find(|choice| choice.id == id)
                    .unwrap();
                assert_eq!(choice.rule_list, [(CATEGORY_BASH.into(), pattern.into())]);
            }
        }
    }
}
