use super::command::{
    CommandInvocation, CommandNormalization, EXACT_COMMAND_PREFIX, command_token_list,
};
use super::document::{
    CATEGORY_BASH, CATEGORY_EDIT, CATEGORY_ELEVATE, CATEGORY_MCP, CATEGORY_READ, CATEGORY_TOOL,
    CATEGORY_WEBFETCH, PermissionDecision, PermissionDocument,
};
use forge_provider_api::access::DirectoryOperation;
use forge_shell::shell::CommandShell;
use std::borrow::Cow;
use std::ops::Range;
use std::path::{Component, Path, PathBuf};

pub use forge_provider_api::permissions::{PermissionRequest, PermissionTarget};

/// Stores a validated permission document compiled for one workspace.
#[derive(Clone, Debug)]
pub struct CompiledPermissionDocument {
    pub document: PermissionDocument,
    workspace: PathBuf,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct PermissionEvaluation {
    pub decision: PermissionDecision,
    pub matched_pattern_list: Vec<String>,
    /// Distinct targets that still require an explicit user decision.
    pub pending_target_list: Vec<PermissionTarget>,
    /// Preserves the source occurrences used by the same evaluation that requested approval.
    pub pending_command_list: Vec<PendingCommand>,
}

pub use forge_provider_api::permissions::CommandAnalysisError;

/// Distinguish invalid invocations from failures interpreting saved rules.
#[derive(Debug, thiserror::Error)]
pub enum PermissionEvaluationError {
    #[error("{0}")]
    Command(#[from] CommandAnalysisError),
    #[error("invalid command permission pattern")]
    Pattern(#[from] forge_shell::command::CommandTokenError),
    #[error("cannot resolve file permission pattern or target")]
    Path(#[from] super::directory::ResolvePathError),
}

#[derive(Clone, Debug, Eq, PartialEq)]
/// Binds one unapproved executable occurrence to its complete original source.
pub struct PendingCommand {
    /// Identifies the pending target whose choices cover this occurrence.
    pub target: PermissionTarget,
    /// Retains the complete provider command before splitting or launcher decoding.
    pub source: String,
    /// Selects the grammar of the original source.
    pub shell: CommandShell,
    /// Locates the executable occurrence in original source byte coordinates.
    pub source_range: Range<usize>,
}

struct TargetEvaluation<'target> {
    target: Cow<'target, PermissionTarget>,
    decision: PermissionDecision,
    matched_pattern: Option<String>,
    command: Option<PendingCommand>,
}

fn normalized_path(path: &Path) -> Option<PathBuf> {
    let mut result = PathBuf::new();
    for component in path.components() {
        match component {
            Component::CurDir => {}
            Component::ParentDir => {
                if !result.pop() {
                    return None;
                }
            }
            _ => result.push(component.as_os_str()),
        }
    }
    Some(result)
}

/// Compare resolved Windows paths one component at a time. Canonicalization can
/// retain a verbatim drive prefix on a long child while simplifying its parent.
#[cfg(windows)]
pub fn path_starts_with(path: &Path, root: &Path) -> bool {
    use std::path::Prefix::{Disk, UNC, VerbatimDisk};

    if root.as_os_str().is_empty() {
        return path.as_os_str().is_empty();
    }
    let mut components = path.components();
    root.components().all(|expected| {
        let Some(actual) = components.next() else {
            return false;
        };
        match (actual, expected) {
            (Component::Prefix(left), Component::Prefix(right)) => {
                match (left.kind(), right.kind()) {
                    (
                        Disk(drive) | VerbatimDisk(drive),
                        Disk(root_drive) | VerbatimDisk(root_drive),
                    ) => drive.eq_ignore_ascii_case(&root_drive),
                    (UNC(server, share), UNC(root_server, root_share)) => {
                        server.eq_ignore_ascii_case(root_server)
                            && share.eq_ignore_ascii_case(root_share)
                    }
                    _ => left.as_os_str().eq_ignore_ascii_case(right.as_os_str()),
                }
            }
            (Component::RootDir, Component::RootDir) => true,
            _ => actual.as_os_str().eq_ignore_ascii_case(expected.as_os_str()),
        }
    })
}

/// Match a directory prefix only at component boundaries.
#[cfg(not(windows))]
pub fn path_starts_with(path: &Path, root: &Path) -> bool {
    path.starts_with(root)
}

fn command_pattern_score(
    pattern: &str,
    invocation: &CommandInvocation,
) -> Result<Option<usize>, PermissionEvaluationError> {
    if let Some(exact) = pattern.strip_prefix(EXACT_COMMAND_PREFIX) {
        let tokens = command_token_list(exact)?;
        return Ok(
            (!tokens.is_empty() && tokens == invocation.token_list).then_some(tokens.len() * 2 + 1)
        );
    }
    let pattern_token_list = command_token_list(pattern)?;
    Ok(super::command_adapter::pattern_score(
        &pattern_token_list,
        invocation,
    ))
}

fn qualified_pattern_score(pattern: &str, target: &str) -> Option<usize> {
    if pattern == "*" {
        return Some(0);
    }
    if let Some(prefix) = pattern.strip_suffix('*') {
        return target.starts_with(prefix).then_some(prefix.len());
    }
    (pattern == target).then_some(pattern.len() * 2 + 1)
}

fn path_pattern_score(
    pattern: &str,
    target: &str,
    workspace: &Path,
) -> Result<Option<usize>, PermissionEvaluationError> {
    if pattern == "*" {
        return Ok(Some(0));
    }
    let pattern = pattern.strip_suffix("/**").unwrap_or(pattern);
    let root = if pattern == "." {
        workspace.to_path_buf()
    } else if Path::new(pattern).is_absolute() {
        PathBuf::from(pattern)
    } else {
        workspace.join(pattern.trim_start_matches("./"))
    };
    let root =
        normalized_path(&root).ok_or(super::directory::ResolvePathError::EscapesFilesystemRoot)?;
    let target = normalized_path(&workspace.join(target))
        .ok_or(super::directory::ResolvePathError::EscapesFilesystemRoot)?;
    let score = root.components().count();
    if path_starts_with(&target, &root) {
        return Ok(Some(score));
    }
    let root = super::directory::resolve_path(&root, workspace)?;
    let target = super::directory::resolve_path(&target, workspace)?;
    Ok(path_starts_with(&target, &root).then_some(score))
}

fn combine_decision(result_list: &[TargetEvaluation<'_>]) -> PermissionDecision {
    if result_list
        .iter()
        .any(|result| result.decision == PermissionDecision::Deny)
    {
        PermissionDecision::Deny
    } else if result_list
        .iter()
        .any(|result| result.decision == PermissionDecision::Ask)
    {
        PermissionDecision::Ask
    } else {
        PermissionDecision::Allow
    }
}

impl CompiledPermissionDocument {
    pub fn compile(document: PermissionDocument, workspace: impl Into<PathBuf>) -> Self {
        Self {
            document,
            workspace: workspace.into(),
        }
    }

    pub fn workspace(&self) -> &Path {
        &self.workspace
    }

    fn best_rule(
        &self,
        workspace: &Path,
        category: &str,
        target: &str,
        invocation: Option<&CommandInvocation>,
    ) -> Result<(PermissionDecision, Option<&str>), PermissionEvaluationError> {
        let mut best = None;
        for (pattern, decision) in self.document.permission.get(category).into_iter().flatten() {
            let score = if let Some(invocation) = invocation {
                command_pattern_score(pattern, invocation)?
            } else if matches!(category, CATEGORY_READ | CATEGORY_EDIT) {
                path_pattern_score(pattern, target, workspace)?
            } else {
                qualified_pattern_score(pattern, target)
            };
            if let Some(score) = score {
                let explicit_deny = invocation.is_some() && *decision == PermissionDecision::Deny;
                let exact = invocation.is_some() && pattern.starts_with(EXACT_COMMAND_PREFIX);
                let rank = (score, explicit_deny, exact);
                if best
                    .as_ref()
                    .is_none_or(|(previous, _, _)| rank >= *previous)
                {
                    best = Some((rank, *decision, pattern.as_str()));
                }
            }
        }
        Ok(
            best.map_or((PermissionDecision::Ask, None), |(_, decision, pattern)| {
                (decision, Some(pattern))
            }),
        )
    }

    /// Match one reported file path under the execution workspace's saved rules.
    pub fn file_rule(
        &self,
        workspace: &Path,
        operation: DirectoryOperation,
        path: &str,
    ) -> Result<(PermissionDecision, Option<&str>), PermissionEvaluationError> {
        let category = match operation {
            DirectoryOperation::Read => CATEGORY_READ,
            DirectoryOperation::Write => CATEGORY_EDIT,
        };
        self.best_rule(workspace, category, path, None)
    }

    fn evaluate_command<'target>(
        &self,
        command: &str,
        shell: Option<CommandShell>,
        allow_tui_test: bool,
    ) -> Result<Vec<TargetEvaluation<'target>>, PermissionEvaluationError> {
        let CommandNormalization {
            invocation_list,
            failure,
        } = super::command::normalize_command_in(command, shell.unwrap_or_default());
        let dynamic = failure.is_some();
        if let Some(failure) = failure.filter(|failure| !failure.is_dynamic_command()) {
            return Err(CommandAnalysisError {
                shell: shell.unwrap_or_default(),
                failure,
            }
            .into());
        }
        let mut results = invocation_list
            .iter()
            .map(|invocation| {
                let (decision, matched_pattern) =
                    if invocation.token_list.first().is_some_and(|command| {
                        matches!(
                            command.to_ascii_lowercase().as_str(),
                            "read" | "write" | "webfetch" | "mcp" | "elevate" | "tool"
                        )
                    }) {
                        (PermissionDecision::Deny, None)
                    } else {
                        let (decision, pattern) = self.best_rule(
                            &self.workspace,
                            CATEGORY_BASH,
                            command,
                            Some(invocation),
                        )?;
                        (
                            if decision != PermissionDecision::Deny
                                && (invocation.structural
                                    || allow_tui_test
                                        && super::command::invokes_tui_test(invocation))
                            {
                                PermissionDecision::Allow
                            } else {
                                decision
                            },
                            pattern,
                        )
                    };
                Ok(TargetEvaluation {
                    target: Cow::Owned(PermissionTarget::Command {
                        command: invocation.source.clone(),
                        shell: Some(invocation.shell),
                    }),
                    decision,
                    matched_pattern: matched_pattern
                        .map(|pattern| format!("{CATEGORY_BASH}:{pattern}")),
                    command: (decision == PermissionDecision::Ask).then(|| PendingCommand {
                        target: PermissionTarget::Command {
                            command: invocation.source.clone(),
                            shell: Some(invocation.shell),
                        },
                        source: command.into(),
                        shell: shell.unwrap_or_default(),
                        source_range: invocation.source_range.clone(),
                    }),
                })
            })
            .collect::<Result<Vec<_>, PermissionEvaluationError>>()?;
        if dynamic {
            results.push(TargetEvaluation {
                target: Cow::Owned(PermissionTarget::Command {
                    command: command.into(),
                    shell,
                }),
                decision: PermissionDecision::Ask,
                matched_pattern: None,
                command: None,
            });
        }
        Ok(results)
    }

    /// Evaluate the request under the compiled workspace without a session tui-test grant.
    pub fn evaluate(
        &self,
        request: &PermissionRequest,
    ) -> Result<PermissionEvaluation, PermissionEvaluationError> {
        self.evaluate_targets(&self.workspace, &request.target_list, false)
    }

    /// Evaluate borrowed targets with saved rules interpreted from this execution workspace.
    pub fn evaluate_targets(
        &self,
        workspace: &Path,
        targets: &[PermissionTarget],
        allow_tui_test: bool,
    ) -> Result<PermissionEvaluation, PermissionEvaluationError> {
        let mut result_list = Vec::new();
        for target in targets {
            let rule = match target {
                PermissionTarget::Unknown | PermissionTarget::UnknownFile { .. } => None,
                PermissionTarget::Command { command, shell } => {
                    result_list.extend(self.evaluate_command(command, *shell, allow_tui_test)?);
                    continue;
                }
                PermissionTarget::Read { path } => Some((CATEGORY_READ, path)),
                PermissionTarget::Write { path } => Some((CATEGORY_EDIT, path)),
                PermissionTarget::Network { target } => Some((CATEGORY_WEBFETCH, target)),
                PermissionTarget::Mcp { target } => Some((CATEGORY_MCP, target)),
                PermissionTarget::Elevate { target } => Some((CATEGORY_ELEVATE, target)),
                PermissionTarget::Tool { target } | PermissionTarget::HostTool { name: target } => {
                    Some((CATEGORY_TOOL, target))
                }
            };
            let (decision, matched_pattern) = if let Some((category, value)) = rule {
                let (decision, pattern) = self.best_rule(workspace, category, value, None)?;
                let decision =
                    if matches!(target, PermissionTarget::HostTool { .. }) && pattern.is_none() {
                        PermissionDecision::Allow
                    } else {
                        decision
                    };
                (
                    decision,
                    pattern.map(|pattern| format!("{category}:{pattern}")),
                )
            } else {
                let decision = if matches!(target, PermissionTarget::Unknown) {
                    PermissionDecision::Deny
                } else {
                    PermissionDecision::Ask
                };
                (decision, None)
            };
            result_list.push(TargetEvaluation {
                target: Cow::Borrowed(target),
                decision,
                matched_pattern,
                command: None,
            });
        }
        let decision = combine_decision(&result_list);
        let mut pending_target_list = Vec::new();
        let mut pending_command_list = Vec::new();
        let mut matched_pattern_list = Vec::new();
        for result in result_list {
            if result.decision == PermissionDecision::Ask {
                if !pending_target_list.contains(result.target.as_ref()) {
                    pending_target_list.push(result.target.into_owned());
                }
                pending_command_list.extend(result.command);
            }
            matched_pattern_list.extend(result.matched_pattern);
        }
        Ok(PermissionEvaluation {
            decision,
            pending_target_list,
            pending_command_list,
            matched_pattern_list,
        })
    }
}
