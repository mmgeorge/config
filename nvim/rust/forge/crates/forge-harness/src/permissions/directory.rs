use super::document::PermissionDecision;
use super::matcher::{
    CompiledPermissionDocument, PermissionEvaluation, PermissionRequest, PermissionTarget,
    path_starts_with,
};
use crate::error::{Context, Result};
use crate::session::WriteScope;
use crate::session::{AccessPolicy, DirectoryScope};
use crate::settings::{SettingScope, SettingsStore};
pub(crate) use forge_permissions::directory::resolve_path;
use std::path::{Path, PathBuf};

/// Owns reported file authorization for one provider execution without claiming shell confinement.
pub(crate) struct DirectoryPolicy {
    pub(crate) access: AccessPolicy,
    /// Active implementation's private authoring scope, independent of saved directory grants.
    pub(crate) amendment: Option<crate::plan::PlanAuthoringScope>,
    /// Latest committed root scope limits retained invocation and child policies.
    pub(crate) root_write_scope: Option<std::sync::Arc<std::sync::RwLock<WriteScope>>>,
    pub(crate) workspace: PathBuf,
    pub(crate) session_id: String,
    pub(crate) settings_root: Option<PathBuf>,
}

impl DirectoryPolicy {
    /// Resolve the invocation's own limit together with its live root's limit.
    pub(crate) fn write_access(&self) -> WriteScope {
        self.root_write_scope
            .as_ref()
            .map_or(self.access.write_access, |root| {
                self.access.write_access.intersection(
                    *root
                        .read()
                        .unwrap_or_else(std::sync::PoisonError::into_inner),
                )
            })
    }

    /// Resolve the live shell capability for the session that owns this invocation.
    pub(crate) fn tui_test_enabled(&self) -> Result<bool> {
        let Some(root) = &self.settings_root else {
            return Ok(false);
        };
        Ok(SettingsStore::read_only(root)?
            .get(&self.workspace.to_string_lossy(), &self.session_id, "")?
            .desired
            .tui_test
            .unwrap_or(false))
    }

    pub(crate) fn evaluate(
        &self,
        compiled: &CompiledPermissionDocument,
        request: &mut PermissionRequest,
    ) -> Result<PermissionEvaluation> {
        self.evaluate_with_tui_test(compiled, request, false)
    }

    /// Apply the scoped tui-test grant alongside ordinary filesystem authorization.
    pub(crate) fn evaluate_with_tui_test(
        &self,
        compiled: &CompiledPermissionDocument,
        request: &mut PermissionRequest,
        allow_tui_test: bool,
    ) -> Result<PermissionEvaluation> {
        // Keep only the paths changed by resolution for the original-path rule check.
        let mut original_paths = Vec::with_capacity(request.target_list.len());
        for target in &mut request.target_list {
            let original = match target {
                PermissionTarget::Read { path } | PermissionTarget::Write { path } => {
                    let resolved = resolve_path(Path::new(path), &self.workspace)?
                        .to_string_lossy()
                        .into_owned();
                    (resolved != *path).then(|| std::mem::replace(path, resolved))
                }
                _ => None,
            };
            original_paths.push(original);
        }
        let mut access = self.effective_access()?;
        if let Some(scope) = &self.amendment {
            scope.include_amendment(&mut access);
        }
        let mut evaluation =
            compiled.evaluate_targets(&self.workspace, &request.target_list, allow_tui_test)?;
        let mut denied = evaluation.decision == PermissionDecision::Deny;
        for (target, original) in request.target_list.iter().zip(original_paths) {
            if let Some(roots) = &access.effective_write_roots {
                let denied_write = match target {
                    PermissionTarget::Write { path } => !roots
                        .iter()
                        .any(|root| path_starts_with(Path::new(path), Path::new(root))),
                    PermissionTarget::UnknownFile {
                        operation: DirectoryOperation::Write,
                    } => true,
                    _ => false,
                };
                if denied_write {
                    denied = true;
                    evaluation
                        .pending_target_list
                        .retain(|pending| pending != target);
                    continue;
                }
            }
            let (path, operation, full, directories) = match target {
                PermissionTarget::Read { path } => (
                    path,
                    DirectoryOperation::Read,
                    access.read_access == DirectoryScope::Full,
                    &access.readable_directory,
                ),
                PermissionTarget::Write { .. }
                | PermissionTarget::UnknownFile {
                    operation: DirectoryOperation::Write,
                } if access.write_access == WriteScope::Off => {
                    denied = true;
                    evaluation
                        .pending_target_list
                        .retain(|pending| pending != target);
                    continue;
                }
                PermissionTarget::Write { path } => (
                    path,
                    DirectoryOperation::Write,
                    access.write_access == WriteScope::Full,
                    &access.writable_directory,
                ),
                _ => continue,
            };
            let (resolved_decision, resolved_pattern) =
                compiled.file_rule(&self.workspace, operation, path)?;
            let (original_decision, original_pattern) = original
                .as_deref()
                .map(|path| compiled.file_rule(&self.workspace, operation, path))
                .transpose()?
                .unwrap_or((resolved_decision, resolved_pattern));
            let covered = match target {
                PermissionTarget::Write { .. } => {
                    access.effective_write_roots.as_ref().is_some_and(|roots| {
                        roots
                            .iter()
                            .any(|root| path_starts_with(Path::new(path), Path::new(root)))
                    })
                }
                PermissionTarget::Read { .. } => {
                    access.effective_read_roots.as_ref().is_some_and(|roots| {
                        roots
                            .iter()
                            .any(|root| path_starts_with(Path::new(path), Path::new(root)))
                    })
                }
                _ => false,
            } || full
                || path_starts_with(
                    Path::new(path),
                    &resolve_path(&self.workspace, &self.workspace)?,
                )
                || directories
                    .iter()
                    .any(|directory| path_starts_with(Path::new(path), Path::new(directory)));
            let specific_allow = resolved_decision == PermissionDecision::Allow
                && resolved_pattern.is_some_and(|pattern| pattern != "*");
            let decision = if resolved_decision == PermissionDecision::Deny
                || original_decision == PermissionDecision::Deny
            {
                PermissionDecision::Deny
            } else if (!covered && !specific_allow)
                || [
                    (resolved_decision, resolved_pattern),
                    (original_decision, original_pattern),
                ]
                .into_iter()
                .any(|(decision, pattern)| decision == PermissionDecision::Ask && pattern.is_some())
            {
                PermissionDecision::Ask
            } else {
                PermissionDecision::Allow
            };
            evaluation
                .pending_target_list
                .retain(|pending| pending != target);
            if decision == PermissionDecision::Ask {
                evaluation.pending_target_list.push(target.clone());
            }
            denied |= decision == PermissionDecision::Deny;
        }
        evaluation.decision = if denied {
            PermissionDecision::Deny
        } else if evaluation.pending_target_list.is_empty() {
            PermissionDecision::Allow
        } else {
            PermissionDecision::Ask
        };
        Ok(evaluation)
    }

    pub(crate) fn grant(&self, target: &PermissionTarget) -> Result<Option<DirectoryGrant>> {
        if self.access.effective_write_roots.is_some() {
            return Ok(None);
        }
        let (path, operation) = match target {
            PermissionTarget::Read { path } => (path, DirectoryOperation::Read),
            PermissionTarget::Write { path } => (path, DirectoryOperation::Write),
            _ => return Ok(None),
        };
        let path = resolve_path(Path::new(path), &self.workspace)?;
        let mut directory = path.as_path();
        while !directory.is_dir() {
            directory = directory
                .parent()
                .context("file target has no existing parent directory")?;
        }
        let repository = if operation == DirectoryOperation::Write {
            forge_git::discover_identity(directory)?
        } else {
            None
        };
        let directory = repository
            .as_ref()
            .and_then(|identity| identity.worktree_root.as_deref())
            .unwrap_or(directory);
        Ok(Some(DirectoryGrant {
            operation,
            path: directory.to_string_lossy().into_owned(),
        }))
    }

    pub(crate) fn save(&self, grants: &[DirectoryGrant]) -> Result<()> {
        let root = self
            .settings_root
            .as_deref()
            .context("global directory settings are unavailable")?;
        SettingsStore::open(root)?.grant_directories(grants)
    }

    fn effective_access(&self) -> Result<AccessPolicy> {
        if let Some(root) = &self.settings_root {
            let settings = SettingsStore::open(root)?;
            return self.access_from(&settings);
        }
        let mut access = self.access.clone();
        access.write_access = self.write_access();
        Ok(access)
    }

    pub(crate) fn access_from(&self, settings: &SettingsStore) -> Result<AccessPolicy> {
        let mut access = self.access.clone();
        access.write_access = self.write_access();
        if let Some(current) = settings
            .get(&self.workspace.to_string_lossy(), &self.session_id, "")?
            .desired
            .access
        {
            access.readable_directory = current.readable_directory;
            access.writable_directory = current.writable_directory;
        }
        let global = settings.layer_settings(SettingScope::Global, "", "")?;
        if let Some(global) = global.access {
            for directory in global.readable_directory {
                if !access.readable_directory.contains(&directory) {
                    access.readable_directory.push(directory);
                }
            }
            for directory in global.writable_directory {
                if !access.writable_directory.contains(&directory) {
                    access.writable_directory.push(directory);
                }
            }
        }
        Ok(access)
    }
}

pub use forge_provider_api::access::DirectoryOperation;

pub use forge_permissions::directory::DirectoryGrant;

#[cfg(test)]
mod test {
    use super::*;
    use crate::permissions::document::parse_permission_document;

    fn permission(target: PermissionTarget) -> PermissionRequest {
        PermissionRequest {
            id: "directory".into(),
            provider: forge_provider_api::ProviderId::new("mock").unwrap(),
            subject: forge_provider_api::permissions::PermissionSubject::Unattached,
            reason: None,
            target_list: vec![target],
        }
    }

    fn fixture_settings(root: &Path, workspace: &Path) -> Result<SettingsStore> {
        use crate::session::SessionStore;
        use crate::storage::{SqliteStore, test};

        let session = test::session("fixture", &workspace.to_string_lossy());
        SqliteStore::open(root)?.save_session(&session)?;
        SettingsStore::open(root)
    }

    /// A saved command grant still requires permission for each file.
    #[test]
    fn shell_paths_obey_workspace_and_file_rules() -> Result<()> {
        use PermissionDecision::{Allow, Ask, Deny};

        let root = tempfile::tempdir()?;
        let workspace = root.path().join("project");
        std::fs::create_dir(&workspace)?;
        let policy = DirectoryPolicy {
            workspace: workspace.clone(),
            access: AccessPolicy {
                read_access: DirectoryScope::Full,
                write_access: WriteScope::Workspace,
                ..Default::default()
            },
            amendment: None,
            root_write_scope: None,
            session_id: "fixture".into(),
            settings_root: None,
        };
        let compiled = CompiledPermissionDocument::compile(
            parse_permission_document(
                r#"{"permission":{"bash":{"*":"allow","Add-Content *":"deny"},"edit":{"locked.txt":"deny"}}}"#,
            )?,
            &workspace,
        );
        for (command, expected) in [
            ("Set-Content -LiteralPath chart.txt -Value blue", Allow),
            ("Set-Content locked.txt blue", Deny),
            ("Add-Content chart.txt blue", Deny),
            ("Get-FileHash ../archive.bin", Allow),
            ("Get-Content ../archive.bin | Out-File ../chart.txt", Ask),
            ("render ../chart.txt", Ask),
            ("Set-Content $destination blue", Ask),
        ] {
            let mut request = permission(PermissionTarget::Command {
                command: command.into(),
                shell: Some(forge_shell::shell::CommandShell::PowerShell),
            });
            crate::permissions::command::include_file_targets(&mut request.target_list);
            assert_eq!(policy.evaluate(&compiled, &mut request)?.decision, expected, "{command}");
        }
        Ok(())
    }

    /// Preserve temporary planning read roots when saved session settings narrow reads to Workspace.
    #[test]
    fn invocation_roots_survive_settings_reload_without_exposing_workspace_writes() -> Result<()> {
        let root = tempfile::tempdir()?;
        let root = dunce::canonicalize(root.path())?;
        let workspace = root.join("repository");
        let draft = root.join("draft");
        let baseline = root.join("baseline");
        let unrelated = root.join("unrelated");
        let settings_root = root.join("settings");
        for directory in [&workspace, &draft, &baseline, &unrelated] {
            std::fs::create_dir(directory)?;
        }
        let mut settings = fixture_settings(&settings_root, &workspace)?;
        let revision = settings.get("", "fixture", "")?.revision;
        settings.update(
            revision,
            SettingScope::Session,
            "",
            "fixture",
            &crate::settings::PortableSettings {
                access: Some(AccessPolicy {
                    read_access: DirectoryScope::Workspace,
                    ..Default::default()
                }),
                ..Default::default()
            },
        )?;
        let policy = DirectoryPolicy {
            amendment: None,
            root_write_scope: None,
            access: AccessPolicy {
                read_access: DirectoryScope::Workspace,
                effective_write_roots: Some(std::sync::Arc::new(vec![draft.display().to_string()])),
                effective_read_roots: Some(std::sync::Arc::new(vec![
                    draft.display().to_string(),
                    baseline.display().to_string(),
                ])),
                ..Default::default()
            },
            workspace: workspace.clone(),
            session_id: "fixture".into(),
            settings_root: Some(settings_root),
        };
        let compiled = CompiledPermissionDocument::compile(
            parse_permission_document(
                r#"{"permission":{"read":{"*":"allow"},"edit":{"*":"allow"}}}"#,
            )?,
            &workspace,
        );
        for (path, expected) in [
            (draft.join("new.rs"), PermissionDecision::Allow),
            (workspace.join("source.rs"), PermissionDecision::Deny),
            (unrelated.join("secret.rs"), PermissionDecision::Deny),
        ] {
            let mut request = permission(PermissionTarget::Write {
                path: path.display().to_string(),
            });
            assert_eq!(policy.evaluate(&compiled, &mut request)?.decision, expected);
        }
        for (path, expected) in [
            (draft.join("docs/overview.md"), PermissionDecision::Allow),
            (baseline.join("source.rs"), PermissionDecision::Allow),
            (unrelated.join("secret.rs"), PermissionDecision::Ask),
        ] {
            let mut request = permission(PermissionTarget::Read {
                path: path.display().to_string(),
            });
            assert_eq!(
                policy.evaluate(&compiled, &mut request)?.decision,
                expected,
                "{}",
                path.display()
            );
        }
        Ok(())
    }

    #[cfg(unix)]
    #[test]
    fn directory_symlinks_and_parent_traversal_do_not_escape_workspace_grants() -> Result<()> {
        let root = tempfile::tempdir()?;
        let workspace = dunce::canonicalize(root.path())?.join("workspace");
        let external = dunce::canonicalize(root.path())?.join("outside/nested");
        std::fs::create_dir_all(&workspace)?;
        std::fs::create_dir_all(&external)?;
        std::os::unix::fs::symlink(&external, workspace.join("alias"))?;
        std::os::unix::fs::symlink(root.path().join("missing"), workspace.join("dangling"))?;
        let policy = DirectoryPolicy {
            amendment: None,
            root_write_scope: None,
            access: AccessPolicy {
                read_access: DirectoryScope::Workspace,
                ..AccessPolicy::default()
            },
            workspace: workspace.clone(),
            session_id: "fixture".into(),
            settings_root: None,
        };
        let compiled = CompiledPermissionDocument::compile(
            parse_permission_document(r#"{"permission":{"read":{"*":"allow"}}}"#)?,
            &workspace,
        );
        let mut request = permission(PermissionTarget::Read {
            path: "alias/../file".into(),
        });
        assert_eq!(
            policy.evaluate(&compiled, &mut request)?.decision,
            PermissionDecision::Ask
        );
        assert_eq!(
            request.target_list,
            vec![PermissionTarget::Read {
                path: external
                    .parent()
                    .unwrap()
                    .join("file")
                    .display()
                    .to_string()
            }]
        );
        request.target_list = vec![PermissionTarget::Write {
            path: "alias/new/file".into(),
        }];
        let write_compiled = CompiledPermissionDocument::compile(
            parse_permission_document(r#"{"permission":{"edit":{".":"allow"}}}"#)?,
            &workspace,
        );
        assert_eq!(
            policy.evaluate(&write_compiled, &mut request)?.decision,
            PermissionDecision::Ask
        );
        request.target_list = vec![PermissionTarget::Read {
            path: "dangling/file".into(),
        }];
        assert!(policy.evaluate(&compiled, &mut request).is_err());
        Ok(())
    }
}
