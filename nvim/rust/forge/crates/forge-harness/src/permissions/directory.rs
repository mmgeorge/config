use super::document::PermissionDecision;
use super::matcher::{
    CompiledPermissionDocument, PermissionEvaluation, PermissionRequest, PermissionTarget,
    path_starts_with,
};
use crate::session::WriteScope;
use crate::session::{AccessPolicy, DirectoryScope};
use crate::settings::{SettingScope, SettingsStore};
use anyhow::{Context, Result, ensure};
use std::path::{Component, Path, PathBuf};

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
                compiled.file_rule(&self.workspace, operation, path);
            let (original_decision, original_pattern) = original
                .as_deref()
                .map_or((resolved_decision, resolved_pattern), |path| {
                    compiled.file_rule(&self.workspace, operation, path)
                });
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

pub(crate) fn resolve_path(path: &Path, workspace: &Path) -> Result<PathBuf> {
    ensure!(
        !path.as_os_str().is_empty(),
        "file permission target is empty"
    );
    let absolute = if path.is_absolute() {
        path.to_owned()
    } else {
        workspace.join(path)
    };
    ensure!(
        absolute.is_absolute(),
        "file permission workspace must be absolute"
    );
    let mut resolved = PathBuf::new();
    for component in absolute.components() {
        match component {
            Component::CurDir => continue,
            Component::ParentDir => {
                ensure!(resolved.pop(), "file target escapes filesystem root");
            }
            component => resolved.push(component.as_os_str()),
        }
        if !resolved.is_absolute() {
            continue;
        }
        match dunce::canonicalize(&resolved) {
            Ok(canonical) => resolved = canonical,
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => {
                ensure!(
                    std::fs::symlink_metadata(&resolved).is_err(),
                    "file target contains a dangling symlink"
                );
            }
            Err(error) => {
                return Err(error).with_context(|| {
                    format!("resolve file permission target {}", resolved.display())
                });
            }
        }
    }
    Ok(resolved)
}

pub use forge_provider_api::access::DirectoryOperation;

/// Persist one saved host directory grant together with the operation it authorizes.
#[derive(Clone, Debug, serde::Deserialize, Eq, PartialEq, serde::Serialize)]
pub struct DirectoryGrant {
    pub operation: DirectoryOperation,
    pub path: String,
}

#[cfg(test)]
mod test {
    use super::*;

    fn fixture_settings(root: &Path, workspace: &Path) -> Result<SettingsStore> {
        use crate::session::SessionStore;
        use crate::storage::{SqliteStore, test};

        let session = test::session("fixture", &workspace.to_string_lossy());
        SqliteStore::open(root)?.save_session(&session)?;
        SettingsStore::open(root)
    }

    /// Restrict temporary planning writes even when saved user access is Full.
    #[test]
    fn invocation_roots_deny_workspace_and_host_writes_without_persisted_grants() -> Result<()> {
        let root = tempfile::tempdir()?;
        let root = dunce::canonicalize(root.path())?;
        let workspace = root.join("repository");
        let draft = root.join("draft");
        let host = root.join("host");
        for directory in [&workspace, &draft, &host] {
            std::fs::create_dir(directory)?;
        }
        let policy = DirectoryPolicy {
            amendment: None,
            root_write_scope: None,
            access: AccessPolicy {
                write_access: WriteScope::Full,
                effective_write_roots: Some(std::sync::Arc::new(vec![draft.display().to_string()])),
                ..Default::default()
            },
            workspace: workspace.clone(),
            session_id: "session".into(),
            settings_root: None,
        };
        let compiled = CompiledPermissionDocument::compile(
            parse_permission_document(
                r#"{"permission":{"read":{"*":"allow"},"edit":{"*":"allow"}}}"#,
            )?,
            &workspace,
        );
        for (path, expected) in [
            (draft.join("files/new.rs"), PermissionDecision::Allow),
            (workspace.join("source.rs"), PermissionDecision::Deny),
            (host.join("ledger.json"), PermissionDecision::Deny),
        ] {
            let mut request = PermissionRequest {
                id: "write".into(),
                provider: forge_provider_api::ProviderId::new("mock").unwrap(),
                subject: forge_provider_api::permissions::PermissionSubject::Unattached,
                reason: None,
                target_list: vec![PermissionTarget::Write {
                    path: path.display().to_string(),
                }],
            };
            assert_eq!(policy.evaluate(&compiled, &mut request)?.decision, expected);
        }
        let persisted = serde_json::to_value(&policy.access)?;
        assert!(persisted.get("effective_write_roots").is_none());
        assert!(persisted.get("effective_read_roots").is_none());
        assert!(
            policy
                .grant(&PermissionTarget::Write {
                    path: draft.join("files/new.rs").display().to_string()
                })?
                .is_none()
        );
        Ok(())
    }

    /// Preserve temporary planning read roots when saved session settings narrow reads to Workspace.
    #[test]
    fn invocation_read_roots_survive_settings_reload_under_workspace_read_scope() -> Result<()> {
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
            parse_permission_document(r#"{"permission":{"read":{"*":"allow"}}}"#)?,
            &workspace,
        );
        for (path, expected) in [
            (draft.join("docs/overview.md"), PermissionDecision::Allow),
            (baseline.join("source.rs"), PermissionDecision::Allow),
            (unrelated.join("secret.rs"), PermissionDecision::Ask),
        ] {
            let mut request = PermissionRequest {
                id: "read".into(),
                provider: forge_provider_api::ProviderId::new("mock").unwrap(),
                subject: forge_provider_api::permissions::PermissionSubject::Unattached,
                reason: None,
                target_list: vec![PermissionTarget::Read {
                    path: path.display().to_string(),
                }],
            };
            assert_eq!(
                policy.evaluate(&compiled, &mut request)?.decision,
                expected,
                "{}",
                path.display()
            );
        }
        Ok(())
    }
    use crate::permissions::document::parse_permission_document;

    #[test]
    fn write_off_rejects_known_and_unknown_writes_despite_grants() -> Result<()> {
        let root = tempfile::tempdir()?;
        let workspace = dunce::canonicalize(root.path())?;
        let mut policy = DirectoryPolicy {
            amendment: None,
            root_write_scope: None,
            access: AccessPolicy {
                write_access: WriteScope::Off,
                writable_directory: vec![workspace.display().to_string()],
                ..Default::default()
            },
            workspace: workspace.clone(),
            session_id: "fixture".into(),
            settings_root: None,
        };
        let compiled = CompiledPermissionDocument::compile(
            parse_permission_document(
                r#"{"permission":{"read":{"*":"allow"},"edit":{"*":"allow",".":"allow"}}}"#,
            )?,
            &workspace,
        );
        for read_access in [DirectoryScope::Workspace, DirectoryScope::Full] {
            policy.access.read_access = read_access;
            for target in [
                PermissionTarget::Write {
                    path: "new/file".into(),
                },
                PermissionTarget::UnknownFile {
                    operation: DirectoryOperation::Write,
                },
            ] {
                let mut request = PermissionRequest {
                    id: "write".into(),
                    provider: forge_provider_api::ProviderId::new("test")
                        .expect("static provider identity is valid"),
                    subject: forge_provider_api::permissions::PermissionSubject::Unattached,
                    reason: None,
                    target_list: vec![target],
                };
                assert_eq!(
                    policy.evaluate(&compiled, &mut request)?.decision,
                    PermissionDecision::Deny
                );
            }
        }
        Ok(())
    }

    #[test]
    fn directory_rules_resolve_against_the_execution_workspace() -> Result<()> {
        let root = tempfile::tempdir()?;
        let workspace = dunce::canonicalize(root.path())?.join("workspace");
        std::fs::create_dir(&workspace)?;
        let policy = DirectoryPolicy {
            amendment: None,
            root_write_scope: None,
            access: AccessPolicy::default(),
            workspace,
            session_id: "fixture".into(),
            settings_root: None,
        };
        let compiled = CompiledPermissionDocument::compile(
            parse_permission_document(r#"{"permission":{"read":{"*":"allow","blocked":"deny"}}}"#)?,
            root.path(),
        );
        {
            let mut request = PermissionRequest {
                id: "file".into(),
                provider: forge_provider_api::ProviderId::new("test")
                    .expect("static provider identity is valid"),
                subject: forge_provider_api::permissions::PermissionSubject::Unattached,
                reason: None,
                target_list: vec![PermissionTarget::Read {
                    path: "blocked/new-file".into(),
                }],
            };
            assert_eq!(
                policy.evaluate(&compiled, &mut request)?.decision,
                PermissionDecision::Deny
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
        let mut request = PermissionRequest {
            id: "file".into(),
            provider: forge_provider_api::ProviderId::new("test")
                .expect("static provider identity is valid"),
            subject: forge_provider_api::permissions::PermissionSubject::Unattached,
            reason: None,
            target_list: vec![PermissionTarget::Read {
                path: "alias/../file".into(),
            }],
        };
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

    #[test]
    fn directory_global_grants_merge_atomically_and_observe_revocation() -> Result<()> {
        let root = tempfile::tempdir()?;
        let first = root.path().join("first");
        let second = root.path().join("second");
        std::fs::create_dir(&first)?;
        std::fs::create_dir(&second)?;
        let settings_root = root.path().join("settings");
        let workspace = dunce::canonicalize(root.path())?.join("workspace");
        std::fs::create_dir(&workspace)?;
        let mut settings = fixture_settings(&settings_root, &workspace)?;
        settings.update(
            0,
            SettingScope::Global,
            "",
            "",
            &crate::settings::PortableSettings {
                plan_compact: Some(true),
                ..Default::default()
            },
        )?;
        let mut worker_list = Vec::new();
        for (operation, path) in [
            (DirectoryOperation::Read, first.clone()),
            (DirectoryOperation::Write, second.clone()),
        ] {
            let settings_root = settings_root.clone();
            worker_list.push(std::thread::spawn(move || -> Result<()> {
                SettingsStore::open(&settings_root)?.grant_directories(&[DirectoryGrant {
                    operation,
                    path: path.display().to_string(),
                }])
            }));
        }
        for worker in worker_list {
            worker.join().expect("grant worker must not panic")?;
        }
        let mut settings = SettingsStore::open(&settings_root)?;
        let global = settings.layer_settings(SettingScope::Global, "", "")?;
        assert_eq!(global.plan_compact, Some(true));
        let access = global.access.as_ref().unwrap();
        assert_eq!(access.readable_directory.len(), 1);
        assert_eq!(access.writable_directory.len(), 1);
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
                readable_directory: access.readable_directory.clone(),
                ..AccessPolicy::default()
            },
            workspace,
            session_id: "fixture".into(),
            settings_root: Some(settings_root),
        };
        let compiled = CompiledPermissionDocument::compile(
            parse_permission_document(r#"{"permission":{"read":{"*":"allow"}}}"#)?,
            &policy.workspace,
        );
        let mut request = PermissionRequest {
            id: "file".into(),
            provider: forge_provider_api::ProviderId::new("test")
                .expect("static provider identity is valid"),
            subject: forge_provider_api::permissions::PermissionSubject::Unattached,
            reason: None,
            target_list: vec![PermissionTarget::Read {
                path: first.join("file").display().to_string(),
            }],
        };
        assert_eq!(
            policy.evaluate(&compiled, &mut request)?.decision,
            PermissionDecision::Allow
        );
        let snapshot = settings.get("", "", "")?;
        let mut global = global;
        global.access.as_mut().unwrap().readable_directory.clear();
        settings.update(snapshot.revision, SettingScope::Global, "", "", &global)?;
        assert_eq!(
            policy.evaluate(&compiled, &mut request)?.decision,
            PermissionDecision::Ask
        );
        assert!(
            settings
                .update(snapshot.revision, SettingScope::Global, "", "", &global)
                .is_err()
        );
        let before = settings.get("", "", "")?;
        assert!(
            settings
                .grant_directories(&[DirectoryGrant {
                    operation: DirectoryOperation::Read,
                    path: root.path().join("missing").display().to_string()
                }])
                .is_err()
        );
        assert_eq!(settings.get("", "", "")?.revision, before.revision);
        assert!(
            settings
                .layer_settings(SettingScope::Global, "", "")?
                .access
                .unwrap()
                .readable_directory
                .is_empty()
        );
        Ok(())
    }
}
