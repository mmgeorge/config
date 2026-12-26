use super::document::{
    PermissionDecision, PermissionDocument, default_permission_document, parse_permission_document,
    serialize_permission_document, set_permission_rule,
};
use super::matcher::CompiledPermissionDocument;
use crate::error::{Context, Result};
use std::fs;
use std::path::{Path, PathBuf};
use std::sync::Arc;

/// Owns one workspace runtime's view of the shared permission document and its compiled
/// evaluator.
///
/// Every host and session reads the same document, so the store holds no authority of its own:
/// callers evaluate a request against the rules current at that moment, and a commit that depends
/// on a decision re-evaluates that request under the writer lock.
#[derive(Debug)]
pub struct PermissionStore {
    path: PathBuf,
    workspace: PathBuf,
    source: String,
    compiled: Arc<CompiledPermissionDocument>,
}

impl PermissionStore {
    /// Open the TOML policy, creating the default policy if the file is missing.
    pub fn load(path: impl Into<PathBuf>, workspace: impl Into<PathBuf>) -> Result<Self> {
        let path = path.into();
        let workspace = workspace.into();
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent)
                .with_context(|| format!("create permission directory {}", parent.display()))?;
        }
        let (document, source) = {
            let _writer = permission_writer_lock(&path)?;
            match read_policy(&path)? {
                Some(policy) => policy,
                None => {
                    let document = default_permission_document();
                    let source = serialize_permission_document(&document)?;
                    atomic_write(&path, &source)?;
                    (document, source)
                }
            }
        };
        let compiled = Arc::new(CompiledPermissionDocument::compile(document, &workspace));
        Ok(Self {
            path,
            workspace,
            source,
            compiled,
        })
    }

    pub fn open(&self) -> (String, String) {
        (
            self.path.to_string_lossy().into_owned(),
            self.source.clone(),
        )
    }

    /// Replace the whole document with an edited source, as `:ForgePermissions` does.
    ///
    /// A replacement is the user's complete intended policy, so it does not merge with disk.
    pub(crate) fn save(&mut self, source: &str) -> Result<()> {
        let document = parse_permission_document(source)?;
        let _writer = permission_writer_lock(&self.path)?;
        read_policy(&self.path)?;
        atomic_write(&self.path, source)?;
        self.install(document, source.to_owned());
        Ok(())
    }

    /// Refresh the evaluator before deciding whether a request needs approval.
    pub(crate) fn refresh(&mut self) -> Result<()> {
        let source = fs::read_to_string(&self.path)
            .with_context(|| format!("read permission document {}", self.path.display()))?;
        if source != self.source {
            let document = parse_permission_document(&source)?;
            self.install(document, source);
        }
        Ok(())
    }

    /// Refresh from disk and return the evaluator for the rules current now.
    pub(crate) fn refreshed(&mut self) -> Result<Arc<CompiledPermissionDocument>> {
        self.refresh()?;
        Ok(self.compiled())
    }

    /// Merge each rule while retaining TOML formatting and unrelated comments.
    fn commit_rules(
        &mut self,
        rules: &[(String, String, PermissionDecision)],
        (mut document, original): (PermissionDocument, String),
    ) -> Result<()> {
        for (category, pattern, decision) in rules {
            set_permission_rule(&mut document, category, pattern, *decision)?;
        }
        let source = patch_toml_rules(&original, rules)?;
        if source != original || !self.path.try_exists()? {
            atomic_write(&self.path, &source)?;
        }
        self.install(document, source);
        Ok(())
    }

    /// Commit an approval only while the current rules still admit it.
    ///
    /// `admit` runs after the document on disk is adopted under the writer lock, so it sees
    /// every other writer's change. It re-evaluates the approved request and fails when that
    /// request is now denied; rule changes that do not affect the request leave the approval
    /// valid.
    pub(crate) fn validate_and_save_approval(
        &mut self,
        admit: impl FnOnce(&Self) -> Result<()>,
        rules: &[(String, String, PermissionDecision)],
        save_directory_grants: impl FnOnce() -> Result<()>,
    ) -> Result<()> {
        let _writer = permission_writer_lock(&self.path)?;
        let (disk, source) = read_policy(&self.path)?.context("permission policy was removed")?;
        self.install(disk.clone(), source.clone());
        admit(self)?;
        save_directory_grants()?;
        if rules.iter().all(|(category, pattern, decision)| {
            disk.permission
                .get(category)
                .and_then(|rules| rules.get(pattern))
                == Some(decision)
        }) {
            return Ok(());
        }
        self.commit_rules(rules, (disk, source))
    }

    /// Update the in-memory policy without rewriting the document read from disk.
    fn install(&mut self, document: PermissionDocument, source: String) {
        if source == self.source {
            return;
        }
        self.compiled = Arc::new(CompiledPermissionDocument::compile(
            document,
            &self.workspace,
        ));
        self.source = source;
    }

    pub fn compiled(&self) -> Arc<CompiledPermissionDocument> {
        Arc::clone(&self.compiled)
    }

    pub(crate) fn protects(&self, path: &Path) -> bool {
        let key = |path: &Path| {
            path.to_string_lossy()
                .replace('\\', "/")
                .to_ascii_lowercase()
        };
        key(path) == key(&self.path)
    }

    pub(crate) fn protects_command_in(
        &self,
        command: &str,
        shell: super::shell::CommandShell,
    ) -> bool {
        super::command::normalize_command_in(command, shell)
            .invocation_list
            .iter()
            .any(|invocation| {
                invocation.token_list.iter().skip(1).any(|token| {
                    let token = token.trim_matches(['"', '\'', '(', ')', '[', ']', '{', '}', ',']);
                    if token.is_empty() || token.starts_with('-') {
                        return false;
                    }
                    let path = Path::new(token);
                    let candidate = if path.is_absolute() {
                        path.to_path_buf()
                    } else {
                        self.workspace.join(path)
                    };
                    self.protects(&candidate)
                })
            })
    }
}

/// Serialize read-merge-write cycles across every host that shares the permission document.
///
/// The lock file sits beside the document rather than replacing it, because the document itself
/// is swapped by rename and a lock on a renamed-away inode would exclude nobody.
fn permission_writer_lock(path: &Path) -> Result<fs::File> {
    crate::history::exclusive_file_lock(
        &path.with_added_extension("lock"),
        "permission document writer",
    )
    .map_err(crate::HarnessError::from)
}

/// Read and validate the document on disk, or `None` when no document exists yet.
///
/// An invalid document is an error rather than an absent one, so a hand-edited file with a
/// mistake is reported and never overwritten by a merge.
fn read_policy(path: &Path) -> Result<Option<(PermissionDocument, String)>> {
    let source = match fs::read_to_string(path) {
        Ok(source) => source,
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => return Ok(None),
        Err(error) => {
            return Err(error)
                .with_context(|| format!("read permission document {}", path.display()));
        }
    };
    parse_permission_document(&source)
        .map(|document| Some((document, source)))
        .with_context(|| format!("validate permission document {}", path.display()))
}

/// Replace the document with one rename, so a concurrent reader sees either the old or the new
/// document and never a missing file. Both platforms' `rename` replace an existing destination.
fn atomic_write(path: &Path, source: &str) -> Result<()> {
    let temporary = path.with_added_extension(format!("{}.tmp", std::process::id()));
    let write_temporary = || -> std::io::Result<()> {
        let mut file = fs::File::create(&temporary)?;
        std::io::Write::write_all(&mut file, source.as_bytes())?;
        file.sync_all()
    };
    if let Err(error) = write_temporary() {
        let _ = fs::remove_file(&temporary);
        return Err(error).with_context(|| {
            format!(
                "write temporary permission document {}",
                temporary.display()
            )
        });
    }
    if let Err(error) = fs::rename(&temporary, path) {
        let _ = fs::remove_file(&temporary);
        return Err(error)
            .with_context(|| format!("replace permission document {}", path.display()));
    }
    Ok(())
}

fn patch_toml_rules(
    original: &str,
    rules: &[(String, String, PermissionDecision)],
) -> Result<String> {
    use toml_edit::{DocumentMut, Item, Table};
    let mut parsed: DocumentMut = original.parse().map_err(toml_failure)?;
    let permission = parsed["permission"]
        .as_table_like_mut()
        .context("missing permission table")?;
    for (category, pattern, decision) in rules {
        if permission.get(category).is_none() {
            permission.insert(category, Item::Table(Table::new()));
        }
        let category = permission
            .get_mut(category)
            .and_then(Item::as_table_like_mut)
            .context("invalid permission category table")?;
        let decision = match decision {
            PermissionDecision::Allow => "allow",
            PermissionDecision::Ask => "ask",
            PermissionDecision::Deny => "deny",
        };
        if let Some(current) = category
            .get_mut(pattern.trim())
            .and_then(Item::as_value_mut)
        {
            if current.as_str() != Some(decision) {
                let decor = current.decor().clone();
                *current = decision.into();
                *current.decor_mut() = decor;
            }
        } else {
            category.insert(pattern.trim(), toml_edit::value(decision));
        }
    }
    Ok(parsed.to_string())
}

fn toml_failure(error: impl std::fmt::Display) -> crate::HarnessError {
    crate::HarnessError::Rejected(format!("permission TOML: {error}"))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::approvals::document::CATEGORY_MCP;
    use crate::session::provider::test_support::save_rules;

    #[test]
    fn preserves_toml_comments_on_rule_edits() -> Result<()> {
        let root = tempfile::tempdir()?;
        let path = root.path().join("permissions.toml");
        std::fs::write(
            &path,
            "# Fixture policy\n[permission.read]\n\"fixture.txt\" = \"deny\"\n",
        )?;

        let mut store = PermissionStore::load(&path, root.path())?;
        save_rules(
            &mut store,
            &[("read".into(), "notes.txt".into(), PermissionDecision::Ask)],
        )?;
        let persisted = std::fs::read_to_string(path)?;
        assert!(persisted.starts_with("# Fixture policy\n"));
        assert!(persisted.contains("fixture.txt"));
        assert!(persisted.contains("notes.txt"));
        Ok(())
    }

    /// Reject malformed manual edits without replacing the original document.
    #[test]
    fn malformed_permissions_block_a_rule_merge() -> Result<()> {
        let directory = tempfile::tempdir()?;
        let path = directory.path().join("permissions.toml");
        let mut store = PermissionStore::load(&path, directory.path())?;
        std::fs::write(&path, "[permission")?;
        let error = save_rules(
            &mut store,
            &[(
                CATEGORY_MCP.into(),
                "fixture/ping".into(),
                PermissionDecision::Allow,
            )],
        )
        .unwrap_err();
        assert!(format!("{error:#}").contains("validate permission document"));
        assert_eq!(std::fs::read_to_string(path)?, "[permission");
        Ok(())
    }
}
