use super::document::{
    PermissionDecision, PermissionDocument, default_permission_document, parse_permission_document,
    serialize_permission_document, set_permission_rule,
};
use super::matcher::CompiledPermissionDocument;
use anyhow::{Context, Result};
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

/// One saved rule whose decision differs between two documents.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct RuleChange {
    /// Rule category, such as `bash` or `edit`.
    pub(crate) category: String,
    /// Rule pattern within the category.
    pub(crate) pattern: String,
    /// Decision before the change, absent for an added rule.
    pub(crate) before: Option<PermissionDecision>,
    /// Decision after the change, absent for a removed rule.
    pub(crate) after: Option<PermissionDecision>,
}

impl PermissionStore {
    pub fn load(path: impl Into<PathBuf>, workspace: impl Into<PathBuf>) -> Result<Self> {
        let path = path.into();
        let workspace = workspace.into();
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent)
                .with_context(|| format!("create permission directory {}", parent.display()))?;
        }
        let document = {
            let _writer = permission_writer_lock(&path)?;
            match read_disk_document(&path)? {
                Some(document) => document,
                None => {
                    let document = default_permission_document();
                    atomic_write(&path, &serialize_permission_document(&document)?)?;
                    document
                }
            }
        };
        let source = serialize_permission_document(&document)?;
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
    pub fn save(&mut self, source: &str) -> Result<()> {
        let document = parse_permission_document(source)?;
        let _writer = permission_writer_lock(&self.path)?;
        let disk = read_disk_document(&self.path)?;
        self.commit(document, disk)
    }

    /// Refresh the evaluator before deciding whether a request needs approval.
    pub(crate) fn refresh(&mut self) -> Result<()> {
        let source = fs::read_to_string(&self.path)
            .with_context(|| format!("read permission document {}", self.path.display()))?;
        if source != self.source {
            self.observe(parse_permission_document(&source)?)?;
        }
        Ok(())
    }

    /// Refresh from disk and return the evaluator for the rules current now.
    pub(crate) fn refreshed(&mut self) -> Result<Arc<CompiledPermissionDocument>> {
        self.refresh()?;
        Ok(self.compiled())
    }

    /// Adopt the shared rules and record which rules another writer changed.
    fn observe(&mut self, document: PermissionDocument) -> Result<()> {
        if self.compiled.document != document {
            let source = serialize_permission_document(&document)?;
            let changes = rule_changes(&self.compiled.document, &document);
            log_rule_changes(&self.path, &self.workspace, "observed", &changes);
            self.install(document, source);
        }
        Ok(())
    }

    /// Install `document` in memory and on disk while the caller holds the writer lock.
    fn commit(
        &mut self,
        document: PermissionDocument,
        disk: Option<PermissionDocument>,
    ) -> Result<()> {
        let source = serialize_permission_document(&document)?;
        let disk_matches = disk.as_ref() == Some(&document)
            && fs::read_to_string(&self.path).ok().as_deref() == Some(source.as_str());
        if !disk_matches {
            atomic_write(&self.path, &source)?;
        }
        let changes = rule_changes(&self.compiled.document, &document);
        log_rule_changes(&self.path, &self.workspace, "saved", &changes);
        self.install(document, source);
        Ok(())
    }

    /// Commit an approval only while the current rules still admit it.
    ///
    /// `admit` runs after the document on disk is adopted under the writer lock, so it sees
    /// every other writer's change. It re-evaluates the approved request and fails when that
    /// request is now denied; rule changes that do not affect the request leave the approval
    /// valid.
    pub(crate) fn commit_approval(
        &mut self,
        admit: impl FnOnce(&Self) -> Result<()>,
        rules: &[(String, String, PermissionDecision)],
        save_directory_grants: impl FnOnce() -> Result<()>,
    ) -> Result<()> {
        let _writer = permission_writer_lock(&self.path)?;
        let disk = read_disk_document(&self.path)?.context("permission policy was removed")?;
        self.observe(disk.clone())?;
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
        self.commit_rules(rules, Some(disk))
    }

    /// Apply the selected rule edits to the document read under the writer lock.
    fn commit_rules(
        &mut self,
        rules: &[(String, String, PermissionDecision)],
        disk: Option<PermissionDocument>,
    ) -> Result<()> {
        let mut document = disk
            .clone()
            .unwrap_or_else(|| self.compiled.document.clone());
        for (category, pattern, decision) in rules {
            set_permission_rule(&mut document, category, pattern, *decision)?;
        }
        self.commit(document, disk)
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

    /// Apply explicit rule edits to the current document without replacing other rules.
    pub fn set_rule_list(
        &mut self,
        rule_list: &[(String, String, PermissionDecision)],
    ) -> Result<()> {
        let _writer = permission_writer_lock(&self.path)?;
        let disk = read_disk_document(&self.path)?;
        self.commit_rules(rule_list, disk)
    }

    pub fn compiled(&self) -> Arc<CompiledPermissionDocument> {
        Arc::clone(&self.compiled)
    }

    pub fn protects(&self, path: &Path) -> bool {
        let path = path
            .to_string_lossy()
            .replace('\\', "/")
            .to_ascii_lowercase();
        let protected = self
            .path
            .to_string_lossy()
            .replace('\\', "/")
            .to_ascii_lowercase();
        path == protected
    }

    pub fn protects_command_in(&self, command: &str, shell: super::shell::CommandShell) -> bool {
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

/// List every rule whose decision differs between two documents, in category and pattern order.
pub(crate) fn rule_changes(
    previous: &PermissionDocument,
    current: &PermissionDocument,
) -> Vec<RuleChange> {
    let decision = |document: &PermissionDocument, category: &str, pattern: &str| {
        document
            .permission
            .get(category)
            .and_then(|rules| rules.get(pattern))
            .copied()
    };
    let keys: std::collections::BTreeSet<(&String, &String)> = previous
        .permission
        .iter()
        .chain(current.permission.iter())
        .flat_map(|(category, rules)| rules.keys().map(move |pattern| (category, pattern)))
        .collect();
    keys.into_iter()
        .filter_map(|(category, pattern)| {
            let before = decision(previous, category, pattern);
            let after = decision(current, category, pattern);
            (before != after).then(|| RuleChange {
                category: category.clone(),
                pattern: pattern.clone(),
                before,
                after,
            })
        })
        .collect()
}

/// Record changed rules in the host log.
///
/// One store serves every session of a workspace runtime, so the event names the document and
/// workspace rather than a session.
fn log_rule_changes(path: &Path, workspace: &Path, source: &str, changes: &[RuleChange]) {
    if changes.is_empty() {
        return;
    }
    let summary = changes
        .iter()
        .map(|change| {
            let label = |decision: Option<PermissionDecision>| match decision {
                Some(PermissionDecision::Allow) => "allow",
                Some(PermissionDecision::Ask) => "ask",
                Some(PermissionDecision::Deny) => "deny",
                None => "none",
            };
            format!(
                "{}:{} {}->{}",
                change.category,
                change.pattern,
                label(change.before),
                label(change.after)
            )
        })
        .collect::<Vec<_>>()
        .join(", ");
    tracing::info!(target: "forge::harness", event_name = "permission.rules_changed",
        path = %path.display(), workspace = %workspace.display(), source,
        count = changes.len(), changes = %summary);
}

/// Serialize read-merge-write cycles across every host that shares the permission document.
///
/// The lock file sits beside the document rather than replacing it, because the document itself
/// is swapped by rename and a lock on a renamed-away inode would exclude nobody.
fn permission_writer_lock(path: &Path) -> Result<fs::File> {
    crate::storage::exclusive_file_lock(
        &path.with_extension("json.lock"),
        "permission document writer",
    )
}

/// Read and validate the document on disk, or `None` when no document exists yet.
///
/// An invalid document is an error rather than an absent one, so a hand-edited file with a
/// mistake is reported and never overwritten by a merge.
fn read_disk_document(path: &Path) -> Result<Option<PermissionDocument>> {
    let source = match fs::read_to_string(path) {
        Ok(source) => source,
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => return Ok(None),
        Err(error) => {
            return Err(error)
                .with_context(|| format!("read permission document {}", path.display()));
        }
    };
    parse_permission_document(&source)
        .map(Some)
        .with_context(|| format!("validate permission document {}", path.display()))
}

/// Replace the document with one rename, so a concurrent reader sees either the old or the new
/// document and never a missing file. Both platforms' `rename` replace an existing destination.
fn atomic_write(path: &Path, source: &str) -> Result<()> {
    let temporary = path.with_extension(format!("json.{}.tmp", std::process::id()));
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

#[cfg(test)]
mod tests {
    use super::*;
    use crate::permissions::document::{CATEGORY_MCP, CATEGORY_TOOL};

    fn rule(
        category: &str,
        pattern: &str,
        decision: PermissionDecision,
    ) -> (String, String, PermissionDecision) {
        (category.into(), pattern.into(), decision)
    }

    fn disk_rule(path: &Path, category: &str, pattern: &str) -> Option<PermissionDecision> {
        read_disk_document(path)
            .unwrap()
            .unwrap()
            .permission
            .get(category)
            .and_then(|rule_map| rule_map.get(pattern))
            .copied()
    }

    fn admit_all(_: &PermissionStore) -> Result<()> {
        Ok(())
    }

    /// Admit only while the adopted rules do not deny `fixture/ping`, as an approval re-check would.
    fn refuse_denied_ping(store: &PermissionStore) -> Result<()> {
        anyhow::ensure!(
            store
                .compiled()
                .document
                .permission
                .get(CATEGORY_MCP)
                .and_then(|rules| rules.get("fixture/ping"))
                != Some(&PermissionDecision::Deny),
            "the saved permission policy now denies this request"
        );
        Ok(())
    }

    /// Two hosts sharing one document keep each other's grants instead of saving private snapshots.
    #[test]
    fn grants_from_two_hosts_merge_into_the_shared_document() -> Result<()> {
        let directory = tempfile::tempdir()?;
        let path = directory.path().join("permissions.json");
        let mut first_host = PermissionStore::load(&path, directory.path())?;
        let mut second_host = PermissionStore::load(&path, directory.path())?;

        first_host.commit_approval(
            admit_all,
            &[rule(CATEGORY_TOOL, "first", PermissionDecision::Allow)],
            || Ok(()),
        )?;
        second_host.commit_approval(
            admit_all,
            &[rule(CATEGORY_TOOL, "second", PermissionDecision::Allow)],
            || Ok(()),
        )?;

        assert_eq!(
            disk_rule(&path, CATEGORY_TOOL, "first"),
            Some(PermissionDecision::Allow)
        );
        assert_eq!(
            disk_rule(&path, CATEGORY_TOOL, "second"),
            Some(PermissionDecision::Allow)
        );
        assert_eq!(
            second_host.compiled().document.permission[CATEGORY_TOOL].get("first"),
            Some(&PermissionDecision::Allow)
        );
        second_host.commit_approval(admit_all, &[], || Ok(()))?;
        Ok(())
    }

    /// A host learns another host's denial before applying a stale approval or directory grant.
    #[test]
    fn a_denial_saved_by_another_host_survives_a_later_grant() -> Result<()> {
        let directory = tempfile::tempdir()?;
        let path = directory.path().join("permissions.json");
        let mut first_host = PermissionStore::load(&path, directory.path())?;
        let mut second_host = PermissionStore::load(&path, directory.path())?;
        first_host.set_rule_list(&[rule(
            CATEGORY_MCP,
            "fixture/ping",
            PermissionDecision::Deny,
        )])?;
        let result = second_host.commit_approval(
            refuse_denied_ping,
            &[rule(
                CATEGORY_MCP,
                "fixture/ping",
                PermissionDecision::Allow,
            )],
            || panic!("stale approval cannot grant a directory"),
        );

        assert!(result.unwrap_err().to_string().contains("now denies"));
        assert_eq!(
            disk_rule(&path, CATEGORY_MCP, "fixture/ping"),
            Some(PermissionDecision::Deny)
        );
        assert_eq!(
            second_host.compiled().document.permission[CATEGORY_MCP].get("fixture/ping"),
            Some(&PermissionDecision::Deny)
        );
        Ok(())
    }

    /// An admission check that passes lets an approval commit even though another host changed
    /// an unrelated rule since the request was evaluated.
    #[test]
    fn an_unrelated_change_from_another_host_keeps_an_approval() -> Result<()> {
        let directory = tempfile::tempdir()?;
        let path = directory.path().join("permissions.json");
        let mut first_host = PermissionStore::load(&path, directory.path())?;
        let mut second_host = PermissionStore::load(&path, directory.path())?;
        first_host.set_rule_list(&[rule(CATEGORY_TOOL, "other", PermissionDecision::Deny)])?;

        second_host.commit_approval(
            refuse_denied_ping,
            &[rule(CATEGORY_MCP, "fixture/ping", PermissionDecision::Allow)],
            || Ok(()),
        )?;

        assert_eq!(
            disk_rule(&path, CATEGORY_MCP, "fixture/ping"),
            Some(PermissionDecision::Allow)
        );
        assert_eq!(
            disk_rule(&path, CATEGORY_TOOL, "other"),
            Some(PermissionDecision::Deny)
        );
        Ok(())
    }

    /// Rule changes list additions, removals, and changed decisions, and ignore rules that kept
    /// their decision.
    #[test]
    fn rule_changes_list_only_differing_rules() -> Result<()> {
        let previous = parse_permission_document(
            r#"{"permission":{"bash":{"keep":"allow","drop":"allow"},"mcp":{"flip":"ask"}}}"#,
        )?;
        let current = parse_permission_document(
            r#"{"permission":{"bash":{"keep":"allow"},"mcp":{"flip":"deny"},"tool":{"new":"deny"}}}"#,
        )?;
        let change = |category: &str, pattern: &str, before, after| RuleChange {
            category: category.into(),
            pattern: pattern.into(),
            before,
            after,
        };
        assert_eq!(
            rule_changes(&previous, &current),
            vec![
                change("bash", "drop", Some(PermissionDecision::Allow), None),
                change(
                    "mcp",
                    "flip",
                    Some(PermissionDecision::Ask),
                    Some(PermissionDecision::Deny)
                ),
                change("tool", "new", None, Some(PermissionDecision::Deny)),
            ]
        );
        Ok(())
    }

    /// An invalid hand-edited document is reported, never replaced by a merged snapshot.
    #[test]
    fn a_merge_refuses_to_overwrite_an_invalid_document() -> Result<()> {
        let directory = tempfile::tempdir()?;
        let path = directory.path().join("permissions.json");
        let mut store = PermissionStore::load(&path, directory.path())?;
        fs::write(&path, "{ not json")?;

        let failure = store
            .commit_approval(
                admit_all,
                &[rule(CATEGORY_TOOL, "probe", PermissionDecision::Allow)],
                || Ok(()),
            )
            .unwrap_err();

        assert!(format!("{failure:#}").contains("validate permission document"));
        assert_eq!(fs::read_to_string(&path)?, "{ not json");
        Ok(())
    }
}
