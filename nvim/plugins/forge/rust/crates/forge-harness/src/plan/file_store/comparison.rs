//! Compare one accepted revision against a single observation of workspace sources.

use super::DeclarationDesign;
use forge_plan::implementation_report::FileDifference;
use forge_plan::{FileComparison, comparison_text};
use crate::error::Result;
use forge_checkpoint::CheckpointRecord;
use forge_checkpoint::ObjectStore;
use forge_plan::SemanticProgress;
use forge_syntax::syntax::DeclarationOverview;
use std::cell::RefCell;
use std::collections::{BTreeMap, BTreeSet};
use std::path::Path;

/// Explain the reduced progress evidence when no repository baseline exists.
pub(super) const CHECKPOINT_WARNING: &str =
    "Workspace-wide deviation detection is unavailable without a repository checkpoint.";

/// Hold progress and report inputs from the same source observation.
#[derive(Default)]
pub(crate) struct ExecutionComparison {
    pub(crate) progress: SemanticProgress,
    pub(crate) digests: BTreeMap<String, String>,
    pub(crate) differences: Vec<FileDifference>,
    pub(crate) workspace_wide: bool,
}

struct WorkspaceChanges<'a> {
    initial: Option<&'a CheckpointRecord>,
    objects: &'a ObjectStore,
    candidates: BTreeSet<String>,
}

impl ExecutionComparison {
    /// Compare accepted and checkpoint paths for an implementation completion request.
    pub(crate) fn collect(
        design: &DeclarationDesign,
        initial: Option<&CheckpointRecord>,
        objects: &ObjectStore,
        workspace: &Path,
        candidates: BTreeSet<String>,
        source_at: impl Fn(&str) -> Result<Option<String>>,
    ) -> Result<Self> {
        let workspace_changes = WorkspaceChanges {
            initial,
            objects,
            candidates,
        };
        Self::scan(design, workspace, Some(workspace_changes), source_at)
    }

    /// Read each relevant file once, including sources requested by export resolution.
    fn scan(
        design: &DeclarationDesign,
        workspace: &Path,
        workspace_changes: Option<WorkspaceChanges<'_>>,
        read: impl Fn(&str) -> Result<Option<String>>,
    ) -> Result<Self> {
        let parsed = design.parsed()?;
        let mut result = Self::default();
        let mut paths = parsed
            .proposed
            .keys()
            .chain(design.baseline.keys())
            .cloned()
            .collect::<BTreeSet<_>>();
        if let Some(changes) = &workspace_changes {
            paths.extend(changes.candidates.iter().cloned());
            result.workspace_wide = changes.initial.is_some();
        }
        // Export resolution can request a root before its own comparison, including
        // negative lookups. Reuse the first read for each path.
        let sources = RefCell::new(BTreeMap::<String, Option<String>>::new());
        let source_at = |path: &str| -> Result<Option<String>> {
            if let Some(source) = sources.borrow().get(path) {
                return Ok(source.clone());
            }
            let source = read(path)?;
            sources.borrow_mut().insert(path.into(), source.clone());
            Ok(source)
        };
        for path in paths {
            let expected = parsed.proposed.get(&path);
            let planned = expected.is_some() || design.baseline.contains_key(&path);
            if !planned && !DeclarationOverview::supports(&path) {
                continue;
            }
            let source = match source_at(&path) {
                Ok(source) => source,
                Err(error) => {
                    result
                        .progress
                        .unverified
                        .push(format!("{path}: {error:#}"));
                    continue;
                }
            };
            let accepted = if planned {
                expected.cloned()
            } else if let Some(WorkspaceChanges {
                initial: Some(initial),
                objects,
                ..
            }) = &workspace_changes
            {
                let before = initial.read(objects, &path)?;
                if before.as_deref() == source.as_deref().map(str::as_bytes) {
                    continue;
                }
                match before {
                    Some(bytes) => Some(comparison_text(&path, std::str::from_utf8(&bytes)?)?),
                    None => None,
                }
            } else {
                continue;
            };
            result
                .progress
                .source_digest
                .insert(path.clone(), digest(source.as_deref()));
            let comparison = FileComparison {
                path: &path,
                planned,
                accepted,
                source: source.as_deref(),
            };
            match comparison.inspect(
                workspace,
                &mut result.progress,
                &|path| source_at(path).map_err(|error| forge_plan::PlanError::Callback(Box::new(error))),
                workspace_changes.is_some(),
            ) {
                Ok(Some(difference)) => result.differences.push(difference),
                Ok(None) => {}
                Err(error) => result.progress.unverified.push(format!("{path}: {error:#}")),
            }
        }
        if workspace_changes.is_some() {
            result.digests = result.progress.source_digest.clone();
            for (path, source) in sources.into_inner() {
                result
                    .digests
                    .entry(path)
                    .or_insert_with(|| digest(source.as_deref()));
            }
        }
        Ok(result)
    }

}

/// Scan only accepted paths, without the workspace-wide differences a report needs.
pub(super) fn scan_progress(design: &DeclarationDesign, workspace: &Path) -> Result<SemanticProgress> {
    let comparison = ExecutionComparison::scan(design, workspace, None, |path| {
        super::workspace_source(workspace, path)
    })?;
    Ok(comparison.progress)
}

/// Encode the source read for the comparison, including an absent file.
pub(crate) fn digest(source: Option<&str>) -> String {
    source.map_or_else(
        || "absent".into(),
        |source| super::digest(source.as_bytes()),
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn semantic_scan_detects_source_configuration_deletions_and_parse_failure() {
        let workspace = tempfile::tempdir().unwrap();
        let design = DeclarationDesign::scratch(BTreeMap::from([
            ("main.rs".into(), "fn run();\n".into()),
            ("config.json".into(), "{\"enabled\":true}\n".into()),
        ]))
        .unwrap();
        let missing = scan_progress(&design, workspace.path()).unwrap().missing;
        assert_eq!(missing, ["config.json", "main.rs"]);
        std::fs::write(workspace.path().join("main.rs"), "fn run() {}\n").unwrap();
        std::fs::write(workspace.path().join("config.json"), "{\"enabled\":true}\n").unwrap();
        let unchanged = scan_progress(&design, workspace.path()).unwrap();
        assert!(unchanged.missing.is_empty());
        assert!(unchanged.different.is_empty());
        assert!(unchanged.unverified.is_empty());
        std::fs::write(workspace.path().join("main.rs"), "fn run( broken").unwrap();

        std::fs::write(
            workspace.path().join("config.json"),
            "{\"enabled\":false}\n",
        )
        .unwrap();
        let progress = scan_progress(&design, workspace.path()).unwrap();
        assert!(
            matches!(progress.unverified.as_slice(), [file] if file.starts_with("main.rs:")),
            "{progress:?}"
        );
        assert!(
            matches!(progress.different.as_slice(), [file] if file.starts_with("config.json:")),
            "{progress:?}"
        );
    }
}
