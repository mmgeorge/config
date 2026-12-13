#[cfg(test)]
use super::DeclarationDesign;
use super::PlanExecutionRecord;
#[cfg(test)]
use crate::checkpoint::CheckpointRecord;
use crate::storage::objects::ObjectStore;
#[cfg(test)]
use anyhow::ensure;
use anyhow::{Context, Result};
pub use forge_plan::implementation_report::*;
#[cfg(test)]
use std::collections::{BTreeMap, BTreeSet};
#[cfg(test)]
use std::path::Path;

pub(crate) use forge_plan_review::implementation_report::{REVIEW_PREFIX, report_exchange};

/// Open the same PlanReview action from live and saved timeline rows.
pub(crate) fn review_action(exchange_id: &str) -> crate::buffer::projection::TranscriptAction {
    crate::buffer::projection::TranscriptAction::Plan {
        plan_id: format!("{REVIEW_PREFIX}{exchange_id}"),
        revision: None,
    }
}

/// Bind frozen report data to the active execution and its object store.
pub(crate) trait ReportStore: Sized {
    fn new(execution: &PlanExecutionRecord) -> Self;
    fn project(self, comparison: &super::comparison::ExecutionComparison) -> Result<Self>;
    fn save(&self, objects: &ObjectStore, incomplete: bool) -> Result<ImplementationReportRef>;
    fn load(objects: &ObjectStore, reference: &ImplementationReportRef) -> Result<Self>;
    #[cfg(test)]
    fn capture(
        self,
        original: &DeclarationDesign,
        initial: Option<&CheckpointRecord>,
        current: Option<&CheckpointRecord>,
        objects: &ObjectStore,
        workspace: &Path,
    ) -> Result<(Self, BTreeMap<String, String>)>;
}

impl ReportStore for ImplementationReport {
    fn new(execution: &PlanExecutionRecord) -> Self {
        Self {
            original_revision: execution.original_revision,
            accepted_revision: execution.revision,
            revisions: execution.revision_history.clone(),
            file: Vec::new(),
            unavailable: Vec::new(),
            review: Some(ExecutionReview::default()),
        }
    }

    /// Inspect checkpoint changes in report fixtures.
    #[cfg(test)]
    fn capture(
        self,
        original: &DeclarationDesign,
        initial: Option<&CheckpointRecord>,
        current: Option<&CheckpointRecord>,
        objects: &ObjectStore,
        workspace: &Path,
    ) -> Result<(Self, BTreeMap<String, String>)> {
        let paths = match (initial, current) {
            (Some(initial), Some(current)) => initial.changed_paths(current)?.into_iter().collect(),
            _ => BTreeSet::new(),
        };
        let comparison = super::comparison::ExecutionComparison::collect(
            original,
            initial,
            objects,
            workspace,
            paths,
            |path| match current {
                Some(current) => current
                    .read(objects, path)
                    .and_then(|bytes| bytes.map(String::from_utf8).transpose().map_err(Into::into)),
                None => super::workspace_source(workspace, path),
            },
        )?;
        ensure!(
            comparison.progress.unverified.is_empty(),
            "{:?}",
            comparison.progress.unverified
        );
        Ok((self.project(&comparison)?, comparison.digests))
    }

    /// Bind fresh report text and explanations to the verified declaration pairs.
    fn project(mut self, comparison: &super::comparison::ExecutionComparison) -> Result<Self> {
        if !comparison.workspace_wide {
            self.unavailable.push(
                "Workspace-wide comparison unavailable without an execution baseline.".into(),
            );
        }
        let review = self.review.as_mut().context("missing execution report")?;
        for difference in &comparison.differences {
            let path = &difference.file.path;
            let fingerprint = serde_json::to_vec(&(
                self.accepted_revision,
                path,
                &difference.accepted,
                &difference.implemented,
            ))?;
            review.deviations.push(Deviation {
                id: super::digest(&fingerprint)[..16].to_owned(),
                path: path.clone(),
                accepted: difference.accepted.clone(),
                implemented: difference.implemented.clone(),
            });
            self.file.push(difference.file.clone());
        }
        Ok(self)
    }

    /// Publish immutable report bytes before their reference joins the execution transaction.
    fn save(&self, objects: &ObjectStore, incomplete: bool) -> Result<ImplementationReportRef> {
        Ok(ImplementationReportRef {
            object_id: objects.put(&serde_json::to_vec(self)?)?,
            files: self.file.len(),
            helpers: self.file.iter().map(|file| file.internal.len()).sum(),
            incomplete: incomplete || !self.unavailable.is_empty(),
        })
    }

    fn load(objects: &ObjectStore, reference: &ImplementationReportRef) -> Result<Self> {
        serde_json::from_slice(&objects.get(&reference.object_id)?).map_err(Into::into)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn shared_comparison_reads_once_and_rebinds_explanations() -> Result<()> {
        let workspace = tempfile::tempdir()?;
        let data = tempfile::tempdir()?;
        let objects = crate::storage::objects::open(data.path())?;
        let design = DeclarationDesign::scratch(BTreeMap::from([
            ("settings.json".into(), "{\"mode\":1}".into()),
            ("src/lib.rs".into(), "pub fn load() -> u32;\n".into()),
        ]))?;
        let mut seen = BTreeSet::new();
        let paths = std::cell::RefCell::new(&mut seen);
        let comparison = crate::plan::comparison::ExecutionComparison::collect(
            &design,
            None,
            &objects,
            workspace.path(),
            BTreeSet::new(),
            |path| {
                assert!(
                    paths.borrow_mut().insert(path.to_owned()),
                    "duplicate read of {path}"
                );
                Ok(match path {
                    "src/lib.rs" => Some("pub fn load() -> u64 { 1 }".into()),
                    "settings.json" => Some("{\"mode\":2}".into()),
                    _ => None,
                })
            },
        )?;
        assert!(comparison.progress.unverified.is_empty());
        assert_eq!(comparison.progress.declaration_changes.len(), 2);
        let first = report().project(&comparison)?;
        let review = first.review.unwrap();
        assert_eq!(review.deviations.len(), 2);
        assert!(review.validate().is_err());
        let ids = review
            .deviations
            .iter()
            .map(|item| item.id.clone())
            .collect::<Vec<_>>();
        let mut next = report();
        let review = next.review.as_mut().unwrap();
        review.markdown = "Updated report".into();
        review.explanations.push(Explanation {
            ids: ids.clone(),
            reason: "New format".into(),
        });
        let updated = next.project(&comparison)?.review.unwrap();
        assert_eq!(updated.markdown, "Updated report");
        assert_eq!(updated.deviations[0].id, ids[0]);
        updated.validate()
    }

    fn report() -> ImplementationReport {
        ImplementationReport {
            original_revision: 1,
            accepted_revision: 2,
            review: Some(ExecutionReview::default()),
            revisions: Vec::new(),
            file: Vec::new(),
            unavailable: Vec::new(),
        }
    }

    /// Cover grouped reasons, stale or duplicate IDs and conforming sibling declarations.
    #[test]
    fn execution_report_requires_current_explanations_and_projects_only_deviations() -> Result<()> {
        let mut report = report();
        let review = report.review.as_mut().unwrap();
        assert!(review.validate().is_err());
        review.markdown = "## Implementation\n\nUpdated the cache.".into();
        review.validate()?;
        for (id, path, before, after) in [
            (
                "changed",
                "src/cache.rs",
                Some("pub fn same();\npub fn load() -> u32;\n"),
                Some("pub fn same();\npub fn load() -> u64;\n"),
            ),
            ("removed", "src/old.rs", Some("pub fn removed();\n"), None),
            ("new", "src/new.rs", None, Some("pub fn added();\n")),
            (
                "config",
                "config.json",
                Some(r#"{"size":1}"#),
                Some(r#"{"size":2}"#),
            ),
        ] {
            review.deviations.push(Deviation {
                id: id.into(),
                path: path.into(),
                accepted: before.map(str::to_owned),
                implemented: after.map(str::to_owned),
            });
        }
        assert!(review.validate().is_err());
        review.explanations.push(Explanation {
            ids: vec![
                "changed".into(),
                "new".into(),
                "removed".into(),
                "config".into(),
            ],
            reason: " ".into(),
        });
        assert!(review.validate().is_err());
        review.explanations[0].reason = "Cache sizes need wider counters.".into();
        review.explanations[0].ids.push("new".into());
        assert!(review.validate().is_err());
        *review.explanations[0].ids.last_mut().unwrap() = "stale".into();
        assert!(review.validate().is_err());
        review.explanations[0].ids.pop();
        review.validate()?;
        let document = report.review_document("execution-report-1")?;
        let design = document.design.as_ref().unwrap();
        assert_eq!(design.document.walkthrough.len(), 4);
        assert!(!design.baseline["src/cache.rs"].text.contains("same"));
        assert!(!design.proposed_source["src/cache.rs"].contains("same"));
        assert!(design.proposed_source["src/cache.rs"].contains("u64"));
        assert!(design.baseline["src/cache.rs"].text.contains("u32"));
        assert!(!design.proposed_source.contains_key("src/old.rs"));
        assert!(!design.baseline.contains_key("src/new.rs"));
        let rendered = crate::plan::design_review::render(&document)?;
        assert!(rendered.markdown.contains("Plan deviations"));
        assert!(rendered.markdown.contains("config.json"));
        Ok(())
    }

    #[test]
    fn checkpoint_comparison_includes_deletions_and_new_files_without_attributing_existing_edits() {
        use crate::checkpoint::CheckpointFile;
        let workspace = tempfile::tempdir().unwrap();
        let data = tempfile::tempdir().unwrap();
        let objects = crate::storage::objects::open(data.path()).unwrap();
        let mut initial = CheckpointRecord {
            id: "before".into(),
            session_id: "s".into(),
            workspace: workspace.path().to_string_lossy().into(),
            head: "UNBORN".into(),
            tree: None,
            retained: None,
            file: Vec::new(),
            deleted: Vec::new(),
            checkout: BTreeMap::new(),
            excluded: Default::default(),
            created_at_ms: 0,
        };
        for (path, source) in [
            ("existing.rs", "fn user_edit() {}"),
            ("removed.rs", "fn removed() {}"),
        ] {
            initial.file.push(CheckpointFile {
                path: path.into(),
                object_id: objects.put(source.as_bytes()).unwrap(),
                mode: 0o100644,
            });
        }
        let mut current = initial.clone();
        current.file.retain(|file| file.path != "removed.rs");
        current.file.push(CheckpointFile {
            path: "added.rs".into(),
            object_id: objects.put(b"fn added() {}").unwrap(),
            mode: 0o100644,
        });
        assert_eq!(
            initial.changed_paths(&current).unwrap(),
            ["added.rs", "removed.rs"]
        );
        let (report, _) = report()
            .capture(
                &DeclarationDesign::scratch(BTreeMap::new()).unwrap(),
                Some(&initial),
                Some(&current),
                &objects,
                workspace.path(),
            )
            .unwrap();
        assert!(!report.file.iter().any(|file| file.path == "existing.rs"));
        assert!(
            report
                .file
                .iter()
                .any(|file| file.path == "added.rs" && file.internal.len() == 1)
        );
        assert!(report.file.iter().any(|file| file.path == "removed.rs"));
    }
}
