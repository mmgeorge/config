#[cfg(test)]
use super::DeclarationDesign;
use super::PlanExecutionRecord;
use super::comparison::FileDifference;
use crate::error::Result;
use crate::history::objects::ObjectStore;
#[cfg(test)]
use crate::session::checkpoints::CheckpointRecord;
pub use forge_plan::implementation_report::*;
#[cfg(test)]
use std::collections::BTreeMap;

pub(crate) use forge_plan_review::implementation_report::{REVIEW_PREFIX, report_exchange};

/// Open the same PlanReview action from live and saved timeline rows.
pub(crate) fn review_action(
    exchange_id: &str,
) -> crate::session::presentation::projection::TranscriptAction {
    crate::session::presentation::projection::TranscriptAction::Plan {
        plan_id: format!("{REVIEW_PREFIX}{exchange_id}"),
        revision: None,
    }
}

/// Bind frozen report data to the active execution and its object store.
pub(crate) trait ReportStore: Sized {
    fn new(
        execution: &PlanExecutionRecord,
        markdown: String,
        differences: Vec<FileDifference>,
        workspace_wide: bool,
    ) -> Self;
    fn save(&self, objects: &ObjectStore, incomplete: bool) -> Result<ImplementationReportRef>;
    fn load(objects: &ObjectStore, reference: &ImplementationReportRef) -> Result<Self>;
}

impl ReportStore for ImplementationReport {
    fn new(
        execution: &PlanExecutionRecord,
        markdown: String,
        differences: Vec<FileDifference>,
        workspace_wide: bool,
    ) -> Self {
        let (file, deviations) = report_files(differences);
        let mut unavailable = Vec::new();
        if !workspace_wide {
            unavailable.push(
                "Workspace-wide comparison unavailable without an execution baseline.".into(),
            );
        }
        Self {
            original_revision: execution.original_revision,
            accepted_revision: execution.revision,
            revisions: execution.revision_history.clone(),
            file,
            unavailable,
            review: Some(ExecutionReview {
                markdown,
                deviations,
                ..ExecutionReview::default()
            }),
        }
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

fn report_files(differences: Vec<FileDifference>) -> (Vec<ImplementationFile>, Vec<Deviation>) {
    differences
        .into_iter()
        .map(|difference| {
            let deviation = Deviation {
                id: String::new(),
                path: difference.file.path.clone(),
                accepted: difference.accepted,
                implemented: difference.implemented,
            };
            (difference.file, deviation)
        })
        .unzip()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn checkpoint_comparison_includes_deletions_and_new_files_without_attributing_existing_edits() {
        use crate::session::checkpoints::CheckpointFile;
        let workspace = tempfile::tempdir().unwrap();
        let data = tempfile::tempdir().unwrap();
        let objects = crate::history::objects::open(data.path()).unwrap();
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
                directory_link: false,
                path: path.into(),
                object_id: objects.put(source.as_bytes()).unwrap(),
                mode: 0o100644,
            });
        }
        let mut current = initial.clone();
        current.file.retain(|file| file.path != "removed.rs");
        current.file.push(CheckpointFile {
            directory_link: false,
            path: "added.rs".into(),
            object_id: objects.put(b"fn added() {}").unwrap(),
            mode: 0o100644,
        });
        assert_eq!(
            initial.changed_paths(&current).unwrap(),
            ["added.rs", "removed.rs"]
        );
        let comparison = super::super::comparison::ExecutionComparison::collect(
            &DeclarationDesign::scratch(BTreeMap::new()).unwrap(),
            Some(&initial),
            &objects,
            workspace.path(),
            initial
                .changed_paths(&current)
                .unwrap()
                .into_iter()
                .collect(),
            |path| {
                Ok(current
                    .read(&objects, path)?
                    .map(String::from_utf8)
                    .transpose()?)
            },
        )
        .unwrap();
        let (files, _) = report_files(comparison.differences);
        assert!(!files.iter().any(|file| file.path == "existing.rs"));
        assert!(
            files
                .iter()
                .any(|file| file.path == "added.rs" && file.internal.len() == 1)
        );
        assert!(files.iter().any(|file| file.path == "removed.rs"));
    }
}
