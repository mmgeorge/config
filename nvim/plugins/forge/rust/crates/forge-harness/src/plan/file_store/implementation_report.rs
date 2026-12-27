#[cfg(test)]
use super::DeclarationDesign;
use crate::error::Result;
#[cfg(test)]
use forge_checkpoint::CheckpointRecord;
use forge_checkpoint::ObjectStore;
pub(crate) use forge_plan::implementation_report::*;
#[cfg(test)]
use std::collections::BTreeMap;

pub(crate) use forge_plan_review::implementation_report::report_exchange;

/// Bind frozen report data to the active execution and its object store.
pub(crate) trait ReportStore: Sized {
    fn save(&self, objects: &ObjectStore, incomplete: bool) -> Result<ImplementationReportRef>;
    fn load(objects: &ObjectStore, reference: &ImplementationReportRef) -> Result<Self>;
}

impl ReportStore for ImplementationReport {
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
    fn checkpoint_comparison_includes_deletions_and_new_files_without_attributing_existing_edits() {
        use forge_checkpoint::CheckpointFile;
        let workspace = tempfile::tempdir().unwrap();
        let data = tempfile::tempdir().unwrap();
        let objects = forge_history::objects::open(data.path()).unwrap();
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
        let files = comparison.differences.into_iter().map(|difference| difference.file).collect::<Vec<_>>();
        assert!(!files.iter().any(|file| file.path == "existing.rs"));
        assert!(
            files
                .iter()
                .any(|file| file.path == "added.rs" && file.internal.len() == 1)
        );
        assert!(files.iter().any(|file| file.path == "removed.rs"));
    }
}
