use crate::error::{Context, Result, ensure};
use crate::history::objects::ObjectStore;
use crate::session::checkpoints::CheckpointRecord;
use forge_diff::source::DocumentPair;
use forge_diff::{
    patch::UnifiedPatch,
    saved_source::{SavedDiffSource, SavedFileSource},
};
use forge_syntax::source::{Representation, SourceVersion};
use std::{path::Path, sync::Arc};

type CheckpointPair = (CheckpointRecord, CheckpointRecord, ObjectStore);

/// Immutable source of an expandable transcript comparison.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum DiffSource {
    /// Inline patch and any saved workspace boundaries that can substantiate it.
    Patch {
        /// Captured patch text.
        text: Arc<String>,
        /// Original before and after records, when available.
        checkpoint: Option<SavedCheckpoint>,
    },
    /// Comparison rebuilt from the two checkpoints of an indexed exchange.
    Checkpoint(crate::history::IndexedCheckpointDiff),
    /// File edits reported by a tool.
    Reported(crate::history::IndexedFileChanges),
    /// Patch in the saved plan revision.
    PlanPatch(crate::history::IndexedPlanPatch),
}

impl DiffSource {
    /// Load the comparison from its captured source outside the presentation lock.
    pub(crate) async fn load(
        self,
        data_root: &Path,
        reads: &forge_git::read_pool::BlockingReadPool,
        diff: &Arc<forge_diff::engine::DiffEngine>,
    ) -> Result<SavedDiffSource> {
        match self {
            Self::Patch { text, checkpoint } => {
                let root = data_root.to_owned();
                reads
                    .submit_wait(text.len(), move |_| {
                        Ok(capture(&root, checkpoint.as_ref(), text))
                    })
                    .await?
                    .finish()
                    .await
                    .map_err(Into::into)
            }
            Self::Checkpoint(source) => capture_indexed(data_root, source, reads, diff).await,
            Self::Reported(source) => {
                capture_patch(data_root, reads, move |root| source.load(root)).await
            }
            Self::PlanPatch(source) => {
                capture_patch(data_root, reads, move |root| source.load(root)).await
            }
        }
    }
}

/// Saved workspace boundaries attached to an inline patch.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct SavedCheckpoint {
    /// Session that owns both retained checkpoints.
    pub session_id: String,
    /// Initial checkpoint ID.
    pub before: String,
    /// Closing checkpoint ID.
    pub after: String,
}

fn capture(
    data_root: &Path,
    checkpoint: Option<&SavedCheckpoint>,
    text: impl Into<Arc<String>>,
) -> SavedDiffSource {
    capture_sources(text.into(), || {
        checkpoint.map(|checkpoint| load_checkpoint_pair(data_root, checkpoint))
    })
}

/// Rebuild an indexed comparison from the original retained workspace boundaries on demand.
async fn capture_indexed(
    data_root: &Path,
    source: crate::history::IndexedCheckpointDiff,
    reads: &forge_git::read_pool::BlockingReadPool,
    diff: &Arc<forge_diff::engine::DiffEngine>,
) -> Result<SavedDiffSource> {
    let root = data_root.to_owned();
    let (before, after, objects) = reads
        .submit_wait(root.as_os_str().as_encoded_bytes().len(), move |_| {
            Ok(source.load(&root))
        })
        .await?
        .finish()
        .await??;
    let text = crate::session::checkpoints::checkpoint_diff(&objects, reads, diff, &before, &after)
        .await?;
    reads
        .submit_wait(text.len(), move |_| {
            Ok(capture_sources(Arc::new(text), || {
                Some(Ok((before, after, objects)))
            }))
        })
        .await?
        .finish()
        .await
        .map_err(Into::into)
}

async fn capture_patch(
    data_root: &Path,
    reads: &forge_git::read_pool::BlockingReadPool,
    load: impl FnOnce(&Path) -> Result<String> + Send + 'static,
) -> Result<SavedDiffSource> {
    let root = data_root.to_owned();
    reads
        .submit_wait(root.as_os_str().as_encoded_bytes().len(), move |_| {
            Ok(load(&root).map(|text| capture(&root, None, text)))
        })
        .await?
        .finish()
        .await?
}

fn capture_sources(
    text: Arc<String>,
    captured: impl FnOnce() -> Option<Result<CheckpointPair>>,
) -> SavedDiffSource {
    let parsed = match UnifiedPatch::parse(&text) {
        Ok(parsed) => parsed,
        Err(failure) => {
            return SavedDiffSource {
                text: text.clone(),
                file: Vec::new(),
                diagnostic: Some(format!("saved patch cannot be classified: {failure}")),
            };
        }
    };
    let captured = captured();
    let file = parsed
        .file
        .iter()
        .map(|file| {
            let source = (|| -> Result<DocumentPair<forge_syntax::source::SourceVersion>> {
                let captured = captured
                    .as_ref()
                    .context("complete captured sources are unavailable")?;
                let (before, after, objects) = captured.as_ref().map_err(|failure| {
                    crate::error::HarnessError::Rejected(format!("{failure:#}"))
                })?;
                Ok(DocumentPair::Both(
                    read_source(before, objects, file.old_path.as_deref())?,
                    read_source(after, objects, file.new_path.as_deref())?,
                ))
            })()
            .map_err(|failure| format!("{failure:#}"));
            SavedFileSource {
                old_path: file.old_path.clone(),
                new_path: file.new_path.clone(),
                source,
            }
        })
        .collect();
    SavedDiffSource {
        text,
        file,
        diagnostic: None,
    }
}

fn load_checkpoint_pair(data_root: &Path, checkpoint: &SavedCheckpoint) -> Result<CheckpointPair> {
    let store = crate::history::HistoryReader::current(data_root)?;
    let before = store
        .load_checkpoint(&checkpoint.before)?
        .context("saved before checkpoint is unavailable")?;
    let after = store
        .load_checkpoint(&checkpoint.after)?
        .context("saved after checkpoint is unavailable")?;
    ensure!(
        before.id == checkpoint.before && after.id == checkpoint.after,
        "saved checkpoint content identity differs from its requested record"
    );
    ensure!(
        before.session_id == checkpoint.session_id && after.session_id == checkpoint.session_id,
        "saved checkpoint belongs to another session"
    );
    ensure!(
        before.workspace == after.workspace,
        "saved checkpoint workspaces differ"
    );
    Ok((before, after, crate::history::objects::open(data_root)?))
}

fn read_source(
    checkpoint: &CheckpointRecord,
    objects: &ObjectStore,
    path: Option<&str>,
) -> Result<SourceVersion> {
    let bytes = match path {
        Some(path) => checkpoint
            .read(objects, path)?
            .with_context(|| format!("captured source is unavailable: {path}"))?,
        None => Vec::new(),
    };
    SourceVersion::new(bytes, Representation::Raw).map_err(crate::error::HarnessError::from)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::checkpoints::CheckpointFile;
    use std::collections::{BTreeMap, BTreeSet};

    #[test]
    fn saved_sources_use_immutable_checkpoint_objects_and_reject_foreign_provenance() -> Result<()>
    {
        let workspace = tempfile::tempdir()?;
        forge_git::test_support::init_repository(workspace.path());
        let data = tempfile::tempdir()?;
        let mut store = crate::history::SqliteStore::open(data.path())?;
        store.save_session(&crate::history::test::session(
            "captured-session",
            &workspace.path().to_string_lossy(),
        ))?;
        let before_text = b"pub fn saved() { previous(); }\n";
        let after_text = b"pub fn saved() { updated(); }\n";
        let before = record("before", workspace.path(), store.objects.put(before_text)?);
        let after = record("after", workspace.path(), store.objects.put(after_text)?);
        let before_id = store.save_checkpoint(&before)?;
        let after_id = store.save_checkpoint(&after)?;
        std::fs::write(
            workspace.path().join("source.rs"),
            "current worktree bytes are unrelated\n",
        )?;
        let patch = "--- a/source.rs\n+++ b/source.rs\n@@ -1 +1 @@\n-pub fn saved() { previous(); }\n+pub fn saved() { updated(); }\n";
        let checkpoint = SavedCheckpoint {
            session_id: "captured-session".into(),
            before: before_id,
            after: after_id,
        };
        let source = capture(data.path(), Some(&checkpoint), patch.to_owned());
        let source = source.file[0].source.as_ref().unwrap();
        assert_eq!(source.old().bytes(), before_text);
        assert_eq!(source.new_side().bytes(), after_text);
        let mut foreign = checkpoint.clone();
        foreign.session_id = "foreign-session".into();
        let rejected = capture(data.path(), Some(&foreign), patch.to_owned());
        assert!(
            rejected.file[0]
                .source
                .as_ref()
                .unwrap_err()
                .contains("another session")
        );
        let mut missing = checkpoint.clone();
        missing.after = "missing-checkpoint".into();
        let rejected = capture(data.path(), Some(&missing), patch.to_owned());
        assert!(
            rejected.file[0]
                .source
                .as_ref()
                .unwrap_err()
                .contains("unavailable")
        );
        let unavailable = capture(
            data.path(),
            Some(&checkpoint),
            patch.replace("source.rs", "uncaptured.rs"),
        );
        assert!(
            unavailable.file[0]
                .source
                .as_ref()
                .unwrap_err()
                .contains("captured source is unavailable")
        );
        let unavailable = capture(data.path(), None, patch.to_owned());
        assert!(
            unavailable.file[0]
                .source
                .as_ref()
                .unwrap_err()
                .contains("complete captured sources are unavailable")
        );
        let malformed = capture(
            data.path(),
            Some(&checkpoint),
            "invalid saved patch".to_owned(),
        );
        assert_eq!(malformed.text.as_str(), "invalid saved patch");
        assert!(malformed.file.is_empty() && malformed.diagnostic.is_some());
        Ok(())
    }

    fn record(id: &str, workspace: &Path, object_id: String) -> CheckpointRecord {
        CheckpointRecord {
            id: id.into(),
            session_id: "captured-session".into(),
            workspace: workspace.to_string_lossy().into_owned(),
            head: "UNBORN".into(),
            tree: None,
            retained: None,
            file: vec![CheckpointFile {
                directory_link: false,
                path: "source.rs".into(),
                object_id,
                mode: 0o100644,
            }],
            deleted: Vec::new(),
            checkout: BTreeMap::new(),
            excluded: BTreeSet::new(),
            created_at_ms: 0,
        }
    }
}
