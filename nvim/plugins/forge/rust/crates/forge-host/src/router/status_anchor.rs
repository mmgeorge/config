//! Only coordinates and immutable Git object IDs cross the editor boundary.
use std::path::PathBuf;

use forge_buffer::identity::DocumentId;
use forge_harness::history::objects;
use forge_status::StatusService;
use forge_status::{DiscussionPlacement, DiscussionSource};
use forge_syntax::source::SourceSide as Side;
use serde::{Deserialize, Serialize};

use crate::error::{HostError, Result, ensure};

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub(super) struct Source {
    data_root: PathBuf,
    document: DocumentId,
    base: String,
    checkout: Option<String>,
    file: u64,
    generation: u64,
    side: Side,
}

#[derive(Serialize)]
pub(super) struct Snapshot {
    blob: String,
    side: Side,
}

impl Source {
    pub(super) async fn capture(self, status: &StatusService) -> Result<Snapshot> {
        let (workspace, source) = self.version(status).await?;
        tokio::task::spawn_blocking(move || {
            let objects = objects::open(&self.data_root)
                .map_err(|error| HostError::Rejected(error.to_string()))?;
            let blob = objects
                .put_status_blob(&workspace, source.version.bytes())
                .map_err(|error| HostError::Rejected(error.to_string()))?;
            Ok(Snapshot {
                blob,
                side: source.side,
            })
        })
        .await?
    }

    pub(super) async fn translate(
        self,
        status: &StatusService,
        blob: String,
        ranges: Vec<[u64; 2]>,
    ) -> Result<DiscussionPlacement> {
        let (_, source) = self.version(status).await?;
        tokio::task::spawn_blocking(move || {
            let objects = objects::open(&self.data_root)
                .map_err(|error| HostError::Rejected(error.to_string()))?;
            let original = objects
                .read_status_blob(&blob)
                .map_err(|error| HostError::Rejected(error.to_string()))?;
            Ok(source.translate(&original, ranges)?)
        })
        .await?
    }

    async fn version(&self, status: &StatusService) -> Result<(PathBuf, DiscussionSource)> {
        ensure!(
            self.data_root.is_absolute(),
            "Harness data root must be absolute"
        );
        Ok(status
            .discussion_source(
                &self.document,
                &self.base,
                self.checkout.as_deref(),
                self.file,
                self.generation,
                self.side,
            )
            .await?)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use forge_buffer::identity::{InputSequence, ViewId};
    use forge_git::test_support::{
        init_repository, reset_index_to_head, set_identity, stage, stage_and_commit,
    };
    use forge_status::{StatusInput, StatusLocation, StatusSection};

    async fn loaded_file(
        status: &StatusService,
        root: &std::path::Path,
        document: &DocumentId,
        section: StatusSection,
    ) -> (String, forge_status::protocol::StatusFile) {
        let (view, _) = status
            .open_with_view(document.clone(), root.to_owned(), Default::default())
            .await
            .unwrap();
        let file = view
            .file
            .into_iter()
            .find(|file| file.section == section)
            .unwrap();
        status
            .demand(StatusInput {
                document: document.clone(),
                revision: view.revision,
                view: ViewId("window".into()),
                sequence: InputSequence(1),
                action: "demand".into(),
                location: StatusLocation::File { id: file.id },
            })
            .await
            .unwrap();
        (view.head.object.unwrap(), file)
    }

    #[tokio::test]
    async fn status_snapshot_tracks_one_opening_through_stage_unstage_and_revert() {
        let data = tempfile::tempdir().unwrap();
        let workspace = tempfile::tempdir().unwrap();
        let root = workspace.path();
        init_repository(root);
        set_identity(root);
        let path = root.join("sample.txt");
        std::fs::write(&path, "committed\n").unwrap();
        stage_and_commit(root, &["sample.txt"], "initial");
        let original = "one\ntwo\nthree\n";
        let edited = "above\none\ntwo\ninside\nthree\n";
        let runtime = crate::services::Services::new().unwrap();
        let status = &runtime.status;
        let mut opening = None;
        for (name, content, section, expected) in [
            ("opening", original, StatusSection::Unstaged, [2, 3]),
            ("stage", edited, StatusSection::Staged, [3, 5]),
            ("unstage", edited, StatusSection::Unstaged, [3, 5]),
            ("delete", "one\n", StatusSection::Unstaged, [1, 1]),
            ("revert", original, StatusSection::Unstaged, [2, 3]),
        ] {
            std::fs::write(&path, content).unwrap();
            if section == StatusSection::Staged {
                stage(root, &["sample.txt"]);
            } else if name == "unstage" {
                reset_index_to_head(root);
            }
            let document = DocumentId(name.into());
            let (base, file) = loaded_file(status, root, &document, section).await;
            let source = Source {
                checkout: None,
                data_root: data.path().to_owned(),
                document: document.clone(),
                base,
                file: file.id,
                generation: file.generation,
                side: Side::New,
            };
            if let Some(blob) = &opening {
                let placement = source
                    .translate(status, String::clone(blob), vec![[2, 3]])
                    .await
                    .unwrap();
                assert_eq!(placement.ranges, vec![Some(expected)], "{name}");
                assert_eq!(placement.unchanged, content == original, "{name}");
            } else {
                opening = Some(source.capture(status).await.unwrap().blob);
            }
            status.close(&document);
        }
        runtime.shutdown().await.unwrap();
    }

    #[tokio::test]
    async fn status_snapshot_uses_the_displayed_side_and_maps_after_reopening() {
        let data = tempfile::tempdir().unwrap();
        let workspace = tempfile::tempdir().unwrap();
        let root = workspace.path();
        init_repository(root);
        set_identity(root);
        let path = root.join("sample.txt");
        std::fs::write(&path, "old\n").unwrap();
        stage_and_commit(root, &["sample.txt"], "initial");
        std::fs::write(&path, "reviewed\n").unwrap();
        stage(root, &["sample.txt"]);
        std::fs::write(&path, "above\nreviewed\nbelow\n").unwrap();
        let runtime = crate::services::Services::new().unwrap();
        let status = &runtime.status;
        let mut blob = String::new();
        for (name, section) in [
            ("index", StatusSection::Staged),
            ("working", StatusSection::Unstaged),
        ] {
            let document = DocumentId(name.into());
            let (base, file) = loaded_file(status, root, &document, section).await;
            let source = |side| Source {
                checkout: None,
                data_root: data.path().to_owned(),
                document: document.clone(),
                base: base.clone(),
                file: file.id,
                generation: file.generation,
                side,
            };
            if section == StatusSection::Staged {
                let snapshot = source(Side::New).capture(status).await.unwrap();
                forge_test_support::protocol::assert_matches_recording_with_commits(
                    "status-discussion-snapshot.json",
                    &snapshot,
                    &[(&snapshot.blob, 'a')],
                );
                blob = snapshot.blob;
            } else {
                std::fs::write(&path, "later worktree contents\n").unwrap();
                assert_eq!(source(Side::Old).capture(status).await.unwrap().blob, blob);
                let same = source(Side::Old)
                    .translate(status, blob.clone(), vec![[1, 1], [2, 2]])
                    .await
                    .unwrap();
                assert!(same.unchanged);
                assert_eq!(same.ranges, vec![Some([1, 1]), None]);
                let current = source(Side::New).capture(status).await.unwrap();
                assert_ne!(current.blob, blob);
                let result = source(Side::New)
                    .translate(status, blob.clone(), vec![[1, 1]])
                    .await
                    .unwrap();
                assert_eq!(result.ranges, vec![Some([2, 2])]);
                assert!(!result.unchanged);
                forge_test_support::protocol::assert_matches_recording(
                    "status-discussion-placement.json",
                    &result,
                );
                let mut stale = source(Side::New);
                stale.generation += 1;
                assert!(stale.capture(status).await.is_err());
            }
            status.close(&document);
        }
        runtime.shutdown().await.unwrap();
    }
}
