//! Only coordinates and immutable Git object IDs cross the editor boundary.
use std::path::PathBuf;

use forge_buffer::identity::DocumentId;
use forge_diff::line_mapping::LineMapping;
use forge_git_status::StatusService;
use forge_harness::storage::objects;
use forge_syntax::source::SourceVersion;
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

#[derive(Clone, Copy, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
enum Side {
    Old,
    New,
}

#[derive(Serialize)]
pub(super) struct Snapshot {
    blob: String,
    side: Side,
}

#[derive(Serialize)]
pub(super) struct Placement {
    side: Side,
    unchanged: bool,
    ranges: Vec<Option<[u64; 2]>>,
}

impl Source {
    pub(super) async fn capture(self, status: &StatusService) -> Result<Snapshot> {
        let (workspace, side, version) = self.version(status).await?;
        tokio::task::spawn_blocking(move || {
            let objects = objects::open(&self.data_root)
                .map_err(|error| HostError::Rejected(error.to_string()))?;
            let blob = objects
                .put_status_blob(&workspace, version.bytes())
                .map_err(|error| HostError::Rejected(error.to_string()))?;
            Ok(Snapshot { blob, side })
        })
        .await?
    }

    pub(super) async fn translate(
        self,
        status: &StatusService,
        blob: String,
        ranges: Vec<[u64; 2]>,
    ) -> Result<Placement> {
        let (_, side, version) = self.version(status).await?;
        tokio::task::spawn_blocking(move || {
            let objects = objects::open(&self.data_root)
                .map_err(|error| HostError::Rejected(error.to_string()))?;
            let original = objects
                .read_status_blob(&blob)
                .map_err(|error| HostError::Rejected(error.to_string()))?;
            if original == version.bytes() {
                let lines = version.newline().line_count as u64;
                return Ok(Placement {
                    side,
                    unchanged: true,
                    ranges: ranges
                        .into_iter()
                        .map(|[first, last]| {
                            (first > 0 && first <= last && last <= lines).then_some([first, last])
                        })
                        .collect(),
                });
            }
            let text = std::str::from_utf8(&original)
                .map_err(|error| HostError::Rejected(error.to_string()))?;
            let mapping = LineMapping::new(text, version.text());
            Ok(Placement {
                side,
                unchanged: false,
                ranges: ranges
                    .into_iter()
                    .map(|range| mapping.translate(range))
                    .collect(),
            })
        })
        .await?
    }

    async fn version(&self, status: &StatusService) -> Result<(PathBuf, Side, SourceVersion)> {
        ensure!(
            self.data_root.is_absolute(),
            "Harness data root must be absolute"
        );
        let (workspace, pair) = status
            .discussion_source(
                &self.document,
                &self.base,
                self.checkout.as_deref(),
                self.file,
                self.generation,
            )
            .await?;
        let (side, version) = match self.side {
            Side::Old if !pair.old().bytes().is_empty() => (Side::Old, pair.old().clone()),
            Side::New if !pair.new_side().bytes().is_empty() => (Side::New, pair.new_side().clone()),
            Side::Old => (Side::New, pair.new_side().clone()),
            Side::New => (Side::Old, pair.old().clone()),
        };
        Ok((workspace, side, version))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use forge_buffer::identity::{InputSequence, ViewId};
    use forge_git::test_support::{
        init_repository, reset_index_to_head, set_identity, stage, stage_and_commit,
    };
    use forge_git_status::{StatusInput, StatusLocation, StatusSection};

    async fn loaded_file(
        status: &StatusService,
        root: &std::path::Path,
        document: &DocumentId,
        section: StatusSection,
    ) -> (String, forge_git_status::protocol::StatusFile) {
        let view = status
            .open(document.clone(), root.to_owned())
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
        let runtime = crate::runtime::ForgeRuntime::new().unwrap();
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
        let runtime = crate::runtime::ForgeRuntime::new().unwrap();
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
