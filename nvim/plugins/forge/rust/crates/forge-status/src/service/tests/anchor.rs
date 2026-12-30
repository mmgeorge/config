use {
  super::{OpenStatus, captured, file, status_service},
  crate::{
    StatusLocation, StatusSection, StatusService,
    error::Result,
    protocol::StatusFile,
    rpc::{DiscussionReply, DiscussionSnapshot},
    service::DiscussionPlacement,
  },
  forge_buffer::identity::DocumentId,
  forge_git::test_support::{init_repository, reset_index_to_head, set_identity, stage, stage_and_commit},
  forge_syntax::source::SourceSide,
  serde_json::{Value, json},
  std::path::Path,
};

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
  let (service, _) = status_service(None);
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
    }
    else if name == "unstage" {
      reset_index_to_head(root);
    }
    let document = DocumentId(name.into());
    let (base, file) = loaded_file(&service, root, &document, section).await;
    let source = json!({
      "data_root": data.path(),
      "document": document,
      "base": base,
      "file": file.id,
      "generation": file.generation,
      "side": SourceSide::New,
    });
    if let Some(blob) = &opening {
      let placement = translate_source(&service, source, String::clone(blob), vec![[2, 3]])
        .await
        .unwrap();
      assert_eq!(placement.ranges, vec![Some(expected)], "{name}");
      assert_eq!(placement.unchanged, content == original, "{name}");
    }
    else {
      opening = Some(capture_source(&service, source).await.unwrap().blob);
    }
    assert!(service.close_collected(&document).await);
  }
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
  let (service, _) = status_service(None);
  let mut blob = String::new();
  for (name, section) in [
    ("index", StatusSection::Staged),
    ("working", StatusSection::Unstaged),
  ] {
    let document = DocumentId(name.into());
    let (base, file) = loaded_file(&service, root, &document, section).await;
    let source = |side| json!({
      "data_root": data.path(),
      "document": document,
      "base": base,
      "file": file.id,
      "generation": file.generation,
      "side": side,
    });
    if section == StatusSection::Staged {
      let snapshot = capture_source(&service, source(SourceSide::New)).await.unwrap();
      forge_test_support::protocol::assert_matches_recording_with_commits(
        "status-discussion-snapshot.json",
        &snapshot,
        &[(&snapshot.blob, 'a')],
      );
      blob = snapshot.blob;
    }
    else {
      std::fs::write(&path, "later worktree contents\n").unwrap();
      assert_eq!(capture_source(&service, source(SourceSide::Old)).await.unwrap().blob, blob);
      let same = translate_source(&service, source(SourceSide::Old), blob.clone(), vec![[1, 1], [2, 2]])
        .await
        .unwrap();
      assert!(same.unchanged);
      assert_eq!(same.ranges, vec![Some([1, 1]), None]);
      let current = capture_source(&service, source(SourceSide::New)).await.unwrap();
      assert_ne!(current.blob, blob);
      let result = translate_source(&service, source(SourceSide::New), blob.clone(), vec![[1, 1]])
        .await
        .unwrap();
      assert_eq!(result.ranges, vec![Some([2, 2])]);
      assert!(!result.unchanged);
      forge_test_support::protocol::assert_matches_recording(
        "status-discussion-placement.json",
        &result,
      );
      let mut stale = source(SourceSide::New);
      stale["generation"] = json!(file.generation + 1);
      assert!(capture_source(&service, stale).await.is_err());
    }
    assert!(service.close_collected(&document).await);
  }
}

async fn loaded_file(
  service: &StatusService,
  root: &Path,
  document: &DocumentId,
  section: StatusSection,
) -> (String, StatusFile) {
  service.open(document.clone(), root.to_owned()).await.unwrap();
  let snapshot = service.snapshot(document).await.unwrap();
  let selected = file(&snapshot, "sample.txt", Some(section));
  service
    .demand(captured(&snapshot, StatusLocation::File { id: selected.id }, 1, "demand"))
    .await
    .unwrap();
  (snapshot.head.object.clone().unwrap(), selected.clone())
}

async fn capture_source(service: &StatusService, source: Value) -> Result<DiscussionSnapshot> {
  let request = serde_json::from_value(json!({
    "operation": "capture_discussion",
    "source": source,
  }))?;
  let DiscussionReply::Discussion(snapshot) = service.discussion(request).await?
  else {
    panic!("expected captured discussion source");
  };
  Ok(snapshot)
}

async fn translate_source(
  service: &StatusService,
  source: Value,
  blob: String,
  ranges: Vec<[u64; 2]>,
) -> Result<DiscussionPlacement> {
  let request = serde_json::from_value(json!({
    "operation": "map_discussion",
    "source": source,
    "blob": blob,
    "ranges": ranges,
  }))?;
  let DiscussionReply::Placement(placement) = service.discussion(request).await?
  else {
    panic!("expected translated discussion placement");
  };
  Ok(placement)
}
