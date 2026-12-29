//! Store and map captured Status sources using leased history objects.
use {
  crate::error::{HostError, Result},
  forge_harness::history::objects,
  forge_status::{DiscussionPlacement, DiscussionSource, rpc::DiscussionSnapshot},
  std::path::PathBuf,
};

/// Capture the exact bytes that Status displayed.
pub(super) async fn capture(
  data_root: PathBuf,
  workspace: PathBuf,
  source: DiscussionSource,
) -> Result<DiscussionSnapshot> {
  tokio::task::spawn_blocking(move || {
    let objects = objects::open(&data_root).map_err(|error| HostError::Rejected(error.to_string()))?;
    let blob = objects
      .put_status_blob(&workspace, source.version.bytes())
      .map_err(|error| HostError::Rejected(error.to_string()))?;
    Ok(DiscussionSnapshot { blob, side: source.side })
  })
  .await?
}

/// Map stored ranges from the original blob to the displayed source.
pub(super) async fn translate(
  data_root: PathBuf,
  source: DiscussionSource,
  blob: String,
  ranges: Vec<[u64; 2]>,
) -> Result<DiscussionPlacement> {
  tokio::task::spawn_blocking(move || {
    let objects = objects::open(&data_root).map_err(|error| HostError::Rejected(error.to_string()))?;
    let original = objects
      .read_status_blob(&blob)
      .map_err(|error| HostError::Rejected(error.to_string()))?;
    Ok(source.translate(&original, ranges)?)
  })
  .await?
}

#[cfg(test)]
mod tests {
  use {
    super::*,
    crate::services::status_requests::{StatusDocumentReply, document},
    forge_buffer::identity::{DocumentId, InputSequence, ViewId},
    forge_git::test_support::{
      init_repository, reset_index_to_head, set_identity, stage, stage_and_commit,
    },
    forge_protocol::{RequestContext, outbound},
    forge_status::{
      StatusInput, StatusLocation, StatusSection, StatusService,
      rpc::{StatusDocumentReply as Reply, StatusRequest},
    },
    forge_syntax::source::SourceSide as Side,
    serde_json::{Value, json},
  };

  async fn status_request(
    status: &StatusService,
    request: StatusRequest,
  ) -> Result<StatusDocumentReply> {
    let (sink, _receiver) = outbound::channel();
    document(status, request, &RequestContext::new(1, None, sink)).await
  }

  async fn capture_source(status: &StatusService, source: Value) -> Result<DiscussionSnapshot> {
    let request = serde_json::from_value(json!({ "operation": "capture_discussion", "source": source }))?;
    match status_request(status, request).await? {
      StatusDocumentReply::Discussion(snapshot) => Ok(snapshot),
      _ => panic!("expected captured discussion source"),
    }
  }

  async fn translate_source(
    status: &StatusService,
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
    match status_request(status, request).await? {
      StatusDocumentReply::Placement(placement) => Ok(placement),
      _ => panic!("expected translated discussion placement"),
    }
  }

  async fn loaded_file(
    status: &StatusService,
    root: &std::path::Path,
    document: &DocumentId,
    section: StatusSection,
  ) -> (String, forge_status::protocol::StatusFile) {
    status_request(status, StatusRequest::Open {
      document: document.clone(),
      workspace: root.to_owned(),
      diff_view: Default::default(),
    }).await.unwrap();
    let StatusDocumentReply::Status(Reply::Snapshot(view)) =
      status_request(status, StatusRequest::Snapshot { document: document.clone() }).await.unwrap()
    else {
      panic!("expected Status snapshot");
    };
    let file = view
      .file
      .into_iter()
      .find(|file| file.section == section)
      .unwrap();
    status_request(status, StatusRequest::Demand { input: StatusInput {
        document: document.clone(),
        revision: view.revision,
        view: ViewId("window".into()),
        sequence: InputSequence(1),
        action: "demand".into(),
        location: StatusLocation::File { id: file.id },
      }})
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
    let runtime = crate::services::Services::new(Default::default()).unwrap();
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
      }
      else if name == "unstage" {
        reset_index_to_head(root);
      }
      let document = DocumentId(name.into());
      let (base, file) = loaded_file(status, root, &document, section).await;
      let source = json!({
        "data_root": data.path(),
        "document": document,
        "base": base,
        "file": file.id,
        "generation": file.generation,
        "side": Side::New,
      });
      if let Some(blob) = &opening {
        let placement = translate_source(status, source, String::clone(blob), vec![[2, 3]])
          .await
          .unwrap();
        assert_eq!(placement.ranges, vec![Some(expected)], "{name}");
        assert_eq!(placement.unchanged, content == original, "{name}");
      }
      else {
        opening = Some(capture_source(status, source).await.unwrap().blob);
      }
      status_request(status, StatusRequest::Close { document }).await.unwrap();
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
    let runtime = crate::services::Services::new(Default::default()).unwrap();
    let status = &runtime.status;
    let mut blob = String::new();
    for (name, section) in [
      ("index", StatusSection::Staged),
      ("working", StatusSection::Unstaged),
    ] {
      let document = DocumentId(name.into());
      let (base, file) = loaded_file(status, root, &document, section).await;
      let source = |side| json!({
        "data_root": data.path(),
        "document": document,
        "base": base,
        "file": file.id,
        "generation": file.generation,
        "side": side,
      });
      if section == StatusSection::Staged {
        let snapshot = capture_source(status, source(Side::New)).await.unwrap();
        forge_test_support::protocol::assert_matches_recording_with_commits(
          "status-discussion-snapshot.json",
          &snapshot,
          &[(&snapshot.blob, 'a')],
        );
        blob = snapshot.blob;
      }
      else {
        std::fs::write(&path, "later worktree contents\n").unwrap();
        assert_eq!(capture_source(status, source(Side::Old)).await.unwrap().blob, blob);
        let same = translate_source(status, source(Side::Old), blob.clone(), vec![[1, 1], [2, 2]])
          .await
          .unwrap();
        assert!(same.unchanged);
        assert_eq!(same.ranges, vec![Some([1, 1]), None]);
        let current = capture_source(status, source(Side::New)).await.unwrap();
        assert_ne!(current.blob, blob);
        let result = translate_source(status, source(Side::New), blob.clone(), vec![[1, 1]])
          .await
          .unwrap();
        assert_eq!(result.ranges, vec![Some([2, 2])]);
        assert!(!result.unchanged);
        forge_test_support::protocol::assert_matches_recording(
          "status-discussion-placement.json",
          &result,
        );
        let mut stale = source(Side::New);
        stale["generation"] = json!(file.generation + 1);
        assert!(capture_source(status, stale).await.is_err());
      }
      status_request(status, StatusRequest::Close { document }).await.unwrap();
    }
    runtime.shutdown().await.unwrap();
  }
}
