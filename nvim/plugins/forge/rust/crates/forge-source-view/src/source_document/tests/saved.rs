use {
  forge_buffer::{
    block::TextPosition,
    identity::{DocumentId, InputSequence, ViewId},
    input::DocumentInput,
    patch::BufferSnapshot,
  },
  forge_diff::{engine::DiffEngine, source::DocumentPair},
  forge_git::{
    store::RepositoryStore,
    test_support::{init_repository, stage_and_commit},
  },
  crate::{error::Result, source_document::SourceDocumentService},
  forge_syntax::{source::SourceVersion, syntax::SourceAnalysis},
  std::sync::Arc,
};

fn saved_documents() -> (SourceDocumentService, Arc<DiffEngine>, Arc<SourceAnalysis>) {
  let store = Arc::new(RepositoryStore::default());
  let syntax = forge_syntax::syntax::SourceAnalysis::new(std::sync::Arc::new(
    forge_syntax::workers::AnalysisPool::new(forge_syntax::workers::PoolLimits {
      workers: 2,
      jobs: 2,
    }),
  ));
  let diff = forge_diff::engine::DiffEngine::new(
    std::sync::Arc::new(forge_diff::cache::AnalysisStore::new(Default::default())),
    syntax.clone(),
    syntax.pool(),
  );
  let service = SourceDocumentService::new(store, diff.clone(), syntax.clone());
  (service, diff, syntax)
}

fn control(frame: &BufferSnapshot, sequence: u64, action: &str) -> DocumentInput {
  DocumentInput {
    document: frame.document.clone(),
    revision: frame.revision,
    view: ViewId("saved-control-view".into()),
    sequence: InputSequence(sequence),
    action: action.into(),
    block: frame.block[0].id.clone(),
    position: TextPosition { row: 0, column: 0 },
    target: None,
  }
}

#[tokio::test]
async fn commit_message_opens_the_selected_commit_and_rejects_symbolic_refs() -> Result<()> {
  use {
    crate::source_document::{SourceReply, SourceRequest},
    forge_git::test_support::{commit_index, set_identity},
  };

  let directory = tempfile::tempdir()?;
  let root = directory.path();
  init_repository(root);
  set_identity(root);
  let selected = commit_index(root, "Plant rosemary").to_string();
  commit_index(root, "Water seedlings");
  let (service, ..) = saved_documents();
  let request = |oid| SourceRequest::CommitMessage {
    document: DocumentId("garden-log".into()),
    workspace: root.to_owned(),
    oid,
  };
  assert!(service.source_document(request("HEAD".into())).await.is_err());
  let SourceReply::Open(opened) = service.source_document(request(selected.clone())).await?
  else {
    panic!("expected an open source document");
  };
  assert_eq!(opened.title, format!("Commit {selected}"));
  assert_eq!(opened.snapshot.block[0].text.row(0), Some("Plant rosemary"));
  Ok(())
}

#[tokio::test]
async fn before_after_explains_invisible_final_newline_edits() -> Result<()> {
  for (before, after, note) in [
    ("{}\n", "{}", "Final newline removed"),
    ("{}", "{}\r\n", "Final newline added"),
  ] {
    let directory = tempfile::tempdir()?;
    std::fs::write(directory.path().join("case.before.json"), before)?;
    std::fs::write(directory.path().join("case.after.json"), after)?;
    let (service, ..) = saved_documents();
    let opened = service
      .open_before_after(DocumentId("eof".into()), directory.path().to_owned(), false)
      .await?;
    assert!(
      opened
        .snapshot
        .block
        .iter()
        .flat_map(|block| block.text.wire_rows())
        .any(|row| row == note)
    );
    assert_eq!(
      opened
        .snapshot
        .block
        .iter()
        .flat_map(|block| block.text.wire_rows())
        .filter(|row| *row == "{}")
        .count(),
      1
    );
    assert!(
      !opened
        .snapshot
        .block
        .iter()
        .flat_map(|block| &block.metadata.visible_decoration)
        .any(|mark| mark.capture == "ForgeInlineRemovedText")
    );
  }
  Ok(())
}

#[tokio::test]
async fn before_after_strikes_only_the_replaced_value_and_recombines() -> Result<()> {
  let directory = tempfile::tempdir()?;
  std::fs::write(directory.path().join("case.before.txt"), "color = blue\n")?;
  std::fs::write(directory.path().join("case.after.txt"), "color = green\n")?;
  let (service, ..) = saved_documents();
  let id = DocumentId("inline-pair".into());
  let opened = service
    .open_before_after(id.clone(), directory.path().to_owned(), false)
    .await?;
  let frame = opened.snapshot;
  let row = frame
    .block
    .iter()
    .find(|block| block.text.wire_rows().contains(&"color = green".into()))
    .unwrap();
  let removed: Vec<_> = row
    .metadata
    .gutter
    .iter()
    .filter(|g| g.chunk[0].capture == "ForgeInlineRemovedText")
    .map(|g| (g.position.column, g.chunk[0].text.as_str()))
    .collect();
  assert_eq!(removed, [(8, "blue")]);
  let mut split = control(&frame, 1, "toggle_replacement");
  split.block = row.id.clone();
  service.demand(split).await?;
  let separate = service.snapshot_state(&id).await?.snapshot;
  let original = separate
    .block
    .iter()
    .find(|block| block.text.wire_rows().contains(&"color = blue".into()))
    .unwrap();
  let mut combine = control(&separate, 2, "toggle_replacement");
  combine.block = original.metadata.replacement_target.clone().unwrap();
  service.demand(combine).await?;
  assert_eq!(service.snapshot_state(&id).await?.snapshot.block, frame.block);
  Ok(())
}

#[tokio::test]
async fn before_after_discovers_and_opens_nested_pairs_independently() -> Result<()> {
  let directory = tempfile::tempdir()?;
  let root = directory.path();
  for name in ["a", "b", ".git"] {
    std::fs::create_dir(root.join(name))?;
  }
  for (path, text) in [
    ("a/case.before.txt", "old label\n"),
    ("a/case.after.txt", "new label\n"),
    ("b/case.before", "early arrival\n"),
    ("b/case.after", "late arrival\n"),
    ("b/orphan.before.txt", "unpaired\n"),
    (".git/ignored.before", "old metadata\n"),
    (".git/ignored.after", "new metadata\n"),
  ] {
    std::fs::write(root.join(path), text)?;
  }
  let (service, ..) = saved_documents();
  let id = DocumentId("before-after".into());
  let opened = service
    .open_before_after(id.clone(), root.to_path_buf(), true)
    .await?;
  assert!(opened.diff_view.unwrap().hide_rename_references);
  let headings = opened
    .snapshot
    .block
    .iter()
    .filter(|block| !block.metadata.section.is_empty())
    .collect::<Vec<_>>();
  assert_eq!(headings.len(), 2);
  assert!(
    headings[0]
      .text
      .wire_rows()
      .join("")
      .contains("a/case.before.txt")
  );
  assert!(
    headings[1]
      .text
      .wire_rows()
      .join("")
      .contains("b/case.after")
  );
  assert!(headings[0].metadata.section[0].open);
  assert!(!headings[1].metadata.section[0].open);
  let mut expand = control(&opened.snapshot, 1, "source_expand");
  expand.block = headings[1].id.clone();
  service.demand(expand).await?;
  let snapshot = service.snapshot_state(&id).await?.snapshot;
  assert!(
    snapshot
      .block
      .iter()
      .flat_map(|block| &block.metadata.source_lines)
      .any(|line| line.path == "b/case.after" && line.line == 1)
  );
  assert!(
    snapshot
      .block
      .iter()
      .flat_map(|block| block.text.wire_rows())
      .any(|line| line.contains("late arrival"))
  );
  Ok(())
}

#[tokio::test]
async fn saved_patch_preserves_exact_code_rows_for_navigation() -> Result<()> {
  use forge_diff::saved_source::SavedDiffSource;
  let (service, ..) = saved_documents();
  let source = SavedDiffSource {
    text: Arc::new(
      "--- a/old.txt\n+++ b/file.txt\n@@ -8,3 +7,3 @@\n-blue\n+\tgreen  \n }\n tail\n".into(),
    ),
    file: Vec::new(),
    diagnostic: None,
  };
  let snapshot = service
    .open_saved_diff(DocumentId("saved-jump".into()), "Patch".into(), source)
    .await?
    .snapshot;
  let block = snapshot
    .block
    .iter()
    .find(|block| !block.metadata.source_lines.is_empty())
    .expect("mapped patch");
  assert_eq!(block.text.row(4), Some("+\tgreen  "));
  forge_test_support::protocol::assert_matches_recording(
    "saved-diff-lines.json",
    &block.metadata.source_lines,
  );
  Ok(())
}

#[tokio::test]
async fn saved_gaps_reject_replayed_or_retired_requests() -> Result<()> {
  use {
    forge_diff::saved_source::{SavedDiffSource, SavedFileSource},
    forge_syntax::source::Representation,
  };
  let (service, ..) = saved_documents();
  let id = DocumentId("captured-gap".into());
  let middle = (1..=36).map(|i| format!("row {i}\n")).collect::<String>();
  let source = SavedDiffSource {
        text: Arc::new("diff --git a/file.txt b/file.txt\n--- a/file.txt\n+++ b/file.txt\n@@ -1 +1 @@\n-old\n+new\n@@ -38 +38 @@\n-end\n+last\n".into()),
        file: vec![SavedFileSource {
            old_path: Some("file.txt".into()), new_path: Some("file.txt".into()),
            source: Ok(DocumentPair::Both(
                SourceVersion::new(format!("old\n{middle}end\n").into_bytes(), Representation::Raw)?,
                SourceVersion::new(format!("new\n{middle}last\n").into_bytes(), Representation::Raw)?,
            )),
        }],
        diagnostic: None,
    };
  let initial = service
    .open_saved_diff(id.clone(), "Snapshot".into(), source)
    .await?
    .snapshot;
  let select = |frame: &BufferSnapshot, sequence, direction: &str, count| {
    let block = frame
      .block
      .iter()
      .find(|block| !block.metadata.gaps.is_empty())
      .expect("captured interval");
    let gap = &block.metadata.gaps[0];
    assert_eq!(gap.remaining, count);
    let mut request =
      control(frame, sequence, &format!("source_gap:{direction}:{count}:{}", gap.id));
    request.block = block.id.clone();
    request
  };
  let first = select(&initial, 1, "down", 36);
  assert!(service.demand(first.clone()).await?.patch.is_some());
  let next = service.snapshot_state(&id).await?.snapshot;
  assert!(next.block.iter().any(|block| {
    block.metadata.source_lines.iter().any(|line| {
      line.path == "file.txt" && line.line == 2 && block.text.row(line.row) == Some("row 1")
    })
  }));
  assert!(service.demand(first.clone()).await.is_err());
  assert!(service.demand(select(&next, 1, "up", 26)).await.is_err());
  let mut stale = first;
  stale.revision = next.revision;
  stale.sequence = InputSequence(2);
  assert!(service.demand(stale).await.is_err());
  assert_eq!(service.snapshot_state(&id).await?.snapshot.block, next.block);
  service.demand(select(&next, 3, "up", 26)).await?;
  let frame = service.snapshot_state(&id).await?.snapshot;
  let last = select(&frame, 4, "down", 16);
  assert!(service.close(&id));
  assert!(service.demand(last).await.is_err());
  Ok(())
}

#[tokio::test]
async fn historical_markdown_keeps_original_rows() -> Result<()> {
  let (service, ..) = saved_documents();
  let literal = "# Historical heading\n\n**bold** [label](relative.md)\n";
  let repository = tempfile::tempdir()?;
  init_repository(repository.path());
  std::fs::write(repository.path().join("README.md"), literal)?;
  stage_and_commit(repository.path(), &["README.md"], "Add README");
  let opened = service
    .open(
      DocumentId("historical-markdown".into()),
      repository.path().to_path_buf(),
      "HEAD".into(),
      b"README.md".to_vec(),
    )
    .await?;
  let block = &opened.snapshot.block[0];
  assert_eq!(block.text.wire_rows(), literal.lines().collect::<Vec<_>>());
  assert!(!block.metadata.visible_decoration.is_empty());
  assert!(block.metadata.conceal.is_empty());
  assert!(block.metadata.source_overlay.is_empty());
  Ok(())
}

#[tokio::test]
async fn saved_diff_controls_preserve_unclassified_patch_and_independent_options() -> Result<()> {
  use {forge_diff::DiffVisibility, forge_diff_view::view::DiffPresentation};
  let (service, diff, syntax) = saved_documents();
  let id = DocumentId("saved-control".into());
  let text = "--- a/source.rs\n+++ b/source.rs\n@@ -20 +20 @@\n-before();\n+after();\n";
  let opened = service.open_literal(id.clone(), "Saved diff".into(), text.as_bytes().to_vec(), "diff")?;
  assert_eq!(opened.diff_view.unwrap().presentation, DiffPresentation::Full);
  assert_eq!(opened.diff_view.unwrap().visibility, DiffVisibility::All);
  #[derive(serde::Serialize)]
  struct SavedControls {
    initial: super::super::SourceOpen,
    transition: Vec<ControlChange>,
  }
  #[derive(serde::Serialize)]
  struct ControlChange {
    action: &'static str,
    reply: super::super::SourceDocumentUpdate,
    expected: BufferSnapshot,
  }
  let mut transition: Vec<ControlChange> = Vec::new();
  use {
    DiffPresentation::{Full, Semantic},
    DiffVisibility::{All, Public},
  };
  for (sequence, (action, presentation, visibility)) in [
    ("toggle_presentation", Semantic, All),
    ("toggle_visibility", Semantic, Public),
    ("toggle_presentation", Full, Public),
    ("toggle_visibility", Full, All),
  ]
  .into_iter()
  .enumerate()
  {
    let update = service
      .demand(control(
        transition
          .last()
          .map_or(&opened.snapshot, |previous| &previous.expected),
        sequence as u64 + 1,
        action,
      ))
      .await?;
    if let Some(patch) = &update.patch {
      patch.validate()?;
    }
    let frame = service.snapshot_state(&id).await?.snapshot;
    let raw = frame
      .block
      .iter()
      .filter(|block| block.id.0 != "source:diff:fallback")
      .flat_map(|block| block.text.wire_rows())
      .collect::<Vec<_>>()
      .join("\n")
      + "\n";
    assert_eq!(raw, text);
    assert_eq!(
      frame
        .block
        .iter()
        .any(|block| block.id.0 == "source:diff:fallback"),
      presentation != Full || visibility != All
    );
    let recovered = service.snapshot_state(&id).await?;
    assert_eq!(recovered.snapshot, frame);
    assert_eq!(recovered.diff_view, update.diff_view);
    assert_eq!(recovered.more, update.more);
    let options = update.diff_view.unwrap();
    assert_eq!(options.presentation, presentation);
    assert_eq!(options.visibility, visibility);
    transition.push(ControlChange {
      action,
      reply: update,
      expected: frame,
    });
  }
  assert_eq!(syntax.usage().active_jobs, 0);
  assert_eq!(diff.usage().pool.admitted_jobs, 0);
  forge_test_support::protocol::assert_matches_recording(
    "saved-diff-controls.json",
    &SavedControls {
      initial: opened,
      transition,
    },
  );
  Ok(())
}

#[tokio::test]
async fn saved_patch_fallback_retains_raw_rows_and_its_diagnostic() -> Result<()> {
  use forge_diff::saved_source::SavedDiffSource;
  let (service, ..) = saved_documents();
  let id = DocumentId("parcel-comparison".into());
  let raw = "--- a/parcel.txt\n+++ b/parcel.txt\n@@ -1,3 +1,3 @@\n-sent\n+received\n";
  let opened = service.open_saved_diff(id.clone(), "Parcel".into(), SavedDiffSource {
    text: Arc::new(raw.into()),
    file: Vec::new(),
    diagnostic: None,
  }).await?;
  assert!(service.open_text(id.clone(), "Replacement".into(), b"other parcel".to_vec()).is_err());
  assert_eq!(service.snapshot_state(&id).await?.snapshot, opened.snapshot);
  let update = service.demand(control(&opened.snapshot, 1, "toggle_presentation")).await?;
  assert!(update.diff_view.is_some());
  let current = service.snapshot_state(&id).await?.snapshot;
  let mut rows = current.block.iter().flat_map(|block| block.text.wire_rows());
  assert_eq!(rows.next(), Some("Unclassified source changes: truncated saved patch hunk"));
  assert_eq!(rows.collect::<Vec<_>>(), raw.lines().collect::<Vec<_>>());
  Ok(())
}

#[tokio::test]
async fn close_during_saved_open_cancels_publication() -> Result<()> {
  use forge_diff::saved_source::SavedDiffSource;
  let (service, ..) = saved_documents();
  let id = DocumentId("basket-comparison".into());
  let source = SavedDiffSource {
    text: Arc::new("--- a/basket.txt\n+++ b/basket.txt\n@@ -1 +1 @@\n-pear\n+plum\n".into()),
    file: Vec::new(),
    diagnostic: None,
  };
  let opening = service.open_saved_diff(id.clone(), "Basket".into(), source);
  tokio::pin!(opening);
  // Poll admission before the spawned preparation task can run.
  tokio::select! {
    biased;
    _ = &mut opening => panic!("saved source published before preparation"),
    () = std::future::ready(()) => assert!(service.close(&id)),
  }
  let diagnostic = opening.await.unwrap_err();
  assert!(diagnostic.to_string().contains("document closed before adoption"));
  assert!(service.snapshot_state(&id).await.is_err());
  service.open_text(id, "Basket label".into(), b"New basket".to_vec())?;
  Ok(())
}

#[tokio::test]
async fn empty_diff_can_change_visibility_without_starting_analysis() -> Result<()> {
  use forge_diff::DiffVisibility;
  let (service, diff, syntax) = saved_documents();
  let empty =
    service.open_literal(DocumentId("empty-control".into()), "Empty diff".into(), Vec::new(), "diff")?;
  assert_eq!(empty.snapshot.block[0].text.row(0), Some("No changed files"));
  let empty_control = service
    .demand(control(&empty.snapshot, 1, "toggle_visibility"))
    .await?;
  assert_eq!(empty_control.diff_view.unwrap().visibility, DiffVisibility::Public);
  assert_eq!(syntax.usage().active_jobs, 0);
  assert_eq!(diff.usage().pool.admitted_jobs, 0);
  Ok(())
}

#[tokio::test]
async fn plain_text_rejects_diff_controls_without_mutating_the_snapshot() -> Result<()> {
  let (service, diff, syntax) = saved_documents();
  let plain = service.open_text(
    DocumentId("plain-control".into()),
    "plain".into(),
    b"retained text".to_vec(),
  )?;
  assert!(
    service
      .demand(control(&plain.snapshot, 1, "toggle_presentation"))
      .await
      .is_err()
  );
  assert_eq!(service.snapshot_state(&plain.snapshot.document).await?.snapshot, plain.snapshot);
  assert_eq!(syntax.usage().active_jobs, 0);
  assert_eq!(diff.usage().pool.admitted_jobs, 0);
  Ok(())
}
