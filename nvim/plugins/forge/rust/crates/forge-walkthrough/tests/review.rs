use std::{fs, sync::Arc};

use forge_buffer::{
    identity::{DocumentId, InputSequence, ViewId},
    input::DocumentInput,
    patch::BufferSnapshot,
};
use forge_git::{
    store::RepositoryStore,
    test_support::{init_repository, set_identity, stage_and_commit},
};
use forge_walkthrough::error::{Context, Result};
use forge_walkthrough::walkthrough::WalkthroughService;

/// Follow a rendered annotation back to the original file after the excerpt skips its first row.
#[tokio::test]
async fn annotated_source_keeps_file_coordinates_in_a_local_excerpt() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let root = directory.path();
    init_repository(root);
    set_identity(root);
    fs::create_dir(root.join("src"))?;
    fs::write(
        root.join("src/main.rs"),
        "one\r\ntwo\r\nthree\r\nfour\r\nnoon\r\nsix\r\n",
    )?;
    let commit = stage_and_commit(root, &["src/main.rs"], "Source for review");
    fs::write(root.join("src/main.rs"), "one\r\ntwo\r\nthree\r\nfour\r\nfive\r\nsix\r\n")?;
    use forge_walkthrough::walkthrough::schema::{
        Action, Annotation, Artifact, Change, Flow, Kind, SourceLine, Subtask, Task,
    };
    let mut change = Change::new(
        Action::Modify,
        Kind::Function,
        "calculate".into(),
        "Read the result".into(),
    );
    change.file = Some("./src/main.rs".into());
    change.line = Some(SourceLine::Text("5".into()));
    change.annotation = Some(Annotation {
        title: "Result".into(),
        comment: "Check the returned value".into(),
    });
    let artifact = Artifact {
        version: 12,
        root: "repo".into(),
        overview: "Inspect a change".into(),
        commit: commit.to_string(),
        flow: vec![Flow {
            text: "Read the source".into(),
            children: Vec::new(),
        }],
        tasks: vec![Task {
            title: "Verify".into(),
            justification: None,
            subtasks: vec![Subtask {
                title: "Read".into(),
                justification: None,
                changes: vec![change],
            }],
        }],
    };
    fs::write(
        root.join(".walkthrough.json"),
        serde_json::to_vec(&artifact)?,
    )?;
    let service = WalkthroughService::new(Arc::new(RepositoryStore::default()));
    let parent = DocumentId("walkthrough".into());
    let annotation = DocumentId("annotation".into());
    let view = ViewId("review".into());
    service.open(parent.clone(), root.to_owned(), false).await?;
    service.view(&parent, view.clone(), Default::default())?;
    let snapshot = service.snapshot(&parent)?;
    let input = open_target(&snapshot, &view, |_| true)?;
    let mut change = service
        .resolve_change(input.clone(), annotation.clone())
        .await?;
    assert_eq!(change.path.raw(), b"src/main.rs");
    assert_eq!(change.row, 4);
    let syntax = forge_syntax::syntax::SourceAnalysis::new(std::sync::Arc::new(forge_syntax::workers::AnalysisPool::new(forge_syntax::workers::PoolLimits { workers: 2, jobs: 2 })));
    let diff = forge_diff::engine::DiffEngine::new(std::sync::Arc::new(forge_diff::cache::AnalysisStore::new(Default::default())), syntax.clone(), syntax.pool(), 2);
    service
        .project_review(&input, &annotation, &mut change, &diff, &syntax)
        .await?;
    service.annotation_view(&parent, &annotation, view.clone(), Some(Default::default()))?;
    let excerpt = service.annotation_snapshot(&parent, &annotation)?;
    let input = open_target(&excerpt, &view, |line| line == "five")?;
    assert_eq!(service.annotation_source(&parent, input.clone())?, 4);

    let original_anchor = excerpt.block.iter()
        .find(|block| block.id == input.block)
        .and_then(|block| block.metadata.source_anchor.as_ref())
        .context("missing source anchor in initial excerpt")?;
    let request = DocumentInput {
        action: "toggle_context".to_owned(),
        sequence: InputSequence(2),
        ..input
    };
    service.review_input(&parent, request, &syntax).await?;
    let updated = service.annotation_snapshot(&parent, &annotation)?;
    let restored = open_target(&updated, &view, |line| line == "five")?;
    let restored_anchor = updated.block.iter()
        .find(|block| block.id == restored.block)
        .and_then(|block| block.metadata.source_anchor.as_ref())
        .context("missing source anchor after changing context")?;
    assert_eq!(restored_anchor.owner, original_anchor.owner);
    assert_eq!(restored_anchor.before, original_anchor.before);
    assert_eq!(restored_anchor.after, original_anchor.after);
    Ok(())
}

/// Select the first matching target at the position the view publishes.
fn open_target(
    snapshot: &BufferSnapshot,
    view: &ViewId,
    matches: impl Fn(&str) -> bool,
) -> Result<DocumentInput> {
    for block in &snapshot.block {
        for target in &block.metadata.target {
            let position = target.range.start;
            if matches(
                block
                    .text
                    .row(position.row)
                    .context("target outside rendered text")?,
            ) {
                return Ok(DocumentInput {
                    document: snapshot.document.clone(),
                    revision: snapshot.revision,
                    view: view.clone(),
                    sequence: InputSequence(1),
                    action: "open".into(),
                    block: block.id.clone(),
                    position,
                    target: Some(target.id.clone()),
                });
            }
        }
    }
    Err(forge_walkthrough::WalkthroughError::Rejected(format!(
        "missing target in {:?}",
        snapshot.document
    )))
}
