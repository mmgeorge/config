use std::{fs, sync::Arc};

use anyhow::{Context, Result};
use forge_buffer::{
    identity::{DocumentId, InputSequence, ViewId},
    input::DocumentInput,
    patch::BufferSnapshot,
};
use forge_diff::{cache::CacheLimits, engine::DiffEngine};
use forge_git::{
    store::RepositoryStore,
    test_support::{init_repository, set_identity, stage_and_commit},
};
use forge_syntax::syntax::SourceAnalysis;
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
        "one\r\ntwo\r\nthree\r\nfour\r\nfive\r\nsix\r\n",
    )?;
    let commit = stage_and_commit(root, &["src/main.rs"], "Source for review");
    let artifact = serde_json::json!({
        "version":12, "root":"repo", "overview":"Inspect a change", "commit":commit.to_string(),
        "flow":[{"text":"Read the source"}],
        "tasks":[{"title":"Verify", "subtasks":[{"title":"Read", "changes":[{
            "action":"Modify","kind":"Function","target":"calculate","note":"Read the result",
            "file":"./src/main.rs","line":"5",
            "annotation":{"title":"Result","comment":"Check the returned value"}
        }]}]}]
    });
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
    let diff = DiffEngine::new(CacheLimits::default(), 2);
    let syntax = SourceAnalysis::new(diff.analysis_pool());
    service
        .project_review(&input, &annotation, &mut change, &diff, &syntax)
        .await?;
    service.annotation_view(&parent, &annotation, view.clone(), Some(Default::default()))?;
    let excerpt = service.annotation_snapshot(&parent, &annotation)?;
    let input = open_target(&excerpt, &view, |line| line == "five")?;
    assert_eq!(service.annotation_source(&parent, input)?, 4);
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
    anyhow::bail!("missing target in {:?}", snapshot.document)
}
