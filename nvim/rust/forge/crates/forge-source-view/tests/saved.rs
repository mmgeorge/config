use anyhow::Result;
use forge_buffer::block::TextPosition;
use forge_buffer::{
    identity::{DocumentId, InputSequence, ViewId},
    input::DocumentInput,
};
use forge_diff::{cache::CacheLimits, engine::DiffEngine};
use forge_git::{RepositoryPath, store::RepositoryStore};
use forge_source_view::source_document::SourceDocumentService;
use forge_syntax::{source::SourceVersion, syntax::SourceAnalysis};
use std::sync::Arc;

#[tokio::test]
async fn historical_markdown_keeps_original_rows() -> Result<()> {
    let store = Arc::new(RepositoryStore::default());
    let diff = DiffEngine::new(CacheLimits::default(), 2);
    let syntax = SourceAnalysis::new(diff.analysis_pool());
    let service = SourceDocumentService::new(store, diff, syntax);
    let literal = "# Historical heading\n\n**bold** [label](relative.md)\n";
    let source = SourceVersion::new(
        literal.as_bytes().to_vec(),
        forge_syntax::source::Representation::Raw,
    )?;
    let opened = service
        .open_version(
            DocumentId("historical-markdown".into()),
            RepositoryPath::new(b"README.md".to_vec())?,
            source,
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
    use forge_diff::visibility::DiffVisibility;
    use forge_diff_view::view::DiffPresentation;
    let store = Arc::new(RepositoryStore::default());
    let diff = DiffEngine::new(CacheLimits::default(), 2);
    let syntax = SourceAnalysis::new(diff.analysis_pool());
    let service = SourceDocumentService::new(store, diff.clone(), syntax.clone());
    let id = DocumentId("saved-control".into());
    let text = "--- a/source.rs\n+++ b/source.rs\n@@ -20 +20 @@\n-before();\n+after();\n";
    let opened =
        service.open_diff_text(id.clone(), "Saved diff".into(), text.as_bytes().to_vec())?;
    assert_eq!(
        opened.diff_view.unwrap().presentation,
        DiffPresentation::Full
    );
    assert_eq!(opened.diff_view.unwrap().visibility, DiffVisibility::All);
    let initial = serde_json::to_value(&opened)?;
    let mut frame = opened.snapshot;
    let mut transition = Vec::new();
    for (sequence, action) in [
        "toggle_presentation",
        "toggle_visibility",
        "toggle_presentation",
        "toggle_visibility",
    ]
    .into_iter()
    .enumerate()
    {
        let delivery = service
            .demand(DocumentInput {
                document: id.clone(),
                revision: frame.revision,
                view: ViewId("saved-control-view".into()),
                sequence: InputSequence(sequence as u64 + 1),
                action: action.into(),
                block: frame.block[0].id.clone(),
                position: TextPosition { row: 0, column: 0 },
                target: None,
            })
            .await?;
        if let Some(patch) = &delivery.patch {
            patch.validate()?;
        }
        frame = service.snapshot(&id).await?;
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
            sequence != 3
        );
        let recovered = service.snapshot_state(&id).await?;
        assert_eq!(recovered.snapshot, frame);
        assert_eq!(recovered.diff_view, delivery.diff_view);
        assert_eq!(recovered.more, delivery.more);
        let options = delivery.diff_view.unwrap();
        assert_eq!(
            options.presentation,
            if sequence < 2 {
                DiffPresentation::Semantic
            } else {
                DiffPresentation::Full
            }
        );
        assert_eq!(
            options.visibility,
            if sequence == 1 || sequence == 2 {
                DiffVisibility::Public
            } else {
                DiffVisibility::All
            }
        );
        transition.push(serde_json::json!({"action":action,"delivery":delivery,"expected":frame}));
    }
    let empty = service.open_diff_text(
        DocumentId("empty-control".into()),
        "Empty diff".into(),
        Vec::new(),
    )?;
    assert_eq!(
        empty.snapshot.block[0].text.row(0),
        Some("No changed files")
    );
    let empty_control = service
        .demand(DocumentInput {
            document: empty.snapshot.document,
            revision: empty.snapshot.revision,
            view: ViewId("empty-view".into()),
            sequence: InputSequence(1),
            action: "toggle_visibility".into(),
            block: empty.snapshot.block[0].id.clone(),
            position: TextPosition { row: 0, column: 0 },
            target: None,
        })
        .await?;
    assert_eq!(
        empty_control.diff_view.unwrap().visibility,
        DiffVisibility::Public
    );
    let plain = service.open_text(
        DocumentId("plain-control".into()),
        "plain".into(),
        b"retained text".to_vec(),
    )?;
    assert!(
        service
            .demand(DocumentInput {
                document: plain.snapshot.document.clone(),
                revision: plain.snapshot.revision,
                view: ViewId("plain-view".into()),
                sequence: InputSequence(1),
                action: "toggle_presentation".into(),
                block: plain.snapshot.block[0].id.clone(),
                position: TextPosition { row: 0, column: 0 },
                target: None
            })
            .await
            .is_err()
    );
    assert_eq!(
        service.snapshot(&plain.snapshot.document).await?,
        plain.snapshot
    );
    assert_eq!(syntax.usage().active_jobs, 0);
    assert_eq!(diff.analysis_pool().usage().admitted_jobs, 0);
    forge_test_support::protocol::assert_matches_recording(
        "saved-diff-controls.json",
        &serde_json::json!({"initial":initial,"transition":transition}),
    );
    Ok(())
}
