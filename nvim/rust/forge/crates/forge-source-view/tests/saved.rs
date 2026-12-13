use forge_source_view::error::Result;
use forge_buffer::block::TextPosition;
use forge_buffer::{
    identity::{DocumentId, InputSequence, ViewId},
    input::DocumentInput,
    patch::BufferSnapshot,
};
use forge_diff::{cache::CacheLimits, engine::DiffEngine};
use forge_git::{RepositoryPath, store::RepositoryStore};
use forge_source_view::source_document::SourceDocumentService;
use forge_syntax::{source::SourceVersion, syntax::SourceAnalysis};
use std::sync::Arc;

fn saved_documents() -> (SourceDocumentService, Arc<DiffEngine>, Arc<SourceAnalysis>) {
    let store = Arc::new(RepositoryStore::default());
    let diff = DiffEngine::new(CacheLimits::default(), 2);
    let syntax = SourceAnalysis::new(diff.analysis_pool());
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
async fn historical_markdown_keeps_original_rows() -> Result<()> {
    let (service, _, _) = saved_documents();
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
    let (service, diff, syntax) = saved_documents();
    let id = DocumentId("saved-control".into());
    let text = "--- a/source.rs\n+++ b/source.rs\n@@ -20 +20 @@\n-before();\n+after();\n";
    let opened =
        service.open_diff_text(id.clone(), "Saved diff".into(), text.as_bytes().to_vec())?;
    assert_eq!(
        opened.diff_view.unwrap().presentation,
        DiffPresentation::Full
    );
    assert_eq!(opened.diff_view.unwrap().visibility, DiffVisibility::All);
    #[derive(serde::Serialize)]
    struct SavedControls {
        initial: forge_source_view::source_document::SourceOpen,
        transition: Vec<ControlChange>,
    }
    #[derive(serde::Serialize)]
    struct ControlChange {
        action: &'static str,
        delivery: forge_source_view::source_document::SourceDelivery,
        expected: BufferSnapshot,
    }
    let mut transition: Vec<ControlChange> = Vec::new();
    use DiffPresentation::{Full, Semantic};
    use DiffVisibility::{All, Public};
    for (sequence, (action, presentation, visibility)) in [
        ("toggle_presentation", Semantic, All),
        ("toggle_visibility", Semantic, Public),
        ("toggle_presentation", Full, Public),
        ("toggle_visibility", Full, All),
    ]
    .into_iter()
    .enumerate()
    {
        let delivery = service
            .demand(control(
                transition
                    .last()
                    .map_or(&opened.snapshot, |previous| &previous.expected),
                sequence as u64 + 1,
                action,
            ))
            .await?;
        if let Some(patch) = &delivery.patch {
            patch.validate()?;
        }
        let frame = service.snapshot(&id).await?;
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
        assert_eq!(recovered.diff_view, delivery.diff_view);
        assert_eq!(recovered.more, delivery.more);
        let options = delivery.diff_view.unwrap();
        assert_eq!(options.presentation, presentation);
        assert_eq!(options.visibility, visibility);
        transition.push(ControlChange {
            action,
            delivery,
            expected: frame,
        });
    }
    assert_eq!(syntax.usage().active_jobs, 0);
    assert_eq!(diff.analysis_pool().usage().admitted_jobs, 0);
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
async fn empty_diff_can_change_visibility_without_starting_analysis() -> Result<()> {
    use forge_diff::visibility::DiffVisibility;
    let (service, diff, syntax) = saved_documents();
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
        .demand(control(&empty.snapshot, 1, "toggle_visibility"))
        .await?;
    assert_eq!(
        empty_control.diff_view.unwrap().visibility,
        DiffVisibility::Public
    );
    assert_eq!(syntax.usage().active_jobs, 0);
    assert_eq!(diff.analysis_pool().usage().admitted_jobs, 0);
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
    assert_eq!(
        service.snapshot(&plain.snapshot.document).await?,
        plain.snapshot
    );
    assert_eq!(syntax.usage().active_jobs, 0);
    assert_eq!(diff.analysis_pool().usage().admitted_jobs, 0);
    Ok(())
}
