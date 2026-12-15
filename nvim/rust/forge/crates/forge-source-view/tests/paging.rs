use std::sync::Arc;

use forge_buffer::{
    block::TextPosition,
    delivery::BodyState,
    identity::{DocumentId, InputSequence, ViewId},
    input::DocumentInput,
};
use forge_diff::{cache::CacheLimits, engine::DiffEngine};
use forge_git::store::RepositoryStore;
use forge_source_view::error::Result;
use forge_source_view::source_document::SourceDocumentService;
use forge_syntax::syntax::SourceAnalysis;

/// Check continuation and view retirement across the first source page boundary.
#[tokio::test]
async fn source_paging_preserves_rows_and_retires_view_sequences() -> Result<()> {
    let diff = DiffEngine::new(CacheLimits::default(), 2);
    let syntax = SourceAnalysis::new(diff.analysis_pool());
    let service = SourceDocumentService::new(Arc::new(RepositoryStore::default()), diff, syntax);
    let id = DocumentId("paged-source".into());
    let text = "line\n".repeat(256) + "last";
    let opened = service.open_text(id.clone(), "Source".into(), text.as_bytes().to_vec())?;
    assert_eq!(opened.state, BodyState::Partial);
    assert!(opened.more);
    let mut input = DocumentInput {
        document: id.clone(),
        revision: opened.snapshot.revision,
        view: ViewId("source-view".into()),
        sequence: InputSequence(1),
        action: "demand".into(),
        block: opened.snapshot.block[0].id.clone(),
        position: TextPosition { row: 0, column: 0 },
        target: None,
    };
    let delivery = service.demand(input.clone()).await?;
    assert_eq!(delivery.state, BodyState::Ready);
    assert!(!delivery.more);
    let patch = delivery.patch.expect("the last row requires a patch");
    patch.validate()?;
    assert_eq!(patch.base, input.revision);
    let snapshot = service.snapshot(&id).await?;
    assert_eq!(snapshot.revision, patch.next);
    let rows = snapshot
        .block
        .iter()
        .flat_map(|block| block.text.wire_rows())
        .collect::<Vec<_>>();
    assert_eq!(rows.join("\n"), text);

    input.revision = patch.next;
    assert!(service.demand(input.clone()).await.is_err());
    service.close_view(&id, &input.view).await?;
    assert!(service.demand(input.clone()).await?.patch.is_none());
    assert!(service.close_collected(&id).await);
    assert!(service.demand(input).await.is_err());
    Ok(())
}
