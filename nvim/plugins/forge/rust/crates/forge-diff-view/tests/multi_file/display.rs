use crate::Project;
use forge_buffer::{block::BufferBlock, document::BufferDocument, identity::DocumentId};
use forge_diff::{ChunkLimits, comparison::Diff};
use forge_diff_view::{
    source_diff::SourceDiffView,
    view::{DiffPresentation, DiffViewOptions},
};
use forge_syntax::{
    source::SourceVersion,
    syntax::{HighlightedSource, ParseRequest, SourceAnalysis, SyntaxLanguage},
    workers::WorkPriority,
};
use std::sync::Arc;

async fn highlight(
    syntax: &Arc<SourceAnalysis>,
    source: Option<&SourceVersion>,
    language: Option<SyntaxLanguage>,
) -> Option<HighlightedSource> {
    Some(
        syntax
            .analyze(ParseRequest {
                source: source?.clone(),
                language: language?,
                priority: WorkPriority::Visible,
                deadline: None,
            })
            .await
            .unwrap(),
    )
}

fn render(
    view: &SourceDiffView,
    mode: DiffPresentation,
    path: &str,
    limits: ChunkLimits,
) -> Vec<BufferBlock> {
    let mut view = view
        .reconfigure(DiffViewOptions {
            presentation: mode,
            tree_sitter_diff: true,
            compact_context: true,
            ..Default::default()
        })
        .unwrap();
    while view.more() {
        view.demand(limits).unwrap();
    }
    // Outline demand loads headings. Initially open declaration bodies
    // have a separate continuation and must be drained before comparison.
    let mut pending = Vec::new();
    let mut blocks = view
        .render(path, |element, block| {
            if let forge_diff_view::source_diff::SourceDiffElement::Declaration(signature) = element
                && block
                    .metadata
                    .section
                    .iter()
                    .any(|section| section.open && section.more)
            {
                pending.push(signature.identity.clone());
            }
            Ok(())
        })
        .unwrap();
    if !pending.is_empty() {
        for identity in pending {
            view.declaration(&identity, true, limits).unwrap();
        }
        blocks = view.render(path, |_, _| Ok(())).unwrap();
    }
    BufferDocument::new(DocumentId(path.to_owned()), blocks.clone()).unwrap();
    blocks
}

pub(super) async fn check(project: &Project, local: &Diff, syntax: &Arc<SourceAnalysis>) {
    for (path, id) in project.files() {
        let raw = local.document(id).unwrap();
        if raw.hunks().is_empty() {
            continue;
        }
        let language = SyntaxLanguage::for_path(path);
        let source = raw.source();
        use forge_syntax::source::SourceSide::{New, Old};
        let before = highlight(syntax, source.side(Old), language).await;
        let after = highlight(syntax, source.side(New), language).await;
        let view = |diff: &Diff| {
            SourceDiffView::new(
                diff.handle(id).unwrap(),
                before.clone(),
                after.clone(),
                Default::default(),
            )
            .with_inline_replacements()
        };
        let single = view(local);
        let multiple = view(&project.diff);
        for mode in [DiffPresentation::Full, DiffPresentation::Semantic] {
            let reference = render(&single, mode, path, Default::default());
            let paged = render(
                &multiple,
                mode,
                path,
                ChunkLimits {
                    rows: 16,
                    ..Default::default()
                },
            );
            assert!(!reference.is_empty(), "{path} {mode:?}");
            assert!(
                reference == paged,
                "{path} {mode:?} changed across scope or pagination"
            );
        }
    }
}
