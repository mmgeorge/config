use std::sync::Arc;

use forge_diff::cache::AnalysisHandle;
use forge_diff::display::{
    ChunkLimits, DisplayCursor, DisplayRow, DisplayState, RowKind, group_hunks,
};
use forge_diff::raw::compute_hunks;
use forge_syntax::source::{Representation, SourcePair, SourceVersion};
use forge_syntax::syntax::{HighlightedSource, ParseRequest, SourceAnalysis, SyntaxLanguage};
use forge_syntax::workers::{AnalysisPool, PoolLimits, WorkPriority};

#[tokio::test]
async fn scoped_edits_rebase_independent_symbols_from_the_same_raw_hunk() {
    use forge_diff::edit::{EditDirection, EditSelection};
    use forge_diff::semantic_view::SourceComparison;
    use forge_diff::visibility::DiffVisibility;
    let old = "pub fn visible() { old_public(); }\nfn hidden() { old_private(); }\n";
    let new = old
        .replace("old_public", "new_public_longer")
        .replace("old_private", "new_private_longer");
    let (diff, before, after) = analysis(SyntaxLanguage::Rust, old, &new).await;
    assert_eq!(diff.hunks().len(), 1);
    let comparison = SourceComparison::analyze(&diff, Some(&before), Some(&after)).unwrap();
    let public = EditSelection::capture_scoped(
        &diff,
        &[diff.hunks()[0].id],
        EditDirection::Forward,
        &comparison,
        None,
        DiffVisibility::Public,
    )
    .unwrap();
    let private = EditSelection::capture_scoped(
        &diff,
        &[diff.hunks()[0].id],
        EditDirection::Forward,
        &comparison,
        Some(&["/function_item:hidden"]),
        DiffVisibility::All,
    )
    .unwrap();
    for (first, second) in [(&public, &private), (&private, &public)] {
        let first = first.apply().unwrap();
        let rebased = second.rebase_over(&first).unwrap();
        assert_eq!(rebased.apply().unwrap().after().text(), new);
    }
}

#[tokio::test]
async fn scoped_edits_union_declarations_and_combine_disjoint_regions_without_expanding_selection()
{
    use forge_diff::edit::{EditDirection, EditSelection};
    use forge_diff::semantic_view::SourceComparison;
    use forge_diff::visibility::DiffVisibility;
    let old = "pub fn first() { first_old(); }\npub fn second() { second_old(); }\npub fn third() { third_old(); }\n\n\n\n\npub fn distant() { distant_old(); }\n";
    let new = old
        .replace("first_old", "first_new")
        .replace("second_old", "second_new")
        .replace("third_old", "third_new")
        .replace("distant_old", "distant_new");
    let (diff, before, after) = analysis(SyntaxLanguage::Rust, old, &new).await;
    assert_eq!(diff.hunks().len(), 2);
    let comparison = SourceComparison::analyze(&diff, Some(&before), Some(&after)).unwrap();
    let first = EditSelection::capture_scoped(
        &diff,
        &[diff.hunks()[0].id],
        EditDirection::Forward,
        &comparison,
        Some(&["/function_item:first", "/function_item:third"]),
        DiffVisibility::All,
    )
    .unwrap();
    let distant =
        EditSelection::capture(&diff, &[diff.hunks()[1].id], EditDirection::Forward).unwrap();
    let combined = first.clone().combine(distant).unwrap();
    assert_eq!(
        combined.apply().unwrap().after().text(),
        new.replace("second_new", "second_old")
    );
    assert_eq!(
        first
            .clone()
            .combine(first)
            .unwrap()
            .apply()
            .unwrap()
            .after()
            .text(),
        old.replace("first_old", "first_new")
            .replace("third_old", "third_new")
    );
}

#[tokio::test]
async fn public_edits_preserve_private_bytes_in_shared_raw_hunks_and_invert_exactly() {
    use forge_diff::edit::{EditDirection, EditSelection};
    use forge_diff::semantic_view::SourceComparison;
    use forge_diff::visibility::DiffVisibility;
    for newline in ["\n", "\r\n"] {
        for private_first in [false, true] {
            let public = "pub fn visible() { old_public(); }";
            let private = "fn hidden() { old_private(); }";
            let source = if private_first {
                [private, public]
            } else {
                [public, private]
            };
            let old = source.join(newline);
            let new = old
                .replace("old_public", "new_public")
                .replace("old_private", "new_private");
            let (diff, before, after) = analysis(SyntaxLanguage::Rust, &old, &new).await;
            assert_eq!(diff.hunks().len(), 1);
            let comparison = SourceComparison::analyze(&diff, Some(&before), Some(&after)).unwrap();
            let selected = [diff.hunks()[0].id];
            for (direction, expected, baseline) in [
                (
                    EditDirection::Forward,
                    old.replace("old_public", "new_public"),
                    old.as_str(),
                ),
                (
                    EditDirection::Reverse,
                    new.replace("new_public", "old_public"),
                    new.as_str(),
                ),
            ] {
                let captured = EditSelection::capture_scoped(
                    &diff,
                    &selected,
                    direction,
                    &comparison,
                    None,
                    DiffVisibility::Public,
                )
                .unwrap();
                let applied = captured.apply().unwrap();
                assert_eq!(applied.after().text(), expected);
                assert_eq!(applied.inverse().apply().unwrap().after().text(), baseline);
                assert_eq!(diff.hunks()[0].id, selected[0]);
            }
        }
    }
}

#[tokio::test]
async fn public_creation_and_deletion_preserve_unselected_private_declarations() {
    use forge_diff::edit::{EditDirection, EditSelection};
    use forge_diff::semantic_view::SourceComparison;
    use forge_diff::visibility::DiffVisibility;
    let source = "pub fn visible() { public_body(); }\nfn hidden() { private_body(); }\n";
    for (old, new, expected) in [
        ("", source, "pub fn visible() { public_body(); }\n"),
        (source, "", "fn hidden() { private_body(); }\n"),
    ] {
        let (diff, before, after) = analysis(SyntaxLanguage::Rust, old, new).await;
        let comparison = SourceComparison::analyze(&diff, Some(&before), Some(&after)).unwrap();
        let captured = EditSelection::capture_scoped(
            &diff,
            &[diff.hunks()[0].id],
            EditDirection::Forward,
            &comparison,
            None,
            DiffVisibility::Public,
        )
        .unwrap();
        let applied = captured.apply().unwrap();
        assert_eq!(applied.after().text(), expected);
        assert_eq!(applied.inverse().apply().unwrap().after().text(), old);
    }
}

#[tokio::test]
async fn source_projection_visibility_is_independent_and_unknown_changes_remain_available() {
    use forge_diff::visibility::DiffVisibility;
    use forge_diff_view::source_projection::SourceDiffProjection;
    use forge_diff_view::view::{DiffPresentation, DiffViewOptions};
    let (diff, before, after) = analysis(
        SyntaxLanguage::Rust,
        "pub fn visible() { previous(); }\nfn hidden() { old_private(); }\n",
        "pub fn visible() { updated(); }\nfn hidden() { new_private(); }\n",
    )
    .await;
    let mut all = SourceDiffProjection::new(diff, Some(before), Some(after), Default::default());
    all.demand(ChunkLimits::default()).unwrap();
    let original = source_frame(&all);
    let mut public = all
        .reconfigure(DiffViewOptions {
            visibility: DiffVisibility::Public,
            presentation: DiffPresentation::Full,
        })
        .unwrap();
    public.demand(ChunkLimits::default()).unwrap();
    let public_frame = source_frame(&public);
    assert!(public_frame.iter().any(|block| {
        block
            .text
            .row(0)
            .is_some_and(|row| row.contains("updated()"))
    }));
    assert!(public_frame.iter().all(|block| {
        !block
            .text
            .wire_rows()
            .iter()
            .any(|row| row.contains("private()"))
    }));
    let restored = public.reconfigure(DiffViewOptions::default()).unwrap();
    assert_eq!(source_frame(&restored), original);
    let (diff, before, after) =
        analysis(SyntaxLanguage::Json, "{\"value\":1}\n", "{\"value\":2}\n").await;
    let mut unknown =
        SourceDiffProjection::new(diff, Some(before), Some(after), Default::default())
            .reconfigure(DiffViewOptions {
                visibility: DiffVisibility::Public,
                presentation: DiffPresentation::Semantic,
            })
            .unwrap();
    unknown.demand(ChunkLimits::default()).unwrap();
    let frame = source_frame(&unknown);
    assert!(
        frame
            .iter()
            .any(|block| block.text.row(0) == Some("Unclassified source changes"))
    );
    assert!(
        frame
            .iter()
            .any(|block| block.text.row(0) == Some("{\"value\":2}"))
    );
    assert!(!unknown.more());
}

#[tokio::test]
async fn continuation_visits_only_appended_source_rows_and_preserves_folds() {
    use forge_diff_view::source_projection::{SourceDiffElement, SourceDiffProjection};
    let source = "call();\n".repeat(321);
    let (diff, _, _) = analysis(SyntaxLanguage::Rust, "", &source).await;
    let mut projection = SourceDiffProjection::new(diff, None, None, Default::default());
    let mut blocks = Vec::new();
    let mut visited = 0;
    let mut baseline = 0;
    let mut page_bytes = 0;
    let mut baseline_bytes = 0;
    let mut extents = Vec::new();
    while projection.more() {
        let start = projection.append_start();
        projection
            .demand(forge_diff_view::view::page_limits())
            .unwrap();
        let (overlap, page) = projection
            .render_from("source", start, |element, _| {
                if matches!(element, SourceDiffElement::Row(_)) {
                    visited += 1;
                }
                Ok(())
            })
            .unwrap();
        page_bytes += serde_json::to_vec(&page).unwrap().len();
        let reference = projection
            .render("source", |element, _| {
                if matches!(element, SourceDiffElement::Row(_)) {
                    baseline += 1;
                }
                Ok(())
            })
            .unwrap();
        baseline_bytes += serde_json::to_vec(&reference).unwrap().len();
        extents.push(visited);
        blocks.truncate(blocks.len() - overlap);
        blocks.extend(page);
        assert_eq!(blocks, reference);
        assert_eq!(visited, projection.retained_source_rows());
    }
    assert_eq!(extents, [128, 256, 321]);
    assert_eq!((visited, baseline), (321, 705));
    assert!(page_bytes < baseline_bytes);
}

fn source_frame(
    projection: &forge_diff_view::source_projection::SourceDiffProjection,
) -> Vec<forge_buffer::block::BufferBlock> {
    let block = projection.render("source", |_, _| Ok(())).unwrap();
    forge_buffer::document::BufferDocument::new(
        forge_buffer::identity::DocumentId("source-contract".into()),
        block.clone(),
    )
    .unwrap();
    block
}

#[tokio::test]
async fn semantic_tree_assigns_nested_edits_once_and_keeps_local_bindings_in_function_details() {
    use forge_diff::semantic_view::SourceComparison;
    use forge_diff::visibility::DiffVisibility;
    use forge_diff_view::source_view::SourceViewCursor;
    let old = "import { item } from './old';\nexport class Store {\n  value() {\n    const count = 1;\n    function nested() { return 3; }\n    return count;\n  }\n  private hidden() { return 5; }\n}\n";
    let new = old
        .replace("'./old'", "'./new'")
        .replace("count = 1", "count = 2")
        .replace("return 3", "return 4")
        .replace("return 5", "return 6");
    let (diff, before, after) = analysis(SyntaxLanguage::Typescript, old, &new).await;
    let comparison =
        Arc::new(SourceComparison::analyze(&diff, Some(&before), Some(&after)).unwrap());
    let tree = comparison.declaration_tree(DiffVisibility::All);
    let name = |change: usize| {
        comparison.after.declaration[comparison.change[change].after.unwrap()]
            .name
            .as_str()
    };
    assert_eq!(
        tree.iter()
            .map(|node| name(node.change))
            .collect::<Vec<_>>(),
        ["Store", "value", "nested", "hidden"]
    );
    let value = tree
        .iter()
        .find(|node| name(node.change) == "value")
        .unwrap()
        .change;
    let nested = tree
        .iter()
        .find(|node| name(node.change) == "nested")
        .unwrap();
    assert_eq!(nested.parent, Some(value));
    let mut partition = Vec::new();
    for node in &tree {
        let mut cursor = SourceViewCursor::new(
            diff.clone(),
            comparison.clone(),
            Some(node.change),
            DiffVisibility::All,
        )
        .unwrap();
        let rows = drain_source(&mut cursor);
        if node.change == value {
            assert!(rows.iter().any(|row| row.text.contains("count = 2")));
            assert!(rows.iter().all(|row| !row.text.contains("function nested")));
        }
        partition.extend(rows);
    }
    let mut fallback =
        SourceViewCursor::unclassified(diff.clone(), comparison.clone(), DiffVisibility::All)
            .unwrap();
    let fallback = drain_source(&mut fallback);
    assert!(fallback.iter().any(|row| row.text.contains("'./new'")));
    partition.extend(fallback);
    for row in drain(&mut DisplayCursor::new(diff, 3), 16)
        .into_iter()
        .filter(|row| !row.is_gap())
    {
        assert_eq!(
            partition
                .iter()
                .filter(|candidate| **candidate == row)
                .count(),
            1,
            "row must have exactly one owner: {row:?}"
        );
    }
    let public = comparison.declaration_tree(DiffVisibility::Public);
    assert!(public.iter().any(|node| name(node.change) == "value"));
    assert!(public.iter().all(|node| name(node.change) != "hidden"));
}

fn drain_source(cursor: &mut forge_diff_view::source_view::SourceViewCursor) -> Vec<DisplayRow> {
    let mut rows = Vec::new();
    loop {
        let chunk = cursor.next_rows(ChunkLimits {
            rows: 2,
            ..Default::default()
        });
        rows.extend(chunk.rows);
        if chunk.state == DisplayState::Complete {
            return rows;
        }
    }
}

#[tokio::test]
async fn source_visibility_keeps_public_bodies_imports_and_both_sides_of_visibility_transitions() {
    use forge_diff::semantic_view::SourceComparison;
    use forge_diff::visibility::DiffVisibility;
    let old = "use crate::Old;\npub fn value() {\n    old_public();\n}\nfn hidden() {\n    old_private();\n}\n";
    let new = "use crate::New;\npub fn value() {\n    new_public();\n}\nfn hidden() {\n    new_private();\n}\n";
    let (diff, before, after) = analysis(SyntaxLanguage::Rust, old, new).await;
    let comparison = SourceComparison::analyze(&diff, Some(&before), Some(&after)).unwrap();
    let rows = drain(&mut DisplayCursor::new(diff.clone(), 3), 128);
    let visible = rows
        .iter()
        .filter(|row| comparison.visible_row(row, DiffVisibility::Public))
        .map(|row| row.text.as_str())
        .collect::<Vec<_>>()
        .join("\n");
    assert!(visible.contains("crate::New"));
    assert!(visible.contains("old_public"));
    assert!(visible.contains("new_public"));
    assert!(!visible.contains("old_private"));
    assert!(!visible.contains("new_private"));
    let (diff, before, after) = analysis(
        SyntaxLanguage::Rust,
        "pub fn value() { run(); }\n",
        "fn value() { run(); }\n",
    )
    .await;
    let comparison = SourceComparison::analyze(&diff, Some(&before), Some(&after)).unwrap();
    let rows = drain(&mut DisplayCursor::new(diff, 3), 128);
    assert!(
        rows.iter()
            .filter(|row| !row.is_gap())
            .all(|row| comparison.visible_row(row, DiffVisibility::Public))
    );
}

#[tokio::test]
async fn source_symbols_qualify_names_and_resolve_authored_anchors() {
    use forge_syntax::syntax::{SourceSymbol, resolve_symbol};
    let source = "\
/// Starts work.
#[inline]
pub fn start(
    worker: &Worker,
) -> bool
where
    Worker: Sized,
{
    worker.run()
}
struct Worker;
impl Worker {
    fn run(&self) -> bool {
        true
    }
}
impl std::fmt::Debug for Worker {
    fn fmt(&self) {}
}
impl std::fmt::Display for Worker {
    fn fmt(&self) {}
}
";
    let (_, _, syntax) = analysis(SyntaxLanguage::Rust, "", source).await;
    let symbols = syntax.symbols();
    let rows = |name: &str| {
        let symbol = symbols.iter().find(|symbol| symbol.name == name).unwrap();
        (symbol.first, symbol.signature_last, symbol.last)
    };
    // Documentation and attributes begin a declaration, and a `where` clause ends its signature.
    assert_eq!(rows("start"), (0, 6, 9));
    assert_eq!(rows("Worker::run"), (12, 12, 14));
    assert_eq!(rows("Worker::fmt"), (17, 17, 17));
    assert_eq!(rows("Worker::fmt#2"), (20, 20, 20));

    fn name(symbol: &SourceSymbol) -> &str {
        &symbol.name
    }
    let resolved = |authored| resolve_symbol(&symbols, authored, name).map(name);
    assert_eq!(resolved("Worker::run"), Some("Worker::run"));
    assert_eq!(resolved("run"), Some("Worker::run"));
    assert_eq!(resolved("Worker::fmt#2"), Some("Worker::fmt#2"));
    // An implementation block qualifies its members without being a symbol itself.
    assert_eq!(
        symbols.iter().map(name).collect::<Vec<_>>(),
        [
            "start",
            "Worker",
            "Worker::run",
            "Worker::fmt",
            "Worker::fmt#2"
        ]
    );
    assert_eq!(resolved("Worker"), Some("Worker"));
    // `fmt` is the final segment of two declarations.
    assert_eq!(resolved("fmt"), None);
    assert_eq!(resolved("absent"), None);
}

async fn analysis(
    language: SyntaxLanguage,
    old: &str,
    new: &str,
) -> (AnalysisHandle, HighlightedSource, HighlightedSource) {
    let source = SourcePair {
        old: SourceVersion::new(old.as_bytes().to_vec(), Representation::Raw).unwrap(),
        new: SourceVersion::new(new.as_bytes().to_vec(), Representation::Raw).unwrap(),
    };
    let engine = SourceAnalysis::new(Arc::new(AnalysisPool::new(PoolLimits {
        workers: 1,
        jobs: 2,
    })));
    let mut syntax = Vec::new();
    for source in [source.old.clone(), source.new.clone()] {
        syntax.push(
            engine
                .analyze(ParseRequest {
                    source,
                    language,
                    priority: WorkPriority::Foreground,
                    deadline: None,
                })
                .await
                .unwrap(),
        );
    }
    let new = syntax.pop().unwrap();
    let old = syntax.pop().unwrap();
    (
        forge_diff::test_support::retain(compute_hunks(source)),
        old,
        new,
    )
}

fn drain(cursor: &mut DisplayCursor, rows: usize) -> Vec<DisplayRow> {
    let mut result = Vec::new();
    for _ in 0..1000 {
        let chunk = cursor.next_rows(ChunkLimits {
            rows,
            ..Default::default()
        });
        assert!(chunk.rows.len() <= rows);
        result.extend(chunk.rows);
        match chunk.state {
            DisplayState::Complete => return result,
            DisplayState::More => {}
        }
    }
    panic!("display did not finish");
}

fn function(header: &str, binding: &str) -> Vec<String> {
    let mut source = vec![header.into()];
    source.extend((1..=44).map(|line| format!("    {binding} value_{line} = {line};")));
    source.push("    return value_44;".into());
    source.push("}".into());
    source
}

#[tokio::test]
async fn semantic_windows_merge_and_shared_boundaries_render_once_in_typescript_and_rust() {
    for (language, header, binding) in [
        (
            SyntaxLanguage::Typescript,
            "export function foo(): number {",
            "const",
        ),
        (
            SyntaxLanguage::Typescript,
            "export const foo = (): number => {",
            "const",
        ),
        (SyntaxLanguage::Rust, "pub fn foo() -> i32 {", "let"),
    ] {
        let original = function(header, binding);
        let mut modified = original.clone();
        for row in [8, 13, 22, 36] {
            modified[row] = format!("    {binding} value_{row} = {};", 900 + row);
        }
        let (diff, old, new) = analysis(
            language,
            &(original.join("\n") + "\n"),
            &(modified.join("\n") + "\n"),
        )
        .await;
        let raw = diff.hunks().to_vec();
        assert_eq!(raw.len(), 4);
        assert_eq!(group_hunks(&diff, 3).len(), 3);
        {
            let make_cursor = || {
                let cursor = DisplayCursor::new(diff.clone(), 3);
                cursor.with_syntax_context(Some(&old), Some(&new))
            };
            let mut cursor = make_cursor();
            assert_eq!(
                cursor.group(0).unwrap().raw_ids,
                raw[..3].iter().map(|hunk| hunk.id).collect::<Vec<_>>()
            );
            assert_eq!(cursor.group(1).unwrap().raw_ids, vec![raw[3].id]);
            assert!(cursor.group(2).is_none());
            assert_eq!(cursor.context_label(0), Some(header));
            assert_eq!(cursor.context_label(1), Some(header));
            let rows = drain(&mut cursor, 1);
            assert_eq!(rows, drain(&mut make_cursor(), 256));
            assert_eq!(rows.iter().filter(|row| row.text == header).count(), 1);
            assert_eq!(rows.iter().filter(|row| row.text == "}").count(), 1);
            for select in [
                |row: &DisplayRow| row.old_coordinate(),
                |row: &DisplayRow| row.new_coordinate(),
            ] {
                let coordinate: Vec<_> = rows
                    .iter()
                    .filter_map(|row| select(row).map(|coordinate| coordinate.line))
                    .collect();
                assert!(
                    coordinate.windows(2).all(|pair| pair[0] < pair[1]),
                    "duplicated or reordered context: {coordinate:?}"
                );
            }
            for row in &rows {
                if let Some(identity) = row.raw_id {
                    assert!(
                        cursor
                            .group(row.group_index)
                            .unwrap()
                            .raw_ids
                            .contains(&identity)
                    );
                }
            }
            let bridge = rows
                .iter()
                .find(|row| {
                    row.new_coordinate()
                        .is_some_and(|coordinate| coordinate.line == 18)
                })
                .unwrap();
            assert_eq!(bridge.kind(), RowKind::Context);
            assert_eq!(bridge.group_index, 0);
            assert!(rows.iter().all(|row| {
                row.new_coordinate()
                    .is_none_or(|coordinate| coordinate.line != 29)
            }));
            assert_eq!(diff.hunks(), raw);
        }
    }
}
