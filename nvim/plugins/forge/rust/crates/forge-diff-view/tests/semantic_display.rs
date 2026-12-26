use forge_diff::source::DocumentPair;
use forge_diff_view::cursor::DisplayCursor;
use std::sync::Arc;

#[tokio::test]
async fn extracted_blank_runs_follow_the_presented_neighbors() {
    use forge_diff_view::{source_diff::SourceDiffView, view::DiffViewOptions};
    let old = "function run(data) {\n  const values = data.map(item => {\n    if (!item.ready) {\n      throw new Error('not ready')\n    }\n    const price = item.price * item.count\n    return format(price, item.id)\n  })\n  consume(values)\n}\n";
    let new = "function run(data) {\n  const values = prepare(data)\n  consume(values)\n}\nfunction prepare(data) {\n  if (!data) {\n    throw new Error('missing data')\n  }\n\n  const result = []\n  for (const item of data) {\n    if (!item.ready) {\n      throw new Error('not ready')\n    }\n\n   \n    const price = item.price * item.amount\n\n    result.push(format(price, item.id))\n  }\n  return result\n}\n";
    let (diff, before, after) = analysis(SyntaxLanguage::Javascript, old, new).await;
    let mut view = SourceDiffView::new(diff, Some(before), Some(after), Default::default())
        .with_inline_replacements()
        .reconfigure(DiffViewOptions {
            tree_sitter_diff: true,
            ..Default::default()
        })
        .unwrap();
    while view.more() {
        view.demand(ChunkLimits {
            rows: 1,
            ..Default::default()
        })
        .unwrap();
    }
    for _ in 0..2 {
        let frame = source_frame(&view);
        let blanks = frame
            .iter()
            .filter(|block| {
                block.metadata.source_anchor.is_some()
                    && block.text.row(0).is_some_and(|s| s.trim().is_empty())
            })
            .map(|block| block.metadata.gutter[0].chunk[4].text.as_str())
            .collect::<Vec<_>>();
        assert_eq!(blanks, ["+", " ", " ", " "]);
        view.toggle_extraction(1).unwrap();
    }
}

#[tokio::test]
async fn collapsed_comments_expand_with_their_owner_and_compare_at_the_helper() {
    use forge_diff_view::{source_diff::SourceDiffView, view::DiffViewOptions};
    let old = "function run(data) {\n  // Validate all orders.\n  // Complete before dispatch.\n  const rows = data.map(item => {\n    const price = item.price * item.count\n    return format(price, item.id)\n  })\n  consume(rows)\n}\n";
    let new = "function run(data) {\n  const rows = prepare(data)\n  consume(rows)\n}\n\n/** Validate selected orders. */\n// Complete before dispatch.\nfunction prepare(data) {\n  const price = item.price * item.count\n  return format(price, item.id)\n}\n";
    let (diff, before, after) = analysis(SyntaxLanguage::Typescript, old, new).await;
    let mut view = SourceDiffView::new(diff, Some(before), Some(after), Default::default())
        .with_inline_replacements()
        .reconfigure(DiffViewOptions {
            tree_sitter_diff: true,
            ..Default::default()
        })
        .unwrap();
    while view.more() {
        view.demand(ChunkLimits {
            rows: 1,
            ..Default::default()
        })
        .unwrap()
    }
    for expanded in [false, true, false] {
        let frame = source_frame(&view);
        for text in old.lines().skip(1).take(3) {
            assert_eq!(
                frame.iter().any(|b| b.text.row(0) == Some(text)),
                expanded,
                "{text}"
            );
        }
        let heading = source_row(&frame, "↳ extracted L2–7");
        let target = heading.metadata.extraction_target.as_ref().unwrap();
        let owner = if expanded {
            "  // Validate all orders."
        } else {
            "  const rows = prepare(data)"
        };
        assert_eq!(target.block, source_row(&frame, owner).id);
        assert_eq!(
            inline_changes(source_row(&frame, "/** Validate selected orders. */")),
            (vec!["all"], vec!["selected"])
        );
        assert_eq!(
            source_row(&frame, "// Complete before dispatch.")
                .metadata
                .gutter[0]
                .chunk[4]
                .text,
            " "
        );
        view.toggle_extraction(1).unwrap();
    }
}

#[tokio::test]
async fn comment_delimiters_preserve_the_new_spelling_but_only_emphasize_words() {
    for new in [
        "/// Validate rows.",
        "/* Validate rows. */",
        "/** Validate rows. */",
    ] {
        let rows = inline_frame(
            SyntaxLanguage::Typescript,
            "// Validate rows.\n",
            &format!("{new}\n"),
        )
        .await;
        let row = source_row(&rows, new);
        assert_eq!(inline_changes(row), (vec![], vec![]));
        assert_eq!(row.metadata.gutter[0].chunk[4].text, " ");
    }
    let rows = inline_frame(
        SyntaxLanguage::Rust,
        "/// Read /old/items.\n",
        "  /** Read /new/items. */\n",
    )
    .await;
    assert_eq!(
        inline_changes(source_row(&rows, "  /** Read /new/items. */")),
        (vec!["old"], vec!["new"])
    );
}

#[tokio::test]
async fn unchanged_reordered_methods_leave_only_the_independent_edit() {
    use forge_diff::edit::{EditDirection, EditSelection};
    use forge_diff_view::{source_diff::SourceDiffView, view::DiffViewOptions};
    let commit = "  /** Publish a hold. */\n  commit<Result>(publish: () => Result): Result {\n    return publish()\n  }";
    let dispose =
        "  /** Release the hold. */\n  [Symbol.dispose](): void {\n    this.rollback()\n  }";
    let old =
        format!("export class WarehouseHold {{\n{commit}\n\n{dispose}\n}}\n\nconst count = 1\n");
    let new =
        format!("export class WarehouseHold {{\n{dispose}\n\n{commit}\n}}\n\nconst count = 2\n");
    let (diff, before, after) = analysis(SyntaxLanguage::Typescript, &old, &new).await;
    let mut view = SourceDiffView::new(diff, Some(before), Some(after), Default::default())
        .with_inline_replacements();
    while view.more() {
        view.demand(ChunkLimits {
            rows: 1,
            ..Default::default()
        })
        .unwrap();
    }
    let frame = source_frame(&view);
    let rows: Vec<_> = frame.iter().filter_map(|block| block.text.row(0)).collect();
    assert!(rows.contains(&"const count = 2"));
    assert!(
        !rows
            .iter()
            .any(|row| row.contains("hold.") || row.contains("commit") || row.contains("dispose")),
        "{rows:?}"
    );
    let raw = view
        .full_groups()
        .flat_map(|group| group.raw_ids.iter().copied())
        .collect::<Vec<_>>();
    let edit = EditSelection::capture(view.analysis(), &raw, EditDirection::Forward).unwrap();
    assert_eq!(
        edit.apply().unwrap().after().text(),
        old.replace("count = 1", "count = 2")
    );

    let mut lines = view
        .reconfigure(DiffViewOptions {
            tree_sitter_diff: false,
            ..Default::default()
        })
        .unwrap();
    while lines.more() {
        lines.demand(Default::default()).unwrap();
    }
    assert!(source_frame(&lines).iter().any(|block| {
        block
            .text
            .row(0)
            .is_some_and(|text| text.contains("commit<Result>"))
    }));
}

#[tokio::test]
async fn moved_functions_and_statements_keep_their_documentation() {
    for (prefix, owner, anchor, suffix) in [
        (
            "",
            "function save() { flush() }",
            "function run() {\n  work()\n  finish()\n}\n",
            "",
        ),
        (
            "export type Row = number\nexport class Reporter {\n",
            "private save() { flush() }",
            "run() {\n  work()\n  finish()\n}\n",
            "}\n",
        ),
        (
            "function run() {\n",
            "const saved = flush()",
            "const values = load()\nstore(values)\nfinish()\n",
            "}\n",
        ),
    ] {
        let old = format!("{prefix}// Save all rows.\n{owner}\n{anchor}{suffix}");
        let new = format!("{prefix}{anchor}// Save selected rows.\n{owner}\n{suffix}");
        let frame = inline_frame(SyntaxLanguage::Typescript, &old, &new).await;
        assert_eq!(
            inline_changes(source_row(&frame, "// Save selected rows.")),
            (vec!["all"], vec!["selected"])
        );
        assert!(
            frame
                .windows(2)
                .any(|rows| rows[0].text.row(0) == Some("// Save all rows.")
                    && rows[1].text.row(0) == Some(owner))
        );
    }
}

#[tokio::test]
async fn visible_deletions_keep_their_comments_and_modifications_compare_separately() {
    let old = "function run() {\n  // Save all rows.\n  const rows = save(1)\n  finish()\n}\n";
    let frame = inline_frame(
        SyntaxLanguage::Typescript,
        old,
        &old.replace("all", "selected").replace("save(1)", "save(2)"),
    )
    .await;
    assert_eq!(
        inline_changes(source_row(&frame, "  // Save selected rows.")),
        (vec!["all"], vec!["selected"])
    );
    assert_eq!(
        inline_changes(source_row(&frame, "  const rows = save(2)")),
        (vec!["1"], vec!["2"])
    );
    for keep in ["", "  const rows = save(1)\n"] {
        let new = format!("function run() {{\n{keep}  finish()\n}}\n");
        let frame = inline_frame(SyntaxLanguage::Typescript, old, &new).await;
        assert_eq!(
            source_row(&frame, "  // Save all rows.").metadata.gutter[0].chunk[4].text,
            "-"
        );
    }
}

#[tokio::test]
async fn extraction_is_optional_reversible_and_page_independent() {
    use forge_diff_view::{source_diff::SourceDiffView, view::DiffViewOptions};
    let before_text = "function run(input) {\n  const résumé = input.map(row => {\n    const label = row.label.trim()\n    return format(label, row.id)\n  })\n  consume(résumé)\n}\n";
    let after_text = "function run(input) {\n  const résumé = prepare(input)\n  consume(résumé)\n}\n\n/** Prepare labels. */\nfunction prepare(input) {\n  const label = row.label.trim()\n  return format(label, row.id)\n}\n";
    let (diff, before, after) = analysis(SyntaxLanguage::Javascript, before_text, after_text).await;
    let source_view = SourceDiffView::new(diff, Some(before), Some(after), Default::default())
        .with_inline_replacements();
    let options = DiffViewOptions {
        tree_sitter_diff: true,
        ..Default::default()
    };
    let mut view = source_view.reconfigure(options).unwrap();
    let mut pages = Vec::new();
    while view.more() {
        let start = view.retained_source_rows();
        view.demand(ChunkLimits {
            rows: 1,
            ..Default::default()
        })
        .unwrap();
        let (overlap, blocks) = view.render_from("source", start, |_, _| Ok(())).unwrap();
        pages.truncate(pages.len() - overlap);
        pages.extend(blocks);
    }
    let frame = source_frame(&view);
    assert_eq!(
        pages.iter().map(|b| &b.id).collect::<Vec<_>>(),
        frame.iter().map(|b| &b.id).collect::<Vec<_>>()
    );
    let call = frame
        .iter()
        .find(|b| b.metadata.extraction_target.is_some())
        .unwrap();
    let marker = call
        .metadata
        .gutter
        .iter()
        .find(|g| g.chunk[0].text == "<inline>")
        .unwrap();
    let group = frame
        .windows(3)
        .find(|blocks| blocks[1].text.row(0) == Some("/** Prepare labels. */"))
        .unwrap();
    // Align with the arrow of a four-line gap in the eight-cell number gutter.
    assert_eq!(group[0].metadata.gutter[0].chunk[0].text, "  ");
    assert_eq!(group[0].text.row(0), Some("↳ extracted L2–5"));
    assert_eq!(group[2].text.row(0), Some("function prepare(input) {"));
    let destination = call.metadata.extraction_target.as_ref().unwrap();
    assert_eq!(destination.block, group[2].id);
    assert_eq!(destination.position.column, "function ".len());
    let origin = group[0].metadata.extraction_target.as_ref().unwrap();
    assert_eq!(origin.block, call.id);
    assert_eq!(origin.position, marker.position);
    assert_eq!(marker.position.column, "  const résumé = ".len());
    assert_eq!(call.text.row(0), after_text.lines().nth(1));
    let contains_original = |view: &SourceDiffView| {
        source_frame(view)
            .iter()
            .any(|b| b.text.row(0) == before_text.lines().nth(1))
    };
    assert!(!contains_original(&view));
    assert!(view.toggle_extraction(2).is_err());
    view.toggle_extraction(1).unwrap();
    assert!(contains_original(&view));
    let expanded = source_frame(&view);
    for text in before_text.lines().skip(1).take(4) {
        assert_eq!(
            source_row(&expanded, text)
                .metadata
                .extraction_target
                .as_ref(),
            Some(origin)
        );
    }
    assert!(
        source_row(&expanded, "  consume(résumé)")
            .metadata
            .extraction_target
            .is_none()
    );
    let mut restored = source_view.reconfigure(options).unwrap();
    restored.restore_expansion(view.expansion_state());
    while restored.more() {
        restored.demand(Default::default()).unwrap();
    }
    assert!(contains_original(&restored));
    view.toggle_extraction(1).unwrap();
    for options in [
        DiffViewOptions {
            disable_extractions: true,
            ..options
        },
        DiffViewOptions {
            tree_sitter_diff: false,
            ..Default::default()
        },
    ] {
        let mut off = view.reconfigure(options).unwrap();
        while off.more() {
            off.demand(Default::default()).unwrap();
        }
        if options.tree_sitter_diff {
            assert!(contains_original(&off));
        } else {
            // Line matching may already coalesce the two declaration lines.
            let mut ordinary = source_view.reconfigure(options).unwrap();
            while ordinary.more() {
                ordinary.demand(Default::default()).unwrap();
            }
            assert_eq!(source_frame(&off), source_frame(&ordinary));
        }
        assert!(off.toggle_extraction(1).is_err());
        assert!(
            source_frame(&off)
                .iter()
                .all(|b| b.metadata.extraction_target.is_none())
        );
    }
}

#[tokio::test]
async fn structural_collapse_separates_deleted_properties_from_the_separator() {
    use forge_diff_view::{source_diff::SourceDiffView, view::DiffViewOptions};
    let old = "events.push({\n  id,\n  name,\n  trackingNumber,\n})\n";
    let new = "events.push({ id, name })\n";
    let (diff, before, after) = analysis(SyntaxLanguage::Typescript, old, new).await;
    let mut view = SourceDiffView::new(diff, Some(before), Some(after), Default::default())
        .with_inline_replacements()
        .reconfigure(DiffViewOptions {
            tree_sitter_diff: true,
            ..Default::default()
        })
        .unwrap();
    view.demand(ChunkLimits::default()).unwrap();
    let frame = source_frame(&view);
    let deleted = frame
        .iter()
        .filter(|block| {
            block
                .metadata
                .gutter
                .iter()
                .any(|mark| mark.chunk.iter().any(|chunk| chunk.text == "-"))
        })
        .map(|block| block.text.row(0).unwrap())
        .collect::<Vec<_>>();
    assert_eq!(deleted, ["  trackingNumber,"]);
    let row = frame
        .iter()
        .find(|block| block.text.row(0) == Some(new.trim_end()))
        .unwrap();
    assert!(row.metadata.gutter.iter().any(|mark| mark.position.column
        == "events.push({ id, name".len()
        && mark.chunk[0].text == ","));
}

#[tokio::test]
async fn structural_details_survive_semantic_visibility_and_context_changes() {
    use forge_diff::DiffVisibility;
    use forge_diff_view::source_diff::{SourceDiffElement, SourceDiffView};
    use forge_diff_view::view::{DiffPresentation, DiffViewOptions};
    let old = "export function dispatch() {\n  events.push({ id, name })\n}\nfunction privateHelper() {\n  hidden(1)\n}\n";
    let new = old
        .replace(
            "events.push({ id, name })",
            "events.push({\n    id,\n    name,\n    trackingNumber,\n  })",
        )
        .replace("hidden(1)", "hidden(2)");
    let (diff, before, after) = analysis(SyntaxLanguage::Typescript, old, &new).await;
    let mut view = SourceDiffView::new(diff, Some(before), Some(after), Default::default())
        .with_inline_replacements();
    for compact_context in [false, true] {
        for visibility in [DiffVisibility::All, DiffVisibility::Public] {
            for presentation in [DiffPresentation::Semantic, DiffPresentation::Full] {
                view = view
                    .into_reconfigured(DiffViewOptions {
                        filters: None,
                        presentation,
                        visibility,
                        compact_context,
                        tree_sitter_diff: true,
                        hide_delimiter_changes: false,
                        hide_rename_references: true,
                        disable_extractions: false,
                    })
                    .unwrap();
                view.demand(ChunkLimits::default()).unwrap();
                if presentation == DiffPresentation::Semantic {
                    let mut identity = String::new();
                    view.render("file", |element, _| {
                        if let SourceDiffElement::Declaration(signature) = element
                            && signature.text.contains("dispatch")
                        {
                            identity.clone_from(&signature.identity);
                        }
                        Ok(())
                    })
                    .unwrap();
                    view.declaration(&identity, true, ChunkLimits::default())
                        .unwrap();
                }
                let frame = source_frame(&view);
                let text = frame
                    .iter()
                    .flat_map(|block| block.text.wire_rows())
                    .collect::<Vec<_>>()
                    .join("\n");
                assert!(
                    text.contains("trackingNumber,") && !text.contains("events.push({ id"),
                    "{presentation:?} {visibility:?} {text}"
                );
                if visibility == DiffVisibility::Public {
                    assert!(!text.contains("privateHelper"), "{text}");
                }
                assert!(frame.iter().any(|block| {
                    block.text.row(0) == Some("    name,")
                        && block.metadata.visible_decoration.iter().any(|mark| {
                            mark.capture == "ForgeInlineAddBg" && mark.range.start.column == 8
                        })
                }));
            }
        }
    }
}

#[tokio::test]
async fn structural_matching_is_optional_and_keeps_formatting_only_edits_visible() {
    use forge_diff_view::{source_diff::SourceDiffView, view::DiffViewOptions};
    let old = "events.push({ id })\n";
    for (enabled, new) in [
        (false, "events.push({\n  id,\n  trackingNumber,\n})\n"),
        (true, "events.push({\n  id\n})\n"),
    ] {
        let (diff, before, after) = analysis(SyntaxLanguage::Typescript, old, new).await;
        let mut view = SourceDiffView::new(diff, Some(before), Some(after), Default::default())
            .with_inline_replacements()
            .reconfigure(DiffViewOptions {
                tree_sitter_diff: enabled,
                ..Default::default()
            })
            .unwrap();
        view.demand(ChunkLimits::default()).unwrap();
        let frame = source_frame(&view);
        assert!(frame.iter().any(|block| {
            block.text.row(0) == Some(old.trim_end())
                || block.metadata.gutter.iter().any(|mark| {
                    mark.chunk.iter().any(|chunk| {
                        chunk.capture == "ForgeInlineRemovedText" && chunk.text.contains("id")
                    })
                })
        }));
    }
}

use forge_buffer::block::{BufferBlock, DiffGap, GapDirection, GapExpansion};
use forge_diff::cache::AnalysisHandle;
use forge_diff::{ChunkLimits, DisplayRow, DisplayState, RowKind, group_hunks};
use forge_syntax::source::{Representation, SourceVersion};
use forge_syntax::syntax::{HighlightedSource, ParseRequest, SourceAnalysis, SyntaxLanguage};
use forge_syntax::workers::{AnalysisPool, PoolLimits, WorkPriority};

#[tokio::test]
async fn scoped_edits_rebase_independent_symbols_from_the_same_raw_hunk() {
    use forge_diff::DiffVisibility;
    use forge_diff::SourceComparison;
    use forge_diff::edit::{EditDirection, EditSelection};
    let old = "pub fn visible() { old_public(); }\nfn hidden() { old_private(); }\n";
    let new = old
        .replace("old_public", "new_public_longer")
        .replace("old_private", "new_private_longer");
    let (diff, before, after) = shared_hunk_analysis(old, &new).await;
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
    use forge_diff::DiffVisibility;
    use forge_diff::SourceComparison;
    use forge_diff::edit::{EditDirection, EditSelection};
    let old = "pub fn first() { first_old(); }\npub fn second() { second_old(); }\npub fn third() { third_old(); }\n\n\n\n\npub fn distant() { distant_old(); }\n";
    let new = old
        .replace("first_old", "first_new")
        .replace("second_old", "second_new")
        .replace("third_old", "third_new")
        .replace("distant_old", "distant_new");
    let (diff, before, after) = shared_hunk_analysis(old, &new).await;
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
    use forge_diff::DiffVisibility;
    use forge_diff::SourceComparison;
    use forge_diff::edit::{EditDirection, EditSelection};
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
            let (diff, before, after) = shared_hunk_analysis(&old, &new).await;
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
    use forge_diff::DiffVisibility;
    use forge_diff::SourceComparison;
    use forge_diff::edit::{EditDirection, EditSelection};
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
async fn source_diff_visibility_is_independent_and_unknown_changes_remain_available() {
    use forge_diff::DiffVisibility;
    use forge_diff_view::source_diff::SourceDiffView;
    use forge_diff_view::view::{DiffPresentation, DiffViewOptions};
    let (diff, before, after) = analysis(
        SyntaxLanguage::Rust,
        "pub fn visible() { previous(); }\nfn hidden() { old_private(); }\n",
        "pub fn visible() { updated(); }\nfn hidden() { new_private(); }\n",
    )
    .await;
    let mut all = SourceDiffView::new(diff, Some(before), Some(after), Default::default());
    all.demand(ChunkLimits::default()).unwrap();
    let original = source_frame(&all);
    let mut public = all
        .reconfigure(DiffViewOptions {
            visibility: DiffVisibility::Public,
            presentation: DiffPresentation::Full,
            ..Default::default()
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
    let mut unknown = SourceDiffView::new(diff, Some(before), Some(after), Default::default())
        .reconfigure(DiffViewOptions {
            visibility: DiffVisibility::Public,
            presentation: DiffPresentation::Semantic,
            ..Default::default()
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
async fn semantic_class_opens_with_its_methods_collapsed() {
    use forge_diff_view::source_diff::{SourceDiffElement, SourceDiffView};
    use forge_diff_view::view::{DiffPresentation, DiffViewOptions};
    let source = "export class Store {\n  load() {\n    run();\n  }\n  /** Stop. */\n  close() {\n    stop();\n  }\n}\n";
    let (diff, before, after) = analysis(SyntaxLanguage::Typescript, "", source).await;
    let mut view = SourceDiffView::new(diff, Some(before), Some(after), Default::default())
        .reconfigure(DiffViewOptions {
            presentation: DiffPresentation::Semantic,
            ..Default::default()
        })
        .unwrap();
    view.demand(ChunkLimits::default()).unwrap();
    let mut headings = Vec::new();
    let mut class = String::new();
    view.render("file", |element, block| {
        if let SourceDiffElement::Declaration(signature) = element {
            if headings.is_empty() {
                class.clone_from(&signature.identity);
            }
            headings.push((
                block.text.wire_rows().join("\n"),
                block.metadata.section[0].open,
            ));
        }
        Ok(())
    })
    .unwrap();
    assert_eq!(
        headings,
        [
            ("export class Store {".into(), true),
            ("  load();".into(), false),
            ("  /** Stop. */\n  close();".into(), false)
        ]
    );
    assert!(!source_frame(&view)[0].metadata.fold[0].closed);
    view.declaration(&class, false, ChunkLimits::default())
        .unwrap();
    let intent = view.expansion_state();
    view.restore_expansion(intent);
    view.demand(ChunkLimits::default()).unwrap();
    assert!(source_frame(&view)[0].metadata.fold[0].closed);
}

#[tokio::test]
async fn folded_siblings_keep_source_spacing_before_documentation() {
    use forge_diff_view::source_diff::SourceDiffView;
    use forge_diff_view::view::{DiffPresentation, DiffViewOptions};
    let old = "export class Store {\n  first() {\n    old();\n  }\n\n  /** Second. */\n  second() {\n    old();\n  }\n  third() {\n    old();\n  }\n}\n";
    let (diff, before, after) = analysis(
        SyntaxLanguage::Typescript,
        old,
        &old.replace("old();", "run();"),
    )
    .await;
    let mut view = SourceDiffView::new(diff, Some(before), Some(after), Default::default())
        .reconfigure(DiffViewOptions {
            presentation: DiffPresentation::Semantic,
            ..Default::default()
        })
        .unwrap();
    view.demand(ChunkLimits::default()).unwrap();
    let blocks = source_frame(&view);
    for (heading, spaced) in [("/** Second. */", true), ("third()", false)] {
        let start = blocks
            .iter()
            .position(|b| b.text.row(0).is_some_and(|s| s.contains(heading)))
            .unwrap();
        let prior = &blocks[start - 1];
        assert_eq!(
            prior.text.row(0) == Some("") && !prior.id.0.ends_with(":end"),
            spaced
        );
    }
}

#[tokio::test]
async fn context_depends_on_surviving_edits_not_language_or_filter_order() {
    use forge_diff_view::{
        source_diff::{SourceDiffElement, SourceDiffView},
        source_filter::SourceFilters,
        view::{DiffPresentation, DiffViewOptions},
    };
    for (language, heading) in [
        (SyntaxLanguage::Rust, "pub fn update() {"),
        (SyntaxLanguage::Typescript, "export function update() {"),
    ] {
        let old = format!("{heading}\n  // retained explanation\n  apply(1);\n}}\n");
        let new = old.replace("apply(1)", "apply(2)");
        let (diff, before, after) = analysis(language, &old, &new).await;
        for presentation in [DiffPresentation::Full, DiffPresentation::Semantic] {
            for compact_context in [false, true] {
                for modified in [false, true] {
                    let filters = SourceFilters {
                        adds: true,
                        deletes: true,
                        comments: true,
                        modified,
                        ..Default::default()
                    };
                    let options = DiffViewOptions {
                        presentation,
                        compact_context,
                        filters: Some(filters),
                        ..Default::default()
                    };
                    let mut view = SourceDiffView::new(
                        diff.clone(),
                        Some(before.clone()),
                        Some(after.clone()),
                        Default::default(),
                    )
                    .reconfigure(options)
                    .unwrap();
                    view.demand(ChunkLimits::default()).unwrap();
                    let mut headings = Vec::new();
                    view.render("source", |e, _| {
                        if let SourceDiffElement::Declaration(s) = e {
                            headings.push(s.identity.clone());
                        }
                        Ok(())
                    })
                    .unwrap();
                    for id in headings {
                        view.declaration(&id, true, ChunkLimits::default()).unwrap();
                    }
                    let frame = source_frame(&view);
                    let rows: Vec<_> = frame.iter().flat_map(|b| b.text.wire_rows()).collect();
                    assert_eq!(rows.contains(&heading), !modified, "{options:?}: {rows:?}");
                    assert_eq!(rows.contains(&"}"), !modified, "{options:?}: {rows:?}");
                    assert!(!rows.contains(&"  // retained explanation"));
                    assert_eq!(
                        filters
                            .matches(&diff, Some(&before), Some(&after), options)
                            .unwrap(),
                        !modified
                    );
                }
            }
        }
    }
}

#[tokio::test]
async fn hiding_removals_keeps_the_context_of_surviving_method_edits() {
    use forge_diff_view::{
        source_diff::{SourceDiffElement, SourceDiffView},
        source_filter::SourceFilters,
        view::{DiffPresentation, DiffViewOptions},
    };
    let old = "export class Worker {\n  reload() {\n    watch(() => {\n      await this.load();\n    });\n  }\n  removed() {\n    discard();\n  }\n}\n";
    let new = "export class Worker {\n  reload() {\n    watch(() => {\n      return this.load();\n    });\n  }\n}\n";
    let (diff, before, after) = analysis(SyntaxLanguage::Typescript, old, new).await;
    for presentation in [DiffPresentation::Full, DiffPresentation::Semantic] {
        let mut view = SourceDiffView::new(
            diff.clone(),
            Some(before.clone()),
            Some(after.clone()),
            Default::default(),
        )
        .reconfigure(DiffViewOptions {
            presentation,
            filters: Some(SourceFilters {
                deletes: true,
                ..Default::default()
            }),
            ..Default::default()
        })
        .unwrap();
        view.demand(ChunkLimits::default()).unwrap();
        if presentation == DiffPresentation::Semantic {
            let mut method = String::new();
            view.render("source", |e, _| {
                if let SourceDiffElement::Declaration(s) = e
                    && s.text.contains("reload()")
                {
                    method.clone_from(&s.identity);
                }
                Ok(())
            })
            .unwrap();
            view.declaration(&method, true, ChunkLimits::default())
                .unwrap();
        }
        let frame = source_frame(&view);
        let rows: Vec<_> = frame.iter().flat_map(|b| b.text.wire_rows()).collect();
        for expected in [
            "  reload() {",
            "    watch(() => {",
            "      return this.load();",
            "    });",
            "  }",
        ] {
            assert!(
                rows.contains(&expected),
                "{presentation:?} {expected}: {rows:?}"
            );
        }
        assert!(!rows.contains(&"  removed() {"), "{rows:?}");
    }
}

#[tokio::test]
async fn public_and_expanded_semantic_changes_retain_callback_context() {
    use forge_diff::DiffVisibility;
    use forge_diff_view::source_diff::{SourceDiffElement, SourceDiffView};
    use forge_diff_view::view::{DiffPresentation, DiffViewOptions};
    let old = "export class Store {\n  load() {\n    watch(async (value) => {\n      prepare();\n      prepare();\n      prepare();\n      prepare();\n      consume(value);\n    });\n  }\n}\n";
    let (diff, before, after) = analysis(
        SyntaxLanguage::Typescript,
        old,
        &old.replace("consume(value)", "publish(value)"),
    )
    .await;
    for presentation in [DiffPresentation::Full, DiffPresentation::Semantic] {
        let mut view = SourceDiffView::new(
            diff.clone(),
            Some(before.clone()),
            Some(after.clone()),
            Default::default(),
        )
        .reconfigure(DiffViewOptions {
            presentation,
            visibility: DiffVisibility::Public,
            ..Default::default()
        })
        .unwrap();
        view.demand(ChunkLimits::default()).unwrap();
        if presentation == DiffPresentation::Semantic {
            let mut method = String::new();
            view.render("file", |element, _| {
                if let SourceDiffElement::Declaration(signature) = element
                    && signature.text.contains("load()")
                {
                    method.clone_from(&signature.identity);
                }
                Ok(())
            })
            .unwrap();
            view.declaration(&method, true, ChunkLimits::default())
                .unwrap();
        }
        let text = source_frame(&view)
            .iter()
            .flat_map(|b| b.text.wire_rows())
            .collect::<Vec<_>>()
            .join("\n");
        assert!(
            text.contains("watch(async (value)") && text.contains("publish(value)"),
            "{presentation:?}: {text}"
        );
        let wide = view.options();
        let mut compact = view
            .reconfigure(DiffViewOptions {
                compact_context: true,
                ..wide
            })
            .unwrap();
        compact.demand(ChunkLimits::default()).unwrap();
        let compact_text = source_frame(&compact)
            .iter()
            .flat_map(|b| b.text.wire_rows())
            .collect::<Vec<_>>()
            .join("\n");
        assert_eq!(
            compact_text.matches("prepare();").count(),
            3,
            "{presentation:?}: {compact_text}"
        );
        assert!(!compact_text.contains("watch(async") && compact_text.contains("publish(value)"));
        let mut restored = compact.reconfigure(wide).unwrap();
        restored.demand(ChunkLimits::default()).unwrap();
        assert_eq!(source_frame(&restored), source_frame(&view));
    }
}

#[tokio::test]
async fn semantic_decorated_class_preserves_spacing_and_each_heading_rows_change() {
    use forge_diff_view::source_diff::SourceDiffView;
    use forge_diff_view::view::{DiffPresentation, DiffViewOptions};
    let old = "import { x } from './old';\n\n@model()\nexport class Store {\n  load() {\n    old();\n  }\n}\n";
    let new = old
        .replace("./old", "./new")
        .replace("old();", "run();")
        .replace(
            "\n}\n",
            "\n  /**\n   * Close it.\n   */\n  close() { stop(); }\n}\n",
        );
    let (diff, before, after) = analysis(SyntaxLanguage::Typescript, old, &new).await;
    let mut view = SourceDiffView::new(diff, Some(before), Some(after), Default::default())
        .reconfigure(DiffViewOptions {
            presentation: DiffPresentation::Semantic,
            ..Default::default()
        })
        .unwrap();
    view.demand(ChunkLimits::default()).unwrap();
    let frame = source_frame(&view);
    let (class, _) = frame
        .iter()
        .enumerate()
        .find(|(_, b)| b.text.row(0) == Some("@model()"))
        .unwrap();
    assert_eq!(frame[class - 1].text.row(0), Some(""));
    assert_eq!(
        frame
            .iter()
            .flat_map(|b| b.text.wire_rows())
            .filter(|row| row.contains("export class Store"))
            .count(),
        1
    );
    let doc_index = frame
        .iter()
        .position(|b| b.text.row(0) == Some("  /**"))
        .unwrap();
    let doc = &frame[doc_index];
    let spacer = &frame[doc_index - 1];
    assert!(spacer.id.0.ends_with(":spacing"), "{spacer:?}");
    assert_eq!(spacer.text.row(0), Some(""));
    assert!(spacer.metadata.gutter.is_empty() && spacer.metadata.decoration.is_empty());
    assert!(
        doc.metadata.gutter[0]
            .chunk
            .iter()
            .any(|chunk| chunk.text == "+" && chunk.capture == "ForgeAddLineNr")
    );
    assert!(
        !frame[class].metadata.gutter[0]
            .chunk
            .iter()
            .any(|chunk| chunk.text == "+")
    );
}

#[tokio::test]
async fn semantic_new_file_tags_import_rows_and_hides_banners_and_field_initializers() {
    use forge_diff_view::source_diff::SourceDiffView;
    use forge_diff_view::view::{DiffPresentation, DiffViewOptions};
    let source = "// dependencies\nimport { run } from './run';\n\nexport class Store {\n  //----------\n  //\n  // Properties\n  //\n  //----------\n  readonly callbacks: Callbacks = {\n    run: run.bind(this),\n  };\n}\n";
    let (diff, old, new) = analysis(SyntaxLanguage::Typescript, "", source).await;
    let mut view = SourceDiffView::new(diff, Some(old), Some(new), Default::default())
        .reconfigure(DiffViewOptions {
            presentation: DiffPresentation::Semantic,
            ..Default::default()
        })
        .unwrap();
    view.demand(ChunkLimits::default()).unwrap();
    let frame = source_frame(&view);
    assert!(!frame.iter().any(|b| b.text.row(0) == Some("Imports")));
    assert!(frame.iter().any(|b| b.metadata.import_row
        && b.metadata.fold.is_empty()
        && b.text.row(0) == Some("import { run } from './run';")));
    let text = frame
        .iter()
        .flat_map(|b| b.text.wire_rows())
        .collect::<Vec<_>>()
        .join("\n");
    assert!(text.contains("readonly callbacks: Callbacks;"), "{text}");
    assert!(
        !text.contains("run.bind") && !text.contains("Properties") && !text.contains("------"),
        "{text}"
    );
}

#[tokio::test]
async fn expanded_method_shows_each_signature_once() {
    use forge_diff_view::source_diff::{SourceDiffElement, SourceDiffView};
    use forge_diff_view::view::{DiffPresentation, DiffViewOptions};
    let old =
        "export class Store {\n  load(): Promise<number> {\n    return this.fetch();\n  }\n}\n";
    let new = old.replace("Promise<number>", "Promise<StreamId>");
    let (diff, before, after) = analysis(SyntaxLanguage::Typescript, old, &new).await;
    let mut view = SourceDiffView::new(diff, Some(before), Some(after), Default::default())
        .reconfigure(DiffViewOptions {
            presentation: DiffPresentation::Semantic,
            ..Default::default()
        })
        .unwrap();
    view.demand(ChunkLimits::default()).unwrap();
    let mut method = String::new();
    view.render("source", |element, _| {
        if let SourceDiffElement::Declaration(signature) = element
            && signature.text.contains("load()")
        {
            method.clone_from(&signature.identity);
        }
        Ok(())
    })
    .unwrap();
    view.declaration(
        &method,
        true,
        ChunkLimits {
            rows: 1,
            ..Default::default()
        },
    )
    .unwrap();
    let frame = source_frame(&view);
    assert!(!frame.iter().any(|row| row.id.0.ends_with(":more")));
    let signatures: Vec<_> = frame
        .iter()
        .flat_map(|b| b.text.wire_rows())
        .filter(|row| row.contains("load()"))
        .collect();
    assert_eq!(
        signatures,
        [
            "  load(): Promise<number> {",
            "  load(): Promise<StreamId> {"
        ]
    );
}

#[tokio::test]
async fn deleted_declarations_precede_the_surviving_code_below_them() {
    use forge_diff_view::source_diff::SourceDiffView;
    use forge_diff_view::view::{DiffPresentation, DiffViewOptions};
    let old = "// imports\nexport interface Removed {\n  present: boolean;\n  optimization: string;\n}\n\nexport interface Other {\n  name: string;\n}\n\nexport function keep() {\n  return 1;\n}\n";
    let new = "// imports\nexport function keep() {\n  return 2;\n}\n";
    let (diff, before, after) = analysis(SyntaxLanguage::Typescript, old, new).await;
    let mut view = SourceDiffView::new(diff, Some(before), Some(after), Default::default())
        .reconfigure(DiffViewOptions {
            presentation: DiffPresentation::Semantic,
            ..Default::default()
        })
        .unwrap();
    view.demand(ChunkLimits::default()).unwrap();
    let frame = source_frame(&view);
    let text = frame
        .iter()
        .flat_map(|b| b.text.wire_rows())
        .collect::<Vec<_>>()
        .join("\n");
    assert!(
        text.find("interface Other").unwrap() < text.find("function keep").unwrap(),
        "{text}"
    );
    for name in ["Removed", "Other"] {
        let expected = format!("export interface {name};");
        let heading = frame
            .iter()
            .find(|b| b.text.row(0) == Some(expected.as_str()))
            .unwrap();
        let fold = &heading.metadata.fold[0];
        assert!(fold.closed && fold.collapsed_suffix.is_none());
    }
    assert!(!text.contains("name: string"), "{text}");
    assert!(!text.contains("\n…\n\n…"), "{text}");
}

#[tokio::test]
async fn interface_property_edits_belong_to_the_collapsed_interface_in_both_directions() {
    use forge_diff_view::presentation::RowChange;
    use forge_diff_view::source_diff::{SourceDiffElement, SourceDiffView};
    use forge_diff_view::view::{DiffPresentation, DiffViewOptions};
    let with = "export interface Chunk {\n  fileId: number;\n  value: string;\n}\n";
    let without = "export interface Chunk {\n  value: string;\n}\n";
    for (old, new, marker) in [
        (with, without, RowChange::Modified),
        (without, with, RowChange::Modified),
        ("", with, RowChange::Added),
        (with, "", RowChange::Removed),
    ] {
        let (diff, before, after) = analysis(SyntaxLanguage::Typescript, old, new).await;
        let mut view = SourceDiffView::new(diff, Some(before), Some(after), Default::default())
            .reconfigure(DiffViewOptions {
                presentation: DiffPresentation::Semantic,
                ..Default::default()
            })
            .unwrap();
        view.demand(ChunkLimits::default()).unwrap();
        let mut headings = Vec::new();
        let blocks = view
            .render("source", |element, _| {
                if let SourceDiffElement::Declaration(signature) = element {
                    headings.push((signature.identity.clone(), signature.change));
                }
                Ok(())
            })
            .unwrap();
        assert_eq!(headings.len(), 1);
        assert_eq!(headings[0].1, marker);
        assert!(source_row(&blocks, "export interface Chunk;").metadata.fold[0].closed);
        assert!(
            !blocks
                .iter()
                .any(|b| b.text.wire_rows().iter().any(|s| s.contains("fileId")))
        );
        view.declaration(&headings[0].0, true, ChunkLimits::default())
            .unwrap();
        assert!(
            source_frame(&view)
                .iter()
                .any(|b| b.text.row(0) == Some("  fileId: number;"))
        );
    }
}

#[tokio::test]
async fn semantic_outline_omits_neighbors_but_keeps_field_comment_edits_and_module_edits() {
    use forge_diff_view::source_diff::SourceDiffView;
    use forge_diff_view::view::{DiffPresentation, DiffViewOptions};
    let old = "run(1);\ninterface Neighbor { keep: string }\nclass Store {\n  // Old units\n  size: number;\n  unrelated: boolean;\n}\n";
    let new = old
        .replace("run(1)", "run(2)")
        .replace("Old units", "New units");
    let (diff, before, after) = analysis(SyntaxLanguage::Typescript, old, &new).await;
    let mut view = SourceDiffView::new(diff, Some(before), Some(after), Default::default())
        .reconfigure(DiffViewOptions {
            presentation: DiffPresentation::Semantic,
            ..Default::default()
        })
        .unwrap();
    view.demand(ChunkLimits::default()).unwrap();
    let frame = source_frame(&view);
    let rows: Vec<_> = frame
        .iter()
        .flat_map(|block| block.text.wire_rows())
        .collect();
    for text in [
        "run(1);",
        "run(2);",
        "class Store {",
        "  // Old units",
        "  // New units",
        "  size: number;",
    ] {
        assert_eq!(
            rows.iter().filter(|row| **row == text).count(),
            1,
            "{rows:?}"
        );
    }
    assert!(
        !rows
            .iter()
            .any(|row| row.contains("Neighbor") || row.contains("unrelated")),
        "{rows:?}"
    );
    assert!(
        source_row(&frame, "  size: number;")
            .metadata
            .gutter
            .iter()
            .flat_map(|g| &g.chunk)
            .all(|c| !c.capture.contains("Modify"))
    );
}

#[tokio::test]
async fn semantic_outline_keeps_module_code_between_declarations() {
    use forge_diff_view::source_diff::SourceDiffView;
    use forge_diff_view::view::{DiffPresentation, DiffViewOptions};
    let source = "// dependencies\nimport { run } from './run';\n\n/** Start work. */\nexport function first() {\n  run(1);\n}\n\nrun(2);\n\nexport function last() {\n  run(3);\n}\n";
    let (diff, before, after) = analysis(SyntaxLanguage::Typescript, "", source).await;
    let mut view = SourceDiffView::new(diff, Some(before), Some(after), Default::default())
        .reconfigure(DiffViewOptions {
            presentation: DiffPresentation::Semantic,
            ..Default::default()
        })
        .unwrap();
    view.demand(ChunkLimits::default()).unwrap();
    let text = source_frame(&view)
        .iter()
        .flat_map(|b| b.text.wire_rows())
        .collect::<Vec<_>>()
        .join("\n");
    let locate = |needle| text.find(needle).unwrap();
    assert!(locate("// dependencies") < locate("/** Start work. */"));
    assert!(
        locate("function first") < locate("run(2)") && locate("run(2)") < locate("function last")
    );
    assert!(!text.contains("run(1)") && !text.contains("Unclassified") && !text.contains("@@"));
}

#[tokio::test]
async fn continuation_visits_only_appended_source_rows_and_preserves_folds() {
    use forge_diff_view::source_diff::{SourceDiffElement, SourceDiffView};
    let source = "call();\n".repeat(321);
    let (diff, _, _) = analysis(SyntaxLanguage::Rust, "", &source).await;
    let mut source_view = SourceDiffView::new(diff, None, None, Default::default());
    let mut blocks = Vec::new();
    let mut visited = 0;
    let mut baseline = 0;
    let mut page_bytes = 0;
    let mut baseline_bytes = 0;
    let mut extents = Vec::new();
    while source_view.more() {
        let start = source_view.append_start();
        source_view
            .demand(forge_diff_view::view::page_limits())
            .unwrap();
        let (overlap, page) = source_view
            .render_from("source", start, |element, _| {
                if matches!(element, SourceDiffElement::Row(_)) {
                    visited += 1;
                }
                Ok(())
            })
            .unwrap();
        page_bytes += serde_json::to_vec(&page).unwrap().len();
        let reference = source_view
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
        assert_eq!(visited, source_view.retained_source_rows());
    }
    assert_eq!(extents, [128, 256, 321]);
    assert_eq!((visited, baseline), (321, 705));
    assert!(page_bytes < baseline_bytes);
}

fn controls(blocks: &[BufferBlock]) -> Vec<DiffGap> {
    blocks
        .iter()
        .flat_map(|block| block.metadata.gaps.iter().cloned())
        .collect()
}

fn reveal(gap: &DiffGap, direction: GapDirection) -> GapExpansion {
    GapExpansion {
        id: gap.id.clone(),
        remaining: gap.remaining,
        direction,
    }
}

#[tokio::test]
async fn structural_gaps_follow_the_edit_on_either_source_and_keep_their_original_coordinates() {
    use forge_diff_view::source_diff::SourceDiffView;
    let before = (1..22)
        .map(|index| format!("    keep({index});\n"))
        .collect::<String>();
    let after = (1..8)
        .map(|index| format!("    tail({index});\n"))
        .collect::<String>();
    let body = |edit: &str| format!("pub fn demo() {{\n{before}\n{edit}\n{after}}}\n");
    let original = body("");
    let changed = body("    inserted();\n");
    for (old, new) in [(&original, &changed), (&changed, &original)] {
        let (diff, before, after) = analysis(SyntaxLanguage::Rust, old, new).await;
        let mut source = SourceDiffView::new(diff, Some(before), Some(after), Default::default());
        source.demand(ChunkLimits::default()).unwrap();
        let frame = source_frame(&source);
        let gaps = controls(&frame);
        assert_eq!(
            gaps.iter()
                .map(|gap| (gap.remaining, gap.up, gap.down))
                .collect::<Vec<_>>(),
            [(22, true, false), (8, false, true)]
        );
        assert!(
            source
                .expand_gap(&reveal(&gaps[0], GapDirection::Down))
                .is_err()
        );
        assert_eq!(source_frame(&source), frame);
        let press = reveal(&gaps[0], GapDirection::Up);
        source.expand_gap(&press).unwrap();
        assert!(source.expand_gap(&press).is_err());
        let partial = source_frame(&source);
        let first = partial
            .iter()
            .find(|block| !block.metadata.gaps.is_empty())
            .unwrap();
        assert_eq!(first.text.row(0), Some(""));
        assert_eq!(first.metadata.gaps[0].id, gaps[0].id);
        assert_eq!(first.metadata.gaps[0].remaining, 12);
        assert!(first.metadata.source_anchor.is_none() && first.metadata.target.is_empty());
        assert!(
            partial
                .iter()
                .any(|block| block.text.row(0) == Some("    keep(13);"))
        );
        assert!(
            partial
                .iter()
                .all(|block| block.text.row(0) != Some("    keep(12);"))
        );
        source
            .expand_gap(&reveal(&gaps[1], GapDirection::Down))
            .unwrap();
        for remaining in [12, 2] {
            let gap = controls(&source_frame(&source)).remove(0);
            assert_eq!(gap.remaining, remaining);
            source.expand_gap(&reveal(&gap, GapDirection::Up)).unwrap();
        }
        let frame = source_frame(&source);
        assert!(controls(&frame).is_empty());
        for (before, text) in [(true, old), (false, new)] {
            let rows = frame
                .iter()
                .filter(|block| block.id.0.contains(":source:"))
                .filter_map(|block| {
                    let anchor = block.metadata.source_anchor.as_ref()?;
                    let lines = if before {
                        &anchor.before
                    } else {
                        &anchor.after
                    };
                    Some((lines.as_ref()?.start, block.text.row(0)?))
                })
                .collect::<Vec<_>>();
            assert_eq!(rows, text.lines().enumerate().collect::<Vec<_>>());
        }
    }
}

#[tokio::test]
async fn one_paired_line_is_visible_without_expansion() {
    use forge_diff_view::source_diff::SourceDiffView;
    let old = "pub fn demo() {\n\n    old();\n\n}\n";
    let new = old.replace("old", "new");
    let (diff, before, after) = analysis(SyntaxLanguage::Rust, old, &new).await;
    let mut source = SourceDiffView::new(diff, Some(before), Some(after), Default::default());
    source.demand(ChunkLimits::default()).unwrap();
    let frame = source_frame(&source);
    assert!(controls(&frame).is_empty());
    let empty = frame
        .iter()
        .filter(|block| block.text.row(0) == Some(""))
        .filter_map(|block| block.metadata.source_anchor.as_ref()?.after.clone())
        .collect::<Vec<_>>();
    assert_eq!(empty, [1..2, 3..4]);
}

#[tokio::test]
async fn alternating_gap_expansion_preserves_hunks_and_appends_only_compact_pages() {
    use forge_diff_view::source_diff::{SourceDiffElement, SourceDiffView};
    let middle = (1..=36)
        .map(|index| format!("line {index}\r\n"))
        .collect::<String>();
    let old = format!("{middle}remove\r\n{}old\r\n", "later\r\n".repeat(11));
    let new = format!("insert\r\n{middle}{}new\r\n", "later\r\n".repeat(11));
    let (diff, _, _) = analysis(SyntaxLanguage::Rust, &old, &new).await;
    let mut source = SourceDiffView::new(diff, None, None, Default::default());
    let groups = source.full_groups().cloned().collect::<Vec<_>>();
    assert_eq!(groups.len(), 3);
    let one = ChunkLimits {
        rows: 1,
        ..Default::default()
    };
    source.demand(one).unwrap();
    let mut frame = source_frame(&source);
    assert!(controls(&frame).is_empty());
    let start = source.append_start();
    source.demand(one).unwrap();
    let (overlap, append) = source.render_from("source", start, |_, _| Ok(())).unwrap();
    assert_eq!(overlap, 0);
    frame.extend(append);
    assert_eq!(frame, source_frame(&source));
    let id = controls(&frame)[0].id.clone();
    for (remaining, direction) in [
        (36, GapDirection::Down),
        (26, GapDirection::Up),
        (16, GapDirection::Down),
        (6, GapDirection::Down),
    ] {
        let gap = controls(&frame).remove(0);
        assert!(gap.up && gap.down);
        assert_eq!(gap.id, id);
        assert_eq!(gap.remaining, remaining);
        source.expand_gap(&reveal(&gap, direction)).unwrap();
        assert_eq!(source.append_start(), 2);
        frame = source_frame(&source);
    }
    let mut context = Vec::new();
    source
        .render("source", |element, _| {
            if let SourceDiffElement::Row(row) = element
                && row.kind() == RowKind::Context
            {
                context.push((
                    row.group_index,
                    row.old_coordinate().unwrap().line,
                    row.new_coordinate().unwrap().line,
                    row.text.as_str().to_owned(),
                ));
            }
            Ok(())
        })
        .unwrap();
    assert_eq!(
        context,
        (1..=36)
            .map(|line| (
                usize::from(line > 26),
                line - 1,
                line,
                format!("line {line}")
            ))
            .collect::<Vec<_>>()
    );
    while source.more() {
        let start = source.append_start();
        source.demand(one).unwrap();
        let (overlap, append) = source.render_from("source", start, |_, _| Ok(())).unwrap();
        frame.truncate(frame.len() - overlap);
        frame.extend(append);
        assert_eq!(frame, source_frame(&source));
    }
    let gap = controls(&frame).remove(0);
    assert_eq!(gap.remaining, 11);
    source
        .expand_gap(&reveal(&gap, GapDirection::Down))
        .unwrap();
    let last = controls(&source_frame(&source)).remove(0);
    assert_eq!(last.remaining, 1);
    source.expand_gap(&reveal(&last, GapDirection::Up)).unwrap();
    assert!(controls(&source_frame(&source)).is_empty());
    assert_eq!(groups, source.full_groups().cloned().collect::<Vec<_>>());
}

#[test]
fn narrow_gap_controls_preserve_spacing_as_the_count_shrinks() {
    use forge_buffer::identity::BlockId;
    use forge_diff_view::blocks::gap_block;
    for (remaining, up, down, expected) in [
        (19, true, true, "↑ 19 ↓"),
        (9, true, true, "↑ 9 ↓"),
        (10, true, false, "↑ 10"),
        (1, false, true, "↓ 1"),
    ] {
        let gap = DiffGap {
            row: 0,
            id: "context".into(),
            remaining,
            up,
            down,
        };
        let bar = gap_block(BlockId("bar".into()), gap, 4).unwrap();
        let text = bar.metadata.gutter[0]
            .chunk
            .iter()
            .map(|chunk| chunk.text.as_str())
            .collect::<String>();
        assert_eq!(text.trim(), expected);
        assert_eq!(text.chars().count(), 8);
    }
}

#[tokio::test]
async fn declaration_gap_is_scoped_to_the_open_body_and_the_exact_comparison() {
    use forge_diff::DiffVisibility;
    use forge_diff_view::source_diff::{SourceDiffElement, SourceDiffView};
    use forge_diff_view::view::{DiffPresentation, DiffViewOptions};
    let old = format!(
        "pub fn demo() {{\n    first();\n{}    last();\n}}\n",
        "    same();\n".repeat(20)
    );
    let new = old.replace("first", "upper").replace("last", "lower");
    let (diff, before, after) = analysis(SyntaxLanguage::Rust, &old, &new).await;
    let mut full = SourceDiffView::new(diff, Some(before), Some(after), Default::default());
    let limits = ChunkLimits::default();
    full.demand(limits).unwrap();
    let full_gap = controls(&source_frame(&full))
        .into_iter()
        .find(|gap| gap.up && gap.down)
        .unwrap();
    let mut semantic = full
        .reconfigure(DiffViewOptions {
            presentation: DiffPresentation::Semantic,
            visibility: DiffVisibility::All,
            ..Default::default()
        })
        .unwrap();
    semantic.demand(limits).unwrap();
    let mut identity = String::new();
    semantic
        .render("source", |element, _| {
            if let SourceDiffElement::Declaration(signature) = element {
                identity.clone_from(&signature.identity);
            }
            Ok(())
        })
        .unwrap();
    semantic.declaration(&identity, true, limits).unwrap();
    assert!(
        semantic
            .expand_gap(&reveal(&full_gap, GapDirection::Down))
            .is_err()
    );
    let gap = controls(&source_frame(&semantic)).remove(0);
    // Both views show three unchanged context lines on each side of the gap.
    assert_eq!(gap.remaining, 14);
    semantic
        .expand_gap(&reveal(&gap, GapDirection::Up))
        .unwrap();
    let partial = source_frame(&semantic);
    let gap = controls(&partial).remove(0);
    assert_eq!(gap.remaining, 4);
    semantic.declaration(&identity, false, limits).unwrap();
    assert!(
        semantic
            .expand_gap(&reveal(&gap, GapDirection::Down))
            .is_err()
    );
    semantic.declaration(&identity, true, limits).unwrap();
    assert_eq!(source_frame(&semantic), partial);
    semantic
        .expand_gap(&reveal(&gap, GapDirection::Down))
        .unwrap();
    assert!(controls(&source_frame(&semantic)).is_empty());
    let restored = semantic.reconfigure(DiffViewOptions::default()).unwrap();
    assert_eq!(source_frame(&restored), source_frame(&full));
    let (diff, before, after) =
        analysis(SyntaxLanguage::Rust, &old, &new.replace("upper", "other")).await;
    let mut successor = full.replace_source(diff, Some(before), Some(after));
    successor.demand(limits).unwrap();
    assert!(
        successor
            .expand_gap(&reveal(&full_gap, GapDirection::Down))
            .is_err()
    );
}

#[tokio::test]
async fn full_gap_excludes_an_unrelated_declaration_between_edits() {
    use forge_diff_view::source_diff::SourceDiffView;
    let old = format!(
        "pub fn first() {{ old(); }}\n{}pub fn unrelated() {{}}\n{}pub fn last() {{ old(); }}\n",
        "\n".repeat(14),
        "\n".repeat(14)
    );
    let new = old.replace("old", "new");
    let (diff, before, after) = analysis(SyntaxLanguage::Rust, &old, &new).await;
    let mut full = SourceDiffView::new(diff, Some(before), Some(after), Default::default());
    full.demand(ChunkLimits::default()).unwrap();
    let frame = source_frame(&full);
    assert!(controls(&frame).is_empty());
}

#[tokio::test]
async fn public_gaps_do_not_bridge_filtered_edits_or_unchanged_private_bodies() {
    use forge_diff::DiffVisibility;
    use forge_diff_view::source_diff::SourceDiffView;
    use forge_diff_view::view::{DiffPresentation, DiffViewOptions};
    let old = format!(
        "pub fn first() {{ old(); }}\n{}fn hidden() {{ secret(); }}\n{}pub fn last() {{ old(); }}\n",
        "\n".repeat(14),
        "\n".repeat(14)
    );
    for new in [
        old.replace("old", "new"),
        old.replace("old", "new").replace("secret", "private"),
    ] {
        let (diff, before, after) = analysis(SyntaxLanguage::Rust, &old, &new).await;
        let mut public = SourceDiffView::new(diff, Some(before), Some(after), Default::default())
            .reconfigure(DiffViewOptions {
                presentation: DiffPresentation::Full,
                visibility: DiffVisibility::Public,
                ..Default::default()
            })
            .unwrap();
        public.demand(ChunkLimits::default()).unwrap();
        let frame = source_frame(&public);
        assert_eq!(
            frame
                .iter()
                .filter(|block| block.text.row(0).is_some_and(|row| row.contains("new();")))
                .count(),
            2
        );
        assert!(controls(&frame).is_empty());
    }
}

#[tokio::test]
async fn paired_rows_keep_both_sides_of_the_multiline_assertion() {
    use forge_diff_view::source_diff::SourceDiffView;

    let old = "assert_eq!(\n    heading.metadata.fold[0].collapsed_suffix.as_deref(),\n    Some(\" … 1 change }\")\n);\n";
    let new = "assert!(heading.metadata.fold[0].closed);\nassert_eq!(heading.metadata.fold[0].collapsed_suffix, None);\n";
    let (diff, _, _) = analysis(SyntaxLanguage::Rust, old, new).await;
    let mut source_view = SourceDiffView::new(diff, None, None, Default::default());
    while source_view.more() {
        source_view
            .demand(ChunkLimits {
                rows: 1,
                ..Default::default()
            })
            .unwrap();
    }
    let frame = source_frame(&source_view);
    let signs: Vec<_> = frame
        .iter()
        .flat_map(|block| &block.metadata.gutter)
        .flat_map(|gutter| &gutter.chunk)
        .map(|chunk| chunk.text.as_str())
        .filter(|text| matches!(*text, "+" | "-" | "~"))
        .collect();
    assert_eq!(signs, ["-", "~", "-", "+", "~"]);
    let closing = frame
        .iter()
        .find(|block| block.text.row(0) == Some(");"))
        .unwrap();
    assert_eq!(
        closing.metadata.gutter[0].chunk[0].capture,
        "ForgeInlineDeleteLineNr"
    );
    assert_eq!(closing.metadata.gutter[0].chunk[4].text, " ");
    assert!(closing.metadata.visible_decoration.iter().any(|mark| {
        mark.capture == "ForgeInlineRemovedText"
            && mark.range.start.column == 0
            && mark.range.end.column == 2
    }));
}

#[tokio::test]
async fn standalone_delimiters_and_blank_lines_keep_filter_identity_without_bands() {
    use forge_diff_view::source_diff::SourceDiffView;
    let source = " \t \n\n  })  ,\n  ;\n  !\n  +\n  // comment\n  trackingNumber,\n";
    for (old, new, number, emphasis, sign) in [
        ("", source, "ForgeInlineAddLineNr", "ForgeInlineAddBg", "+"),
        (
            source,
            "",
            "ForgeInlineDeleteLineNr",
            "ForgeInlineRemovedText",
            "-",
        ),
    ] {
        let (diff, _, _) = analysis(SyntaxLanguage::Typescript, old, new).await;
        let mut view =
            SourceDiffView::new(diff, None, None, Default::default()).with_inline_replacements();
        view.demand(ChunkLimits::default()).unwrap();
        let frame = source_frame(&view);
        for (line, text) in source.lines().enumerate() {
            let row = frame
                .iter()
                .find(|block| block.text.row(0) == Some(text))
                .unwrap();
            let gutter = &row.metadata.gutter[0].chunk;
            if line >= 4 {
                assert_eq!(gutter[4].text, sign, "{text:?}");
                continue;
            }
            assert_eq!(gutter[4].text, " ", "{text:?}");
            assert!(gutter.iter().any(|chunk| chunk.capture == number));
            assert!(row.metadata.decoration.is_empty());
            let marks = row
                .metadata
                .visible_decoration
                .iter()
                .map(|mark| {
                    assert_eq!(mark.capture, emphasis);
                    &text[mark.range.start.column..mark.range.end.column]
                })
                .collect::<Vec<_>>();
            assert_eq!(marks, text.split_whitespace().collect::<Vec<_>>());
        }
    }
}

#[tokio::test]
async fn structural_reflow_preserves_existing_properties_and_return() {
    use forge_diff_view::source_diff::SourceDiffView;
    let old = "events.push({ orderId: id, warehouse: shipment.warehouse })\nconst separator = true\nif (events.length === 0) return structuredClone(latest)\n";
    let new = "events.push({\n  orderId: id,\n  warehouse: shipment.warehouse,\n  trackingNumber,\n})\nconst separator = true\nif (events.length === 0) {\n  return structuredClone(latest)\n}\n";
    let (diff, before, after) = analysis(SyntaxLanguage::Typescript, old, new).await;
    let mut source_view = SourceDiffView::new(diff, Some(before), Some(after), Default::default())
        .with_inline_replacements()
        .reconfigure(forge_diff_view::view::DiffViewOptions {
            tree_sitter_diff: true,
            ..Default::default()
        })
        .unwrap();
    while source_view.more() {
        source_view
            .demand(ChunkLimits {
                rows: 1,
                ..Default::default()
            })
            .unwrap();
    }
    let frame = source_frame(&source_view);
    let mut additions = Vec::new();
    let mut highlights = Vec::new();
    for block in &frame {
        let Some(text) = block.text.row(0) else {
            continue;
        };
        for chunk in block.metadata.gutter.iter().flat_map(|mark| &mark.chunk) {
            assert_ne!(chunk.capture, "ForgeInlineRemovedText", "{text}");
            assert!(!matches!(chunk.text.as_str(), "-" | "~"), "{text}");
            if chunk.text == "+" {
                additions.push(text.trim());
            }
        }
        for mark in &block.metadata.visible_decoration {
            if mark.capture == "ForgeInlineAddBg" {
                highlights.push(&text[mark.range.start.column..mark.range.end.column]);
            }
        }
    }
    assert_eq!(additions, ["trackingNumber,"]);
    assert_eq!(highlights, [",", "{", "}"]);
}

#[tokio::test]
async fn structural_destructuring_preserves_identifiers_in_the_result() {
    let old = "const tracking = new Map(approvals.map((entry) => [entry.warehouse, entry.trackingNumber]))\n";
    let new = "const tracking = new Map(approvals.map(({ warehouse, trackingNumber }) => [warehouse, trackingNumber]))\n";
    let (diff, _, _) = analysis(SyntaxLanguage::Typescript, old, new).await;
    let rows = diff.structural_rows(0, false).unwrap();
    let deleted: Vec<_> = rows[1]
        .inline
        .as_ref()
        .unwrap()
        .iter()
        .map(|part| (part.text.as_str(), part.column))
        .collect();
    assert_eq!(
        deleted,
        [
            ("entry", new.find('{').unwrap()),
            ("entry.", new.rfind("warehouse").unwrap()),
            ("entry.", new.rfind("trackingNumber").unwrap()),
        ]
    );
    let added: Vec<_> = rows[1]
        .spans
        .iter()
        .map(|span| &new[span.clone()])
        .collect();
    assert_eq!(added, ["{ warehouse, trackingNumber }"]);
}

#[tokio::test]
async fn reflowed_named_fields_are_modified_even_without_an_old_line_number() {
    use forge_diff_view::{source_diff::SourceDiffView, view::DiffViewOptions};
    let old = "fn tint() {\n    paint(red, blue, gold);\n}\n";
    let new = "fn tint() {\n    paint(Palette {\n        base: red,\n        accent: blue,\n        gold,\n    });\n}\n";
    let (diff, before, after) = analysis(SyntaxLanguage::Rust, old, new).await;
    for hide_delimiter_changes in [false, true] {
        let mut view = SourceDiffView::new(
            diff.clone(),
            Some(before.clone()),
            Some(after.clone()),
            Default::default(),
        )
        .with_inline_replacements()
        .reconfigure(DiffViewOptions {
            tree_sitter_diff: true,
            hide_delimiter_changes,
            ..Default::default()
        })
        .unwrap();
        while view.more() {
            view.demand(ChunkLimits::default()).unwrap();
        }
        let frame = source_frame(&view);
        for (line, name) in [
            ("        base: red,", "base"),
            ("        accent: blue,", "accent"),
        ] {
            let row = source_row(&frame, line);
            assert!(
                row.metadata
                    .source_anchor
                    .as_ref()
                    .unwrap()
                    .before
                    .is_none()
            );
            assert_eq!(row.metadata.gutter[0].chunk[4].text, "~", "{line}");
            assert!(
                row.metadata
                    .decoration
                    .iter()
                    .any(|d| d.capture == "ForgeModifyBg")
            );
            assert!(inline_changes(row).1.concat().contains(name));
        }
        assert_eq!(
            source_row(&frame, "        gold,").metadata.gutter[0].chunk[4].text,
            " "
        );
    }
}

#[tokio::test]
async fn meaningful_one_sided_edits_mark_the_existing_row_modified() {
    let old = "for (const { warehouse, slot, route } of candidates()) {\n  visit(warehouse, slot, route)\n}\n";
    let new = old.replace("slot, route }", "slot, route, departures }");
    for (before, after, added) in [(old, new.as_str(), true), (new.as_str(), old, false)] {
        let frame = inline_frame(SyntaxLanguage::Typescript, before, after).await;
        let row = source_row(&frame, after.lines().next().unwrap());
        assert_eq!(row.metadata.gutter[0].chunk[4].text, "~");
        assert!(
            row.metadata
                .decoration
                .iter()
                .any(|mark| mark.capture == "ForgeModifyBg")
        );
        let (removed, inserted) = inline_changes(row);
        let changed = if added { inserted } else { removed };
        assert!(changed.iter().any(|text| text.contains("departures")));
    }
}

#[tokio::test]
async fn delimiter_substitutions_are_quiet_but_operator_substitutions_are_modified() {
    use forge_diff_view::source_diff::SourceDiffView;
    let old = "const value = [item]\nconst ready = count > 1\n";
    let new = "const value = (item)\nconst ready = count < 1\n";
    let (diff, _, _) = analysis(SyntaxLanguage::Typescript, old, new).await;
    let mut view =
        SourceDiffView::new(diff, None, None, Default::default()).with_inline_replacements();
    view.demand(ChunkLimits::default()).unwrap();
    let frame = source_frame(&view);
    let row = |text| {
        frame
            .iter()
            .find(|block| block.text.row(0) == Some(text))
            .unwrap()
    };
    let value = row("const value = (item)");
    assert_eq!(value.metadata.gutter[0].chunk[4].text, " ");
    assert_eq!(
        value.metadata.gutter[0].chunk[0].capture,
        "ForgeInlineModifyLineNr"
    );
    assert!(value.metadata.decoration.is_empty());
    assert_eq!(
        value
            .metadata
            .visible_decoration
            .iter()
            .filter(|mark| mark.capture == "ForgeInlineAddBg")
            .count(),
        2
    );
    assert_eq!(
        row("const ready = count < 1").metadata.gutter[0].chunk[4].text,
        "~"
    );
}

#[tokio::test]
async fn rust_closure_reflow_preserves_a_unicode_binding_suffix() {
    let short = "let précédent_pickup = slots.fold(now, |latest, slot| latest.max(slot.date));\n";
    let long = "let final_pickup = slots.fold(now, |latest, slot| {\n    let pickup = calendar.lookup(slot);\n    latest.max(pickup.cutoff)\n});\n";
    let frame = inline_frame(SyntaxLanguage::Rust, short, long).await;
    let first = frame
        .iter()
        .find(|b| b.text.row(0) == long.lines().next())
        .unwrap();
    assert_eq!(first.metadata.gutter[0].chunk[4].text, "~");
    assert_eq!(first.metadata.gutter[1].chunk[0].text, "précédent");
    assert_eq!(first.metadata.gutter[1].position.column, 4);
    assert!(
        first
            .metadata
            .visible_decoration
            .iter()
            .any(|mark| mark.capture == "ForgeInlineAddBg"
                && mark.range.start.column == 4
                && mark.range.end.column == 9)
    );
    assert!(!frame.iter().any(|b| b.text.row(0) == short.lines().next()));
}

#[tokio::test]
async fn wrapping_an_inner_argument_preserves_the_rest_of_a_call_chain() {
    let rust = "let pitch = reed.tune(&note, 5, rest).await.finish();";
    let ts = "const tile = board.place(glyph, 3).seal();";
    for (language, old, argument, wrapper, removed) in [
        (SyntaxLanguage::Rust, rust, "&note", "Tone::of(note)", "&"),
        (
            SyntaxLanguage::Typescript,
            ts,
            "glyph",
            "Stamp.of(glyph)",
            "",
        ),
    ] {
        let new = old.replace(argument, wrapper);
        let frame = inline_frame(language, old, &new).await;
        let (deletions, insertions) = inline_changes(source_row(&frame, &new));
        assert_eq!(deletions.concat(), removed);
        assert_eq!(
            insertions,
            [
                wrapper.split_once('(').unwrap().0.to_owned() + "(",
                ")".into()
            ]
        );
    }
}

#[tokio::test]
async fn different_receiver_chains_do_not_match_on_the_same_final_method() {
    let old = "const color = brush.mix(pigment).dry();";
    for new in [old.replace("brush", "roller"), old.replace("mix", "stir")] {
        let frame = inline_frame(SyntaxLanguage::Typescript, old, &new).await;
        let (removed, added) = inline_changes(source_row(&frame, &new));
        assert_eq!(removed, ["brush.mix(pigment).dry()"]);
        assert_eq!(
            added.concat(),
            new.split_once(" = ").unwrap().1.trim_end_matches(';')
        );
    }
}

#[tokio::test]
async fn multiline_substitutions_and_ambiguous_callback_renames_keep_both_sources() {
    let long =
        "const finalPickup = slots.reduce((a, b) => {\n  return Math.max(a, b.cutoff)\n}, now)\n";
    for old in [
        "const finalPickup = slots.reduce((x, y) => {\n  return Math.max(x, y.date)\n}, yesterday)\n",
        "const lastPickup = slots.reduce((a, b) => Math.max(a, b.date), now)\nconst firstPickup = slots.reduce((a, b) => Math.min(a, b.date), now)\n",
        "const lastPickup = slots.reduce((x, y) => Math.max(x, y.date), now)\n",
    ] {
        let frame = inline_frame(SyntaxLanguage::Typescript, old, long).await;
        assert!(
            frame
                .iter()
                .any(|block| block.text.row(0) == old.lines().next()),
            "{old}"
        );
        assert!(
            frame
                .iter()
                .any(|block| block.text.row(0) == long.lines().next())
        );
    }
}

#[tokio::test]
async fn renamed_reducer_distributes_single_line_changes_across_new_rows() {
    let short = "const lastPickup = plan.slots.reduce((latest, slot) => Math.max(latest, Date.parse(slot.date)), now)\n";
    let long = "const finalPickup = plan.slots.reduce((latest, slot) => {\n  const pickup = CarrierCalendar.pickup(slot.date, slot.cutoffHour, request.service)\n  return Math.max(latest, pickup.cutoff)\n}, now)\n";
    for (old, new) in [(short, long), (long, short)] {
        let frame = inline_frame(SyntaxLanguage::Typescript, old, new).await;
        let mut actual = Vec::new();
        for block in &frame {
            let Some(text) = block.text.row(0) else {
                continue;
            };
            let Some(gutter) = block.metadata.gutter.first() else {
                continue;
            };
            let (removed, added) = inline_changes(block);
            actual.push((text, gutter.chunk[4].text.as_str(), removed, added));
        }
        let parts = long.lines().collect::<Vec<_>>();
        if old == short {
            assert_eq!(
                actual,
                vec![
                    (parts[0], "~", vec!["last"], vec!["final", "{"]),
                    (parts[1], "+", vec![], vec![]),
                    (
                        parts[2],
                        "~",
                        vec!["Date.parse(slot.date)"],
                        vec!["return", "pickup.cutoff"]
                    ),
                    (parts[3], " ", vec![], vec!["}"]),
                ]
            );
        } else {
            assert_eq!(
                actual,
                vec![
                    (parts[1], "-", vec![], vec![]),
                    (
                        short.trim(),
                        "~",
                        vec!["final", "{", "return", "pickup.cutoff", "}"],
                        vec!["last", "Date.parse(slot.date)"]
                    ),
                ]
            );
        }
    }
}

#[tokio::test]
async fn rename_references_follow_the_reflowed_reducer_across_hunks() {
    let old = "function checkout() {\n  const lastPickup = plan.slots.reduce((latest, slot) => Math.max(latest, Date.parse(slot.date)), now)\n  const order = {\n    id,\n    request,\n    quote,\n    ...plan,\n    shipments,\n    expiresAt: lastPickup + hold,\n  }\n}\n";
    let new = "function checkout() {\n  const finalPickup = plan.slots.reduce((latest, slot) => {\n    const pickup = CarrierCalendar.pickup(slot.date, slot.cutoffHour, request.service)\n    return Math.max(latest, pickup.cutoff)\n  }, now)\n  const order = {\n    id,\n    request,\n    quote,\n    ...plan,\n    shipments,\n    reservedAt: now,\n    expiresAt: finalPickup + hold,\n  }\n}\n";
    let frame = hidden_reference_frame(SyntaxLanguage::Typescript, old, new).await;
    assert_changed(
        &frame,
        "  const finalPickup = plan.slots.reduce((latest, slot) => {",
    );
    assert_changed(&frame, "    return Math.max(latest, pickup.cutoff)");
    assert_changed(&frame, "    reservedAt: now,");
    assert_neutral_reference(
        &frame,
        "    expiresAt: lastPickup + hold,",
        "    expiresAt: finalPickup + hold,",
    );
}

#[tokio::test]
async fn rename_references_are_optional_when_reconfiguring_a_retained_view() {
    use forge_diff_view::{source_diff::SourceDiffView, view::DiffViewOptions};
    let old = "function total(price: number) {\n  return price * 2\n}\n";
    let new = old.replace("price", "cost");
    let (diff, before, after) = analysis(SyntaxLanguage::Typescript, old, &new).await;
    let mut view = SourceDiffView::new(diff, Some(before), Some(after), Default::default())
        .with_inline_replacements();
    for hide_rename_references in [true, false, true] {
        view = view
            .reconfigure(DiffViewOptions {
                tree_sitter_diff: true,
                hide_rename_references,
                ..Default::default()
            })
            .unwrap();
        view.demand(ChunkLimits::default()).unwrap();
        let frame = source_frame(&view);
        assert_changed(&frame, "function total(cost: number) {");
        if hide_rename_references {
            assert_neutral_reference(&frame, "  return price * 2", "  return cost * 2");
        } else {
            assert_changed(&frame, "  return cost * 2");
        }
    }
}

#[tokio::test]
async fn rename_references_leave_other_substitutions_on_the_same_row_visible() {
    let old = "fn total(items: &[u8]) -> usize {\n    let count = items.len();\n    record(count);\n    let total = count + 1;\n    total\n}\n";
    let new = "fn total(items: &[u8]) -> usize {\n    let size = items.len();\n    record(size);\n    let total = size + 2;\n    total\n}\n";
    let frame = hidden_reference_frame(SyntaxLanguage::Rust, old, new).await;
    assert_changed(&frame, "    let size = items.len();");
    assert_neutral_reference(&frame, "    record(count);", "    record(size);");
    let (removed, added) = inline_changes(source_row(&frame, "    let total = size + 2;"));
    assert_eq!(removed, ["1"]);
    assert_eq!(added, ["2"]);
}

#[tokio::test]
async fn rename_references_cover_typescript_types_and_constructors() {
    for (declaration, reference) in [
        (
            "interface Shipment { id: number }",
            "function inspect(value: Shipment) {}",
        ),
        (
            "type Shipment = string",
            "function read(): Shipment { return 'id' }",
        ),
        (
            "enum Shipment { Ready, Sent }",
            "const state = Shipment.Ready",
        ),
        ("class Shipment { id = 1 }", "const order = new Shipment()"),
    ] {
        let old = format!("{declaration}\n{reference}\n");
        let new = old.replace("Shipment", "Delivery");
        let frame = hidden_reference_frame(SyntaxLanguage::Typescript, &old, &new).await;
        assert_changed(&frame, &declaration.replace("Shipment", "Delivery"));
        assert_neutral_reference(
            &frame,
            reference,
            &reference.replace("Shipment", "Delivery"),
        );
    }
}

#[tokio::test]
async fn rename_references_cover_rust_types_and_qualified_variants() {
    for (declaration, reference) in [
        (
            "struct Shipment { id: u64 }",
            "fn inspect(value: Shipment) {}",
        ),
        ("type Shipment = u64;", "fn read() -> Shipment { 1 }"),
        (
            "trait Shipment { fn send(&self); }",
            "fn send(value: &dyn Shipment) {}",
        ),
        (
            "enum Shipment { Ready, Sent }",
            "const STATE: Shipment = Shipment::Ready;",
        ),
    ] {
        let old = format!("{declaration}\n{reference}\n");
        let new = old.replace("Shipment", "Delivery");
        let frame = hidden_reference_frame(SyntaxLanguage::Rust, &old, &new).await;
        assert_changed(&frame, &declaration.replace("Shipment", "Delivery"));
        assert_neutral_reference(
            &frame,
            reference,
            &reference.replace("Shipment", "Delivery"),
        );
    }
}

#[tokio::test]
async fn rename_references_resolve_generic_parameters_inside_their_owner() {
    let old = "struct Package<Item> {\n    item: Item,\n}\n";
    let new = "struct Package<Value> {\n    item: Value,\n}\n";
    let frame = hidden_reference_frame(SyntaxLanguage::Rust, old, new).await;
    assert_changed(&frame, "struct Package<Value> {");
    assert_neutral_reference(&frame, "    item: Item,", "    item: Value,");
}

#[tokio::test]
async fn rename_references_follow_free_functions_and_methods_on_their_own_receiver() {
    for (language, old, reference) in [
        (
            SyntaxLanguage::Typescript,
            "function prepare() { return 1 }\nconst result = prepare()\n",
            "const result = prepare()",
        ),
        (
            SyntaxLanguage::Rust,
            "fn prepare() -> usize { 1 }\nfn run() {\n    let result = prepare();\n}\n",
            "    let result = prepare();",
        ),
        (
            SyntaxLanguage::Typescript,
            "class Service {\n  prepare() { return 1 }\n  run() {\n    return this.prepare()\n  }\n}\n",
            "    return this.prepare()",
        ),
        (
            SyntaxLanguage::Rust,
            "struct Service;\nimpl Service {\n    fn prepare(&self) {}\n    fn run(&self) {\n        self.prepare();\n    }\n}\n",
            "        self.prepare();",
        ),
    ] {
        let new = old.replace("prepare", "calculate");
        let frame = hidden_reference_frame(language, old, &new).await;
        let declaration = new.lines().find(|line| line.contains("calculate")).unwrap();
        assert_changed(&frame, declaration);
        assert_neutral_reference(
            &frame,
            reference,
            &reference.replace("prepare", "calculate"),
        );
    }
}

#[tokio::test]
async fn a_different_receiver_keeps_the_selector_edit_visible() {
    let old = "package sensors\ntype Probe struct{}\ntype Meter struct{}\nfunc (p Probe) Read() int { return 0 }\nfunc measure(m Meter) int {\n    return m.Read()\n}\n";
    let new = old.replace("Read", "Sample");
    let frame = hidden_reference_frame(SyntaxLanguage::Go, old, &new).await;
    assert_changed(&frame, "    return m.Sample()");
}

#[tokio::test]
async fn rename_references_preserve_property_names_literals_and_shadowed_uses() {
    let old = "const previous = 42\nreport(previous)\nconst data = { previous }\nreport('previous')\nreport(order.previous)\nfunction select(previous, current) {\n  return previous\n}\n";
    let new = "const current = 42\nreport(current)\nconst data = { current }\nreport('current')\nreport(order.current)\nfunction select(previous, current) {\n  return current\n}\n";
    let frame = hidden_reference_frame(SyntaxLanguage::Typescript, old, new).await;
    assert_neutral_reference(&frame, "report(previous)", "report(current)");
    assert_changed(&frame, "const data = { current }");
    assert_changed(&frame, "report('current')");
    assert_changed(&frame, "report(order.current)");
    assert_changed(&frame, "  return current");
}

#[tokio::test]
async fn rename_references_do_not_guess_between_identical_function_bodies() {
    let old =
        "function first() { return 1 }\nfunction second() { return 1 }\nconst value = first()\n";
    let new =
        "function left() { return 1 }\nfunction right() { return 1 }\nconst value = right()\n";
    let frame = hidden_reference_frame(SyntaxLanguage::Typescript, old, new).await;
    assert_changed(&frame, "const value = right()");
}

#[tokio::test]
async fn rename_references_respect_destructured_parameters() {
    let old =
        "const count = 1\nrecord(count)\nfunction read({ count, size }) {\n  return count\n}\n";
    let new = "const size = 1\nrecord(size)\nfunction read({ count, size }) {\n  return size\n}\n";
    let frame = hidden_reference_frame(SyntaxLanguage::Typescript, old, new).await;
    assert_neutral_reference(&frame, "record(count)", "record(size)");
    assert_changed(&frame, "  return size");
}

#[tokio::test]
async fn rename_references_keep_independent_scopes_separate() {
    let old = "function first(value: number) {\n  return value + 1\n}\nfunction second(value: number) {\n  return value + 2\n}\n";
    let new = "function first(price: number) {\n  return price + 1\n}\nfunction second(cost: number) {\n  return cost + 2\n}\n";
    let frame = hidden_reference_frame(SyntaxLanguage::Typescript, old, new).await;
    assert_neutral_reference(&frame, "  return value + 1", "  return price + 1");
    assert_neutral_reference(&frame, "  return value + 2", "  return cost + 2");
}

#[tokio::test]
async fn rename_references_follow_explicitly_qualified_variants_and_fields() {
    use SyntaxLanguage::{Rust, Typescript};
    for (language, scope, usage) in [
        (
            Typescript,
            "enum Status { Queued, Done }",
            "const ready = Status.Queued",
        ),
        (
            Rust,
            "enum Status { Queued, Done }",
            "const READY: Status = Status::Queued;",
        ),
        (
            Typescript,
            "interface Status { Queued: number }\nfunction count(state: Status) {",
            "  return state.Queued",
        ),
        (
            Rust,
            "struct Status { Queued: usize }\nimpl Status {\n  fn count(&self) -> usize {",
            "    self.Queued",
        ),
    ] {
        let closing = "}\n".repeat(scope.matches('{').count() - scope.matches('}').count());
        let old = format!("{scope}\n{usage}\n{closing}");
        let new = old.replace("Queued", "Pending");
        let frame = hidden_reference_frame(language, &old, &new).await;
        assert_changed(
            &frame,
            &scope.lines().next().unwrap().replace("Queued", "Pending"),
        );
        assert_neutral_reference(&frame, usage, &usage.replace("Queued", "Pending"));
    }
}

#[tokio::test]
async fn rename_references_handle_recursive_types_without_masking_the_declaration() {
    let old = "interface Branch { next?: Branch }\nfunction visit(node: Branch) {}\n";
    let new = old.replace("Branch", "Tree");
    let frame = hidden_reference_frame(SyntaxLanguage::Typescript, old, &new).await;
    assert_changed(&frame, "interface Tree { next?: Tree }");
    assert_neutral_reference(
        &frame,
        "function visit(node: Branch) {}",
        "function visit(node: Tree) {}",
    );
}

#[tokio::test]
async fn rename_references_respect_type_and_value_namespaces() {
    let old = "type Key = string\nconst Key = 2\nfunction lookup(id: Key) {\n  return Key + 1\n}\n";
    let new = "type Id = string\nconst Key = 2\nfunction lookup(id: Id) {\n  return Id + 1\n}\n";
    let frame = hidden_reference_frame(SyntaxLanguage::Typescript, old, new).await;
    assert_neutral_reference(
        &frame,
        "function lookup(id: Key) {",
        "function lookup(id: Id) {",
    );
    assert_changed(&frame, "  return Id + 1");
}

#[tokio::test]
async fn rename_references_keep_reordered_arguments_and_new_captures_visible() {
    let old = "const base = 1\nconst rate = 2\nsend(base, rate)\nfunction f(price: number) {\n  return base + price\n}\n";
    let new = "const price = 1\nconst tax = 2\nsend(tax, price)\nfunction f(price: number) {\n  return price + price\n}\n";
    let frame = hidden_reference_frame(SyntaxLanguage::Typescript, old, new).await;
    assert_changed(&frame, "send(tax, price)");
    assert_changed(&frame, "  return price + price");
}

#[tokio::test]
async fn rename_references_leave_rust_shorthand_and_macros_visible() {
    let old = "fn ship() {\n    let quantity = 1;\n    send(quantity);\n    log!(quantity);\n    let item = Item { quantity };\n}\n";
    let new = old.replace("quantity", "amount");
    let frame = hidden_reference_frame(SyntaxLanguage::Rust, old, &new).await;
    assert_neutral_reference(&frame, "    send(quantity);", "    send(amount);");
    assert_changed(&frame, "    log!(amount);");
    assert_changed(&frame, "    let item = Item { amount };");
}

#[tokio::test]
async fn rename_references_keep_byte_offsets_around_repeated_unicode_uses() {
    let old = "const coût = 3\nrecord(coût, 10, coût, 20)\n";
    let new = "const price = 3\nrecord(price, 11, price, 25)\n";
    let frame = hidden_reference_frame(SyntaxLanguage::Typescript, old, new).await;
    let (red, green) = inline_changes(source_row(&frame, "record(price, 11, price, 25)"));
    assert_eq!(red, ["10", "20"]);
    assert_eq!(green, ["11", "25"]);
}

fn source_row<'a>(frame: &'a [BufferBlock], text: &str) -> &'a BufferBlock {
    frame
        .iter()
        .find(|block| block.text.row(0) == Some(text))
        .unwrap_or_else(|| panic!("missing row {text:?}"))
}

fn inline_changes(block: &BufferBlock) -> (Vec<&str>, Vec<&str>) {
    let text = block.text.row(0).unwrap();
    let removed = block
        .metadata
        .gutter
        .iter()
        .filter(|g| g.chunk[0].capture == "ForgeInlineRemovedText")
        .map(|g| g.chunk[0].text.as_str())
        .collect();
    let added = block
        .metadata
        .visible_decoration
        .iter()
        .filter(|m| m.capture == "ForgeInlineAddBg")
        .map(|m| &text[m.range.start.column..m.range.end.column])
        .collect();
    (removed, added)
}

fn assert_changed(frame: &[BufferBlock], text: &str) {
    let row = source_row(frame, text);
    let (removed, added) = inline_changes(row);
    assert!(
        row.metadata.gutter[0].chunk[4].text != " " || !removed.is_empty() || !added.is_empty(),
        "expected a visible change in {text:?}"
    );
}

fn assert_neutral_reference(frame: &[BufferBlock], old: &str, new: &str) {
    let row = source_row(frame, new);
    assert!(
        !frame.iter().any(|block| block.text.row(0) == Some(old)),
        "unexpected old row {old:?}"
    );
    assert_eq!(row.metadata.gutter[0].chunk[4].text, " ", "{new}");
    assert!(row.metadata.decoration.is_empty(), "{new}");
    assert_eq!(inline_changes(row), (vec![], vec![]), "{new}");
}

#[tokio::test]
async fn full_diff_marks_imports_on_both_sides_without_hiding_neighboring_code() {
    let rows = inline_frame(
        SyntaxLanguage::Typescript,
        "import { removed } from './old'\nconst keep = 1\n",
        "import {\n  added,\n  other,\n} from './new'\nconst keep = 2\n",
    )
    .await;
    for text in ["  added,", "  other,", "} from './new'"] {
        assert!(source_row(&rows, text).metadata.import_row);
    }
    assert!(!source_row(&rows, "const keep = 2").metadata.import_row);
    let rows = inline_frame(
        SyntaxLanguage::Rust,
        "// item dependency\nuse crate::item;\nfn run() {}\n",
        "fn run() {}\n",
    )
    .await;
    assert!(source_row(&rows, "use crate::item;").metadata.import_row);
    assert!(source_row(&rows, "// item dependency").metadata.import_row);
}

#[tokio::test]
async fn import_queries_select_only_literal_dependency_bindings() {
    for (language, source) in [
        (
            SyntaxLanguage::Javascript,
            "const x = require('x');\nconst y = require(name);\nfunction nested() {\n  const z = require('z');\n}\n",
        ),
        (
            SyntaxLanguage::Lua,
            "local x = require('x')\nlocal y = require(name)\nlocal function nested()\n  local z = require('z')\nend\n",
        ),
    ] {
        let (_, _, syntax) = analysis(language, "", source).await;
        assert_eq!(syntax.outline().import.as_slice(), &[0..1]);
    }
}

#[tokio::test]
async fn documented_exports_hide_as_complete_types_in_full_and_semantic_diffs() {
    use forge_diff_view::source_diff::SourceDiffView;
    use forge_diff_view::view::{DiffPresentation, DiffViewOptions};
    let source = "/** Source variants. */\nexport type Source =\n  | 'direct'\n  | 'portal';\n/** Request fields. */\nexport interface Request {\n  id: number;\n}\nexport function run() {}\n";
    let (diff, old, new) = analysis(SyntaxLanguage::Typescript, "", source).await;
    for presentation in [DiffPresentation::Full, DiffPresentation::Semantic] {
        let mut view = SourceDiffView::new(
            diff.clone(),
            Some(old.clone()),
            Some(new.clone()),
            Default::default(),
        )
        .reconfigure(DiffViewOptions {
            presentation,
            ..Default::default()
        })
        .unwrap();
        view.demand(ChunkLimits::default()).unwrap();
        let frame = source_frame(&view);
        let remaining: Vec<_> = frame
            .iter()
            .filter(|b| b.metadata.source_anchor.is_some())
            .filter(|b| !b.metadata.type_row)
            .flat_map(|b| b.text.wire_rows())
            .collect();
        assert!(
            remaining.iter().any(|s| s.contains("function run")),
            "{remaining:?}"
        );
        assert!(
            !remaining.iter().any(|s| s.contains("/**")
                || s.contains("export type")
                || s.contains("export interface")
                || s.contains("'portal'")),
            "{remaining:?}"
        );
    }
}

#[tokio::test]
async fn full_diff_groups_attached_import_comments_in_a_new_file() {
    let rows = inline_frame(
        SyntaxLanguage::Typescript,
        "",
        "// File header\n\n// Palette\nimport './inks'\n\n/* Utilities */\n// Palette.tools\nimport './brushes'\n\n// Public API\nexport const value = 1\n",
    )
    .await;
    for text in ["// Palette", "/* Utilities */", "// Palette.tools"] {
        assert!(source_row(&rows, text).metadata.import_row, "{text}");
    }
    for text in ["// File header", "// Public API", "export const value = 1"] {
        assert!(!source_row(&rows, text).metadata.import_row, "{text}");
    }
    let blank_rows: Vec<_> = rows
        .iter()
        .filter(|row| row.metadata.source_anchor.is_some() && row.text.row(0) == Some(""))
        .map(|row| row.metadata.import_row)
        .collect();
    assert_eq!(blank_rows, [false, true, false]);
}

async fn inline_frame(
    language: SyntaxLanguage,
    old: &str,
    new: &str,
) -> Vec<forge_buffer::block::BufferBlock> {
    source_frame(&inline_view(language, old, new).await)
}

async fn inline_view(
    language: SyntaxLanguage,
    old: &str,
    new: &str,
) -> forge_diff_view::source_diff::SourceDiffView {
    configured_view(language, old, new, false).await
}

async fn hidden_reference_frame(
    language: SyntaxLanguage,
    old: &str,
    new: &str,
) -> Vec<forge_buffer::block::BufferBlock> {
    source_frame(&configured_view(language, old, new, true).await)
}

async fn configured_view(
    language: SyntaxLanguage,
    old: &str,
    new: &str,
    hide_rename_references: bool,
) -> forge_diff_view::source_diff::SourceDiffView {
    use forge_diff_view::{source_diff::SourceDiffView, view::DiffViewOptions};
    let (diff, before, after) = analysis(language, old, new).await;
    let mut view = SourceDiffView::new(diff, Some(before), Some(after), Default::default())
        .with_inline_replacements()
        .reconfigure(DiffViewOptions {
            tree_sitter_diff: true,
            hide_rename_references,
            ..Default::default()
        })
        .unwrap();
    while view.more() {
        view.demand(ChunkLimits {
            rows: 1,
            ..Default::default()
        })
        .unwrap();
    }
    view
}

#[tokio::test]
async fn parameter_edit_keeps_method_header_and_marks_skipped_context() {
    let old = "class Oven {\n  /** Baking notes.\n   * Use a cold tray.\n   */\n  bake(\n    loaf: Dough,\n    heat: Heat,\n  ) {\n    warm();\n    grease();\n    dust();\n    rest();\n    score();\n    serve();\n  }\n}\n";
    let new = old
        .replace("loaf: Dough", "loaf: Rye")
        .replace("    serve();", "    glaze();\n    serve();");
    let old = old.replace(
        "bake(\n    loaf: Dough,\n    heat: Heat,\n  )",
        "bake(loaf: Dough, heat: Heat)",
    );
    let (diff, before, after) = analysis(SyntaxLanguage::Typescript, &old, &new).await;
    let mut view = forge_diff_view::source_diff::SourceDiffView::new(
        diff,
        Some(before),
        Some(after),
        Default::default(),
    )
    .with_inline_replacements()
    .reconfigure(forge_diff_view::view::DiffViewOptions {
        tree_sitter_diff: true,
        filters: Some(forge_diff_view::source_filter::SourceFilters {
            imports: true,
            ..Default::default()
        }),
        ..Default::default()
    })
    .unwrap();
    while view.more() {
        view.demand(ChunkLimits {
            rows: 1,
            ..Default::default()
        })
        .unwrap();
    }
    let frame = source_frame(&view);
    let header = frame
        .iter()
        .position(|b| b.text.row(0) == Some("  bake("))
        .unwrap();
    let parameter = frame
        .iter()
        .position(|b| b.text.row(0) == Some("    loaf: Rye,"))
        .unwrap();
    let body = frame
        .iter()
        .position(|b| b.text.row(0) == Some("    glaze();"))
        .unwrap();
    assert!(header < parameter);
    assert!(
        frame[parameter..body]
            .iter()
            .any(|b| !b.metadata.gaps.is_empty()),
        "{:?}",
        frame
            .iter()
            .filter_map(|b| b.text.row(0))
            .collect::<Vec<_>>()
    );
}

#[tokio::test]
async fn expanded_strike_requires_only_a_verified_removed_wrapper() {
    for (old, new, expected) in [
        ("return (pitch);", "return pitch;", vec!["(", ")"]),
        ("return (pitch);", "return tone;", vec![]),
        ("return '[pitch]';", "return 'pitch';", vec![]),
    ] {
        let before = format!("function hum() {{\n  {old}\n}}\n");
        let after = format!("function hum() {{\n  {new}\n}}\n");
        let mut view = inline_view(SyntaxLanguage::Typescript, &before, &after).await;
        view.toggle_replacement(1).unwrap();
        let split = source_frame(&view);
        let text = format!("  {old}");
        let row = source_row(&split, &text);
        let strikes: Vec<_> = row
            .metadata
            .visible_decoration
            .iter()
            .filter(|m| m.capture == "ForgeInlineRemovedText")
            .map(|m| &text[m.range.start.column..m.range.end.column])
            .collect();
        assert_eq!(strikes, expected);
    }
}

#[tokio::test]
async fn wrapping_a_parameter_type_highlights_only_the_added_wrapper() {
    let old = "fn play(\n    score: &Melody,\n) {}\n";
    let new = "fn play(\n    score: &Box<Melody>,\n) {}\n";
    use forge_diff_view::{source_diff::SourceDiffView, view::DiffViewOptions};
    let (diff, before, after) = analysis(SyntaxLanguage::Rust, old, new).await;
    for tree_sitter_diff in [false, true] {
        let mut view = SourceDiffView::new(
            diff.clone(),
            Some(before.clone()),
            Some(after.clone()),
            Default::default(),
        )
        .with_inline_replacements()
        .reconfigure(DiffViewOptions {
            tree_sitter_diff,
            hide_delimiter_changes: true,
            ..Default::default()
        })
        .unwrap();
        while view.more() {
            view.demand(ChunkLimits::default()).unwrap();
        }
        for split in [false, true] {
            if split {
                view.toggle_replacement(1).unwrap();
            }
            let frame = source_frame(&view);
            let row = source_row(&frame, "    score: &Box<Melody>,");
            assert_eq!(
                inline_changes(row).1.concat(),
                "Box<>",
                "{tree_sitter_diff}/{split}: {row:?}"
            );
        }
    }
}

#[tokio::test]
async fn expanded_replacements_paint_retained_edits_at_their_source_columns() {
    let old = "const tempo = ring(await tone, \"é\", low);\n";
    let new = "const tempo = ring(tone, \"é\", high);\n";
    let mut view = inline_view(SyntaxLanguage::Typescript, old, new).await;
    let merged = source_frame(&view);
    view.toggle_replacement(0).unwrap();
    let split = source_frame(&view);
    for (line, capture, expected) in [
        (old, "ForgeInlineDeleteBg", vec!["await", "low"]),
        (new, "ForgeInlineAddBg", vec!["high"]),
    ] {
        let row = source_row(&split, line.trim_end());
        assert!(
            row.metadata
                .visible_decoration
                .iter()
                .all(|mark| mark.capture != "ForgeInlineRemovedText")
        );
        let highlighted: Vec<_> = row
            .metadata
            .visible_decoration
            .iter()
            .filter(|mark| mark.capture == capture)
            .map(|mark| line[mark.range.start.column..mark.range.end.column].trim())
            .collect();
        assert_eq!(highlighted, expected);
        assert!(
            inline_changes(row).0.is_empty(),
            "split rows must not echo virtual deletions"
        );
    }
    view.toggle_replacement(0).unwrap();
    assert_eq!(source_frame(&view), merged);
}

#[tokio::test]
async fn expanded_callback_closer_is_an_old_source_line_not_an_inline_deletion() {
    for (old, new) in [
        (
            "const badge = engrave(metal, () => {\n  polish(metal);\n  return stamp(metal);\n});\n",
            "const badge = engrave(metal);\n",
        ),
        (
            "const prize = new Ribbon(silk, () => {\n  const shade = pick(silk);\n  return loom.tie(shade);\n});\n",
            "const prize = await spool.tie(shade);\n",
        ),
    ] {
        let mut view = inline_view(SyntaxLanguage::Typescript, old, new).await;
        let combined = source_frame(&view);
        view.toggle_replacement(0).unwrap();
        let split = source_frame(&view);
        let closer = source_row(&split, "});");
        assert_eq!(closer.metadata.gutter[0].chunk[4].text, "-");
        assert!(
            closer
                .metadata
                .decoration
                .iter()
                .any(|d| d.capture == "ForgeDeleteBg")
        );
        assert!(
            !closer
                .metadata
                .visible_decoration
                .iter()
                .any(|d| d.capture == "ForgeInlineRemovedText")
        );
        view.toggle_replacement(0).unwrap();
        assert_eq!(source_frame(&view), combined);
    }
}

#[tokio::test]
async fn split_replacement_restores_original_source_lines_above_the_addition() {
    let old = "const stream = query(\n  files,\n  signal\n)\n";
    let new = "const stream = query(dataset, lifetime)\n";
    let mut view = inline_view(SyntaxLanguage::Typescript, old, new).await;
    let combined = source_frame(&view);
    let target = &source_row(&combined, new.trim_end()).id;
    view.toggle_replacement(0).unwrap();
    let split = source_frame(&view);
    let rows: Vec<_> = split
        .iter()
        .filter(|row| row.metadata.replacement_target.as_ref() == Some(target))
        .collect();
    assert_eq!(
        rows.iter()
            .filter_map(|row| row.text.row(0))
            .collect::<Vec<_>>(),
        old.lines().chain(new.lines()).collect::<Vec<_>>()
    );
    for (line, row) in rows[..4].iter().enumerate() {
        let anchor = row.metadata.source_anchor.as_ref().unwrap();
        assert_eq!(anchor.before, Some(line..line + 1));
        assert!(anchor.after.is_none());
    }
    assert_eq!(&rows[4].id, target);
    assert!(
        rows[4]
            .metadata
            .source_anchor
            .as_ref()
            .unwrap()
            .before
            .is_none()
    );
    view.toggle_replacement(0).unwrap();
    assert_eq!(source_frame(&view), combined);
}

#[tokio::test]
async fn reflowed_signatures_publish_each_preserved_return_once() {
    let rust_multi = "impl Kite {\n  pub async fn launch(\n    paper: Sheet,\n    reel: Spool,\n  ) -> Result<Kite> {\n    fold(paper);\n    fly()\n  }\n}\n";
    let rust_single = "impl Kite {\n  pub async fn launch(kit: Supplies) -> Result<Kite> {\n    fold(kit);\n    fly()\n  }\n}\n";
    let ts_multi = "function launch(\n  paper: Sheet,\n  reel: Spool,\n): Result<Kite> {\n  fold(paper);\n  return fly();\n}\n";
    let ts_single =
        "function launch(kit: Supplies): Result<Kite> {\n  fold(kit);\n  return fly();\n}\n";
    for (language, multi, single) in [
        (SyntaxLanguage::Rust, rust_multi, rust_single),
        (SyntaxLanguage::Typescript, ts_multi, ts_single),
    ] {
        for (old, new) in [(multi, single), (single, multi)] {
            let frame = inline_frame(language, old, new).await;
            let mut occurrences = 0;
            for block in &frame {
                let Some(text) = block.text.row(0) else {
                    continue;
                };
                let (removed, added) = inline_changes(block);
                occurrences += text.matches("Result<Kite>").count();
                occurrences += removed.concat().matches("Result<Kite>").count();
                assert!(!added.concat().contains("Result<Kite>"));
            }
            assert_eq!(occurrences, 1, "{language:?}: {old}");
        }
    }
}

#[tokio::test]
async fn partial_signature_matches_keep_deletions_below_the_function_and_pair_the_return() {
    let old = "export async function arrangeChorus(\n  sheet: Songbook | nil,\n  score: Omit<Medley, \"solos\">,\n): Promise<Medley> {\n  if (score.tempo && score.voices) {\n    return score;\n  }\n  return score;\n}\n";
    let new = "/** Arrange a chorus. */\nexport function arrangeChorus(\n  sheet: Hymnal | nil,\n  score: Pick<Medley, \"meter\" | \"voices\">,\n): Medley {\n  for (const note of sheet.cues) {\n    play(note);\n  }\n  return score;\n}\n";
    let frame = inline_frame(SyntaxLanguage::Typescript, old, new).await;
    let rows: Vec<_> = frame.iter().filter_map(|b| b.text.row(0)).collect();
    let pos = |text| rows.iter().position(|row| *row == text).unwrap();
    assert!(
        pos("export function arrangeChorus(") < pos("  if (score.tempo && score.voices) {"),
        "{rows:?}"
    );
    let returns = source_row(&frame, "): Medley {");
    let (removed, _) = inline_changes(returns);
    assert_eq!(removed.concat(), "Promise<>");
}

#[tokio::test]
async fn reindented_modified_assignment_highlights_code_not_the_old_indent() {
    let old = "function tint() {\n  if (wet) {\n    banner.hue = dye.hue;\n  }\n}\n";
    let new = "function tint() {\n  banner.hue = dye.hue ?? undefined;\n}\n";
    let frame = inline_frame(SyntaxLanguage::Typescript, old, new).await;
    let row = source_row(&frame, "  banner.hue = dye.hue ?? undefined;");
    let (removed, added) = inline_changes(row);
    assert!(
        removed.iter().all(|text| !text.trim().is_empty()),
        "{removed:?}"
    );
    assert!(
        added.iter().any(|text| text.contains("undefined")),
        "{added:?}"
    );
    assert_eq!(row.metadata.gutter[0].chunk[4].text, "~");
}

#[tokio::test]
async fn reindented_block_comments_keep_their_relative_layout() {
    let comment = "/**\n * Count the bells.\n *\n *     ring();\n */";
    let source = |indent: &str| {
        format!(
            "class Clock {{\n{}\n  chimes(): number;\n}}\n",
            comment
                .lines()
                .map(|line| format!("{indent}{line}"))
                .collect::<Vec<_>>()
                .join("\n")
        )
    };
    let old = source("  ");
    let new = source("    ");
    let frame = inline_frame(SyntaxLanguage::Typescript, &old, &new).await;
    for line in comment.lines() {
        let rows: Vec<_> = frame
            .iter()
            .filter(|row| {
                row.text
                    .row(0)
                    .is_some_and(|text| text.trim_start() == line.trim_start())
            })
            .collect();
        assert_eq!(rows.len(), 1, "{line}");
        assert_eq!(rows[0].text.row(0).unwrap(), format!("    {line}"));
        assert_eq!(rows[0].metadata.gutter[0].chunk[4].text.trim(), "");
    }
    let edited = new.replace("*     ring", "*   ring");
    let frame = inline_frame(SyntaxLanguage::Typescript, &old, &edited).await;
    assert!(
        frame
            .iter()
            .filter(|row| row.text.row(0).is_some_and(|s| s.contains("ring();")))
            .any(|row| !row.metadata.gutter[0].chunk[4].text.trim().is_empty())
    );
}

#[tokio::test]
async fn rust_struct_field_rename_keeps_the_value_inline() {
    let before = "fn menu() -> Menu {\n    Menu {\n        soup_ready: serve_soup,\n        price: 4,\n    }\n}\n";
    let after = before.replace("soup_ready:", "on_soup_ready:");
    let frame = inline_frame(SyntaxLanguage::Rust, before, &after).await;
    let row = source_row(&frame, "        on_soup_ready: serve_soup,");
    assert_eq!(
        inline_changes(row),
        (vec!["soup_ready"], vec!["on_soup_ready"])
    );
}

#[tokio::test]
async fn renamed_callback_properties_emphasize_only_the_keys() {
    let before = "const choir = {\n  ...stage.cues,\n  adjustLowerPitch: tuneReed,\n  tempoChanged: (beat, bar) => conductor.signal(beat, bar),\n};\n";
    let after = before
        .replace("adjustLowerPitch:", "adjustPitch:")
        .replace("tempoChanged:", "onTempoChange:");
    let frame = inline_frame(SyntaxLanguage::Typescript, before, &after).await;
    for (old, new) in [
        ("adjustLowerPitch", "adjustPitch"),
        ("tempoChanged", "onTempoChange"),
    ] {
        let line = after
            .lines()
            .find(|line| line.trim_start().starts_with(new))
            .unwrap();
        assert_eq!(
            inline_changes(source_row(&frame, line)),
            (vec![old], vec![new])
        );
    }
}

#[tokio::test]
async fn call_closer_follows_the_matched_call_not_the_removed_argument() {
    let old = "function brew() {\n  return kettle.fill(\n    leaves,\n    {\n      flavor,\n    },\n  );\n}\n";
    let new =
        "function brew() {\n  return kettle.fill({\n    blend: leaves,\n    flavor,\n  });\n}\n";
    for (callee, matched) in [("kettle.fill", true), ("kettle.pour", false)] {
        let frame = inline_frame(
            SyntaxLanguage::Typescript,
            old,
            &new.replace("kettle.fill", callee),
        )
        .await;
        let closing = source_row(&frame, "  });");
        assert_eq!(
            frame.iter().any(|b| b.text.row(0) == Some("  );")),
            !matched
        );
        if matched {
            assert_eq!(inline_changes(closing), (vec![], vec!["}"]));
            let closer = source_row(&frame, "    },");
            assert_eq!(closer.metadata.gutter[0].chunk[4].text.trim(), "");
            assert!(
                closer
                    .metadata
                    .visible_decoration
                    .iter()
                    .any(|mark| mark.capture == "ForgeInlineRemovedText"
                        && mark.range.start.column == 4
                        && mark.range.end.column == 6)
            );
        }
    }
}

#[tokio::test]
async fn splitting_a_wrapper_separates_its_shared_closer_but_not_its_nested_object() {
    let old = "function sow() {\n  return plant(\n    choose(seeds),\n    {\n      soil: {\n        mulch,\n      },\n    },\n    season,\n  );\n}\n";
    let new = "function sow() {\n\n  return plant({\n    crop: buy(bulbs),\n    bed: {\n      soil: {\n        mulch,\n      },\n    },\n    season,\n  });\n}\n";
    let mut view = inline_view(SyntaxLanguage::Typescript, old, new).await;
    let merged = source_frame(&view);
    view.toggle_replacement(4).unwrap();
    let split = source_frame(&view);
    let sides = |text| {
        split
            .iter()
            .filter(|row| row.text.row(0) == Some(text))
            .map(|row| {
                let anchor = row.metadata.source_anchor.as_ref().unwrap();
                (anchor.before.clone(), anchor.after.clone())
            })
            .collect::<Vec<_>>()
    };
    assert_eq!(sides("    {"), [(Some(3..4), None)]);
    assert_eq!(sides("    bed: {"), [(None, Some(4..5))]);
    assert_eq!(sides("    },"), [(Some(7..8), None), (None, Some(8..9))]);
    assert_eq!(sides("      },"), [(Some(6..7), Some(7..8))]);
    let opener = &source_row(&split, "    bed: {").id;
    for row in split.iter().filter(|row| row.text.row(0) == Some("    },")) {
        assert_eq!(row.metadata.replacement_target.as_ref(), Some(opener));
        assert_eq!(row.metadata.gutter[0].chunk[4].text.trim(), "");
    }
    view.toggle_replacement(4).unwrap();
    assert_eq!(source_frame(&view), merged);
}

#[tokio::test]
async fn splitting_a_changed_call_closer_separates_its_shared_opener() {
    let old = "fn read() {\n    let value = lookup(\n        key,\n    ).unwrap_or_else(|| default_value(10));\n}\n";
    let new = old.replace("default_value(10)", "default_value(20)");
    let mut view = inline_view(SyntaxLanguage::Rust, old, &new).await;
    let merged = source_frame(&view);
    view.toggle_replacement(3).unwrap();
    let split = source_frame(&view);
    let anchors: Vec<_> = split
        .iter()
        .filter(|row| row.text.row(0) == Some("    let value = lookup("))
        .map(|row| row.metadata.source_anchor.as_ref().unwrap())
        .map(|anchor| (anchor.before.clone(), anchor.after.clone()))
        .collect();
    assert_eq!(anchors, [(Some(1..2), None), (None, Some(1..2))]);
    view.toggle_replacement(3).unwrap();
    assert_eq!(source_frame(&view), merged);
}

#[tokio::test]
async fn field_opener_is_not_duplicated_when_the_previous_argument_has_no_match() {
    let old = "function bake() {\n  return mix(\n    sift(flour),\n    {\n      ...pantry.spices,\n    },\n    heat,\n  );\n}\n";
    let new = "function bake() {\n  return mix({\n    filling: peel(pears),\n    seasoning: {\n      ...pantry.spices,\n    },\n    heat,\n  });\n}\n";
    let frame = inline_frame(SyntaxLanguage::Typescript, old, new).await;

    for (line, marker) in [
        ("    sift(flour),", "-"),
        ("    filling: peel(pears),", "+"),
    ] {
        assert_eq!(
            source_row(&frame, line).metadata.gutter[0].chunk[4].text,
            marker
        );
    }
    assert_eq!(
        inline_changes(source_row(&frame, "  return mix({")),
        (vec![], vec!["{"])
    );
    assert_eq!(
        inline_changes(source_row(&frame, "    seasoning: {")),
        (vec![], vec!["seasoning: "])
    );
    assert!(!frame.iter().any(|block| block.text.row(0) == Some("    {")));
    assert_eq!(
        frame
            .iter()
            .filter(|block| block.text.row(0) == Some("    },"))
            .count(),
        1
    );
}

#[tokio::test]
async fn reindented_shorthand_fields_render_once_after_unwrapping_an_argument() {
    let old = "function bake() {\n  return mix(\n    sift(flour),\n    {\n      ...spices,\n      grindFine: grind,\n    },\n    {\n      filling,\n      garnish: fresh ? mint : driedMint,\n      glaze,\n      topping,\n    },\n  );\n}\n";
    let new = "function bake() {\n  return mix({\n    dough: sift(flour),\n    seasoning: {\n      ...spices,\n      grindFinely: grind,\n    },\n    filling,\n    garnish: fresh ? mint : driedMint,\n    glaze,\n    topping,\n  });\n}\n";
    let frame = inline_frame(SyntaxLanguage::Typescript, old, new).await;
    for field in ["filling,", "glaze,"] {
        let rows: Vec<_> = frame
            .iter()
            .filter(|row| {
                row.text
                    .row(0)
                    .is_some_and(|text| text.trim_start() == field)
            })
            .collect();
        assert_eq!(rows.len(), 1, "{field}");
        assert_eq!(rows[0].text.row(0).unwrap(), format!("    {field}"));
        assert!(
            rows[0]
                .metadata
                .gutter
                .iter()
                .flat_map(|g| &g.chunk)
                .all(|chunk| !matches!(chunk.text.trim(), "-" | "+" | "~"))
        );
    }
    for (line, prefix) in [
        ("    dough: sift(flour),", "dough: "),
        ("    seasoning: {", "seasoning: "),
    ] {
        assert_eq!(
            inline_changes(source_row(&frame, line)),
            (vec![], vec![prefix])
        );
    }
    let reversed = inline_frame(SyntaxLanguage::Typescript, new, old).await;
    assert_eq!(
        inline_changes(source_row(&reversed, "    sift(flour),")),
        (vec!["dough: "], vec![])
    );
}

#[tokio::test]
async fn reindented_assignment_uses_only_the_output_indentation() {
    let statement = "banner.hue = dye.hue ?? undefined;";
    let guarded = format!("function tint() {{\n  if (wet) {{\n    {statement}\n  }}\n}}\n");
    let plain = format!("function tint() {{\n  {statement}\n}}\n");
    for (old, new, indent) in [(&guarded, &plain, "  "), (&plain, &guarded, "    ")] {
        let frame = inline_frame(SyntaxLanguage::Typescript, old, new).await;
        let row = source_row(&frame, &format!("{indent}{statement}"));
        assert!(
            row.metadata
                .gutter
                .iter()
                .flat_map(|g| &g.chunk)
                .all(|c| { c.text.trim() != "~" && c.capture != "ForgeInlineRemovedText" }),
            "{:?}",
            row.metadata.gutter
        );
        assert_eq!(
            frame
                .iter()
                .filter(|b| b.text.row(0).is_some_and(|s| s.trim_start() == statement))
                .count(),
            1
        );
    }
}

#[tokio::test]
async fn mixed_replacement_closers_follow_their_actual_openers() {
    let original = "if (!field) {\n  throw new Error(\n    'missing',\n  );\n}\n";
    let replacement = "reportFailure();\n";
    for (old, new, sign) in [(original, replacement, "-"), (replacement, original, "+")] {
        let frame = inline_frame(SyntaxLanguage::Typescript, old, new).await;
        for text in ["  );", "}"] {
            let block = source_row(&frame, text);
            assert_eq!(block.metadata.gutter[0].chunk[4].text, sign, "{text}");
            assert!(!block.metadata.decoration.is_empty());
        }
    }
}

#[tokio::test]
async fn removing_the_only_field_edit_hides_its_class_in_either_presentation() {
    use forge_diff_view::{
        source_diff::SourceDiffView,
        source_filter::SourceFilters,
        view::{DiffPresentation, DiffViewOptions},
    };
    let old = "export class Gone {\n  fileId: number;\n}\n\nexport class Kept {}\n";
    let new = "export class Gone {\n}\n\nexport class Kept {}\nexport const added = 1;\n";
    let (diff, before, after) = analysis(SyntaxLanguage::Typescript, old, new).await;
    for presentation in [DiffPresentation::Full, DiffPresentation::Semantic] {
        let mut view = SourceDiffView::new(
            diff.clone(),
            Some(before.clone()),
            Some(after.clone()),
            Default::default(),
        )
        .reconfigure(DiffViewOptions {
            presentation,
            filters: Some(SourceFilters {
                deletes: true,
                ..Default::default()
            }),
            ..Default::default()
        })
        .unwrap();
        while view.more() {
            view.demand(ChunkLimits::default()).unwrap();
        }
        let frame = source_frame(&view);
        let rows: Vec<_> = frame.iter().flat_map(|b| b.text.wire_rows()).collect();
        assert!(rows.iter().any(|s| s.contains("added")), "{rows:?}");
        assert!(
            !rows
                .iter()
                .any(|s| s.contains("Gone") || s.contains("fileId")),
            "{rows:?}"
        );
    }
}

#[tokio::test]
async fn whole_callback_delimiters_follow_the_changed_body() {
    use forge_diff_view::{source_diff::SourceDiffView, view::DiffViewOptions};
    let callback = "const handoffs = waiting.map((shipment) => {\n  if (slot.date > CarrierCalendar.dateKey(now)) {\n    throw Error()\n  }\n  return shipment.id\n})\n";
    let call = "const handoffs = this.prepareHandoffs(current, waiting, now)\n";
    for other in [call, ""] {
        for (old, new, sign) in [(callback, other, "-"), (other, callback, "+")] {
            let (diff, before, after) = analysis(SyntaxLanguage::Typescript, old, new).await;
            let mut view = SourceDiffView::new(diff, Some(before), Some(after), Default::default())
                .with_inline_replacements()
                .reconfigure(DiffViewOptions {
                    tree_sitter_diff: true,
                    ..Default::default()
                })
                .unwrap();
            while view.more() {
                view.demand(ChunkLimits {
                    rows: 1,
                    ..Default::default()
                })
                .unwrap();
            }
            let frame = source_frame(&view);
            if other == call {
                for (source, sign) in [(old, "-"), (new, "+")] {
                    let declaration = frame
                        .iter()
                        .find(|block| block.text.row(0) == source.lines().next())
                        .expect("separate declaration for each side");
                    assert_eq!(declaration.metadata.gutter[0].chunk[4].text, sign);
                    assert_eq!(declaration.metadata.gutter.len(), 1, "no virtual deletion");
                }
            }
            for text in [
                "  if (slot.date > CarrierCalendar.dateKey(now)) {",
                "  }",
                "})",
            ] {
                let row = frame
                    .iter()
                    .find(|block| block.text.row(0) == Some(text))
                    .unwrap_or_else(|| panic!("missing {text} for {sign} against {other:?}"));
                assert_eq!(
                    row.metadata.gutter[0].chunk[4].text, sign,
                    "{text} against {other:?}"
                );
                assert!(!row.metadata.decoration.is_empty());
                assert!(
                    !row.metadata
                        .visible_decoration
                        .iter()
                        .any(|mark| mark.capture.starts_with("ForgeInline"))
                );
            }
        }
    }
}

#[tokio::test]
async fn hidden_delimiter_emphasis_preserves_hunks_and_content_changes() {
    use forge_diff_view::{source_diff::SourceDiffView, view::DiffViewOptions};
    for (old, new) in [
        ("send(item)\n", "send(item,)\n"),
        ("send(item,)\n", "send(item)\n"),
        ("if (ok) return item\n", "if (ok) {\n  return item\n}\n"),
        ("send({ id })\n", "send({\n  id,\n  trackingNumber,\n})\n"),
    ] {
        let (diff, before, after) = analysis(SyntaxLanguage::Typescript, old, new).await;
        let mut view = SourceDiffView::new(diff, Some(before), Some(after), Default::default())
            .with_inline_replacements()
            .reconfigure(DiffViewOptions {
                tree_sitter_diff: true,
                hide_delimiter_changes: true,
                ..Default::default()
            })
            .unwrap();
        view.demand(ChunkLimits::default()).unwrap();
        let frame = source_frame(&view);
        assert!(
            frame
                .iter()
                .any(|block| block.text.row(0).is_some_and(|text| text.starts_with("@@")))
        );
        for line in new.lines() {
            let row = frame
                .iter()
                .find(|block| block.text.row(0) == Some(line))
                .unwrap();
            assert_eq!(
                row.metadata.gutter[0].chunk[4].text,
                if line.contains("trackingNumber") {
                    "+"
                } else {
                    " "
                }
            );
            assert_eq!(row.metadata.gutter.len(), 1);
            assert!(
                !row.metadata
                    .visible_decoration
                    .iter()
                    .any(|mark| mark.capture == "ForgeInlineAddBg"),
                "{line}"
            );
        }
    }
}

#[tokio::test]
async fn blank_runs_inherit_only_enclosing_additions_or_deletions() {
    use forge_diff_view::{source_diff::SourceDiffView, view::DiffViewOptions};
    let body = "\nif (ok) {\n  send()\n}\n\n  \t\nfinish()\n\n";
    for (old, new, sign) in [(body, "", "-"), ("", body, "+")] {
        let (diff, before, after) = analysis(SyntaxLanguage::Typescript, old, new).await;
        for hide_delimiter_changes in [false, true] {
            let mut view = SourceDiffView::new(
                diff.clone(),
                Some(before.clone()),
                Some(after.clone()),
                Default::default(),
            )
            .with_inline_replacements()
            .reconfigure(DiffViewOptions {
                tree_sitter_diff: true,
                hide_delimiter_changes,
                ..Default::default()
            })
            .unwrap();
            while view.more() {
                view.demand(ChunkLimits {
                    rows: 1,
                    ..Default::default()
                })
                .unwrap();
            }
            let frame = source_frame(&view);
            let blanks = frame
                .iter()
                .filter(|block| block.text.row(0).is_some_and(|text| text.trim().is_empty()))
                .map(|block| {
                    (
                        block.metadata.gutter[0].chunk[4].text.as_str(),
                        !block.metadata.decoration.is_empty(),
                    )
                })
                .collect::<Vec<_>>();
            assert_eq!(
                blanks,
                [(" ", false), (sign, true), (sign, true), (" ", false)]
            );
        }
    }
}

fn source_frame(
    source_view: &forge_diff_view::source_diff::SourceDiffView,
) -> Vec<forge_buffer::block::BufferBlock> {
    let block = source_view.render("source", |_, _| Ok(())).unwrap();
    forge_buffer::document::BufferDocument::new(
        forge_buffer::identity::DocumentId("source-contract".into()),
        block.clone(),
    )
    .unwrap();
    block
}

#[tokio::test]
async fn semantic_tree_assigns_nested_edits_once_and_keeps_local_bindings_in_function_details() {
    use forge_diff::DiffVisibility;
    use forge_diff::SourceComparison;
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
    use forge_diff::DiffVisibility;
    use forge_diff::SourceComparison;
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

async fn highlighted_pair(
    language: SyntaxLanguage,
    old: &str,
    new: &str,
) -> (Arc<SourceAnalysis>, HighlightedSource, HighlightedSource) {
    let engine = SourceAnalysis::new(Arc::new(AnalysisPool::new(PoolLimits {
        workers: 1,
        jobs: 2,
    })));
    let request = |text: &str| ParseRequest {
        source: SourceVersion::new(text.as_bytes().to_vec(), Representation::Raw).unwrap(),
        language,
        priority: WorkPriority::Foreground,
        deadline: None,
    };
    let before = engine.analyze(request(old)).await.unwrap();
    let after = engine.analyze(request(new)).await.unwrap();
    (engine, before, after)
}

/// Scoped edits must also work when the input supplies no declaration boundaries.
async fn shared_hunk_analysis(
    old: &str,
    new: &str,
) -> (AnalysisHandle, HighlightedSource, HighlightedSource) {
    use forge_diff::{comparison::Input, engine::DiffEngine, source::PairId};
    use forge_syntax::workers::WorkBudget;

    let (_, before, after) = highlighted_pair(SyntaxLanguage::Rust, old, new).await;
    let source = DocumentPair::Both(before.source(), after.source());
    let diff =
        DiffEngine::analyze_inline(Input::Anchored(source, &[]), &WorkBudget::new(None)).unwrap();
    (diff.handle(PairId(0)).unwrap(), before, after)
}

async fn analysis(
    language: SyntaxLanguage,
    old: &str,
    new: &str,
) -> (AnalysisHandle, HighlightedSource, HighlightedSource) {
    let (engine, old, new) = highlighted_pair(language, old, new).await;
    let source = DocumentPair::Both(old.source().clone(), new.source().clone());
    let diff = forge_diff::engine::DiffEngine::new(
        Arc::new(forge_diff::cache::AnalysisStore::new(Default::default())),
        engine.clone(),
        engine.pool(),
    );
    (
        source
            .prepare(&diff, [Some(&old), Some(&new)])
            .analyze_one(WorkPriority::Visible)
            .await
            .unwrap(),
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
async fn forward_context_identifies_the_owner_of_a_modified_derive() {
    let old = "#[derive(Clone)]\nstruct Pixel {\n    red: u8,\n}\n";
    let new = old.replace("Clone", "Clone, Debug");
    let (diff, before, after) = analysis(SyntaxLanguage::Rust, old, &new).await;
    let mut cursor = DisplayCursor::new(diff, 3).with_syntax_context(Some(&before), Some(&after));
    let rows = drain(&mut cursor, 1);
    let context: Vec<_> = rows
        .iter()
        .filter(|row| row.raw_id.is_none())
        .map(|row| row.text.as_str())
        .collect();
    assert_eq!(context, ["struct Pixel {"]);
}

#[tokio::test]
async fn forward_context_does_not_follow_filtered_edits() {
    use forge_diff_view::{
        source_diff::SourceDiffView,
        source_filter::SourceFilters,
        view::{DiffPresentation, DiffViewOptions},
    };
    let old = "struct Pixel {}\n\nstruct Tint {}\n";
    let new = "// Invisible\nstruct Pixel {}\n\n#[derive(Default)]\nstruct Tint {}\n";
    let (diff, before, after) = analysis(SyntaxLanguage::Rust, old, new).await;
    let options = DiffViewOptions {
        presentation: DiffPresentation::Full,
        compact_context: false,
        filters: Some(SourceFilters {
            comments: true,
            ..Default::default()
        }),
        ..Default::default()
    };
    let mut view = SourceDiffView::new(diff, Some(before), Some(after), Default::default())
        .reconfigure(options)
        .unwrap();
    view.demand(ChunkLimits::default()).unwrap();
    let frame = source_frame(&view);
    let rows: Vec<_> = frame
        .iter()
        .flat_map(|block| block.text.wire_rows())
        .collect();
    assert!(rows.contains(&"struct Tint {}"), "{rows:?}");
    assert!(!rows.contains(&"struct Pixel {}"), "{rows:?}");
    assert!(!rows.contains(&"// Invisible"), "{rows:?}");
}

#[tokio::test]
async fn forward_context_follows_stacked_annotations_on_either_side() {
    let plain = "#[repr(C)]\npub struct Pixel {\n    red: u8,\n}\n";
    let annotated = format!("/// Packed color\n#[derive(Default)]\n{plain}");
    for (old, new) in [(plain, annotated.as_str()), (annotated.as_str(), plain)] {
        let (diff, before, after) = analysis(SyntaxLanguage::Rust, old, new).await;
        for size in [1, 64] {
            let mut cursor = DisplayCursor::new(diff.clone(), 3)
                .with_syntax_context(Some(&before), Some(&after));
            let rows = drain(&mut cursor, size);
            assert_eq!(
                rows.iter().map(|row| row.text.as_str()).collect::<Vec<_>>(),
                [
                    "/// Packed color",
                    "#[derive(Default)]",
                    "#[repr(C)]",
                    "pub struct Pixel {"
                ]
            );
        }
    }
}

#[tokio::test]
async fn forward_context_shares_the_opening_row_with_a_field_edit() {
    let old = "struct Pixel {\n    red: u8,\n}\n";
    let new = "#[derive(Default)]\nstruct Pixel {\n    green: u8,\n    red: u8,\n}\n";
    let (diff, before, after) = analysis(SyntaxLanguage::Rust, old, new).await;
    let mut cursor = DisplayCursor::new(diff, 3).with_syntax_context(Some(&before), Some(&after));
    let rows = drain(&mut cursor, 1);
    assert_eq!(
        rows.iter().map(|row| row.text.as_str()).collect::<Vec<_>>(),
        new.lines().collect::<Vec<_>>()
    );
}

#[tokio::test]
async fn object_property_changes_keep_the_binding_as_context() {
    let old = "const returnPolicy: Record<ReturnReason, ReturnPolicy> = {\n  unwanted: { days: 30, fee: retailRestockingFee },\n  damaged: { days: 14, fee: () => 0 },\n  incorrect: { days: 60, fee: () => 0 },\n}\n";
    let new = "const returnPolicy: Record<ReturnReason, ReturnPolicy> = {\n  damaged: { days: 21, fee: () => 0 },\n  unwanted: { days: 30, fee: retailRestockingFee },\n  incorrect: { days: 45, fee: () => 0 },\n}\n";
    let (diff, before, after) = analysis(SyntaxLanguage::Typescript, old, new).await;
    let mut cursor = DisplayCursor::new(diff, 3).with_syntax_context(Some(&before), Some(&after));
    let rows = drain(&mut cursor, 1);
    assert_eq!(
        rows.first().map(|row| row.text.as_str()),
        new.lines().next()
    );
}

#[tokio::test]
async fn semantic_alias_fields_preserve_existing_members() {
    use forge_diff_view::{
        source_diff::SourceDiffView,
        view::{DiffPresentation, DiffViewOptions},
    };
    for language in [SyntaxLanguage::Typescript, SyntaxLanguage::Tsx] {
        for (path, edits) in [
            (
                "tsx/generic_item",
                vec![(1, "T", "Row"), (2, "T", "Row"), (3, "T", "Row")],
            ),
            ("typescript/optional_notes", vec![(8, "", "?")]),
        ] {
            let input = forge_diff::test_support::fixture(path);
            // The component below the alias contains JSX. Exercise the same
            // standalone declaration in the plain TypeScript grammar.
            let source = |text: &str| match language {
                SyntaxLanguage::Typescript => {
                    text.split("\nexport function").next().unwrap().to_owned()
                }
                _ => text.to_owned(),
            };
            let before = source(&input.before);
            let after = source(&input.after);
            for (old, new, reverse) in [(&before, &after, false), (&after, &before, true)] {
                let (diff, left, right) = analysis(language, old, new).await;
                let mut view =
                    SourceDiffView::new(diff, Some(left), Some(right), Default::default())
                        .with_inline_replacements()
                        .reconfigure(DiffViewOptions {
                            presentation: DiffPresentation::Semantic,
                            tree_sitter_diff: true,
                            ..Default::default()
                        })
                        .unwrap();
                while view.more() {
                    view.demand(ChunkLimits::default()).unwrap();
                }
                let blocks = source_frame(&view);
                for &(line, from, to) in &edits {
                    let (from, to) = if reverse { (to, from) } else { (from, to) };
                    let text = new.lines().nth(line - 1).unwrap();
                    let (block, row) = blocks
                        .iter()
                        .find_map(|block| {
                            block
                                .text
                                .wire_rows()
                                .iter()
                                .position(|s| *s == text)
                                .map(|row| (block, row))
                        })
                        .unwrap();
                    let mut gutters = block
                        .metadata
                        .gutter
                        .iter()
                        .filter(|g| g.position.row == row);
                    let gutter = &gutters.find(|g| g.chunk.len() == 6).unwrap().chunk;
                    let number = line.to_string();
                    assert_eq!(
                        [
                            gutter[0].text.trim(),
                            gutter[2].text.trim(),
                            &gutter[4].text
                        ],
                        [number.as_str(), number.as_str(), "~"],
                        "{language:?} {text}"
                    );
                    let column = if to.is_empty() {
                        old.lines().nth(line - 1).unwrap().find(from).unwrap()
                    } else {
                        text.find(to).unwrap()
                    };
                    let removed = gutters
                        .filter(|g| g.chunk[0].capture == "ForgeInlineRemovedText")
                        .map(|g| (g.position.column, g.chunk[0].text.as_str()))
                        .collect::<Vec<_>>();
                    let added = block
                        .metadata
                        .visible_decoration
                        .iter()
                        .filter(|d| d.range.start.row == row && d.capture == "ForgeInlineAddBg")
                        .map(|d| {
                            (
                                d.range.start.column,
                                &text[d.range.start.column..d.range.end.column],
                            )
                        })
                        .collect::<Vec<_>>();
                    assert_eq!(
                        removed,
                        (!from.is_empty()).then_some((column, from)).as_slice(),
                        "{text}"
                    );
                    assert_eq!(
                        added,
                        (!to.is_empty()).then_some((column, to)).as_slice(),
                        "{text}"
                    );
                }
            }
        }
    }
}

#[tokio::test]
async fn field_changes_keep_their_typescript_alias_context() {
    for language in [SyntaxLanguage::Typescript, SyntaxLanguage::Tsx] {
        let original = "export type Candidate = {\n  id: string\n  route: Route\n  slot: Slot\n}\n\nexport type QuotedLine = OrderLine & {\n  product: Product\n  price: number\n  total: number\n}\n";
        let modified = original
            .replace("  slot: Slot", "  slot: Slot\n  departures: number")
            .replace(
                "  total: number",
                "  total: number\n  handling: Handling\n  taxExempt: boolean",
            );
        for (before, after) in [(original, modified.as_str()), (modified.as_str(), original)] {
            let (diff, old, new) = analysis(language, before, after).await;
            let mut cursor =
                DisplayCursor::new(diff, 3).with_syntax_context(Some(&old), Some(&new));
            let rows = drain(&mut cursor, 1);
            let boundaries = rows
                .iter()
                .map(|row| row.text.as_str())
                .filter(|text| {
                    text.starts_with("export type")
                        || *text == "}"
                        || text.contains("departures:")
                        || text.contains("handling:")
                        || text.contains("taxExempt:")
                })
                .collect::<Vec<_>>();
            assert_eq!(
                boundaries,
                [
                    "export type Candidate = {",
                    "  departures: number",
                    "}",
                    "export type QuotedLine = OrderLine & {",
                    "  handling: Handling",
                    "  taxExempt: boolean",
                    "}",
                ]
            );
        }
    }
}

#[tokio::test]
async fn signature_and_body_edits_share_one_context_boundary_across_pages() {
    let body = "        advance();\n".repeat(18);
    let old = format!(
        "impl Clock {{\n    fn tick(\n        &self,\n        step: u32,\n    ) {{\n{body}        notify();\n    }}\n}}\n"
    );
    let new = old
        .replace("        step:", "        offset: u32,\n        step:")
        .replace("        notify();", "        record();\n        notify();");
    let (diff, before, after) = analysis(SyntaxLanguage::Rust, &old, &new).await;
    let make_cursor =
        || DisplayCursor::new(diff.clone(), 3).with_syntax_context(Some(&before), Some(&after));
    let rows = drain(&mut make_cursor(), 1);
    assert_eq!(rows, drain(&mut make_cursor(), 128));
    assert!(rows.iter().any(|row| row.group_index == 1));
    for text in [
        "impl Clock {",
        "    fn tick(",
        "    ) {",
        "        record();",
        "    }",
        "}",
    ] {
        assert_eq!(
            rows.iter().filter(|row| row.text.as_str() == text).count(),
            1,
            "{text}"
        );
    }
    let lines: Vec<_> = rows
        .iter()
        .filter_map(|row| row.new_coordinate().map(|c| c.line))
        .collect();
    assert!(lines.windows(2).all(|pair| pair[0] < pair[1]), "{lines:?}");
}

#[tokio::test]
async fn hidden_later_edit_does_not_claim_the_visible_edits_closing_brace() {
    use forge_diff_view::{
        source_diff::SourceDiffView, source_filter::SourceFilters, view::DiffViewOptions,
    };
    let body = "    step();\n".repeat(18);
    let old =
        format!("fn walk() {{\n    start();\n{body}    finish();\n}}\nconst UNUSED: i32 = 0;\n");
    let new = format!("fn walk() {{\n    log();\n    start();\n{body}}}\n");
    let (diff, before, after) = analysis(SyntaxLanguage::Rust, &old, &new).await;
    let mut view = SourceDiffView::new(diff, Some(before), Some(after), Default::default())
        .with_inline_replacements()
        .into_reconfigured(DiffViewOptions {
            filters: Some(SourceFilters {
                deletes: true,
                ..Default::default()
            }),
            ..Default::default()
        })
        .unwrap();
    while view.more() {
        view.demand(ChunkLimits {
            rows: 1,
            ..Default::default()
        })
        .unwrap();
    }
    let frame = source_frame(&view);
    let rows: Vec<_> = frame.iter().filter_map(|block| block.text.row(0)).collect();
    assert!(
        rows.contains(&"    log();") && rows.contains(&"}"),
        "{rows:?}"
    );
    assert_eq!(
        rows.iter().filter(|row| row.contains("@@")).count(),
        1,
        "{rows:?}"
    );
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
            let rows = drain(&mut cursor, 1);
            assert_eq!(
                cursor.group(0).unwrap().raw_ids,
                raw[..3].iter().map(|hunk| hunk.id).collect::<Vec<_>>()
            );
            assert_eq!(cursor.group(1).unwrap().raw_ids, vec![raw[3].id]);
            assert!(cursor.group(2).is_none());
            assert_eq!(rows, drain(&mut make_cursor(), 256));
            assert_eq!(
                rows.iter()
                    .filter(|row| row.text.as_str() == header)
                    .count(),
                1
            );
            assert_eq!(
                rows.iter().filter(|row| row.text.as_str() == "}").count(),
                1
            );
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
