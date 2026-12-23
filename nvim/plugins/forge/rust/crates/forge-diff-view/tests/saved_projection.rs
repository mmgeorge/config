use forge_diff::source::DocumentPair;
use std::sync::Arc;

use forge_diff::ChunkLimits;
use forge_diff::DiffVisibility;
use forge_diff::saved_source::{SavedDiffSource, SavedFileSource};
use forge_diff_view::saved_projection::{
    SavedDiffProjection, SavedDiffProjectionError, SavedDiffTarget, SavedPatchPresentation,
};
use forge_diff_view::source_projection::SourceDiffProjection;
use forge_diff_view::view::{DiffPresentation, DiffViewOptions};
use forge_syntax::source::{Representation, SourceVersion};
use forge_syntax::syntax::{ParseRequest, SourceAnalysis, SyntaxLanguage};
use forge_syntax::workers::{AnalysisPool, PoolLimits, WorkPriority};

fn patch_only_source() -> SavedDiffSource {
    let patch = concat!(
        "diff --git a/docs/walkthrough.json b/docs/walkthrough.json\n",
        "--- a/docs/walkthrough.json\n",
        "+++ b/docs/walkthrough.json\n",
        "@@ -10,2 +20,2 @@\n",
        "-    \"title\": \"Old title\"\n",
        "+    \"title\": \"New title\"\n",
        "   }\n",
        "@@ -40 +50 @@\n",
        "-    \"enabled\": true\n",
        "+    \"enabled\": false\n",
    );
    SavedDiffSource {
        text: Arc::new(patch.into()),
        file: Vec::new(),
        diagnostic: None,
    }
}

fn syntax_service() -> Arc<SourceAnalysis> {
    SourceAnalysis::new(Arc::new(AnalysisPool::new(PoolLimits {
        workers: 1,
        jobs: 2,
    })))
}

#[test]
fn intraline_saved_runs_preserve_context_and_side_offsets() {
    let patch = forge_diff::patch::PatchHunk::parse_at_header(concat!(
        "@@ -10,5 +20,3 @@\n",
        "-unlock_gate()\r\n",
        "-stamp_ticket(\"east\")\r\n",
        "-close_gate()\r\n",
        "+stamp_ticket(\"west\")\r\n",
        " context\n",
        "-unrelated()\n",
        "+close_gate(1)\n",
    ))
    .unwrap();
    let (group, rows) = forge_diff_view::presentation::patch_rows(&patch);
    let emphasized = rows
        .iter()
        .enumerate()
        .filter(|(_, row)| !row.comparison.spans.is_empty())
        .map(|(index, _)| index)
        .collect::<Vec<_>>();
    assert_eq!(group.counts, (2, 4));
    assert_eq!(emphasized, [2]);
    assert_eq!(rows[2].old_coordinate().unwrap().line, 10);
    assert_eq!(rows[2].new_coordinate().unwrap().line, 19);
    assert_eq!(rows[0].text, "unlock_gate()");
    assert_eq!(rows[1].text, "close_gate()");
}

#[test]
fn invalid_saved_patch_retains_the_parser_error_variant() {
    let source = SavedDiffSource {
        text: Arc::new("not a unified patch".into()),
        file: Vec::new(),
        diagnostic: None,
    };

    assert!(matches!(
        SavedDiffProjection::new(source, SavedPatchPresentation::Hunks),
        Err(SavedDiffProjectionError::Patch(_))
    ));
}

#[test]
fn saved_file_heading_recovers_the_full_path_after_resize() {
    let mut model =
        SavedDiffProjection::new(patch_only_source(), SavedPatchPresentation::Hunks).unwrap();
    model.collapse_files();
    let mut width = forge_buffer::width::WidthProfile::default();
    for (columns, expected) in [
        (33, "Modified …/walkthrough.json +2 -2"),
        (80, "Modified docs/walkthrough.json +2 -2"),
    ] {
        width.columns = columns;
        let frame = model.render_fitted("edit", (&width).into()).unwrap();
        assert_eq!(frame.block[0].text.row(0), Some(expected));
    }
}

#[tokio::test]
async fn patch_only_edit_loads_and_caches_only_demanded_hunks() {
    let source = patch_only_source();
    let mut model = SavedDiffProjection::new(source, SavedPatchPresentation::Hunks).unwrap();
    model.collapse_files();
    let frame = model.render("edit").unwrap();
    let target = frame.target.values().next().unwrap().clone();
    assert!(!rows(&model).contains("@@"));
    assert!(model.pending_source(&target.file).is_none());
    let syntax = syntax_service();
    model.highlight_demanded_hunks(&syntax).await;
    assert_eq!(syntax.usage().cached_entries, 0);

    let first_page = ChunkLimits {
        rows: 1,
        ..Default::default()
    };
    model.section(&target, true, first_page).unwrap();
    model.highlight_demanded_hunks(&syntax).await;
    assert_eq!(syntax.usage().cached_entries, 2);
    let first = rows(&model);
    assert!(first.contains("@@ +1 -1"));
    assert!(first.contains("New title"));
    assert!(!first.contains("Old title"));
    assert_eq!(first.matches("@@").count(), 1);
    assert!(!first.contains("diff --git"));
    assert!(model.more());

    model.section(&target, false, first_page).unwrap();
    assert!(!rows(&model).contains("New title"));
    model.section(&target, true, first_page).unwrap();
    model.highlight_demanded_hunks(&syntax).await;
    assert_eq!(syntax.usage().cached_entries, 2);
    assert_eq!(rows(&model), first);

    model
        .section(&target, true, ChunkLimits::default())
        .unwrap();
    model.highlight_demanded_hunks(&syntax).await;
    assert_eq!(syntax.usage().cached_entries, 4);
    assert!(!model.more());
}

#[tokio::test]
async fn patch_only_edit_preserves_line_numbers_and_json_styling() {
    let mut model =
        SavedDiffProjection::new(patch_only_source(), SavedPatchPresentation::Hunks).unwrap();
    let file = model.next_file().unwrap().to_owned();
    model.demand(&file, ChunkLimits::default()).unwrap();
    model.highlight_demanded_hunks(&syntax_service()).await;
    let frame = model.render("edit").unwrap();
    let hunk = frame
        .block
        .iter()
        .find(|block| block.text.row(0) == Some("    \"title\": \"New title\""))
        .unwrap();
    assert_eq!(hunk.text.row(1), Some("  }"));
    assert_eq!(hunk.metadata.gutter[0].chunk[0].text.trim(), "10");
    assert_eq!(hunk.metadata.gutter[0].chunk[2].text.trim(), "20");
    assert_eq!(hunk.metadata.source_lines[0].line, 20);
    assert!(hunk.metadata.gutter.iter().any(|gutter| {
        gutter.position.row == 0
            && gutter
                .chunk
                .iter()
                .any(|chunk| chunk.capture == "ForgeInlineRemovedText" && chunk.text == "Old")
    }));
    let text = hunk.text.row(0).unwrap();
    for (capture, expected) in [
        ("ForgeInlineAddBg", "New"),
        ("@property.json", "\"title\""),
        ("@string.json", "\"New title\""),
    ] {
        assert!(
            hunk.metadata.visible_decoration.iter().any(|decoration| {
                let range = &decoration.range;
                range.start.row == 0
                    && decoration.capture == capture
                    && &text[range.start.column..range.end.column] == expected
            }),
            "missing {capture} for {expected}"
        );
    }
}

#[test]
fn patch_only_edit_round_trips_an_unavailable_semantic_view() {
    let mut model =
        SavedDiffProjection::new(patch_only_source(), SavedPatchPresentation::Hunks).unwrap();
    let file = model.next_file().unwrap().to_owned();
    model.demand(&file, ChunkLimits::default()).unwrap();
    let frame = model.render("edit").unwrap();
    assert!(
        frame
            .block
            .iter()
            .all(|block| block.metadata.gaps.is_empty())
    );
    let invalid = forge_buffer::block::GapExpansion {
        id: "missing".into(),
        remaining: 29,
        direction: forge_buffer::block::GapDirection::Up,
    };
    assert!(model.expand_gap(&file, &invalid).is_err());
    let formatted = rows(&model);
    assert!(formatted.contains("@@ +1 -1\n    \"enabled\": false"));
    model = model
        .reconfigure(
            DiffViewOptions {
                presentation: DiffPresentation::Semantic,
                visibility: DiffVisibility::Public,
                ..Default::default()
            },
            ChunkLimits::default(),
        )
        .unwrap();
    assert!(rows(&model).contains("complete captured sources are unavailable"));
    model = model
        .reconfigure(DiffViewOptions::default(), ChunkLimits::default())
        .unwrap();
    assert_eq!(rows(&model), formatted);
}

#[test]
fn raw_presentation_keeps_the_original_patch() {
    let source = patch_only_source();
    let patch = Arc::clone(&source.text);
    let mut raw = SavedDiffProjection::new(source, SavedPatchPresentation::Raw).unwrap();
    let file = raw.next_file().unwrap().to_owned();
    raw.demand(&file, ChunkLimits::default()).unwrap();
    assert!(rows(&raw).contains(patch.trim_end()));
}

async fn analyzed_projection() -> SavedDiffProjection {
    let before = "pub fn visible() {\n    previous();\n}\nfn hidden() { old_private(); }\n";
    let after = before
        .replace("previous", "updated")
        .replace("old_private", "new_private");
    let patch = format!(
        "diff --git a/source.rs b/source.rs\nold mode 100644\nnew mode 100755\n--- a/source.rs\n+++ b/source.rs\n@@ -1,4 +1,4 @@\n{}{}",
        before
            .lines()
            .map(|line| format!("-{line}\n"))
            .collect::<String>(),
        after
            .lines()
            .map(|line| format!("+{line}\n"))
            .collect::<String>()
    );
    let source = pair(before, &after);
    let mut model = SavedDiffProjection::new(
        captured(patch, source.clone()),
        SavedPatchPresentation::Hunks,
    )
    .unwrap();
    let key = model.next_file().unwrap().to_owned();
    assert!(model.pending_source(&key).is_some());
    let syntax = syntax_service();
    let mut parsed = Vec::new();
    for source in [source.old().clone(), source.new_side().clone()] {
        parsed.push(
            syntax
                .analyze(ParseRequest {
                    source,
                    language: SyntaxLanguage::Rust,
                    priority: WorkPriority::Foreground,
                    deadline: None,
                })
                .await
                .unwrap(),
        );
    }
    let after = parsed.pop().unwrap();
    let before = parsed.pop().unwrap();
    model
        .install(
            &key,
            SourceDiffProjection::new(
                forge_diff::test_support::retain(source.exact()),
                Some(before),
                Some(after),
                Default::default(),
            ),
            None,
        )
        .unwrap();
    model.demand(&key, ChunkLimits::default()).unwrap();
    model
}

fn semantic_options() -> DiffViewOptions {
    DiffViewOptions {
        visibility: DiffVisibility::All,
        presentation: DiffPresentation::Semantic,
        ..Default::default()
    }
}

#[tokio::test]
async fn expanding_saved_declaration_keeps_the_full_view_unchanged() {
    let mut model = analyzed_projection().await;
    assert!(!model.more());
    let full = rows(&model);
    assert!(full.contains("new mode 100755"));
    assert!(full.contains("updated();"));
    let options = semantic_options();
    let retained_full = model.clone();
    model = model
        .into_reconfigured(options, ChunkLimits::default())
        .unwrap();
    assert!(!rows(&model).contains("updated();"));
    let frame = model.render("test").unwrap();
    let heading = frame
        .block
        .iter()
        .find(|block| block.text.row(0) == Some("pub fn visible()"))
        .unwrap();
    assert!(heading.metadata.fold[0].closed);
    assert!(heading.metadata.fold[0].collapsed_suffix.is_none());
    let target = frame
        .target
        .get(&heading.metadata.target[0].id)
        .unwrap()
        .clone();
    assert_eq!(
        target.declaration.as_deref(),
        Some("/function_item:visible")
    );
    model
        .section(&target, true, ChunkLimits::default())
        .unwrap();
    assert!(rows(&model).contains("updated();"));
    assert_eq!(rows(&retained_full), full);
    model
        .section(&target, false, ChunkLimits::default())
        .unwrap();
    assert!(!rows(&model).contains("updated();"));
    model
        .section(&target, true, ChunkLimits::default())
        .unwrap();
    assert!(rows(&model).contains("updated();"));
}

#[tokio::test]
async fn saved_projection_retains_expansion_across_visibility_and_presentation_changes() {
    let mut model = analyzed_projection().await;
    let full = rows(&model);
    let options = semantic_options();
    model = model
        .into_reconfigured(options, ChunkLimits::default())
        .unwrap();
    let frame = model.render("test").unwrap();
    let target = frame
        .target
        .values()
        .find(|target| target.declaration.as_deref() == Some("/function_item:visible"))
        .unwrap();
    let key = target.file.clone();
    model.section(target, true, ChunkLimits::default()).unwrap();
    model = model
        .into_reconfigured(
            DiffViewOptions {
                visibility: DiffVisibility::Public,
                presentation: DiffPresentation::Full,
                ..Default::default()
            },
            ChunkLimits::default(),
        )
        .unwrap();
    model = model
        .into_reconfigured(
            DiffViewOptions {
                visibility: DiffVisibility::Public,
                ..options
            },
            ChunkLimits {
                rows: 1,
                ..ChunkLimits::default()
            },
        )
        .unwrap();
    assert!(!rows(&model).contains("hidden"));
    assert!(rows(&model).contains("updated();"));
    model = model
        .reconfigure(DiffViewOptions::default(), ChunkLimits::default())
        .unwrap();
    assert_eq!(rows(&model), full);
    model = model.reconfigure(options, ChunkLimits::default()).unwrap();
    assert!(rows(&model).contains("updated();"));
    model
        .section(
            &SavedDiffTarget {
                file: key,
                declaration: None,
            },
            false,
            ChunkLimits::default(),
        )
        .unwrap();
    assert!(!model.more());
    assert!(!model.render("test").unwrap().block[0].metadata.section[0].open);
}

fn pair(before: &str, after: &str) -> DocumentPair<forge_syntax::source::SourceVersion> {
    DocumentPair::Both(
        SourceVersion::new(before.as_bytes().to_vec(), Representation::Raw).unwrap(),
        SourceVersion::new(after.as_bytes().to_vec(), Representation::Raw).unwrap(),
    )
}

fn captured(
    text: String,
    source: DocumentPair<forge_syntax::source::SourceVersion>,
) -> SavedDiffSource {
    SavedDiffSource {
        text: Arc::new(text),
        file: vec![SavedFileSource {
            old_path: Some("source.rs".into()),
            new_path: Some("source.rs".into()),
            source: Ok(source),
        }],
        diagnostic: None,
    }
}

fn rows(model: &SavedDiffProjection) -> String {
    model
        .render("test")
        .unwrap()
        .block
        .iter()
        .flat_map(|block| block.text.wire_rows())
        .collect::<Vec<_>>()
        .join("\n")
}

#[test]
fn duplicate_saved_path_has_no_unique_key() {
    let files = ["first", "second"].map(|old| (old.into(), "notes".into(), pair("a", "b")));
    let saved = SavedDiffProjection::from_pairs(files.into(), false);
    assert_eq!(saved.key_for_path("notes"), None);
}
